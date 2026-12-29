# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
#
# End-to-end smoke: generator -> SCMTools adapters -> scoring on a tiny grid. Small
# panel and rep count keep it fast; it exercises the full path, not the numbers.

import argparse
import csv
import io
import json
import os
import shutil
import sys
import tempfile
import unittest
import warnings
from collections import Counter
from importlib.util import find_spec
from typing import cast
from unittest import mock

if any(find_spec(name) is None for name in ("diff_diff",)):
    raise unittest.SkipTest("needs the geolift[benchmarks] extra (diff_diff)")

from ....inference.config import Bootstrap, Jackknife, Permutation, Placebo
from ....methods.sc_model import SCModel
from ....methods.sdid_model import SDIDModel
from ... import run_manifest
from ...plugins import Plugin
from .. import adapters, report, runner
from ..contract import Estimate
from ..generator import generate, GeneratorConfig
from ..scenarios import Cell, iter_cells, Shape
from ..scoring import attach_size, CellScore, score_cell

_ARTIFACTS = (
    "scorecard.csv",
    "summary.csv",
    "size_table.csv",
    "power_curves.csv",
    "mde80.csv",
    "performance_profile.csv",
)


def _sdid(confidence_level: float) -> SDIDModel:
    return SDIDModel(
        confidence_level=confidence_level,
        verbose=False,
        print_weights=False,
        do_backdating=False,
        do_placebo_analysis=False,
    )


def _degrees_of_freedom(model: SDIDModel) -> float:
    return 7.5


# A plug-in with a Student-t interval label, standing in for an unshipped estimator.
_PLUGIN = Plugin("Plugged", _sdid, ("analytic", "t"), _degrees_of_freedom)


def _bytes(path: str) -> bytes:
    with open(path, "rb") as f:
        return f.read()


def _csv_rows(path: str) -> list[list[str]]:
    with open(path, newline="") as f:
        return list(csv.reader(f))


def _write_rows(path: str, rows: list[list[str]]) -> None:
    with open(path, "w", newline="") as f:
        csv.writer(f).writerows(rows)


def _raw_multiset(path: str) -> Counter[tuple[str, ...]]:
    """The raw rows minus the wall-clock `seconds`, counted: equal multisets mean no
    row is missing or duplicated, in any order."""
    header, *rows = _csv_rows(path)
    drop = header.index("seconds")
    return Counter(tuple(v for i, v in enumerate(r) if i != drop) for r in rows)


class MethodWiringTest(unittest.TestCase):
    def test_defaults_are_the_eight_shared_rows(self) -> None:
        self.assertEqual(
            adapters.DEFAULT_METHODS,
            (
                "SC",
                "ASC",
                "SDID",
                "SDID_noTW",
                "GSDID",
                "GSDID_noTW",
                "CV_rolling",
                "CV_fission",
            ),
        )
        # SC_noInt / ASC_noInt / DID / RegSC / Mean2 are wired but off by default.
        for m in ("SC_noInt", "ASC_noInt", "DID", "RegSC", "Mean2"):
            self.assertIn(m, adapters.ALL_METHODS)
            self.assertNotIn(m, adapters.DEFAULT_METHODS)

    def test_default_inference_one_row_per_method(self) -> None:
        ms = adapters.build_methods(adapters.ALL_METHODS, 0.05, None)
        self.assertEqual([m.name for m in ms], list(adapters.ALL_METHODS))
        # SCMTools methods default to no pinned inference; external tools have none.
        for m in ms:
            if isinstance(m, adapters.SCMToolsMethod):
                self.assertIsNone(m.inference_label)

    def test_inference_all_expands_families(self) -> None:
        names = {m.name for m in adapters.build_methods(("SDID",), 0.05, "all")}
        self.assertEqual(
            names,
            {
                "SDID[placebo]",
                "SDID[jackknife]",
                "SDID[bootstrap_clt]",
                "SDID[bootstrap_quantile]",
                "SDID[placebo_clt]",
                "SDID[placebo_quantile]",
                "SDID[placebo_inversion]",
                "SDID[jackknife_all_units]",
                "SDID[jackknife_controls_only]",
                "SDID[bootstrap_frozen_clt]",
                "SDID[bootstrap_frozen_quantile]",
                "SDID[bootstrap_perdraw_clt]",
                "SDID[bootstrap_perdraw_quantile]",
            },
        )

    def test_inference_strict_drops_only_the_legacy_sdid_labels(self) -> None:
        names = [
            m.name for m in adapters.build_methods(("SC", "SDID_noTW"), 0.05, "strict")
        ]
        self.assertEqual(
            names,
            [
                "SC[placebo_clt]",
                "SC[placebo_quantile]",
                "SC[placebo_inversion]",
                "SC[permutation_clt]",
                "SC[permutation_quantile]",
                "SC[permutation_inversion]",
                "SC[jackknife]",
                "SC[conformal]",
                "SDID_noTW[placebo_clt]",
                "SDID_noTW[placebo_quantile]",
                "SDID_noTW[placebo_inversion]",
                "SDID_noTW[jackknife_all_units]",
                "SDID_noTW[jackknife_controls_only]",
                "SDID_noTW[bootstrap_frozen_clt]",
                "SDID_noTW[bootstrap_frozen_quantile]",
                "SDID_noTW[bootstrap_perdraw_clt]",
                "SDID_noTW[bootstrap_perdraw_quantile]",
            ],
        )

    def test_parse_inference(self) -> None:
        self.assertIsNone(adapters.parse_inference(None))
        self.assertIsNone(adapters.parse_inference(""))
        self.assertEqual(adapters.parse_inference("all"), "all")
        self.assertEqual(adapters.parse_inference("strict"), "strict")
        self.assertEqual(
            adapters.parse_inference(" placebo_clt, jackknife ,"),
            ("placebo_clt", "jackknife"),
        )

    def test_sdid_no_time_weights_is_wired(self) -> None:
        self.assertIn("SDID_noTW", adapters.ALL_METHODS)
        m = adapters.build_methods(("SDID_noTW",), 0.05)[0]
        assert isinstance(m, adapters.SCMToolsMethod)
        model = m._build_model()
        self.assertIsInstance(model, SDIDModel)
        self.assertFalse(model.use_time_weights)

    def test_intercept_variants_are_wired(self) -> None:
        """`SC_noInt` / `ASC_noInt` drop only the default `fit_intercept`, expand to
        every SC-family inference label, and are CV candidates at one treated unit."""
        for name, fit_intercept in (
            ("SC", True),
            ("SC_noInt", False),
            ("ASC", True),
            ("ASC_noInt", False),
        ):
            with self.subTest(name=name):
                self.assertIn(name, adapters.ALL_METHODS)
                m = adapters.build_methods((name,), 0.05)[0]
                assert isinstance(m, adapters.SCMToolsMethod)
                model = cast(SCModel, m._build_model())
                self.assertIs(model.fit_intercept, fit_intercept)
                expanded = adapters.build_methods((name,), 0.05, "all")
                self.assertEqual(
                    [x.name for x in expanded],
                    [f"{name}[{label}]" for label in adapters._SC_INFERENCE],
                )

    def test_int_suffixed_names_are_unknown_methods(self) -> None:
        for name in ("SC_Int", "ASC_Int"):
            with self.subTest(name=name):
                self.assertNotIn(name, adapters.ALL_METHODS)
                with self.assertRaisesRegex(ValueError, "unknown method"):
                    adapters.build_methods((name,), 0.05)

    def test_inference_list_filters_to_supported(self) -> None:
        # bootstrap is SDID-only, so it is dropped for the SC family.
        ms = adapters.build_methods(("SC",), 0.05, ("placebo_clt", "bootstrap"))
        self.assertEqual([m.name for m in ms], ["SC[placebo_clt]"])

    def test_inference_noop_for_analytical_methods(self) -> None:
        ms = adapters.build_methods(("DID",), 0.05, "all")
        self.assertEqual(len(ms), 1)
        m = ms[0]
        assert isinstance(m, adapters.SCMToolsMethod)
        self.assertEqual(m.name, "DID")
        self.assertIsNone(m.inference_label)

    def test_inference_labels_cover_what_the_library_supports(self) -> None:
        # Every SC-family (engine, ci_method) the library reports as supported has a
        # label that builds exactly that construction.
        engines = ["placebo"] + (
            ["permutation"] if SCModel.supports_permutation else []
        )
        for engine in engines:
            for ci in SCModel.supported_ci_methods:
                spec = adapters._SC_INFERENCE[f"{engine}_{ci}"]()
                spec = cast(Placebo | Permutation, spec)
                self.assertEqual((spec.name, spec.ci_method), (engine, ci))
        self.assertEqual(adapters._SC_INFERENCE["jackknife"]().name, "jackknife")
        if SCModel.supports_conformal:
            self.assertEqual(adapters._SC_INFERENCE["conformal"]().name, "conformal")
        # Strict SDID-family labels each name a distinct construction, so `strict`
        # never fits one twice.
        constructions = {
            (
                spec.name,
                spec.ci_method,
                getattr(spec, "freeze_regularization", None),
                strict.loo_scope,
            )
            for strict in adapters._SDID_STRICT_INFERENCE.values()
            for spec in [cast(Placebo | Jackknife | Bootstrap, strict.spec())]
        }
        self.assertEqual(len(constructions), len(adapters._SDID_STRICT_INFERENCE))

    def test_external_tools_wired_off_by_default(self) -> None:
        for m in (
            "GeoLift-Legacy",
            "CausalPy",
            "GoogleMM",
            "CausalImpact",
            "MeridianGeoX",
            "FectGsynth",
            "DiffDiffSDID_placebo",
            "DiffDiffSDID_bootstrap",
            "AzcausalASDID_placebo",
            "AzcausalASDID_jackknife",
            "AzcausalSDID_placebo",
            "AzcausalSDID_jackknife",
        ):
            self.assertIn(m, adapters.ALL_METHODS)
            self.assertNotIn(m, adapters.DEFAULT_METHODS)

    def test_external_build_and_summing_flag(self) -> None:
        ms = adapters.build_methods(
            (
                "GeoLift-Legacy",
                "CausalPy",
                "GoogleMM",
                "CausalImpact",
                "MeridianGeoX",
                "FectGsynth",
                "DiffDiffSDID_placebo",
                "DiffDiffSDID_bootstrap",
                "AzcausalASDID_placebo",
                "AzcausalASDID_jackknife",
                "AzcausalSDID_placebo",
                "AzcausalSDID_jackknife",
            ),
            0.05,
            seed=7,
        )
        self.assertEqual(len(ms), 12)
        by_name: dict[str, adapters.ExternalMethod] = {}
        for m in ms:
            assert isinstance(m, adapters.ExternalMethod)
            self.assertEqual(m.seed, 7)
            by_name[m.name] = m
        # GoogleMM, CausalImpact, and MeridianGeoX report summed-group effects.
        self.assertTrue(by_name["GoogleMM"].summing)
        self.assertTrue(by_name["CausalImpact"].summing)
        self.assertTrue(by_name["MeridianGeoX"].summing)
        self.assertFalse(by_name["GeoLift-Legacy"].summing)
        self.assertFalse(by_name["CausalPy"].summing)
        self.assertFalse(by_name["FectGsynth"].summing)
        self.assertFalse(by_name["DiffDiffSDID_placebo"].summing)
        self.assertFalse(by_name["DiffDiffSDID_bootstrap"].summing)
        self.assertFalse(by_name["AzcausalASDID_placebo"].summing)
        self.assertFalse(by_name["AzcausalASDID_jackknife"].summing)
        self.assertFalse(by_name["AzcausalSDID_placebo"].summing)
        self.assertFalse(by_name["AzcausalSDID_jackknife"].summing)

    def test_meridian_preserves_point_when_native_interval_is_unavailable(self) -> None:
        result = mock.Mock(
            error=None,
            att_level=50.0,
            ci_lower_level=None,
            ci_upper_level=None,
            se_level=None,
            inference_status="unavailable_insufficient_placebos",
            inference_error="not enough placebos",
            inference_warning=None,
            warning_valid_placebo_count=None,
            assignment_applicability="unverified_external_assignment",
            point_equivalence_status="not_checkable_native_inference_unavailable",
        )
        module = mock.Mock(
            EXTERNAL_FITTERS={"MeridianGeoX": mock.Mock(return_value=result)}
        )
        panel = mock.Mock(n_treated=5, scale="relative", true_cf_mean=100.0)
        method = adapters.ExternalMethod("MeridianGeoX", 0.05, 7, summing=True)
        with mock.patch.object(
            adapters.importlib, "import_module", return_value=module
        ):
            estimate = method.fit(panel)

        self.assertEqual(estimate.tau_hat, 0.1)
        self.assertIsNone(estimate.lo)
        self.assertTrue(estimate.point_available)
        self.assertFalse(estimate.interval_available)
        self.assertEqual(estimate.inference_status, "unavailable_insufficient_placebos")

    def test_non_meridian_error_does_not_get_meridian_metadata(self) -> None:
        result = mock.Mock(
            error="external failure",
            inference_status="wrong status",
            assignment_applicability="wrong applicability",
        )
        module = mock.Mock(
            EXTERNAL_FITTERS={"GeoLift-Legacy": mock.Mock(return_value=result)}
        )
        method = adapters.ExternalMethod("GeoLift-Legacy", 0.05, 7, summing=False)
        with mock.patch.object(
            adapters.importlib, "import_module", return_value=module
        ):
            estimate = method.fit(mock.Mock())

        self.assertEqual(estimate.error, "external failure")
        self.assertIsNone(estimate.engine)
        self.assertIsNone(estimate.point_status)
        self.assertIsNone(estimate.inference_status)
        self.assertIsNone(estimate.assignment_applicability)

    def test_meridian_error_keeps_native_placebo_metadata(self) -> None:
        result = mock.Mock(
            error="native inference failure",
            inference_status="not_run_point_error",
            inference_error="point failed",
            inference_warning=None,
            warning_valid_placebo_count=None,
            assignment_applicability="unverified_external_assignment",
            point_equivalence_status="not_run",
        )
        module = mock.Mock(
            EXTERNAL_FITTERS={"MeridianGeoX": mock.Mock(return_value=result)}
        )
        method = adapters.ExternalMethod("MeridianGeoX", 0.05, 7, summing=True)
        with mock.patch.object(
            adapters.importlib, "import_module", return_value=module
        ):
            estimate = method.fit(mock.Mock())

        self.assertEqual(estimate.error, "native inference failure")
        self.assertEqual(estimate.engine, "native_placebo")
        self.assertEqual(estimate.point_status, "error")
        self.assertEqual(estimate.inference_status, "not_run_point_error")
        self.assertEqual(estimate.inference_error, "point failed")
        self.assertEqual(
            estimate.assignment_applicability, "unverified_external_assignment"
        )
        self.assertEqual(estimate.point_equivalence_status, "not_run")


class PluginTest(unittest.TestCase):
    def test_a_plugin_fits_with_its_own_interval(self) -> None:
        (method,) = adapters.build_methods(
            ("Plugged",), 0.05, "all", plugins=(_PLUGIN,)
        )
        self.assertIsInstance(method, adapters.PluginMethod)
        panel = generate(
            GeneratorConfig(n_pre=20, n_post=10),
            scenario="S1",
            n_treated=3,
            n_control=9,
            effect=0.1,
            family="counts",
            seed=1,
        )
        est = method.fit(panel)
        self.assertIsNone(est.error)
        self.assertIsNotNone(est.tau_hat)
        self.assertEqual(
            (est.engine, est.ci_method, est.degrees_of_freedom), ("analytic", "t", 7.5)
        )

    def test_a_plugin_cannot_take_a_shipped_name(self) -> None:
        taken = Plugin("SDID", _sdid, ("analytic", "t"), _degrees_of_freedom)
        with self.assertRaisesRegex(ValueError, "already in use"):
            adapters.build_methods(("SDID",), 0.05, plugins=(taken,))

    def test_run_scores_plugin_cells(self) -> None:
        scores = runner.run(
            GeneratorConfig(n_pre=20, n_post=10),
            [Cell("S1", Shape(3, 9), 0.0)],
            family="counts",
            method_names=("Plugged",),
            reps=2,
            alpha=0.05,
            workers=1,
            plugins=(_PLUGIN,),
        )
        self.assertEqual([s.method for s in scores], ["Plugged"])
        self.assertEqual(scores[0].n_point, 2)

    def test_main_selects_plugins_only_when_asked(self) -> None:
        with (
            tempfile.TemporaryDirectory() as first,
            tempfile.TemporaryDirectory() as second,
            mock.patch.object(runner, "run", return_value=[]) as run,
            mock.patch.object(report, "write_all", return_value={}),
        ):
            runner.main(
                ["--out-dir", first, "--category", "Plugin"], plugins=(_PLUGIN,)
            )
            runner.main(["--out-dir", second], plugins=(_PLUGIN,))
        picked, default = (c.kwargs["method_names"] for c in run.call_args_list)
        self.assertEqual(picked, ("Plugged",))
        self.assertNotIn("Plugged", default)
        self.assertEqual(run.call_args_list[0].kwargs["plugins"], (_PLUGIN,))


class RunnerSmokeTest(unittest.TestCase):
    def test_scoring_keeps_point_metrics_without_native_intervals(self) -> None:
        estimates = [
            Estimate(
                tau_hat=0.1,
                inference_status="unavailable_insufficient_placebos",
                assignment_applicability="unverified_external_assignment",
            ),
            Estimate(
                tau_hat=0.1,
                inference_status="unavailable_insufficient_placebos",
                assignment_applicability="unverified_external_assignment",
            ),
        ]
        score = score_cell(
            estimates,
            [0.1, 0.1],
            0.05,
            method="MeridianGeoX",
            scenario="S1",
            shape_label="nt1_nc10",
            n_treated=1,
            n_control=10,
            effect=0.1,
            family="counts",
            scale="relative",
        )

        self.assertEqual(score.n_point, 2)
        self.assertEqual(score.n_interval, 0)
        self.assertEqual(score.rmse, 0.0)
        self.assertIsNone(score.coverage)
        self.assertEqual(score.interval_output_rate, 0.0)
        self.assertEqual(
            score.inference_status_summary,
            "unavailable_insufficient_placebos:2",
        )

    def test_run_produces_one_score_per_cell_and_method(self) -> None:
        cfg = GeneratorConfig(n_pre=20, n_post=10)
        cells = [Cell("S1", Shape(3, 9), 0.0), Cell("S1", Shape(3, 9), 0.10)]
        scores = runner.run(
            cfg,
            cells,
            family="counts",
            method_names=("SDID",),
            reps=2,
            alpha=0.05,
            workers=1,
        )
        self.assertEqual(len(scores), 2)  # one (cell x method) each
        for s in scores:
            self.assertEqual(s.n, 2)
            self.assertEqual(s.method, "SDID")
            self.assertEqual(s.scale, "relative")

    def test_all_method_kinds_extract(self) -> None:
        # Fit every kind (incl. the analytical DID/Mean2 and penalized RegSC) to
        # confirm the result()-facade extraction works for each, not just SDID.
        cfg = GeneratorConfig(n_pre=20, n_post=10)
        cells = [Cell("S1", Shape(3, 9), 0.10)]
        methods = (
            "SC",
            "SC_noInt",
            "ASC",
            "SDID",
            "SDID_noTW",
            "DID",
            "Mean2",
            "RegSC",
        )
        scores = runner.run(
            cfg,
            cells,
            family="counts",
            method_names=methods,
            reps=2,
            alpha=0.05,
            workers=1,
        )
        self.assertEqual({s.method for s in scores}, set(methods))
        for s in scores:
            self.assertEqual(s.n, 2)
            # Every method kind must actually produce estimates (guards against a
            # broken extraction path silently failing all reps).
            self.assertIsNotNone(s.rmse, f"{s.method} produced no successful fits")
            self.assertLess(s.failure_rate, 1.0)

    def test_raw_out_round_trips_to_the_scorecard(self) -> None:
        """The dump must be sufficient on its own: re-scoring its rows through
        `score_cell` has to reproduce the scorecard the same run emitted."""
        cfg = GeneratorConfig(n_pre=20, n_post=10)
        cells = [Cell("S1", Shape(3, 9), 0.0), Cell("S1", Shape(3, 9), 0.10)]
        methods, reps = ("SC", "SDID"), 2
        with tempfile.TemporaryDirectory() as d:
            raw_path = os.path.join(d, "raw.csv")
            scores = runner.run(
                cfg,
                cells,
                family="counts",
                method_names=methods,
                reps=reps,
                alpha=0.05,
                workers=1,
                raw_path=raw_path,
            )
            with open(raw_path) as f:
                rows = list(csv.DictReader(f))

        self.assertEqual(len(rows), len(cells) * reps * len(methods))
        self.assertEqual(list(runner._RAW_COLS), list(rows[0]))
        # Every (cell, rep, method) appears exactly once, carrying the seed that names
        # its panel -- no gaps, no duplicates. `expected` is built from the inputs, not
        # from the rows, so this is not self-consistent the way comparing a row's seed
        # against `_seed(cell, row.rep)` would be. That `rep` is the SUBMITTED index
        # rests on `parallel_reps` preserving order.
        expected = {
            (c.effect, rep, runner._seed(c, rep), m)
            for c in cells
            for rep in range(reps)
            for m in methods
        }
        got = {
            (float(r["effect"]), int(r["rep"]), int(r["seed"]), r["method"])
            for r in rows
        }
        self.assertEqual(got, expected)

        def _f(v: str) -> float | None:
            return None if v == "" else float(v)

        by_key: dict[tuple[str, float], list[Estimate]] = {}
        taus: dict[tuple[str, float], list[float]] = {}
        for r in rows:
            key = (r["method"], float(r["effect"]))
            by_key.setdefault(key, []).append(
                Estimate(
                    tau_hat=_f(r["tau_hat"]),
                    lo=_f(r["lo"]),
                    hi=_f(r["hi"]),
                    se=_f(r["se"]),
                    error=r["error"] or None,
                )
            )
            taus.setdefault(key, []).append(float(r["true_tau"]))

        self.assertEqual(len(by_key), len(scores))
        rescored = attach_size(
            [
                score_cell(
                    by_key[(s.method, s.effect)],
                    taus[(s.method, s.effect)],
                    0.05,
                    method=s.method,
                    scenario=s.scenario,
                    shape_label=s.shape_label,
                    n_treated=s.n_treated,
                    n_control=s.n_control,
                    effect=s.effect,
                    family=s.family,
                    scale=s.scale,
                )
                for s in scores
            ]
        )
        for again, s in zip(rescored, scores):
            self.assertEqual(again, s, f"{(s.method, s.effect)} did not round-trip")

    def test_raw_out_survives_an_errored_fit(self) -> None:
        """A failed fit still gets a row -- blank numerics plus the message -- so the
        failure rate is recoverable from the dump. The message is written through
        `csv`, so a comma in it must not shift the following columns."""
        tr = runner.TaskResult(
            scenario="S1",
            n_treated=3,
            n_control=9,
            effect=0.10,
            family="counts",
            scale="relative",
            true_tau=0.10,
            true_cf_mean=1000.0,
            results=[],
        )
        row = runner._raw_row(
            Cell("S1", Shape(3, 9), 0.10), 0, tr, "SC", Estimate(error="Boom: a, b")
        )
        buf = io.StringIO()
        csv.writer(buf).writerow(row)
        buf.seek(0)
        back = next(csv.DictReader(buf, fieldnames=runner._RAW_COLS))
        self.assertEqual(back["error"], "Boom: a, b")
        self.assertEqual(back["tau_hat"], "")
        self.assertEqual(back["method"], "SC")

    def test_raw_out_carries_the_pick_and_the_construction(self) -> None:
        """The per-rep facts no aggregate can recover: which estimator a CV row picked
        on THIS replication, and the engine / df that built its interval."""
        tr = runner.TaskResult(
            scenario="S1",
            n_treated=3,
            n_control=9,
            effect=0.10,
            family="counts",
            scale="relative",
            true_tau=0.10,
            true_cf_mean=1000.0,
            results=[],
        )
        est = Estimate(tau_hat=0.1, lo=0.0, hi=0.2, se=0.05)
        est.label, est.engine, est.ci_method = "CV[GSDID]", "bootstrap", "clt"
        est.degrees_of_freedom, est.seconds = 24, 1.25
        row = runner._raw_row(Cell("S1", Shape(3, 9), 0.10), 0, tr, "CV_rolling", est)
        back = dict(zip(runner._RAW_COLS, row))
        self.assertEqual(back["pick"], "CV[GSDID]")
        self.assertEqual(back["engine"], "bootstrap")
        self.assertEqual(back["ci_method"], "clt")
        self.assertEqual(back["df"], 24)
        self.assertEqual(back["true_cf_mean"], 1000.0)
        # A fixed row leaves `pick` blank rather than repeating its own name.
        fixed = runner._raw_row(
            Cell("S1", Shape(3, 9), 0.10), 0, tr, "SDID", Estimate(tau_hat=0.1)
        )
        self.assertIsNone(dict(zip(runner._RAW_COLS, fixed))["pick"])

    def test_seed_is_deterministic_per_cell_rep(self) -> None:
        c = Cell("S1", Shape(5, 10), 0.10)
        self.assertEqual(runner._seed(c, 3), runner._seed(c, 3))
        self.assertNotEqual(runner._seed(c, 3), runner._seed(c, 4))

    def test_a_drop_shares_its_lifts_seeds(self) -> None:
        lift, drop = (Cell("S3", Shape(25, 75), e) for e in (0.15, -0.15))
        self.assertEqual(runner._seed(drop, 7), runner._seed(lift, 7))
        null = Cell("S3", Shape(25, 75), 0.0)
        self.assertNotEqual(runner._seed(null, 7), runner._seed(lift, 7))
        # numpy rejects negative seeds; drops must not push any cell below 0
        cells = iter_cells(include_optional=True)
        self.assertGreater(min(runner._seed(c, 0) for c in cells), 0)

    def test_whitespace_scenarios_falls_back_to_default(self) -> None:
        # A comma/whitespace-only --scenarios must not silently select zero cells.
        ns = argparse.Namespace(
            smoke=False,
            scenarios="  , ",
            effects=None,
            include_optional=False,
            shapes="",
        )
        self.assertEqual(len(runner._select_cells(ns)), 224)

    def test_shapes_restricts_the_selected_cells(self) -> None:
        ns = argparse.Namespace(
            smoke=False,
            scenarios="S1",
            effects=None,
            include_optional=False,
            shapes="nt1_nc10",
        )
        cells = runner._select_cells(ns)
        self.assertEqual({c.shape for c in cells}, {Shape(1, 10)})
        self.assertEqual(len(cells), 7)  # one shape x seven effects


class PermutationInversionCapTest(unittest.TestCase):
    """The library refuses a permutation-inversion grid over its refit cap, which
    the default 201-point grid crosses at 50 donors; such a fit is not applicable."""

    _CFG: GeneratorConfig = GeneratorConfig(n_pre=20, n_post=10)

    def test_gate_turns_at_the_library_cap(self) -> None:
        cap = Permutation().max_total_fits
        for kind in ("sc", "sc_noint", "asc", "asc_noint"):
            self.assertIsNone(
                adapters.inference_not_applicable(kind, "permutation_inversion", 5, 49)
            )
            self.assertRegex(
                cast(
                    str,
                    adapters.inference_not_applicable(
                        kind, "permutation_inversion", 5, 50
                    ),
                ),
                f"N_co=50, over the library cap max_total_fits={cap}",
            )
        self.assertIsNone(
            adapters.inference_not_applicable("sc", "permutation_quantile", 1, 75)
        )

    def test_gate_holds_at_the_float_boundary(self) -> None:
        # `1 - 0.95` is 0.050000000000000044 in float64, a hair above 1 / 20.
        self.assertRegex(
            cast(
                str,
                adapters.inference_not_applicable(
                    "sc", "permutation_inversion", 1, 19, 1 - 0.95
                ),
            ),
            "cannot reject",
        )

    def test_gate_turns_where_the_smallest_p_value_reaches_alpha(self) -> None:
        # 1/(N_co+1) >= alpha: under 20 donors at 95%, under 10 at 90%.
        for alpha, unbounded, bounded in ((0.05, 19, 20), (0.10, 9, 10)):
            for kind in ("sc", "sc_noint", "asc", "asc_noint"):
                with self.subTest(alpha=alpha, kind=kind):
                    self.assertRegex(
                        cast(
                            str,
                            adapters.inference_not_applicable(
                                kind, "permutation_inversion", 1, unbounded, alpha
                            ),
                        ),
                        f"cannot reject at alpha={alpha:g} with N_co={unbounded}",
                    )
                    self.assertIsNone(
                        adapters.inference_not_applicable(
                            kind, "permutation_inversion", 1, bounded, alpha
                        )
                    )
        method = adapters.build_methods(("SC",), 0.05, ("permutation_inversion",))[0]
        panel = generate(
            self._CFG,
            scenario="S1",
            n_treated=1,
            n_control=10,
            effect=0.0,
            family="counts",
            seed=3,
        )
        self.assertRegex(cast(str, method.fit(panel).not_applicable), "N_co=10")

    def test_library_refuses_the_grid_the_gate_rejects(self) -> None:
        panel = generate(
            self._CFG,
            scenario="S1",
            n_treated=1,
            n_control=50,
            effect=0.0,
            family="counts",
            seed=3,
        )
        method = adapters.build_methods(("SC",), 0.05, ("permutation_inversion",))[0]
        model = cast(SCModel, cast(adapters.SCMToolsMethod, method)._build_model())
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            model.fit(study=adapters._study(panel, aggregate=False))
        self.assertIn("max_total_fits", str(model.inference_failures))

    def test_not_applicable_inversion_is_dumped_but_not_scored(self) -> None:
        with tempfile.TemporaryDirectory() as d:
            raw_path = os.path.join(d, "raw.csv")
            scores = runner.run(
                self._CFG,
                [Cell("S1", Shape(1, 50), 0.0)],
                family="counts",
                method_names=("SC", "DID"),
                reps=2,
                alpha=0.05,
                workers=1,
                inference=("permutation_inversion",),
                raw_path=raw_path,
            )
            with open(raw_path) as f:
                rows = list(csv.DictReader(f))
        self.assertEqual({s.method for s in scores}, {"DID"})
        inversion = [r for r in rows if r["method"] == "SC[permutation_inversion]"]
        self.assertEqual(len(inversion), 2)
        for r in inversion:
            self.assertRegex(r["not_applicable"], "max_total_fits")
            self.assertEqual(r["error"], "")


class ParseShapeTest(unittest.TestCase):
    """`--shapes` entries are matched against the canonical grid, so a typo fails
    loudly instead of silently selecting zero cells."""

    def test_parses_a_grid_label(self) -> None:
        self.assertEqual(runner._parse_shape("nt1_nc10"), Shape(1, 10))
        self.assertEqual(runner._parse_shape("  nt25_nc50 "), Shape(25, 50))

    def test_rejects_a_malformed_label(self) -> None:
        for bad in ("nt1", "nt1-nc10", "ntX_nc10"):
            with self.subTest(label=bad):
                with self.assertRaisesRegex(ValueError, "expected a `ntN_ncM` label"):
                    runner._parse_shape(bad)

    def test_rejects_a_label_outside_the_grid(self) -> None:
        with self.assertRaisesRegex(ValueError, "not in the canonical grid"):
            runner._parse_shape("nt9_nc99")


class ResumeTest(unittest.TestCase):
    """A relaunch onto a killed run's files must finish them exactly as one
    uninterrupted run writes them: no cell lost, refit, or left with duplicate raw
    rows. The reference run is fitted once; each test cuts a copy of its files back
    to a kill point and resumes."""

    CELLS: list[Cell] = [Cell("S1", Shape(3, 9), 0.0), Cell("S1", Shape(3, 9), 0.10)]

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory()
        cls.ref = os.path.join(cls._tmp.name, "ref")
        cls.ref_final = os.path.join(cls._tmp.name, "ref_final")
        scores = cls._run(cls.ref)
        report.write_all(cls.ref_final, scores, alpha=0.05, n_reps=2, n_tests=1)

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    @classmethod
    def _run(cls, d: str) -> list[CellScore]:
        return runner.run(
            GeneratorConfig(n_pre=20, n_post=10),
            cls.CELLS,
            family="counts",
            method_names=("SC", "SDID"),
            reps=2,
            alpha=0.05,
            workers=1,
            flush_path=os.path.join(d, "scorecard.csv"),
            raw_path=os.path.join(d, "raw.csv"),
        )

    def _copy_of_ref(self) -> str:
        d = os.path.join(tempfile.mkdtemp(dir=self._tmp.name), "run")
        shutil.copytree(self.ref, d)
        return d

    def _assert_matches_ref(self, d: str, scores: list[CellScore]) -> None:
        self.assertEqual(
            _bytes(os.path.join(d, "scorecard.csv")),
            _bytes(os.path.join(self.ref, "scorecard.csv")),
        )
        self.assertEqual(
            _raw_multiset(os.path.join(d, "raw.csv")),
            _raw_multiset(os.path.join(self.ref, "raw.csv")),
        )
        # The end-of-run artifacts must cover the cells the first launch flushed too.
        final = d + "_final"
        report.write_all(final, scores, alpha=0.05, n_reps=2, n_tests=1)
        for name in _ARTIFACTS:
            with self.subTest(artifact=name):
                self.assertEqual(
                    _bytes(os.path.join(final, name)),
                    _bytes(os.path.join(self.ref_final, name)),
                )

    def test_kill_partway_through_the_second_cell_resumes_to_the_full_run(
        self,
    ) -> None:
        # Killed after the first cell's scorecard flush, partway into the second
        # cell's raw rows: one whole row of it plus a torn one.
        d = self._copy_of_ref()
        header, *rows = _csv_rows(os.path.join(d, "scorecard.csv"))
        effect = header.index("effect")
        _write_rows(
            os.path.join(d, "scorecard.csv"),
            [header] + [r for r in rows if r[effect] == "0.0"],
        )
        raw_header, *raw = _csv_rows(os.path.join(d, "raw.csv"))
        raw_effect = raw_header.index("effect")
        second = [r for r in raw if r[raw_effect] == "0.1"]
        _write_rows(
            os.path.join(d, "raw.csv"),
            [raw_header] + [r for r in raw if r[raw_effect] == "0.0"] + second[:1],
        )
        with open(os.path.join(d, "raw.csv"), "a") as f:
            f.write(",".join(second[1])[:30])

        self._assert_matches_ref(d, self._run(d))

    def test_torn_scorecard_line_redoes_its_cell(self) -> None:
        # Killed mid-way through the last scorecard row: the cell it belongs to is
        # redone, raw rows included, rather than kept with a method missing.
        d = self._copy_of_ref()
        path = os.path.join(d, "scorecard.csv")
        torn = _bytes(path)[:-40]
        with open(path, "wb") as f:
            f.write(torn)

        self._assert_matches_ref(d, self._run(d))

    def test_rejects_files_with_different_columns(self) -> None:
        for name in ("scorecard.csv", "raw.csv"):
            with self.subTest(file=name):
                d = self._copy_of_ref()
                path = os.path.join(d, name)
                _write_rows(path, [r[:-1] for r in _csv_rows(path)])
                before = {n: _bytes(os.path.join(d, n)) for n in os.listdir(d)}
                with self.assertRaisesRegex(SystemExit, "different columns"):
                    self._run(d)
                after = {n: _bytes(os.path.join(d, n)) for n in os.listdir(d)}
                self.assertEqual(after, before)

    def test_refuses_to_resume_without_the_raw_file_of_done_cells(self) -> None:
        # A lost raw.csv cannot be refilled for cells the resume skips, so the run
        # stops instead of writing a raw dump that silently misses them.
        d = self._copy_of_ref()
        os.remove(os.path.join(d, "raw.csv"))
        before = _bytes(os.path.join(d, "scorecard.csv"))
        with self.assertRaisesRegex(SystemExit, "raw.csv is missing"):
            self._run(d)
        self.assertEqual(_bytes(os.path.join(d, "scorecard.csv")), before)
        self.assertFalse(os.path.exists(os.path.join(d, "raw.csv")))


def _main(*argv: str) -> None:
    """`runner.main` on ``argv``, with a fixed Sapling answer so every manifest names
    the same code."""
    with (
        mock.patch.object(sys, "argv", ["runner", *argv]),
        mock.patch.object(run_manifest, "_sl", return_value="0" * 40),
    ):
        runner.main()


class MergeTest(unittest.TestCase):
    """Passes run into separate out-dirs merge into the artifacts one run of all their
    methods writes."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory()
        root = cls._tmp.name
        cls.sc, cls.did, cls.both = (
            os.path.join(root, n) for n in ("sc", "did", "both")
        )
        for out, methods in (
            (cls.sc, "SC"),
            (cls.did, "DID"),
            (cls.both, "SC,DID"),
        ):
            raw = os.path.join(out, "raw.csv")
            _main(
                *("--smoke", "--reps", "2", "--workers", "1", "--methods", methods),
                *("--out-dir", out, "--raw-out", raw),
            )

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _out(self) -> str:
        return tempfile.mkdtemp(dir=self._tmp.name)

    def test_disjoint_methods_merge_to_the_combined_run(self) -> None:
        out = self._out()
        _main("--merge", self.sc, self.did, "--out-dir", out)
        for name in _ARTIFACTS:
            with self.subTest(artifact=name):
                self.assertEqual(
                    _bytes(os.path.join(out, name)),
                    _bytes(os.path.join(self.both, name)),
                )
        self.assertEqual(
            _raw_multiset(os.path.join(out, "raw.csv")),
            _raw_multiset(os.path.join(self.both, "raw.csv")),
        )

    def test_rejects_a_cell_method_in_two_runs(self) -> None:
        with self.assertRaisesRegex(SystemExit, "is in both"):
            _main("--merge", self.sc, self.both, "--out-dir", self._out())

    def test_rejects_runs_of_different_code(self) -> None:
        other = os.path.join(self._tmp.name, "did_other_commit")
        shutil.copytree(self.did, other)
        path = os.path.join(other, run_manifest.MANIFEST_NAME)
        with open(path) as f:
            manifest = json.load(f)
        manifest["commit"] = "1" * 40
        with open(path, "w") as f:
            json.dump(manifest, f)
        with self.assertRaisesRegex(SystemExit, "differs .* in commit"):
            _main("--merge", self.sc, other, "--out-dir", self._out())


class Mean2TreatedCountGateTest(unittest.TestCase):
    """Mean2 refuses a study with one treated unit, so such a cell is not applicable."""

    def test_one_treated_cell_is_not_applicable(self) -> None:
        reason = adapters.inference_not_applicable("mean2", None, 1, 20)
        self.assertRegex(cast(str, reason), "at least two treated units")
        self.assertIsNone(adapters.inference_not_applicable("mean2", None, 2, 20))
