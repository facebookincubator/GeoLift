# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import math
import os
import sys
import tempfile
import unittest
from dataclasses import fields, replace
from importlib.util import find_spec
from types import SimpleNamespace
from typing import Any, cast
from unittest import mock

if any(find_spec(name) is None for name in ("diff_diff", "jax", "meridian_geox")):
    raise unittest.SkipTest(
        "needs the geolift[benchmarks] extra (diff_diff, jax, meridian_geox)"
    )

import numpy as np
import pandas as pd
from meridian_geox import analysis as geox_analysis, api as geox_api
from meridian_geox.data_quality import data_quality as geox_data_quality

from ... import dgps
from .. import external_adapters
from ..external_adapters import meridian_geox_fit

_HAS_MATCHED_MARKETS: bool = find_spec("matched_markets") is not None
if _HAS_MATCHED_MARKETS:
    from matched_markets.methodology import tbr


def _panel(n_treated: int, seed: int, *, n_pre: int = 90) -> dgps.Panel:
    """A daily geo panel with 20 donors and `n_treated` test markets at a 7.5% lift:
    `n_pre` pre-period days, then 15 test days."""
    return dgps.make_geo_calibrated(
        0.075,
        n_units=20 + n_treated,
        n_pre=n_pre,
        n_post=15,
        n_treated=n_treated,
        seed=seed,
        base_level=1000.0,
        size_cv=0.5,
    )


def _panel_with_outlier_date() -> tuple[dgps.Panel, pd.Timestamp]:
    """A panel whose treated geos read 10x on one pre-period date."""
    panel = _panel(5, 20260721)
    df = panel.df.copy()
    dates = pd.to_datetime(df[panel.date_var])
    outlier = dates[dates < pd.Timestamp(panel.treatment_ds)].sort_values().unique()[10]
    rows = (dates == outlier) & df[panel.unit_id_var].isin(
        external_adapters._treated_ids(panel)
    )
    df.loc[rows, panel.outcome_var] *= 10.0
    return replace(panel, df=df), outlier


def _geox_inputs(panel: dgps.Panel) -> tuple[pd.DataFrame, object]:
    frame = external_adapters._meridian_geox_frame(panel)
    treated = {str(unit) for unit in external_adapters._treated_ids(panel)}
    design_obj = external_adapters._meridian_geox_analysis_design(
        frame, treated, panel.treatment_ds, len(panel.post_periods), 0.05, 20260721
    )
    config = external_adapters._meridian_geox_analysis_config(
        panel, frame, design_obj, 0.05, 100_000, 500, 0.6, 10, 100
    )
    return frame, config


def _fake_rscript(directory: str, exit_code: int) -> str:
    path = os.path.join(directory, "Rscript")
    with open(path, "w") as f:
        f.write(f"#!/bin/sh\nexit {exit_code}\n")
    os.chmod(path, 0o755)
    return path


class FindRscriptTest(unittest.TestCase):
    def setUp(self) -> None:
        external_adapters._find_rscript.cache_clear()
        self.addCleanup(external_adapters._find_rscript.cache_clear)
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.without, self.with_packages = (
            os.path.join(tmp.name, d) for d in ("without", "with")
        )
        os.mkdir(self.without)
        os.mkdir(self.with_packages)
        self.broken = _fake_rscript(self.without, 1)
        self.working = _fake_rscript(self.with_packages, 0)

    def _find(self, **env: str) -> tuple[str | None, str]:
        with mock.patch.dict("os.environ", env):
            if "GEOLIFT_RSCRIPT" not in env:
                os.environ.pop("GEOLIFT_RSCRIPT", None)
            return external_adapters._find_rscript(("GeoLift", "jsonlite"))

    def test_skips_an_rscript_on_path_that_lacks_the_packages(self) -> None:
        path = os.pathsep.join([self.without, self.with_packages])
        self.assertEqual(self._find(PATH=path), (self.working, ""))

    def test_explicit_rscript_is_the_only_candidate(self) -> None:
        rscript, reason = self._find(
            PATH=self.with_packages, GEOLIFT_RSCRIPT=self.broken
        )
        self.assertIsNone(rscript)
        self.assertIn(self.broken, reason)

    def test_reports_the_missing_packages_and_how_to_install_them(self) -> None:
        rscript, reason = self._find(PATH=self.without)
        self.assertIsNone(rscript)
        for text in ("GeoLift-Legacy", "install_github", "GEOLIFT_RSCRIPT", "restart"):
            self.assertIn(text, reason)

    def test_r_tools_report_the_reason_without_running_r(self) -> None:
        with (
            mock.patch.object(
                external_adapters, "_find_rscript", return_value=(None, "no R")
            ),
            mock.patch.object(external_adapters.subprocess, "run") as run,
        ):
            result = external_adapters._run_r_tool("run_geolift.R", pd.DataFrame(), [])
        self.assertEqual(result.error, "no R")
        run.assert_not_called()

    def test_r_tools_report_a_wrapper_that_is_not_distributed(self) -> None:
        with (
            mock.patch.object(
                external_adapters, "_find_rscript", return_value=("/bin/Rscript", "")
            ),
            mock.patch.object(external_adapters, "_wrapper_exists", return_value=False),
            mock.patch.object(external_adapters.subprocess, "run") as run,
        ):
            result = external_adapters._run_r_tool("run_geolift.R", pd.DataFrame(), [])
        self.assertEqual(
            result.error, "run_geolift.R is not distributed with this package"
        )
        run.assert_not_called()

    def test_r_settings_come_from_r_itself(self) -> None:
        settings = {"R_LIBS_USER": "/r/lib", "GEOLIFT_RLIB": "/other"}
        with mock.patch.dict("os.environ", settings):
            r_env = external_adapters._r_env()
        self.assertEqual(r_env["R_LIBS_USER"], "/r/lib")


class MeridianGeoXAdapterTest(unittest.TestCase):
    def _config_passed_to_geox(self, **kwargs: Any) -> Any:
        """The `AnalysisConfig` the adapter hands GeoX's `analyze` for a valid panel,
        with the run stopped there."""
        panel, _ = _panel_with_outlier_date()
        with mock.patch.object(
            geox_analysis, "analyze", side_effect=RuntimeError("stopped at analyze")
        ) as analyze:
            result = meridian_geox_fit(panel, 0.05, seed=20260721, **kwargs)
        self.assertIn("stopped at analyze", result.error or "")
        return analyze.call_args.args[1]

    def test_uses_geox_default_placebo_r2_threshold(self) -> None:
        default = {f.name: f.default for f in fields(geox_api.AnalysisConfig)}
        config = self._config_passed_to_geox()
        self.assertEqual(config.min_placebo_r2, default["min_placebo_r2"])

    def test_passes_an_explicit_placebo_r2_threshold_through(self) -> None:
        config = self._config_passed_to_geox(min_placebo_r2=0.25)
        self.assertEqual(config.min_placebo_r2, 0.25)

    def test_extracts_low_placebo_warning_count(self) -> None:
        self.assertEqual(
            external_adapters._valid_placebo_count_from_warning(
                [
                    "Low number of valid placebo candidates (found 27, recommended "
                    "at least 100)."
                ]
            ),
            27,
        )

    def test_fits_the_existing_panel_with_the_supplied_seed(self) -> None:
        panel = _panel(5, 20260721)
        result = meridian_geox_fit(
            panel,
            0.05,
            seed=20260721,
            n_placebo_candidates=200,
            n_top_placebos=20,
            min_placebo_r2=float("-inf"),
            min_placebo_count_error=1,
            min_placebo_count_warning=0,
        )

        self.assertIsNone(result.error)
        for value in (
            result.att_level,
            result.ci_lower_level,
            result.ci_upper_level,
        ):
            self.assertIsNotNone(value)
            self.assertTrue(math.isfinite(value))
        ci_lower = result.ci_lower_level
        ci_upper = result.ci_upper_level
        if ci_lower is None or ci_upper is None:
            self.fail("expected finite confidence interval bounds")
        self.assertLessEqual(ci_lower, ci_upper)
        self.assertEqual(result.inference_status, "ok")
        self.assertIsNone(result.warning_valid_placebo_count)
        self.assertEqual(result.point_equivalence_status, "matched")
        self.assertEqual(
            result.assignment_applicability, "unverified_external_assignment"
        )
        self.assertGreater(result.seconds, 0.0)

    def test_design_artifact_contains_preperiod_data_only(self) -> None:
        panel = _panel(5, 20260721)
        frame = external_adapters._meridian_geox_frame(panel)
        treated = {str(unit) for unit in external_adapters._treated_ids(panel)}

        design_obj = external_adapters._meridian_geox_analysis_design(
            frame,
            treated,
            panel.treatment_ds,
            len(panel.post_periods),
            0.05,
            20260721,
        )

        self.assertLess(design_obj.data["date"].max(), panel.treatment_ds)

    def test_preserves_point_when_native_inference_has_too_few_placebos(self) -> None:
        panel = _panel(5, 20260721)
        with mock.patch.object(
            external_adapters,
            "_meridian_geox_analyze",
            side_effect=ValueError(
                "Insufficient valid placebo candidates (found 0, required at least 10)"
            ),
        ):
            result = meridian_geox_fit(panel, 0.05, seed=20260721)

        self.assertIsNone(result.error)
        self.assertIsNotNone(result.att_level)
        self.assertTrue(math.isfinite(result.att_level or float("nan")))
        self.assertIsNone(result.ci_lower_level)
        self.assertIsNone(result.ci_upper_level)
        self.assertEqual(result.inference_status, "unavailable_insufficient_placebos")
        self.assertIsNotNone(result.inference_error)
        self.assertIn(
            "Insufficient valid placebo candidates", result.inference_error or ""
        )
        self.assertEqual(
            result.point_equivalence_status,
            "not_checkable_native_inference_unavailable",
        )

    def test_analysis_runs_geox_default_quality_check(self) -> None:
        analysis_result = SimpleNamespace(
            results={geox_api.CELL_1: mock.sentinel.cell},
            excluded_dates=set(),
            excluded_geos=set(),
        )
        with mock.patch.object(
            geox_analysis, "analyze", return_value=analysis_result
        ) as analyze:
            external_adapters._meridian_geox_analyze(
                pd.DataFrame(), mock.sentinel.config
            )

        self.assertEqual(analyze.call_args.args[2], geox_api.QualityCheckConfig())

    def test_point_only_fallback_drops_geox_quality_outlier_dates(self) -> None:
        panel, outlier = _panel_with_outlier_date()
        checked = SimpleNamespace(outlier_dates={outlier})
        with (
            mock.patch.object(
                external_adapters,
                "_meridian_geox_analyze",
                side_effect=ValueError(
                    "Insufficient valid placebo candidates (found 0, required at "
                    "least 10)"
                ),
            ),
            mock.patch.object(
                geox_data_quality,
                "check_analysis_data_quality",
                return_value=checked,
            ) as check,
        ):
            result = meridian_geox_fit(panel, 0.05, seed=20260721)
        frame, config = _geox_inputs(panel)
        kept_level = external_adapters._meridian_geox_point_estimate(
            frame[frame["date"] != outlier], config
        )

        check.assert_called_once()
        self.assertEqual(check.call_args.args[2], geox_api.QualityCheckConfig())
        self.assertTrue(math.isclose(result.att_level or 0.0, kept_level, rel_tol=1e-6))

    def test_a_date_geox_drops_does_not_void_the_fit(self) -> None:
        panel, outlier = _panel_with_outlier_date()
        frame, config = _geox_inputs(panel)
        kept_level = external_adapters._meridian_geox_point_estimate(
            frame[frame["date"] != outlier], config
        )
        lift = len(panel.post_periods) * kept_level
        cell = SimpleNamespace(
            lift=SimpleNamespace(
                point_estimate=lift, lower_bound=lift - 1.0, upper_bound=lift + 1.0
            ),
            percent_lift=SimpleNamespace(
                point_estimate=0.1, lower_bound=0.0, upper_bound=0.2
            ),
        )
        analysis_result = SimpleNamespace(
            results={geox_api.CELL_1: cell},
            excluded_dates={outlier},
            excluded_geos=set(),
        )
        with mock.patch.object(geox_analysis, "analyze", return_value=analysis_result):
            result = meridian_geox_fit(panel, 0.05, seed=20260721)

        self.assertIsNone(result.error)
        self.assertEqual(result.point_equivalence_status, "matched")
        self.assertTrue(math.isclose(result.att_level or 0.0, kept_level, rel_tol=1e-6))

    def test_rejects_too_few_donors_before_candidate_generation(self) -> None:
        panel = _panel(5, 20260721)
        treated = set(panel.df.loc[panel.df[panel.treatment_var] == 1, "unit"])
        controls = set(
            panel.df.loc[panel.df[panel.treatment_var] == 0, "unit"].unique()[:3]
        )
        small_panel = replace(
            panel, df=panel.df[panel.df["unit"].isin(treated | controls)]
        )

        result = meridian_geox_fit(small_panel, 0.05, seed=20260721)

        error = result.error
        if error is None:
            self.fail("expected too few donor geos to fail")
        self.assertIn("at least 4 donor geos", error)

    def test_rejects_short_preperiod_before_candidate_generation(self) -> None:
        panel = _panel(5, 20260721, n_pre=30)

        result = meridian_geox_fit(panel, 0.05, seed=20260721)

        error = result.error
        if error is None:
            self.fail("expected a short pre-period to fail")
        self.assertIn("at least 3 pre-periods per post-period", error)


def _assert_interval(
    test: unittest.TestCase, result: external_adapters.ExtResult
) -> None:
    test.assertIsNone(result.error)
    att, lo, hi, se = (
        result.att_level,
        result.ci_lower_level,
        result.ci_upper_level,
        result.se_level,
    )
    if att is None or lo is None or hi is None or se is None:
        test.fail(f"expected a level effect, interval and SE: {result}")
    test.assertTrue(all(math.isfinite(v) for v in (att, lo, hi, se)))
    test.assertLessEqual(lo, att)
    test.assertLessEqual(att, hi)
    test.assertGreater(se, 0.0)
    test.assertIsNotNone(result.att_pct)


class CausalImpactAdapterTest(unittest.TestCase):
    def test_runs_at_default_niter_and_nseasons(self) -> None:
        panel = _panel(3, 7)
        with mock.patch.object(
            external_adapters, "_run_r_tool", return_value=external_adapters.ExtResult()
        ) as run:
            external_adapters.causalimpact_fit(panel, 0.05)
        _, _, args = run.call_args.args
        self.assertEqual(args[args.index("--mcmc-draws") + 1], "1000")
        self.assertEqual(args[args.index("--seasons") + 1], "1")


class CausalPyPosteriorTest(unittest.TestCase):
    def test_att_rescales_each_draw_and_divides_by_observed_mean(self) -> None:
        """Draw d has standardized gap k_d on every treated cell, so with geo SDs 2 and
        4 its level ATT is 3 k_d and its percent ATT 3 k_d / (100 - 3 k_d)."""
        ks = np.array([1.0, 2.0, 3.0, 5.0])
        y_hat = np.broadcast_to(-ks[None, :, None, None], (1, 4, 2, 2)).copy()
        posterior = {"posterior_predictive": {"y_hat": SimpleNamespace(values=y_hat)}}
        observed = SimpleNamespace(values=np.zeros((2, 2)))
        obj = cast(Any, SimpleNamespace(post_pred=posterior, datapost_treated=observed))
        wide = pd.DataFrame(
            {"a": [7.0, 100.0, 100.0], "b": [9.0, 100.0, 100.0], "c": [1.0, 2.0, 3.0]},
            index=pd.Index([1, 2, 3]),
        )
        stds = pd.Series({"a": 2.0, "b": 4.0, "c": 50.0})
        probs: list[float] = []

        def hdi(draws: np.ndarray, hdi_prob: float) -> np.ndarray:
            probs.append(hdi_prob)
            return np.array([draws.min(), draws.max()])

        az = cast(Any, SimpleNamespace(hdi=hdi))
        out = external_adapters._posterior_effect(
            obj, wide, ["a", "b"], stds, 1, az, 0.9
        )
        pct = 3 * ks / (100.0 - 3 * ks)
        self.assertEqual(out[3:], (8.25, 3.0, 15.0))
        self.assertAlmostEqual(out[0], float(pct.mean()), places=12)
        self.assertEqual(out[1:3], (float(pct.min()), float(pct.max())))
        self.assertEqual(probs, [0.9, 0.9])

    def test_samples_posterior_predictive_when_only_mu_is_cached(self) -> None:
        control = object()
        y_hat = np.array([[[[-1.0]], [[-2.0]]]])
        predict = mock.Mock(
            return_value={
                "posterior_predictive": {"y_hat": SimpleNamespace(values=y_hat)}
            }
        )
        fit = cast(
            Any,
            SimpleNamespace(
                post_pred={"mu": np.zeros_like(y_hat)},
                post_design={"control": control},
                datapost_treated=SimpleNamespace(values=np.zeros((1, 1))),
                model=SimpleNamespace(predict=predict),
            ),
        )
        az = cast(
            Any, SimpleNamespace(hdi=lambda draws, **_: [draws.min(), draws.max()])
        )
        wide = pd.DataFrame({"treated": [10.0]}, index=pd.Index([2]))
        scales = pd.Series({"treated": 2.0})

        result = external_adapters._posterior_effect(
            fit, wide, ["treated"], scales, 1, az, 0.9
        )

        predict.assert_called_once_with(X=control)
        self.assertEqual(result[3:], (3.0, 2.0, 4.0))


@unittest.skipUnless(
    _HAS_MATCHED_MARKETS, "needs matched_markets (not in the benchmarks extra)"
)
class GoogleMMAdapterTest(unittest.TestCase):
    def test_builds_tbr_with_its_defaults_and_reads_it_two_sided(self) -> None:
        """TBR is built with no arguments, so every setting is matched_markets' own,
        and its summary is read two-sided at the run's alpha."""
        real_tbr = tbr.TBR
        calls: list[tuple[tuple[object, ...], dict[str, object]]] = []

        def build(*args: object, **kwargs: object) -> tbr.TBR:
            calls.append((args, kwargs))
            return real_tbr(*args, **kwargs)

        panel = _panel(3, 7)
        with (
            mock.patch.object(tbr, "TBR", side_effect=build),
            mock.patch.object(
                real_tbr, "summary", autospec=True, side_effect=real_tbr.summary
            ) as summary,
        ):
            result = external_adapters.google_mm_fit(panel, 0.1)
        self.assertIsNone(result.error)
        self.assertEqual(calls, [((), {})])
        self.assertEqual(
            summary.call_args.kwargs,
            {"level": 1.0 - 0.1, "threshold": 0.0, "tails": 2, "report": "last"},
        )


class FectAdapterTest(unittest.TestCase):
    def test_marks_only_treated_post_cells_and_forwards_alpha(self) -> None:
        panel = _panel(3, 7)
        with mock.patch.object(
            external_adapters, "_run_r_tool", return_value=external_adapters.ExtResult()
        ) as run:
            external_adapters.fect_fit(panel, 0.1, seed=11)
        wrapper, frame, args = run.call_args.args
        self.assertEqual(wrapper, "run_fect.R")
        self.assertEqual(list(frame.columns), ["id", "time", "Y", "D"])
        t_start, _ = external_adapters._timing(panel)
        treated = frame["id"].isin(external_adapters._treated_ids(panel))
        expected = (treated & (frame["time"] >= t_start)).astype(int)
        self.assertTrue(frame["D"].equals(expected))
        self.assertEqual(int(frame["D"].sum()), 3 * len(panel.post_periods))
        self.assertEqual(args[args.index("--alpha") + 1], "0.1")
        self.assertEqual(args[args.index("--seed") + 1], "11")

    def test_fits_single_and_multi_treated_panels_when_r_has_fect(self) -> None:
        rscript, reason = external_adapters._find_rscript(
            external_adapters._R_PACKAGES["run_fect.R"]
        )
        if rscript is None:
            # No R with fect (as in CI): the row must report it, not crash.
            panel = _panel(1, 1)
            result = external_adapters.fect_fit(panel, 0.05)
            self.assertEqual(result.error, reason)
            self.assertIsNone(result.att_level)
            return
        for n_treated in (1, 3):
            with self.subTest(n_treated=n_treated):
                panel = _panel(n_treated, 20261112)
                result = external_adapters.fect_fit(panel, 0.05, nboots=50, seed=1)
                _assert_interval(self, result)


_ASDID_STUB = (
    "import numpy as np\n"
    "def asdid(Y, n_pre, treat):\n"
    "    return np.array([2.0]), None, None, None\n"
    "def se_placebo(estimator, Y, n_pre, treat, n_placebo, conf, seed):\n"
    "    return 0.5\n"
    "def se_jackknife(Y, n_pre, treat, lambd, omega, donors):\n"
    "    return np.array([0.25])\n"
)


class AzcausalASDIDAdapterTest(unittest.TestCase):
    def _fit_with_file(
        self, name: str, source: str, panel: dgps.Panel | None = None
    ) -> external_adapters.ExtResult:
        if panel is None:
            panel = _panel(3, 20261113)
        with tempfile.TemporaryDirectory() as d:
            path = os.path.join(d, "asdid.py")
            with open(path, "w") as f:
                f.write(source)
            with mock.patch.dict(
                os.environ, {external_adapters.AZCAUSAL_ASDID_ENV: path}
            ):
                return external_adapters.EXTERNAL_FITTERS[name](panel, 0.05, seed=1)

    def test_reports_unavailable_without_snapshot_path(self) -> None:
        panel = _panel(1, 20261113)
        with mock.patch.dict(os.environ, {}, clear=False):
            os.environ.pop(external_adapters.AZCAUSAL_ASDID_ENV, None)
            result = external_adapters.azcausal_asdid_fit(panel, 0.05, seed=1)
        assert result.error is not None
        self.assertTrue(result.error.startswith("AzcausalASDID unavailable"))
        self.assertIsNone(result.att_level)

    def test_reports_unavailable_for_an_unloadable_snapshot(self) -> None:
        result = self._fit_with_file("AzcausalASDID_placebo", "def broken(:\n")
        assert result.error is not None
        self.assertTrue(result.error.startswith("AzcausalASDID unavailable"))

    def test_interval_is_att_plus_minus_z_se_for_each_variance(self) -> None:
        for name, se in (
            ("AzcausalASDID_placebo", 0.5),
            ("AzcausalASDID_jackknife", 0.25),
        ):
            with self.subTest(name=name):
                result = self._fit_with_file(name, _ASDID_STUB)
                self.assertIsNone(result.error)
                self.assertEqual(result.att_level, 2.0)
                self.assertEqual(result.se_level, se)
                lo, hi = result.ci_lower_level, result.ci_upper_level
                assert lo is not None and hi is not None
                self.assertAlmostEqual(lo, 2.0 - 1.959963984540054 * se)
                self.assertAlmostEqual(hi, 2.0 + 1.959963984540054 * se)

    def test_loader_reuses_the_module_for_the_same_path(self) -> None:
        with tempfile.TemporaryDirectory() as d:
            path = os.path.join(d, "asdid.py")
            with open(path, "w") as f:
                f.write(_ASDID_STUB)
            with mock.patch.dict(
                os.environ, {external_adapters.AZCAUSAL_ASDID_ENV: path}
            ):
                first = external_adapters._load_azcausal_asdid()
                self.assertIs(external_adapters._load_azcausal_asdid(), first)

    def test_rejects_post_periods_that_do_not_end_the_panel(self) -> None:
        panel = _panel(3, 20261113)
        panel = replace(panel, post_periods=panel.post_periods[:-1])
        result = self._fit_with_file("AzcausalASDID_placebo", _ASDID_STUB, panel)
        self.assertEqual(
            result.error,
            "AzcausalASDID: post periods must be the panel's final periods",
        )

    def test_records_an_estimator_exception(self) -> None:
        stub = _ASDID_STUB.replace(
            "    return np.array([2.0]), None, None, None\n",
            "    raise RuntimeError('boom')\n",
        )
        result = self._fit_with_file("AzcausalASDID_placebo", stub)
        self.assertEqual(result.error, "AzcausalASDID: RuntimeError: boom")
        self.assertIsNone(result.att_level)

    def test_rejects_a_non_finite_se(self) -> None:
        stub = _ASDID_STUB.replace("    return 0.5\n", "    return float('nan')\n")
        result = self._fit_with_file("AzcausalASDID_placebo", stub)
        self.assertEqual(result.error, "AzcausalASDID: non-finite estimate")


_NEEDS_AZCAUSAL = unittest.skipUnless(
    find_spec("azcausal") is not None, "needs azcausal (not in the benchmarks extra)"
)


class AzcausalSDIDAdapterTest(unittest.TestCase):
    def _panel(self) -> dgps.Panel:
        return _panel(3, 20261113)

    def test_reports_unavailable_without_azcausal(self) -> None:
        with mock.patch.dict(sys.modules, {"azcausal.core.error": None}):
            result = external_adapters.azcausal_sdid_fit(self._panel(), 0.05)
        assert result.error is not None
        self.assertTrue(result.error.startswith("AzcausalSDID unavailable"))

    @_NEEDS_AZCAUSAL
    def test_records_a_fit_exception(self) -> None:
        with mock.patch(
            "azcausal.estimators.panel.sdid.SDID.fit",
            side_effect=RuntimeError("boom"),
        ):
            result = external_adapters.azcausal_sdid_fit(self._panel(), 0.05)
        self.assertEqual(result.error, "AzcausalSDID: RuntimeError: boom")

    @_NEEDS_AZCAUSAL
    def test_reports_a_missing_standard_error(self) -> None:
        with mock.patch("azcausal.estimators.panel.sdid.SDID.error"):
            result = external_adapters.azcausal_sdid_fit(self._panel(), 0.05)
        self.assertEqual(result.error, "AzcausalSDID: ValueError: no standard error")

    @_NEEDS_AZCAUSAL
    def test_rejects_a_non_finite_estimate(self) -> None:
        sdid = "azcausal.estimators.panel.sdid.SDID"
        with mock.patch(f"{sdid}.fit") as mocked_fit, mock.patch(f"{sdid}.error"):
            mocked_fit.return_value.effect.value = float("nan")
            result = external_adapters.azcausal_sdid_fit(self._panel(), 0.05)
        self.assertEqual(result.error, "AzcausalSDID: ValueError: non-finite estimate")

    @_NEEDS_AZCAUSAL
    def test_fits_single_and_multi_treated_panels(self) -> None:
        for n_treated in (1, 3):
            with self.subTest(n_treated=n_treated):
                panel = _panel(n_treated, 20261113)
                for name in ("AzcausalSDID_placebo", "AzcausalSDID_jackknife"):
                    fit = external_adapters.EXTERNAL_FITTERS[name]
                    _assert_interval(self, fit(panel, 0.05, seed=1))


class DiffDiffSDIDAdapterTest(unittest.TestCase):
    def test_fits_single_and_multi_treated_panels(self) -> None:
        for n_treated in (1, 3):
            with self.subTest(n_treated=n_treated):
                panel = _panel(n_treated, 20261112)
                for name in ("DiffDiffSDID_placebo", "DiffDiffSDID_bootstrap"):
                    fit = external_adapters.EXTERNAL_FITTERS[name]
                    _assert_interval(self, fit(panel, 0.05, seed=1))
