# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for `methods.fit_result.FitResult`.

`FitResult` is a read-only snapshot of a fitted model. The estimator suites
(`test_sc_model.py`, `test_sdid_model.py`, `test_snapshots.py`) exercise its
happy path on real fits, but the *degenerate* branches (empty result frames,
missing rows/columns, `None`-returning scalars, the `to_frame`
`NotImplementedError`, the no-inference `summary()` wording) are not reached
that way. Most of this file covers those with lightweight stub models; the
last classes fit small synthetic panels to check detachment, the tidy tables
and the JSON form on every estimator family.
"""

import importlib
import json
import math
import pickle
import warnings
from typing import Any, cast
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd

from ..components import _solvers as solvers
from ..configs import StaggeredCells, StaggeredStudyConfig, StudyConfig
from ..inference.config import inference_to_dict, Placebo
from ..methods import _sdid_estimation, asc_model
from ..methods.asc_model import ASCModel
from ..methods.base import _CollateSpec
from ..methods.did_model import DIDModel
from ..methods.fit_result import FIT_RESULT_SCHEMA_VERSION, FitResult
from ..methods.gsdid_model import GSDIDModel
from ..methods.mean2_model import Mean2Model
from ..methods.regularized import RegularizedSCModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..methods.staggered_sdid_model import StaggeredSDIDModel
from ..utils.constants import (
    AVERAGE_EFFECT,
    ci_col,
    COL_NO_DONORS,
    COL_P_VALUE,
    COL_SE,
    COL_TREATED_UNIT,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_SUMMARY,
    KEY_TIME_WEIGHTS,
    KEY_UNIT_WEIGHTS,
    RELATIVE_EFFECT,
)

_CL = 0.9
_LOWER = ci_col(_CL, "Lower")
_UPPER = ci_col(_CL, "Upper")


class _StubModel:
    """A fully-populated stand-in for a fitted model. Presence of the
    class-level `_COLLATE_SPEC` is what `FitResult.to_frame` keys on, so it is
    declared here to exercise the happy `to_frame` path."""

    _COLLATE_SPEC: _CollateSpec = _CollateSpec(
        rename_main_to_estimate=True,
        include_main_cis=True,
        optional_summary_sources=(("placebo_results", "Placebo Effects "),),
        leading_scalar_cols=((COL_NO_DONORS, "n_donors"),),
        treated_label_col=COL_TREATED_UNIT,
    )

    def __init__(
        self,
        *,
        effects: pd.DataFrame | None = None,
        cis: pd.DataFrame | None = None,
        comparison: pd.DataFrame | None = None,
        placebo: dict[str, Any] | None = None,
        backdating: dict[str, Any] | None = None,
        inference_bounds: dict[str, Any] | None = None,
        confidence_level: float = _CL,
        ci_tails: str = "two",
        n_treated_units: int = 1,
        n_donors: int = 3,
        failures: dict[str, str] | None = None,
    ) -> None:
        self.main_results: dict[str, Any] = (
            {KEY_ESTIMATED_EFFECTS: effects} if effects is not None else {}
        )
        self.inference_failures: dict[str, str] = failures or {}
        if cis is not None:
            self.cis_for_main_effects: pd.DataFrame = cis
        if comparison is not None:
            self.inference_comparison: pd.DataFrame = comparison
        self.placebo_results: dict[str, Any] = placebo or {}
        self.backdating_results: dict[str, Any] = backdating or {}
        self._inference_bounds: dict[str, Any] = inference_bounds or {}
        self.confidence_level: float = confidence_level
        self.ci_tails: str = ci_tails
        self.n_treated_units: int = n_treated_units
        self.n_donors: int = n_donors
        self.treatment_ds: pd.Timestamp | None = None
        self.inference: list[Placebo] | None = None
        self.optimization_library: str = "scipy"


class _BareModel:
    """The minimum surface `FitResult` reads, with everything empty/absent:
    no `cis_for_main_effects`, no `inference_comparison`, no `n_treated_units`
    / `n_donors`, and (crucially) no `_COLLATE_SPEC`."""

    def __init__(self, confidence_level: float = _CL) -> None:
        self.main_results: dict[str, Any] = {}
        self.backdating_results: dict[str, Any] = {}
        self.placebo_results: dict[str, Any] = {}
        self._inference_bounds: dict[str, Any] = {}
        self.confidence_level: float = confidence_level


def _effects_frame() -> pd.DataFrame:
    return pd.DataFrame(
        {"Estimate": [-10.3863, -0.25]},
        index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
    )


def _bounds(**overrides: Any) -> dict[str, Any]:
    """A CLT engine's `compute_bounds` dict, as stored in `_inference_bounds`."""
    bounds: dict[str, Any] = {
        "value": -10.3863,
        "lower_ci": -19.29,
        "upper_ci": -1.48,
        "confidence_level": _CL,
        "method": "clt",
        "se": 5.40,
        "df": 12,
    }
    bounds.update(overrides)
    return bounds


def _cis_frame() -> pd.DataFrame:
    return pd.DataFrame(
        {
            _LOWER: [-19.29, -0.40],
            _UPPER: [-1.48, -0.10],
            COL_SE: [5.40, 0.09],
            COL_P_VALUE: [0.03, 0.03],
        },
        index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
    )


class FitResultHappyPathTest(TestCase):
    def setUp(self) -> None:
        self.loo = pd.Series([0.1, -0.2], index=["minus_a", "minus_b"])
        self.model = _StubModel(
            effects=_effects_frame(),
            cis=_cis_frame(),
            comparison=pd.DataFrame(
                {"method": ["placebo"], "ci_method": ["inversion"]}
            ),
            placebo={KEY_SUMMARY: pd.DataFrame({"x": [1]})},
            backdating={KEY_ESTIMATED_EFFECTS: pd.DataFrame({"x": [1]})},
            inference_bounds={"placebo": {"loo_effects": self.loo}},
        )
        # pyrefly: ignore [bad-argument-type]
        self.fit = FitResult(self.model)

    def test_named_tables_passthrough(self) -> None:
        self.assertFalse(self.fit.effects.empty)
        self.assertFalse(self.fit.cis.empty)
        self.assertFalse(self.fit.comparison.empty)
        self.assertFalse(self.fit.placebo_summary.empty)
        self.assertFalse(self.fit.backdating.empty)

    def test_headline_scalars(self) -> None:
        self.assertAlmostEqual(self.fit.att, -10.3863)
        self.assertAlmostEqual(self.fit.relative_att, -0.25)
        self.assertAlmostEqual(self.fit.lower_ci, -19.29)
        self.assertAlmostEqual(self.fit.upper_ci, -1.48)
        self.assertEqual(self.fit.ci, (-19.29, -1.48))
        self.assertAlmostEqual(self.fit.relative_lower_ci, -0.40)
        self.assertAlmostEqual(self.fit.relative_upper_ci, -0.10)
        self.assertEqual(self.fit.relative_ci, (-0.40, -0.10))
        se, rel_se, p = self.fit.se, self.fit.relative_se, self.fit.p_value
        self.assertIsNotNone(se)
        self.assertIsNotNone(rel_se)
        self.assertIsNotNone(p)
        self.assertAlmostEqual(se, 5.40)
        self.assertAlmostEqual(rel_se, 0.09)
        self.assertAlmostEqual(p, 0.03)

    def test_metadata_scalars(self) -> None:
        self.assertEqual(self.fit.confidence_level, _CL)
        self.assertEqual(self.fit.n_treated_units, 1)
        self.assertEqual(self.fit.n_donors, 3)
        self.assertEqual(self.fit.method, "placebo")
        self.assertEqual(self.fit.ci_method, "inversion")

    def test_loo_effects_returns_first_bounds_vector(self) -> None:
        pd.testing.assert_series_equal(self.fit.loo_effects, self.loo)

    def test_to_frame_forwards_treated_label(self) -> None:
        out = self.fit.to_frame(treated_label="GEO_42")
        self.assertEqual(
            list(out.columns[:3]), [COL_TREATED_UNIT, COL_NO_DONORS, "Effect"]
        )
        self.assertEqual(out.loc[0, COL_TREATED_UNIT], "GEO_42")
        self.assertIn("Placebo Effects x", out.columns)
        self.assertIn("[Backdating] x", out.columns)

    def test_summary_and_str(self) -> None:
        summary = self.fit.summary()
        self.assertIn("ATT = -10.3863", summary)
        self.assertIn("90% CI", summary)
        self.assertIn("(placebo/inversion)", summary)
        self.assertTrue(summary.endswith("  significant"), summary)
        self.assertEqual(str(self.fit), summary)
        # pyrefly: ignore [bad-argument-type]
        self.assertIn("97.5% CI", FitResult(_BareModel(0.975)).summary())


class FitResultDegenerateTest(TestCase):
    """The empty/absent-state branches: a bare model with no results."""

    def setUp(self) -> None:
        # pyrefly: ignore [bad-argument-type]
        self.fit = FitResult(_BareModel())

    def test_tables_are_empty(self) -> None:
        self.assertTrue(self.fit.effects.empty)
        self.assertTrue(self.fit.cis.empty)
        self.assertTrue(self.fit.comparison.empty)
        self.assertTrue(self.fit.placebo_summary.empty)
        self.assertTrue(self.fit.backdating.empty)
        self.assertTrue(self.fit.loo_effects.empty)

    def test_point_estimates_are_nan(self) -> None:
        self.assertTrue(math.isnan(self.fit.att))
        self.assertTrue(math.isnan(self.fit.relative_att))
        self.assertTrue(math.isnan(self.fit.lower_ci))
        self.assertTrue(math.isnan(self.fit.upper_ci))

    def test_optional_scalars_are_none(self) -> None:
        self.assertIsNone(self.fit.se)
        self.assertIsNone(self.fit.relative_se)
        self.assertIsNone(self.fit.p_value)
        self.assertIsNone(self.fit.n_treated_units)
        self.assertIsNone(self.fit.n_donors)

    def test_method_labels_are_empty_strings(self) -> None:
        self.assertEqual(self.fit.method, "")
        self.assertEqual(self.fit.ci_method, "")

    def test_is_significant_none_without_inference(self) -> None:
        self.assertIsNone(self.fit.is_significant)

    def test_to_frame_raises_without_collate_spec(self) -> None:
        with self.assertRaisesRegex(NotImplementedError, "collated export"):
            self.fit.to_frame()

    def test_summary_reports_no_inference(self) -> None:
        summary = self.fit.summary()
        self.assertIn("no inference", summary)
        self.assertTrue(summary.endswith("  significance not assessed"), summary)
        self.assertIn("CI  (no inference)", summary)


class FitResultInferenceResultTest(TestCase):
    """`inference_result` / `degrees_of_freedom`, which read the *first*
    `_inference_bounds` entry: the headline engine, since the store is keyed by
    spec in selection order and holds only the specs that succeeded."""

    def _fit(self, bounds_by_label: dict[str, Any]) -> FitResult:
        # pyrefly: ignore [bad-argument-type]
        return FitResult(_StubModel(inference_bounds=bounds_by_label))

    def test_ci_tails_follows_the_engine_not_the_model(self) -> None:
        """The CI accessors rebuild the column label that `_bounds_to_ci_frame`
        wrote from the BOUNDS DICT, so both must read one source. An engine that
        records no sidedness (placebo's `_inversion_bounds`, conformal) reads
        as two-sided here, matching the two-sided headers its frame actually
        carries. Keying off the model instead would look up a label the frame
        does not have, and `_ci_cell` answers that with NaN rather than
        raising, silently emptying the headline interval."""
        unrecorded = {
            "value": 1.0,
            "lower_ci": 0.5,
            "upper_ci": 1.5,
            "confidence_level": 0.9,
            "method": "inversion",
        }
        model = _StubModel(ci_tails="upper", inference_bounds={"placebo": unrecorded})
        # pyrefly: ignore [bad-argument-type]
        fit = FitResult(model)
        self.assertEqual(fit.ci_tails, "two")

    def test_ci_tails_survives_an_unparseable_bounds_entry(self) -> None:
        """A CI accessor must never raise. `InferenceResult.from_bounds` rejects
        a dict missing a core key, so this property reads the raw dict directly;
        an entry carrying only extras resolves to two-sided, which is what
        `_bounds_to_ci_frame` labels such a frame with anyway."""
        # pyrefly: ignore [bad-argument-type]
        fit = FitResult(_StubModel(inference_bounds={"jk": {"loo_effects": [1.0]}}))
        self.assertEqual(fit.ci_tails, "two")

    def test_ci_tails_falls_back_to_the_model_when_no_engine_ran(self) -> None:
        """DID / Mean 2.0 / Staggered label their own frames from the model, so
        with no engine the model IS the recorded source."""
        # pyrefly: ignore [bad-argument-type]
        fit = FitResult(_StubModel(ci_tails="upper"))
        self.assertEqual(fit.ci_tails, "upper")

    def test_reads_the_headline_entry_not_a_later_one(self) -> None:
        fit = self._fit(
            {
                "placebo": _bounds(),
                "jackknife": _bounds(se=9.9, df=38),
            }
        )
        result = fit.inference_result
        if result is None:
            self.fail("expected a headline inference result")
        self.assertEqual(result.name, "placebo")
        self.assertAlmostEqual(result.value, -10.3863)
        self.assertEqual(result.ci, (-19.29, -1.48))
        self.assertAlmostEqual(result.extras["se"], 5.40)
        self.assertEqual(fit.degrees_of_freedom, 12)

    def test_none_when_no_engine_produced_bounds(self) -> None:
        # `inference=[]`, or every selected engine soft-failed.
        # pyrefly: ignore [bad-argument-type]
        fit = FitResult(_BareModel())
        self.assertIsNone(fit.inference_result)
        self.assertIsNone(fit.degrees_of_freedom)

    def test_degrees_of_freedom_none_when_engine_reports_none(self) -> None:
        # Conformal / test-inversion carry neither `se` nor `df`; the result
        # object still exists, so absent df must not read as no inference.
        bounds = _bounds(method="inversion")
        del bounds["se"], bounds["df"]
        fit = self._fit({"placebo[inversion]": bounds})
        self.assertIsNotNone(fit.inference_result)
        self.assertIsNone(fit.degrees_of_freedom)

    def test_none_bounds_reach_the_accessor_as_nan(self) -> None:
        # The placebo inversion's empty-acceptance-region case returns `None`
        # bounds; reading them through the accessor must not raise.
        fit = self._fit({"placebo[inversion]": _bounds(lower_ci=None, upper_ci=None)})
        result = fit.inference_result
        if result is None:
            self.fail("expected a headline inference result")
        self.assertTrue(math.isnan(result.lower_ci))
        self.assertTrue(math.isnan(result.upper_ci))


class FitResultPartialFrameTest(TestCase):
    """Non-empty frames that are *missing* a requested row or column: distinct
    from the all-empty case: these exercise the `row not in index` /
    `col not in columns` guards in `_effect` / `_ci_cell`."""

    def test_missing_relative_row_yields_nan_relative_att(self) -> None:
        effects = pd.DataFrame({"Estimate": [1.5]}, index=pd.Index([AVERAGE_EFFECT]))
        # pyrefly: ignore [bad-argument-type]
        fit = FitResult(_StubModel(effects=effects))
        self.assertAlmostEqual(fit.att, 1.5)
        self.assertTrue(math.isnan(fit.relative_att))

    def test_missing_se_column_yields_none_se(self) -> None:
        cis = pd.DataFrame(
            {_LOWER: [-1.0], _UPPER: [3.0]}, index=pd.Index([AVERAGE_EFFECT])
        )
        # pyrefly: ignore [bad-argument-type]
        fit = FitResult(_StubModel(cis=cis))
        self.assertAlmostEqual(fit.lower_ci, -1.0)
        self.assertIsNone(fit.se)
        self.assertIsNone(fit.p_value)


class FitResultSnapshotTest(TestCase):
    """A result is a copy: later changes to the model must not reach it."""

    def test_in_place_and_reassigned_model_state_do_not_reach_the_result(
        self,
    ) -> None:
        model = _StubModel(effects=_effects_frame(), cis=_cis_frame())
        # pyrefly: ignore [bad-argument-type]
        fit = FitResult(model)
        model.main_results[KEY_ESTIMATED_EFFECTS].iloc[0, 0] = 99.0
        model.cis_for_main_effects = pd.DataFrame()
        model.n_donors = 40
        self.assertAlmostEqual(fit.att, -10.3863)
        self.assertEqual(fit.ci, (-19.29, -1.48))
        self.assertEqual(fit.n_donors, 3)

    def test_to_frame_does_not_rename_the_snapshot(self) -> None:
        # pyrefly: ignore [bad-argument-type]
        fit = FitResult(_StubModel(effects=_effects_frame(), cis=_cis_frame()))
        fit.to_frame()
        self.assertAlmostEqual(fit.att, -10.3863)
        self.assertEqual(list(fit.effects.columns), ["Estimate"])


class FitResultTidyTablesTest(TestCase):
    def setUp(self) -> None:
        dates = pd.date_range("2024-01-01", periods=4, name="ds")
        model = _StubModel(effects=_effects_frame())
        model.main_results.update(
            {
                KEY_OBSERVED: pd.DataFrame({"y": [1.0, 2.0, 3.0, 4.0]}, index=dates),
                KEY_PREDICTED: pd.DataFrame({"y": [1.0, 2.5, 2.0, 2.0]}, index=dates),
                KEY_UNIT_WEIGHTS: pd.Series({"Intercept": 0.1, "a": 0.7, "b": 0.3}),
                KEY_TIME_WEIGHTS: pd.Series({dates[0]: 0.4, dates[1]: 0.6}),
            }
        )
        model.treatment_ds = dates[2]
        # pyrefly: ignore [bad-argument-type]
        self.fit = FitResult(model)

    def test_weights_are_long_by_axis(self) -> None:
        weights = self.fit.weights
        self.assertEqual(list(weights.columns), ["axis", "key", "weight"])
        self.assertEqual(list(weights["axis"]), ["unit"] * 3 + ["time"] * 2)
        self.assertAlmostEqual(weights.loc[1, "weight"], 0.7)

    def test_effect_path_is_observed_minus_predicted_with_post_flag(self) -> None:
        path = self.fit.effect_path
        self.assertEqual(list(path["effect"]), [0.0, -0.5, 1.0, 2.0])
        self.assertEqual(list(path["post"]), [False, False, True, True])
        self.assertEqual(set(path["series"]), {"y"})

    def test_inference_table_keeps_failures_and_draw_counts(self) -> None:
        bounds = _bounds(attempts=12, rejected_draws=2, invalid_draw_rate=2 / 12)
        model = _StubModel(
            inference_bounds={"bootstrap": bounds},
            failures={
                "jackknife": "LinAlgError: singular",
                "conformal": "not run: not valid for SDIDModel at n_treated=1",
            },
        )
        # pyrefly: ignore [bad-argument-type]
        table = FitResult(model).inference_table.set_index("engine")
        self.assertEqual(table.loc["bootstrap", "status"], "succeeded")
        self.assertEqual(table.loc["bootstrap", "attempts"], 12)
        self.assertEqual(table.loc["bootstrap", "rejected_draws"], 2)
        self.assertEqual(table.loc["jackknife", "status"], "failed")
        self.assertEqual(table.loc["jackknife", "reason"], "LinAlgError: singular")
        self.assertEqual(table.loc["conformal", "status"], "not_run")


class FitResultJsonTest(TestCase):
    """`null` is unavailable, `"Infinity"` / `"-Infinity"` unbounded; never a bare NaN."""

    def _strict_loads(self, text: str) -> dict[str, Any]:
        def reject(token: str) -> None:
            raise AssertionError(f"non-finite JSON number {token}")

        return json.loads(text, parse_constant=reject)

    def test_unbounded_and_unavailable_are_distinguishable(self) -> None:
        lower, upper = ci_col(_CL, "Lower", "upper"), ci_col(_CL, "Upper", "upper")
        cis = pd.DataFrame(
            {lower: [float("-inf")], upper: [-1.48], COL_SE: [float("nan")]},
            index=pd.Index([AVERAGE_EFFECT]),
        )
        model = _StubModel(
            effects=_effects_frame(),
            cis=cis,
            inference_bounds={
                "placebo": _bounds(lower_ci=float("-inf"), ci_tails="upper")
            },
        )
        # pyrefly: ignore [bad-argument-type]
        payload = self._strict_loads(FitResult(model).to_json())
        headline = payload["headline"]
        self.assertEqual(headline["lower_ci"], "-Infinity")
        self.assertEqual(headline["upper_ci"], -1.48)
        self.assertIsNone(headline["se"])
        self.assertIsNone(headline["relative_lower_ci"])
        self.assertEqual(payload["schema_version"], FIT_RESULT_SCHEMA_VERSION)
        self.assertEqual(payload["tables"]["inference"][0]["lower_ci"], "-Infinity")

    def test_provenance_records_versions_specs_and_seeds(self) -> None:
        model = _StubModel(effects=_effects_frame())
        model.inference = [Placebo(ci_method="clt", seed=7)]
        # pyrefly: ignore [bad-argument-type]
        provenance = FitResult(model).to_dict()["provenance"]
        self.assertEqual(provenance["estimator"], "_StubModel")
        self.assertEqual(provenance["inference_routing"], "requested")
        self.assertEqual(provenance["seeds"], {"placebo": 7})
        self.assertEqual(provenance["solver"], {"optimization_library": "scipy"})
        self.assertEqual(provenance["library_versions"]["pandas"], pd.__version__)


class FitResultPickleTest(TestCase):
    def test_round_trip_within_a_version(self) -> None:
        # pyrefly: ignore [bad-argument-type]
        fit = FitResult(_StubModel(effects=_effects_frame(), cis=_cis_frame()))
        restored = pickle.loads(pickle.dumps(fit))
        self.assertEqual(restored.to_dict(), fit.to_dict())

    def test_other_schema_version_is_refused(self) -> None:
        # pyrefly: ignore [bad-argument-type]
        fit = FitResult(_StubModel(effects=_effects_frame()))
        for version in (
            FIT_RESULT_SCHEMA_VERSION - 1,
            FIT_RESULT_SCHEMA_VERSION + 1,
        ):
            state = dict(fit.__dict__, _schema_version=version)
            with (
                self.subTest(schema_version=version),
                self.assertRaisesRegex(ValueError, "persist `to_json\\(\\)`"),
            ):
                FitResult.__new__(FitResult).__setstate__(state)

    def test_pre_snapshot_result_holding_its_model_is_refused(self) -> None:
        with self.assertRaisesRegex(ValueError, "schema version None"):
            FitResult.__new__(FitResult).__setstate__({"_model": object()})


_TREATMENT_DS = cast(pd.Timestamp, pd.Timestamp("2024-01-15"))


def _study(
    n_treated: int, lift: float = 3.0, aggregation_method: str | None = None
) -> StudyConfig:
    rng = np.random.default_rng(0)
    rows: list[dict[str, object]] = []
    for unit in range(n_treated + 8):
        treated = unit < n_treated
        for day in range(20):
            date = pd.Timestamp("2024-01-01") + pd.Timedelta(days=day)
            effect = lift if treated and date >= _TREATMENT_DS else 0.0
            rows.append(
                {
                    "unit": f"u{unit}",
                    "ds": date,
                    "y": 50.0 + 5.0 * unit + 0.5 * day + rng.normal() + effect,
                    "treated": int(treated),
                }
            )
    return StudyConfig(
        panel=pd.DataFrame(rows),
        outcome_var="y",
        unit_id_var="unit",
        date_var="ds",
        treatment_var="treated",
        treatment_ds=_TREATMENT_DS,
        aggregation_method=aggregation_method,
    )


class FitResultAggregationTest(TestCase):
    def test_records_the_study_aggregation_and_says_so_in_the_summary(self) -> None:
        for method, note in (
            (None, []),
            ("mean", ["2 treated units averaged into one (mean)"]),
            ("sum", ["2 treated units summed into one (sum)"]),
        ):
            with self.subTest(method=method):
                model = DIDModel(verbose=False, do_backdating=False)
                result = model.fit(study=_study(2, aggregation_method=method)).result()
                headline = result.to_dict()["headline"]
                self.assertEqual(
                    (result.aggregation_method, result.n_treated_before_aggregation),
                    (method, 2),
                )
                self.assertEqual(
                    (
                        headline["aggregation_method"],
                        headline["n_treated_before_aggregation"],
                    ),
                    (method, 2),
                )
                self.assertEqual(result.summary().splitlines()[1:], note)

    def test_a_result_pickled_without_the_fields_loads(self) -> None:
        result = (
            DIDModel(verbose=False, do_backdating=False).fit(study=_study(2)).result()
        )
        del vars(result._state)["aggregation_method"]
        del vars(result._state)["n_treated_before_aggregation"]
        restored = pickle.loads(pickle.dumps(result))
        self.assertEqual(
            (restored.aggregation_method, restored.n_treated_before_aggregation),
            (None, None),
        )


class FitResultRealFitTest(TestCase):
    """Every estimator family: a refit leaves an earlier result unchanged, and
    `to_json` is strict JSON."""

    def _check(
        self, model: SCModel | SDIDModel | DIDModel | Mean2Model, n_treated: int
    ) -> FitResult:
        model.fit(study=_study(n_treated))
        first = model.result()
        pd.testing.assert_frame_equal(first.to_frame(), model.collate_results())
        before = first.to_json()
        model.fit(study=_study(n_treated, lift=30.0))
        self.assertNotAlmostEqual(model.result().att, first.att, places=3)
        self.assertEqual(first.to_json(), before)
        json.loads(before, parse_constant=lambda token: self.fail(token))
        return first

    def test_sc(self) -> None:
        model = SCModel(
            inference=[Placebo(ci_method="clt")], verbose=False, print_weights=False
        )
        fit = self._check(model, n_treated=1)
        self.assertFalse(fit.weights.empty)
        self.assertEqual(len(fit.effect_path), 20)
        self.assertEqual(int(fit.effect_path["post"].sum()), 6)
        self.assertEqual(fit.inference_table.loc[0, "status"], "succeeded")

    def test_sdid(self) -> None:
        model = SDIDModel(
            inference=[Placebo(ci_method="clt")], verbose=False, print_weights=False
        )
        fit = self._check(model, n_treated=3)
        self.assertEqual(set(fit.weights["axis"]), {"unit", "time"})
        self.assertFalse(fit.effect_path.empty)

    def test_default_routing_records_the_default_specs_that_ran(self) -> None:
        cases = (
            (SCModel, 1, {"name": "placebo", "seed": 0}),
            (
                SDIDModel,
                3,
                {
                    "name": "bootstrap",
                    "iterations": 100,
                    "seed": 0,
                    "freeze_regularization": True,
                },
            ),
        )
        for model_class, n_treated, pinned in cases:
            with self.subTest(model_class.__name__):
                model = model_class(
                    do_backdating=False, verbose=False, print_weights=False
                )
                model.fit(study=_study(n_treated))
                defaults = model.default_inference_specs(
                    model.n_treated_units, model.n_donors
                )
                text = model.result().to_json()
                provenance = json.loads(
                    text, parse_constant=lambda token: self.fail(token)
                )["provenance"]
                specs = provenance["inference_specs"]

                self.assertEqual(provenance["inference_routing"], "default")
                self.assertEqual(
                    specs,
                    [{"label": s.label, **inference_to_dict(s)} for s in defaults],
                )
                self.assertEqual({key: specs[0][key] for key in pinned}, pinned)
                self.assertEqual(
                    provenance["seeds"], {defaults[0].label: pinned["seed"]}
                )

    def test_default_routing_leaves_out_specs_dropped_as_invalid(self) -> None:
        model = SCModel(
            do_permutation_test=True,
            do_backdating=False,
            verbose=False,
            print_weights=False,
        )
        valid_for_shape = model._spec_valid_for_shape
        with patch.object(
            model,
            "_spec_valid_for_shape",
            side_effect=lambda spec: spec.name != "permutation"
            and valid_for_shape(spec),
        ):
            model.fit(study=_study(1))
        specs = model.result().provenance["inference_specs"]

        self.assertEqual([spec["name"] for spec in specs], ["placebo"])

    def test_did(self) -> None:
        self._check(DIDModel(verbose=False, do_backdating=False), n_treated=3)

    def test_mean2(self) -> None:
        self._check(Mean2Model(verbose=False, do_backdating=False), n_treated=3)

    def test_staggered_sdid(self) -> None:
        def fit(lift: float) -> FitResult:
            rows = _study(3, lift=lift).panel.assign(
                first_treat=lambda df: df["treated"].map({1: _TREATMENT_DS, 0: None})
            )
            study = StaggeredStudyConfig(
                panel=rows.drop(columns="treated"),
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
                treatment_ds_var="first_treat",
            )
            model.fit(study=study, cells=StaggeredCells.common_pool(study=study))
            return model.result()

        model = StaggeredSDIDModel(
            inference=[],
            cv_for_regularization=False,
            use_time_weights=False,
            verbose=False,
        )
        first = fit(lift=3.0)
        before = first.to_json()
        self.assertNotAlmostEqual(fit(lift=30.0).att, first.att, places=3)
        self.assertEqual(first.to_json(), before)
        self.assertFalse(first.weights.empty)
        self.assertFalse(first.effect_path.empty)
        json.loads(before, parse_constant=lambda token: self.fail(token))


class FitResultFinalSolverTest(TestCase):
    """`final_solver` names the solver behind the main fit's weights, and is not part
    of `to_dict()`."""

    def _fit(self, model: Any) -> FitResult:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            return model.fit(study=_study(1)).result()

    def test_the_first_solver_and_each_fallback(self) -> None:
        cvxpy = importlib.import_module("cvxpy")
        real_solve = cvxpy.Problem.solve

        def no_clarabel(problem: Any, *args: Any, **kwargs: Any) -> Any:
            if kwargs.get("solver") == "CLARABEL":
                raise cvxpy.error.SolverError("CLARABEL down")
            return real_solve(problem, *args, **kwargs)

        quiet = {"verbose": False, "inference": [], "do_backdating": False}
        self.assertEqual(self._fit(SCModel(**quiet)).final_solver, "CLARABEL")
        with patch.object(cvxpy.Problem, "solve", no_clarabel):
            self.assertEqual(self._fit(SCModel(**quiet)).final_solver, "OSQP")
            self.assertEqual(self._fit(SDIDModel(**quiet)).final_solver, "OSQP")
        scipy = SCModel(optimization_library="scipy", **quiet)
        self.assertEqual(self._fit(scipy).final_solver, "SLSQP")
        with patch.object(
            solvers, "minimize", side_effect=_failing_slsqp(solvers.minimize)
        ):
            fitted = self._fit(SCModel(optimization_library="scipy", **quiet))
        self.assertEqual(fitted.final_solver, "trust-constr")

    def test_inference_refits_and_unweighted_models_leave_it(self) -> None:
        cvxpy = importlib.import_module("cvxpy")
        model = SCModel(verbose=False, inference=[Placebo(ci_method="clt")])
        real_solve = cvxpy.Problem.solve
        calls = {"n": 0}

        def clarabel_only_first(problem: Any, *args: Any, **kwargs: Any) -> Any:
            calls["n"] += 1
            if calls["n"] > 1 and kwargs.get("solver") == "CLARABEL":
                raise cvxpy.error.SolverError("CLARABEL down after the main fit")
            return real_solve(problem, *args, **kwargs)

        with patch.object(cvxpy.Problem, "solve", clarabel_only_first):
            fitted = self._fit(model)

        self.assertEqual(fitted.final_solver, "CLARABEL")
        self.assertIsNone(self._fit(DIDModel(verbose=False)).final_solver)
        quiet = {"verbose": False, "inference": [], "do_backdating": False}
        for model in (ASCModel(**quiet), GSDIDModel(**quiet)):
            with self.subTest(type(model).__name__):
                self.assertEqual(self._fit(model).final_solver, "CLARABEL")
        self.assertIn(
            self._fit(RegularizedSCModel(**quiet)).final_solver, ("ElasticNet", "Ridge")
        )

    def test_a_fallback_before_the_main_fit_does_not_stick(self) -> None:
        real_check = SCModel._check_and_set_scipy_solver

        def fallback_first(model: Any, *args: Any, **kwargs: Any) -> Any:
            # As a cross-validation solve that left CLARABEL would record it.
            solvers._record_solver("OSQP", True)
            return real_check(model, *args, **kwargs)

        quiet = {"verbose": False, "inference": [], "do_backdating": False}
        with patch.object(SCModel, "_check_and_set_scipy_solver", fallback_first):
            fitted = self._fit(SCModel(**quiet))

        self.assertEqual(fitted.final_solver, "CLARABEL")

    def test_a_fallback_in_asc_penalty_cv_does_not_stick(self) -> None:
        real_cv = asc_model._cross_validate_aug_lambda

        def cv_with_fallback(*args: Any, **kwargs: Any) -> Any:
            # As a penalty-CV solve that left CLARABEL would record it.
            solvers._record_solver("OSQP", True)
            return real_cv(*args, **kwargs)

        quiet = {"verbose": False, "inference": [], "do_backdating": False}
        with patch.object(asc_model, "_cross_validate_aug_lambda", cv_with_fallback):
            fitted = self._fit(ASCModel(**quiet))

        self.assertEqual(fitted.final_solver, "CLARABEL")

    def test_a_fallback_in_sdid_penalty_cv_does_not_stick(self) -> None:
        real_cv = _sdid_estimation._runCVforUnitRegularization

        def cv_with_fallback(*args: Any, **kwargs: Any) -> Any:
            # As a penalty-CV solve that left CLARABEL would record it.
            solvers._record_solver("OSQP", True)
            return real_cv(*args, **kwargs)

        quiet = {"verbose": False, "inference": [], "do_backdating": False}
        with patch.object(
            _sdid_estimation, "_runCVforUnitRegularization", cv_with_fallback
        ):
            fitted = self._fit(SDIDModel(**quiet))

        self.assertEqual(fitted.final_solver, "CLARABEL")


def _failing_slsqp(minimize: Any) -> Any:
    """`minimize` with every SLSQP run reported as failed, and trust-constr runs
    reported as converged, so the main fit falls back once."""

    def run(*args: Any, **kwargs: Any) -> Any:
        result = minimize(*args, **kwargs)
        result.success = kwargs.get("method") != "SLSQP"
        result.message = "forced"
        return result

    return run
