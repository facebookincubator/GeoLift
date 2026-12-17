# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for `PlaceboInference.compute_bounds`.

Donors-only falsification engine with three CI methods (clt / quantile /
inversion) and two test statistics (studentized_residual / mspe_ratio).
Routing is by the estimator's `supported_ci_methods` capability flag."""

import logging
import math
from pathlib import Path
from typing import Any, Callable, cast
from unittest import skipUnless, TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd
from numpy.random.bit_generator import SeedSequence

from ..components import _solvers
from ..configs import StudyConfig
from ..datasets import load_abadie_et_al_2010
from ..exceptions import InferenceWarning, SCMToolsWarning
from ..inference._test_inversion import rank_inversion_radius
from ..inference.config import Permutation, Placebo
from ..inference.permutation import PermutationInference
from ..inference.placebo import (
    _floor_rmspe,
    _STUDENTIZED_RMSPE_FLOOR_FRAC,
    PlaceboInference,
)
from ..methods.asc_model import ASCModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..utils.constants import (
    AVERAGE_EFFECT,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    PRE_PERIOD_MSPE,
    TREATED_COL,
)
from ..utils.main import REPORT_LOGGER_NAME
from ..utils.sc_objectives import compute_mspe_ratio


def _make_panel(
    n_units: int,
    n_periods: int,
    treatment_period: int,
    treated: bool,
    treatment_effect: float = 0.0,
    seed: int = 0,
) -> pd.DataFrame:
    """Balanced panel suitable for SCModel and SDIDModel fits: stationary unit
    FE + linear trend + small noise; treated units get an additive
    `treatment_effect` starting at `treatment_period`."""
    rng = np.random.RandomState(seed)
    rows = []
    for i in range(n_units):
        unit_fe = rng.normal(0, 1)
        for t in range(n_periods):
            y = unit_fe + 0.5 * t + rng.normal(0, 0.1)
            if treated and t >= treatment_period:
                y += treatment_effect
            rows.append(
                {
                    "unit_id": f"{'T' if treated else 'C'}_{i}",
                    "ds": pd.Timestamp("2024-01-01") + pd.Timedelta(days=t),
                    "y": y,
                }
            )
    return pd.DataFrame(rows)


_SC_PATCHES = [
    patch.object(logging.getLogger(REPORT_LOGGER_NAME), "disabled", True),
]

_SDID_PATCHES = [
    patch.object(logging.getLogger(REPORT_LOGGER_NAME), "disabled", True),
    patch.object(_solvers, "_print_weights"),
]


def _apply(patches: list[Any]) -> Callable[[Callable[..., Any]], Callable[..., Any]]:
    def decorator(func: Callable[..., Any]) -> Callable[..., Any]:
        for p in reversed(patches):
            func = p(func)
        return func

    return decorator


def _fit_sc(
    df_treated: pd.DataFrame,
    df_donor: pd.DataFrame,
    treatment_ds: pd.Timestamp,
    *,
    method: str = "lasso",
    fit_intercept: bool = True,
    confidence_level: float = 0.95,
) -> SCModel:
    model = SCModel(
        method=method,
        fit_intercept=fit_intercept,
        confidence_level=confidence_level,
        verbose=False,
        do_backdating=False,
        do_placebo_analysis=True,
        do_permutation_test=False,
        remove_outliers=False,
    )
    model.fit(
        df_treated=df_treated,
        df_donor=df_donor,
        outcome_var="y",
        covariates=[],
        date_var="ds",
        unit_id_var="unit_id",
        treatment_ds=treatment_ds,
    )
    return model


def _treated_pre_rmspe(model: SCModel) -> float:
    mspe = compute_mspe_ratio(
        observed=model.main_results[KEY_OBSERVED],
        predicted=model.main_results[KEY_PREDICTED],
        treatment_ds=model.treatment_ds,
    )
    return float(np.sqrt(mspe.loc[PRE_PERIOD_MSPE].iloc[0]))


def _att(model: SCModel) -> float:
    return float(
        model.main_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT, TREATED_COL]
    )


class PlaceboComputeBoundsValidationTest(TestCase):
    """Argument validation fails fast at the call site."""

    def test_invalid_method_raises(self) -> None:
        model = object.__new__(SCModel)  # no fit needed; validation is first
        with self.assertRaisesRegex(ValueError, "Invalid method"):
            PlaceboInference().compute_bounds(model, method="bogus")  # type: ignore[arg-type]

    def test_invalid_metric_raises(self) -> None:
        model = object.__new__(SCModel)
        with self.assertRaisesRegex(ValueError, "Invalid metric"):
            PlaceboInference().compute_bounds(model, metric="bogus")  # type: ignore[arg-type]


class PlaceboSCMethodsTest(TestCase):
    """SC supports the full clt / quantile / inversion matrix."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-11"))
        self.df_treated = _make_panel(1, 20, 10, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(6, 20, 10, False, seed=99)

    @_apply(_SC_PATCHES)
    def test_clt_studentized_se_matches_closed_form(self, *_mocks: Any) -> None:
        """SC clt studentizes each donor effect by its own pre-period RMSPE,
        takes the cross-donor SD, and rescales to outcome units by the treated
        unit's pre-period RMSPE. Cross-checked against the donor distribution
        the engine consumes."""
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        inf = PlaceboInference()

        per_iter = inf._dispatch(model, inf._generate_subsets(model))
        donor_eff = per_iter[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT]
        # floor_frac=0.0 on both sides to check the raw studentized closed form;
        # the RMSPE-floor behavior is covered in PlaceboStudentizedFloorTest.
        donor_pre_rmspe = inf._donor_pre_rmspe_for(model, per_iter, 0.0)
        studentized = donor_eff.values / donor_pre_rmspe.values
        expected_se = float(np.std(studentized, ddof=1)) * _treated_pre_rmspe(model)

        result = inf.compute_bounds(
            model, method="clt", studentized_rmspe_floor_frac=0.0
        )
        self.assertEqual(result["method"], "clt")
        self.assertEqual(result["metric"], "studentized_residual")
        self.assertEqual(result["df"], len(model.donor_columns) - 1)
        self.assertAlmostEqual(result["se"], expected_se, places=9)
        # Symmetric about att.
        att = _att(model)
        self.assertAlmostEqual(result["value"], att, places=12)
        self.assertAlmostEqual(
            result["upper_ci"] - att, att - result["lower_ci"], places=9
        )

    @_apply(_SC_PATCHES)
    def test_quantile_inverts_donor_percentiles_around_att(self, *_mocks: Any) -> None:
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        inf = PlaceboInference()
        per_iter = inf._dispatch(model, inf._generate_subsets(model))
        donor_eff = per_iter[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].values
        att = _att(model)
        n = donor_eff.size
        alpha = 1.0 - model.confidence_level

        result = inf.compute_bounds(model, method="quantile")
        self.assertEqual(result["method"], "quantile")
        self.assertIsNone(result["metric"])
        # EXACT absolute-rank inversion, `att +/- r`, NOT an interpolated
        # percentile: `np.quantile` cannot express the discreteness of the rank
        # test whose p-value is reported beside this interval. With `n` donors
        # the smallest attainable p is `1 / (n + 1)`; at or above `alpha` no
        # `tau0` is rejected and both bounds are infinite.
        if 1.0 / (n + 1) >= alpha:
            self.assertEqual(result["lower_ci"], float("-inf"))
            self.assertEqual(result["upper_ci"], float("inf"))
        else:
            k = max(1, math.ceil(alpha * (n + 1) - 1.0 - 1e-9))
            radius = float(np.sort(np.abs(donor_eff))[::-1][k - 1])
            self.assertAlmostEqual(result["lower_ci"], att - radius, places=12)
            self.assertAlmostEqual(result["upper_ci"], att + radius, places=12)

    @_apply(_SC_PATCHES)
    def test_quantile_reports_raw_rank_p_value(self, *_mocks: Any) -> None:
        """`quantile` carries the two-sided raw-effect rank p-value at tau0=0:
        (1 + #{|donor effect| >= |att|}) / (N + 1): no SE required."""
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        inf = PlaceboInference()
        per_iter = inf._dispatch(model, inf._generate_subsets(model))
        donor_eff = per_iter[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].values
        att = _att(model)
        n = donor_eff.shape[0]
        expected = (1 + int(np.sum(np.abs(donor_eff) >= abs(att)))) / (n + 1)
        result = inf.compute_bounds(model, method="quantile")
        self.assertAlmostEqual(result["p_value"], expected, places=12)
        self.assertGreaterEqual(result["p_value"], 1.0 / (n + 1))
        self.assertLessEqual(result["p_value"], 1.0)

    @_apply(_SC_PATCHES)
    def test_inversion_reports_studentized_rank_p_value(self, *_mocks: Any) -> None:
        """`inversion` carries the studentized rank p-value at tau0=0: the
        significance dual of the test it inverts."""
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        inf = PlaceboInference()
        per_iter = inf._dispatch(model, inf._generate_subsets(model))
        donor_eff = per_iter[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT]
        # floor_frac=0.0 on both sides to compare against the raw (unfloored)
        # donor statistics.
        donor_pre_rmspe = inf._donor_pre_rmspe_for(model, per_iter, 0.0)
        donor_stat = np.abs((donor_eff / donor_pre_rmspe).values)
        att = _att(model)
        treated_stat = abs(att) / _treated_pre_rmspe(model)
        n = donor_stat.shape[0]
        expected = (1 + int(np.sum(donor_stat >= treated_stat))) / (n + 1)
        result = inf.compute_bounds(
            model, method="inversion", studentized_rmspe_floor_frac=0.0
        )
        self.assertAlmostEqual(result["p_value"], expected, places=12)

    @_apply(_SC_PATCHES)
    def test_clt_keeps_wald_p_value_no_rank_p(self, *_mocks: Any) -> None:
        """CLT exposes an SE (Wald p-value via the adapter) and does NOT carry an
        explicit rank p-value."""
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        result = PlaceboInference().compute_bounds(model, method="clt")
        self.assertIn("se", result)
        self.assertNotIn("p_value", result)

    @_apply(_SC_PATCHES)
    def test_quantile_warns_on_small_donor_pool(self, *_mocks: Any) -> None:
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        with self.assertWarns(InferenceWarning):
            PlaceboInference().compute_bounds(model, method="quantile")

    @_apply(_SC_PATCHES)
    def test_inversion_studentized_unbounded_few_donors(self, *_mocks: Any) -> None:
        """6 donors at alpha=0.05: min p = 1/7 = 0.14 >= 0.05, so no rejection
        is possible and the CI is unbounded."""
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        result = PlaceboInference().compute_bounds(model, method="inversion")
        self.assertEqual(result["method"], "inversion")
        self.assertEqual(result["metric"], "studentized_residual")
        self.assertEqual(result["lower_ci"], float("-inf"))
        self.assertEqual(result["upper_ci"], float("inf"))

    @_apply(_SC_PATCHES)
    def test_inversion_studentized_finite_matches_closed_form(
        self, *_mocks: Any
    ) -> None:
        """At a low confidence level (large alpha) the CI is finite; the radius
        equals rank_inversion_radius(|donor studentized|, alpha) rescaled by
        the treated pre-period RMSPE."""
        model = _fit_sc(
            self.df_treated, self.df_donor, self.treatment_ds, confidence_level=0.6
        )
        inf = PlaceboInference()
        per_iter = inf._dispatch(model, inf._generate_subsets(model))
        donor_eff = per_iter[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT]
        # floor_frac=0.0 on both sides to match the raw donor magnitudes.
        donor_pre_rmspe = inf._donor_pre_rmspe_for(model, per_iter, 0.0)
        donor_stat = np.abs(donor_eff.values / donor_pre_rmspe.values)
        expected_radius = rank_inversion_radius(donor_stat, 0.4) * _treated_pre_rmspe(
            model
        )

        result = inf.compute_bounds(
            model, method="inversion", studentized_rmspe_floor_frac=0.0
        )
        att = _att(model)
        self.assertTrue(np.isfinite(result["lower_ci"]))
        self.assertAlmostEqual(result["upper_ci"] - att, expected_radius, places=9)
        self.assertAlmostEqual(att - result["lower_ci"], expected_radius, places=9)

    @_apply(_SC_PATCHES)
    def test_inversion_mspe_ratio_rejected_under_fit_intercept(
        self, *_mocks: Any
    ) -> None:
        model = _fit_sc(
            self.df_treated, self.df_donor, self.treatment_ds, fit_intercept=True
        )
        with self.assertRaisesRegex(ValueError, "mspe_ratio.*fit_intercept"):
            PlaceboInference().compute_bounds(
                model, method="inversion", metric="mspe_ratio"
            )

    @_apply(_SC_PATCHES)
    def test_inversion_mspe_ratio_runs_without_intercept(self, *_mocks: Any) -> None:
        """Under fit_intercept=False, mspe_ratio inversion is valid (Abadie
        2010) and returns a symmetric interval about att."""
        model = _fit_sc(
            self.df_treated,
            self.df_donor,
            self.treatment_ds,
            fit_intercept=False,
            confidence_level=0.6,
        )
        result = PlaceboInference().compute_bounds(
            model, method="inversion", metric="mspe_ratio"
        )
        att = _att(model)
        self.assertEqual(result["metric"], "mspe_ratio")
        lo, hi = result["lower_ci"], result["upper_ci"]
        if lo is None or hi is None:
            # Empty acceptance region (effect significant at all tau0): both
            # bounds None, with an explanatory note.
            self.assertIsNone(lo)
            self.assertIsNone(hi)
            self.assertIsNotNone(result["notes"])
        else:
            self.assertAlmostEqual(hi - att, att - lo, places=9)

    @_apply(_SC_PATCHES)
    def test_summary_of_an_empty_inversion_reports_the_detection(
        self, *_mocks: Any
    ) -> None:
        """An effect that varies over the post-period fits no constant tau0, so
        the MSPE-ratio inversion returns no interval although it rejects zero."""
        donors = _make_panel(20, 40, 30, treated=False, seed=0)
        treated = _make_panel(1, 40, 30, treated=True, seed=1)
        start = cast(pd.Timestamp, pd.Timestamp("2024-01-31"))  # day 30 of the panel
        post_day = (treated["ds"] - start).dt.days
        treated["y"] += (post_day + 1).clip(lower=0) * 1.0
        result = (
            SCModel(
                fit_intercept=False,
                confidence_level=0.9,
                inference=[Placebo(ci_method="inversion", metric="mspe_ratio")],
                verbose=False,
                do_backdating=False,
            )
            .fit(
                df_treated=treated,
                df_donor=donors,
                outcome_var="y",
                covariates=[],
                date_var="ds",
                unit_id_var="unit_id",
                treatment_ds=start,
            )
            .result()
        )
        self.assertTrue(math.isnan(result.lower_ci) and math.isnan(result.upper_ci))
        self.assertIsNone(result.is_significant)
        self.assertTrue(
            result.summary().endswith(
                "  effect detected (p = 0.04762), its average not tested"
            ),
            result.summary(),
        )

    @_apply(_SC_PATCHES)
    def test_clt_with_mspe_ratio_metric_warns(self, *_mocks: Any) -> None:
        """clt forces studentization on SC; an explicit metric='mspe_ratio'
        with method='clt' is ignored, so the caller is warned."""
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        with self.assertWarns(SCMToolsWarning):
            result = PlaceboInference().compute_bounds(
                model, method="clt", metric="mspe_ratio"
            )
        self.assertEqual(result["metric"], "studentized_residual")


class PlaceboCapabilityRoutingTest(TestCase):
    """Routing is by `supported_ci_methods`, not isinstance. SDID supports
    only clt; quantile/inversion requests warn and coerce to clt."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-11"))
        self.df_treated = _make_panel(1, 20, 10, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(4, 20, 10, False, seed=99)

    def _fit_sdid(self) -> SDIDModel:
        model = SDIDModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=True,
        )
        model.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            treatment_ds=self.treatment_ds,
        )
        return model

    def test_capability_flags(self) -> None:
        self.assertEqual(SCModel.supported_ci_methods, ("clt", "quantile", "inversion"))
        self.assertEqual(SDIDModel.supported_ci_methods, ("clt",))
        self.assertTrue(SCModel.clt_studentizes)
        self.assertTrue(SDIDModel.clt_studentizes)

    @_apply(_SDID_PATCHES)
    def test_sdid_coerces_inversion_to_clt_with_warning(self, *_mocks: Any) -> None:
        model = self._fit_sdid()
        with self.assertWarns(SCMToolsWarning):
            result = PlaceboInference().compute_bounds(model, method="inversion")
        # Coerced to clt; single-treated SDID studentizes → studentized metric.
        self.assertEqual(result["method"], "clt")
        self.assertEqual(result["metric"], "studentized_residual")
        self.assertGreater(result["se"], 0)
        self.assertEqual(result["df"], len(model.donor_columns) - 1)

    @_apply(_SDID_PATCHES)
    def test_sdid_single_treated_clt_studentizes(self, *_mocks: Any) -> None:
        """Single-treated SDID `clt` studentizes the placebo effects by default:
        the SE is the studentized construction, NOT the raw donor-effect SD."""
        model = self._fit_sdid()
        self.assertEqual(model.n_treated_units, 1)
        inf = PlaceboInference()
        per_iter = inf._dispatch(model, inf._generate_subsets(model))
        donor_effects = per_iter[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].values
        raw_sd_se = float(np.std(donor_effects, ddof=0))  # the raw donor-effect SD

        result = inf.compute_bounds(model, method="clt")
        self.assertEqual(result["metric"], "studentized_residual")
        self.assertGreater(result["se"], 0)
        # Studentization rescales each donor effect, so the SE is NOT the raw SD.
        self.assertNotAlmostEqual(result["se"], raw_sd_se, places=9)


class PlaceboMultiTreatedVarianceTest(TestCase):
    """Multi-treated (n_treated > 1) SDID placebo draws `placebo_iterations` random
    donor clusters; the clt SE studentizes each replicate's aggregate effect by
    its own aggregate pre-period RMSPE, then takes the placebo-replicate variance
    V = (1/iterations) sum (.)^2 (ddof=0), not the sample variance (ddof=1)."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-11"))
        self.df_treated = _make_panel(2, 20, 10, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(6, 20, 10, False, seed=99)

    def _fit_sdid(
        self, *, placebo_iterations: int = 5, do_placebo_analysis: bool = True
    ) -> SDIDModel:
        model = SDIDModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=do_placebo_analysis,
            placebo_iterations=placebo_iterations,
        )
        model.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            treatment_ds=self.treatment_ds,
        )
        return model

    @_apply(_SDID_PATCHES)
    def test_shared_sweep_uses_the_placebo_seed(self, *_mocks: Any) -> None:
        model = SDIDModel(
            inference=[Placebo(seed=5)],
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=True,
            placebo_iterations=5,
        )
        model.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            treatment_ds=self.treatment_ds,
        )
        seeded = PlaceboInference().compute_bounds(model, seed=5)["se"]
        unseeded = PlaceboInference().compute_bounds(model, seed=0)["se"]

        self.assertAlmostEqual(model._inference_bounds["placebo"]["se"], seeded)
        self.assertNotAlmostEqual(seeded, unseeded)

    @_apply(_SDID_PATCHES)
    def test_clt_se_uses_population_variance_over_B(self, *_mocks: Any) -> None:
        model = self._fit_sdid()
        self.assertGreater(model.n_treated_units, 1)
        inf = PlaceboInference()
        per_iter = inf._dispatch(model, inf._generate_subsets(model))
        donor_effects = per_iter[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT]
        # Multi-treated SDID studentizes the AGGREGATE per-replicate effect by that
        # replicate's aggregate pre-period RMSPE, with the ddof=0 (divide-by-iterations)
        # population variance (Alg. 4). Reconstruct that closed form (floor off).
        donor_pre_rmspe = inf._donor_pre_rmspe_for(model, per_iter, 0.0)
        studentized = (donor_effects / donor_pre_rmspe).values
        treated_pre_rmspe = float(
            np.sqrt(inf._treated_mspe(model).loc[PRE_PERIOD_MSPE].iloc[0])
        )
        expected_se = (
            float(np.std(studentized, ddof=0)) * treated_pre_rmspe
        )  # /iterations
        # ddof=1 would be a different number: guard against silent regression.
        ddof1_se = float(np.std(studentized, ddof=1)) * treated_pre_rmspe
        self.assertNotAlmostEqual(expected_se, ddof1_se, places=9)

        result = inf.compute_bounds(
            model, method="clt", studentized_rmspe_floor_frac=0.0
        )
        self.assertEqual(result["metric"], "studentized_residual")
        self.assertAlmostEqual(result["se"], expected_se, places=9)
        self.assertNotAlmostEqual(result["se"], ddof1_se, places=9)
        # 6 donors, 5 replicates: the two candidates differ.
        self.assertEqual(result["df"], len(model.donor_columns) - 1)
        self.assertEqual(result["n_replicates"], donor_effects.shape[0])
        self.assertNotEqual(result["df"], donor_effects.shape[0] - 1)

    @_apply(_SDID_PATCHES)
    def test_df_tracks_donor_pool_not_iterations(self, *_mocks: Any) -> None:
        """`df` is the donor pool minus one, whatever `placebo_iterations` is."""
        inf = PlaceboInference()
        few = self._fit_sdid(placebo_iterations=3)
        many = self._fit_sdid(placebo_iterations=12)
        r_few = inf.compute_bounds(few, method="clt")
        r_many = inf.compute_bounds(many, method="clt")

        self.assertEqual(r_few["df"], len(few.donor_columns) - 1)
        self.assertEqual(r_many["df"], r_few["df"])
        self.assertEqual(r_few["n_replicates"], 3)
        self.assertEqual(r_many["n_replicates"], 12)

    @_apply(_SDID_PATCHES)
    def test_single_replicate_raises(self, *_mocks: Any) -> None:
        """A one-draw distribution has no SD, and the donor count alone does not
        rule it out. Sensitivity is off so the fit does not trip the sibling
        guard in `_run_placebo_analysis` first."""
        model = self._fit_sdid(do_placebo_analysis=False)
        # The constructor refuses 1; the engine guards a value set afterwards.
        model.placebo_iterations = 1
        with self.assertRaisesRegex(ValueError, ">= 2 replicates"):
            PlaceboInference().compute_bounds(model, method="clt")

    @_apply(_SDID_PATCHES)
    def test_seed_controls_subsample_draws(self, *_mocks: Any) -> None:
        model = self._fit_sdid()
        self.assertGreater(model.n_treated_units, 1)
        inf = PlaceboInference()
        # Same seed -> identical sub-samples; distinct seed -> different draws.
        self.assertEqual(
            inf._generate_subsets(model, seed=7), inf._generate_subsets(model, seed=7)
        )
        self.assertNotEqual(
            inf._generate_subsets(model, seed=7), inf._generate_subsets(model, seed=8)
        )
        # Consecutive seeds do not share shifted draws.
        draws_7 = [d for d, _ in inf._generate_subsets(model, seed=7)]
        draws_8 = [d for d, _ in inf._generate_subsets(model, seed=8)]
        self.assertNotEqual(draws_7[1:], draws_8[:-1])
        # Replicate i draws from the i-th child of SeedSequence(seed).
        children = SeedSequence(0).spawn(model.placebo_iterations)
        expected = [
            (
                np.random.default_rng(child)
                .choice(model.donor_columns, size=model.n_treated_units, replace=False)
                .tolist(),
                f"sample_{i}",
            )
            for i, child in enumerate(children)
        ]
        self.assertEqual(inf._generate_subsets(model, seed=0), expected)


class FloorRmspeHelperTest(TestCase):
    """The `_floor_rmspe` denominator-guard primitive used by the studentized
    paths."""

    def test_floors_small_values_at_frac_of_median(self) -> None:
        # median = 2.0; floor at 0.5 * 2.0 = 1.0. The two near-zero entries are
        # lifted to the floor; everything at/above the floor is untouched.
        rmspe = pd.Series([1e-9, 1e-9, 2.0, 2.0, 4.0], dtype=float)
        out = _floor_rmspe(rmspe, 0.5)
        floor = 0.5 * float(np.median(rmspe.values))
        self.assertAlmostEqual(floor, 1.0, places=12)
        self.assertTrue(np.all(out.values >= floor - 1e-12))
        # Above-floor entries are unchanged; only the near-zero ones move.
        self.assertEqual(out.iloc[2], 2.0)
        self.assertEqual(out.iloc[4], 4.0)
        self.assertEqual(out.iloc[0], floor)

    def test_preserves_index_alignment(self) -> None:
        rmspe = pd.Series([1e-9, 2.0, 4.0], index=["a", "b", "c"], dtype=float)
        out = _floor_rmspe(rmspe, 0.5)
        self.assertListEqual(list(out.index), ["a", "b", "c"])

    def test_zero_frac_is_noop(self) -> None:
        rmspe = pd.Series([1e-9, 1.0, 5.0], dtype=float)
        pd.testing.assert_series_equal(_floor_rmspe(rmspe, 0.0), rmspe)

    def test_empty_is_noop(self) -> None:
        empty = pd.Series([], dtype=float)
        pd.testing.assert_series_equal(_floor_rmspe(empty, 0.5), empty)


class PlaceboSpecFloorForwardingTest(TestCase):
    """The `Placebo` inference spec forwards `studentized_rmspe_floor_frac` to the
    engine, defaulting to the module constant."""

    def test_default_matches_module_constant(self) -> None:
        self.assertEqual(
            Placebo()._compute_kwargs()["studentized_rmspe_floor_frac"],
            _STUDENTIZED_RMSPE_FLOOR_FRAC,
        )

    def test_override_is_forwarded(self) -> None:
        self.assertEqual(
            Placebo(studentized_rmspe_floor_frac=0.2)._compute_kwargs()[
                "studentized_rmspe_floor_frac"
            ],
            0.2,
        )


class PlaceboStudentizedFloorTest(TestCase):
    """A near-perfect-fit placebo donor (near-zero pre-period RMSPE) sends its
    studentized statistic to extremes; flooring the denominator keeps the clt SE
    and the inversion radius bounded. A large donor pool is used so a stable
    median anchors the floor while the lucky-fit donor sits far below it."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-11"))
        self.df_treated = _make_panel(1, 20, 10, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(30, 20, 10, False, seed=99)

    def _spiked_rmspe(
        self,
        inf: PlaceboInference,
        model: SCModel,
        per_iter: dict[str, pd.DataFrame],
    ) -> pd.Series:
        """Real (unfloored) per-donor pre-RMSPE with one donor forced near-zero
        (a placebo that fits its pre-period almost perfectly)."""
        rmspe = inf._donor_pre_rmspe_for(model, per_iter, 0.0).copy()
        rmspe.iloc[0] = 1e-8
        return rmspe

    @_apply(_SC_PATCHES)
    def test_clt_se_bounded_under_near_perfect_donor(self, *_mocks: Any) -> None:
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        inf = PlaceboInference()
        per_iter = inf._dispatch(model, inf._generate_subsets(model))
        spiked = self._spiked_rmspe(inf, model, per_iter)

        # Patching replaces the whole method, so the mock reproduces the real
        # contract: apply `_floor_rmspe` to the spiked raw RMSPE at the requested
        # frac (frac=0 -> raw spike -> blow-up; frac>0 -> floored -> bounded).
        def floored_rmspe(
            est: Any, pi: Any, frac: float = _STUDENTIZED_RMSPE_FLOOR_FRAC
        ) -> pd.Series:
            return _floor_rmspe(spiked, frac)

        with patch.object(inf, "_donor_pre_rmspe_for", side_effect=floored_rmspe):
            se_raw = inf.compute_bounds(
                model, method="clt", per_iter=per_iter, studentized_rmspe_floor_frac=0.0
            )["se"]
            se_floored = inf.compute_bounds(
                model, method="clt", per_iter=per_iter, studentized_rmspe_floor_frac=0.5
            )["se"]
        self.assertTrue(np.isfinite(se_floored))
        self.assertGreater(se_floored, 0.0)
        # The pathological donor inflates the unfloored SE by orders of magnitude;
        # flooring the denominator brings it back to the well-behaved scale.
        self.assertLess(se_floored, se_raw)
        self.assertGreater(se_raw, 100.0 * se_floored)

    @_apply(_SC_PATCHES)
    def test_inversion_radius_bounded_under_near_perfect_donor(
        self, *_mocks: Any
    ) -> None:
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        inf = PlaceboInference()
        per_iter = inf._dispatch(model, inf._generate_subsets(model))
        spiked = self._spiked_rmspe(inf, model, per_iter)

        def floored_rmspe(
            est: Any, pi: Any, frac: float = _STUDENTIZED_RMSPE_FLOOR_FRAC
        ) -> pd.Series:
            return _floor_rmspe(spiked, frac)

        with patch.object(inf, "_donor_pre_rmspe_for", side_effect=floored_rmspe):
            raw = inf.compute_bounds(
                model,
                method="inversion",
                per_iter=per_iter,
                studentized_rmspe_floor_frac=0.0,
            )
            floored = inf.compute_bounds(
                model,
                method="inversion",
                per_iter=per_iter,
                studentized_rmspe_floor_frac=0.5,
            )
        # 30 donors at 95%: k = 1, so the unfloored radius is the (exploded)
        # maximum donor magnitude; flooring the denominator caps it far below.
        radius_raw = raw["upper_ci"] - raw["value"]
        radius_floored = floored["upper_ci"] - floored["value"]
        self.assertTrue(np.isfinite(radius_floored))
        self.assertGreater(radius_floored, 0.0)
        self.assertLess(radius_floored, radius_raw)
        self.assertGreater(radius_raw, 100.0 * radius_floored)


class _StudentizedStub:
    """Minimal fitted-estimator stand-in exposing ONLY the attributes
    `PlaceboInference._clt_bounds` reads (`main_results`, `treatment_ds`,
    `n_treated_units`, `confidence_level`, `ci_tails`, `clt_studentizes`,
    `_placebo_population_variance`).

    It lets the studentized-SE assembly be pinned on hand-built frames with NO
    model fit, hence no `np.linalg.lstsq`/SVD, so the SE is reproducible to
    machine precision on every BLAS/LAPACK build (the academic-dataset golden
    snapshots can't be, which is why they run at a 5% band; see
    `test_snapshots._SDID_CI_RTOL`). `clt_studentizes` is hard-True: this fixture
    exists to exercise the studentized branch."""

    def __init__(
        self,
        *,
        main_results: dict[str, pd.DataFrame],
        treatment_ds: pd.Timestamp,
        n_treated_units: int,
        n_donors: int,
        confidence_level: float,
        placebo_population_variance: bool,
        ci_tails: str = "two",
    ) -> None:
        self.main_results = main_results
        self.treatment_ds = treatment_ds
        self.n_treated_units = n_treated_units
        self.n_donors = n_donors
        self.confidence_level = confidence_level
        self.ci_tails = ci_tails
        self.clt_studentizes = True
        self._placebo_population_variance = placebo_population_variance


class PlaceboStudentizedSEExactTest(TestCase):
    """Deterministic, fit-free pin of the studentized `clt` SE assembly.

    The academic-dataset SDID CI/SE goldens run at a 5% band (see
    `test_snapshots.py`), so this test pins the studentized SE tightly: it
    drives `_clt_bounds` on hand-constructed `per_iter` / `main_results` frames
    (no solve anywhere) and checks the SE against an INDEPENDENT numpy recompute
    (not `compute_mspe_ratio` / `_donor_pre_rmspe_for` / `_floor_rmspe`), so a
    regression in the mspe denominator, the median floor, the ddof convention, or
    the treated-RMSPE rescale is caught at `places=12`."""

    def setUp(self) -> None:
        # 8 periods, 5 pre / 3 post; predicted = 0 everywhere so the residual IS
        # the observed and each donor's pre-RMSPE is an exact function of `r`.
        self.dates = pd.date_range("2024-01-01", periods=8, freq="D")
        self.treatment_ds = cast(pd.Timestamp, self.dates[5])
        self.labels = [f"d{i}" for i in range(5)]
        # Per-donor constant pre-period gap; d4 is a near-perfect fit whose
        # near-zero RMSPE the median floor must lift.
        self.r = np.array([1.0, 2.0, 3.0, 4.0, 1e-3])
        self.donor_effects = pd.Series(
            [0.5, -1.0, 1.5, 0.4, 0.8], index=self.labels, dtype=float
        )
        self.att = 2.0
        self.confidence_level = 0.9

        obs = pd.DataFrame(0.0, index=self.dates, columns=self.labels)
        obs.iloc[:5, :] = np.tile(self.r, (5, 1))  # row = r -> column d constant r[d]
        pred = pd.DataFrame(0.0, index=self.dates, columns=self.labels)
        self.per_iter = {KEY_OBSERVED: obs, KEY_PREDICTED: pred}

        # Treated pre-period gap constant at 0.8 -> treated pre-RMSPE = sqrt(0.64).
        obs_t = pd.DataFrame(0.0, index=self.dates, columns=[TREATED_COL])
        obs_t.iloc[:5, 0] = 0.8
        pred_t = pd.DataFrame(0.0, index=self.dates, columns=[TREATED_COL])
        self.main_results = {KEY_OBSERVED: obs_t, KEY_PREDICTED: pred_t}

    def _expected_se(self, *, ddof: int, floor_frac: float) -> tuple[float, pd.Series]:
        """Independent numpy recompute of the studentized SE and the floored
        per-donor denominator: deliberately NOT via the production helpers."""
        pre_mspe = self.r**2  # mean of a constant over the 5 pre rows == r**2
        rmspe = np.sqrt(pre_mspe)
        floor = floor_frac * float(np.median(rmspe)) if floor_frac > 0.0 else 0.0
        rmspe_floored = np.maximum(rmspe, floor)
        studentized = self.donor_effects.to_numpy() / rmspe_floored
        se_unit = float(np.std(studentized, ddof=ddof))
        treated_rmspe = 0.8
        return se_unit * treated_rmspe, pd.Series(rmspe_floored, index=self.labels)

    def _stub(self, *, n_treated_units: int, population_variance: bool) -> Any:
        return _StudentizedStub(
            main_results=self.main_results,
            treatment_ds=self.treatment_ds,
            n_treated_units=n_treated_units,
            n_donors=len(self.labels),
            confidence_level=self.confidence_level,
            placebo_population_variance=population_variance,
        )

    def test_sdid_single_treated_se_exact(self) -> None:
        """Single-treated SDID (`_placebo_population_variance=True` -> ddof=0),
        floor active: SE matches the independent recompute to `places=12`, and the
        interval is symmetric about `att` with `df = n_donors - 1`."""
        est = self._stub(n_treated_units=1, population_variance=True)
        result = PlaceboInference()._clt_bounds(
            est, self.per_iter, self.donor_effects, self.att, 0.25
        )
        expected_se, _ = self._expected_se(ddof=0, floor_frac=0.25)
        self.assertEqual(result["metric"], "studentized_residual")
        self.assertEqual(result["df"], len(self.labels) - 1)
        self.assertEqual(result["n_donors"], len(self.labels))
        self.assertAlmostEqual(result["se"], expected_se, places=12)
        self.assertAlmostEqual(result["value"], self.att, places=12)
        self.assertAlmostEqual(
            result["upper_ci"] - self.att, self.att - result["lower_ci"], places=12
        )

    def test_multi_treated_se_exact_ddof0(self) -> None:
        """Multi-treated forces the ddof=0 (divide-by-iterations) population variance
        regardless of `_placebo_population_variance`. SE matches the ddof=0
        recompute to `places=12` and is distinguishable from the ddof=1 value,
        so a silently flipped ddof is caught."""
        est = self._stub(n_treated_units=3, population_variance=False)
        result = PlaceboInference()._clt_bounds(
            est, self.per_iter, self.donor_effects, self.att, 0.25
        )
        expected_se_ddof0, _ = self._expected_se(ddof=0, floor_frac=0.25)
        expected_se_ddof1, _ = self._expected_se(ddof=1, floor_frac=0.25)
        self.assertAlmostEqual(result["se"], expected_se_ddof0, places=12)
        self.assertNotAlmostEqual(result["se"], expected_se_ddof1, places=9)

    def test_floor_binds_on_near_perfect_donor(self) -> None:
        """The near-zero-RMSPE donor (`d4`) is lifted to the median floor, so the
        floored SE differs from the unfloored one, and the floored denominator
        equals `0.25 * median(rmspe)` exactly (independent recompute)."""
        est = self._stub(n_treated_units=1, population_variance=True)
        inf = PlaceboInference()
        se_floored = inf._clt_bounds(
            est, self.per_iter, self.donor_effects, self.att, 0.25
        )["se"]
        se_raw = inf._clt_bounds(est, self.per_iter, self.donor_effects, self.att, 0.0)[
            "se"
        ]
        exp_floored, floored_denoms = self._expected_se(ddof=0, floor_frac=0.25)
        exp_raw, raw_denoms = self._expected_se(ddof=0, floor_frac=0.0)
        self.assertAlmostEqual(se_floored, exp_floored, places=12)
        self.assertAlmostEqual(se_raw, exp_raw, places=12)
        # The floor actually binds: it changes the SE and lifts d4 off its raw
        # near-zero denominator up to the median-anchored floor.
        self.assertNotAlmostEqual(se_floored, se_raw, places=9)
        floor = 0.25 * float(np.median(raw_denoms.to_numpy()))
        self.assertAlmostEqual(float(floored_denoms.loc["d4"]), floor, places=12)
        self.assertLess(float(raw_denoms.loc["d4"]), floor)


def _prop99_with_19_donors() -> StudyConfig:
    """California and the first 19 donor states of Prop 99."""
    df = load_abadie_et_al_2010()
    donors = sorted(set(df["statename"]) - {"California"})[:19]
    df = df[df["statename"].isin(["California", *donors])]
    return StudyConfig(
        panel=pd.DataFrame(
            {
                "state": df["statename"].astype(str),
                "year": pd.to_datetime(df["year"].astype(str), format="%Y"),
                "cigsale": df["cigsale"].astype(float),
                "treated": (df["statename"] == "California").astype(int),
            }
        ),
        outcome_var="cigsale",
        unit_id_var="state",
        date_var="year",
        treatment_var="treated",
        treatment_ds=pd.to_datetime("1989", format="%Y"),
    )


class PlaceboInversionBoundaryTest(TestCase):
    def test_nineteen_donors_at_95_percent_are_unbounded(self) -> None:
        """At 19 donors the smallest rank p-value, 1 / 20, equals alpha at 95%, so
        the inversion interval is unbounded, as `rank_inversion_radius` documents."""
        model = SCModel(
            confidence_level=0.95,
            do_backdating=False,
            inference=[Placebo(ci_method="inversion")],
            verbose=False,
        )
        model.fit(study=_prop99_with_19_donors())
        self.assertEqual(model.result().ci, (float("-inf"), float("inf")))

    def test_permutation_at_nineteen_donors_is_unbounded(self) -> None:
        """At 19 donors the smallest rank p-value, 1 / 20, is alpha at 95%, so the
        interval is unbounded without fitting a grid."""
        model = SCModel(
            confidence_level=0.95,
            do_backdating=False,
            inference=[Permutation(ci_method="inversion", grid_resolution=4)],
            verbose=False,
        )
        model.fit(study=_prop99_with_19_donors())
        self.assertEqual(model.result().ci, (float("-inf"), float("inf")))


_INTERNAL_DATA_DIR: Path = (
    Path(__file__).resolve().parent.parent / "internal" / "datasets" / "data"
)


def _exact_fit_panel(effect: float = 2.0) -> tuple[pd.DataFrame, pd.DataFrame]:
    """Eight noisy donors and a treated unit equal to the mean of two of them,
    plus `effect` from period 10: its pre-period synthetic is exact."""
    df_donor = _make_panel(8, 20, 10, False, seed=99)
    wide = df_donor.pivot(index="ds", columns="unit_id", values="y")
    treated = wide[["C_0", "C_1"]].mean(axis=1) + effect * (np.arange(20) >= 10)
    df_treated = pd.DataFrame(
        {"unit_id": "T_0", "ds": wide.index, "y": treated.to_numpy()}
    )
    return df_treated, df_donor


def _fit_sc_with(
    df_treated: pd.DataFrame,
    df_donor: pd.DataFrame,
    inference: list[Any],
    fit_intercept: bool = True,
) -> SCModel:
    model = SCModel(
        inference=inference,
        verbose=False,
        do_backdating=False,
        remove_outliers=False,
        fit_intercept=fit_intercept,
    )
    model.fit(
        df_treated=df_treated,
        df_donor=df_donor,
        outcome_var="y",
        covariates=[],
        date_var="ds",
        unit_id_var="unit_id",
        treatment_ds=cast(pd.Timestamp, pd.Timestamp("2024-01-11")),
    )
    return model


class PlaceboExactTreatedPreFitTest(TestCase):
    """An exact treated pre-period fit leaves the studentized placebo without a
    scale, so the fit drops it and the next engine, if any, supplies the CI."""

    @_apply(_SC_PATCHES)
    def test_fit_drops_studentized_placebo_and_falls_through(
        self, *_mocks: Any
    ) -> None:
        df_treated, df_donor = _exact_fit_panel()
        with self.assertWarnsRegex(InferenceWarning, "pre-period fit is exact"):
            model = _fit_sc_with(
                df_treated, df_donor, [Placebo(), Placebo(ci_method="quantile")]
            )
        self.assertIn("pre-period fit is exact", model.inference_failures["placebo"])
        self.assertEqual(model.result().ci_method, "quantile")

    @_apply(_SC_PATCHES)
    def test_fit_without_another_engine_keeps_no_interval(self, *_mocks: Any) -> None:
        df_treated, df_donor = _exact_fit_panel()
        with self.assertWarnsRegex(InferenceWarning, "pre-period fit is exact"):
            model = _fit_sc_with(df_treated, df_donor, [Placebo()])
        self.assertIn("placebo", model.inference_failures)
        self.assertTrue(math.isnan(model.result().lower_ci))
        self.assertTrue(math.isnan(model.result().upper_ci))

    @_apply(_SC_PATCHES)
    def test_studentized_inversion_raises(self, *_mocks: Any) -> None:
        df_treated, df_donor = _exact_fit_panel()
        model = _fit_sc_with(df_treated, df_donor, [])
        with self.assertRaisesRegex(ValueError, "studentized placebo has no scale"):
            PlaceboInference().compute_bounds(model, method="inversion")

    @_apply(_SC_PATCHES)
    def test_permutation_studentized_inversion_raises(self, *_mocks: Any) -> None:
        df_treated, df_donor = _exact_fit_panel()
        model = _fit_sc_with(df_treated, df_donor, [])
        with self.assertRaisesRegex(ValueError, "studentized permutation has no scale"):
            PermutationInference().compute_bounds(
                model, method="inversion", grid_resolution=3
            )

    @_apply(_SC_PATCHES)
    def test_mspe_ratio_inversion_raises(self, *_mocks: Any) -> None:
        """The post/pre MSPE ratio divides by the treated pre-period MSPE too."""
        df_treated, df_donor = _exact_fit_panel()
        model = _fit_sc_with(df_treated, df_donor, [], fit_intercept=False)
        with self.assertRaisesRegex(ValueError, "placebo MSPE ratio has no scale"):
            PlaceboInference().compute_bounds(
                model, method="inversion", metric="mspe_ratio"
            )
        with self.assertRaisesRegex(ValueError, "permutation MSPE ratio has no scale"):
            PermutationInference().compute_bounds(
                model, method="inversion", metric="mspe_ratio", grid_resolution=3
            )

    @_apply(_SC_PATCHES)
    def test_noisy_panel_keeps_placebo(self, *_mocks: Any) -> None:
        df_treated = _make_panel(1, 20, 10, True, treatment_effect=2.0, seed=42)
        df_donor = _make_panel(8, 20, 10, False, seed=99)
        model = _fit_sc_with(df_treated, df_donor, [Placebo()])
        self.assertEqual(model.inference_failures, {})
        self.assertTrue(np.isfinite(model.result().ci).all())

    @_apply(_SC_PATCHES)
    def test_prop99_keeps_placebo(self, *_mocks: Any) -> None:
        df = load_abadie_et_al_2010()
        df["year"] = pd.to_datetime(df["year"].astype(str), format="%Y")
        model = SCModel(
            inference=[Placebo(ci_method="clt")],
            verbose=False,
            do_backdating=False,
            remove_outliers=False,
        )
        model.fit(
            df_treated=df[df["california"]],
            df_donor=df[~df["california"]],
            outcome_var="cigsale",
            covariates=[],
            date_var="year",
            unit_id_var="statename",
            treatment_ds=cast(pd.Timestamp, pd.Timestamp("1989-01-01")),
        )
        self.assertEqual(model.inference_failures, {})
        self.assertTrue(np.isfinite(model.result().ci).all())


class PlaceboDonorScaleTest(TestCase):
    @_apply(_SC_PATCHES)
    def test_studentized_se_scales_with_a_small_outcome(self, *_mocks: Any) -> None:
        """Neither RMSPE carries an absolute constant, so the SE scales with the
        outcome even where the RMSPEs fall below 1e-4."""
        df = load_abadie_et_al_2010()
        df["year"] = pd.to_datetime(df["year"].astype(str), format="%Y")
        ses = []
        for c in (1.0, 1e-5):
            scaled = df.assign(cigsale=df["cigsale"] * c)
            model = SCModel(
                inference=[Placebo(ci_method="clt")],
                verbose=False,
                do_backdating=False,
                remove_outliers=False,
            )
            model.fit(
                df_treated=scaled[scaled["california"]],
                df_donor=scaled[~scaled["california"]],
                outcome_var="cigsale",
                covariates=[],
                date_var="year",
                unit_id_var="statename",
                treatment_ds=cast(pd.Timestamp, pd.Timestamp("1989-01-01")),
            )
            ses.append(cast(float, model.result().se) / c)
        self.assertAlmostEqual(ses[1] / ses[0], 1.0, places=6)

    @_apply(_SC_PATCHES)
    def test_round_off_donor_floor_drops_the_engine(self, *_mocks: Any) -> None:
        """With the floor off, one exact donor fit leaves a round-off denominator;
        at the default floor, one of eight does not."""
        df_treated = _make_panel(1, 20, 10, True, treatment_effect=2.0, seed=42)
        df_donor = _make_panel(8, 20, 10, False, seed=99)
        wide = df_donor.pivot(index="ds", columns="unit_id", values="y")
        exact = wide[["C_0", "C_1"]].mean(axis=1)
        df_donor.loc[df_donor["unit_id"] == "C_7", "y"] = exact.to_numpy()
        with self.assertWarnsRegex(
            InferenceWarning, "donors' pre-period fits are exact"
        ):
            off = _fit_sc_with(
                df_treated, df_donor, [Placebo(studentized_rmspe_floor_frac=0.0)]
            )
        self.assertIn("pre-period fits are exact", off.inference_failures["placebo"])
        default = _fit_sc_with(df_treated, df_donor, [Placebo(ci_method="clt")])
        self.assertEqual(default.inference_failures, {})


@skipUnless(_INTERNAL_DATA_DIR.is_dir(), "internal datasets not shipped")
class PlaceboCastleExactPreFitTest(TestCase):
    """Cheng and Hoekstra (2013) 2006 adopters, averaged, against the
    never-treated states: SC and ASC fit the six pre-periods exactly."""

    def _study(self) -> StudyConfig:
        df = pd.read_csv(_INTERNAL_DATA_DIR / "cheng_hoekstra_2013.csv")
        df = df[(df["treatment_date"] == 2006) | df["treatment_date"].isna()]
        df = df.assign(
            treated=(df["treatment_date"] == 2006).astype(int),
            year=pd.to_datetime(df["year"].astype(str), format="%Y"),
        )
        return StudyConfig(
            panel=df[["state", "year", "l_homicide", "treated"]],
            outcome_var="l_homicide",
            unit_id_var="state",
            date_var="year",
            treatment_var="treated",
            treatment_ds=cast(pd.Timestamp, pd.Timestamp("2006-01-01")),
            aggregation_method="mean",
        )

    @_apply(_SC_PATCHES)
    def test_sc_and_asc_drop_placebo(self, *_mocks: Any) -> None:
        study = self._study()
        for model_cls in (SCModel, ASCModel):
            with self.subTest(model=model_cls.__name__):
                model = model_cls(verbose=False, do_backdating=False)
                with self.assertWarnsRegex(InferenceWarning, "pre-period fit is exact"):
                    model.fit(study=study)
                self.assertIn("placebo", model.inference_failures)
                self.assertTrue(math.isnan(model.result().lower_ci))
