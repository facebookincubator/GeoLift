# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for `ConformalInference.compute_bounds`.

CWZ (2021) parallel-grid test-inversion. One code path for `N_treated >= 1`:
refit under the shifted null, compress the treated residuals to the aggregate
DID gap (absolute-of-signed-mean), moving-block permute over time, invert across
a grid in parallel. Covers the pure moving-block statistic, SC single-treated,
SDID single- and multi-treated, the unbounded short-panel case, and the
`df_adjustment` guard.

Bounded CIs need `T > 1/alpha` (here T = 30 > 20 at 95%); a deliberately short
panel exercises the unbounded path. A modest `grid_resolution` keeps the worker
pool small."""

import logging
from typing import Any, Callable, cast
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd

from ..components import _solvers
from ..inference.conformal import (
    _grid_point_pvalue,
    _GRID_SPAN_STD,
    _moving_block_p_value,
    _residual_array,
    ConformalInference,
)
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..utils.constants import (
    AVERAGE_EFFECT,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    TREATED_COL,
)
from ..utils.main import REPORT_LOGGER_NAME

# Grid fine enough that the (aggregate-residual) CI spans several spacings while
# keeping the per-test worker pool bounded (one refit per grid point).
_GRID = 121


def _make_panel(
    n_units: int,
    n_periods: int,
    treatment_period: int,
    treated: bool,
    treatment_effect: float = 0.0,
    noise: float = 0.7,
    seed: int = 0,
) -> pd.DataFrame:
    """Stationary unit FE + linear trend + noise; treated units get an additive
    `treatment_effect` from `treatment_period`. `noise` is set high enough that
    the conformal CI is a workable fraction of the grid span."""
    rng = np.random.RandomState(seed)
    rows = []
    for i in range(n_units):
        unit_fe = rng.normal(0, 1)
        for t in range(n_periods):
            y = unit_fe + 0.5 * t + rng.normal(0, noise)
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


def _apply(patches: list) -> Callable:
    def decorator(func: Callable) -> Callable:
        for p in reversed(patches):
            func = p(func)
        return func

    return decorator


class _Unsupported:
    """Stand-in estimator that does not opt into conformal."""

    supports_conformal = False


class _Supported:
    """Stand-in estimator that opts in: used to reach the grid_resolution guard
    without a fitted model (the guard fires before any estimator state access)."""

    supports_conformal = True
    ci_tails = "two"


class ConformalPureStatTest(TestCase):
    """The moving-block p-value + df-scale guard need no fitted model."""

    def test_moving_block_single_post_period(self) -> None:
        # u = [0, 0, 0, 3], n_post=1. observed=|3|=3. Only the s=0 roll keeps 3
        # in the last slot; the other 3 rolls put a 0 there -> p = 1/4.
        u = np.array([0.0, 0.0, 0.0, 3.0])
        self.assertAlmostEqual(_moving_block_p_value(u, n_post=1), 0.25)

    def test_moving_block_multi_post_period(self) -> None:
        # u = [0, 0, 3, 3], n_post=2. observed=|mean([3,3])|=3. Only s=0 reaches
        # it; rolls give post means {3, 1.5, 0, 1.5} -> p = 1/4.
        u = np.array([0.0, 0.0, 3.0, 3.0])
        self.assertAlmostEqual(_moving_block_p_value(u, n_post=2), 0.25)

    def test_moving_block_null_residuals_accept(self) -> None:
        # All-equal residuals -> every roll ties the observed -> p = 1.0.
        u = np.array([1.0, 1.0, 1.0, 1.0])
        self.assertAlmostEqual(_moving_block_p_value(u, n_post=2), 1.0)

    def test_df_scale_guard_nonpositive_denominator(self) -> None:
        stub = cast(Any, _Unsupported())
        stub.donor_columns = ["a", "b", "c"]
        stub._conformal_pre_period_df_offset = 0
        # n_pre - p - offset = 3 - 3 - 0 = 0 -> must raise.
        with self.assertRaisesRegex(ValueError, "df_adjustment requires"):
            ConformalInference._pre_period_df_scale(stub, n_pre=3)

    def test_df_scale_value(self) -> None:
        stub = cast(Any, _Unsupported())
        stub.donor_columns = ["a", "b"]
        stub._conformal_pre_period_df_offset = 1
        # Variance-match (non-CWZ heuristic) on the LINEAR statistic: the scale on
        # residual magnitude is the SQUARE ROOT of the df ratio,
        # sqrt(10 / (10 - 2 - 1)) = sqrt(10 / 7).
        self.assertAlmostEqual(
            ConformalInference._pre_period_df_scale(stub, n_pre=10),
            (10.0 / 7.0) ** 0.5,
        )

    def test_df_scale_is_sqrt_not_linear(self) -> None:
        # The magnitude scale is the SQUARE ROOT of the df ratio (the
        # variance-match for the linear post-block statistic), NOT the linear
        # ratio `n / (n - p)`.
        stub = cast(Any, _Unsupported())
        stub.donor_columns = ["a", "b"]
        stub._conformal_pre_period_df_offset = 1
        scale = ConformalInference._pre_period_df_scale(stub, n_pre=10)
        linear_ratio = 10.0 / 7.0
        self.assertAlmostEqual(scale**2, linear_ratio)
        self.assertNotAlmostEqual(scale, linear_ratio)


class ConformalValidationTest(TestCase):
    def test_unsupported_estimator_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "does not support conformal"):
            ConformalInference().compute_bounds(cast(Any, _Unsupported()))

    def test_bad_grid_resolution_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "grid_resolution must be >= 2"):
            ConformalInference().compute_bounds(
                cast(Any, _Supported()), grid_resolution=1
            )


class ConformalSCTest(TestCase):
    """SC single-treated: value == the model effect; CI brackets it."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-15"))
        self.df_treated = _make_panel(1, 30, 14, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(4, 30, 14, False, seed=99)

    def _fit(self) -> SCModel:
        model = SCModel(
            method="lasso",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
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

    @_apply(_SC_PATCHES)
    def test_conformal_ci_brackets_effect(self, *_mocks: Any) -> None:
        model = self._fit()
        self.assertTrue(model.supports_conformal)
        result = ConformalInference().compute_bounds(model, grid_resolution=_GRID)
        self.assertEqual(result["method"], "conformal")
        self.assertEqual(result["n_treated_units"], 1)
        # For SC the gap-based ATT equals the model effect.
        model_att = float(
            model.main_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT, TREATED_COL]
        )
        self.assertAlmostEqual(result["value"], model_att, places=9)
        self.assertAlmostEqual(result["model_att"], model_att, places=9)
        self.assertIsNotNone(result["lower_ci"])
        self.assertIsNotNone(result["upper_ci"])
        self.assertLess(result["lower_ci"], result["value"])
        self.assertLess(result["value"], result["upper_ci"])

    @_apply(_SC_PATCHES)
    def test_df_adjustment_runs(self, *_mocks: Any) -> None:
        model = self._fit()
        result = ConformalInference().compute_bounds(
            model, grid_resolution=_GRID, df_adjustment=True
        )
        self.assertTrue(result["df_adjustment"])
        self.assertIsNotNone(result["lower_ci"])
        self.assertIsNotNone(result["upper_ci"])
        self.assertLess(result["lower_ci"], result["upper_ci"])

    @_apply(_SC_PATCHES)
    def test_conformal_reports_p_value(self, *_mocks: Any) -> None:
        # Parity with placebo / permutation: conformal reports a significance
        # p-value at the null tau0=0 (the moving-block p of the main-fit residual
        # series, since imposing tau0=0 is a no-op refit).
        model = self._fit()
        result = ConformalInference().compute_bounds(model, grid_resolution=_GRID)
        p = result["p_value"]
        self.assertIsNotNone(p)
        self.assertTrue(0.0 <= p <= 1.0)
        gaps = (
            (model.main_results[KEY_OBSERVED] - model.main_results[KEY_PREDICTED])
            .iloc[:, 0]
            .sort_index()
        )
        n_post = int((gaps.index >= self.treatment_ds).sum())
        expected = _moving_block_p_value(gaps.to_numpy(dtype=float), n_post)
        self.assertAlmostEqual(p, expected)


class ConformalAnalyticFastPathTest(TestCase):
    """The analytic grid (`_conformal_refit_tau0_affine` fast path) must match the
    per-grid-point refit path exactly. For a post-only null with pre-period-fit SC
    weights the refit counterfactual is tau0-invariant, so the refit residual is
    `u_main` with the post block shifted by -tau0: computable without refitting."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-15"))
        self.df_treated = _make_panel(1, 30, 14, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(4, 30, 14, False, seed=99)

    def _fit(self) -> SCModel:
        model = SCModel(
            method="lasso",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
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

    def test_sc_family_opts_into_fast_path(self) -> None:
        # SCModel sets the flag; ASCModel / RegularizedSCModel inherit it.
        self.assertTrue(SCModel._conformal_refit_tau0_affine)

    @_apply(_SC_PATCHES)
    def test_analytic_grid_matches_refit_grid(self, *_mocks: Any) -> None:
        model = self._fit()
        gaps = (
            (model.main_results[KEY_OBSERVED] - model.main_results[KEY_PREDICTED])
            .iloc[:, 0]
            .sort_index()
        )
        n_pre = int((gaps.index < self.treatment_ds).sum())
        n_post = int(gaps.shape[0] - n_pre)
        u_base = gaps.to_numpy(dtype=float)
        center = float(u_base[-n_post:].mean())
        grid = np.linspace(center - 2.0, center + 2.0, 9)
        analytic = ConformalInference._analytic_grid_pvalues(
            u_base, grid, n_pre, n_post, 1.0
        )
        refit = ConformalInference()._grid_pvalues(model, grid, n_pre, n_post, 1.0)
        np.testing.assert_allclose(analytic, refit, atol=1e-9)

    @_apply(_SC_PATCHES)
    def test_compute_bounds_fast_path_matches_refit(self, *_mocks: Any) -> None:
        model = self._fit()
        fast = ConformalInference().compute_bounds(model, grid_resolution=_GRID)
        # Force the exact per-refit path and confirm identical bounds / p-value.
        model._conformal_refit_tau0_affine = False
        refit = ConformalInference().compute_bounds(model, grid_resolution=_GRID)
        self.assertAlmostEqual(fast["value"], refit["value"], places=9)
        self.assertAlmostEqual(fast["p_value"], refit["p_value"], places=9)
        self.assertEqual(fast["lower_ci"], refit["lower_ci"])
        self.assertEqual(fast["upper_ci"], refit["upper_ci"])


class ConformalSDIDSingleTreatedTest(TestCase):
    """SDID does NOT support conformal: the moving-block test inverts the gap-ATT
    (`post_gaps.mean()`), which differs from SDID's reported TWFE τ̂, so its CI is
    for the wrong estimand. `supports_conformal` is False -> `compute_bounds`
    rejects it. (Single-treated SDID keeps placebo + controls-only jackknife.)"""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-15"))
        self.df_treated = _make_panel(1, 30, 14, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(4, 30, 14, False, seed=99)

    @_apply(_SDID_PATCHES)
    def test_conformal_rejected_for_sdid(self, *_mocks: Any) -> None:
        model = SDIDModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            cv_for_regularization=False,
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
        self.assertEqual(model.n_treated_units, 1)
        self.assertFalse(model.supports_conformal)
        with self.assertRaisesRegex(ValueError, "does not support conformal"):
            ConformalInference().compute_bounds(model, grid_resolution=_GRID)


class ConformalSDIDMultiTreatedTest(TestCase):
    """SDID does NOT support conformal at any N (see the single-treated test for
    why). Multi-treated SDID keeps placebo + jackknife + bootstrap, all
    τ̂-centered; conformal is rejected here too."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-15"))
        self.df_treated = _make_panel(
            3, 30, 14, True, treatment_effect=2.0, noise=1.0, seed=42
        )
        self.df_donor = _make_panel(5, 30, 14, False, noise=1.0, seed=99)

    @_apply(_SDID_PATCHES)
    def test_conformal_rejected_for_sdid(self, *_mocks: Any) -> None:
        model = SDIDModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            cv_for_regularization=False,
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
        self.assertGreater(model.n_treated_units, 1)
        self.assertFalse(model.supports_conformal)
        with self.assertRaisesRegex(ValueError, "does not support conformal"):
            ConformalInference().compute_bounds(model, grid_resolution=_GRID)


class ConformalUnboundedTest(TestCase):
    """Short panel (T = 14 < 1/alpha = 20): the moving-block p-value floor
    1/T = 0.071 >= alpha = 0.05, so the test can never reject -> unbounded CI
    (both bounds None, with an explanatory note)."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-08"))
        self.df_treated = _make_panel(1, 14, 7, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(4, 14, 7, False, seed=99)

    @_apply(_SC_PATCHES)
    def test_short_panel_yields_unbounded_ci(self, *_mocks: Any) -> None:
        model = SCModel(
            method="lasso",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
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
        result = ConformalInference().compute_bounds(model, grid_resolution=21)
        self.assertIsNone(result["lower_ci"])
        self.assertIsNone(result["upper_ci"])
        self.assertIn("unbounded", result["notes"])

    @_apply(_SC_PATCHES)
    def test_twenty_periods_at_95_percent_are_unbounded(self, *_mocks: Any) -> None:
        """1/T = 1/20 equals alpha = 1 - 0.95, which is 0.050000000000000044 in
        float64, so the test still cannot reject."""
        model = SCModel(method="lasso", verbose=False, do_backdating=False)
        model.fit(
            df_treated=_make_panel(1, 20, 10, True, treatment_effect=2.0, seed=42),
            df_donor=_make_panel(4, 20, 10, False, seed=99),
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            treatment_ds=cast(pd.Timestamp, pd.Timestamp("2024-01-11")),
        )
        result = ConformalInference().compute_bounds(model, grid_resolution=21)
        self.assertIsNone(result["lower_ci"])
        self.assertIn("unbounded", result["notes"])


class ConformalPureHelpersTest(TestCase):
    """Static / module-level helpers on synthetic numpy inputs: no model fit.
    Covers `_residual_array`, the `_build_grid` zero-scale fallback, and the
    `_acceptance_interval` empty / att-rejected / disjoint branches."""

    def test_residual_array_sorted_gap(self) -> None:
        # observed - predicted on single-column frames, then sort by index.
        # Rows deliberately out of index order to pin the `sort_index()`. Both
        # frames share one column label so the subtraction aligns (as in a real
        # fit, where both are the treated column); mismatched labels would align
        # to disjoint columns and yield NaN.
        observed = pd.DataFrame({"T": [10.0, 12.0, 11.0]}, index=pd.Index([2, 0, 1]))
        predicted = pd.DataFrame({"T": [7.0, 9.0, 6.0]}, index=pd.Index([2, 0, 1]))
        # By index: idx 0 -> 12-9=3, idx 1 -> 11-6=5, idx 2 -> 10-7=3.
        out = _residual_array({KEY_OBSERVED: observed, KEY_PREDICTED: predicted})
        self.assertIsInstance(out, np.ndarray)
        self.assertEqual(out.dtype, np.dtype(float))
        np.testing.assert_allclose(out, np.array([3.0, 5.0, 3.0]))

    def test_build_grid_zero_scale_uses_abs_att(self) -> None:
        # scale <= 0 with att != 0 -> span = _GRID_SPAN_STD * |att|.
        att = -3.0
        grid = ConformalInference._build_grid(att, scale=0.0, grid_resolution=5)
        span = _GRID_SPAN_STD * abs(att)
        self.assertAlmostEqual(float(grid.min()), att - span)
        self.assertAlmostEqual(float(grid.max()), att + span)
        # `att` is forced to be a grid point.
        self.assertTrue(np.any(np.isclose(grid, att)))

    def test_build_grid_zero_scale_zero_att_uses_unit_span(self) -> None:
        # scale <= 0 AND att == 0 -> the `else 1.0` fallback span.
        grid = ConformalInference._build_grid(0.0, scale=0.0, grid_resolution=5)
        self.assertAlmostEqual(float(grid.min()), -_GRID_SPAN_STD)
        self.assertAlmostEqual(float(grid.max()), _GRID_SPAN_STD)

    def test_build_grid_negative_scale_fallback(self) -> None:
        # A negative scale is also <= 0 and triggers the same fallback.
        att = 2.0
        grid = ConformalInference._build_grid(att, scale=-1.0, grid_resolution=4)
        span = _GRID_SPAN_STD * abs(att)
        self.assertAlmostEqual(float(grid.min()), att - span)
        self.assertAlmostEqual(float(grid.max()), att + span)

    def test_acceptance_interval_empty_region(self) -> None:
        # Nothing accepted -> (None, None) + the "Empty acceptance region" note.
        grid = np.array([-1.0, 0.0, 1.0])
        accepted = np.array([False, False, False])
        lower, upper, note = ConformalInference._acceptance_interval(
            grid, accepted, att=0.0
        )
        self.assertIsNone(lower)
        self.assertIsNone(upper)
        self.assertIsNotNone(note)
        self.assertIn("Empty acceptance region", note)

    def test_acceptance_interval_att_neighborhood_rejected(self) -> None:
        # Some tau0 accepted, but the grid point nearest att is rejected ->
        # (None, None) + the disjoint-from-att note.
        grid = np.array([-5.0, -4.0, 0.0, 4.0, 5.0])
        # att=0 maps to index 2, which is rejected; accepted mass sits at the ends.
        accepted = np.array([True, True, False, True, True])
        lower, upper, note = ConformalInference._acceptance_interval(
            grid, accepted, att=0.0
        )
        self.assertIsNone(lower)
        self.assertIsNone(upper)
        self.assertIsNotNone(note)
        self.assertIn("neighborhood of the point estimate was rejected", note)

    def test_acceptance_interval_disjoint_regions_note(self) -> None:
        # att's contiguous run is a strict subset of the full accept set (an
        # accepted island sits across a rejected gap) -> the disjoint note, with
        # bounds taken from the contiguous interval around att.
        grid = np.array([-3.0, -2.0, -1.0, 0.0, 1.0, 2.0, 3.0])
        # Contiguous run around att (idx 3): idx 2..4. A disjoint island at idx 0.
        accepted = np.array([True, False, True, True, True, False, False])
        lower, upper, note = ConformalInference._acceptance_interval(
            grid, accepted, att=0.0
        )
        assert lower is not None and upper is not None  # narrow Optional
        self.assertAlmostEqual(lower, -1.0)
        self.assertAlmostEqual(upper, 1.0)
        self.assertIsNotNone(note)
        self.assertIn("Disjoint accepted regions detected", note)


class ConformalGridPointWorkerTest(TestCase):
    """The picklable `_grid_point_pvalue` worker runs in spawned pool processes,
    so the serial / parallel `compute_bounds` paths never exercise it in-process.
    Call it directly on a fitted SC estimator to cover the refit-under-the-null,
    the `df_scale != 1.0` pre-block scaling branch, and the `(grid_index, p)`
    return contract."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-15"))
        self.df_treated = _make_panel(1, 30, 14, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(4, 30, 14, False, seed=99)

    def _fit(self) -> SCModel:
        model = SCModel(
            method="lasso",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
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

    @_apply(_SC_PATCHES)
    def test_grid_point_pvalue_returns_index_and_p(self, *_mocks: Any) -> None:
        model = self._fit()
        gaps = (
            (model.main_results[KEY_OBSERVED] - model.main_results[KEY_PREDICTED])
            .iloc[:, 0]
            .sort_index()
        )
        n_pre = int((gaps.index < self.treatment_ds).sum())
        n_post = int(gaps.shape[0] - n_pre)
        self.assertGreater(n_pre, 0)
        self.assertGreater(n_post, 0)
        # df_scale > 1.0 also exercises the pre-block scaling branch (u[:n_pre] *=).
        grid_index, p = _grid_point_pvalue(model, n_pre, n_post, 1.5, (7, 0.5))
        self.assertEqual(grid_index, 7)
        self.assertIsInstance(p, float)
        # The moving-block p-value lies in (0, 1] (the floor is 1/T > 0).
        self.assertGreater(p, 0.0)
        self.assertLessEqual(p, 1.0)

    @_apply(_SC_PATCHES)
    def test_grid_point_pvalue_anchor_is_no_op_refit(self, *_mocks: Any) -> None:
        # tau0 == the gap-based ATT zeroes the post-block residual mean, so its
        # p-value is the largest achievable (1.0): the anchor is always accepted.
        model = self._fit()
        gaps = (
            (model.main_results[KEY_OBSERVED] - model.main_results[KEY_PREDICTED])
            .iloc[:, 0]
            .sort_index()
        )
        pre_mask = gaps.index < self.treatment_ds
        n_pre = int(pre_mask.sum())
        n_post = int(gaps.shape[0] - n_pre)
        att = float(gaps[~pre_mask].mean())
        _, p = _grid_point_pvalue(model, n_pre, n_post, 1.0, (0, att))
        # Exactly 1.0 by construction (see above): the post-block residual mean is
        # 0, so no cyclic block beats the observed statistic. Not a seeded value.
        self.assertEqual(p, 1.0)


class ConformalSerialPathTest(TestCase):
    """`_grid_pvalues` falls back to a serial loop when the estimator uses the
    `trust-constr` scipy solver on the `mspe` method (its workers cannot spawn
    children under spawn-mode multiprocessing). Fit a normal SC estimator (so the
    `_impose_null` / `_refit_main` refit hooks are live) and pin the gate
    attributes the branch reads, so the serial path runs in-process regardless
    of any solver downgrade during the fit warm-up."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-15"))
        self.df_treated = _make_panel(1, 30, 14, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(4, 30, 14, False, seed=99)

    def _fit(self) -> SCModel:
        model = SCModel(
            method="lasso",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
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

    @_apply(_SC_PATCHES)
    def test_grid_pvalues_serial_branch(self, *_mocks: Any) -> None:
        model = self._fit()
        # Pin the gate so the serial fallback is taken deterministically: the
        # scipy warm-up may downgrade `trust-constr` -> `SLSQP` during the fit, so
        # set the resolved gate values directly on the fitted estimator. The
        # refit hooks the serial loop calls are solver-agnostic.
        model.scipy_solver = "trust-constr"
        model.method = "mspe"
        gaps = (
            (model.main_results[KEY_OBSERVED] - model.main_results[KEY_PREDICTED])
            .iloc[:, 0]
            .sort_index()
        )
        n_pre = int((gaps.index < self.treatment_ds).sum())
        n_post = int(gaps.shape[0] - n_pre)
        grid = np.linspace(-1.0, 1.0, 5)
        pvalues = ConformalInference()._grid_pvalues(model, grid, n_pre, n_post, 1.0)
        self.assertEqual(pvalues.shape[0], grid.shape[0])
        # Every grid slot must be populated with a valid moving-block p-value.
        self.assertTrue(np.all(pvalues > 0.0))
        self.assertTrue(np.all(pvalues <= 1.0))


class ConformalPrePostGuardTest(TestCase):
    """`compute_bounds` raises if the fitted gap series is entirely pre- or
    entirely post-treatment (`n_pre == 0` or `n_post == 0`). A normally fitted
    estimator always spans both, so this is reached with a light stub that opts
    into conformal and supplies a single-sided `main_results` index: the guard
    fires before any refit, so no `_impose_null` / `_refit_main` is needed."""

    def _stub(self, index: pd.DatetimeIndex, treatment_ds: pd.Timestamp) -> Any:
        stub = cast(Any, _Supported())
        stub.confidence_level = 0.95
        stub.treatment_ds = treatment_ds
        observed = pd.DataFrame(
            {TREATED_COL: np.arange(len(index), dtype=float)}, index=index
        )
        predicted = pd.DataFrame({TREATED_COL: np.zeros(len(index))}, index=index)
        stub.main_results = {KEY_OBSERVED: observed, KEY_PREDICTED: predicted}
        return stub

    def test_all_post_raises_n_pre_zero(self) -> None:
        # Every gap date is >= treatment_ds -> n_pre == 0.
        index = cast(pd.DatetimeIndex, pd.date_range("2024-01-15", periods=5, freq="D"))
        stub = self._stub(index, cast(pd.Timestamp, pd.Timestamp("2024-01-15")))
        with self.assertRaisesRegex(ValueError, "needs both pre- and post"):
            ConformalInference().compute_bounds(stub, grid_resolution=_GRID)

    def test_all_pre_raises_n_post_zero(self) -> None:
        # Every gap date is < treatment_ds -> n_post == 0.
        index = cast(pd.DatetimeIndex, pd.date_range("2024-01-01", periods=5, freq="D"))
        stub = self._stub(index, cast(pd.Timestamp, pd.Timestamp("2024-01-15")))
        with self.assertRaisesRegex(ValueError, "needs both pre- and post"):
            ConformalInference().compute_bounds(stub, grid_resolution=_GRID)
