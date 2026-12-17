# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for `PermutationInference.compute_bounds`.

Pooled randomization engine: the true treated unit stays in the pool
(`include_treated_as_donor=True`). clt / quantile use a single static pooled
distribution; inversion updates the pool per `tau0` (dynamic). SC-only."""

import logging
import math
import os
from types import SimpleNamespace
from typing import Any, Callable, cast
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd

from ..components import _solvers
from ..exceptions import _PACKAGE_TAG, InferenceWarning, NumericalError
from ..inference import permutation
from ..inference._dispatch import run_iterations
from ..inference.permutation import _GRID_SPAN_STD, PermutationInference
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..utils.constants import AVERAGE_EFFECT, KEY_ESTIMATED_EFFECTS, TREATED_COL
from ..utils.main import REPORT_LOGGER_NAME


def _make_panel(
    n_units: int,
    n_periods: int,
    treatment_period: int,
    treated: bool,
    treatment_effect: float = 0.0,
    seed: int = 0,
) -> pd.DataFrame:
    """Balanced panel: stationary unit FE + linear trend + small noise; treated
    units get an additive `treatment_effect` from `treatment_period`."""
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


def _apply(patches: list) -> Callable:
    def decorator(func: Callable) -> Callable:
        for p in reversed(patches):
            func = p(func)
        return func

    return decorator


def _fit_sc(
    df_treated: pd.DataFrame,
    df_donor: pd.DataFrame,
    treatment_ds: pd.Timestamp,
    *,
    fit_intercept: bool = True,
    confidence_level: float = 0.95,
) -> SCModel:
    model = SCModel(
        method="lasso",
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


def _att(model: SCModel) -> float:
    return float(
        model.main_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT, TREATED_COL]
    )


class PermutationValidationTest(TestCase):
    def test_invalid_method_raises(self) -> None:
        model = object.__new__(SCModel)
        with self.assertRaisesRegex(ValueError, "Invalid method"):
            PermutationInference().compute_bounds(model, method="bogus")  # type: ignore[arg-type]

    def test_invalid_metric_raises(self) -> None:
        model = object.__new__(SCModel)
        with self.assertRaisesRegex(ValueError, "Invalid metric"):
            PermutationInference().compute_bounds(model, metric="bogus")  # type: ignore[arg-type]


class PermutationStaticMethodsTest(TestCase):
    """clt / quantile over a single static pooled distribution (donors +
    treated)."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-11"))
        self.df_treated = _make_panel(1, 20, 10, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(6, 20, 10, False, seed=99)

    def _pooled(self, model: SCModel, inf: PermutationInference) -> np.ndarray:
        pairs = inf._generate_subsets(model)
        per_iter = run_iterations(model, pairs, include_treated_as_donor=True)
        donor_eff = per_iter[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].values
        return np.append(donor_eff, _att(model))

    @_apply(_SC_PATCHES)
    def test_clt_pooled_se_and_df(self, *_mocks: Any) -> None:
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        inf = PermutationInference()
        pooled = self._pooled(model, inf)
        expected_se = float(np.std(pooled, ddof=1))

        result = inf.compute_bounds(model, method="clt")
        att = _att(model)
        self.assertEqual(result["method"], "clt")
        self.assertIsNone(result["metric"])
        self.assertTrue(result["approximation"])
        # df = N - 1 = (n_donors + 1) - 1 = n_donors.
        self.assertEqual(result["df"], len(model.donor_columns))
        self.assertAlmostEqual(result["se"], expected_se, places=9)
        self.assertAlmostEqual(
            result["upper_ci"] - att, att - result["lower_ci"], places=9
        )

    @_apply(_SC_PATCHES)
    def test_default_method_is_models_preferred(self, *_mocks: Any) -> None:
        """Permutation's `method=None` resolves to the estimator's
        `preferred_ci_method` (SC -> clt) via the shared resolver, not a
        hardcoded engine default."""
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        self.assertEqual(model.preferred_ci_method, "clt")
        self.assertEqual(PermutationInference()._resolve_method(model, None), "clt")

    @_apply(_SC_PATCHES)
    def test_quantile_shifts_att_by_pooled_percentiles(self, *_mocks: Any) -> None:
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        inf = PermutationInference()
        pooled = self._pooled(model, inf)
        att = _att(model)
        alpha = 1.0 - model.confidence_level
        # The ranking vector is the pooled effects LESS the treated one, whose
        # rank contribution is the add-one in `(1 + count) / (n + 1)`. The
        # treated unit stays a candidate donor inside the refits.
        pooled_arr = np.asarray(pooled, dtype=float)
        donors = np.delete(pooled_arr, int(np.argmin(np.abs(pooled_arr - att))))
        n = donors.size

        result = inf.compute_bounds(model, method="quantile")
        self.assertEqual(result["method"], "quantile")
        # EXACT absolute-rank inversion, `att +/- r`, so the interval agrees with
        # the rank p-value reported beside it.
        if 1.0 / (n + 1) >= alpha:
            self.assertEqual(result["lower_ci"], float("-inf"))
            self.assertEqual(result["upper_ci"], float("inf"))
        else:
            k = max(1, math.ceil(alpha * (n + 1) - 1.0 - 1e-9))
            radius = float(np.sort(np.abs(donors))[::-1][k - 1])
            self.assertAlmostEqual(result["lower_ci"], att - radius, places=12)
            self.assertAlmostEqual(result["upper_ci"], att + radius, places=12)

    @_apply(_SC_PATCHES)
    def test_quantile_reports_raw_fisher_rank_p_value(self, *_mocks: Any) -> None:
        """`quantile` carries the two-sided Fisher rank p-value: the pooled
        distribution includes the treated unit, so #{|pooled| >= |att|} / N is
        the (1 + #{|donor| >= |att|}) / (N + 1) randomization p-value."""
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        inf = PermutationInference()
        pooled = self._pooled(model, inf)
        att = _att(model)
        expected = float(np.sum(np.abs(pooled) >= abs(att)) / pooled.shape[0])
        result = inf.compute_bounds(model, method="quantile")
        self.assertAlmostEqual(result["p_value"], expected, places=12)
        self.assertGreater(result["p_value"], 0.0)
        self.assertLessEqual(result["p_value"], 1.0)

    @_apply(_SC_PATCHES)
    def test_quantile_rank_note_is_an_inference_warning(self, *_mocks: Any) -> None:
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        with (
            patch.object(permutation, "rank_quantile_notes", return_value="note"),
            self.assertWarnsRegex(InferenceWarning, f"^{_PACKAGE_TAG}: note$"),
        ):
            PermutationInference().compute_bounds(model, method="quantile")

    @_apply(_SC_PATCHES)
    def test_clt_keeps_wald_p_value_no_rank_p(self, *_mocks: Any) -> None:
        """CLT carries an SE (Wald p-value via the adapter) and no explicit rank
        p-value."""
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        result = PermutationInference().compute_bounds(model, method="clt")
        self.assertIn("se", result)
        self.assertNotIn("p_value", result)


class PermutationDynamicInversionTest(TestCase):
    """Dynamic-pool inversion: re-optimizes the pool per `tau0`. Tiny grid +
    lasso + 3 donors keeps it inside the test timeout."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-11"))
        self.df_treated = _make_panel(1, 20, 10, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(3, 20, 10, False, seed=99)

    @_apply(_SC_PATCHES)
    def test_inversion_runs_and_brackets_att(self, *_mocks: Any) -> None:
        model = _fit_sc(
            self.df_treated, self.df_donor, self.treatment_ds, confidence_level=0.6
        )
        att = _att(model)
        result = PermutationInference().compute_bounds(
            model, method="inversion", grid_resolution=11
        )
        self.assertEqual(result["method"], "inversion")
        self.assertEqual(result["metric"], "studentized_residual")
        # att is the midpoint of the 11-point grid (so no extra point is
        # inserted): 11 grid evals * 3 donors. There is no separate scale pass;
        # the grid scale is a closed-form proxy off the main fit.
        self.assertEqual(result["total_fits"], 11 * 3)
        self.assertEqual(result["value"], att)
        # tau0 == att gives the treated a zero statistic → always accepted, so
        # the acceptance region is non-empty and brackets att.
        lo, hi = result["lower_ci"], result["upper_ci"]
        if lo is not None:
            self.assertLessEqual(lo, att)
        if hi is not None:
            self.assertGreaterEqual(hi, att)

    @_apply(_SC_PATCHES)
    def test_inversion_reports_rank_p_value_at_zero(self, *_mocks: Any) -> None:
        """`inversion` carries the rank p-value of the null tau0=0 (computed via
        one shifted re-optimization at 0, the dual of the inverted test). It is
        a valid probability and does not inflate the reported grid `total_fits`."""
        model = _fit_sc(
            self.df_treated, self.df_donor, self.treatment_ds, confidence_level=0.6
        )
        result = PermutationInference().compute_bounds(
            model, method="inversion", grid_resolution=11
        )
        self.assertIn("p_value", result)
        self.assertGreater(result["p_value"], 0.0)
        self.assertLessEqual(result["p_value"], 1.0)
        self.assertEqual(result["total_fits"], 11 * 3)  # p-value refit not counted

    @_apply(_SC_PATCHES)
    def test_inversion_mspe_ratio_rejected_under_fit_intercept(
        self, *_mocks: Any
    ) -> None:
        model = _fit_sc(
            self.df_treated, self.df_donor, self.treatment_ds, fit_intercept=True
        )
        with self.assertRaisesRegex(ValueError, "mspe_ratio.*fit_intercept"):
            PermutationInference().compute_bounds(
                model, method="inversion", metric="mspe_ratio", grid_resolution=11
            )

    @_apply(_SC_PATCHES)
    def test_inversion_mspe_ratio_runs_without_intercept(self, *_mocks: Any) -> None:
        model = _fit_sc(
            self.df_treated,
            self.df_donor,
            self.treatment_ds,
            fit_intercept=False,
            confidence_level=0.6,
        )
        result = PermutationInference().compute_bounds(
            model, method="inversion", metric="mspe_ratio", grid_resolution=11
        )
        self.assertEqual(result["metric"], "mspe_ratio")
        self.assertEqual(result["value"], _att(model))

    @_apply(_SC_PATCHES)
    def test_max_total_fits_guardrail(self, *_mocks: Any) -> None:
        model = _fit_sc(
            self.df_treated, self.df_donor, self.treatment_ds, confidence_level=0.6
        )
        with self.assertRaisesRegex(ValueError, "max_total_fits"):
            PermutationInference().compute_bounds(
                model, method="inversion", grid_resolution=200, max_total_fits=10
            )


class PermutationSDIDUnsupportedTest(TestCase):
    """Permutation needs the pooled `include_treated_as_donor=True` path, which
    SDID raises on: permutation is SC-only."""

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

    @_apply(_SDID_PATCHES)
    def test_sdid_permutation_raises(self, *_mocks: Any) -> None:
        model = self._fit_sdid()
        with self.assertRaises(NotImplementedError):
            PermutationInference().compute_bounds(model, method="clt")


class PermutationHelperBranchesTest(TestCase):
    """Direct unit tests for the internal helpers' uncovered guard / edge
    branches. These use lightweight attribute stubs (`SimpleNamespace`) and
    synthetic arrays instead of full model fits: each branch is reachable from
    its method signature alone."""

    def test_generate_subsets_rejects_multi_treated(self) -> None:
        """`_generate_subsets` is single-treated only; a stub estimator with
        `n_treated_units != 1` hits the deferred-multi-treated guard."""
        est = SimpleNamespace(n_treated_units=2, donor_columns=["d0", "d1"])
        with self.assertRaisesRegex(NotImplementedError, "single-treated"):
            # pyrefly: ignore [bad-argument-type]
            PermutationInference()._generate_subsets(est)

    def test_generate_subsets_single_treated_one_pair_per_donor(self) -> None:
        """Sanity baseline for the accepted path: one `([donor], donor)` pair
        per donor column."""
        est = SimpleNamespace(n_treated_units=1, donor_columns=["d0", "d1", "d2"])
        # pyrefly: ignore [bad-argument-type]
        pairs = PermutationInference()._generate_subsets(est)
        self.assertEqual(pairs, [(["d0"], "d0"), (["d1"], "d1"), (["d2"], "d2")])

    def test_clt_bounds_rejects_single_unit_pool(self) -> None:
        """`_clt_bounds` needs >= 2 pooled units; a singleton pool gives
        `dof = 0`, which makes `stats.t.ppf(q, 0)` NaN: guarded with a raise."""
        est = SimpleNamespace(confidence_level=0.95)
        pooled = pd.Series([1.0], index=["only"])
        with self.assertRaisesRegex(ValueError, "at least 2 units"):
            # pyrefly: ignore [bad-argument-type]
            PermutationInference()._clt_bounds(est, pooled, att=1.0)

    def test_build_grid_zero_scale_falls_back_to_abs_att(self) -> None:
        """`scale <= 0` with nonzero `att` falls back to `scale = abs(att)`, so
        the grid spans `att +/- _GRID_SPAN_STD * abs(att)`."""
        att = 3.0
        grid = PermutationInference._build_grid(att, scale=0.0, grid_resolution=5)
        span = _GRID_SPAN_STD * abs(att)
        self.assertAlmostEqual(float(grid.min()), att - span, places=12)
        self.assertAlmostEqual(float(grid.max()), att + span, places=12)
        # `att` is forced to be a grid point.
        self.assertTrue(np.any(np.isclose(grid, att)))

    def test_build_grid_zero_scale_zero_att_falls_back_to_unit(self) -> None:
        """`scale <= 0` with `att == 0` falls back to `scale = 1.0` (the grid
        cannot collapse to a single point)."""
        grid = PermutationInference._build_grid(0.0, scale=0.0, grid_resolution=5)
        span = _GRID_SPAN_STD * 1.0
        self.assertAlmostEqual(float(grid.min()), -span, places=12)
        self.assertAlmostEqual(float(grid.max()), span, places=12)

    def test_acceptance_interval_empty_region(self) -> None:
        """No accepted grid point → `(None, None)` plus the empty-region note."""
        grid = np.array([-1.0, 0.0, 1.0])
        accepted = np.array([False, False, False])
        lower, upper, notes = PermutationInference._acceptance_interval(
            grid, accepted, att=0.0
        )
        self.assertIsNone(lower)
        self.assertIsNone(upper)
        self.assertIsNotNone(notes)
        self.assertIn("Empty acceptance region", notes)

    def test_acceptance_interval_att_neighborhood_rejected(self) -> None:
        """Some tau0 accepted but the grid point nearest `att` is rejected →
        `(None, None)` with the disjoint-from-att note (not the empty note)."""
        grid = np.array([-2.0, -1.0, 0.0, 1.0, 2.0])
        # att nearest index 2 is rejected; accepted points are disjoint from it.
        accepted = np.array([True, False, False, False, True])
        lower, upper, notes = PermutationInference._acceptance_interval(
            grid, accepted, att=0.0
        )
        self.assertIsNone(lower)
        self.assertIsNone(upper)
        self.assertIsNotNone(notes)
        self.assertIn("disjoint from att", notes)

    def test_acceptance_interval_disjoint_regions_reports_contiguous(self) -> None:
        """`att` is accepted but extra accepted points sit outside its contiguous
        run → the contiguous interval is returned with the disjoint-regions
        note."""
        grid = np.array([-3.0, -2.0, -1.0, 0.0, 1.0, 2.0, 3.0])
        # att nearest index 3. Contiguous run around it is [2, 3, 4] (tau0 in
        # [-1, 1]); the isolated accepted point at idx 0 is disjoint, so the run
        # length (3) < total accepted (4), triggering the note. The run touches
        # neither edge, so both bounds localize.
        accepted = np.array([True, False, True, True, True, False, False])
        lower, upper, notes = PermutationInference._acceptance_interval(
            grid, accepted, att=0.0
        )
        self.assertEqual(lower, -1.0)
        self.assertEqual(upper, 1.0)
        self.assertIsNotNone(notes)
        self.assertIn("Disjoint accepted regions", notes)


class PermutationGridStatsTest(TestCase):
    """The per-`tau0` donor statistics behind the dynamic inversion: the serial
    `trust-constr` branch, and a donor whose refit fails at one `tau0`."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-11"))
        self.df_treated = _make_panel(1, 20, 10, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(8, 20, 10, False, seed=99)

    @_apply(_SC_PATCHES)
    def test_linear_grid_matches_shifted_refits(self, *_mocks: Any) -> None:
        model = _fit_sc(
            self.df_treated, self.df_donor, self.treatment_ds, fit_intercept=False
        )
        inf = PermutationInference()
        pairs = inf._generate_subsets(model)
        grid = np.array([-3.1, 0.0, 2.7])
        for metric in ("studentized_residual", "mspe_ratio"):
            expected = np.stack(
                [
                    permutation._shifted_stats(model, pairs, metric, tau)[0].to_numpy()
                    for tau in grid
                ]
            )
            with patch.object(
                model, "_iteration_run_packed", wraps=model._iteration_run_packed
            ) as refit:
                stats, failed = inf._grid_stats(model, pairs, grid, metric)
            self.assertEqual(refit.call_count, len(pairs))
            self.assertFalse(failed)
            np.testing.assert_allclose(stats, expected, atol=1e-10)

    @_apply(_SC_PATCHES)
    def test_grid_stats_serial_branch_trust_constr_mspe(self, *_mocks: Any) -> None:
        """`scipy_solver='trust-constr'` + `method='mspe'` takes the serial
        branch of `_grid_stats` (which does not compose with spawn-mode pools):
        one row per grid point, one finite statistic per donor."""
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        # Pin the serial-branch gate directly on the fitted estimator: the scipy
        # MSPE warm-up may downgrade `trust-constr` during the fit.
        model.scipy_solver = "trust-constr"
        model.method = "mspe"
        inf = PermutationInference()
        pairs = inf._generate_subsets(model)
        grid = PermutationInference._build_grid(
            _att(model), scale=2.0, grid_resolution=5
        )

        stats, failed = inf._grid_stats(model, pairs, grid, "studentized_residual")

        self.assertEqual(stats.shape, (len(grid), len(pairs)))
        self.assertTrue(np.isfinite(stats.to_numpy()).all())
        self.assertEqual(failed, [])

    @_apply(_SC_PATCHES)
    def test_a_failed_donor_is_left_out_at_every_tau0(self, *_mocks: Any) -> None:
        model = _fit_sc(self.df_treated, self.df_donor, self.treatment_ds)
        # 1 / (8 + 1) is below alpha = 0.2, so the grid is fitted.
        model.confidence_level = 0.8
        inf = PermutationInference()
        pairs = inf._generate_subsets(model)
        label = pairs[1][1]
        original = SCModel._iteration_run_packed

        def fail_donor(self_: SCModel, pair: Any, **kwargs: Any) -> Any:
            if pair[1] == label:
                raise NumericalError("OPTIMIZATION FAILED (LAST: SCS RETURNED STATUS")
            return original(self_, pair, **kwargs)

        with (
            patch.dict(os.environ, {"SCMTOOLS_MAX_WORKERS": "1"}),
            patch.object(SCModel, "_iteration_run_packed", fail_donor),
        ):
            result = inf.compute_bounds(model, method="inversion", grid_resolution=9)
        kept = [pair for pair in pairs if pair[1] != label]
        oracle = inf._inversion_bounds(
            model, kept, _att(model), "studentized_residual", 9, 10000
        )

        self.assertEqual((result["attempts"], result["rejected_draws"]), (8, 1))
        self.assertEqual(result["n_pooled"], 8)
        for key in ("lower_ci", "upper_ci", "p_value"):
            self.assertEqual(result[key], oracle[key])
        self.assertTrue(
            any("1 of 8 permutation donors" in n for n in model.inference_notices)
        )
