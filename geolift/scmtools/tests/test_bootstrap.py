# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for `BootstrapInference.compute_bounds`.

SDID cluster bootstrap (Arkhangelsky et al. 2021, Algorithm 2): resample N
units with replacement, reject draws with no treated / no control, full SDID
re-fit per draw. SDID multi-treated only; single-treated raises."""

import logging
from typing import Any, Callable, cast
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd

from ..components import _solvers
from ..exceptions import NumericalError
from ..inference import _dispatch, bootstrap
from ..inference._dispatch import run_redrawn_iterations
from ..inference.bootstrap import BootstrapInference
from ..methods import _sdid_estimation
from ..methods._sdid_estimation import _runCVforUnitRegularization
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
    """Stationary unit FE + linear trend + small noise; treated units get an
    additive `treatment_effect` from `treatment_period`."""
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


def _att(model: SDIDModel) -> float:
    return float(
        model.main_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT, TREATED_COL]
    )


class BootstrapValidationTest(TestCase):
    """Argument / shape guardrails fail fast at the call site."""

    def test_invalid_method_raises(self) -> None:
        model = object.__new__(SDIDModel)
        with self.assertRaisesRegex(ValueError, "Invalid method"):
            BootstrapInference().compute_bounds(model, method="bogus")  # type: ignore[arg-type]

    def test_B_too_small_raises(self) -> None:
        model = object.__new__(SDIDModel)
        with self.assertRaisesRegex(ValueError, "iterations must be >= 2"):
            BootstrapInference().compute_bounds(model, iterations=1)


class BootstrapSingleTreatedHaltTest(TestCase):
    """N_treated == 1 → ValueError (no treatment-side sampling variation).
    SCModel is always single-treated, so it always halts."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-11"))
        self.df_treated = _make_panel(1, 20, 10, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(4, 20, 10, False, seed=99)

    @_apply(_SC_PATCHES)
    def test_single_treated_halts(self, *_mocks: Any) -> None:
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
        with self.assertRaisesRegex(ValueError, "N_treated = 1"):
            BootstrapInference().compute_bounds(model)


class BootstrapSDIDClusterTest(TestCase):
    """SDID multi-treated cluster bootstrap. `cv_for_regularization=False`
    keeps the per-draw full refits fast enough for a unit test."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-09"))
        self.df_treated = _make_panel(2, 16, 8, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(4, 16, 8, False, seed=99)

    def _fit(
        self,
        *,
        cv_for_regularization: bool = False,
        df_donor: pd.DataFrame | None = None,
    ) -> SDIDModel:
        model = SDIDModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            cv_for_regularization=cv_for_regularization,
        )
        model.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor if df_donor is None else df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            treatment_ds=self.treatment_ds,
        )
        return model

    def _fit_cv(self) -> SDIDModel:
        """A fit with CV-selected regularization ON, so `freeze_regularization`
        has an effect to test (it reuses that CV penalty across resamples)."""
        return self._fit(cv_for_regularization=True)

    @_apply(_SDID_PATCHES)
    def test_clt_se_matches_paper_formula(self, *_mocks: Any) -> None:
        model = self._fit()
        self.assertGreater(model.n_treated_units, 1)
        inf = BootstrapInference()
        iterations = 8
        # Reproduce the bootstrap distribution the engine consumes (resamples
        # are deterministic, pulled from a single fixed-seed generator).
        pairs = inf._generate_resamples(model, iterations)
        tau_b = (
            run_redrawn_iterations(
                model, pairs, iterations, model._bootstrap_iteration_run_packed
            )[0][KEY_ESTIMATED_EFFECTS]
            .loc[AVERAGE_EFFECT]
            .values
        )
        expected_se = float(np.std(tau_b, ddof=1)) * float(
            np.sqrt((iterations - 1) / iterations)
        )

        result = inf.compute_bounds(model, method="clt", iterations=iterations)
        att = _att(model)
        self.assertEqual(result["method"], "clt")
        self.assertEqual(
            result["df"], len(model.treated_columns) + len(model.donor_columns) - 1
        )
        self.assertEqual(result["n_replicates"], iterations)
        self.assertEqual(
            (result["attempts"], result["rejected_draws"]), (iterations, 0)
        )
        self.assertAlmostEqual(result["se"], expected_se, places=9)
        self.assertAlmostEqual(result["value"], att, places=12)
        self.assertAlmostEqual(
            result["upper_ci"] - att, att - result["lower_ci"], places=9
        )

    @_apply(_SDID_PATCHES)
    def test_a_failed_refit_is_replaced_by_the_next_draw(self, *_mocks: Any) -> None:
        model = self._fit()
        inf = BootstrapInference()
        iterations = 6
        pairs = inf._generate_resamples(model, iterations + 1)
        refit = SDIDModel._refit_with_bootstrap_resample

        def fail_third_draw(self_: SDIDModel, ids: list[str]) -> dict[str, Any]:
            if ids == pairs[2][0]:
                raise NumericalError("OPTIMIZATION FAILED (LAST: SCS RETURNED STATUS")
            return refit(self_, ids)

        with patch.object(SDIDModel, "_refit_with_bootstrap_resample", fail_third_draw):
            result = inf.compute_bounds(model, method="quantile", iterations=iterations)
        kept = pairs[:2] + pairs[3:]
        tau_b = (
            run_redrawn_iterations(
                model, kept, iterations, model._bootstrap_iteration_run_packed
            )[0][KEY_ESTIMATED_EFFECTS]
            .loc[AVERAGE_EFFECT]
            .values
        )
        half = (1 - model.confidence_level) / 2

        self.assertEqual(result["n_replicates"], iterations)
        self.assertEqual(
            (result["attempts"], result["rejected_draws"]), (iterations + 1, 1)
        )
        self.assertAlmostEqual(result["invalid_draw_rate"], 1 / (iterations + 1))
        self.assertAlmostEqual(
            result["lower_ci"], float(np.quantile(tau_b, half)), places=9
        )
        self.assertTrue(any("redrawn" in n for n in model.inference_notices))

    @_apply(_SDID_PATCHES)
    def test_bootstrap_stops_when_refits_keep_failing(self, *_mocks: Any) -> None:
        model = self._fit()

        with patch.object(
            SDIDModel,
            "_refit_with_bootstrap_resample",
            side_effect=NumericalError("OPTIMIZATION FAILED"),
        ):
            with self.assertRaisesRegex(RuntimeError, "0 of 30 inference refits"):
                BootstrapInference().compute_bounds(model, iterations=3)

    @_apply(_SDID_PATCHES)
    def test_redraws_stop_when_the_draws_run_out(self, *_mocks: Any) -> None:
        model = self._fit()
        pairs = BootstrapInference()._generate_resamples(model, 3)

        with self.assertRaisesRegex(RuntimeError, "3 of 3 .* 4 are needed\\.$"):
            run_redrawn_iterations(
                model, pairs, 4, model._bootstrap_iteration_run_packed
            )

    @_apply(_SDID_PATCHES)
    def test_df_tracks_panel_units_not_iterations(self, *_mocks: Any) -> None:
        """`df` is the panel's unit count minus one: invariant to `iterations`. The SE
        still depends on `iterations`, so the width moves; the t multiplier must not."""
        model = self._fit()
        inf = BootstrapInference()
        n_units = len(model.treated_columns) + len(model.donor_columns)

        small = inf.compute_bounds(model, method="clt", iterations=4)
        large = inf.compute_bounds(model, method="clt", iterations=16)
        self.assertEqual(small["df"], n_units - 1)
        self.assertEqual(large["df"], n_units - 1)
        self.assertEqual(small["n_replicates"], 4)
        self.assertEqual(large["n_replicates"], 16)
        # half-width / SE is the t multiplier.
        self.assertAlmostEqual(
            (small["upper_ci"] - small["value"]) / small["se"],
            (large["upper_ci"] - large["value"]) / large["se"],
            places=12,
        )

        wider = self._fit(df_donor=_make_panel(7, 16, 8, False, seed=99))
        n_wider = len(wider.treated_columns) + len(wider.donor_columns)
        self.assertGreater(n_wider, n_units)
        self.assertEqual(
            inf.compute_bounds(wider, method="clt", iterations=4)["df"], n_wider - 1
        )

    @_apply(_SDID_PATCHES)
    def test_quantile_matches_percentiles(self, *_mocks: Any) -> None:
        model = self._fit()
        inf = BootstrapInference()
        iterations = 8
        pairs = inf._generate_resamples(model, iterations)
        tau_b = (
            run_redrawn_iterations(
                model, pairs, iterations, model._bootstrap_iteration_run_packed
            )[0][KEY_ESTIMATED_EFFECTS]
            .loc[AVERAGE_EFFECT]
            .values
        )
        half = (1 - model.confidence_level) / 2

        result = inf.compute_bounds(model, method="quantile", iterations=iterations)
        self.assertEqual(result["method"], "quantile")
        self.assertAlmostEqual(
            result["lower_ci"], float(np.quantile(tau_b, half)), places=9
        )
        self.assertAlmostEqual(
            result["upper_ci"], float(np.quantile(tau_b, 1 - half)), places=9
        )

    @_apply(_SDID_PATCHES)
    def test_seed_controls_resample_draws(self, *_mocks: Any) -> None:
        """`seed` makes the draw stream reproducible (same seed -> identical
        draws) and independent (different seed -> different draws). This gives
        the SE/quantile oracle tests their discriminating power: a seed-divergent
        engine would not match the externally-reconstructed `tau_b`."""
        model = self._fit()
        inf = BootstrapInference()
        iterations = 10
        draws_a = [s for s, _ in inf._generate_resamples(model, iterations, seed=0)]
        draws_a_again = [
            s for s, _ in inf._generate_resamples(model, iterations, seed=0)
        ]
        draws_b = [s for s, _ in inf._generate_resamples(model, iterations, seed=1)]
        self.assertEqual(draws_a, draws_a_again)
        self.assertNotEqual(draws_a, draws_b)

    @_apply(_SDID_PATCHES)
    def test_resamples_reject_degenerate_draws(self, *_mocks: Any) -> None:
        """Every generated draw must contain >= 1 treated and >= 1 control
        unit (Algorithm 2 step iterations rejection)."""
        model = self._fit()
        treated_set = set(model.treated_columns)
        n = model.n_treated_units + len(model.donor_columns)
        pairs = BootstrapInference()._generate_resamples(model, 25)
        self.assertEqual(len(pairs), 25)
        for sampled, _label in pairs:
            n_treated = sum(1 for u in sampled if u in treated_set)
            self.assertGreater(n_treated, 0)
            self.assertLess(n_treated, n)

    @_apply(_SDID_PATCHES)
    def test_freeze_regularization_reproduces_cv_per_draw_ci(
        self, *_mocks: Any
    ) -> None:
        """`freeze_regularization=True` reuses the main fit's CV-selected penalty
        for every resample; same `seed` -> identical draws, isolating the λ
        policy. The penalty is stable under Algorithm 2's label-preserving
        resample, so the frozen CI reproduces the per-draw-CV CI."""
        model = self._fit_cv()
        inf = BootstrapInference()
        iterations = 12
        cv = inf.compute_bounds(
            model,
            method="clt",
            iterations=iterations,
            seed=0,
            freeze_regularization=False,
        )
        frozen = inf.compute_bounds(
            model,
            method="clt",
            iterations=iterations,
            seed=0,
            freeze_regularization=True,
        )
        # Same point estimate; SE / bounds within 10% (generous for the tiny panel).
        self.assertAlmostEqual(frozen["value"], cv["value"], places=12)
        self.assertLess(abs(frozen["se"] - cv["se"]), 0.10 * abs(cv["se"]) + 1e-9)
        self.assertLess(
            abs(frozen["lower_ci"] - cv["lower_ci"]),
            0.10 * abs(cv["lower_ci"]) + 1e-6,
        )
        self.assertLess(
            abs(frozen["upper_ci"] - cv["upper_ci"]),
            0.10 * abs(cv["upper_ci"]) + 1e-6,
        )

    @_apply(_SDID_PATCHES)
    def test_freeze_regularization_skips_per_draw_cv(self, *_mocks: Any) -> None:
        """The speedup mechanism: with freeze on, the per-draw 20-candidate CV
        (`_runCVforUnitRegularization`) is NOT invoked during the resample sweep
        (the main fit's CV already ran, before this patch context); with freeze
        off it runs once per draw. Dispatch is forced serial (huge cost
        threshold) so the in-process patch observes the per-draw calls on any
        host rather than losing them to a spawned pool."""
        model = self._fit_cv()
        inf = BootstrapInference()
        iterations = 6
        with patch.object(
            _dispatch,
            "_PARALLEL_MIN_SERIAL_SECONDS",
            1e9,
        ):
            with patch.object(
                _sdid_estimation,
                "_runCVforUnitRegularization",
                wraps=_runCVforUnitRegularization,
            ) as spy_frozen:
                inf.compute_bounds(
                    model,
                    method="clt",
                    iterations=iterations,
                    seed=0,
                    freeze_regularization=True,
                )
            self.assertEqual(spy_frozen.call_count, 0)
            with patch.object(
                _sdid_estimation,
                "_runCVforUnitRegularization",
                wraps=_runCVforUnitRegularization,
            ) as spy_cv:
                inf.compute_bounds(
                    model,
                    method="clt",
                    iterations=iterations,
                    seed=0,
                    freeze_regularization=False,
                )
            self.assertEqual(spy_cv.call_count, iterations)

    @_apply(_SDID_PATCHES)
    def test_freeze_regularization_restores_attribute(self, *_mocks: Any) -> None:
        """The freeze attribute is set only for the sweep and restored after, so
        the estimator is left as found (a later default/CV bootstrap is
        unaffected)."""
        model = self._fit_cv()
        self.assertIsNone(model._bootstrap_unit_regularization_parameter)
        BootstrapInference().compute_bounds(
            model, method="clt", iterations=8, seed=0, freeze_regularization=True
        )
        self.assertIsNone(model._bootstrap_unit_regularization_parameter)

    @_apply(_SDID_PATCHES)
    def test_resample_cache_shares_one_pass(self, *_mocks: Any) -> None:
        """Two specs over the same fit that differ only in CI method (clt +
        quantile) share ONE resample/refit pass via `resample_cache`: the refit
        dispatch runs once (not twice), and both CIs are identical to the
        independently-computed (uncached) results: the bootstrap distribution
        depends only on the fit and (iterations, seed, freeze_regularization)."""
        model = self._fit()
        inf = BootstrapInference()
        iterations = 8
        uncached_clt = inf.compute_bounds(model, method="clt", iterations=iterations)
        uncached_quantile = inf.compute_bounds(
            model, method="quantile", iterations=iterations
        )

        cache: dict[tuple[int, int, bool], tuple[pd.Series, int]] = {}
        with patch.object(
            bootstrap,
            "run_redrawn_iterations",
            wraps=run_redrawn_iterations,
        ) as spy:
            cached_clt = inf.compute_bounds(
                model, method="clt", iterations=iterations, resample_cache=cache
            )
            cached_quantile = inf.compute_bounds(
                model, method="quantile", iterations=iterations, resample_cache=cache
            )
        # One shared resample/refit pass serves both variants; the cache holds it.
        self.assertEqual(spy.call_count, 1)
        self.assertIn((iterations, 0, False), cache)
        # Identical CIs vs the independent (uncached) computations.
        for key in ("lower_ci", "upper_ci", "se"):
            self.assertAlmostEqual(cached_clt[key], uncached_clt[key], places=10)
        for key in ("lower_ci", "upper_ci"):
            self.assertAlmostEqual(
                cached_quantile[key], uncached_quantile[key], places=10
            )

    @_apply(_SDID_PATCHES)
    def test_resample_cache_keyed_by_freeze_regularization(self, *_mocks: Any) -> None:
        """A frozen and an unfrozen spec over the same fit + (iterations, seed) must NOT
        share cached draws: `freeze_regularization` changes the distribution, so
        it is part of the cache key. Both trigger a resample pass; the cache holds
        both entries."""
        model = self._fit_cv()
        inf = BootstrapInference()
        iterations = 8
        cache: dict[tuple[int, int, bool], tuple[pd.Series, int]] = {}
        # Count sweeps regardless of whether the frozen fit can use the
        # direct panel calculation or needs the full refit dispatcher.
        with patch.object(
            inf, "_bootstrap_effects", wraps=inf._bootstrap_effects
        ) as spy:
            inf.compute_bounds(
                model,
                method="clt",
                iterations=iterations,
                resample_cache=cache,
                freeze_regularization=True,
            )
            inf.compute_bounds(
                model,
                method="clt",
                iterations=iterations,
                resample_cache=cache,
                freeze_regularization=False,
            )
        self.assertEqual(spy.call_count, 2)
        self.assertIn((iterations, 0, True), cache)
        self.assertIn((iterations, 0, False), cache)
