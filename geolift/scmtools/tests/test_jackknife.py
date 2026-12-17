# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for `JackknifeInference.compute_bounds`.

Two leave-one-out regimes:
* Multi-treated SDID: Algorithm 3 (frozen-weight all-unit LOO, `V = (N-1)/N · Σ
  (tau_(-i) - tau_hat)²`, centered at the full-sample tau_hat).
* Single-treated SC: controls-only Efron-Tukey (donor-pool LOO, `V =
  (N_co-1)/N_co · Σ (tau_(-j) - tau_bar)²`, centered at the LOO mean).
Both expose `compute_bounds` + the `{value, lower_ci, upper_ci, ...}` output."""

import logging
from typing import Any, Callable, cast
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd

from ..components import _solvers
from ..inference._dispatch import run_jackknife_iterations
from ..inference.jackknife import JackknifeInference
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


def _apply(patches: list) -> Callable:
    def decorator(func: Callable) -> Callable:
        for p in reversed(patches):
            func = p(func)
        return func

    return decorator


class JackknifeValidationTest(TestCase):
    def test_invalid_method_raises(self) -> None:
        model = object.__new__(SDIDModel)
        with self.assertRaisesRegex(ValueError, "Invalid method"):
            JackknifeInference().compute_bounds(model, method="quantile")  # type: ignore[arg-type]


class JackknifeSCControlsOnlyTest(TestCase):
    """N_treated == 1 SCModel → controls-only Efron-Tukey LOO over the donor
    pool. SCModel is always single-treated and sets
    `supports_controls_only_jackknife`."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-11"))
        self.df_treated = _make_panel(1, 20, 10, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(4, 20, 10, False, seed=99)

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
    def test_controls_only_se_matches_efron_tukey(self, *_mocks: Any) -> None:
        model = self._fit()
        self.assertEqual(model.n_treated_units, 1)
        inf = JackknifeInference()

        # Reproduce the donor-pool LOO distribution + Efron-Tukey SE.
        pairs = inf._generate_controls_loo_pairs(model)
        self.assertEqual(len(pairs), len(model.donor_columns))
        per_iter = run_jackknife_iterations(model, pairs)
        att = float(
            model.main_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT, TREATED_COL]
        )
        tau_loo = per_iter[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].values
        n_co = int(tau_loo.shape[0])
        expected_se = float(
            np.sqrt((n_co - 1) / n_co * np.sum((tau_loo - tau_loo.mean()) ** 2))
        )

        result = inf.compute_bounds(model, method="clt")
        self.assertEqual(result["method"], "clt")
        self.assertEqual(result["loo_scope"], "controls_only")
        self.assertEqual(result["n_units"], n_co)
        self.assertEqual(result["n_units"], len(model.donor_columns))
        self.assertEqual(result["df"], n_co - 1)
        self.assertAlmostEqual(result["se"], expected_se, places=9)
        self.assertAlmostEqual(result["value"], att, places=12)
        self.assertAlmostEqual(
            result["upper_ci"] - att, att - result["lower_ci"], places=9
        )


class JackknifeSDIDSingleTreatedControlsOnlyTest(TestCase):
    """N_treated == 1 SDID → controls-only (Efron-Tukey) full-refit donor LOO.
    SDID sets `supports_controls_only_jackknife`, and `_refit_with_jackknife_loo`
    fully re-estimates ω/λ/τ over the reduced donor pool (no frozen weights),
    giving a τ̂-centered SE: a second single-treated option alongside placebo."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-11"))
        self.df_treated = _make_panel(1, 20, 10, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(4, 20, 10, False, seed=99)

    @_apply(_SDID_PATCHES)
    def test_sdid_single_treated_controls_only_runs(self, *_mocks: Any) -> None:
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
        self.assertTrue(model.supports_controls_only_jackknife)

        att = float(
            model.main_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT, TREATED_COL]
        )
        result = JackknifeInference().compute_bounds(model, method="clt")
        self.assertEqual(result["method"], "clt")
        # Routes to the controls-only donor LOO, not Algorithm 3's all-units LOO.
        self.assertEqual(result["loo_scope"], "controls_only")
        self.assertEqual(result["n_units"], len(model.donor_columns))
        self.assertEqual(result["df"], len(model.donor_columns) - 1)
        self.assertAlmostEqual(result["value"], att, places=12)
        # CI is symmetric about the full-sample τ̂ (value), i.e. centered on it.
        self.assertAlmostEqual(
            result["upper_ci"] - att, att - result["lower_ci"], places=9
        )


class JackknifeSDIDAlgorithm3Test(TestCase):
    """SDID multi-treated Algorithm 3 (frozen-weight LOO)."""

    def setUp(self) -> None:
        self.treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-09"))
        self.df_treated = _make_panel(2, 16, 8, True, treatment_effect=2.0, seed=42)
        self.df_donor = _make_panel(4, 16, 8, False, seed=99)

    def _fit(self) -> SDIDModel:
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
        return model

    @_apply(_SDID_PATCHES)
    def test_clt_se_matches_algorithm3(self, *_mocks: Any) -> None:
        model = self._fit()
        self.assertGreater(model.n_treated_units, 1)
        inf = JackknifeInference()

        # Reproduce the LOO distribution + Algorithm 3 SE the engine computes.
        pairs = inf._generate_loo_pairs(model)
        per_iter = run_jackknife_iterations(model, pairs)
        estimated_effects = model.main_results[KEY_ESTIMATED_EFFECTS]
        att = float(estimated_effects.loc[AVERAGE_EFFECT, TREATED_COL])
        # Paper Algorithm 3 uses the raw LOO SDID estimates τ̂_(-i), centered at
        # the full-sample τ̂, with no relative-effect rescaling.
        tau_loo = per_iter[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].values
        n_total = int(tau_loo.shape[0])
        expected_se = float(np.sqrt(np.mean((tau_loo - att) ** 2) * (n_total - 1)))

        result = inf.compute_bounds(model, method="clt")
        self.assertEqual(result["method"], "clt")
        self.assertEqual(result["loo_scope"], "all_units")
        self.assertEqual(result["df"], n_total - 1)
        self.assertEqual(result["n_units"], n_total)
        self.assertAlmostEqual(result["se"], expected_se, places=9)
        self.assertAlmostEqual(result["value"], att, places=12)
        self.assertAlmostEqual(
            result["upper_ci"] - att, att - result["lower_ci"], places=9
        )
