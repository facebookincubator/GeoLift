# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import logging
from typing import Any, Callable
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd

from ..components import _solvers
from ..inference.config import Permutation
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..utils.main import REPORT_LOGGER_NAME


def _make_panel(
    n_units: int,
    n_periods: int,
    treatment_period: int,
    treated: bool,
    treatment_effect: float = 0.0,
    seed: int = 0,
) -> pd.DataFrame:
    """Build a balanced panel suitable for SCModel and SDIDModel fits."""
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


def _assert_results_equal(test: TestCase, lhs: dict, rhs: dict, label: str) -> None:
    """Compare two inference-result dicts; DataFrames compared structurally,
    scalars by exact equality, nested dicts recursively."""
    test.assertEqual(set(lhs.keys()), set(rhs.keys()), f"{label}: key mismatch")
    for key in lhs:
        lval, rval = lhs[key], rhs[key]
        ctx = f"{label}[{key!r}]"
        if isinstance(lval, pd.DataFrame):
            pd.testing.assert_frame_equal(lval, rval, obj=ctx)
        elif isinstance(lval, pd.Series):
            pd.testing.assert_series_equal(lval, rval, obj=ctx)
        elif isinstance(lval, dict):
            _assert_results_equal(test, lval, rval, ctx)
        elif isinstance(lval, float) and np.isnan(lval):
            test.assertTrue(np.isnan(rval), f"{ctx}: expected NaN")
        else:
            test.assertEqual(lval, rval, ctx)


_SC_PATCHES = [
    patch.object(logging.getLogger(REPORT_LOGGER_NAME), "disabled", True),
]

_SDID_PATCHES = [
    patch.object(logging.getLogger(REPORT_LOGGER_NAME), "disabled", True),
    # SDIDModel reaches _print_weights through MSPEWeightEstimator.fit().
    patch.object(_solvers, "_print_weights"),
]


def _apply(patches: list) -> Callable:
    def decorator(func: Callable) -> Callable:
        for p in reversed(patches):
            func = p(func)
        return func

    return decorator


class TestSCModelDeterminism(TestCase):
    """Locks in that SCModel placebo/permutation/bootstrap loops produce
    bit-identical results across runs.

    Placebo iterates donor column names (deterministic by construction).
    Permutation does the same. Bootstrap seeds each iteration via
    np.random.default_rng(i). If this test fails, a change has introduced
    hidden non-determinism.
    """

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated = _make_panel(
            n_units=1,
            n_periods=20,
            treatment_period=10,
            treated=True,
            treatment_effect=2.0,
            seed=42,
        )
        self.df_donor = _make_panel(
            n_units=6,
            n_periods=20,
            treatment_period=10,
            treated=False,
            seed=99,
        )

    def _fit(self, **flags: Any) -> SCModel:
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            remove_outliers=False,
            **flags,
        )
        model.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )
        return model

    @_apply(_SC_PATCHES)
    def test_placebo_deterministic(self, *_mocks: Any) -> None:
        a = self._fit(
            do_placebo_analysis=True, do_permutation_test=False, do_bootstrap=False
        )
        b = self._fit(
            do_placebo_analysis=True, do_permutation_test=False, do_bootstrap=False
        )
        _assert_results_equal(
            self, a.placebo_results, b.placebo_results, "placebo_results"
        )

    @_apply(_SC_PATCHES)
    def test_permutation_deterministic(self, *_mocks: Any) -> None:
        # Permutation runs via `compute_bounds`; the headline CI must
        # be run-to-run identical. Use the static-pool `clt` variant.
        a = self._fit(
            do_placebo_analysis=False, inference=[Permutation(ci_method="clt")]
        )
        b = self._fit(
            do_placebo_analysis=False, inference=[Permutation(ci_method="clt")]
        )
        pd.testing.assert_frame_equal(a.cis_for_main_effects, b.cis_for_main_effects)


class TestSDIDModelDeterminism(TestCase):
    """Locks in SDIDModel placebo determinism for both the single-treated
    path (iterates donor column names) and the multi-treated path
    (samples from the i-th child of SeedSequence(seed))."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_donor = _make_panel(
            n_units=8,
            n_periods=20,
            treatment_period=10,
            treated=False,
            seed=99,
        )

    def _fit(self, df_treated: pd.DataFrame, **flags: Any) -> SDIDModel:
        model = SDIDModel(
            verbose=False,
            do_backdating=False,
            **flags,
        )
        model.fit(
            df_treated=df_treated,
            df_donor=self.df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )
        return model

    @_apply(_SDID_PATCHES)
    def test_placebo_single_treated_deterministic(self, *_mocks: Any) -> None:
        df_treated = _make_panel(
            n_units=1,
            n_periods=20,
            treatment_period=10,
            treated=True,
            treatment_effect=2.0,
            seed=42,
        )
        a = self._fit(df_treated, do_placebo_analysis=True)
        b = self._fit(df_treated, do_placebo_analysis=True)
        _assert_results_equal(
            self, a.placebo_results, b.placebo_results, "placebo_results"
        )

    @_apply(_SDID_PATCHES)
    def test_placebo_multi_treated_deterministic(self, *_mocks: Any) -> None:
        df_treated = _make_panel(
            n_units=2,
            n_periods=20,
            treatment_period=10,
            treated=True,
            treatment_effect=2.0,
            seed=42,
        )
        # At n_treated = 2 the default headline engine is the freeze-λ bootstrap,
        # and the placebo sensitivity summary also runs (2 < 8 donors) via the
        # multi-treated sampled sweep (one SeedSequence child per iteration). Both
        # must be run-to-run identical.
        a = self._fit(df_treated, do_placebo_analysis=True, placebo_iterations=5)
        b = self._fit(df_treated, do_placebo_analysis=True, placebo_iterations=5)
        pd.testing.assert_frame_equal(a.cis_for_main_effects, b.cis_for_main_effects)
        _assert_results_equal(
            self, a.placebo_results, b.placebo_results, "placebo_results"
        )
