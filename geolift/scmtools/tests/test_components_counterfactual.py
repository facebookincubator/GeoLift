# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for `SCMTools.components.counterfactual`.

`components/counterfactual.py` owns all per-period counterfactual logic:
`compute_sc_counterfactual`,
`compute_sdid_counterfactual`, and the `CounterfactualBuilder` /
`WeightedTWFEEstimator` classes. The SC synthetic and the SDID τ̂ are also
exercised end-to-end by `test_sc_model.py` / `test_sdid_model.py` via full
model fits.

This file covers the component surface: `compute_sc_counterfactual` output
values + column adoption; `CounterfactualBuilder.build` shape / intercept /
reverse normalization; `build_sdid`'s two defining identities (post-period mean
gap == τ̂, λ-weighted pre-period residual == 0) and its renormalization of
non-simplex ω; and `WeightedTWFEEstimator.estimate` effect-table
shape + fast-path/PanelOLS equivalence + zero-guard / intercept-shape raises."""

from typing import cast
from unittest import TestCase

import numpy as np
import pandas as pd

from ..components import CounterfactualBuilder, WeightedTWFEEstimator
from ..components.counterfactual import _fast_path_eligible, compute_sc_counterfactual
from ..utils.constants import (
    AVERAGE_EFFECT,
    COL_TREATED,
    INTERCEPT,
    RELATIVE_EFFECT,
    TREATED_COL,
)


class TestComputeScCounterfactual(TestCase):
    """Verify compute_sc_counterfactual() constructs the synthetic control
    counterfactual by applying donor weights to the donor panel."""

    def test_no_intercept(self) -> None:
        """Without an intercept, the counterfactual should equal X @ W."""
        dates = pd.date_range("2024-01-01", periods=3)
        X = pd.DataFrame({"x_A": [1.0, 2.0, 3.0], "x_B": [4.0, 5.0, 6.0]}, index=dates)
        W = pd.Series([0.6, 0.4], index=["x_A", "x_B"])
        result = compute_sc_counterfactual(X, W)
        expected_values = X.values.dot(W.values)
        np.testing.assert_array_almost_equal(result.values.flatten(), expected_values)

    def test_with_observed_columns(self) -> None:
        """When an observed DataFrame is passed, the result should adopt its
        column names for consistent downstream use."""
        dates = pd.date_range("2024-01-01", periods=2)
        X = pd.DataFrame({"x_A": [1.0, 2.0]}, index=dates)
        W = pd.Series([1.0], index=["x_A"])
        observed = pd.DataFrame({"my_outcome": [10.0, 20.0]}, index=dates)
        result = compute_sc_counterfactual(X, W, observed=observed)
        self.assertEqual(list(result.columns), ["my_outcome"])


class CounterfactualBuilderTest(TestCase):
    def setUp(self) -> None:
        rng = np.random.RandomState(0)
        self.X = pd.DataFrame(
            {f"x_C_{i}": rng.normal(size=10) for i in range(4)},
            index=pd.date_range("2024-01-01", periods=10, freq="D"),
        )

    def test_build_returns_dataframe_with_x_index(self) -> None:
        cfb = CounterfactualBuilder()
        w = pd.Series([0.25, 0.25, 0.25, 0.25], index=self.X.columns)
        predicted = cfb.build(X=self.X, unit_weights=w, fit_intercept=False)
        self.assertIsInstance(predicted, pd.DataFrame)
        pd.testing.assert_index_equal(predicted.index, self.X.index)

    def test_build_with_intercept_applies_offset(self) -> None:
        cfb = CounterfactualBuilder()
        # 1.0 intercept + equal-weight average should shift the avg by 1
        w_with_intercept = pd.Series(
            [1.0, 0.25, 0.25, 0.25, 0.25],
            index=[INTERCEPT, *self.X.columns],
        )
        w_no_intercept = pd.Series([0.25, 0.25, 0.25, 0.25], index=self.X.columns)

        predicted_with = cfb.build(
            X=self.X, unit_weights=w_with_intercept, fit_intercept=True
        )
        predicted_without = cfb.build(
            X=self.X, unit_weights=w_no_intercept, fit_intercept=False
        )

        diff = predicted_with[TREATED_COL] - predicted_without[TREATED_COL]
        np.testing.assert_allclose(diff.values, 1.0, rtol=1e-9, atol=1e-9)

    def test_build_applies_reverse_normalization(self) -> None:
        cfb = CounterfactualBuilder()
        w = pd.Series([0.25, 0.25, 0.25, 0.25], index=self.X.columns)
        plain = cfb.build(X=self.X, unit_weights=w, fit_intercept=False)
        scaled = cfb.build(
            X=self.X,
            unit_weights=w,
            fit_intercept=False,
            normalization_mean=10.0,
            normalization_sd=2.0,
        )
        # scaled = plain * 2 + 10
        np.testing.assert_allclose(
            scaled[TREATED_COL].values,
            plain[TREATED_COL].values * 2.0 + 10.0,
            rtol=1e-9,
            atol=1e-9,
        )


class WeightedTWFEEstimatorTest(TestCase):
    """`WeightedTWFEEstimator.estimate(...)` is exercised end-to-end by the
    SDIDModel suite (`_runSDID` calls it on every fit, and `TestSDIDSnapshot`
    pins its output). This file covers structural invariants only: output
    shape, zero-guard raises, and intercept-shape validation."""

    def _make_long_panel(
        self, n_units: int = 4, n_periods: int = 6, n_treated: int = 1
    ) -> pd.DataFrame:
        rng = np.random.RandomState(0)
        rows = []
        dates = pd.date_range("2024-01-01", periods=n_periods, freq="D")
        for i in range(n_units):
            unit_fe = rng.normal(0, 1)
            for d in dates:
                rows.append(
                    {
                        "unit": f"{'T' if i < n_treated else 'C'}_{i}",
                        "ds": d,
                        "y": unit_fe + rng.normal(0, 0.1),
                        COL_TREATED: 1 if i < n_treated else 0,
                    }
                )
        return pd.DataFrame(rows)

    def test_estimate_returns_effects_dataframe(self) -> None:
        """`.estimate(...)` returns a `(2, 1)` DataFrame indexed
        `[AVERAGE_EFFECT, RELATIVE_EFFECT]` with column `TREATED_COL`."""
        panel = self._make_long_panel(n_units=4, n_periods=6, n_treated=1)
        # `pd.Timestamp(str)` is typed `NaTType | Timestamp`; narrow for the
        # estimator's `treatment_ds: pd.Timestamp` parameter.
        treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-04"))
        observed = pd.DataFrame(
            panel[panel[COL_TREATED] == 1].set_index("ds")["y"]
        ).rename(columns={"y": TREATED_COL})
        unit_weights = pd.Series(
            [0.0, 0.34, 0.33, 0.33], index=[INTERCEPT, "C_1", "C_2", "C_3"]
        )
        time_weights = pd.Series(
            [0.0, 0.34, 0.33, 0.33],
            index=[
                INTERCEPT,
                pd.Timestamp("2024-01-01"),
                pd.Timestamp("2024-01-02"),
                pd.Timestamp("2024-01-03"),
            ],
        )

        ee = WeightedTWFEEstimator()
        fit = ee.estimate(
            df_all_periods_long=panel,
            unit_weights=unit_weights,
            time_weights=time_weights,
            observed=observed,
            treatment_ds=treatment_ds,
            n_treated_units=1,
            t_treatment_periods=3,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
        )
        effects = fit
        self.assertIsInstance(effects, pd.DataFrame)
        self.assertEqual(effects.shape, (2, 1))
        self.assertEqual(list(effects.index), [AVERAGE_EFFECT, RELATIVE_EFFECT])
        self.assertEqual(list(effects.columns), [TREATED_COL])

    def test_estimate_raises_on_zero_treated_units(self) -> None:
        """The `1 / n_treated_units` fillna would `ZeroDivisionError` without
        the guard. Verify the explicit `ValueError` fires instead."""
        panel = self._make_long_panel(n_units=4, n_periods=6, n_treated=1)
        treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-04"))
        ee = WeightedTWFEEstimator()
        with self.assertRaisesRegex(ValueError, "n_treated_units.*positive integer"):
            ee.estimate(
                df_all_periods_long=panel,
                unit_weights=pd.Series(
                    [0.0, 0.5, 0.5], index=[INTERCEPT, "C_1", "C_2"]
                ),
                time_weights=pd.Series(
                    [0.0, 1.0],
                    index=[INTERCEPT, pd.Timestamp("2024-01-01")],
                ),
                observed=pd.DataFrame({TREATED_COL: [1.0, 2.0]}),
                treatment_ds=treatment_ds,
                n_treated_units=0,
                t_treatment_periods=3,
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
            )

    def test_estimate_raises_on_zero_treatment_periods(self) -> None:
        """Same shape as above but for `t_treatment_periods`. Catches the
        case where `treatment_ds` falls outside the panel range."""
        panel = self._make_long_panel(n_units=4, n_periods=6, n_treated=1)
        treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-04"))
        ee = WeightedTWFEEstimator()
        with self.assertRaisesRegex(
            ValueError, "t_treatment_periods.*positive integer"
        ):
            ee.estimate(
                df_all_periods_long=panel,
                unit_weights=pd.Series(
                    [0.0, 0.5, 0.5], index=[INTERCEPT, "C_1", "C_2"]
                ),
                time_weights=pd.Series(
                    [0.0, 1.0],
                    index=[INTERCEPT, pd.Timestamp("2024-01-01")],
                ),
                observed=pd.DataFrame({TREATED_COL: [1.0, 2.0]}),
                treatment_ds=treatment_ds,
                n_treated_units=1,
                t_treatment_periods=0,
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
            )

    def test_estimate_accepts_intercept_free_weights(self) -> None:
        """A caller whose weight estimator does not fit an intercept can pass
        raw donor- / period-indexed weights. The estimator detects the
        absence of `INTERCEPT` at index[0] and skips the intercept-drop
        step rather than silently dropping the first donor's weight."""
        panel = self._make_long_panel(n_units=4, n_periods=6, n_treated=1)
        treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-04"))
        observed = pd.DataFrame(
            panel[panel[COL_TREATED] == 1].set_index("ds")["y"]
        ).rename(columns={"y": TREATED_COL})
        ee = WeightedTWFEEstimator()
        fit = ee.estimate(
            df_all_periods_long=panel,
            unit_weights=pd.Series([0.34, 0.33, 0.33], index=["C_1", "C_2", "C_3"]),
            time_weights=pd.Series(
                [0.34, 0.33, 0.33],
                index=[
                    pd.Timestamp("2024-01-01"),
                    pd.Timestamp("2024-01-02"),
                    pd.Timestamp("2024-01-03"),
                ],
            ),
            observed=observed,
            treatment_ds=treatment_ds,
            n_treated_units=1,
            t_treatment_periods=3,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
        )
        self.assertEqual(fit.shape, (2, 1))

    def test_estimate_raises_on_unit_weights_length_mismatch(self) -> None:
        """`unit_weights` after intercept-drop must have one entry per donor.
        Anything shorter would leave donors unmapped (silently filled with
        the treated weight by the `fillna`); anything longer carries entries
        that don't correspond to any donor unit. Either signals a caller
        bug."""
        panel = self._make_long_panel(n_units=4, n_periods=6, n_treated=1)
        treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-04"))
        ee = WeightedTWFEEstimator()
        with self.assertRaisesRegex(ValueError, "one entry per donor unit"):
            ee.estimate(
                df_all_periods_long=panel,
                # 2 entries; panel has 3 donors.
                unit_weights=pd.Series(
                    [0.0, 0.5, 0.5], index=[INTERCEPT, "C_1", "C_2"]
                ),
                time_weights=pd.Series(
                    [0.0, 0.34, 0.33, 0.33],
                    index=[
                        INTERCEPT,
                        pd.Timestamp("2024-01-01"),
                        pd.Timestamp("2024-01-02"),
                        pd.Timestamp("2024-01-03"),
                    ],
                ),
                observed=pd.DataFrame({TREATED_COL: [1.0, 2.0]}),
                treatment_ds=treatment_ds,
                n_treated_units=1,
                t_treatment_periods=3,
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
            )

    def test_estimate_raises_on_time_weights_length_mismatch(self) -> None:
        """Same shape as above but for `time_weights` and pre-treatment
        period count."""
        panel = self._make_long_panel(n_units=4, n_periods=6, n_treated=1)
        treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-04"))
        ee = WeightedTWFEEstimator()
        with self.assertRaisesRegex(ValueError, "one entry per pre-treatment period"):
            ee.estimate(
                df_all_periods_long=panel,
                unit_weights=pd.Series(
                    [0.0, 0.34, 0.33, 0.33],
                    index=[INTERCEPT, "C_1", "C_2", "C_3"],
                ),
                # 1 entry; panel has 3 pre-treatment periods.
                time_weights=pd.Series([1.0], index=[pd.Timestamp("2024-01-01")]),
                observed=pd.DataFrame({TREATED_COL: [1.0, 2.0]}),
                treatment_ds=treatment_ds,
                n_treated_units=1,
                t_treatment_periods=3,
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
            )

    # ---- Closed-form fast path (τ̂ ω/λ double difference) ----

    def _make_balanced_setup(
        self,
    ) -> tuple[pd.DataFrame, pd.Series, pd.Series, pd.DataFrame, pd.Timestamp]:
        """Balanced multi-treated panel plus valid ω/λ weights, an observed
        (treated-collapsed) frame, and the treatment date: the inputs
        `estimate(...)` expects. 6 units (2 treated / 4 donors), 8 periods
        (5 pre / 3 post)."""
        n_units, n_periods, n_treated, n_pre = 6, 8, 2, 5
        rng = np.random.RandomState(1)
        dates = pd.date_range("2024-01-01", periods=n_periods, freq="D")
        treatment_ds = cast(pd.Timestamp, dates[n_pre])
        unit_fe = rng.normal(size=n_units)
        time_fe = rng.normal(size=n_periods)
        rows = []
        for i in range(n_units):
            treated = 1 if i < n_treated else 0
            uid = f"{'T' if treated else 'C'}_{i}"
            for t, d in enumerate(dates):
                post = 1 if t >= n_pre else 0
                rows.append(
                    {
                        "unit": uid,
                        "ds": d,
                        "y": (
                            10
                            + unit_fe[i]
                            + time_fe[t]
                            + 3.0 * treated * post
                            + rng.normal(0, 0.1)
                        ),
                        COL_TREATED: treated,
                    }
                )
        panel = pd.DataFrame(rows)
        donor_ids = [f"C_{i}" for i in range(n_treated, n_units)]
        unit_weights = pd.Series(
            [0.0, 0.4, 0.3, 0.2, 0.1], index=[INTERCEPT, *donor_ids]
        )
        time_weights = pd.Series(
            [0.0, 0.3, 0.25, 0.2, 0.15, 0.1], index=[INTERCEPT, *dates[:n_pre]]
        )
        observed = (
            panel[panel[COL_TREATED] == 1]
            .groupby("ds")["y"]
            .mean()
            .to_frame()
            .rename(columns={"y": TREATED_COL})
        )
        return panel, unit_weights, time_weights, observed, treatment_ds

    def _estimate(
        self,
        panel: pd.DataFrame,
        unit_weights: pd.Series,
        time_weights: pd.Series,
        observed: pd.DataFrame,
        treatment_ds: pd.Timestamp,
        **kw: bool,
    ) -> pd.DataFrame:
        return WeightedTWFEEstimator().estimate(
            df_all_periods_long=panel,
            unit_weights=unit_weights,
            time_weights=time_weights,
            observed=observed,
            treatment_ds=treatment_ds,
            n_treated_units=2,
            t_treatment_periods=3,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            **kw,
        )

    def test_fast_path_matches_panelols(self) -> None:
        """On a balanced covariate-free panel the closed-form fast path returns
        the same effects (both AVERAGE_EFFECT and RELATIVE_EFFECT) as the
        weighted PanelOLS: the same estimator, two solvers."""
        setup = self._make_balanced_setup()
        fast = self._estimate(*setup)  # has_covariates defaults False -> fast path
        slow = self._estimate(*setup, has_covariates=True)  # forces PanelOLS
        np.testing.assert_allclose(
            fast.to_numpy(), slow.to_numpy(), rtol=1e-9, atol=1e-9
        )

    def test_fast_path_matches_panelols_nonconvex_weights(self) -> None:
        """The jackknife (Algorithm 3) freezes the main-fit weights and drops
        the left-out donor's weight WITHOUT renormalizing, so a donor-drop refit
        arrives with Σω < 1. The closed form renormalizes internally, so it still
        matches PanelOLS exactly; this is what lets the fast path cover every
        jackknife refit rather than falling back."""
        panel, unit_weights, time_weights, _, treatment_ds = self._make_balanced_setup()
        drop = "C_5"
        keep = [c for c in unit_weights.index if c not in (INTERCEPT, drop)]
        # frozen main-fit weights with the dropped donor removed, NOT renormalized
        uw = unit_weights[[INTERCEPT, *keep]]
        self.assertLess(float(uw.drop(INTERCEPT).sum()), 1.0)  # confirm Σω < 1
        reduced = panel[panel["unit"] != drop]
        observed = (
            reduced[reduced[COL_TREATED] == 1]
            .groupby("ds")["y"]
            .mean()
            .to_frame()
            .rename(columns={"y": TREATED_COL})
        )
        fast = self._estimate(reduced, uw, time_weights, observed, treatment_ds)
        slow = self._estimate(
            reduced, uw, time_weights, observed, treatment_ds, has_covariates=True
        )
        np.testing.assert_allclose(
            fast.to_numpy(), slow.to_numpy(), rtol=1e-9, atol=1e-9
        )

    def test_fast_path_eligibility(self) -> None:
        """Fast path fires for a balanced, covariate-free, no-extra-FE,
        single-adoption block (weight convexity is NOT required; the closed
        form renormalizes ω/λ). Covariates, extra fixed effects, or an
        unbalanced panel defer to PanelOLS."""
        panel, _, _, _, treatment_ds = self._make_balanced_setup()

        def eligible(df: pd.DataFrame, **flags: bool) -> bool:
            return _fast_path_eligible(
                df_all_periods_long=df,
                treatment_ds=treatment_ds,
                unit_id_var="unit",
                date_var="ds",
                has_covariates=flags.get("has_covariates", False),
                has_extra_fixed_effects=flags.get("has_extra_fixed_effects", False),
            )

        self.assertTrue(eligible(panel))
        self.assertFalse(eligible(panel, has_covariates=True))
        self.assertFalse(eligible(panel, has_extra_fixed_effects=True))
        # unbalanced: one row short of the rectangular count
        self.assertFalse(eligible(panel.iloc[:-1]))

    def test_unbalanced_falls_back_to_panelols(self) -> None:
        """A missing (unit, period) cell makes the closed form ineligible;
        `estimate(...)` still returns a finite (2, 1) effect via PanelOLS."""
        panel, unit_weights, time_weights, observed, treatment_ds = (
            self._make_balanced_setup()
        )
        # Drop a post-period donor cell (keeps donor + pre-period counts intact
        # so weight-length validation still passes).
        keep = ~((panel["unit"] == "C_5") & (panel["ds"] == panel["ds"].max()))
        effects = self._estimate(
            panel[keep], unit_weights, time_weights, observed, treatment_ds
        )
        self.assertEqual(effects.shape, (2, 1))
        self.assertTrue(bool(np.isfinite(effects.to_numpy()).all()))


class CounterfactualBuilderSdidTest(TestCase):
    """`CounterfactualBuilder.build_sdid`: the SDID DiD-form counterfactual, via
    its two defining identities (post-period mean gap == τ̂; λ-weighted pre-period
    residual == 0) and the renormalization that keeps them when Σω != 1, which is
    the jackknife-style dropped-donor case."""

    def setUp(self) -> None:
        n_pre = 5
        dates = pd.date_range("2024-01-01", periods=n_pre + 3, freq="D")
        rng = np.random.RandomState(3)
        self.donor_ids = [f"C_{i}" for i in range(4)]
        self.treatment_ds = cast(pd.Timestamp, dates[n_pre])
        self.pre = dates < self.treatment_ds
        self.post = dates >= self.treatment_ds
        self.donor_wide = pd.DataFrame(
            10.0 + rng.normal(size=(len(dates), len(self.donor_ids))),
            index=dates,
            columns=self.donor_ids,
        )
        self.observed = pd.DataFrame(
            {TREATED_COL: 12.0 + rng.normal(size=len(dates))}, index=dates
        )
        self.treated_pre_profile = self.observed.loc[self.pre, TREATED_COL].to_numpy(
            dtype=float
        )
        self.omega = np.array([0.4, 0.3, 0.2, 0.1])
        self.lam = np.array([0.3, 0.25, 0.2, 0.15, 0.1])
        self.time_weights = pd.Series(
            [0.0, *self.lam], index=[INTERCEPT, *dates[:n_pre]]
        )

    def _build(self, omega_scale: float = 1.0) -> pd.DataFrame:
        return CounterfactualBuilder().build_sdid(
            observed=self.observed,
            donor_wide=self.donor_wide,
            treated_pre_profile=self.treated_pre_profile,
            unit_weights=pd.Series(
                [0.0, *(self.omega * omega_scale)],
                index=[INTERCEPT, *self.donor_ids],
            ),
            time_weights=self.time_weights,
            treatment_ds=self.treatment_ds,
        )

    def test_post_mean_gap_equals_the_double_difference(self) -> None:
        """τ̂ = g_tr - Σ ω_j g_j with g_i = mean(post_i) - λ'x_i, computed here
        independently of the builder."""
        g_treated = float(
            self.observed.loc[self.post, TREATED_COL].mean()
            - self.lam @ self.treated_pre_profile
        )
        g_donors = self.donor_wide.loc[self.post].to_numpy(dtype=float).mean(axis=0) - (
            self.donor_wide.loc[self.pre].to_numpy(dtype=float).T @ self.lam
        )
        expected = g_treated - float(self.omega @ g_donors)

        cf = self._build()
        gap = float(
            self.observed.loc[self.post, TREATED_COL].mean()
            - cf.loc[self.post, TREATED_COL].mean()
        )
        self.assertAlmostEqual(gap, expected, places=12)

    def test_lambda_weighted_pre_residual_is_zero(self) -> None:
        residual = (
            (self.observed - self._build())
            .loc[self.pre, TREATED_COL]
            .to_numpy(dtype=float)
        )
        self.assertAlmostEqual(float(self.lam @ residual), 0.0, places=12)

    def test_renormalizes_non_simplex_weights(self) -> None:
        """A jackknife donor-drop leaves Σω != 1. The double difference is not
        invariant to that rescale, so the builder must renormalize; otherwise the
        counterfactual, and the τ̂ read off it, would move."""
        pd.testing.assert_frame_equal(self._build(), self._build(omega_scale=0.6))

    def test_weights_align_to_donor_columns_by_label(self) -> None:
        """omega is applied positionally against `donor_wide`, so a weight Series
        in a different index order must still pair each donor with its own
        weight."""
        shuffled = pd.Series([0.0, *self.omega], index=[INTERCEPT, *self.donor_ids])[
            [INTERCEPT, *reversed(self.donor_ids)]
        ]
        pd.testing.assert_frame_equal(
            self._build(),
            CounterfactualBuilder().build_sdid(
                observed=self.observed,
                donor_wide=self.donor_wide,
                treated_pre_profile=self.treated_pre_profile,
                unit_weights=shuffled,
                time_weights=self.time_weights,
                treatment_ds=self.treatment_ds,
            ),
        )

    def test_columns_and_index_follow_observed(self) -> None:
        cf = self._build()
        self.assertEqual(list(cf.columns), list(self.observed.columns))
        pd.testing.assert_index_equal(cf.index, self.observed.index)
