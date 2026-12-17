# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for `ASCModel` (augmented / ridge-debiased SC).

The tests verify the augmented-SC *properties*: λ→∞ recovers the classic simplex
anchor, small λ extrapolates and improves the pre-period fit, CV selects a
finite penalty, and the selected penalty is reused / warm-startable."""

from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd

from ..configs import StudyConfig
from ..methods import asc_model
from ..methods.asc_model import ASCModel
from ..methods.sc_model import SCModel
from ..utils.constants import (
    INTERCEPT,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_UNIT_WEIGHTS,
    TREATED_COL,
)


def _make_panel(
    seed: int = 0, n_donors: int = 5, n_periods: int = 24
) -> tuple[pd.DataFrame, pd.DataFrame, pd.Timestamp]:
    """Balanced long-format panel where the treated unit is an EXTRAPOLATION
    of the donors: a non-convex combination (`1.5*C0 - 0.5*C1`) that lies
    outside the donor convex hull. Classic simplex SC (non-negative, sum-to-one)
    cannot replicate it, so the ridge augmentation has real room to improve the
    pre-period fit."""
    rng = np.random.RandomState(seed)
    dates = pd.date_range("2020-01-01", periods=n_periods, freq="MS")
    donor_series = {
        f"C{i}": np.asarray(rng.normal(100, 10, n_periods)).cumsum()
        for i in range(n_donors)
    }
    df_donor = pd.concat(
        [
            pd.DataFrame({"unit": unit, "ds": dates, "y": s})
            for unit, s in donor_series.items()
        ],
        ignore_index=True,
    )
    treated_y = (
        1.5 * donor_series["C0"]
        - 0.5 * donor_series["C1"]
        + rng.normal(0, 1, n_periods)
    )
    df_treated = pd.DataFrame({"unit": "T1", "ds": dates, "y": treated_y})
    return df_treated, df_donor, dates[18]


_FIT_KWARGS = {
    "outcome_var": "y",
    "covariates": [],
    "date_var": "ds",
    "unit_id_var": "unit",
}

_QUIET = {
    "do_backdating": False,
    "do_placebo_analysis": False,
    "remove_outliers": False,
    "print_weights": False,
    "verbose": False,
}


def _pre_period_mspe(model: ASCModel, treatment_ds: pd.Timestamp) -> float:
    obs = model.main_results[KEY_OBSERVED]
    pred = model.main_results[KEY_PREDICTED]
    pre = obs.index < treatment_ds
    resid = obs.loc[pre, TREATED_COL].to_numpy() - pred.loc[pre, TREATED_COL].to_numpy()
    return float((resid**2).mean())


class ASCModelTest(TestCase):
    def setUp(self) -> None:
        self.df_treated, self.df_donor, self.treatment_ds = _make_panel()

    def _fit(self, model: ASCModel) -> ASCModel:
        return model.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            treatment_ds=self.treatment_ds,
            **_FIT_KWARGS,
        )

    def test_fit_study_matches_legacy(self) -> None:
        """`fit(study=...)` reproduces the legacy `fit(...)` for ASC."""
        legacy = self._fit(ASCModel(**_QUIET))
        study = StudyConfig.from_legacy(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            treatment_ds=self.treatment_ds,
            **_FIT_KWARGS,
        )
        from_study = ASCModel(**_QUIET).fit(study=study)
        pd.testing.assert_series_equal(
            from_study.main_results[KEY_UNIT_WEIGHTS],
            legacy.main_results[KEY_UNIT_WEIGHTS],
        )
        pd.testing.assert_frame_equal(
            from_study.main_results[KEY_PREDICTED],
            legacy.main_results[KEY_PREDICTED],
        )

    def test_fit_intercept_ignores_a_unit_level_shift(self) -> None:
        """With unit fixed effects, a constant added to every period of the
        treated unit or of one donor leaves the effect unchanged; without them
        the treated shift moves it."""

        def att(fit_intercept: bool, unit: str | None) -> float:
            treated, donor = self.df_treated.copy(), self.df_donor.copy()
            if unit == "T1":
                treated["y"] += 50.0
            elif unit is not None:
                donor.loc[donor["unit"] == unit, "y"] += 50.0
            model = ASCModel(fit_intercept=fit_intercept, **_QUIET).fit(
                df_treated=treated,
                df_donor=donor,
                treatment_ds=self.treatment_ds,
                **_FIT_KWARGS,
            )
            return float(model.result().att)

        base = att(True, None)
        for unit in ("T1", "C2"):
            with self.subTest(unit=unit):
                self.assertAlmostEqual(att(True, unit), base, delta=1e-6)
        self.assertGreater(abs(att(False, "T1") - att(False, None)), 1.0)

    def test_cv_selects_finite_positive_lambda(self) -> None:
        model = self._fit(ASCModel(**_QUIET))
        self.assertIsNotNone(model.lambda_)
        self.assertTrue(np.isfinite(model.lambda_))
        self.assertGreater(model.lambda_, 0.0)
        self.assertEqual(model.method, "asc")

    def test_explicit_lambda_skips_cv(self) -> None:
        model = self._fit(ASCModel(lambda_=1.0, **_QUIET))
        self.assertEqual(model.lambda_, 1.0)

    def test_large_lambda_recovers_simplex_anchor(self) -> None:
        """λ→∞ shrinks the ridge correction to zero, so the augmented weights
        collapse back onto the classic simplex SC weights (sum ≈ 1,
        non-negative); the unit intercept is a separate entry."""
        model = self._fit(ASCModel(lambda_=1e12, **_QUIET))
        w = model.main_results[KEY_UNIT_WEIGHTS].drop(INTERCEPT)
        self.assertAlmostEqual(float(w.sum()), 1.0, places=3)
        self.assertGreaterEqual(float(w.min()), -1e-4)

    def test_small_lambda_improves_pre_fit(self) -> None:
        """Small λ lets the augmentation extrapolate, driving the pre-period
        fit error below the near-classic (large-λ) fit."""
        small = self._fit(ASCModel(lambda_=1e-8, **_QUIET))
        large = self._fit(ASCModel(lambda_=1e12, **_QUIET))
        self.assertLess(
            _pre_period_mspe(small, self.treatment_ds),
            _pre_period_mspe(large, self.treatment_ds),
        )

    def test_warm_start_copies_selected_lambda(self) -> None:
        fitted = self._fit(ASCModel(**_QUIET))
        warm = ASCModel(**_QUIET).warm_start_from(fitted)
        self.assertEqual(warm.lambda_, fitted.lambda_)
        # A warm-started fit keeps the pinned lambda (no re-CV).
        with patch.object(
            asc_model, "_cross_validate_aug_lambda", side_effect=AssertionError("CV")
        ):
            self._fit(warm)
        self.assertEqual(warm.lambda_, fitted.lambda_)


def _covariate_study(gap: float = 25.0) -> StudyConfig:
    """Untreated panel whose treated unit is `gap` plus an exact mix of the
    donors' outcomes, with a covariate that the same mix matches in levels."""
    rng = np.random.RandomState(3)
    dates = pd.date_range("2020-01-01", periods=30, freq="D")
    w = np.array([0.5, 0.3, 0.2])
    donor_y = 100 + np.asarray(rng.normal(0, 5, (3, 30))).cumsum(axis=1)
    donor_cov = 50 + np.asarray(rng.normal(0, 5, (3, 30))).cumsum(axis=1)
    frames = [
        pd.DataFrame(
            {"unit": "T", "ds": dates, "y": gap + w @ donor_y, "cov": w @ donor_cov}
        )
    ] + [
        pd.DataFrame(
            {"unit": f"C{j}", "ds": dates, "y": donor_y[j], "cov": donor_cov[j]}
        )
        for j in range(3)
    ]
    panel = pd.concat(frames, ignore_index=True)
    panel["treated"] = (panel["unit"] == "T").astype(int)
    return StudyConfig(
        panel=panel,
        outcome_var="y",
        unit_id_var="unit",
        date_var="ds",
        treatment_var="treated",
        treatment_ds=dates[22],
        covariates=["cov"],
    )


class CovariateInterceptTest(TestCase):
    def test_outcome_level_gap_is_absorbed_with_covariates_in_levels(self) -> None:
        """The intercept fits the outcome rows only, so a level shift of an exact
        donor mix, with its covariate matched in levels, has zero effect."""
        study = _covariate_study()
        for model in (
            SCModel(inference=[], **_QUIET),
            ASCModel(inference=[], **_QUIET),
        ):
            with self.subTest(model=type(model).__name__):
                self.assertAlmostEqual(
                    model.fit(study=study).result().att, 0.0, delta=1e-3
                )
