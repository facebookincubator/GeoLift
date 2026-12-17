# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Power-of-ten scaling at `normalize_data=False`: the outcome and each covariate
get their own factor, so a power-of-ten change of a covariate's units does not
change the weights, and
backdating reuses the main fit's factors so a pinned penalty keeps its units."""

import math
from typing import Any, cast
from unittest import TestCase

import numpy as np
import pandas as pd

from ..configs import StudyConfig
from ..datasets import load_abadie_et_al_2010
from ..inference.config import Jackknife, Placebo
from ..methods.asc_model import ASCModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..utils.constants import (
    AVERAGE_EFFECT,
    INTERCEPT,
    KEY_ESTIMATED_EFFECTS,
    KEY_PSEUDO_TREATMENT_DS,
    NORM_STD,
    TREATED_COL,
)
from ..utils.data_prep import _power_of_ten_scale, prep_data_for_modeling

_SCALES: tuple[float, ...] = (1e-3, 1e3)
_RTOL: float = 1e-6


def _reference(level: float) -> pd.DataFrame:
    return pd.DataFrame({TREATED_COL: [level] * 3, "x_a": [level] * 3})


class PowerOfTenScaleTest(TestCase):
    def test_factor_puts_the_level_in_10_to_100(self) -> None:
        for level, factor in (
            (5.0, 0.1),
            (50.0, 1.0),
            (99.6, 1.0),
            (100.0, 10.0),
            (0.03, 1e-3),
            (-250.0, 10.0),
        ):
            with self.subTest(level=level):
                got = _power_of_ten_scale(_reference(level))
                self.assertTrue(math.isclose(got, factor, rel_tol=1e-12), got)

    def test_zero_or_non_finite_level_gives_one(self) -> None:
        for level in (0.0, np.nan, np.inf):
            with self.subTest(level=level):
                self.assertEqual(_power_of_ten_scale(_reference(level)), 1.0)

    def test_larger_of_treated_and_donor_median_sets_the_level(self) -> None:
        ref = pd.DataFrame({TREATED_COL: [0.2, 0.3, 0.4], "x_a": [7.0, 8.0, 9.0]})
        self.assertEqual(_power_of_ten_scale(ref), 0.1)

    def test_each_covariate_gets_its_own_factor(self) -> None:
        dates = pd.date_range("2024-01-01", periods=6, freq="D")
        rng = np.random.default_rng(0)

        def frame(units: list[str], outcome: float, cov: float) -> pd.DataFrame:
            n = len(units) * len(dates)
            return pd.DataFrame(
                {
                    "ds": np.tile(dates, len(units)),
                    "unit_id": np.repeat(units, len(dates)),
                    "outcome": outcome + rng.uniform(-5.0, 5.0, n),
                    "cov": cov * (1.0 + rng.uniform(-0.1, 0.1, n)),
                }
            )

        df_treated = frame(["treated"], 300.0, 0.03)
        df_donor = frame(["donor_a", "donor_b"], 300.0, 0.03)
        treatment_ds = cast(pd.Timestamp, pd.Timestamp("2024-01-05"))
        _, df_pre, norm_params, _ = prep_data_for_modeling(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="outcome",
            covariates=["cov"],
            date_var="ds",
            treatment_ds=treatment_ds,
            unit_id_var="unit_id",
            normalize_data=False,
        )
        self.assertEqual(norm_params.loc[NORM_STD].tolist(), [10.0] * 3)
        n_pre = int((dates < treatment_ds).sum())
        stacked = df_pre.iloc[n_pre:][TREATED_COL].to_numpy()
        raw = df_treated.loc[df_treated["ds"] < treatment_ds, "cov"].to_numpy()
        np.testing.assert_allclose(stacked, raw / 1e-3, rtol=1e-12)


def _prop99(outcome_scale: float, cov_scale: float) -> StudyConfig:
    df = load_abadie_et_al_2010()
    panel = pd.DataFrame(
        {
            "state": df["statename"].astype(str),
            "year": pd.to_datetime(df["year"].astype(str), format="%Y"),
            "cigsale": df["cigsale"].astype(float) * outcome_scale,
            "retprice": df["retprice"].astype(float) * cov_scale,
            "treated": (df["statename"] == "California").astype(int),
        }
    )
    return StudyConfig(
        panel=panel,
        outcome_var="cigsale",
        unit_id_var="state",
        date_var="year",
        treatment_var="treated",
        treatment_ds=pd.to_datetime("1989", format="%Y"),
        covariates=["retprice"],
    )


class CovariateScaleInvarianceTest(TestCase):
    """Rescaling the covariate by a power of ten changes nothing; rescaling the outcome by c
    rescales the ATT and SE by c. Prop 99 California with `retprice`."""

    def _check(self, make_model: Any, outcome_too: bool) -> None:
        def fit(outcome_scale: float, cov_scale: float) -> Any:
            model = make_model()
            model.fit(study=_prop99(outcome_scale, cov_scale))
            return model.result()

        def weights(result: Any, c: float) -> np.ndarray:
            w = result.weights
            # Intercepts are in outcome units; donor and time weights are not.
            return np.where(w["key"] == INTERCEPT, w["weight"] / c, w["weight"])

        base = fit(1.0, 1.0)
        base_weights = weights(base, 1.0)
        for name, outcome_scale, cov_scale in [
            *(("covariate", 1.0, c) for c in _SCALES),
            *(("outcome", c, 1.0) for c in _SCALES if outcome_too),
        ]:
            c = outcome_scale
            with self.subTest(scaled=name, c=outcome_scale * cov_scale):
                res = fit(outcome_scale, cov_scale)
                np.testing.assert_allclose(res.att / c, base.att, rtol=_RTOL)
                np.testing.assert_allclose(
                    cast(float, res.se) / c, cast(float, base.se), rtol=_RTOL
                )
                np.testing.assert_allclose(
                    weights(res, c),
                    base_weights,
                    rtol=_RTOL,
                    atol=1e-9,
                )

    def test_sc(self) -> None:
        self._check(
            lambda: SCModel(
                remove_outliers=False,
                do_backdating=False,
                do_placebo_analysis=False,
                inference=[Jackknife()],
                print_weights=False,
                verbose=False,
            ),
            outcome_too=True,
        )

    def test_sdid(self) -> None:
        self._check(
            lambda: SDIDModel(
                do_backdating=False,
                do_placebo_analysis=False,
                inference=[Placebo()],
                print_weights=False,
                verbose=False,
            ),
            outcome_too=True,
        )


def _trending_panel() -> pd.DataFrame:
    """Weekly panel whose 40 pre-period weeks rise from 70 to 140: the full
    pre-period's median level is about 105 (factor 10), the backdating window's
    about 95 (factor 1)."""
    rng = np.random.default_rng(7)
    dates = pd.date_range("2024-01-01", periods=48, freq="W")
    trend = np.interp(np.arange(48), [0, 39], [70.0, 140.0])
    units = ["treated"] + [f"donor_{i:02d}" for i in range(8)]
    donor_offsets = rng.uniform(-6.0, 6.0, 8)
    offsets = np.concatenate([[0.0], donor_offsets - donor_offsets.mean()])
    loadings = np.concatenate([[1.0], rng.uniform(0.6, 1.4, 8)])
    season = np.sin(np.arange(48) / 4.0)
    values = (
        trend[None, :]
        + offsets[:, None]
        + 3.0 * loadings[:, None] * season[None, :]
        + rng.normal(0.0, 1.0, (9, 48))
    )
    return pd.DataFrame(
        {
            "unit": np.repeat(units, 48),
            "ds": np.tile(dates, 9),
            "y": values.ravel(),
            "treated": np.repeat([1] + [0] * 8, 48),
        }
    )


def _asc(lambda_: float, do_backdating: bool) -> ASCModel:
    return ASCModel(
        lambda_=lambda_,
        remove_outliers=False,
        normalize_data=False,
        do_backdating=do_backdating,
        do_placebo_analysis=False,
        inference=[],
        print_weights=False,
        verbose=False,
    )


class BackdatingReusesMainScaleTest(TestCase):
    def test_backdating_matches_a_refit_with_the_penalty_in_window_units(
        self,
    ) -> None:
        panel = _trending_panel()
        dates = np.sort(panel["ds"].unique())
        treatment_ds = cast(pd.Timestamp, pd.Timestamp(dates[40]))
        lambda_ = 2.0
        model = _asc(lambda_, do_backdating=True)
        model.fit(
            study=StudyConfig(
                panel=panel,
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
                treatment_var="treated",
                treatment_ds=treatment_ds,
            )
        )
        backdating = model.backdating_results
        pseudo_ds = cast(pd.Timestamp, backdating[KEY_PSEUDO_TREATMENT_DS])
        main_scale = float(model.normalization_parameters.loc[NORM_STD].iloc[0])

        window = panel.loc[panel["ds"] < treatment_ds]
        refit = _asc(lambda_, do_backdating=False)
        refit.fit(
            study=StudyConfig(
                panel=window,
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
                treatment_var="treated",
                treatment_ds=pseudo_ds,
            )
        )
        window_scale = float(refit.normalization_parameters.loc[NORM_STD].iloc[0])
        self.assertEqual((main_scale, window_scale), (10.0, 1.0))
        # The ridge term is `B B' + lambda I` on scaled B, so a penalty fixed in
        # the main fit's units is `lambda (main / window)^2` in window units.
        converted = _asc(lambda_ * (main_scale / window_scale) ** 2, False)
        converted.fit(
            study=StudyConfig(
                panel=window,
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
                treatment_var="treated",
                treatment_ds=pseudo_ds,
            )
        )
        backdating_att = float(
            backdating[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].iloc[0]
        )
        np.testing.assert_allclose(backdating_att, converted.result().att, rtol=_RTOL)
