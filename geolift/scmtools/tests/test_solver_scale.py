# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Multiplying the outcome by a constant multiplies the effect, its SE, any
intercept and the MDE by that constant, and renaming units changes nothing."""

from collections.abc import Callable
from pathlib import Path
from typing import Any, cast
from unittest import skipUnless, TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd

from ..configs import StudyConfig
from ..datasets import load_abadie_et_al_2010
from ..design import design_study, DesignConfig
from ..inference.config import Jackknife
from ..methods.asc_model import ASCModel
from ..methods.gsdid_model import GSDIDModel
from ..methods.regularized import RegularizedSCModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..power import analyze_power
from ..utils import plots
from ..utils.constants import COL_UNIT, COL_WEIGHT, INTERCEPT, KEY_UNIT_WEIGHTS

_RTOL: float = 1e-8
_INTERNAL_DATA_DIR: Path = (
    Path(__file__).resolve().parent.parent / "internal" / "datasets" / "data"
)
_NO_INTERNAL_DATA = "dataset not distributed with the public package"
_QUIET: dict[str, Any] = {
    "do_backdating": False,
    "do_placebo_analysis": False,
    "verbose": False,
}


def _castle(c: float, shift: float = 0.0, aggregate: bool = False) -> StudyConfig:
    df = pd.read_csv(_INTERNAL_DATA_DIR / "cheng_hoekstra_2013.csv")
    df = df[(df["treatment_date"] == 2006) | df["treatment_date"].isna()]
    return StudyConfig(
        panel=pd.DataFrame(
            {
                "state": df["state"].astype(str),
                "year": pd.to_datetime(df["year"].astype(str), format="%Y"),
                "y": df["l_homicide"].astype(float) * c + shift,
                "treated": (df["treatment_date"] == 2006).astype(int),
            }
        ),
        outcome_var="y",
        unit_id_var="state",
        date_var="year",
        treatment_var="treated",
        treatment_ds=pd.to_datetime("2006", format="%Y"),
        aggregation_method="mean" if aggregate else None,
    )


def _prop99(c: float) -> StudyConfig:
    df = load_abadie_et_al_2010()
    return StudyConfig(
        panel=pd.DataFrame(
            {
                "state": df["statename"].astype(str),
                "year": pd.to_datetime(df["year"].astype(str), format="%Y"),
                "y": df["cigsale"].astype(float) * c,
                "treated": (df["statename"] == "California").astype(int),
            }
        ),
        outcome_var="y",
        unit_id_var="state",
        date_var="year",
        treatment_var="treated",
        treatment_ds=pd.to_datetime("1989", format="%Y"),
    )


def _geo_panel(c: float = 1.0, reverse_names: bool = False) -> StudyConfig:
    """40 geos over 44 days, 5 treated from day 30, averaged."""
    rng = np.random.default_rng(5)
    n_units, n_days, n_treated = 40, 44, 5
    dates = pd.date_range("2024-01-01", periods=n_days, freq="D")
    values = (
        rng.uniform(80, 160, n_units)[:, None]
        + np.cumsum(rng.normal(0, 2, n_days))[None, :]
        + 6
        * rng.uniform(0.5, 1.5, n_units)[:, None]
        * np.sin(np.arange(n_days) / 5.0)[None, :]
        + rng.normal(0, 2, (n_units, n_days))
    )
    values[:n_treated, 30:] += 5.0
    order = range(n_units - 1, -1, -1) if reverse_names else range(n_units)
    names = [f"geo_{i:02d}" for i in order]
    return StudyConfig(
        panel=pd.DataFrame(
            {
                "unit": np.repeat(names, n_days),
                "ds": np.tile(dates, n_units),
                "y": values.ravel() * c,
                "treated": np.repeat(
                    [1] * n_treated + [0] * (n_units - n_treated), n_days
                ),
            }
        ),
        outcome_var="y",
        unit_id_var="unit",
        date_var="ds",
        treatment_var="treated",
        treatment_ds=cast(pd.Timestamp, dates[30]),
        aggregation_method="mean",
    )


def _result(make: Callable[[], Any], study: StudyConfig) -> Any:
    model = make()
    model.fit(study=study)
    return model.result()


class SolverScaleTest(TestCase):
    def _assert_scales(
        self,
        make: Callable[[], Any],
        data: Callable[[float], StudyConfig],
        check_se: bool,
    ) -> None:
        base = _result(make, data(1.0))
        scaled = _result(make, data(3.0))
        np.testing.assert_allclose(scaled.att / 3.0, base.att, rtol=_RTOL)
        if check_se:
            np.testing.assert_allclose(
                cast(float, scaled.se) / 3.0, cast(float, base.se), rtol=_RTOL
            )

    @skipUnless(_INTERNAL_DATA_DIR.is_dir(), _NO_INTERNAL_DATA)
    def test_castle_sdid_and_gsdid(self) -> None:
        for make in (
            lambda: SDIDModel(inference=[], **_QUIET),
            lambda: GSDIDModel(inference=[], **_QUIET),
        ):
            with self.subTest(model=type(make()).__name__):
                self._assert_scales(make, _castle, check_se=False)

    def test_prop99_sc_and_sdid_with_default_placebo(self) -> None:
        for make in (
            lambda: SCModel(remove_outliers=False, **_QUIET),
            lambda: SDIDModel(**_QUIET),
        ):
            with self.subTest(model=type(make()).__name__):
                self._assert_scales(make, _prop99, check_se=True)

    def test_regularized_sc_with_cross_validated_penalty(self) -> None:
        def make() -> RegularizedSCModel:
            return RegularizedSCModel(inference=[], remove_outliers=False, **_QUIET)

        base = _result(make, _geo_panel())
        np.testing.assert_allclose(
            _result(make, _geo_panel(c=3.0)).att / 3.0, base.att, rtol=_RTOL
        )
        np.testing.assert_allclose(
            _result(make, _geo_panel(reverse_names=True)).att, base.att, rtol=_RTOL
        )


class InterceptUnitsTest(TestCase):
    def test_intercept_is_reported_in_outcome_units(self) -> None:
        sc: dict[str, Any] = {"remove_outliers": False, "inference": [], **_QUIET}
        for make in (
            lambda: SCModel(**sc),
            lambda: ASCModel(**sc),
            lambda: RegularizedSCModel(alpha=1.0, l1_ratio=0.5, **sc),
            lambda: SDIDModel(inference=[], **_QUIET),
            lambda: GSDIDModel(inference=[], **_QUIET),
        ):
            with self.subTest(model=type(make()).__name__):
                intercepts = []
                for c in (1.0, 10.0):
                    w = _result(make, _prop99(c)).weights
                    intercepts.append(
                        w.loc[w["key"] == INTERCEPT, "weight"].to_numpy() / c
                    )
                self.assertGreater(len(intercepts[0]), 0)
                np.testing.assert_allclose(intercepts[1], intercepts[0], rtol=1e-6)

    def test_weight_getters_report_the_same_intercepts(self) -> None:
        model = SDIDModel(inference=[], **_QUIET).fit(study=_prop99(1.0))
        weights = model.result().weights
        for axis, frame in (
            ("unit", model.get_unit_weights()),
            ("time", model.get_time_weights()),
        ):
            with self.subTest(axis=axis):
                assert frame is not None
                expected = weights.loc[
                    (weights["axis"] == axis) & (weights["key"] == INTERCEPT), "weight"
                ]
                got = frame.loc[frame.iloc[:, 0] == INTERCEPT, "weight"]
                np.testing.assert_allclose(got.to_numpy(), expected.to_numpy())

    def test_plot_receives_the_solver_unit_intercept(self) -> None:
        """The weighted-units plot de-normalizes the intercept itself."""
        sc: dict[str, Any] = {"remove_outliers": False, "inference": [], **_QUIET}
        model = SCModel(**sc).fit(study=_prop99(1.0))
        stored = pd.DataFrame(model.main_results[KEY_UNIT_WEIGHTS]).iloc[:, 0]
        with patch.object(plots, "plot_raw_trends_of_weighted_units") as plot:
            model.plot_raw_trends_of_weighted_units(show_figure=False)
        dweights = plot.call_args.kwargs["dweights"]
        plotted = dweights.loc[dweights[COL_UNIT] == INTERCEPT, COL_WEIGHT].iloc[0]
        self.assertAlmostEqual(plotted, float(stored[INTERCEPT]))


class MdeScaleTest(TestCase):
    _SCALES: tuple[float, ...] = (3.0, 10.0, 1e-3)

    @skipUnless(_INTERNAL_DATA_DIR.is_dir(), _NO_INTERNAL_DATA)
    def test_analyze_power_mde_scales_with_the_outcome(self) -> None:
        def mde(c: float) -> float:
            analysis = analyze_power(
                _castle(c),
                model_factory=lambda: SDIDModel(inference=[Jackknife()], **_QUIET),
            )
            return cast(float, analysis.mde(power=0.8).average_mde)

        base = mde(1.0)
        for c in self._SCALES:
            with self.subTest(c=c):
                np.testing.assert_allclose(mde(c) / c, base, rtol=_RTOL)

    def test_design_study_mde_scales_with_the_outcome(self) -> None:
        rng = np.random.default_rng(0)
        days = np.arange(60)
        cycle = 0.2 * np.sin(2 * np.pi * days / 7)
        panel = pd.DataFrame(
            {
                "unit": np.repeat(np.arange(12), 60),
                "ds": np.tile(pd.date_range("2025-01-01", periods=60), 12),
                "conversions": np.concatenate(
                    [
                        rng.uniform(40, 120) * (1 + rng.uniform(0.6, 1.4) * cycle)
                        + rng.normal(0, 2, 60)
                        for _ in range(12)
                    ]
                ),
            }
        )

        def mde(c: float) -> float:
            scaled = panel.assign(conversions=panel["conversions"] * c)
            found = design_study(
                DesignConfig(
                    panel=scaled,
                    outcome_var="conversions",
                    unit_id_var="unit",
                    date_var="ds",
                    frequency="D",
                    cost_arm="treated",
                    cost_share=0.05,
                    training_periods=30,
                    test_periods=7,
                    forced_treated_units=[0],
                    inference=[Jackknife()],
                    mde_windows=1,
                    effect_sizes=[0.05],
                    effect_scale="average",
                )
            ).detectability
            self.assertEqual(found.status, "estimated")
            assert found.mde is not None
            return cast(float, found.mde.average_mde)

        base = mde(1.0)
        for c in self._SCALES:
            with self.subTest(c=c):
                np.testing.assert_allclose(mde(c) / c, base, rtol=_RTOL)


@skipUnless(_INTERNAL_DATA_DIR.is_dir(), _NO_INTERNAL_DATA)
class ExactFitTieBreakTest(TestCase):
    """Castle 2006 adopters, averaged, against 6 pre-periods: many donor weight
    vectors fit the treated pre-period exactly, and the minimum-norm one is the
    same whatever the outcome's scale or level."""

    def test_sc_and_asc_weights_do_not_move_with_scale_or_shift(self) -> None:
        sc: dict[str, Any] = {"remove_outliers": False, "inference": [], **_QUIET}
        scale_only = ((3.0, 0.0), (10.0, 0.0))
        for make, cases in (
            (lambda: SCModel(**sc), (*scale_only, (1.0, 7.0))),
            # ASC moves under a level shift even with `lambda_` pinned, which
            # is not a tie among exact fits.
            (lambda: ASCModel(**sc), scale_only),
        ):
            with self.subTest(model=type(make()).__name__):
                base = _result(make, _castle(1.0, aggregate=True)).att
                for c, shift in cases:
                    with self.subTest(c=c, shift=shift):
                        att = _result(make, _castle(c, shift, aggregate=True)).att
                        np.testing.assert_allclose(att / c, base, rtol=_RTOL)
