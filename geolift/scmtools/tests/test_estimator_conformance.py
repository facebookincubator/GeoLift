# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Invariants every SCMTools estimator must satisfy, run over every estimator class.

Each invariant is a property of the estimand, not of one estimator's algorithm,
so a failure is a defect in that estimator:

1. Zero on an untreated panel. Outcomes follow `Y_it = a_i + b_t` exactly, with
   every treated level inside the donors' range and no effect. Parallel trends
   hold, the synthetic-control fit is exact, so the ATT is zero.
2. Planted-effect additivity. Adding `delta` to every treated post-period outcome
   moves the ATT by exactly `delta`, so a planted effect is recovered with the
   right sign and size. Weights, penalties and outcome scaling are chosen on
   pre-period or donor data only, which the planted effect does not touch.
3. Level-shift invariance. Adding the same constant to every outcome leaves the
   ATT unchanged. The shift keeps the pre-period outcome level in the same
   decade, so the power-of-ten outcome scaling (`utils.data_prep._normalize_panel`)
   is unchanged.

The panels have a common adoption date, so the staggered estimators answer the
same question as the others. The SC family aggregates the treated units
(`aggregation_method="mean"`), its documented multi-treated path.

`_KNOWN_VIOLATIONS` lists the estimators that break an invariant today, with the
measured deviation and its cause. Those cells are held to a ceiling of twice the
measured deviation, so a regression still fails, and fixing the estimator fails
the cell until its entry is removed.
"""

from __future__ import annotations

import unittest
from collections.abc import Callable
from dataclasses import dataclass

import numpy as np
import pandas as pd

from .. import __all__ as _PACKAGE_EXPORTS
from ..configs import StaggeredCells, StaggeredStudyConfig, StudyConfig
from ..methods.asc_model import ASCModel
from ..methods.did_model import DIDModel
from ..methods.gsdid_model import GSDIDModel
from ..methods.mean2_model import Mean2Model
from ..methods.regularized import RegularizedSCModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..methods.staggered_did_model import StaggeredDIDModel
from ..methods.staggered_sdid_model import StaggeredGSDIDModel, StaggeredSDIDModel

_N_DONORS: int = 12
_N_TREATED: int = 4
_N_PRE: int = 20
_N_POST: int = 8
_LEVEL: float = 300.0
_DATES: pd.DatetimeIndex = pd.date_range("2024-01-01", periods=_N_PRE + _N_POST)
_TREATMENT_DS: pd.Timestamp = _DATES[_N_PRE]
_PLANTED_EFFECT: float = 0.1 * _LEVEL
_SHIFT: float = 50.0
# The exact estimators measured below 1e-9 of the outcome level; this leaves an
# order of magnitude for solver-tolerance drift across platforms.
_ABS_TOL: float = 1e-8 * _LEVEL

_ZERO: str = "zero on an untreated panel"
_SHIFT_INVARIANT: str = "level-shift invariance"
# (estimator, invariant) -> (measured deviation, cause).
_KNOWN_VIOLATIONS: dict[tuple[str, str], tuple[float, str]] = {
    ("RegularizedSCModel", _ZERO): (
        4.51e-4,
        "the elastic-net penalty keeps the weights off the exact-fit solution",
    ),
}


def _units() -> tuple[list[str], list[str]]:
    donors = [f"d{i:02d}" for i in range(_N_DONORS)]
    treated = [f"t{i}" for i in range(_N_TREATED)]
    return donors, treated


def _long(values: np.ndarray, treated_rows: int) -> pd.DataFrame:
    """Long panel from a units x dates matrix whose first rows are treated."""
    donors, treated = _units()
    units = treated + donors
    return pd.DataFrame(
        {
            "unit": np.repeat(units, len(_DATES)),
            "ds": np.tile(_DATES, len(units)),
            "y": values.ravel(),
            "treated": np.repeat(
                [1] * treated_rows + [0] * (len(units) - treated_rows), len(_DATES)
            ),
        }
    )


def _untreated_panel() -> pd.DataFrame:
    rng = np.random.default_rng(3)
    donor_levels = _LEVEL + rng.uniform(-60.0, 60.0, _N_DONORS)
    treated_levels = _LEVEL + rng.uniform(-30.0, 30.0, _N_TREATED)
    time_effects = np.cumsum(rng.normal(0.0, 4.0, len(_DATES)))
    levels = np.concatenate([treated_levels, donor_levels])
    return _long(levels[:, None] + time_effects[None, :], _N_TREATED)


def _noisy_panel() -> pd.DataFrame:
    rng = np.random.default_rng(11)
    n = _N_TREATED + _N_DONORS
    levels = _LEVEL + rng.uniform(-60.0, 60.0, n)
    time_effects = np.cumsum(rng.normal(0.0, 4.0, len(_DATES)))
    factor = np.sin(np.arange(len(_DATES)) / 3.0)
    loadings = rng.uniform(0.5, 1.5, n)
    values = (
        levels[:, None]
        + time_effects[None, :]
        + 8.0 * loadings[:, None] * factor[None, :]
        + rng.normal(0.0, 2.0, (n, len(_DATES)))
    )
    return _long(values, _N_TREATED)


def _plant(panel: pd.DataFrame, delta: float) -> pd.DataFrame:
    out = panel.copy()
    hit = (out["treated"] == 1) & (out["ds"] >= _TREATMENT_DS)
    out.loc[hit, "y"] += delta
    return out


def _shift(panel: pd.DataFrame, c: float) -> pd.DataFrame:
    out = panel.copy()
    out["y"] += c
    return out


def _study(panel: pd.DataFrame, aggregate: bool) -> StudyConfig:
    return StudyConfig(
        panel=panel,
        outcome_var="y",
        unit_id_var="unit",
        date_var="ds",
        treatment_var="treated",
        treatment_ds=_TREATMENT_DS,
        aggregation_method="mean" if aggregate else None,
    )


def _staggered_study(panel: pd.DataFrame) -> StaggeredStudyConfig:
    out = panel.copy()
    out["first_treat"] = pd.Series(
        np.where(out["treated"] == 1, _TREATMENT_DS, pd.NaT), dtype="datetime64[ns]"
    )
    return StaggeredStudyConfig(
        panel=out.drop(columns="treated"),
        outcome_var="y",
        unit_id_var="unit",
        date_var="ds",
        treatment_ds_var="first_treat",
    )


@dataclass(frozen=True)
class _Estimator:
    name: str
    att: Callable[[pd.DataFrame], float]


_CommonModel = SCModel | SDIDModel | DIDModel | Mean2Model


def _sc(cls: type[SCModel]) -> Callable[[], SCModel]:
    return lambda: cls(
        do_backdating=False,
        do_placebo_analysis=False,
        print_weights=False,
        verbose=False,
        inference=[],
    )


def _sdid(cls: type[SDIDModel]) -> Callable[[], SDIDModel]:
    return lambda: cls(
        do_backdating=False,
        do_placebo_analysis=False,
        print_weights=False,
        verbose=False,
        inference=[],
    )


def _common(
    build: Callable[[], _CommonModel], aggregate: bool = False
) -> Callable[[pd.DataFrame], float]:
    def att(panel: pd.DataFrame) -> float:
        model = build()
        model.fit(study=_study(panel, aggregate))
        return model.result().att

    return att


def _staggered_did(panel: pd.DataFrame) -> float:
    model = StaggeredDIDModel(
        verbose=False,
        bootstrap_iterations=5,
        do_event_study=False,
    )
    model.fit(study=_staggered_study(panel))
    return model.result().att


def _staggered_sdid(
    model_cls: type[StaggeredSDIDModel],
) -> Callable[[pd.DataFrame], float]:
    def att(panel: pd.DataFrame) -> float:
        study = _staggered_study(panel)
        model = model_cls(verbose=False, inference=[])
        model.fit(study=study, cells=StaggeredCells.common_pool(study=study))
        return model.result().att

    return att


_ESTIMATORS: tuple[_Estimator, ...] = (
    _Estimator("SCModel", _common(_sc(SCModel), aggregate=True)),
    _Estimator("ASCModel", _common(_sc(ASCModel), aggregate=True)),
    _Estimator("RegularizedSCModel", _common(_sc(RegularizedSCModel), aggregate=True)),
    _Estimator("SDIDModel", _common(_sdid(SDIDModel))),
    _Estimator("GSDIDModel", _common(_sdid(GSDIDModel))),
    _Estimator(
        "DIDModel", _common(lambda: DIDModel(do_backdating=False, verbose=False))
    ),
    _Estimator(
        "Mean2Model", _common(lambda: Mean2Model(do_backdating=False, verbose=False))
    ),
    _Estimator("StaggeredDIDModel", _staggered_did),
    _Estimator("StaggeredSDIDModel", _staggered_sdid(StaggeredSDIDModel)),
    _Estimator("StaggeredGSDIDModel", _staggered_sdid(StaggeredGSDIDModel)),
)
# Constructor variants held to the level-shift check, beyond the defaults above.
_SHIFT_VARIANTS: tuple[_Estimator, ...] = (
    _Estimator(
        "GSDIDModel(use_time_weights=False)",
        _common(
            lambda: GSDIDModel(
                use_time_weights=False,
                do_backdating=False,
                do_placebo_analysis=False,
                print_weights=False,
                verbose=False,
                inference=[],
            )
        ),
    ),
)


class EstimatorConformanceTest(unittest.TestCase):
    def _assert_invariant(
        self, name: str, invariant: str, actual: float, expected: float
    ) -> None:
        known = _KNOWN_VIOLATIONS.get((name, invariant))
        deviation = abs(actual - expected)
        if known is None:
            self.assertLessEqual(deviation, _ABS_TOL, f"{name} breaks {invariant}")
            return
        measured, cause = known
        self.assertGreater(
            deviation,
            _ABS_TOL,
            f"{name} now satisfies {invariant}; remove its _KNOWN_VIOLATIONS entry",
        )
        self.assertLessEqual(
            deviation, 2 * measured, f"{name} {invariant} deviation grew ({cause})"
        )

    def test_covers_every_exported_estimator(self) -> None:
        """A newly exported estimator fails here until it joins `_ESTIMATORS`."""
        exported = {name for name in _PACKAGE_EXPORTS if name.endswith("Model")}
        self.assertEqual({e.name for e in _ESTIMATORS}, exported)

    def test_known_violations_name_real_estimators(self) -> None:
        names = {e.name for e in _ESTIMATORS}
        for name, invariant in _KNOWN_VIOLATIONS:
            self.assertIn(name, names)
            self.assertIn(invariant, (_ZERO, _SHIFT_INVARIANT))

    def test_zero_on_an_untreated_panel(self) -> None:
        panel = _untreated_panel()
        for est in _ESTIMATORS:
            with self.subTest(estimator=est.name):
                self._assert_invariant(est.name, _ZERO, est.att(panel), 0.0)

    def test_planted_effect_is_recovered_additively(self) -> None:
        panel = _noisy_panel()
        for est in _ESTIMATORS:
            base = est.att(panel)
            for delta in (_PLANTED_EFFECT, -_PLANTED_EFFECT):
                with self.subTest(estimator=est.name, delta=delta):
                    moved = est.att(_plant(panel, delta)) - base
                    self.assertAlmostEqual(moved, delta, delta=_ABS_TOL)

    def test_level_shift_leaves_the_att_unchanged(self) -> None:
        panel = _noisy_panel()
        for est in _ESTIMATORS + _SHIFT_VARIANTS:
            with self.subTest(estimator=est.name):
                self._assert_invariant(
                    est.name,
                    _SHIFT_INVARIANT,
                    est.att(_shift(panel, _SHIFT)),
                    est.att(panel),
                )


class PostPeriodCovariateTest(unittest.TestCase):
    """Covariates enter the weights through their pre-treatment values only, so
    moving them after treatment, as a treatment-affected covariate would, leaves
    every covariate-taking estimator's effect unchanged."""

    def test_post_period_covariates_do_not_change_the_effect(self) -> None:
        rng = np.random.default_rng(5)
        panel = _noisy_panel().assign(cov=lambda d: rng.normal(50.0, 5.0, len(d)))
        moved = panel.copy()
        post = moved["ds"] >= _TREATMENT_DS
        moved.loc[post, "cov"] += rng.normal(0.0, 100.0, int(post.sum()))
        for name, build, aggregate in (
            ("SCModel", _sc(SCModel), True),
            ("ASCModel", _sc(ASCModel), True),
            ("SDIDModel", _sdid(SDIDModel), False),
            ("GSDIDModel", _sdid(GSDIDModel), False),
        ):
            with self.subTest(estimator=name):
                atts = []
                for data in (panel, moved):
                    model = build()
                    model.fit(
                        study=StudyConfig(
                            panel=data,
                            outcome_var="y",
                            unit_id_var="unit",
                            date_var="ds",
                            treatment_var="treated",
                            treatment_ds=_TREATMENT_DS,
                            covariates=["cov"],
                            aggregation_method="mean" if aggregate else None,
                        )
                    )
                    atts.append(model.result().att)
                self.assertEqual(atts[0], atts[1])
