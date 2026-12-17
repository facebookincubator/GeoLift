# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for SCModel's constraint toggles (`non_negative_weights` /
`sum_to_one_weights`) and the deprecated `method=` and `restrict_weights` shims.

The toggles expose the full Doudchenko-Imbens constraint matrix on the
geometric (MSPE) engine; the shims keep deprecated callers working
(`RegularizedSCModel` and `ASCModel` replace them)."""

from unittest import TestCase

import numpy as np
import pandas as pd

from ..methods.sc_model import SCModel
from ..utils.constants import (
    INTERCEPT,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_UNIT_WEIGHTS,
    TREATED_COL,
)


def _make_panel(
    seed: int = 0, n_donors: int = 5, n_periods: int = 24
) -> tuple[pd.DataFrame, pd.DataFrame, pd.Timestamp]:
    """Treated unit is an out-of-hull extrapolation (`1.5*C0 - 0.5*C1`), so
    the unconstrained (OLS) fit strictly beats the simplex fit."""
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
    "optimization_library": "cvxpy",
    "do_backdating": False,
    "do_placebo_analysis": False,
    "do_permutation_test": False,
    "do_bootstrap": False,
    "remove_outliers": False,
    "print_weights": False,
    "verbose": False,
}


def _donor_weights(model: SCModel) -> pd.Series:
    w = model.main_results[KEY_UNIT_WEIGHTS]
    return w.drop(INTERCEPT) if INTERCEPT in w.index else w


def _pre_mspe(model: SCModel, treatment_ds: pd.Timestamp) -> float:
    obs = model.main_results[KEY_OBSERVED]
    pred = model.main_results[KEY_PREDICTED]
    pre = obs.index < treatment_ds
    resid = obs.loc[pre, TREATED_COL].to_numpy() - pred.loc[pre, TREATED_COL].to_numpy()
    return float((resid**2).mean())


class SCModelConstraintToggleTest(TestCase):
    def setUp(self) -> None:
        self.df_treated, self.df_donor, self.treatment_ds = _make_panel()

    def _fit(self, model: SCModel) -> SCModel:
        return model.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            treatment_ds=self.treatment_ds,
            **_FIT_KWARGS,
        )

    def test_simplex_default(self) -> None:
        """Default toggles → non-negative weights that sum to one."""
        w = _donor_weights(self._fit(SCModel(**_QUIET)))
        self.assertAlmostEqual(float(w.sum()), 1.0, places=4)
        self.assertGreaterEqual(float(w.min()), -1e-5)

    def test_unconstrained_allows_negative_and_beats_simplex(self) -> None:
        """Dropping both constraints (OLS) on an out-of-hull treated unit
        yields a lower pre-period error than the simplex fit."""
        simplex = self._fit(SCModel(**_QUIET))
        ols = self._fit(
            SCModel(non_negative_weights=False, sum_to_one_weights=False, **_QUIET)
        )
        self.assertLess(
            _pre_mspe(ols, self.treatment_ds), _pre_mspe(simplex, self.treatment_ds)
        )

    def test_sum_to_one_only_permits_negative_weights(self) -> None:
        """`sum_to_one_weights=True, non_negative_weights=False` keeps the
        sum-to-one affine constraint while allowing negative weights."""
        w = _donor_weights(
            self._fit(
                SCModel(non_negative_weights=False, sum_to_one_weights=True, **_QUIET)
            )
        )
        self.assertAlmostEqual(float(w.sum()), 1.0, places=4)
        self.assertLess(float(w.min()), 0.0)  # extrapolation needs a negative weight

    def test_legacy_restrict_weights_shim_overrides_toggles(self) -> None:
        """The deprecated `restrict_weights={"mspe": False}` shim reproduces
        the unconstrained toggle configuration exactly."""
        legacy = self._fit(SCModel(restrict_weights={"mspe": False}, **_QUIET))
        toggles = self._fit(
            SCModel(non_negative_weights=False, sum_to_one_weights=False, **_QUIET)
        )
        pd.testing.assert_frame_equal(
            legacy.main_results[KEY_ESTIMATED_EFFECTS],
            toggles.main_results[KEY_ESTIMATED_EFFECTS],
        )

    def test_method_lasso_shim_still_fits(self) -> None:
        """The deprecated `method="lasso"` shim still produces finite results."""
        model = self._fit(SCModel(method="lasso", **_QUIET))
        effects = model.main_results[KEY_ESTIMATED_EFFECTS]
        self.assertTrue(np.isfinite(effects.to_numpy()).all())
