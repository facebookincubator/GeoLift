# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for `RegularizedSCModel` (penalized SC).

`RegularizedSCModel` reuses `SCModel`'s fit pipeline and overrides only the
weight estimator, so the key claims are (a) it reproduces the legacy
`SCModel(method="lasso")` / `SCModel(method="elastic_net")` output exactly and
(b) it exposes + honors explicit `alpha` / `l1_ratio` penalties (including the
ridge `l1_ratio=0` path), which the legacy method flag could not."""

import warnings
from unittest import TestCase

import numpy as np
import pandas as pd
from sklearn.exceptions import ConvergenceWarning

from ..components.weights import RegularizedSCWeightEstimator
from ..methods.regularized import RegularizedSCModel
from ..methods.sc_model import SCModel
from ..utils.constants import KEY_ESTIMATED_EFFECTS


def _make_panel(
    seed: int = 0, n_donors: int = 5, n_periods: int = 24
) -> tuple[pd.DataFrame, pd.DataFrame, pd.Timestamp]:
    """Balanced long-format panel: one treated unit `T1` ~ mean of the donor
    pool plus noise, with `n_donors` donor units over `n_periods` months.
    Returns `(df_treated, df_donor, treatment_ds)` with treatment at period
    18 (18 pre / 6 post)."""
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
    treated_y = np.mean(list(donor_series.values()), axis=0) + rng.normal(
        0, 1, n_periods
    )
    df_treated = pd.DataFrame({"unit": "T1", "ds": dates, "y": treated_y})
    return df_treated, df_donor, dates[18]


_FIT_KWARGS = {
    "outcome_var": "y",
    "covariates": [],
    "date_var": "ds",
    "unit_id_var": "unit",
}

# Disable the optional analyses so the comparison isolates the main fit (the
# weight estimator), and silence output.
_QUIET = {
    "do_backdating": False,
    "do_placebo_analysis": False,
    "remove_outliers": False,
    "print_weights": False,
    "verbose": False,
}


class RegularizedSCModelParityTest(TestCase):
    """The penalized model reproduces the legacy `method=` flag output."""

    def setUp(self) -> None:
        self.df_treated, self.df_donor, self.treatment_ds = _make_panel()

    def _fit(self, model: SCModel) -> SCModel:
        return model.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            treatment_ds=self.treatment_ds,
            **_FIT_KWARGS,
        )

    def test_lasso_mode_matches_legacy_method_lasso(self) -> None:
        legacy = self._fit(SCModel(method="lasso", **_QUIET))
        reg = self._fit(
            RegularizedSCModel(l1_ratio=1.0, non_negative_weights=True, **_QUIET)
        )
        pd.testing.assert_frame_equal(
            legacy.main_results[KEY_ESTIMATED_EFFECTS],
            reg.main_results[KEY_ESTIMATED_EFFECTS],
        )

    def test_default_matches_legacy_method_elastic_net(self) -> None:
        legacy = self._fit(SCModel(method="elastic_net", **_QUIET))
        reg = self._fit(RegularizedSCModel(non_negative_weights=True, **_QUIET))
        pd.testing.assert_frame_equal(
            legacy.main_results[KEY_ESTIMATED_EFFECTS],
            reg.main_results[KEY_ESTIMATED_EFFECTS],
        )

    def test_elastic_net_weights_converge(self) -> None:
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            self._fit(RegularizedSCModel(**_QUIET))
        self.assertFalse(
            [w for w in caught if issubclass(w.category, ConvergenceWarning)]
        )


class RegularizedSCModelBehaviorTest(TestCase):
    """Net-new behavior the legacy method flag could not express."""

    def setUp(self) -> None:
        self.df_treated, self.df_donor, self.treatment_ds = _make_panel(seed=7)

    def _fit(self, model: SCModel) -> SCModel:
        return model.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            treatment_ds=self.treatment_ds,
            **_FIT_KWARGS,
        )

    def test_is_penalized_flag(self) -> None:
        self.assertTrue(RegularizedSCModel.is_penalized)
        self.assertFalse(SCModel.is_penalized)

    def test_explicit_penalties_skip_cv_and_fit(self) -> None:
        """Both `alpha` and `l1_ratio` given → no CV; fit still produces
        finite estimated effects."""
        model = self._fit(RegularizedSCModel(alpha=1.0, l1_ratio=0.5, **_QUIET))
        effects = model.main_results[KEY_ESTIMATED_EFFECTS]
        self.assertTrue(np.isfinite(effects.to_numpy()).all())

    def test_ridge_mode_fits(self) -> None:
        """`l1_ratio=0` (ridge) fits via sklearn `Ridge` and allows negative
        weights (`non_negative_weights=False`)."""
        model = self._fit(
            RegularizedSCModel(
                alpha=1.0, l1_ratio=0.0, non_negative_weights=False, **_QUIET
            )
        )
        effects = model.main_results[KEY_ESTIMATED_EFFECTS]
        self.assertTrue(np.isfinite(effects.to_numpy()).all())


class RegularizedSCWarmStartTest(TestCase):
    """The CV-selected penalty is cached after the main fit so
    inference refits reuse it instead of re-running the elastic-net CV."""

    def setUp(self) -> None:
        self.df_treated, self.df_donor, self.treatment_ds = _make_panel()

    def _fit(self, model: RegularizedSCModel) -> RegularizedSCModel:
        model.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            treatment_ds=self.treatment_ds,
            **_FIT_KWARGS,
        )
        return model

    def test_cv_penalty_cached_after_fit(self) -> None:
        """With both knobs left None, the main fit CV-selects and caches a
        concrete `(alpha, l1_ratio)`; the caller's choice (`_user_*`) stays None
        so a re-fit re-resolves."""
        model = self._fit(RegularizedSCModel(alpha=None, l1_ratio=None, **_QUIET))
        self.assertIsNotNone(model.alpha)
        self.assertIsNotNone(model.l1_ratio)
        self.assertTrue(np.isfinite(model.alpha))
        self.assertTrue(np.isfinite(model.l1_ratio))
        self.assertIsNone(model._user_alpha)
        self.assertIsNone(model._user_l1_ratio)
        # A subsequent _build_weight_estimator (what inference refits call) now
        # carries the concrete penalty -> no CV on refit.
        est = model._build_weight_estimator(print_weights=False)
        assert isinstance(est, RegularizedSCWeightEstimator)
        self.assertEqual(est.alpha, model.alpha)
        self.assertEqual(est.l1_ratio, model.l1_ratio)

    def test_explicit_penalty_not_overwritten(self) -> None:
        """User-pinned penalties pass through unchanged (cache is a no-op)."""
        model = self._fit(RegularizedSCModel(alpha=0.5, l1_ratio=0.3, **_QUIET))
        self.assertEqual(model.alpha, 0.5)
        self.assertEqual(model.l1_ratio, 0.3)

    def test_warm_start_from_pins_penalty(self) -> None:
        """`warm_start_from` copies another fit's selected penalty and pins it
        (sets `_user_*`) so the next fit skips CV."""
        donor = self._fit(RegularizedSCModel(alpha=None, l1_ratio=None, **_QUIET))
        receiver = RegularizedSCModel(**_QUIET).warm_start_from(donor)
        self.assertEqual(receiver.alpha, donor.alpha)
        self.assertEqual(receiver.l1_ratio, donor.l1_ratio)
        self.assertEqual(receiver._user_alpha, donor.alpha)
        self.assertEqual(receiver._user_l1_ratio, donor.l1_ratio)

    def test_warm_start_from_unfitted_donor_raises(self) -> None:
        """An unfitted donor (both penalties still None) is rejected, rather
        than silently copying None and re-running CV on the next fit."""
        unfitted = RegularizedSCModel(alpha=None, l1_ratio=None, **_QUIET)
        with self.assertRaisesRegex(ValueError, "resolved penalty"):
            RegularizedSCModel(**_QUIET).warm_start_from(unfitted)

    def test_warm_start_from_partially_pinned_donor_raises(self) -> None:
        """A partially-resolved donor (one knob None) is also rejected: the None
        knob would still be CV-selected, contradicting the skip-CV contract."""
        partial = RegularizedSCModel(alpha=0.5, l1_ratio=None, **_QUIET)
        with self.assertRaisesRegex(ValueError, "resolved penalty"):
            RegularizedSCModel(**_QUIET).warm_start_from(partial)

    def test_inference_refit_reuses_cached_penalty(self) -> None:
        """End-to-end: with default inference (placebo) the refits run under the
        cached penalty (the warm-start path doesn't break) and the headline CI
        frame is produced. CI *values* may be unbounded on a 5-donor panel, so
        only the cache + frame shape are asserted."""
        model = self._fit(
            RegularizedSCModel(
                alpha=None,
                l1_ratio=None,
                do_backdating=False,
                do_placebo_analysis=True,
                remove_outliers=False,
                print_weights=False,
                verbose=False,
            )
        )
        self.assertIsNotNone(model.alpha)
        self.assertEqual(model.cis_for_main_effects.shape[0], 2)
        self.assertEqual(set(model.inference_comparison["method"]), {"placebo"})
