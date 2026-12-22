# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import io
import logging
import warnings
from contextlib import redirect_stdout
from dataclasses import replace
from typing import Any, Callable, cast
from unittest import TestCase
from unittest.mock import patch

import cvxpy as cp
import numpy as np
import pandas as pd

from ..components import _solvers
from ..configs import StudyConfig
from ..datasets import load_abadie_et_al_2010
from ..exceptions import _PACKAGE_TAG, SCMToolsWarning
from ..inference.config import (
    Bootstrap,
    Conformal,
    InferenceSpec,
    Jackknife,
    Permutation,
    Placebo,
)
from ..inference.placebo import PlaceboInference
from ..methods import _gsdid_correction, _sdid_estimation
from ..methods.gsdid_model import GSDIDModel
from ..methods.sdid_model import SDIDModel
from ..utils.constants import (
    AVERAGE_EFFECT,
    INTERCEPT,
    KEY_CIS_MAIN,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_SUMMARY,
    KEY_TIME_REG_PARAM,
    KEY_TIME_WEIGHTS,
    KEY_UNIT_REG_PARAM,
    KEY_UNIT_WEIGHTS,
    NORM_MEAN,
    NORM_STD,
    TREATED_COL,
)
from ..utils.main import REPORT_LOGGER_NAME


def _make_panel(
    n_units: int,
    n_periods: int,
    treatment_period: int,
    treated: bool,
    covariate_effect: float = 0.0,
    treatment_effect: float = 0.0,
    seed: int = 0,
) -> pd.DataFrame:
    """Build a simple balanced panel for SDID testing.

    Each unit gets a unit fixed effect and a time trend. A covariate column
    ``x1`` is generated; its contribution to the outcome is controlled by
    *covariate_effect*.
    """
    rng = np.random.RandomState(seed)
    rows = []
    for i in range(n_units):
        unit_fe = rng.normal(0, 1)
        for t in range(n_periods):
            x1 = rng.normal(0, 1)
            y = unit_fe + 0.5 * t + covariate_effect * x1 + rng.normal(0, 0.1)
            if treated and t >= treatment_period:
                y += treatment_effect
            rows.append(
                {
                    "unit_id": f"{'T' if treated else 'C'}_{i}",
                    "ds": pd.Timestamp("2024-01-01") + pd.Timedelta(days=t),
                    "y": y,
                    "x1": x1,
                }
            )
    return pd.DataFrame(rows)


_SDID_PATCHES = [
    patch.object(logging.getLogger(REPORT_LOGGER_NAME), "disabled", True),
    # SDIDModel reaches _print_weights through MSPEWeightEstimator.fit(); patch it
    # there so SDIDModel(print_weights=True) tests don't pollute stdout.
    patch.object(_solvers, "_print_weights"),
]


def _apply_sdid_patches(func: Callable) -> Callable:
    """Stack the standard SDID mocks onto *func*."""
    for p in reversed(_SDID_PATCHES):
        func = p(func)
    return func


class TestSDIDModelFitFromStudy(TestCase):
    """`fit(study=...)` must reproduce the legacy `fit()` exactly.

    Uses a multi-treated panel (n_treated=2), SDID's native case, to confirm
    the `StudyConfig` split round-trips multiple treated units correctly."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated = _make_panel(
            n_units=2,
            n_periods=20,
            treatment_period=10,
            treated=True,
            treatment_effect=1.0,
            seed=42,
        )
        self.df_donor = _make_panel(
            n_units=8,
            n_periods=20,
            treatment_period=10,
            treated=False,
            seed=99,
        )

    def _make_model(self) -> SDIDModel:
        return SDIDModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
        )

    def test_warm_start_refits_with_selected_penalties_and_a_new_donor_pool(
        self,
    ) -> None:
        study = self._make_study()
        changed = replace(
            study,
            panel=study.panel.loc[study.panel["unit_id"] != study.control_units[0]],
        )
        for model_type in (SDIDModel, GSDIDModel):
            with self.subTest(model=model_type.__name__):
                kwargs = {
                    "inference": [],
                    "verbose": False,
                    "do_backdating": False,
                    "do_placebo_analysis": False,
                    "use_time_weights": False,
                }
                source = model_type(**kwargs).fit(study=study)
                saved = source.predict()
                receiver = model_type(**kwargs).warm_start_from(source)
                with (
                    patch.object(
                        _sdid_estimation,
                        "_runCVforUnitRegularization",
                        side_effect=AssertionError("unit CV"),
                    ),
                    patch.object(
                        _gsdid_correction,
                        "_ridge_loo_cv_lambda",
                        side_effect=AssertionError("ridge CV"),
                    ),
                ):
                    receiver.fit(study=changed)
                self.assertEqual(
                    receiver.main_results[KEY_UNIT_REG_PARAM],
                    source.main_results[KEY_UNIT_REG_PARAM],
                )
                self.assertEqual(receiver.n_donors, source.n_donors - 1)
                if isinstance(receiver, GSDIDModel):
                    assert isinstance(source, GSDIDModel)
                    self.assertEqual(receiver.selected_alpha_, source.selected_alpha_)
                pd.testing.assert_frame_equal(source.predict(), saved)

    def _make_study(self) -> StudyConfig:
        return StudyConfig.from_legacy(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            outcome_var="y",
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
            covariates=[],
        )

    @_apply_sdid_patches
    def test_study_path_matches_legacy(self, *_mocks: Any) -> None:
        """The `study=` path and the legacy path produce identical effects."""
        legacy = self._make_model().fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )
        from_study = self._make_model().fit(study=self._make_study())
        pd.testing.assert_frame_equal(
            from_study.main_results[KEY_ESTIMATED_EFFECTS],
            legacy.main_results[KEY_ESTIMATED_EFFECTS],
        )
        pd.testing.assert_frame_equal(
            from_study.main_results[KEY_PREDICTED],
            legacy.main_results[KEY_PREDICTED],
        )

    @_apply_sdid_patches
    def test_study_and_legacy_args_are_mutually_exclusive(self, *_mocks: Any) -> None:
        """Passing both `study=` and legacy args is rejected."""
        with self.assertRaisesRegex(ValueError, "not both"):
            self._make_model().fit(
                df_treated=self.df_treated,
                df_donor=self.df_donor,
                outcome_var="y",
                covariates=[],
                date_var="ds",
                unit_id_var="unit_id",
                # pyrefly: ignore [bad-argument-type]
                treatment_ds=self.treatment_ds,
                study=self._make_study(),
            )

    @_apply_sdid_patches
    def test_incomplete_legacy_args_raise(self, *_mocks: Any) -> None:
        """Omitting required legacy args without `study=` is rejected."""
        with self.assertRaisesRegex(ValueError, "Legacy fit requires"):
            self._make_model().fit(df_treated=self.df_treated)


class TestSDIDModelCovariates(TestCase):
    """Verify that SDIDModel correctly incorporates covariates via stacking
    (Abadie et al. 2010) for unit weight estimation only."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated = _make_panel(
            n_units=2,
            n_periods=20,
            treatment_period=10,
            treated=True,
            covariate_effect=2.0,
            treatment_effect=1.0,
            seed=42,
        )
        self.df_donor = _make_panel(
            n_units=8,
            n_periods=20,
            treatment_period=10,
            treated=False,
            covariate_effect=2.0,
            seed=99,
        )

    @_apply_sdid_patches
    def test_fit_with_covariates_succeeds(self, *_mocks: Any) -> None:
        """Fitting with a valid covariate list should complete without error."""
        model = SDIDModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
        )
        model.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            outcome_var="y",
            covariates=["x1"],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )
        self.assertIn("estimated_effects", model.main_results)
        self.assertIn("unit_weights", model.main_results)
        self.assertIn("time_weights", model.main_results)

    @_apply_sdid_patches
    def test_fit_without_covariates_still_works(self, *_mocks: Any) -> None:
        """Fitting with an empty covariate list should still work."""
        model = SDIDModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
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
        self.assertIn("estimated_effects", model.main_results)

    @_apply_sdid_patches
    def test_covariates_affect_unit_weights(self, *_mocks: Any) -> None:
        """Covariates with a strong effect should change unit weights.

        Under covariate stacking (Abadie et al. 2010), covariates are appended
        as extra rows to ``df_pre_period``, which affects unit weight estimation.
        Unit weights should differ when covariates are included.
        """
        model_no_cov = SDIDModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
        )
        model_no_cov.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )

        model_with_cov = SDIDModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
        )
        model_with_cov.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            outcome_var="y",
            covariates=["x1"],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )

        uw_no_cov = model_no_cov.main_results["unit_weights"]
        uw_with_cov = model_with_cov.main_results["unit_weights"]
        self.assertFalse(
            np.allclose(uw_no_cov.values, uw_with_cov.values),
            "Unit weights should differ when covariates are stacked.",
        )


class SDIDCounterfactualIdentityTest(TestCase):
    """`mean(observed_post) - mean(predicted_post)` must equal `result().att` on
    every panel shape, or the plotted gap contradicts the reported effect. The
    counterfactual is always the ω/λ double difference, but τ̂ is only computed
    that way on the closed-form fast path -- off it (covariates, unbalanced) τ̂
    comes from `PanelOLS`, so the two agree by algebra rather than construction."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated = _make_panel(
            n_units=2,
            n_periods=20,
            treatment_period=10,
            treated=True,
            covariate_effect=2.0,
            treatment_effect=1.0,
            seed=42,
        )
        self.df_donor = _make_panel(
            n_units=8,
            n_periods=20,
            treatment_period=10,
            treated=False,
            covariate_effect=2.0,
            seed=99,
        )

    def _assert_gap_matches_att(self, covariates: list[str]) -> None:
        model = SDIDModel(verbose=False, do_backdating=False, do_placebo_analysis=False)
        model.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            outcome_var="y",
            covariates=covariates,
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )
        observed = model.main_results[KEY_OBSERVED][TREATED_COL]
        predicted = model.main_results[KEY_PREDICTED][TREATED_COL]
        post = observed.index >= self.treatment_ds
        gap = float(observed[post].mean() - predicted[post].mean())
        self.assertAlmostEqual(gap, model.result().att, places=8)

    @_apply_sdid_patches
    def test_closed_form_fast_path(self, *_mocks: Any) -> None:
        self._assert_gap_matches_att(covariates=[])

    @_apply_sdid_patches
    def test_panelols_path_via_covariates(self, *_mocks: Any) -> None:
        """A covariate makes the closed form ineligible, so τ̂ is the `PanelOLS`
        coefficient while the counterfactual is still the double difference."""
        self._assert_gap_matches_att(covariates=["x1"])


class TestSDIDSnapshot(TestCase):
    """Near-exact equivalence against fixed fixtures. Guards against silent
    numerical drift in the `MSPEWeightEstimator.fit(...)` +
    `WeightedTWFEEstimator.estimate(...)` composition.

    Tolerance: `rtol=1e-6, atol=1e-9` for series (`atol=1e-7` for the time
    weights, near CLARABEL's precision, since several exact fits exist on this
    10-period, 8-donor panel); `delta=1e-6` for scalars.
    Loose enough to tolerate CPU/BLAS differences across CI hosts (CLARABEL
    is deterministic under multiprocessing spawn on the same machine but not
    necessarily bit-identical across architectures); still tight enough that
    a wrong default in the composed estimator would fail by orders of
    magnitude.

    The fixtures use the same DGP as `TestSDIDModelCovariates` with
    `covariates=[]`."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated = _make_panel(
            n_units=2,
            n_periods=20,
            treatment_period=10,
            treated=True,
            covariate_effect=2.0,
            treatment_effect=1.0,
            seed=42,
        )
        self.df_donor = _make_panel(
            n_units=8,
            n_periods=20,
            treatment_period=10,
            treated=False,
            covariate_effect=2.0,
            seed=99,
        )

    @_apply_sdid_patches
    def test_main_results_match_pre_rewire_snapshot(self, *_mocks: Any) -> None:
        model = SDIDModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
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

        expected_unit_weights = pd.Series(
            [
                -5.7969613033521945,
                0.11456827694267784,
                0.12718807341500618,
                0.12613305448517362,
                0.15113219114549634,
                0.12431533361238149,
                0.12302094651030711,
                0.11351589083843423,
                0.12012623305051916,
            ],
            index=[
                "Intercept",
                "x_C_0",
                "x_C_1",
                "x_C_2",
                "x_C_3",
                "x_C_4",
                "x_C_5",
                "x_C_6",
                "x_C_7",
            ],
        )
        pd.testing.assert_series_equal(
            model.main_results["unit_weights"],
            expected_unit_weights,
            rtol=1e-6,
            atol=1e-9,
            check_names=False,
        )

        expected_time_weights_values = [
            46.86638434627385,
            0.06075236807168314,
            0.11000820897067967,
            0.1769517561801433,
            0.008932403087411556,
            0.1063370069464751,
            1.472132261216155e-11,
            0.4076773216952249,
            3.080614815325717e-11,
            6.503964020444026e-11,
            0.12934093493781496,
        ]
        np.testing.assert_allclose(
            model.main_results["time_weights"].to_numpy(),
            np.array(expected_time_weights_values),
            rtol=1e-6,
            atol=1e-7,
        )

        effects = model.main_results["estimated_effects"]
        self.assertAlmostEqual(
            float(effects.iloc[0, 0]), 1.3243690009034927, delta=1e-6
        )
        self.assertAlmostEqual(
            float(effects.iloc[1, 0]), 0.19879929686373599, delta=1e-6
        )

        # KEY_PREDICTED is the donor-only DiD form; the unit/time weights and τ̂
        # asserted above are unchanged by that construction.
        predicted = model.main_results["predicted_counterfactual"]
        self.assertAlmostEqual(
            float(predicted.iloc[0, 0]), -0.031659879441620076, delta=1e-6
        )
        self.assertAlmostEqual(
            float(predicted.iloc[10, 0]), 4.188125059786257, delta=1e-6
        )
        self.assertAlmostEqual(
            float(predicted.iloc[-1, 0]), 7.886942691626577, delta=1e-6
        )

    @_apply_sdid_patches
    def test_multi_treated_placebo_path_produces_finite_results(
        self, *_mocks: Any
    ) -> None:
        """The multi-treated placebo path samples donor subsets across iterations
        and invokes `WeightedTWFEEstimator.estimate(...)` under the multiprocessing
        dispatcher. Not pinned to specific values (the iteration-sampling RNG +
        spawn-mode worker state makes a tight numerical fixture brittle across
        CI hosts), but a silent default mismatch in the estimator composition
        would show up here as NaN / raise, and neither would slip past a
        finite-shape assertion.

        Placebo is selected explicitly here (the multi-treated default is the
        freeze-λ bootstrap), so this exercises the placebo donor-subset path via
        `compute_bounds` (Algorithm 4). The sensitivity summary is requested too
        (`do_placebo_analysis=True`, `n_treated=2 < n_donors=8`), so
        `placebo_results` holds a finite `KEY_SUMMARY` (CI frames dropped)
        alongside the headline check."""
        model = SDIDModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=True,
            placebo_iterations=3,
            inference=[Placebo()],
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
        self.assertIn(KEY_SUMMARY, model.placebo_results)
        self.assertFalse(model.placebo_results[KEY_SUMMARY].empty)
        # Sensitivity summary is the compute-then-drop path; CI frames are
        # dropped (`_placebo_sensitivity_only`), inference CIs come from the
        # headline engine.
        self.assertNotIn(KEY_CIS_MAIN, model.placebo_results)
        cis = model.cis_for_main_effects
        self.assertFalse(cis.empty)
        self.assertTrue(np.isfinite(cis.to_numpy()).all())
        comp = model.inference_comparison
        self.assertEqual(set(comp["method"]), {"placebo"})
        self.assertTrue(np.isfinite(comp["ci_lower"].to_numpy()).all())
        self.assertTrue(np.isfinite(model.cis_for_main_effects.to_numpy()).all())


class TestSDIDImposeNull(TestCase):
    """`_impose_null` + `_refit_main`: the conformal refit-under-the-null hooks.

    Multi-treated panel so the all-treated-columns shift is exercised."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-09")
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
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )
        return model

    @_apply_sdid_patches
    def test_refit_main_zero_shift_matches_main_fit(self, *_mocks: Any) -> None:
        model = self._fit()
        self.assertGreater(model.n_treated_units, 1)
        with model._impose_null(0.0):
            refit = model._refit_main()
        # Observed is solver-independent → effectively exact at zero shift.
        np.testing.assert_allclose(
            refit[KEY_OBSERVED].to_numpy(),
            model.main_results[KEY_OBSERVED].to_numpy(),
            rtol=1e-9,
            atol=1e-9,
        )
        # Predicted is re-estimated (weights NOT frozen); deterministic solver
        # on unchanged pre-period data → matches within solver tolerance.
        np.testing.assert_allclose(
            refit[KEY_PREDICTED].to_numpy(),
            model.main_results[KEY_PREDICTED].to_numpy(),
            rtol=1e-5,
            atol=1e-6,
        )

    @_apply_sdid_patches
    def test_shift_lowers_post_observed_and_gap_by_tau0(self, *_mocks: Any) -> None:
        model = self._fit()
        tau0 = 1.5
        with model._impose_null(0.0):
            refit0 = model._refit_main()
        with model._impose_null(tau0):
            refitg = model._refit_main()
        post = refit0[KEY_OBSERVED].index >= model.treatment_ds
        obs0 = refit0[KEY_OBSERVED].iloc[:, 0]
        obsg = refitg[KEY_OBSERVED].iloc[:, 0]
        # Observed (raw scale): post drops by exactly tau0, pre unchanged. This is
        # solver-independent, so the wide-shift + reverse-normalization is exact.
        np.testing.assert_allclose(
            obsg[post].to_numpy(), obs0[post].to_numpy() - tau0, rtol=1e-9, atol=1e-7
        )
        np.testing.assert_allclose(
            obsg[~post].to_numpy(), obs0[~post].to_numpy(), rtol=1e-9, atol=1e-9
        )
        # Predicted: invariant to a post-only tau0 shift by construction, since
        # the counterfactual reads donors and the treated PRE profile only, and
        # `_impose_null` touches neither. This is the out-of-sample property in
        # its sharpest form: a shift to the treated post outcomes cannot move the
        # trajectory that predicts them.
        np.testing.assert_allclose(
            refitg[KEY_PREDICTED].to_numpy(),
            refit0[KEY_PREDICTED].to_numpy(),
            rtol=1e-9,
            atol=1e-9,
        )
        # Gap (obs - pred): predicted is unchanged, so the post gap drops by
        # exactly tau0 (the conformal null); pre gap is unchanged.
        gap0 = (refit0[KEY_OBSERVED] - refit0[KEY_PREDICTED]).iloc[:, 0]
        gapg = (refitg[KEY_OBSERVED] - refitg[KEY_PREDICTED]).iloc[:, 0]
        np.testing.assert_allclose(
            gapg[post].to_numpy(), gap0[post].to_numpy() - tau0, rtol=1e-9, atol=1e-7
        )
        np.testing.assert_allclose(
            gapg[~post].to_numpy(), gap0[~post].to_numpy(), rtol=1e-9, atol=1e-9
        )

    @_apply_sdid_patches
    def test_context_restores_panel_on_exit(self, *_mocks: Any) -> None:
        model = self._fit()
        wide_before = model.df_all_periods.copy()
        long_before = model.df_all_periods_long.copy()
        with model._impose_null(3.0):
            self.assertFalse(
                np.allclose(
                    model.df_all_periods[model.treated_columns].to_numpy(),
                    wide_before[model.treated_columns].to_numpy(),
                )
            )
        pd.testing.assert_frame_equal(model.df_all_periods, wide_before)
        pd.testing.assert_frame_equal(model.df_all_periods_long, long_before)

    @_apply_sdid_patches
    def test_nonfinite_shift_raises(self, *_mocks: Any) -> None:
        model = self._fit()
        with self.assertRaisesRegex(ValueError, "must be finite"):
            with model._impose_null(float("nan")):
                pass


class TestSDIDInferenceSelection(TestCase):
    """`inference=` chooses the headline-CI engine; the forced default routes
    on the treated count. The placebo *sensitivity* role is single-treated by
    default; multi-treated is opt-in via `do_placebo_analysis=True` and still
    needs `n_treated < n_donors`."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        # Multi-treated (n_treated = 2) over 8 donors.
        self.df_treated = _make_panel(2, 20, 10, True, treatment_effect=1.0, seed=42)
        self.df_donor = _make_panel(8, 20, 10, False, seed=99)

    def _fit(self, **kwargs: Any) -> SDIDModel:
        model = SDIDModel(
            verbose=False, do_backdating=False, placebo_iterations=5, **kwargs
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

    def test_default_specs_route_by_treated_count(self) -> None:
        """The forced default routes on n_treated: placebo at n_treated == 1
        (the only valid engine there), the freeze-λ cluster bootstrap for every
        n_treated > 1 (the only consistently-calibrated engine on the count DGP
        sweep). Pure function of `(n_treated, n_donors)`, checked with literals;
        `n_donors` does not route."""
        m = SDIDModel(verbose=False)
        boot = Bootstrap(freeze_regularization=True)
        # Single treated: only placebo is valid.
        self.assertEqual(m.default_inference_specs(1, 5), [Placebo()])
        # Every n_treated > 1 -> freeze-λ bootstrap, across donor regimes.
        self.assertEqual(m.default_inference_specs(2, 30), [boot])
        self.assertEqual(m.default_inference_specs(5, 30), [boot])
        self.assertEqual(m.default_inference_specs(5, 5), [boot])
        self.assertEqual(m.default_inference_specs(5, 3), [boot])
        self.assertEqual(m.default_inference_specs(10, 10), [boot])
        self.assertEqual(m.default_inference_specs(30, 60), [boot])
        self.assertEqual(m.default_inference_specs(15, 10), [boot])
        self.assertEqual(m.default_inference_specs(30, 10), [boot])
        # The default bootstrap freezes the penalty; a plain Bootstrap() would not.
        self.assertNotEqual(m.default_inference_specs(5, 30), [Bootstrap()])

    @_apply_sdid_patches
    def test_small_n_default_is_bootstrap_inference(self, *_mocks: Any) -> None:
        """At n_treated = 2 (> 1) the default headline is the freeze-λ cluster
        bootstrap (clt): the only consistently-calibrated engine on the count
        DGP sweep; the placebo sensitivity summary is off by default for
        multi-treated (`placebo_results` empty), and jackknife does not run by
        default."""
        model = self._fit()
        self.assertFalse(model.cis_for_main_effects.empty)
        comp = model.inference_comparison
        self.assertEqual(set(comp["method"]), {"bootstrap"})
        self.assertEqual(set(comp["ci_method"]), {"clt"})
        self.assertFalse(model.placebo_results)

    @_apply_sdid_patches
    def test_multi_treated_sensitivity_off_by_default_opt_in(
        self, *_mocks: Any
    ) -> None:
        """Sensitivity is opt-in for multi-treated: the default
        (`do_placebo_analysis=None`) produces no summary, and
        `do_placebo_analysis=True` turns it on (2 < 8 donors)."""
        self.assertFalse(self._fit().placebo_results)
        self.assertIn(KEY_SUMMARY, self._fit(do_placebo_analysis=True).placebo_results)

    @_apply_sdid_patches
    def test_single_treated_sensitivity_on_by_default(self, *_mocks: Any) -> None:
        """Single-treated keeps sensitivity ON by default (`do_placebo_analysis`
        left at `None`)."""
        df_treated = _make_panel(1, 20, 10, True, treatment_effect=1.0, seed=42)
        model = SDIDModel(verbose=False, do_backdating=False, placebo_iterations=5)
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
        self.assertIn(KEY_SUMMARY, model.placebo_results)

    @_apply_sdid_patches
    def test_multi_treated_sensitivity_skipped_when_too_few_donors(
        self, *_mocks: Any
    ) -> None:
        """The placebo sensitivity summary needs strictly more donors than
        treated units. At n_treated = 4 >= n_donors = 3 the sweep cannot draw a
        pseudo-treated group that leaves >= 1 control, so `run_sensitivity` is
        False and it is skipped gracefully (`placebo_results` empty), matching
        the `_run_placebo_analysis` / `_spec_valid_for_shape` donor guards,
        rather than raising. The freeze-λ bootstrap still delivers the headline
        (it is the one engine that runs when donors <= treated)."""
        df_treated = _make_panel(4, 20, 10, True, treatment_effect=1.0, seed=42)
        df_donor = _make_panel(3, 20, 10, False, seed=99)
        model = SDIDModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=True,
            placebo_iterations=5,
        )
        model.fit(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )
        self.assertFalse(model.placebo_results)
        self.assertFalse(model.cis_for_main_effects.empty)
        self.assertEqual(set(model.inference_comparison["method"]), {"bootstrap"})

    @_apply_sdid_patches
    def test_unsupported_spec_dropped_with_warning(self, *_mocks: Any) -> None:
        """Permutation is invalid for SDID (needs single-treated + the
        `include_treated_as_donor` path). It is dropped with a warning and the
        fit falls back to the shape default (bootstrap) rather than raising."""
        with self.assertWarns(SCMToolsWarning):
            model = self._fit(inference=[Permutation()])
        self.assertEqual(set(model.inference_comparison["method"]), {"bootstrap"})

    @_apply_sdid_patches
    def test_inference_comparison_default(self, *_mocks: Any) -> None:
        """The default (bootstrap) fit yields a one-method comparison
        frame with the standard long-form columns, one row per effect."""
        comp = self._fit().inference_comparison
        self.assertEqual(
            list(comp.columns),
            [
                "method",
                "effect",
                "estimate",
                "ci_lower",
                "ci_upper",
                "se",
                "p_value",
                "ci_method",
                "ci_tails",
            ],
        )
        self.assertEqual(set(comp["method"]), {"bootstrap"})
        self.assertEqual(len(comp), 2)

    @_apply_sdid_patches
    def test_loo_effects_exposed_when_jackknife_runs(self, *_mocks: Any) -> None:
        """When jackknife is a selected engine, `result().loo_effects` exposes the
        per-leave-one-out ATT vector (Algorithm 3 all-units LOO: one entry per
        treated + donor unit). This is the input to the downstream LOO robustness
        diagnostics (sign-stability / CV) that read the per-drop estimates."""
        model = self._fit(inference=[Jackknife()])
        loo = model.result().loo_effects
        self.assertIsInstance(loo, pd.Series)
        # all-units LOO drops each of the 2 treated + 8 donor columns.
        self.assertEqual(len(loo), 10)
        self.assertTrue(np.isfinite(loo.to_numpy()).all())

    @_apply_sdid_patches
    def test_loo_effects_empty_without_jackknife(self, *_mocks: Any) -> None:
        """The default (bootstrap headline, no jackknife) leaves `loo_effects` an
        empty Series: no jackknife engine ran, so there is no LOO vector."""
        loo = self._fit().result().loo_effects
        self.assertIsInstance(loo, pd.Series)
        self.assertTrue(loo.empty)


class TestSDIDFinalizeSpecs(TestCase):
    """`_finalize_inference_specs`: validity-filter + headline-order + fallback
    across n_treated shapes (no fit needed; `n_treated_units` set directly).
    Covers the SDID side of the selection policy."""

    def _model(self, n_treated: int) -> SDIDModel:
        model = SDIDModel(verbose=False)
        model.n_treated_units = n_treated
        # `_spec_valid_for_shape` gates multi-treated placebo on the donor count
        # (needs >= n_treated). Give the unfit model an ample donor pool so the
        # selection-policy tests aren't gated by donor scarcity; the
        # donor-shortage drop is covered separately below.
        model.donor_columns = [f"x_donor_{i}" for i in range(50)]
        model.n_donors = 50
        return model

    @staticmethod
    def _names(specs: list[InferenceSpec]) -> list[str | None]:
        return [getattr(s, "name", None) for s in specs]

    def test_n1_includes_placebo_headline_jackknife_controls_only_bootstrap_dropped(
        self,
    ) -> None:
        # (b) n=1, includes placebo -> placebo headline; jackknife runs
        # controls-only (warns); bootstrap dropped (warns).
        model = self._model(1)
        with self.assertWarns(SCMToolsWarning):
            specs = model._finalize_inference_specs(
                [Jackknife(), Placebo(), Bootstrap()]
            )
        self.assertEqual(self._names(specs), ["placebo", "jackknife"])

    def test_n3_bootstrap_is_headline_jackknife_runs(self) -> None:
        # (c) n>1, bootstrap is the shape default -> it leads the headline;
        # jackknife still runs alongside.
        model = self._model(3)
        specs = model._finalize_inference_specs([Jackknife(), Bootstrap()])
        self.assertEqual(self._names(specs), ["bootstrap", "jackknife"])

    def test_n1_no_placebo_only_controls_only_jackknife(self) -> None:
        # (c) n=1, no placebo -> jackknife controls-only; bootstrap dropped.
        model = self._model(1)
        with self.assertWarns(SCMToolsWarning):
            specs = model._finalize_inference_specs([Jackknife(), Bootstrap()])
        self.assertEqual(self._names(specs), ["jackknife"])

    def test_n12_bootstrap_is_headline_all_run(self) -> None:
        # (d) n>1 (incl. >=10), bootstrap is the shape default -> bootstrap
        # headline; placebo + jackknife still run alongside.
        model = self._model(12)
        specs = model._finalize_inference_specs([Placebo(), Jackknife(), Bootstrap()])
        self.assertEqual(specs[0].name, "bootstrap")
        self.assertEqual(set(self._names(specs)), {"placebo", "jackknife", "bootstrap"})

    def test_n12_bootstrap_leads_even_when_listed_last(self) -> None:
        # (e) bootstrap is the shape default, so it leads the headline even when
        # the caller lists it after placebo.
        model = self._model(12)
        specs = model._finalize_inference_specs([Placebo(), Bootstrap()])
        self.assertEqual(self._names(specs), ["bootstrap", "placebo"])

    def test_all_invalid_falls_back_to_default(self) -> None:
        # n=1, only bootstrap (invalid) -> fall back to the shape default placebo.
        model = self._model(1)
        with self.assertWarns(SCMToolsWarning):
            specs = model._finalize_inference_specs([Bootstrap()])
        self.assertEqual(self._names(specs), ["placebo"])

    def test_conformal_dropped_for_sdid(self) -> None:
        # Conformal is unsupported for SDID -> dropped; placebo survives.
        model = self._model(3)
        with self.assertWarns(SCMToolsWarning):
            specs = model._finalize_inference_specs([Placebo(), Conformal()])
        self.assertEqual(self._names(specs), ["placebo"])

    def test_explicit_empty_stays_empty(self) -> None:
        # `inference=[]` (explicit no-inference) is never resurrected to default.
        self.assertEqual(self._model(3)._finalize_inference_specs([]), [])

    def test_placebo_dropped_when_too_few_donors(self) -> None:
        # n_treated > n_donors: multi-treated placebo can't draw `n` distinct
        # donors per replicate, so it is dropped (with a notice) rather than
        # crashing later in `rng.choice(..., replace=False)`; jackknife leads.
        model = self._model(5)
        model.donor_columns = [f"x_donor_{i}" for i in range(3)]
        model.n_donors = 3
        with self.assertWarns(SCMToolsWarning):
            specs = model._finalize_inference_specs([Placebo(), Jackknife()])
        self.assertEqual(self._names(specs), ["jackknife"])


class TestPlaceboUnitRegularizationParameterSetter(TestCase):
    """The `placebo_unit_regularization_parameter` property setter validates its
    input: None and finite non-negative numerics are accepted (and coerced to
    float); bools and non-numerics raise `TypeError`; negative and non-finite
    values raise `ValueError`. No fit required: pure property logic."""

    def test_none_is_accepted(self) -> None:
        model = SDIDModel(verbose=False)
        model.placebo_unit_regularization_parameter = 1.0
        model.placebo_unit_regularization_parameter = None
        self.assertIsNone(model.placebo_unit_regularization_parameter)

    def test_valid_float_is_stored(self) -> None:
        model = SDIDModel(verbose=False)
        model.placebo_unit_regularization_parameter = 0.25
        self.assertEqual(model.placebo_unit_regularization_parameter, 0.25)

    def test_zero_is_accepted(self) -> None:
        model = SDIDModel(verbose=False)
        model.placebo_unit_regularization_parameter = 0.0
        self.assertEqual(model.placebo_unit_regularization_parameter, 0.0)

    def test_int_is_coerced_to_float(self) -> None:
        model = SDIDModel(verbose=False)
        model.placebo_unit_regularization_parameter = 3
        value = model.placebo_unit_regularization_parameter
        self.assertIsInstance(value, float)
        self.assertEqual(value, 3.0)

    def test_bool_raises_type_error(self) -> None:
        model = SDIDModel(verbose=False)
        with self.assertRaises(TypeError):
            model.placebo_unit_regularization_parameter = True

    def test_non_numeric_raises_type_error(self) -> None:
        model = SDIDModel(verbose=False)
        with self.assertRaises(TypeError):
            # pyrefly: ignore [bad-argument-type]
            model.placebo_unit_regularization_parameter = "x"

    def test_negative_raises_value_error(self) -> None:
        model = SDIDModel(verbose=False)
        with self.assertRaises(ValueError):
            model.placebo_unit_regularization_parameter = -1.0

    def test_non_finite_raises_value_error(self) -> None:
        model = SDIDModel(verbose=False)
        with self.assertRaises(ValueError):
            model.placebo_unit_regularization_parameter = float("nan")
        with self.assertRaises(ValueError):
            model.placebo_unit_regularization_parameter = float("inf")


class TestSDIDGetTimeWeights(TestCase):
    """`get_time_weights` returns None before a fit and a tidy two-column frame
    after. Uses the multi-treated DGP + standard SDID mocks shared across this
    file so the fitted-model path is exercised end to end."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated = _make_panel(2, 20, 10, True, treatment_effect=1.0, seed=42)
        self.df_donor = _make_panel(8, 20, 10, False, seed=99)

    def _fit(self) -> SDIDModel:
        model = SDIDModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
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

    def test_returns_none_before_fit(self) -> None:
        model = SDIDModel(verbose=False)
        self.assertIsNone(model.get_time_weights())

    @_apply_sdid_patches
    def test_returns_dataframe_after_fit(self, *_mocks: Any) -> None:
        model = self._fit()
        tw = model.get_time_weights()
        self.assertIsInstance(tw, pd.DataFrame)
        assert tw is not None  # narrow for pyre
        self.assertEqual(list(tw.columns), ["ds", "weight"])
        self.assertFalse(tw.empty)
        self.assertTrue(np.isfinite(tw["weight"].to_numpy()).all())

    @_apply_sdid_patches
    def test_include_intercept_false_drops_intercept_row(self, *_mocks: Any) -> None:
        model = self._fit()
        with_intercept = model.get_time_weights(include_intercept=True)
        without_intercept = model.get_time_weights(include_intercept=False)
        assert with_intercept is not None  # narrow for pyre
        assert without_intercept is not None  # narrow for pyre
        # The intercept-excluded frame never carries an Intercept date row...
        self.assertNotIn(INTERCEPT, without_intercept["ds"].tolist())
        # ...and is never larger than the intercept-included frame.
        self.assertLessEqual(len(without_intercept), len(with_intercept))


class TestSDIDUseTimeWeights(TestCase):
    """`use_time_weights=False` skips the time-weight estimation stage and uses
    uniform 1/T_pre pre-period weights (zero intercept)."""

    def setUp(self) -> None:
        # 10 pre-periods (t=0..9), 10 post-periods (t=10..19).
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated = _make_panel(2, 20, 10, True, treatment_effect=1.0, seed=42)
        self.df_donor = _make_panel(8, 20, 10, False, seed=99)

    def _fit(self, use_time_weights: bool) -> SDIDModel:
        model = SDIDModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            inference=[],  # skip inference; assertions read main_results only
            use_time_weights=use_time_weights,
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

    @_apply_sdid_patches
    def test_false_gives_uniform_weights(self, *_mocks: Any) -> None:
        tw = self._fit(use_time_weights=False).main_results[KEY_TIME_WEIGHTS]
        non_intercept = tw.drop(INTERCEPT)
        # 10 pre-periods, each weighted 1/10; intercept is zero.
        self.assertEqual(len(non_intercept), 10)
        np.testing.assert_allclose(non_intercept.to_numpy(dtype=float), 0.1)
        self.assertEqual(float(tw.loc[INTERCEPT]), 0.0)
        self.assertAlmostEqual(float(non_intercept.sum()), 1.0)

    @_apply_sdid_patches
    def test_false_skips_reg_param_but_estimate_is_finite(self, *_mocks: Any) -> None:
        model = self._fit(use_time_weights=False)
        # Estimation stage skipped -> no time regularization parameter is written.
        self.assertNotIn(KEY_TIME_REG_PARAM, model.main_results)
        tau = float(
            model.main_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT, TREATED_COL]
        )
        self.assertTrue(np.isfinite(tau))

    @_apply_sdid_patches
    def test_false_differs_from_estimated_lambda(self, *_mocks: Any) -> None:
        false_m = self._fit(use_time_weights=False)
        true_m = self._fit(use_time_weights=True)
        tw_false = (
            false_m.main_results[KEY_TIME_WEIGHTS].drop(INTERCEPT).to_numpy(dtype=float)
        )
        tw_true = (
            true_m.main_results[KEY_TIME_WEIGHTS].drop(INTERCEPT).to_numpy(dtype=float)
        )
        # Default (True) estimates non-uniform weights, so both the weights and the
        # resulting point estimate differ from the uniform-weight run.
        self.assertFalse(np.allclose(tw_false, tw_true))
        tau_false = float(
            false_m.main_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT, TREATED_COL]
        )
        tau_true = float(
            true_m.main_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT, TREATED_COL]
        )
        self.assertNotAlmostEqual(tau_false, tau_true)

    def test_false_raises_on_zero_pre_periods(self) -> None:
        """A degenerate panel with no pre-treatment period (misconfigured
        treatment date, or a placebo/backdating refit that leaves zero pre-period
        rows) fails with an explicit, actionable error instead of a bare
        ZeroDivisionError from the 1/T_pre computation. `_runSDID` is exercised
        directly with supplied `unit_weights` because that is the refit shape that
        reaches this branch first: frozen unit weights skip the unit-weight stage,
        so the uniform time-weight division is the first thing evaluated."""
        dates = pd.date_range("2024-01-01", periods=4, freq="D")
        treatment_ds = dates[0]  # every period is post-treatment -> zero pre rows
        df_all_periods = pd.DataFrame(
            np.arange(12, dtype=float).reshape(4, 3),
            index=dates,
            columns=["T_0", "C_0", "C_1"],
        )
        model = SDIDModel(verbose=False, use_time_weights=False)
        with self.assertRaisesRegex(ValueError, "at least one pre-treatment"):
            model._runSDID(
                df_all_periods=df_all_periods,
                df_pre_period=df_all_periods.iloc[:0],
                df_all_periods_long=pd.DataFrame(),
                treated_columns=["T_0"],
                donor_columns=["C_0", "C_1"],
                normalization_parameters=pd.Series({NORM_MEAN: 0.0, NORM_STD: 1.0}),
                treatment_ds=treatment_ds,
                unit_weights=pd.Series([0.5, 0.5], index=["C_0", "C_1"]),
                verbose=False,
            )


class TestSDIDPlotWarnings(TestCase):
    """Plotting a fit raises no pandas FutureWarning: plotly's validators call
    the deprecated `Series.dt.to_pydatetime` on any datetime Series."""

    @_apply_sdid_patches
    def test_plot_raises_no_to_pydatetime_future_warning(self, *_mocks: Any) -> None:
        model = SDIDModel(verbose=False).fit(
            df_treated=_make_panel(1, 20, 10, treated=True, treatment_effect=1.0),
            df_donor=_make_panel(6, 20, 10, treated=False, seed=99),
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-11"),
        )
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            model.plot(show_figures=False, save_figures=False)
        self.assertEqual(
            [str(w.message) for w in caught if "to_pydatetime" in str(w.message)],
            [],
        )


class TestSDIDPlotBeforeFit(TestCase):
    """The plotting and weight entry points are no-ops on an unfitted model:
    they warn, print the "is not estimated" notice and return None instead of
    raising. No fit and no plotting backend needed: the guard short-circuits
    before any rendering."""

    def test_plot_before_fit_returns_none(self) -> None:
        model = SDIDModel(verbose=False)
        buf = io.StringIO()
        with redirect_stdout(buf), self.assertWarnsRegex(SCMToolsWarning, "not fitted"):
            self.assertIsNone(model.plot())
        self.assertIn("is not estimated", buf.getvalue())

    def test_plot_raw_trends_before_fit_returns_none(self) -> None:
        model = SDIDModel(verbose=False)
        buf = io.StringIO()
        with redirect_stdout(buf), self.assertWarnsRegex(SCMToolsWarning, "not fitted"):
            self.assertIsNone(model.plot_raw_trends_of_weighted_units())
        self.assertIn("is not estimated", buf.getvalue())

    def test_weights_before_fit_warn_and_return_none(self) -> None:
        model = SDIDModel(verbose=False)
        with redirect_stdout(io.StringIO()):
            with self.assertWarnsRegex(SCMToolsWarning, "Time weights are not"):
                self.assertIsNone(model.get_time_weights())
            with self.assertWarnsRegex(SCMToolsWarning, "Unit weights are not"):
                self.assertIsNone(model.get_unit_weights())


class TestSDIDBackdatingInsufficientData(TestCase):
    """`_run_backdating` swallows a too-short backdating window: the
    "insufficient data" `ValueError` raised inside the `try` is caught and
    warned about, so `fit(do_backdating=True)` completes with an empty
    `backdating_results` rather than propagating. A near-zero
    `backdating_test_split` pushes the pseudo-treatment cutoff past the last
    pre-period date, leaving < 2 dates on/after it and tripping the guard,
    while the main fit keeps a healthy pre-period."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated = _make_panel(2, 20, 10, True, treatment_effect=1.0, seed=42)
        self.df_donor = _make_panel(8, 20, 10, False, seed=99)

    @_apply_sdid_patches
    def test_backdating_swallows_insufficient_data(self, *_mocks: Any) -> None:
        model = SDIDModel(
            verbose=False,
            do_backdating=True,
            # Cutoff lands past the last pre-period date -> 0 dates on/after it.
            backdating_test_split=0.001,
            do_placebo_analysis=False,
            cv_for_regularization=False,
        )
        with self.assertWarnsRegex(
            SCMToolsWarning, f"^{_PACKAGE_TAG}: Backdating failed"
        ):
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
        # The main fit still succeeds; only backdating is swallowed to empty.
        self.assertIn(KEY_ESTIMATED_EFFECTS, model.main_results)
        self.assertEqual(model.backdating_results, {})


class SDIDBackdatingPenaltyTest(TestCase):
    def test_backdating_reestimates_unit_penalty(self) -> None:
        df_treated = _make_panel(2, 20, 10, True, treatment_effect=1.0, seed=42)
        df_donor = _make_panel(5, 20, 10, False, seed=99)
        cutoff = cast(pd.Timestamp, pd.Timestamp("2024-01-11"))
        model_kwargs: dict[str, Any] = {
            "inference": [],
            "do_placebo_analysis": False,
            "print_weights": False,
            "verbose": False,
            "cv_for_regularization": False,
        }
        frames: dict[str, Any] = {
            "outcome_var": "y",
            "covariates": [],
            "date_var": "ds",
            "unit_id_var": "unit_id",
        }
        model = SDIDModel(do_backdating=True, **model_kwargs).fit(
            df_treated=df_treated, df_donor=df_donor, treatment_ds=cutoff, **frames
        )
        direct = SDIDModel(do_backdating=False, **model_kwargs).fit(
            df_treated=df_treated[df_treated["ds"] < cutoff],
            df_donor=df_donor[df_donor["ds"] < cutoff],
            treatment_ds=cast(pd.Timestamp, pd.Timestamp("2024-01-09")),
            **frames,
        )
        self.assertAlmostEqual(
            model.backdating_results[KEY_UNIT_REG_PARAM],
            direct.main_results[KEY_UNIT_REG_PARAM],
            places=10,
        )
        pd.testing.assert_series_equal(
            model.backdating_results[KEY_ESTIMATED_EFFECTS][TREATED_COL],
            direct.main_results[KEY_ESTIMATED_EFFECTS][TREATED_COL],
        )
        self.assertNotEqual(
            model.backdating_results[KEY_UNIT_REG_PARAM],
            model.main_results[KEY_UNIT_REG_PARAM],
        )


class BlockRefitTest(TestCase):
    def setUp(self) -> None:
        self.model = SDIDModel(
            print_weights=False,
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            cv_for_regularization=False,
            inference=[],
        )
        self.model.fit(
            df_treated=_make_panel(2, 20, 10, True, treatment_effect=1.0, seed=42),
            df_donor=_make_panel(5, 20, 10, False, seed=99),
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            treatment_ds=cast(pd.Timestamp, pd.Timestamp("2024-01-11")),
        )

    def test_full_block_refit_reproduces_main_fit(self) -> None:
        refit = self.model._refit_block(
            treated_source_units=self.model.treated_columns,
            donor_source_units=self.model.donor_columns,
            unit_regularization_parameter=float(
                self.model.main_results[KEY_UNIT_REG_PARAM]
            ),
        )
        for key in (KEY_OBSERVED, KEY_PREDICTED, KEY_ESTIMATED_EFFECTS):
            pd.testing.assert_frame_equal(refit[key], self.model.main_results[key])
        for key in (KEY_UNIT_WEIGHTS, KEY_TIME_WEIGHTS):
            pd.testing.assert_series_equal(refit[key], self.model.main_results[key])

    def test_block_refit_preserves_duplicate_source_occurrences(self) -> None:
        treated_source = self.model.treated_columns[0]
        comparison_source = self.model.donor_columns[0]
        captured: list[dict[str, Any]] = []

        def _capture_block(**kwargs: Any) -> dict[str, Any]:
            captured.append(kwargs)
            return {}

        self.model._runSDID = _capture_block  # type: ignore[assignment]
        self.model._refit_block(
            treated_source_units=(treated_source, treated_source),
            donor_source_units=(comparison_source, comparison_source),
            synthetic_unit_prefix="test",
        )

        block = captured[0]
        self.assertEqual(block["treated_columns"], ["y_test0", "y_test1"])
        self.assertEqual(block["donor_columns"], ["x_test0", "x_test1"])
        pd.testing.assert_series_equal(
            block["df_all_periods"]["y_test0"],
            block["df_all_periods"]["y_test1"],
            check_names=False,
        )
        long_counts = block["df_all_periods_long"].groupby("unit_id").size()
        self.assertEqual(
            long_counts.to_dict(),
            {"x_test0": 20, "x_test1": 20, "y_test0": 20, "y_test1": 20},
        )

    def test_duplicate_sources_require_synthetic_identities(self) -> None:
        treated_source = self.model.treated_columns[0]
        with self.assertRaisesRegex(ValueError, "Repeated source units require"):
            self.model._refit_block(
                treated_source_units=(treated_source, treated_source),
                donor_source_units=self.model.donor_columns,
            )


class FastResampleTest(TestCase):
    """`fast_resample=True` must be BIT-IDENTICAL to the default. It only changes HOW the bootstrap
    cluster-refit selects each draw's long-panel rows: a per-unit `groupby` slice cached once vs a
    per-draw object-dtype `unit_id == source` mask, which returns the same rows in the same order, so
    every number is unchanged. Uses bootstrap inference to exercise the resample path."""

    def _fit(self, fast_resample: bool) -> SDIDModel:
        df_treated = _make_panel(
            3,
            24,
            16,
            treated=True,
            covariate_effect=1.5,
            treatment_effect=2.0,
            seed=101,
        )
        df_donor = _make_panel(
            12,
            24,
            16,
            treated=False,
            covariate_effect=1.5,
            treatment_effect=0.0,
            seed=202,
        )
        model = SDIDModel(
            print_weights=False,
            verbose=False,
            do_backdating=False,
            cv_for_regularization=True,
            fast_resample=fast_resample,
            inference=[Bootstrap(iterations=25, seed=0)],
        )
        model.fit(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            covariates=["x1"],
            date_var="ds",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-01") + pd.Timedelta(days=16),
            unit_id_var="unit_id",
        )
        return model

    def test_fast_resample_is_bit_identical(self) -> None:
        base = self._fit(fast_resample=False)
        cand = self._fit(fast_resample=True)
        pd.testing.assert_series_equal(
            cand.main_results[KEY_UNIT_WEIGHTS],
            base.main_results[KEY_UNIT_WEIGHTS],
            rtol=0,
            atol=0,
        )
        pd.testing.assert_series_equal(
            cand.main_results[KEY_TIME_WEIGHTS],
            base.main_results[KEY_TIME_WEIGHTS],
            rtol=0,
            atol=0,
        )
        pd.testing.assert_frame_equal(
            cand.main_results[KEY_ESTIMATED_EFFECTS],
            base.main_results[KEY_ESTIMATED_EFFECTS],
            rtol=0,
            atol=0,
        )
        # Bootstrap is the affected engine: its SE/CI/p come from the per-refit spread, and the refit
        # panels are identical, so inference_comparison is bit-identical too.
        pd.testing.assert_frame_equal(
            cand.inference_comparison.reset_index(drop=True),
            base.inference_comparison.reset_index(drop=True),
            rtol=0,
            atol=0,
            check_dtype=False,
        )

    def test_fast_resample_constructs_identical_panel(self) -> None:
        """Direct test of the exact optimized surface AND cache invalidation. The long panel the
        bootstrap refit hands to `_runSDID` must be identical (rtol=0, atol=0, incl. dtypes) for the
        object-mask path vs the cached-groupby path: with DUPLICATE draws and a non-contiguous
        (shuffled) source long frame. Crucially, the fast cache is PRIMED against the original frame,
        then `df_all_periods_long` is REPLACED with a shuffled copy *without* clearing the cache: the
        live-identity guard (`_long_by_unit_frame is df`) must transparently rebuild against the new
        frame. A stale cache would return the old within-unit row order and fail this assertion."""
        model = self._fit(
            fast_resample=False
        )  # populate df_all_periods_long / columns / weights
        units = list(model.treated_columns) + list(model.donor_columns)
        resampled = [
            units[0],
            units[0],
            units[1],
            units[1],
        ] + units  # duplicate draws + a full pass

        captured: list[pd.DataFrame] = []

        def _capture_panel(**kw: Any) -> dict[str, Any]:
            captured.append(kw["df_all_periods_long"])
            return {}

        model._runSDID = _capture_panel  # type: ignore[assignment]

        # Prime the fast cache against the ORIGINAL long frame.
        model._fast_resample = True
        model._refit_with_bootstrap_resample(resampled)
        captured.clear()

        # Replace the long frame with a shuffled copy (same rows, different within-unit order) WITHOUT
        # clearing the cache: the `is`-identity guard must detect the new frame and rebuild.
        model.df_all_periods_long = model.df_all_periods_long.sample(
            frac=1.0, random_state=1
        ).reset_index(drop=True)
        model._fast_resample = False
        model._refit_with_bootstrap_resample(
            resampled
        )  # object-mask path on the NEW frame -> captured[0]
        model._fast_resample = True
        model._refit_with_bootstrap_resample(
            resampled
        )  # fast path, STALE cache present -> captured[1]

        pd.testing.assert_frame_equal(captured[1], captured[0], rtol=0, atol=0)


class TestSDIDWeightOutputModes(TestCase):
    """SDID weights two axes, so the count prints once per axis, except when
    time-weight estimation is off and the stored series is synthetic."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated = _make_panel(2, 20, 10, True, treatment_effect=1.0, seed=42)
        self.df_donor = _make_panel(5, 20, 10, False, seed=99)

    def _fit_stdout(self, **kwargs: Any) -> str:
        model = SDIDModel(
            do_backdating=False,
            do_placebo_analysis=False,
            inference=[],
            **kwargs,
        )
        buf = io.StringIO()
        with redirect_stdout(buf):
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
        return buf.getvalue()

    def test_count_lines_cover_both_axes(self) -> None:
        out = self._fit_stdout(verbose=True, print_weights=False)
        self.assertIn("donor units with absolute donor weight >= 1e-4.", out)
        self.assertIn("time periods with absolute time weight >= 1e-4.", out)
        self.assertNotIn("Donor units (", out)
        self.assertNotIn("Time periods (", out)

    def test_no_time_count_when_time_weights_disabled(self) -> None:
        """The uniform 1/T_pre series is synthesized; counting it would imply
        an estimate that never happened."""
        out = self._fit_stdout(
            verbose=True, print_weights=False, use_time_weights=False
        )
        self.assertIn("donor units with absolute donor weight >= 1e-4.", out)
        self.assertNotIn("time period", out)

    def test_not_verbose_mutes_both_tables(self) -> None:
        out = self._fit_stdout(verbose=False, print_weights=True)
        self.assertNotIn("Donor units (", out)
        self.assertNotIn("Time periods (", out)
        self.assertNotIn("absolute donor weight", out)


class TimeWeightUnitShiftTest(TestCase):
    """With more pre-periods than donors the time-weight regression fits exactly
    in many ways, so a constant added to a unit must not change which fit is
    returned: the time weights sum to one, so the problem is the same."""

    def _att(self, shift: np.ndarray | None) -> float:
        rng = np.random.default_rng(7)
        n_units, n_pre, n_post = 13, 60, 20
        dates = pd.date_range("2024-01-01", periods=n_pre + n_post, freq="D")
        level = rng.uniform(300.0, 800.0, n_units)
        factor = np.cumsum(rng.normal(0.0, 3.0, n_pre + n_post))
        loading = rng.uniform(0.5, 1.5, n_units)
        y = (
            level[:, None]
            + loading[:, None] * factor
            + rng.normal(0, 2.0, (n_units, n_pre + n_post))
        )
        if shift is not None:
            y = y + shift[:, None]
        panel = pd.DataFrame(
            {
                "unit": np.repeat(
                    [f"u{i:02d}" for i in range(n_units)], n_pre + n_post
                ),
                "ds": np.tile(dates, n_units),
                "y": y.ravel(),
                "treated": np.repeat([1] * 3 + [0] * (n_units - 3), n_pre + n_post),
            }
        )
        study = StudyConfig(
            panel=panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=dates[n_pre],
        )
        model = SDIDModel(
            do_backdating=False,
            do_placebo_analysis=False,
            print_weights=False,
            verbose=False,
            inference=[],
        )
        return float(model.fit(study=study).result().att)

    def test_a_constant_per_unit_leaves_the_effect_unchanged(self) -> None:
        shift = np.random.default_rng(11).uniform(-50.0, 50.0, 13)
        base = self._att(None)
        self.assertAlmostEqual(self._att(shift), base, delta=1e-6 * max(1.0, abs(base)))


class TimeWeightMinNormTest(TestCase):
    """With more pre-periods than donors and post-period donor means that
    pre-period weights reproduce exactly, many time-weight vectors fit exactly.
    The time weights are the minimum-norm one among them, whichever solver
    found the first fit."""

    n_donors, n_pre, n_post = 4, 12, 3

    def setUp(self) -> None:
        rng = np.random.default_rng(5)
        x_pre = rng.normal(100.0, 5.0, (self.n_donors, self.n_pre))
        # Each post day is a convex combination of the pre days plus a constant.
        x_post = x_pre @ rng.dirichlet(np.ones(self.n_pre), self.n_post).T + 2.0
        donors = np.hstack([x_pre, x_post])
        treated = donors.mean(axis=0) + rng.normal(0.0, 1.0, self.n_pre + self.n_post)
        y = np.vstack([treated, donors])
        n_dates = self.n_pre + self.n_post
        dates = pd.date_range("2024-01-01", periods=n_dates, freq="D")
        self.study = StudyConfig(
            panel=pd.DataFrame(
                {
                    "unit": np.repeat(
                        [f"u{i}" for i in range(self.n_donors + 1)], n_dates
                    ),
                    "ds": np.tile(dates, self.n_donors + 1),
                    "y": y.ravel(),
                    "treated": np.repeat([1] + [0] * self.n_donors, n_dates),
                }
            ),
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=dates[self.n_pre],
        )
        self.x_pre, self.post_mean = x_pre, x_post.mean(axis=1)

    def _time_weights(self, optimization_library: str) -> np.ndarray:
        model = SDIDModel(
            optimization_library=optimization_library,
            do_backdating=False,
            do_placebo_analysis=False,
            verbose=False,
            inference=[],
        ).fit(study=self.study)
        return model.main_results[KEY_TIME_WEIGHTS].drop(INTERCEPT).to_numpy()

    def test_time_weights_are_the_minimum_norm_exact_fit(self) -> None:
        lam, intercept = cp.Variable(self.n_pre), cp.Variable()
        exact_fit: list[Any] = [
            intercept + self.x_pre @ lam == self.post_mean,
            cp.sum(lam) == 1,
            lam >= 0,
        ]
        cp.Problem(cp.Minimize(cp.sum_squares(lam)), exact_fit).solve(solver="CLARABEL")
        assert lam.value is not None
        np.testing.assert_allclose(
            self._time_weights("cvxpy"), np.asarray(lam.value), rtol=0, atol=1e-6
        )

    def test_time_weights_do_not_depend_on_the_solver(self) -> None:
        np.testing.assert_allclose(
            self._time_weights("scipy"), self._time_weights("cvxpy"), rtol=0, atol=1e-4
        )


class TestSDIDPlaceboSummaryFailureWarns(TestCase):
    """A placebo summary that raises is swallowed to an empty dict, with a
    warning even when the fit is quiet."""

    @_apply_sdid_patches
    def test_failed_placebo_summary_warns_when_quiet(self, *_mocks: Any) -> None:
        model = SDIDModel(
            verbose=False, do_backdating=False, do_placebo_analysis=False, inference=[]
        )
        model.fit(
            study=StudyConfig.from_legacy(
                df_treated=_make_panel(1, 20, 10, True, treatment_effect=1.0, seed=42),
                df_donor=_make_panel(6, 20, 10, False, seed=99),
                outcome_var="y",
                date_var="ds",
                unit_id_var="unit_id",
                # pyrefly: ignore [bad-argument-type]
                treatment_ds=pd.Timestamp("2024-01-11"),
                covariates=[],
            )
        )
        with (
            patch.object(
                PlaceboInference, "sweep", side_effect=ValueError("sweep failed")
            ),
            self.assertWarnsRegex(
                SCMToolsWarning,
                rf"^{_PACKAGE_TAG}: Placebo analysis failed \(ValueError: sweep failed\)",
            ),
        ):
            result = model._run_placebo_analysis(
                observed=model.main_results[KEY_OBSERVED],
                estimated_effects=model.main_results[KEY_ESTIMATED_EFFECTS],
                verbose=False,
            )
        self.assertEqual(result, {})


def _sdid_unit_objective(model: SDIDModel) -> float:
    """The unit-weight problem both backends solve, at the fitted weights: the
    sum of squared intercept-adjusted pre-period residuals plus `T * zeta**2`
    times the squared donor weights."""
    weights = model.main_results[KEY_UNIT_WEIGHTS].drop(INTERCEPT)
    pre = model.df_pre_period
    y = pre[model.treated_columns].mean(axis=1).to_numpy()
    X = pre[weights.index].to_numpy()
    residuals = y - X @ weights.to_numpy()
    residuals -= residuals.mean()
    penalty = len(pre) * float(model.main_results[KEY_UNIT_REG_PARAM]) ** 2
    return float(np.sum(residuals**2) + penalty * np.sum(weights.to_numpy() ** 2))


class SDIDScipyBackendTest(TestCase):
    """`optimization_library="scipy"` solves the cvxpy weight problem."""

    def test_scipy_matches_cvxpy_on_prop99(self) -> None:
        """The objective value and ATT agree tightly; the weights only loosely,
        since the objective is flat near its minimum."""
        df = load_abadie_et_al_2010()
        study = StudyConfig(
            panel=pd.DataFrame(
                {
                    "state": df["statename"].astype(str),
                    "year": pd.to_datetime(df["year"].astype(str), format="%Y"),
                    "cigsale": df["cigsale"].astype(float),
                    "treated": df["california"].astype(int),
                }
            ),
            outcome_var="cigsale",
            unit_id_var="state",
            date_var="year",
            treatment_var="treated",
            treatment_ds=cast(pd.Timestamp, pd.Timestamp("1989-01-01")),
        )
        fits = {
            library: SDIDModel(
                optimization_library=library,
                cv_for_regularization=False,
                do_backdating=False,
                do_placebo_analysis=False,
                inference=[],
                print_weights=False,
                verbose=False,
            ).fit(study=study)
            for library in ("scipy", "cvxpy")
        }
        objective = {k: _sdid_unit_objective(m) for k, m in fits.items()}
        att = {
            k: float(m.main_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].iloc[0])
            for k, m in fits.items()
        }
        self.assertAlmostEqual(objective["scipy"] / objective["cvxpy"], 1.0, delta=1e-4)
        self.assertAlmostEqual(att["scipy"], att["cvxpy"], delta=0.01)
        np.testing.assert_allclose(
            fits["scipy"].main_results[KEY_UNIT_WEIGHTS].drop(INTERCEPT).to_numpy(),
            fits["cvxpy"].main_results[KEY_UNIT_WEIGHTS].drop(INTERCEPT).to_numpy(),
            atol=1e-2,
        )
