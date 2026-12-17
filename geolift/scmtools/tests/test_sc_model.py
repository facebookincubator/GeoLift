# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import io
import json
import logging
import warnings
from collections.abc import Callable
from contextlib import redirect_stdout
from types import SimpleNamespace
from typing import Any, cast
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd
import plotly.graph_objects as go

from ..components import _solvers
from ..configs import StudyConfig
from ..datasets import load_abadie_et_al_2010
from ..exceptions import _PACKAGE_TAG, SCMToolsWarning
from ..inference.config import Bootstrap, Conformal, Jackknife, Permutation, Placebo
from ..inference.placebo import PlaceboInference
from ..methods import sc_model
from ..methods.asc_model import ASCModel
from ..methods.gsdid_model import GSDIDModel
from ..methods.regularized import RegularizedSCModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..utils import plots
from ..utils.constants import (
    AVERAGE_EFFECT,
    INTERCEPT,
    KEY_CIS_MAIN,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_PSEUDO_TREATMENT_DS,
    KEY_SUMMARY,
    KEY_UNIT_WEIGHTS,
    NORM_STD,
    RELATIVE_EFFECT,
    TREATED_COL,
)
from ..utils.data_prep import check_donor_quality
from ..utils.main import REPORT_LOGGER_NAME
from ..utils.plots import _right_legend_width


def _make_sc_panel(
    n_donors: int,
    n_periods: int,
    treatment_period: int,
    treatment_effect: float = 0.0,
    seed: int = 0,
    treated_noise: float = 0.0,
) -> tuple[pd.DataFrame, pd.DataFrame]:
    """Build a single treated unit and *n_donors* donor units for SC testing.

    The treated unit is a weighted average of the first two donors in the
    pre-period (to ensure good pre-treatment fit) with an additive
    *treatment_effect* in the post-period. `treated_noise` adds Gaussian noise
    of that SD to it, so its pre-period fit is not exact.

    Returns (df_treated, df_donor).
    """
    rng = np.random.RandomState(seed)
    dates = [
        pd.Timestamp("2024-01-01") + pd.Timedelta(days=t) for t in range(n_periods)
    ]

    donor_rows = []
    donor_series = {}
    for i in range(n_donors):
        unit_fe = rng.normal(0, 2)
        vals = [unit_fe + 0.5 * t + rng.normal(0, 0.05) for t in range(n_periods)]
        donor_series[i] = vals
        for t, d in enumerate(dates):
            donor_rows.append({"unit_id": f"D_{i}", "ds": d, "y": vals[t]})

    # Treated unit: weighted combination of donors 0 and 1 pre-period.
    treated_rows = []
    for t, d in enumerate(dates):
        y = 0.6 * donor_series[0][t] + 0.4 * donor_series[1][t]
        y += treated_noise * rng.normal()
        if t >= treatment_period:
            y += treatment_effect
        treated_rows.append({"unit_id": "T_0", "ds": d, "y": y})

    return pd.DataFrame(treated_rows), pd.DataFrame(donor_rows)


def _outlier_study(post_spike: float = 0.0, *, int_ids: bool = False) -> StudyConfig:
    """Ten smooth donors, a noisy donor `BAD`, and a treated unit tracking D_0
    and D_1. `post_spike` is added to D_5's post-period outcomes only.
    `int_ids` renames the units 1, 2, ... in their sorted order."""
    rng = np.random.RandomState(0)
    dates = pd.date_range("2024-01-01", periods=20)
    trend = 0.5 * np.arange(20)
    series = {
        f"D_{i}": 100.0 + 10.0 * i + trend + rng.normal(0, 0.5, 20) for i in range(10)
    }
    series["BAD"] = 150.0 + rng.normal(0, 30.0, 20)
    series["T"] = 0.6 * series["D_0"] + 0.4 * series["D_1"]
    series["D_5"] = series["D_5"] + post_spike * (dates >= dates[12])
    panel = (
        pd.DataFrame(series, index=dates)
        .rename_axis("ds")
        .reset_index()
        .melt(id_vars="ds", var_name="unit_id", value_name="y")
    )
    panel["treated"] = (panel["unit_id"] == "T").astype(int)
    if int_ids:
        ids = {u: i for i, u in enumerate(sorted(panel["unit_id"].unique()), 1)}
        panel["unit_id"] = panel["unit_id"].map(ids)
    return StudyConfig(
        panel=panel,
        outcome_var="y",
        unit_id_var="unit_id",
        date_var="ds",
        treatment_var="treated",
        treatment_ds=dates[12],
    )


_SC_PATCHES = [
    patch.object(logging.getLogger(REPORT_LOGGER_NAME), "disabled", True),
]


def _apply_sc_patches(func: Callable) -> Callable:
    """Stack the standard SCModel mocks onto *func*."""
    for p in reversed(_SC_PATCHES):
        func = p(func)
    return func


class TestDonorLongForPlot(TestCase):
    """The weighted-donor-trends plot defaults `df_donor` from the
    stored long frame via `_donor_long_for_plot()`, which must return the RAW
    donor outcomes with original (un-prefixed) unit ids: verified empirically
    here rather than trusting the prep contract."""

    @_apply_sc_patches
    def test_reconstructed_donor_panel_is_raw_with_original_ids(self, *_mocks) -> None:
        df_treated, df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
        )
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
        ).fit(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-11"),
        )
        recon = model._donor_long_for_plot()
        # Original donor ids (the `x_` prefix is stripped, matching how
        # `get_unit_weights` un-prefixes, so the plot merge lines up).
        self.assertEqual(set(recon.columns), {"ds", "unit_id", "y"})
        self.assertEqual(set(recon["unit_id"]), {f"D_{i}" for i in range(6)})
        # RAW outcome: reconstructed values equal the input donor values exactly
        # (the long frame keeps raw scale, unlike the scaled wide matrices).
        merged = recon.merge(
            df_donor, on=["unit_id", "ds"], suffixes=("_recon", "_raw")
        )
        self.assertEqual(len(merged), len(df_donor))
        pd.testing.assert_series_equal(
            merged["y_recon"], merged["y_raw"], check_names=False
        )


class TestSCModelFitFromStudy(TestCase):
    """`fit(study=...)` must reproduce the legacy `fit()` exactly."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated, self.df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
        )

    def _make_model(self) -> SCModel:
        return SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
        )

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

    @_apply_sc_patches
    def test_study_path_matches_legacy(self, *_mocks) -> None:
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
        pd.testing.assert_series_equal(
            from_study.main_results[KEY_UNIT_WEIGHTS],
            legacy.main_results[KEY_UNIT_WEIGHTS],
        )

    @_apply_sc_patches
    def test_study_and_legacy_args_are_mutually_exclusive(self, *_mocks) -> None:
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

    @_apply_sc_patches
    def test_incomplete_legacy_args_raise(self, *_mocks) -> None:
        """Omitting required legacy args without `study=` is rejected."""
        with self.assertRaisesRegex(ValueError, "Legacy fit requires"):
            self._make_model().fit(df_treated=self.df_treated)


class TestSCModelFit(TestCase):
    """Basic fit tests for SCModel."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated, self.df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
        )

    @_apply_sc_patches
    def test_fit_returns_self(self, *_mocks) -> None:
        """fit() should return the model instance."""
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
        )
        result = model.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )
        self.assertIs(result, model)

    @_apply_sc_patches
    def test_main_results_structure(self, *_mocks) -> None:
        """Main results should contain estimated_effects, observed, predicted, and weights."""
        model = SCModel(
            method="mspe",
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
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )
        for key in [
            KEY_ESTIMATED_EFFECTS,
            KEY_OBSERVED,
            KEY_PREDICTED,
            KEY_UNIT_WEIGHTS,
        ]:
            self.assertIn(key, model.main_results, f"Missing key: {key}")

        effects = model.main_results[KEY_ESTIMATED_EFFECTS]
        self.assertIn(AVERAGE_EFFECT, effects.index)
        self.assertIn(RELATIVE_EFFECT, effects.index)

    @_apply_sc_patches
    def test_wide_matrix_properties_populated_after_fit(self, *_mocks) -> None:
        """All three wide-format frames consumed by the inference classes
        (`df_all_periods`, `df_pre_period`, `df_all_periods_long`) must be
        accessible (no AttributeError) after a vanilla SCModel fit. With
        `remove_outliers=True`, the long-format frame must drop
        the outlier donor rows so it stays consistent with the wide-format
        frames' columns."""
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=True,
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
        # Properties resolve without raising.
        self.assertIsInstance(model.df_all_periods, pd.DataFrame)
        self.assertIsInstance(model.df_pre_period, pd.DataFrame)
        self.assertIsInstance(model.df_all_periods_long, pd.DataFrame)
        # Long-format frame's donor units match the wide-format columns
        # (outliers removed from both, if any).
        donor_cols = [c for c in model.df_all_periods.columns if c.startswith("x_")]
        long_units = set(model.df_all_periods_long["unit_id"].unique())
        for col in donor_cols:
            self.assertIn(col, long_units)
        for outlier in model.outliers or []:
            self.assertNotIn(f"x_{outlier}", long_units)

    @_apply_sc_patches
    def test_treatment_effect_detected(self, *_mocks) -> None:
        """With a clean DGP the SC estimate should be close to the true effect."""
        model = SCModel(
            method="mspe",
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
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )
        effects = model.main_results[KEY_ESTIMATED_EFFECTS]
        estimate = effects.loc[AVERAGE_EFFECT].values[0]
        # The true effect is 3.0; with low noise we expect the estimate within 1.5.
        self.assertAlmostEqual(estimate, 3.0, delta=1.5)

    @_apply_sc_patches
    def test_no_treatment_effect_is_small(self, *_mocks) -> None:
        """When there is no treatment effect the estimate should be near zero."""
        df_treated, df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=0.0,
            seed=42,
        )
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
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
        effects = model.main_results[KEY_ESTIMATED_EFFECTS]
        estimate = effects.loc[AVERAGE_EFFECT].values[0]
        self.assertAlmostEqual(estimate, 0.0, delta=0.5)


class TestOutlierRemoval(TestCase):
    """`remove_outliers` is opt-in and scores donors on pre-period fit only."""

    @staticmethod
    def _fit(post_spike: float = 0.0, remove_outliers: bool = True) -> SCModel:
        return SCModel(
            remove_outliers=remove_outliers,
            do_backdating=False,
            do_placebo_analysis=False,
            inference=[],
            verbose=False,
        ).fit(study=_outlier_study(post_spike))

    @_apply_sc_patches
    def test_default_fit_keeps_the_outlier_donor(self, *_mocks) -> None:
        for model_class in (SCModel, RegularizedSCModel):
            with self.subTest(model_class.__name__):
                model = model_class(
                    do_backdating=False,
                    do_placebo_analysis=False,
                    inference=[],
                    verbose=False,
                ).fit(study=_outlier_study(0.0))
                self.assertEqual(model.result().provenance["dropped_donors"], [])
                self.assertEqual(model.n_donors, 11)

    @_apply_sc_patches
    def test_dropped_donors_ignore_post_period_outcomes(self, *_mocks) -> None:
        dropped = self._fit().outliers
        self.assertEqual(self._fit(post_spike=500.0).outliers, dropped)
        self.assertEqual(dropped, ["BAD"])

    @_apply_sc_patches
    def test_dropped_donors_are_serialized(self, *_mocks) -> None:
        removed = json.loads(self._fit().result().to_json(), parse_constant=self.fail)
        kept = json.loads(
            self._fit(remove_outliers=False).result().to_json(),
            parse_constant=self.fail,
        )
        self.assertEqual(removed["provenance"]["dropped_donors"], ["BAD"])
        self.assertEqual(removed["headline"]["n_donors"], 10)
        self.assertEqual(kept["provenance"]["dropped_donors"], [])

    @_apply_sc_patches
    def test_integer_unit_ids_drop_the_same_donors(self, *_mocks) -> None:
        by_str, by_int = (
            SCModel(
                remove_outliers=True,
                do_backdating=True,
                do_placebo_analysis=False,
                inference=[],
                verbose=False,
            ).fit(study=_outlier_study(int_ids=int_ids))
            for int_ids in (False, True)
        )
        self.assertEqual(by_int.n_donors, 10)
        # `BAD` sorts first, so it is unit 1.
        self.assertEqual(by_int.result().provenance["dropped_donors"], [1])
        np.testing.assert_allclose(
            by_int.result().backdating.to_numpy(dtype=float),
            by_str.result().backdating.to_numpy(dtype=float),
        )

    @_apply_sc_patches
    def test_refit_without_outlier_removal_keeps_every_donor(self, *_mocks) -> None:
        model = self._fit()
        self.assertEqual(model.outliers, ["BAD"])
        model.remove_outliers = False
        model.fit(study=_outlier_study())
        self.assertEqual(model.result().provenance["dropped_donors"], [])


class RefitStateTest(TestCase):
    """A refit with backdating turned off keeps no backdating from the last fit."""

    @_apply_sc_patches
    def test_refit_without_backdating_has_none(self, *_mocks) -> None:
        # Every non-staggered model resets in the shared `fit`.
        study = _outlier_study()
        model = SCModel(do_backdating=True, verbose=False).fit(study=study)
        self.assertFalse(model.result().backdating.empty)
        model.do_backdating = False
        self.assertTrue(model.fit(study=study).result().backdating.empty)


class MethodCVBackdatingTest(TestCase):
    """`SCModel(method=None)` picks a method by backdating each one."""

    @staticmethod
    def _model() -> SCModel:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", FutureWarning)
            return SCModel(
                method=None,
                do_backdating=False,
                do_placebo_analysis=False,
                inference=[],
                verbose=False,
            )

    @_apply_sc_patches
    def test_a_method_whose_backdating_fails_is_skipped(self, *_mocks) -> None:
        backdate = SCModel._run_backdating

        def failing_for_mspe(model: SCModel, *args: Any, **kwargs: Any) -> dict:
            return {} if model.method == "mspe" else backdate(model, *args, **kwargs)

        with patch.object(SCModel, "_run_backdating", failing_for_mspe):
            model = self._model().fit(study=_outlier_study())
        self.assertIn(model.method, ("lasso", "elastic_net"))

    @_apply_sc_patches
    def test_no_method_with_backdating_raises(self, *_mocks) -> None:
        with (
            patch.object(SCModel, "_run_backdating", return_value={}),
            self.assertRaisesRegex(ValueError, "backdating failed for every method"),
        ):
            self._model().fit(study=_outlier_study())


class ExactPreFitWarningTest(TestCase):
    """The main fit warns when it matches the treated pre-period exactly."""

    @staticmethod
    def _messages(treated_noise: float) -> list[str]:
        df_treated, df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
            treated_noise=treated_noise,
        )
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            SCModel(
                verbose=False,
                do_backdating=False,
                do_placebo_analysis=False,
                inference=[],
            ).fit(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="y",
                covariates=[],
                date_var="ds",
                unit_id_var="unit_id",
                treatment_ds=cast(pd.Timestamp, pd.Timestamp("2024-01-11")),
            )
        return [str(w.message) for w in caught]

    def test_exact_pre_fit_warns(self) -> None:
        self.assertIn(
            "The pre-period fit is exact (6 donors, 10 pre-periods)",
            " ".join(self._messages(treated_noise=0.0)),
        )

    def test_inexact_pre_fit_does_not_warn(self) -> None:
        self.assertNotIn(
            "pre-period fit is exact", " ".join(self._messages(treated_noise=0.5))
        )


class TestDonorQualityCheck(TestCase):
    """`check_donor_quality` warns on every fit of every SC- and SDID-family
    model, and prints its block only when the fit is verbose."""

    @staticmethod
    def _study_with_far_donor() -> StudyConfig:
        df_treated, df_donor = _make_sc_panel(
            n_donors=6, n_periods=12, treatment_period=8, seed=0
        )
        far = df_donor[df_donor["unit_id"] == "D_0"].assign(unit_id="D_far")
        far["y"] += 5000.0
        panel = pd.concat([df_treated, df_donor, far], ignore_index=True)
        panel["y"] += 100.0
        panel["treated"] = (panel["unit_id"] == "T_0").astype(int)
        return StudyConfig(
            panel=panel,
            outcome_var="y",
            unit_id_var="unit_id",
            date_var="ds",
            treatment_var="treated",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-09"),
        )

    @staticmethod
    def _models(verbose: bool) -> tuple[SCModel | SDIDModel, ...]:
        return (
            SCModel(verbose=verbose, inference=[]),
            ASCModel(verbose=verbose, inference=[]),
            RegularizedSCModel(verbose=verbose, inference=[]),
            SDIDModel(verbose=verbose, inference=[]),
            GSDIDModel(verbose=verbose, inference=[]),
        )

    def test_quiet_fits_warn_about_a_far_donor_at_the_fit_call(self) -> None:
        study = self._study_with_far_donor()
        for model in self._models(verbose=False):
            with self.subTest(model=type(model).__name__):
                buf = io.StringIO()
                with (
                    redirect_stdout(buf),
                    self.assertWarnsRegex(
                        SCMToolsWarning, r"1 of 7 donors average more than 20x"
                    ) as cm,
                ):
                    model.fit(study=study)
                self.assertEqual(cm.filename, __file__)
                self.assertNotIn("WARNING", buf.getvalue())

    def test_verbose_fits_also_print_the_donor_block(self) -> None:
        study = self._study_with_far_donor()
        for model in self._models(verbose=True):
            with self.subTest(model=type(model).__name__):
                buf = io.StringIO()
                with redirect_stdout(buf), warnings.catch_warnings():
                    warnings.simplefilter("ignore", SCMToolsWarning)
                    model.fit(study=study)
                self.assertIn("donor unit(s) with average", buf.getvalue())

    def test_non_positive_baseline_is_silent(self) -> None:
        """Without the positive-baseline guard this warns: below zero, every
        donor counts as more than 20x the treated average."""
        df_treated, df_donor = _make_sc_panel(
            n_donors=6, n_periods=12, treatment_period=8, seed=0
        )
        buf = io.StringIO()
        with redirect_stdout(buf), warnings.catch_warnings():
            warnings.simplefilter("error", SCMToolsWarning)
            check_donor_quality(
                df_treated=df_treated.assign(y=df_treated["y"] - 1000.0),
                df_donor=df_donor.assign(y=df_donor["y"] - 1000.0),
                outcome_var="y",
                date_var="ds",
                unit_id_var="unit_id",
                # pyrefly: ignore [bad-argument-type]
                treatment_ds=pd.Timestamp("2024-01-09"),
            )
        self.assertEqual(buf.getvalue(), "")


class TestSCModelRelativeEffect(TestCase):
    """Verify the relative effect formula uses observed post-mean as denominator."""

    @_apply_sc_patches
    def test_relative_effect_formula(self, *_mocks) -> None:
        """Relative effect should equal (observed - predicted) / |observed|."""
        df_treated, df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
        )
        treatment_ds = pd.Timestamp("2024-01-11")
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
        )
        model.fit(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=treatment_ds,
        )
        effects = model.main_results[KEY_ESTIMATED_EFFECTS]
        predicted = model.main_results[KEY_PREDICTED]
        avg_predicted = predicted[predicted.index >= treatment_ds].mean().values

        # SC relative effect = average_effect / relative_effect_denom(avg_predicted)
        # (positive baseline -> identity; non-positive -> NaN).
        abs_effect = effects.loc[AVERAGE_EFFECT].values
        rel_effect = effects.loc[RELATIVE_EFFECT].values
        denom = np.where(avg_predicted > 0, avg_predicted, np.nan)
        expected_rel = abs_effect / denom
        np.testing.assert_array_almost_equal(rel_effect, expected_rel, decimal=8)


class TestSCModelBackdating(TestCase):
    """Tests for backdating analysis."""

    @_apply_sc_patches
    def test_backdating_results_populated(self, *_mocks) -> None:
        """When do_backdating=True, backdating_results should be populated."""
        df_treated, df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
        )
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=True,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
        )
        model.fit(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-11"),
        )
        self.assertTrue(bool(model.backdating_results))
        self.assertIn(KEY_ESTIMATED_EFFECTS, model.backdating_results)
        self.assertIn(KEY_PSEUDO_TREATMENT_DS, model.backdating_results)

    @_apply_sc_patches
    def test_no_backdating_when_disabled(self, *_mocks) -> None:
        """When do_backdating=False, backdating_results should be empty."""
        df_treated, df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
        )
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
        )
        model.fit(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-11"),
        )
        self.assertFalse(bool(model.backdating_results))


class TestSCModelValidation(TestCase):
    """Tests for input validation."""

    @_apply_sc_patches
    def test_no_treatment_ds_raises(self, *_mocks) -> None:
        """Omitting both treatment_ds and treatment_ds_var should raise."""
        df_treated, df_donor = _make_sc_panel(
            n_donors=4, n_periods=10, treatment_period=5
        )
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            remove_outliers=False,
        )
        with self.assertRaises(ValueError):
            model.fit(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="y",
                covariates=[],
                date_var="ds",
                unit_id_var="unit_id",
            )

    @_apply_sc_patches
    def test_invalid_method_raises(self, *_mocks) -> None:
        """An invalid method name should raise ValueError during fit."""
        df_treated, df_donor = _make_sc_panel(
            n_donors=4, n_periods=10, treatment_period=5
        )
        model = SCModel(
            method="invalid_method",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            remove_outliers=False,
        )
        with self.assertRaises(ValueError):
            model.fit(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="y",
                covariates=[],
                date_var="ds",
                unit_id_var="unit_id",
                # pyrefly: ignore [bad-argument-type]
                treatment_ds=pd.Timestamp("2024-01-06"),
            )

    @_apply_sc_patches
    def test_multiple_treated_units_raises(self, *_mocks) -> None:
        """SCModel only accepts one treated unit and says how to aggregate."""
        df_treated, df_donor = _make_sc_panel(
            n_donors=4, n_periods=10, treatment_period=5
        )
        # Add a second treated unit.
        extra = df_treated.copy()
        extra["unit_id"] = "T_1"
        df_treated = pd.concat([df_treated, extra], ignore_index=True)

        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            remove_outliers=False,
        )
        with self.assertRaisesRegex(
            ValueError, r'got 2\); set StudyConfig\(aggregation_method="mean"\)'
        ):
            model.fit(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="y",
                covariates=[],
                date_var="ds",
                unit_id_var="unit_id",
                # pyrefly: ignore [bad-argument-type]
                treatment_ds=pd.Timestamp("2024-01-06"),
            )


class TestSCModelMethods(TestCase):
    """Test different SC methods produce results."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated, self.df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
        )

    @_apply_sc_patches
    def test_lasso_method(self, *_mocks) -> None:
        """Fitting with method='lasso' should succeed."""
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
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )
        self.assertIn(KEY_ESTIMATED_EFFECTS, model.main_results)

    @_apply_sc_patches
    def test_elastic_net_method(self, *_mocks) -> None:
        """Fitting with method='elastic_net' should succeed."""
        model = SCModel(
            method="elastic_net",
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
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )
        self.assertIn(KEY_ESTIMATED_EFFECTS, model.main_results)


class TestSCModelCollateResults(TestCase):
    """Tests for collate_results."""

    @_apply_sc_patches
    def test_collate_without_label(self, *_mocks) -> None:
        """collate_results without a treated_label should include standard columns."""
        df_treated, df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
        )
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
        )
        model.fit(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-11"),
        )
        collated = model.collate_results()
        self.assertIn("No of Donors", collated.columns)
        self.assertIn("Effect", collated.columns)

    @_apply_sc_patches
    def test_collate_with_label(self, *_mocks) -> None:
        """collate_results with a treated_label should include the label column."""
        df_treated, df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
        )
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
        )
        model.fit(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-11"),
        )
        collated = model.collate_results(treated_label="test_unit")
        self.assertIn("Treated Unit", collated.columns)
        self.assertEqual(collated["Treated Unit"].iloc[0], "test_unit")


class TestSCModelSnapshotEquivalence(TestCase):
    """Near-exact equivalence against fixed fixtures. Guards against silent
    numerical drift in the `MSPEWeightEstimator.fit(...)` /
    `CounterfactualBuilder.build(...)` composition.

    The `TestSCModelFit` assertions are loose (`delta=1.5` on a
    true-effect-of-3 DGP) and would not catch a silent default mismatch
    (e.g. accidentally instantiating `MSPEWeightEstimator()` without
    forwarding `optimization_library`, which would flip the actual solver
    from "scipy" to "cvxpy" and shift numerical output).

    Tolerance: `rtol=1e-6, atol=1e-6` for series; `delta=1e-6` for scalars.
    Loose enough to tolerate CPU/BLAS differences across CI hosts (CLARABEL
    is deterministic under multiprocessing spawn on the same machine but not
    necessarily bit-identical across architectures), still tight enough to
    catch every category of silent default mismatch we're guarding against
    (a wrong default shifts output by orders of magnitude more than 1e-6).

    The fixtures use the same DGP as `TestSCModelFit`."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated, self.df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
        )

    @_apply_sc_patches
    def test_main_results_match_pre_rewire_snapshot(self, *_mocks) -> None:
        # The fixtures were captured under the scipy SLSQP solver, so this test
        # pins `optimization_library="scipy"` explicitly. The default "cvxpy" path
        # is pinned by the `sc_abadie_et_al_2010` golden snapshot.
        model = SCModel(
            method="mspe",
            optimization_library="scipy",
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
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )

        expected_weights = pd.Series(
            [
                0.0008463220956291373,
                0.5999425685756843,
                0.4000574314243157,
                0.0,
                0.0,
                0.0,
                0.0,
            ],
            index=["Intercept", "x_D_0", "x_D_1", "x_D_2", "x_D_3", "x_D_4", "x_D_5"],
        )
        pd.testing.assert_series_equal(
            model.main_results[KEY_UNIT_WEIGHTS],
            expected_weights,
            rtol=1e-6,
            atol=1e-6,
            check_names=False,
        )

        effects = model.main_results[KEY_ESTIMATED_EFFECTS]
        self.assertAlmostEqual(
            float(effects.loc[AVERAGE_EFFECT].values[0]),
            2.999997626954128,
            delta=1e-6,
        )
        self.assertAlmostEqual(
            float(effects.loc[RELATIVE_EFFECT].values[0]),
            0.3926378720733134,
            delta=1e-6,
        )

        predicted = model.main_results[KEY_PREDICTED]
        self.assertAlmostEqual(
            float(predicted.iloc[0, 0]), 0.4126408141286751, delta=1e-6
        )
        self.assertAlmostEqual(
            float(predicted.iloc[10, 0]), 5.401197049638261, delta=1e-6
        )
        self.assertAlmostEqual(
            float(predicted.iloc[-1, 0]), 9.962830700195068, delta=1e-6
        )

    def _assert_finite_main_results(self, model: SCModel) -> None:
        """Shared assertion for the lasso / elastic_net / outlier-removal
        finite-shape checks. Failure messages call out which array went NaN."""
        for key in (KEY_UNIT_WEIGHTS, KEY_ESTIMATED_EFFECTS, KEY_PREDICTED):
            self.assertIn(key, model.main_results)
        for key in (KEY_UNIT_WEIGHTS, KEY_PREDICTED):
            arr = model.main_results[key].to_numpy()
            self.assertFalse(
                np.isnan(arr).any(),
                msg=f"main_results[{key!r}] contains NaN: {arr!r}",
            )
            self.assertTrue(
                np.isfinite(arr).all(),
                msg=f"main_results[{key!r}] contains non-finite values: {arr!r}",
            )

    @_apply_sc_patches
    def test_lasso_path_produces_finite_results(self, *_mocks) -> None:
        """`method="lasso"` routes through `MSPEWeightEstimator`'s Lasso
        solver. Finite-shape only (sklearn KFold + alpha grid is brittle to
        pin numerically across versions)."""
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
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )
        self._assert_finite_main_results(model)

    @_apply_sc_patches
    def test_elastic_net_path_produces_finite_results(self, *_mocks) -> None:
        """Parallel to the lasso check: exercises the elastic-net CV path."""
        model = SCModel(
            method="elastic_net",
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
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )
        self._assert_finite_main_results(model)

    @_apply_sc_patches
    def test_outlier_removal_path_produces_finite_results(self, *_mocks) -> None:
        """`remove_outliers=True` runs `_find_outliers` + main fit; covers the
        pre-fit placebo pass through the weight-estimator path."""
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=True,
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
        self.assertIsNotNone(model.outliers)
        self._assert_finite_main_results(model)


class TestSCModelImposeNull(TestCase):
    """`_impose_null` and `_refit_main` are the SCMBase hooks
    consumed by test-inversion CI construction
    (`PlaceboInference.confidence_interval_att`). The primitive search
    helpers live in `_test_inversion.py` and are covered by
    `test_inference_test_inversion.py`; this class covers the SCModel
    impls of the abstract hooks themselves (rescaling, restore-on-exit,
    NaN guard, g=0 round-trip)."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated, self.df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
        )

    def _fit(self, normalize_data: bool = True) -> SCModel:
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
            normalize_data=normalize_data,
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

    @_apply_sc_patches
    def test_context_restores_df_all_periods_on_normal_exit(self, *_mocks) -> None:
        """After the `with` block returns normally, `df_all_periods` must be
        byte-identical to its pre-context state: the post-period treated
        column was shifted in-context and must be reverted."""
        model = self._fit()
        before = model.df_all_periods.copy()
        with model._impose_null(tau0=1.5):
            pass
        pd.testing.assert_frame_equal(model.df_all_periods, before)

    @_apply_sc_patches
    def test_context_restores_df_all_periods_on_exception(self, *_mocks) -> None:
        """If the `with` block raises, the `finally` branch must still restore
        `df_all_periods`. Otherwise a transient refit failure would leave the
        fitted model in a corrupt state visible to subsequent inference calls."""
        model = self._fit()
        before = model.df_all_periods.copy()
        with self.assertRaises(RuntimeError):
            with model._impose_null(tau0=1.5):
                raise RuntimeError("simulated refit failure")
        pd.testing.assert_frame_equal(model.df_all_periods, before)

    @_apply_sc_patches
    def test_context_rejects_non_finite_tau0(self, *_mocks) -> None:
        """NaN / inf shifts propagate silently into the panel and produce NaN
        weights downstream. The context manager must reject them at the
        boundary, not let them rot the fit."""
        model = self._fit()
        for bad_tau0 in (float("nan"), float("inf"), -float("inf")):
            with self.assertRaises(ValueError):
                with model._impose_null(tau0=bad_tau0):
                    pass

    @_apply_sc_patches
    def test_refit_main_under_zero_shift_recovers_main_fit(self, *_mocks) -> None:
        """`tau0=0` shifts nothing, so `_refit_main` inside `_impose_null(0)`
        must reproduce the main-fit ATT within solver tolerance. Sanity check
        on the rescaling logic: a `tau0=0` round-trip that doesn't match means
        the wrong scaling factor is being applied."""
        model = self._fit()
        main_att = float(
            model.main_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].iloc[0]
        )
        with model._impose_null(tau0=0.0):
            refit = model._refit_main()
        refit_att = float(refit[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].iloc[0])
        self.assertAlmostEqual(main_att, refit_att, delta=1e-6)

    @_apply_sc_patches
    def test_refit_main_under_zero_shift_recovers_main_fit_no_normalize(
        self, *_mocks
    ) -> None:
        """Same `tau0=0` round-trip with `normalize_data=False`. `_normalize_panel`
        populates `NORM_STD = 10^scaling_factor` in both branches, so the
        rescale path must divide by `NORM_STD` unconditionally; an
        `if self.normalize_data` conditional would produce a wrong-scale refit
        ATT here."""
        model = self._fit(normalize_data=False)
        main_att = float(
            model.main_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].iloc[0]
        )
        with model._impose_null(tau0=0.0):
            refit = model._refit_main()
        refit_att = float(refit[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].iloc[0])
        self.assertAlmostEqual(main_att, refit_att, delta=1e-6)


class TestSCInferenceSelection(TestCase):
    """`inference=` and the legacy boolean selectors choose the
    headline-CI engine; `do_placebo_analysis` drives the placebo *sensitivity*
    role only (SC is always single-treated, so sensitivity is gated only on the
    flag)."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated, self.df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
            treated_noise=0.05,
        )

    def _fit(self, **kwargs: Any) -> SCModel:
        model = SCModel(
            verbose=False, do_backdating=False, remove_outliers=False, **kwargs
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

    @_apply_sc_patches
    def test_default_headline_is_placebo(self, *_mocks: Any) -> None:
        """Default (no `inference=`, no booleans): placebo clt is the headline,
        and placebo also serves sensitivity (summary kept, CI frames dropped from
        `placebo_results`)."""
        model = self._fit(do_placebo_analysis=True)
        self.assertFalse(model.cis_for_main_effects.empty)
        self.assertEqual(
            list(model.cis_for_main_effects.index),
            [AVERAGE_EFFECT, RELATIVE_EFFECT],
        )
        comp = model.inference_comparison
        self.assertEqual(set(comp["method"]), {"placebo"})
        self.assertEqual(set(comp["ci_method"]), {"clt"})
        self.assertIn(KEY_SUMMARY, model.placebo_results)
        self.assertNotIn(KEY_CIS_MAIN, model.placebo_results)

    @_apply_sc_patches
    def test_permutation_boolean_adds_to_comparison_keeps_placebo_headline(
        self, *_mocks: Any
    ) -> None:
        """`do_permutation_test=True` ADDS permutation to the comparison but keeps
        placebo (SC's preferred) as the headline; placebo also serves the
        sensitivity role (summary kept)."""
        model = self._fit(do_placebo_analysis=True, do_permutation_test=True)
        comp = model.inference_comparison
        # Headline is placebo (SC's shape default), resolved to clt.
        self.assertEqual(comp.iloc[0]["method"], "placebo")
        self.assertEqual(comp.iloc[0]["ci_method"], "clt")
        # Permutation still runs and appears in the side-by-side comparison.
        self.assertTrue(any(m.startswith("permutation") for m in comp["method"]))
        self.assertIn(KEY_SUMMARY, model.placebo_results)
        self.assertNotIn(KEY_CIS_MAIN, model.placebo_results)

    @_apply_sc_patches
    def test_explicit_inference_wins_over_boolean(self, *_mocks: Any) -> None:
        """An explicit `inference=` list wins; the legacy booleans are ignored."""
        model = self._fit(
            do_permutation_test=True, inference=[Placebo(ci_method="clt")]
        )
        comp = model.inference_comparison
        self.assertEqual(set(comp["method"]), {"placebo"})
        self.assertEqual(set(comp["ci_method"]), {"clt"})

    @_apply_sc_patches
    def test_empty_inference_runs_no_engine(self, *_mocks: Any) -> None:
        """`inference=[]` is explicit 'no inference': empty headline + comparison,
        nothing run (with sensitivity also off)."""
        model = self._fit(do_placebo_analysis=False, inference=[])
        self.assertTrue(model.cis_for_main_effects.empty)
        self.assertTrue(model.inference_comparison.empty)
        self.assertFalse(model.placebo_results)

    @_apply_sc_patches
    def test_unsupported_spec_dropped_with_warning(self, *_mocks: Any) -> None:
        """The SDID cluster bootstrap is invalid for single-treated SC; it is
        dropped with a warning and the fit falls back to the placebo default
        (conformal / jackknife are valid via the engines)."""
        with self.assertWarns(SCMToolsWarning):
            model = self._fit(inference=[Bootstrap()])
        self.assertEqual(set(model.inference_comparison["method"]), {"placebo"})


_COMPARISON_COLUMNS = [
    "method",
    "effect",
    "estimate",
    "ci_lower",
    "ci_upper",
    "se",
    "p_value",
    "ci_method",
    "ci_tails",
]


class TestSCInferenceComparison(TestCase):
    """`inference_comparison` is a long-form (method x effect)
    side-by-side over the selected engines, stable-shaped from one to many."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated, self.df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
            treated_noise=0.05,
        )

    def _fit(self, **kwargs: Any) -> SCModel:
        model = SCModel(
            verbose=False, do_backdating=False, remove_outliers=False, **kwargs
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

    @_apply_sc_patches
    def test_single_method_shape(self, *_mocks: Any) -> None:
        comp = self._fit(do_placebo_analysis=True).inference_comparison
        self.assertEqual(list(comp.columns), _COMPARISON_COLUMNS)
        self.assertEqual(set(comp["method"]), {"placebo"})
        # SC default placebo resolves to clt.
        self.assertEqual(set(comp["ci_method"]), {"clt"})
        # One row per effect (Average + Relative).
        self.assertEqual(len(comp), 2)

    @_apply_sc_patches
    def test_multi_method_stacks_all_selected(self, *_mocks: Any) -> None:
        """Repeated engine type with distinct CI-method variants -> distinct
        labeled rows (the same-engine multi-variant case)."""
        model = self._fit(
            inference=[Permutation(ci_method="clt"), Permutation(ci_method="quantile")],
            do_placebo_analysis=False,
        )
        comp = model.inference_comparison
        self.assertEqual(set(comp["method"]), {"permutation", "permutation[quantile]"})
        self.assertEqual(len(comp), 4)  # 2 variants x 2 effects
        # Headline stays the first selected spec (permutation clt).
        head = comp[comp["method"] == "permutation"]
        self.assertEqual(set(head["ci_method"]), {"clt"})
        self.assertFalse(model.cis_for_main_effects.empty)

    @_apply_sc_patches
    def test_ci_method_label_suffix(self, *_mocks: Any) -> None:
        comp = self._fit(
            inference=[Placebo(ci_method="inversion")], do_placebo_analysis=False
        ).inference_comparison
        self.assertEqual(set(comp["method"]), {"placebo[inversion]"})
        self.assertEqual(set(comp["ci_method"]), {"inversion"})

    @_apply_sc_patches
    def test_empty_when_no_inference(self, *_mocks: Any) -> None:
        comp = self._fit(do_placebo_analysis=False, inference=[]).inference_comparison
        self.assertTrue(comp.empty)
        self.assertEqual(list(comp.columns), _COMPARISON_COLUMNS)


class TestSCResult(TestCase):
    """`SCModel.result()` returns the typed `FitResult` handle,
    wrapping the headline ATT inference without changing `fit()` (still -> self)."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated, self.df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
            treated_noise=0.05,
        )

    def _fit(self, **kwargs: Any) -> SCModel:
        model = SCModel(
            verbose=False, do_backdating=False, remove_outliers=False, **kwargs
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

    @_apply_sc_patches
    def test_result_wraps_headline(self, *_mocks: Any) -> None:
        model = self._fit(do_placebo_analysis=True)
        r = model.result()
        effects = model.main_results[KEY_ESTIMATED_EFFECTS]
        self.assertAlmostEqual(r.att, float(effects.loc[AVERAGE_EFFECT].iloc[0]))
        self.assertAlmostEqual(
            r.relative_att, float(effects.loc[RELATIVE_EFFECT].iloc[0])
        )
        # SC default = placebo clt.
        self.assertEqual(r.method, "placebo")
        self.assertEqual(r.ci_method, "clt")
        self.assertEqual(r.n_treated_units, 1)
        # clt carries an SE and a Wald p-value (derived from it).
        self.assertIsNotNone(r.se)
        self.assertIsNotNone(r.p_value)
        assert r.p_value is not None  # narrow Optional for pyre
        self.assertGreaterEqual(r.p_value, 0.0)  # clt Wald p can underflow to 0
        self.assertLessEqual(r.p_value, 1.0)
        self.assertTrue(r.cis.equals(model.cis_for_main_effects))
        self.assertTrue(r.comparison.equals(model.inference_comparison))
        self.assertIsInstance(r.summary(), str)

    @_apply_sc_patches
    def test_relative_ci_se_scale_matched(self, *_mocks: Any) -> None:
        # The relative CI/SE accessors must read the RELATIVE_EFFECT row that
        # the inference path rescales from the average row by a single
        # denominator, so each relative/average ratio recovers the same factor.
        r = self._fit(do_placebo_analysis=True).result()
        self.assertEqual(r.relative_ci, (r.relative_lower_ci, r.relative_upper_ci))
        lo, up = r.lower_ci, r.upper_ci
        rel_se, se = r.relative_se, r.se
        assert rel_se is not None and se is not None  # narrow Optional for pyre
        # Guard the denominators before dividing so a degenerate fit fails the
        # assertion cleanly instead of raising ZeroDivisionError mid-expression.
        self.assertTrue(np.isfinite(lo) and lo != 0.0)
        self.assertTrue(np.isfinite(up) and up != 0.0)
        self.assertTrue(np.isfinite(se) and se != 0.0)
        factor = r.relative_lower_ci / lo
        self.assertTrue(np.isfinite(factor) and factor != 0.0)
        self.assertAlmostEqual(r.relative_upper_ci / up, factor)
        self.assertAlmostEqual(rel_se / se, factor)

    @_apply_sc_patches
    def test_result_clt_carries_se_and_pvalue(self, *_mocks: Any) -> None:
        r = self._fit(
            do_placebo_analysis=False, inference=[Permutation(ci_method="clt")]
        ).result()
        self.assertEqual(r.ci_method, "clt")
        self.assertIsNotNone(r.se)
        self.assertIsNotNone(r.p_value)

    @_apply_sc_patches
    def test_result_before_fit_raises(self, *_mocks: Any) -> None:
        with self.assertRaisesRegex(AttributeError, "result"):
            SCModel(verbose=False).result()


class TestSCFinalizeSpecs(TestCase):
    """`_finalize_inference_specs` for SC (always single-treated; preferred =
    placebo, no n threshold). Covers the SC side of the selection policy."""

    def _model(self) -> SCModel:
        model = SCModel(verbose=False)
        model.n_treated_units = 1
        model.n_donors = 50
        return model

    @staticmethod
    def _names(specs: Any) -> list:
        return [getattr(s, "name", None) for s in specs]

    def test_placebo_is_headline_when_present(self) -> None:
        specs = self._model()._finalize_inference_specs([Permutation(), Placebo()])
        self.assertEqual(specs[0].name, "placebo")
        self.assertEqual(set(self._names(specs)), {"placebo", "permutation"})

    def test_no_placebo_first_valid_is_headline(self) -> None:
        # No placebo -> headline = first valid; permutation + conformal both run.
        specs = self._model()._finalize_inference_specs([Permutation(), Conformal()])
        self.assertEqual(self._names(specs), ["permutation", "conformal"])

    def test_bootstrap_dropped_for_sc(self) -> None:
        model = self._model()
        with self.assertWarns(SCMToolsWarning):
            specs = model._finalize_inference_specs([Placebo(), Bootstrap()])
        self.assertEqual(self._names(specs), ["placebo"])

    def test_sc_jackknife_controls_only_emits_no_warning(self) -> None:
        # SC jackknife is ALWAYS controls-only (no paper n>1 variant), so per the
        # policy it stays silent: only SDID warns about the n=1 degrade.
        model = self._model()
        with warnings.catch_warnings():
            warnings.simplefilter("error")  # any warning becomes an error
            specs = model._finalize_inference_specs([Jackknife()])
        self.assertEqual(self._names(specs), ["jackknife"])


class TestWeightedDonorTrendsInPlot(TestCase):
    """`plot()` drives the weighted-donor-trends panel via
    `plot_raw_trends_of_weighted_units`: ON by default, skipped when the caller
    opts out. The leaf renderers are mocked, so this asserts the branch is taken
    (or not) without any figure I/O."""

    def _fit(self) -> SCModel:
        df_treated, df_donor = _make_sc_panel(
            n_donors=6, n_periods=20, treatment_period=10, treatment_effect=3.0, seed=42
        )
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
            print_weights=False,
            inference=[],
        )
        model.fit(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-11"),
        )
        return model

    @_apply_sc_patches
    def test_donor_trends_on_by_default(self, *_mocks) -> None:
        model = self._fit()
        with (
            patch.object(plots, "plot_observed_v_counterfactual"),
            patch.object(model, "plot_raw_trends_of_weighted_units") as mock_trends,
        ):
            model.plot(show_figures=False, save_figures=False)
        mock_trends.assert_called_once()

    @_apply_sc_patches
    def test_donor_trends_skipped_when_disabled(self, *_mocks) -> None:
        model = self._fit()
        with (
            patch.object(plots, "plot_observed_v_counterfactual"),
            patch.object(model, "plot_raw_trends_of_weighted_units") as mock_trends,
        ):
            model.plot(
                show_figures=False,
                save_figures=False,
                show_weighted_donor_trends=False,
            )
        mock_trends.assert_not_called()


class SoftFailInferenceTest(TestCase):
    """`_compute_inference` soft-fails PER ENGINE: a failing engine drops its CIs
    (with a visible warning) instead of aborting the fit; surviving engines still
    produce their headline / comparison."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated, self.df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
            treated_noise=0.05,
        )

    @_apply_sc_patches
    def test_failing_engine_dropped_not_aborted(self, *_mocks: Any) -> None:
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
            inference=[],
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

        class _RaisingSpec:
            name = "bad"
            label = "bad"

            def run(self, estimator: Any, **kwargs: Any) -> dict:
                raise RuntimeError("boom")

        with self.assertWarns(SCMToolsWarning):
            headline, comparison, bounds, _ = model._compute_inference(
                cast(Any, [Placebo(), _RaisingSpec()])
            )
        # The good engine survives; the failing one is dropped from every output.
        self.assertFalse(headline.empty)
        self.assertEqual(set(comparison["method"]), {"placebo"})
        self.assertIn("placebo", bounds)
        self.assertNotIn("bad", bounds)
        # The drop notice is BUFFERED (deferred to the end of fit output), not
        # printed inline; flushing emits it as a `Note:` block.
        self.assertTrue(any("inference failed" in m for m in model._inference_notices))
        buf = io.StringIO()
        report = logging.getLogger(REPORT_LOGGER_NAME)
        with patch.object(report, "disabled", False), redirect_stdout(buf):
            model._flush_inference_notices()
        flushed = buf.getvalue()
        self.assertIn("Note: ", flushed)
        self.assertIn("inference failed", flushed)

    @_apply_sc_patches
    def test_headline_fallback_notice_when_first_spec_fails(self, *_mocks: Any) -> None:
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
            inference=[],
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

        class _RaisingSpec:
            name = "bad"
            label = "bad"

            def run(self, estimator: Any, **kwargs: Any) -> dict:
                raise RuntimeError("boom")

        # The HEADLINE (first) spec fails -> the headline degrades to the next
        # surviving engine, and a "fell back" notice is buffered to surface it.
        with self.assertWarns(SCMToolsWarning):
            headline, comparison, _, _ = model._compute_inference(
                cast(Any, [_RaisingSpec(), Placebo()])
            )
        self.assertFalse(headline.empty)
        self.assertEqual(set(comparison["method"]), {"placebo"})
        self.assertTrue(any("fell back" in m for m in model._inference_notices))


class TestSCModelGuardBranches(TestCase):
    """Easy coverage for the small guard branches: deprecation warnings, the
    invalid-method / non-single-element refit raises, the `get_weights` alias,
    and the unfitted-model plot guards that print + return None."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated, self.df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
        )

    def _fit(self) -> SCModel:
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
            inference=[],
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

    def test_do_bootstrap_true_warns_deprecation(self) -> None:
        """`SCModel(do_bootstrap=True)` is an ignored no-op that warns at
        construction. No fit needed: the warning fires in `__init__`."""
        with self.assertWarns(FutureWarning):
            SCModel(verbose=False, do_bootstrap=True)

    def test_build_weight_estimator_invalid_method_raises(self) -> None:
        """`_build_weight_estimator` rejects an unknown method name. The guard
        runs before any fit, so a bare model exercises it."""
        model = SCModel(verbose=False)
        model.method = "bogus"
        with self.assertRaisesRegex(ValueError, "not a valid method"):
            model._build_weight_estimator(print_weights=False)

    def test_refit_with_pseudo_treated_rejects_multiple_elements(self) -> None:
        """SCModel is single-treated, so `_refit_with_pseudo_treated` rejects a
        `donor_subset` with more than one element. The length guard runs before
        any data access, so no fit is required."""
        model = SCModel(verbose=False)
        with self.assertRaisesRegex(ValueError, "single-element"):
            model._refit_with_pseudo_treated(["D_0", "D_1"])

    @_apply_sc_patches
    def test_get_weights_aliases_get_unit_weights(self, *_mocks) -> None:
        """`get_weights` is a thin alias for `get_unit_weights`; on a fitted
        model both return the same unit-weight frame."""
        model = self._fit()
        with self.assertWarns(FutureWarning):
            weights = model.get_weights()
        unit_weights = model.get_unit_weights()
        self.assertIsNotNone(weights)
        self.assertIsNotNone(unit_weights)
        assert weights is not None and unit_weights is not None  # narrow for pyre
        pd.testing.assert_frame_equal(weights, unit_weights)

    def test_plot_on_unfitted_model_returns_none(self) -> None:
        """`plot()` before a fit warns, prints the not-estimated notice and returns
        None instead of raising."""
        buf = io.StringIO()
        with redirect_stdout(buf), self.assertWarnsRegex(SCMToolsWarning, "not fitted"):
            result = SCModel(verbose=False).plot(show_figures=False)
        self.assertIsNone(result)
        self.assertIn("is not estimated", buf.getvalue())

    def test_plot_raw_trends_on_unfitted_model_returns_none(self) -> None:
        """`plot_raw_trends_of_weighted_units()` before a fit warns, prints the
        not-estimated notice and returns None instead of raising."""
        buf = io.StringIO()
        with redirect_stdout(buf), self.assertWarnsRegex(SCMToolsWarning, "not fitted"):
            result = SCModel(verbose=False).plot_raw_trends_of_weighted_units(
                show_figure=False
            )
        self.assertIsNone(result)
        self.assertIn("is not estimated", buf.getvalue())


class TestRightLegendTitleWrap(TestCase):
    """A right-side vertical legend (raw-trends plot) narrows the title/paper area.
    The title-wrap budget must subtract that legend width or line 1 bleeds under
    the legend and clips."""

    def test_right_legend_width_zero_without_entries(self) -> None:
        self.assertEqual(_right_legend_width(go.Figure(), 12), 0)

    def test_right_legend_width_scales_with_widest_entry(self) -> None:
        fig = go.Figure()
        fig.add_trace(go.Scatter(x=[0], y=[0], name="short"))
        narrow = _right_legend_width(fig, 12)
        fig.add_trace(go.Scatter(x=[0], y=[0], name="a much longer legend entry"))
        wide = _right_legend_width(fig, 12)
        self.assertGreater(narrow, 0)
        self.assertGreater(wide, narrow)


class TestSCModelUncoveredBranches(TestCase):
    """Remaining uncovered branches of `SCModel`: the backdating
    insufficient-data raise + its swallowing handler, the `method=None` CV
    fit path (`_choose_method_with_cv`), the `_find_outliers` placebo-failed
    fallback, the explicit `post_periods` branch of `_impose_null`, and the
    placebo `dof < 1` guard + its swallowing handler."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated, self.df_donor = _make_sc_panel(
            n_donors=6,
            n_periods=20,
            treatment_period=10,
            treatment_effect=3.0,
            seed=42,
        )

    def _fit(self, **kwargs: Any) -> SCModel:
        defaults: dict[str, Any] = {
            "method": "mspe",
            "verbose": False,
            "do_backdating": False,
            "do_placebo_analysis": False,
            "do_permutation_test": False,
            "remove_outliers": False,
            "inference": [],
        }
        defaults.update(kwargs)
        model = SCModel(**defaults)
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

    @_apply_sc_patches
    def test_backdating_insufficient_data_is_swallowed(self, *_mocks: Any) -> None:
        """A pre-period too short to yield >= 2 pseudo-post dates makes
        `_run_backdating` raise its "Insufficient data" ValueError, which the
        method's own `except` catches and logs. The public contract is that the
        fit is unaffected and `_run_backdating` returns an EMPTY dict (the raise
        + the swallowing handler are both exercised by this one call)."""
        model = self._fit()
        # A panel whose pre-period (dates strictly before `treatment_ds`) holds
        # only two unique dates -> the pseudo-treatment cutoff leaves < 2
        # pseudo-post dates -> the insufficient-data ValueError fires and is
        # swallowed.
        short_treated, short_donor = _make_sc_panel(
            n_donors=6,
            n_periods=3,
            treatment_period=2,
            treatment_effect=3.0,
            seed=42,
        )
        with self.assertWarnsRegex(
            SCMToolsWarning, f"^{_PACKAGE_TAG}: Backdating failed"
        ):
            result = model._run_backdating(
                df_treated=short_treated,
                df_donor=short_donor,
                backdating_test_split=0.3,
            )
        self.assertEqual(result, {})

    @_apply_sc_patches
    def test_method_none_cv_path_resolves_valid_method(self, *_mocks: Any) -> None:
        """`SCModel(method=None)` defers method selection to cross-validation.
        Construction warns (FutureWarning), and after a fit the CV body
        (`_choose_method_with_cv`) must resolve `self.method` to one of the
        valid SC methods. `verbose=True` exercises the CV result-printing
        branch."""
        with self.assertWarns(FutureWarning):
            model = SCModel(
                method=None,
                verbose=True,
                do_backdating=False,
                do_placebo_analysis=False,
                do_permutation_test=False,
                remove_outliers=False,
                inference=[],
            )
        self.assertTrue(model.do_cv)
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
        self.assertIn(model.method, SCModel.VALID_METHOD_LIST)

    @_apply_sc_patches
    def test_find_outliers_warns_and_keeps_every_donor_when_the_sweep_fails(
        self, *_mocks: Any
    ) -> None:
        model = self._fit()
        with (
            patch.object(PlaceboInference, "sweep", side_effect=ValueError("boom")),
            self.assertWarnsRegex(SCMToolsWarning, "outlier removal failed"),
        ):
            outliers = model._find_outliers(
                df_all_periods=model.df_all_periods,
                df_pre_period=model.df_pre_period,
                normalization_parameters=model.normalization_parameters,
                treatment_ds=model.treatment_ds,
            )
        self.assertEqual(outliers, [])

    def test_find_outliers_lets_a_bug_in_the_sweep_raise(self, *_mocks: Any) -> None:
        model = self._fit()
        with (
            patch.object(PlaceboInference, "sweep", side_effect=KeyError("treated")),
            self.assertRaises(KeyError),
        ):
            model._find_outliers(
                df_all_periods=model.df_all_periods,
                df_pre_period=model.df_pre_period,
                normalization_parameters=model.normalization_parameters,
                treatment_ds=model.treatment_ds,
            )

    @_apply_sc_patches
    def test_impose_null_explicit_post_periods_shifts_only_selected(
        self, *_mocks: Any
    ) -> None:
        """The explicit `post_periods=[...]` branch shifts the treated column
        only at the named period(s); all other rows are untouched, and the
        panel is restored on exit."""
        model = self._fit()
        before = model.df_all_periods.copy()
        post_index = before.index[before.index >= model.treatment_ds]
        selected = post_index[0]
        other = post_index[1]
        norm_std = model.normalization_parameters[TREATED_COL][NORM_STD]
        tau0 = 5.0
        with model._impose_null(tau0=tau0, post_periods=[cast(Any, selected)]):
            inside = model.df_all_periods
            # The selected period's treated value drops by tau0 / NORM_STD.
            self.assertAlmostEqual(
                float(inside.loc[selected, TREATED_COL]),
                float(before.loc[selected, TREATED_COL]) - tau0 / norm_std,
                delta=1e-9,
            )
            # A different post-period row is left unchanged (post_periods scopes
            # the shift to the single named period, not all post rows).
            self.assertAlmostEqual(
                float(inside.loc[other, TREATED_COL]),
                float(before.loc[other, TREATED_COL]),
                delta=1e-9,
            )
        # Restored byte-for-byte on exit.
        pd.testing.assert_frame_equal(model.df_all_periods, before)

    @_apply_sc_patches
    def test_placebo_dof_below_one_is_swallowed(self, *_mocks: Any) -> None:
        """A single-donor placebo sweep yields one iteration -> degrees of
        freedom 0 < 1 -> the Student-t guard raises, which the method's own
        `except` swallows and warns about. The contract is an EMPTY result dict
        (the raise + the swallowing handler are both exercised)."""
        model = self._fit()
        # Override the cached donor-column list to a single donor so the sweep
        # produces exactly one placebo column (dof = 1 - 1 = 0). `donor_columns`
        # is a `cached_property`, so writing the instance `__dict__` replaces the
        # memoized value.
        single_donor = model.donor_columns[0]
        model.__dict__["donor_columns"] = [single_donor]
        with self.assertWarnsRegex(
            SCMToolsWarning, f"^{_PACKAGE_TAG}: Placebo analysis failed"
        ):
            result = model._run_placebo_analysis(
                observed=model.main_results[KEY_OBSERVED],
                estimated_effects=model.main_results[KEY_ESTIMATED_EFFECTS],
                verbose=False,
            )
        self.assertEqual(result, {})


class TestSCWeightOutputModes(TestCase):
    """`verbose` mutes weight output; `print_weights` selects its form. Only
    the main fit emits either, which the placebo case below pins."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated, self.df_donor = _make_sc_panel(
            n_donors=4, n_periods=20, treatment_period=10
        )

    def _fit_stdout(self, **kwargs: Any) -> str:
        model = SCModel(
            method="mspe",
            do_backdating=False,
            do_permutation_test=False,
            remove_outliers=False,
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

    def test_verbose_with_print_weights_shows_full_table(self) -> None:
        out = self._fit_stdout(
            verbose=True, print_weights=True, do_placebo_analysis=False
        )
        self.assertIn("Donor units (", out)
        self.assertNotIn("There are", out)

    def test_verbose_without_print_weights_shows_count_only(self) -> None:
        out = self._fit_stdout(
            verbose=True, print_weights=False, do_placebo_analysis=False
        )
        self.assertIn("donor units with absolute donor weight >= 1e-4.", out)
        self.assertNotIn("Donor units (", out)

    def test_not_verbose_mutes_weight_output_entirely(self) -> None:
        """`print_weights=True` does not override `verbose=False`."""
        out = self._fit_stdout(
            verbose=False, print_weights=True, do_placebo_analysis=False
        )
        self.assertNotIn("Donor units (", out)
        self.assertNotIn("absolute donor weight", out)

    def test_count_is_emitted_once_despite_placebo_refits(self) -> None:
        """The placebo sweep refits per donor; none may add a second line."""
        out = self._fit_stdout(
            verbose=True, print_weights=False, do_placebo_analysis=True
        )
        self.assertEqual(out.count("with absolute donor weight"), 1)


def _prop99_study(donors: tuple[str, ...] | None = None) -> StudyConfig:
    """Prop 99 cigarette sales, California treated from 1989; `donors`, when
    given, is the donor pool."""
    df = load_abadie_et_al_2010()
    if donors is not None:
        df = df[df["california"] | df["statename"].isin(donors)]
    panel = pd.DataFrame(
        {
            "state": df["statename"].astype(str),
            "year": pd.to_datetime(df["year"].astype(str), format="%Y"),
            "cigsale": df["cigsale"].astype(float),
            "treated": df["california"].astype(int),
        }
    )
    return StudyConfig(
        panel=panel,
        outcome_var="cigsale",
        unit_id_var="state",
        date_var="year",
        treatment_var="treated",
        treatment_ds=cast(pd.Timestamp, pd.Timestamp("1989-01-01")),
    )


def _scipy_sc(**kwargs: Any) -> SCModel:
    return SCModel(
        optimization_library="scipy",
        do_backdating=False,
        do_placebo_analysis=False,
        remove_outliers=False,
        inference=[],
        print_weights=False,
        verbose=False,
        **kwargs,
    )


def _cvxpy_sc(**kwargs: Any) -> SCModel:
    return SCModel(
        optimization_library="cvxpy",
        do_backdating=False,
        do_placebo_analysis=False,
        remove_outliers=False,
        inference=[],
        print_weights=False,
        verbose=False,
        **kwargs,
    )


class SCModelScipyBackendTest(TestCase):
    """`optimization_library="scipy"` on Prop 99."""

    def test_trust_constr_fit_matches_slsqp(self) -> None:
        """trust-constr reports convergence as status 1 or 2, not 0."""
        slsqp = _scipy_sc(scipy_solver="SLSQP").fit(study=_prop99_study())
        trust = _scipy_sc(scipy_solver="trust-constr").fit(study=_prop99_study())
        self.assertEqual(trust.scipy_solver, "trust-constr")
        np.testing.assert_allclose(
            trust.main_results[KEY_UNIT_WEIGHTS].drop(INTERCEPT).to_numpy(),
            slsqp.main_results[KEY_UNIT_WEIGHTS].drop(INTERCEPT).to_numpy(),
            atol=1e-2,
        )

    def test_refit_starts_again_from_the_requested_solver(self) -> None:
        real_minimize = _solvers.minimize

        def slsqp_fails(*args: Any, **kwargs: Any) -> Any:
            if kwargs["method"] == "SLSQP":
                return SimpleNamespace(
                    x=kwargs["x0"], status=9, success=False, message=""
                )
            return real_minimize(*args, **kwargs)

        model = _scipy_sc()
        with (
            patch.object(_solvers, "minimize", slsqp_fails),
            warnings.catch_warnings(),
        ):
            warnings.simplefilter("ignore", SCMToolsWarning)
            model.fit(study=_prop99_study())
        self.assertEqual(model.scipy_solver, "trust-constr")
        self.assertEqual(model.fit(study=_prop99_study()).scipy_solver, "SLSQP")

    def test_signed_weights_reach_the_last_donor(self) -> None:
        """`non_negative_weights=False` lets the implicit last donor go negative,
        as cvxpy does."""
        study = _prop99_study(("Alabama", "Arkansas", "Colorado", "Kansas"))
        fits = {
            "scipy": _scipy_sc(non_negative_weights=False).fit(study=study),
            "cvxpy": _cvxpy_sc(non_negative_weights=False).fit(study=study),
        }
        scipy_w = fits["scipy"].main_results[KEY_UNIT_WEIGHTS].drop(INTERCEPT)
        cvxpy_w = fits["cvxpy"].main_results[KEY_UNIT_WEIGHTS].drop(INTERCEPT)
        np.testing.assert_allclose(scipy_w.to_numpy(), cvxpy_w.to_numpy(), atol=5e-3)

    def test_object_covariate_fits_as_float64(self) -> None:
        """An `object` covariate column of floats is stored as float64, so SC with
        either scipy solver and ASC fit it exactly as the float64 column, without
        pandas' incompatible-dtype warnings."""
        df = load_abadie_et_al_2010()
        df = df[
            df["california"] | df["statename"].isin(("Alabama", "Colorado", "Utah"))
        ]
        panel = pd.DataFrame(
            {
                "state": df["statename"].astype(str),
                "year": pd.to_datetime(df["year"].astype(str), format="%Y"),
                "cigsale": df["cigsale"].astype(float),
                "retprice": df["retprice"].astype(float),
                "treated": df["california"].astype(int),
            }
        )
        models: dict[str, Callable[[], SCModel]] = {
            "SLSQP": lambda: _scipy_sc(scipy_solver="SLSQP"),
            "trust-constr": lambda: _scipy_sc(scipy_solver="trust-constr"),
            "ASC": lambda: ASCModel(
                do_backdating=False,
                do_placebo_analysis=False,
                inference=[],
                print_weights=False,
                verbose=False,
            ),
        }

        def fit(frame: pd.DataFrame, name: str) -> tuple[np.ndarray, list[str]]:
            study = StudyConfig(
                panel=frame,
                outcome_var="cigsale",
                unit_id_var="state",
                date_var="year",
                treatment_var="treated",
                treatment_ds=cast(pd.Timestamp, pd.Timestamp("1989-01-01")),
                covariates=["retprice"],
            )
            with warnings.catch_warnings(record=True) as caught:
                warnings.simplefilter("always")
                model = models[name]().fit(study=study)
            weights = model.main_results[KEY_UNIT_WEIGHTS].to_numpy(dtype=float)
            return weights, [str(w.message) for w in caught]

        as_object = panel.assign(retprice=panel["retprice"].astype(object))
        for name in models:
            with self.subTest(model=name):
                got, messages = fit(as_object, name)
                expected, expected_messages = fit(panel, name)
                np.testing.assert_array_equal(got, expected)
                self.assertEqual(messages, expected_messages)
                self.assertFalse([m for m in messages if "incompatible dtype" in m])

    def test_weights_without_sum_to_one_fit(self) -> None:
        """`sum_to_one_weights=False` returns one weight per donor."""
        scipy_fit = _scipy_sc(sum_to_one_weights=False).fit(study=_prop99_study())
        cvxpy_fit = _cvxpy_sc(sum_to_one_weights=False).fit(study=_prop99_study())
        np.testing.assert_allclose(
            scipy_fit.main_results[KEY_UNIT_WEIGHTS].drop(INTERCEPT).to_numpy(),
            cvxpy_fit.main_results[KEY_UNIT_WEIGHTS].drop(INTERCEPT).to_numpy(),
            atol=5e-3,
        )

    def test_warm_up_solves_the_main_fit_problem(self) -> None:
        """With covariates, the solver warm-up puts the intercept on the
        outcome rows only, as the main fit does."""
        df_treated, df_donor = _make_sc_panel(
            n_donors=4, n_periods=20, treatment_period=10
        )
        rng = np.random.RandomState(3)
        df_treated["cov"] = 2.0 + rng.normal(0, 0.5, len(df_treated))
        df_donor["cov"] = df_donor["unit_id"].str[-1].astype(float) + rng.normal(
            0, 0.5, len(df_donor)
        )
        warm_up: list[np.ndarray] = []
        real_solve = sc_model._solve_mspe_scipy

        def _record(**kwargs: Any) -> tuple[np.ndarray, str]:
            weights, solver = real_solve(**kwargs)
            warm_up.append(weights)
            return weights, solver

        with patch.object(sc_model, "_solve_mspe_scipy", side_effect=_record):
            model = _scipy_sc().fit(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="y",
                covariates=["cov"],
                date_var="ds",
                unit_id_var="unit_id",
                treatment_ds=cast(pd.Timestamp, pd.Timestamp("2024-01-11")),
            )
        donor_weights = model.main_results[KEY_UNIT_WEIGHTS].drop(INTERCEPT)
        self.assertEqual(len(warm_up), 1)
        np.testing.assert_allclose(
            warm_up[0][-len(donor_weights) :], donor_weights.to_numpy(), atol=1e-4
        )
