# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from collections.abc import Callable
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd

from ..configs import StudyConfig
from ..exceptions import _PACKAGE_TAG, SCMToolsWarning
from ..methods import mean2_model
from ..methods.mean2_model import Mean2Model
from ..utils.constants import (
    AVERAGE_EFFECT,
    ci_col,
    COL_ESTIMATE,
    COL_P_VALUE,
    COL_SE,
    KEY_ESTIMATED_EFFECTS,
    KEY_PSEUDO_TREATMENT_DS,
    RELATIVE_EFFECT,
)


def _make_panel(
    n_units: int,
    n_periods: int,
    treatment_period: int,
    treated: bool,
    treatment_effect: float = 0.0,
    seed: int = 0,
) -> pd.DataFrame:
    """Build a simple balanced panel for Mean2Model testing.

    Each unit gets a unit fixed effect and a time trend. When *treated* is True
    and the period >= *treatment_period*, *treatment_effect* is added to the
    outcome.
    """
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


_MEAN2_PATCHES = [
    patch.object(mean2_model, "vprint"),
    patch.object(mean2_model, "print_df"),
]


def _apply_mean2_patches(func: Callable) -> Callable:
    """Stack the standard Mean2Model mocks onto *func*."""
    for p in reversed(_MEAN2_PATCHES):
        func = p(func)
    return func


class TestMean2ModelFitFromStudy(TestCase):
    """`fit(study=...)` must reproduce the legacy `fit()` exactly."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-06")
        self.df_treated = _make_panel(
            n_units=5,
            n_periods=10,
            treatment_period=5,
            treated=True,
            treatment_effect=2.0,
            seed=42,
        )
        self.df_donor = _make_panel(
            n_units=10,
            n_periods=10,
            treatment_period=5,
            treated=False,
            seed=99,
        )

    def _make_model(self) -> Mean2Model:
        return Mean2Model(verbose=False, do_backdating=False)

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

    @_apply_mean2_patches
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

    @_apply_mean2_patches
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

    @_apply_mean2_patches
    def test_incomplete_legacy_args_raise(self, *_mocks) -> None:
        """Omitting required legacy args without `study=` is rejected."""
        with self.assertRaisesRegex(ValueError, "Legacy fit requires"):
            self._make_model().fit(df_treated=self.df_treated)


class TestMean2ModelFit(TestCase):
    """Basic fit tests for Mean2Model."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-06")
        self.df_treated = _make_panel(
            n_units=5,
            n_periods=10,
            treatment_period=5,
            treated=True,
            treatment_effect=2.0,
            seed=42,
        )
        self.df_donor = _make_panel(
            n_units=10,
            n_periods=10,
            treatment_period=5,
            treated=False,
            seed=99,
        )

    @_apply_mean2_patches
    def test_fit_returns_self(self, *_mocks) -> None:
        """fit() should return the model instance for method chaining."""
        model = Mean2Model(verbose=False, do_backdating=False)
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

    @_apply_mean2_patches
    def test_main_results_structure(self, *_mocks) -> None:
        """Main results should contain estimated_effects with the expected rows."""
        model = Mean2Model(verbose=False, do_backdating=False)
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
        effects = model.main_results[KEY_ESTIMATED_EFFECTS]
        self.assertIn(AVERAGE_EFFECT, effects.index)
        self.assertIn(RELATIVE_EFFECT, effects.index)
        self.assertIn(COL_P_VALUE, effects.columns)

    @_apply_mean2_patches
    def test_effects_column_order(self, *_mocks) -> None:
        """Mean 2.0 hand-builds this frame and fills the relative row
        POSITIONALLY, so the row's alignment to the headers needs pinning too."""
        model = Mean2Model(verbose=False, do_backdating=False)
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
        lower = ci_col(model.confidence_level, "Lower", model.ci_tails)
        upper = ci_col(model.confidence_level, "Upper", model.ci_tails)
        self.assertEqual(
            list(effects.columns),
            [COL_ESTIMATE, lower, upper, COL_SE, COL_P_VALUE],
        )
        # A two-sided Wald interval is symmetric about its own estimate, which a
        # positionally-swapped row is not.
        rel = effects.loc[RELATIVE_EFFECT]
        self.assertAlmostEqual(
            (rel[lower] + rel[upper]) / 2, rel[COL_ESTIMATE], places=10
        )

    @_apply_mean2_patches
    def test_treatment_effect_detected(self, *_mocks) -> None:
        """With a large treatment effect and low noise the estimate should be close."""
        model = Mean2Model(verbose=False, do_backdating=False)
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
        estimate = model.main_results[KEY_ESTIMATED_EFFECTS].loc[
            AVERAGE_EFFECT, "Estimate"
        ]
        # The true effect is 2.0; with low noise we expect the estimate within 1.0.
        self.assertAlmostEqual(estimate, 2.0, delta=1.0)

    @_apply_mean2_patches
    def test_no_treatment_effect_is_small(self, *_mocks) -> None:
        """When there is no treatment effect the estimate should be near zero."""
        df_treated_null = _make_panel(
            n_units=5,
            n_periods=10,
            treatment_period=5,
            treated=True,
            treatment_effect=0.0,
            seed=42,
        )
        model = Mean2Model(verbose=False, do_backdating=False)
        model.fit(
            df_treated=df_treated_null,
            df_donor=self.df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )
        estimate = model.main_results[KEY_ESTIMATED_EFFECTS].loc[
            AVERAGE_EFFECT, "Estimate"
        ]
        self.assertAlmostEqual(estimate, 0.0, delta=0.5)


class TestMean2ModelBackdating(TestCase):
    """Tests for backdating analysis."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated = _make_panel(
            n_units=5,
            n_periods=20,
            treatment_period=10,
            treated=True,
            treatment_effect=2.0,
            seed=42,
        )
        self.df_donor = _make_panel(
            n_units=10,
            n_periods=20,
            treatment_period=10,
            treated=False,
            seed=99,
        )

    @_apply_mean2_patches
    def test_backdating_results_populated(self, *_mocks) -> None:
        """When do_backdating=True, backdating_results should be populated."""
        model = Mean2Model(verbose=False, do_backdating=True)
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
        self.assertTrue(bool(model.backdating_results))
        self.assertIn(KEY_ESTIMATED_EFFECTS, model.backdating_results)
        self.assertIn(KEY_PSEUDO_TREATMENT_DS, model.backdating_results)

    @_apply_mean2_patches
    def test_no_backdating_when_disabled(self, *_mocks) -> None:
        """When do_backdating=False, backdating_results should be empty."""
        model = Mean2Model(verbose=False, do_backdating=False)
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
        self.assertFalse(bool(model.backdating_results))


class TestMean2ModelCovariatesWarning(TestCase):
    """Verify that covariates emit a warning."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-06")
        self.df_treated = _make_panel(
            n_units=3,
            n_periods=10,
            treatment_period=5,
            treated=True,
            seed=42,
        )
        self.df_donor = _make_panel(
            n_units=5,
            n_periods=10,
            treatment_period=5,
            treated=False,
            seed=99,
        )

    @_apply_mean2_patches
    def test_covariates_warning_raised(self, *_mocks) -> None:
        """Passing covariates should produce an SCMToolsWarning."""
        model = Mean2Model(verbose=False, do_backdating=False)
        with self.assertWarns(SCMToolsWarning):
            model.fit(
                df_treated=self.df_treated,
                df_donor=self.df_donor,
                outcome_var="y",
                covariates=["nonexistent_col"],
                date_var="ds",
                unit_id_var="unit_id",
                # pyrefly: ignore [bad-argument-type]
                treatment_ds=self.treatment_ds,
            )

    @_apply_mean2_patches
    def test_empty_covariates_no_warning(self, *_mocks) -> None:
        """Empty covariates should not produce a warning."""
        model = Mean2Model(verbose=False, do_backdating=False)
        with self.assertRaises(AssertionError):
            # assertWarns should fail because no warning is emitted
            with self.assertWarns(SCMToolsWarning):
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


class TestMean2ModelValidation(TestCase):
    """Tests for input validation."""

    @_apply_mean2_patches
    def test_no_treatment_ds_raises(self, *_mocks) -> None:
        """Omitting both treatment_ds and treatment_ds_var should raise."""
        df = _make_panel(n_units=2, n_periods=5, treatment_period=3, treated=True)
        model = Mean2Model(verbose=False, do_backdating=False)
        with self.assertRaises(ValueError):
            model.fit(
                df_treated=df,
                df_donor=df,
                outcome_var="y",
                covariates=[],
                date_var="ds",
                unit_id_var="unit_id",
            )

    @_apply_mean2_patches
    def test_treatment_ds_outside_range_raises(self, *_mocks) -> None:
        """A treatment_ds before all data should raise ValueError."""
        df_treated = _make_panel(
            n_units=2, n_periods=5, treatment_period=3, treated=True
        )
        df_donor = _make_panel(
            n_units=3, n_periods=5, treatment_period=3, treated=False
        )
        model = Mean2Model(verbose=False, do_backdating=False)
        with self.assertRaises(ValueError):
            model.fit(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="y",
                covariates=[],
                date_var="ds",
                unit_id_var="unit_id",
                # pyrefly: ignore [bad-argument-type]
                treatment_ds=pd.Timestamp("2020-01-01"),
            )

    @_apply_mean2_patches
    def test_treatment_ds_var_works(self, *_mocks) -> None:
        """Passing treatment_ds_var instead of treatment_ds should work."""
        df_treated = _make_panel(
            n_units=2, n_periods=10, treatment_period=5, treated=True, seed=42
        )
        df_donor = _make_panel(
            n_units=5, n_periods=10, treatment_period=5, treated=False, seed=99
        )
        df_treated["treatment_date"] = pd.Timestamp("2024-01-06")
        model = Mean2Model(verbose=False, do_backdating=False)
        model.fit(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            treatment_ds_var="treatment_date",
        )
        self.assertEqual(model.treatment_ds, pd.Timestamp("2024-01-06"))


class TestMean2ModelWinsorization(TestCase):
    """Tests for winsorization behavior."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-06")
        self.df_treated = _make_panel(
            n_units=5,
            n_periods=10,
            treatment_period=5,
            treated=True,
            treatment_effect=2.0,
            seed=42,
        )
        self.df_donor = _make_panel(
            n_units=10,
            n_periods=10,
            treatment_period=5,
            treated=False,
            seed=99,
        )

    @_apply_mean2_patches
    def test_winsorization_threshold_affects_results(self, *_mocks) -> None:
        """Different winsorization thresholds should produce different estimates."""
        model_no_wins = Mean2Model(
            wins_threshold=1.0, verbose=False, do_backdating=False
        )
        model_no_wins.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )

        # Use a very aggressive threshold to guarantee different results.
        model_wins = Mean2Model(wins_threshold=0.8, verbose=False, do_backdating=False)
        model_wins.fit(
            df_treated=self.df_treated,
            df_donor=self.df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=self.treatment_ds,
        )

        est_no_wins = model_no_wins.main_results[KEY_ESTIMATED_EFFECTS].loc[
            AVERAGE_EFFECT, "Estimate"
        ]
        est_wins = model_wins.main_results[KEY_ESTIMATED_EFFECTS].loc[
            AVERAGE_EFFECT, "Estimate"
        ]
        # With aggressive winsorization, results should differ.
        self.assertNotAlmostEqual(est_no_wins, est_wins, places=6)


class TestMean2ModelCollateResults(TestCase):
    """Tests for collate_results."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-11")
        self.df_treated = _make_panel(
            n_units=5,
            n_periods=20,
            treatment_period=10,
            treated=True,
            treatment_effect=2.0,
            seed=42,
        )
        self.df_donor = _make_panel(
            n_units=10,
            n_periods=20,
            treatment_period=10,
            treated=False,
            seed=99,
        )

    @_apply_mean2_patches
    def test_collate_without_label(self, *_mocks) -> None:
        """collate_results without a treated_label should include standard columns."""
        model = Mean2Model(verbose=False, do_backdating=False)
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
        collated = model.collate_results()
        self.assertIn("No of Treated Units", collated.columns)
        self.assertIn("No of Donors", collated.columns)
        self.assertNotIn("Treated Units", collated.columns)

    @_apply_mean2_patches
    def test_collate_with_label(self, *_mocks) -> None:
        """collate_results with a treated_label should include the label column."""
        model = Mean2Model(verbose=False, do_backdating=False)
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
        collated = model.collate_results(treated_label="test_group")
        self.assertIn("Treated Units", collated.columns)
        self.assertEqual(collated["Treated Units"].iloc[0], "test_group")

    @_apply_mean2_patches
    def test_collate_with_backdating(self, *_mocks) -> None:
        """collate_results should include backdating columns when available."""
        model = Mean2Model(verbose=False, do_backdating=True)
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
        collated = model.collate_results()
        backdating_cols = [c for c in collated.columns if "[Backdating]" in c]
        self.assertTrue(len(backdating_cols) > 0)


class TestMean2ModelDiagnostics(TestCase):
    """Tests for the diagnostics property."""

    @_apply_mean2_patches
    def test_diagnostics_before_fit_raises(self, *_mocks) -> None:
        """Accessing diagnostics before fit() should raise AttributeError."""
        model = Mean2Model(verbose=False)
        with self.assertRaises(AttributeError):
            _ = model.diagnostics

    @_apply_mean2_patches
    def test_diagnostics_after_fit(self, *_mocks) -> None:
        """After fit(), diagnostics should contain expected keys."""
        df_treated = _make_panel(
            n_units=3, n_periods=10, treatment_period=5, treated=True, seed=42
        )
        df_donor = _make_panel(
            n_units=5, n_periods=10, treatment_period=5, treated=False, seed=99
        )
        model = Mean2Model(verbose=False, do_backdating=False)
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
        diag = model.diagnostics
        for key in [
            "control_mean",
            "w_control_mean",
            "n_control",
            "n_treated",
            "wins_threshold",
            "one_sided",
            "r_squared",
        ]:
            self.assertIn(key, diag)
        self.assertEqual(diag["n_treated"], 3)
        self.assertEqual(diag["n_control"], 5)


class TestMean2ModelRelativeEffect(TestCase):
    """Verify the relative effect formula uses winsorized control post-mean as denominator."""

    @_apply_mean2_patches
    def test_relative_effect_formula(self, *_mocks) -> None:
        """Relative effect should equal absolute effect / control post-mean."""
        df_treated = _make_panel(
            n_units=5,
            n_periods=10,
            treatment_period=5,
            treated=True,
            treatment_effect=2.0,
            seed=42,
        )
        df_donor = _make_panel(
            n_units=10,
            n_periods=10,
            treatment_period=5,
            treated=False,
            seed=99,
        )
        # No winsorization so control_mean == w_control_mean.
        model = Mean2Model(wins_threshold=1.0, verbose=False, do_backdating=False)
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
        effects = model.main_results[KEY_ESTIMATED_EFFECTS]
        abs_est = effects.loc[AVERAGE_EFFECT, "Estimate"]
        rel_est = effects.loc[RELATIVE_EFFECT, "Estimate"]
        w_ctrl_mean = model.diagnostics["w_control_mean"]

        self.assertGreater(w_ctrl_mean, 0)
        self.assertAlmostEqual(rel_est, abs_est / w_ctrl_mean, places=8)

    @_apply_mean2_patches
    def test_relative_effect_is_nan_at_a_non_positive_baseline(self, *_mocks) -> None:
        def shifted(panel: pd.DataFrame) -> pd.DataFrame:
            return panel.assign(y=panel["y"] - 100.0)

        df_treated = shifted(
            _make_panel(5, 10, 5, treated=True, treatment_effect=2.0, seed=42)
        )
        df_donor = shifted(_make_panel(10, 10, 5, treated=False, seed=99))
        model = Mean2Model(wins_threshold=1.0, verbose=False, do_backdating=False)
        with self.assertWarnsRegex(RuntimeWarning, "non-positive"):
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
        effects = model.main_results[KEY_ESTIMATED_EFFECTS]
        self.assertTrue(np.isfinite(effects.loc[AVERAGE_EFFECT, "Estimate"]))
        self.assertTrue(np.isnan(effects.loc[RELATIVE_EFFECT, "Estimate"]))
        self.assertTrue(np.isfinite(effects.loc[AVERAGE_EFFECT, COL_P_VALUE]))
        self.assertTrue(np.isnan(effects.loc[RELATIVE_EFFECT, COL_P_VALUE]))


class TestMean2BackdatingFailureWarns(TestCase):
    """A backdating window too short for two pseudo-post dates raises inside
    `_run_backdating`; the fit swallows it, keeps the main result and warns
    even when quiet."""

    def test_failed_backdating_warns_when_quiet(self) -> None:
        study = StudyConfig.from_legacy(
            df_treated=_make_panel(
                n_units=3,
                n_periods=10,
                treatment_period=5,
                treated=True,
                treatment_effect=1.0,
                seed=42,
            ),
            df_donor=_make_panel(
                n_units=5, n_periods=10, treatment_period=5, treated=False, seed=99
            ),
            outcome_var="y",
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-06"),
            covariates=[],
        )
        model = Mean2Model(
            verbose=False, do_backdating=True, backdating_test_split=0.001
        )
        with self.assertWarnsRegex(
            SCMToolsWarning, f"^{_PACKAGE_TAG}: Backdating failed"
        ):
            model.fit(study=study)
        self.assertIn(KEY_ESTIMATED_EFFECTS, model.main_results)
        self.assertEqual(model.backdating_results, {})


class Mean2TreatedCountTest(TestCase):
    """With one treated row the treated intercept and slope are not identified."""

    def setUp(self) -> None:
        self.treatment_ds: pd.Timestamp = pd.to_datetime("2024-01-06")
        self.df_donor = _make_panel(
            n_units=8, n_periods=10, treatment_period=5, treated=False, seed=99
        )

    def _fit(
        self, n_treated: int, model: Mean2Model | None = None, outcome_var: str = "y"
    ) -> Mean2Model:
        df_treated = _make_panel(
            n_units=n_treated,
            n_periods=10,
            treatment_period=5,
            treated=True,
            treatment_effect=2.0,
            seed=42,
        )
        model = model or Mean2Model(verbose=False, do_backdating=False)
        return model.fit(
            df_treated=df_treated.assign(**{outcome_var: df_treated["y"]}),
            df_donor=self.df_donor.assign(**{outcome_var: self.df_donor["y"]}),
            outcome_var=outcome_var,
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            treatment_ds=self.treatment_ds,
        )

    def test_one_treated_unit_raises(self) -> None:
        with self.assertRaisesRegex(
            ValueError, "at least 2 treated units.*SC-family or SDID-family model"
        ):
            self._fit(n_treated=1)

    def test_study_aggregated_to_one_unit_raises(self) -> None:
        treated = _make_panel(5, 10, 5, treated=True, seed=42)
        panel = pd.concat(
            [treated.assign(treated=1), self.df_donor.assign(treated=0)],
            ignore_index=True,
        )
        study = StudyConfig(
            panel=panel,
            outcome_var="y",
            unit_id_var="unit_id",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=self.treatment_ds,
            aggregation_method="mean",
        )
        model = Mean2Model(verbose=False, do_backdating=False)
        with self.assertRaisesRegex(ValueError, "at least 2 treated units"):
            model.fit(study=study)

    def test_refused_refit_keeps_the_stored_study(self) -> None:
        model = self._fit(n_treated=5)
        with self.assertRaises(ValueError):
            self._fit(n_treated=1, model=model, outcome_var="y2")
        self.assertEqual((model.outcome_var, model.n_treated_units), ("y", 5))
