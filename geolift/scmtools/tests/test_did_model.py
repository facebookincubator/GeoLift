# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from unittest import TestCase
from unittest.mock import MagicMock, patch

import numpy as np
import pandas as pd

from ..configs import StudyConfig
from ..exceptions import _PACKAGE_TAG, SCMToolsWarning
from ..methods import did_model
from ..methods.did_model import DIDModel
from ..utils.constants import (
    ci_col,
    COL_ESTIMATE,
    COL_P_VALUE,
    COL_SE,
    KEY_ESTIMATED_EFFECTS,
)


def _make_panel(
    n_units: int,
    n_periods: int,
    treatment_period: int,
    treated: bool,
    covariate_effect: float = 0.0,
    treatment_effect: float = 0.0,
    seed: int = 0,
) -> pd.DataFrame:
    """Build a simple balanced panel for testing.

    Each unit gets a unit fixed effect and a time trend. When *treated* is True
    and the period >= *treatment_period*, *treatment_effect* is added to the
    outcome.  A covariate column ``x1`` is generated; its contribution to the
    outcome is controlled by *covariate_effect*.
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


class TestDIDModelFitFromStudy(TestCase):
    """`fit(study=...)` must reproduce the legacy `fit()` exactly."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-06")
        self.df_treated = _make_panel(
            n_units=3,
            n_periods=10,
            treatment_period=5,
            treated=True,
            treatment_effect=1.0,
            seed=42,
        )
        self.df_donor = _make_panel(
            n_units=5,
            n_periods=10,
            treatment_period=5,
            treated=False,
            seed=99,
        )

    def _make_model(self) -> DIDModel:
        return DIDModel(verbose=False, do_backdating=False)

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

    @patch.object(did_model, "vprint")
    @patch.object(did_model, "print_df")
    def test_study_path_matches_legacy(
        self, _mock_print_df: MagicMock, _mock_vprint: MagicMock
    ) -> None:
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
            from_study.main_results["estimated_effects"],
            legacy.main_results["estimated_effects"],
        )

    @patch.object(did_model, "vprint")
    @patch.object(did_model, "print_df")
    def test_study_and_legacy_args_are_mutually_exclusive(
        self, _mock_print_df: MagicMock, _mock_vprint: MagicMock
    ) -> None:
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

    @patch.object(did_model, "vprint")
    @patch.object(did_model, "print_df")
    def test_incomplete_legacy_args_raise(
        self, _mock_print_df: MagicMock, _mock_vprint: MagicMock
    ) -> None:
        """Omitting required legacy args without `study=` is rejected."""
        with self.assertRaisesRegex(ValueError, "Legacy fit requires"):
            self._make_model().fit(df_treated=self.df_treated)


class TestDIDModelCovariates(TestCase):
    """Verify that DIDModel accepts covariates for interface compatibility
    and runs correctly with and without them."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-06")
        self.df_treated = _make_panel(
            n_units=3,
            n_periods=10,
            treatment_period=5,
            treated=True,
            covariate_effect=2.0,
            treatment_effect=1.0,
            seed=42,
        )
        self.df_donor = _make_panel(
            n_units=5,
            n_periods=10,
            treatment_period=5,
            treated=False,
            covariate_effect=2.0,
            seed=99,
        )

    @patch.object(did_model, "vprint")
    @patch.object(did_model, "print_df")
    def test_fit_with_covariates_succeeds(
        self, _mock_print_df: MagicMock, _mock_vprint: MagicMock
    ) -> None:
        """Covariates are accepted for interface compatibility but not used."""
        model = DIDModel(verbose=False, do_backdating=False)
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
        # pyrefly: ignore [missing-attribute]
        self.assertFalse(model.event_study_results.empty)

    @patch.object(did_model, "vprint")
    @patch.object(did_model, "print_df")
    def test_fit_without_covariates_still_works(
        self, _mock_print_df: MagicMock, _mock_vprint: MagicMock
    ) -> None:
        """Fitting with an empty covariate list (the common case) should still work."""
        model = DIDModel(verbose=False, do_backdating=False)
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


class TestDIDResult(TestCase):
    """result() works on DID too (no inference_comparison surface),
    and collate_results() is the wide export folded through result().to_frame()."""

    def setUp(self) -> None:
        self.treatment_ds = pd.Timestamp("2024-01-06")
        self.df_treated = _make_panel(
            n_units=3,
            n_periods=10,
            treatment_period=5,
            treated=True,
            treatment_effect=1.0,
            seed=42,
        )
        self.df_donor = _make_panel(
            n_units=5, n_periods=10, treatment_period=5, treated=False, seed=99
        )

    def _fit(self) -> DIDModel:
        model = DIDModel(verbose=False, do_backdating=False)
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

    @patch.object(did_model, "vprint")
    @patch.object(did_model, "print_df")
    def test_result_on_did(self, *_mocks: MagicMock) -> None:
        model = self._fit()
        r = model.result()
        self.assertFalse(pd.isna(r.att))
        # DID has no `inference=` surface, so no headline engine label.
        self.assertEqual(r.method, "")
        self.assertTrue(r.comparison.empty)
        # collate_results() is the wide export, folded through result().to_frame().
        pd.testing.assert_frame_equal(r.to_frame(), model.collate_results())

    @patch.object(did_model, "vprint")
    @patch.object(did_model, "print_df")
    def test_effects_column_order(self, *_mocks: MagicMock) -> None:
        """DID hand-builds this frame, so nothing else keeps it in the shared
        column order. `Estimate` first is load-bearing: `FitResult._effect`
        reads it positionally."""
        model = self._fit()
        self.assertEqual(
            list(model.main_results[KEY_ESTIMATED_EFFECTS].columns),
            [
                COL_ESTIMATE,
                ci_col(model.confidence_level, "Lower", model.ci_tails),
                ci_col(model.confidence_level, "Upper", model.ci_tails),
                COL_SE,
                COL_P_VALUE,
            ],
        )

    @patch.object(did_model, "vprint")
    @patch.object(did_model, "print_df")
    def test_result_before_fit_raises(self, *_mocks: MagicMock) -> None:
        with self.assertRaisesRegex(AttributeError, "result"):
            DIDModel(verbose=False).result()


class TestDIDBackdatingFailureWarns(TestCase):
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
        model = DIDModel(verbose=False, do_backdating=True, backdating_test_split=0.001)
        with self.assertWarnsRegex(
            SCMToolsWarning, f"^{_PACKAGE_TAG}: Backdating failed"
        ):
            model.fit(study=study)
        self.assertIn(KEY_ESTIMATED_EFFECTS, model.main_results)
        self.assertEqual(model.backdating_results, {})
