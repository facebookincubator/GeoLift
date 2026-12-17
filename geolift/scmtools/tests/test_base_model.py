# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import math
import warnings
from types import SimpleNamespace
from typing import ClassVar, get_args
from unittest import TestCase
from unittest.mock import MagicMock, patch

import pandas as pd

from ..methods.asc_model import ASCModel
from ..methods.base import SCMBase, SCMToolsModel
from ..methods.did_model import DIDModel
from ..methods.fit_result import FitResult
from ..methods.gsdid_model import GSDIDModel
from ..methods.mean2_model import Mean2Model
from ..methods.regularized import RegularizedSCModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..methods.staggered_did_model import StaggeredDIDModel
from ..selection.cv._common import build_model, ModelName
from ..utils import plots
from ..utils.constants import (
    AVERAGE_EFFECT,
    ci_col,
    COL_P_VALUE,
    COL_SE,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_PSEUDO_TREATMENT_DS,
    KEY_TIME_WEIGHTS,
    KEY_UNIT_WEIGHTS,
    RELATIVE_EFFECT,
    TREATED_COL,
)


class _ConcreteSCMBase(SCMBase):
    """Minimal concrete subclass used by tests that need to instantiate
    ``SCMBase`` directly. ``SCMBase`` is abstract (``_refit_with_pseudo_treated``
    is ``@abstractmethod``); this shim provides the missing override without
    importing the full SCModel / SDIDModel machinery."""

    _estimator_label: ClassVar[str] = "Stub"

    def _refit_with_pseudo_treated(
        self,
        donor_subset: list[str],
        *,
        include_treated_as_donor: bool = False,
    ) -> dict[str, object]:
        return {}


def _label_a_fitted_shape(
    model: SCMToolsModel,
    *,
    n_treated: int = 1,
    n_donors: int = 2,
    covariates: list[str] | None = None,
) -> None:
    """Give `model` the panel shape `_method_line` reads, so a plot body
    can render its title without a real fit."""
    model.n_treated_units = n_treated
    model.n_donors = n_donors
    model.covariates = covariates or []


class WarmStartContractTest(TestCase):
    def test_models_without_tuning_parameters_return_receiver(self) -> None:
        for model_type in (SCMToolsModel, SCModel, DIDModel):
            with self.subTest(model=model_type.__name__):
                source = model_type(verbose=False)
                receiver = model_type(verbose=False)
                self.assertIs(receiver.warm_start_from(source), receiver)
                self.assertFalse(receiver.main_results)
                self.assertFalse(source.main_results)

    def test_rejects_different_estimator_types(self) -> None:
        with self.assertRaisesRegex(TypeError, "same estimator type"):
            SCModel(verbose=False).warm_start_from(ASCModel(verbose=False))

    def test_rejects_unresolved_parameters(self) -> None:
        for model_type in (ASCModel, RegularizedSCModel, SDIDModel, GSDIDModel):
            with self.subTest(model=model_type.__name__):
                with self.assertRaisesRegex(ValueError, "resolved"):
                    model_type(verbose=False).warm_start_from(model_type(verbose=False))


class TestSCMToolsModelInit(TestCase):
    """Verify SCMToolsModel constructor sets default and custom parameter values
    correctly."""

    def test_default_params(self) -> None:
        """Default construction should set confidence_level=0.95, decimals=4,
        verbose=True, do_backdating=True, backdating_test_split=0.3, and
        empty result dicts."""
        model = SCMToolsModel()
        self.assertEqual(model.confidence_level, 0.95)
        self.assertEqual(model.decimals, 4)
        self.assertTrue(model.verbose)
        self.assertTrue(model.do_backdating)
        self.assertAlmostEqual(model.backdating_test_split, 0.3)
        self.assertEqual(model.main_results, {})
        self.assertEqual(model.backdating_results, {})

    def test_custom_params(self) -> None:
        """Custom parameter values should override the defaults."""
        model = SCMToolsModel(
            confidence_level=0.99,
            do_backdating=False,
            backdating_test_split=0.5,
            decimals=2,
            verbose=False,
        )
        self.assertEqual(model.confidence_level, 0.99)
        self.assertFalse(model.do_backdating)
        self.assertAlmostEqual(model.backdating_test_split, 0.5)
        self.assertEqual(model.decimals, 2)
        self.assertFalse(model.verbose)


class TestSCMToolsModelProperties(TestCase):
    """Verify that model properties (n_donors, outcome_var, etc.) raise
    AttributeError before fit() is called and are accessible after being set."""

    def test_properties_raise_before_fit(self) -> None:
        """Accessing model properties before fitting should raise
        AttributeError for each property."""
        model = SCMToolsModel()
        properties = [
            "n_donors",
            "n_treated_units",
            "outcome_var",
            "covariates",
            "date_var",
            "treatment_ds",
            "unit_id_var",
            "treatment_ds_var",
        ]
        for prop in properties:
            with self.assertRaises(AttributeError, msg=f"{prop} should raise"):
                getattr(model, prop)

    def test_properties_accessible_after_set(self) -> None:
        """After manually setting property values, they should be readable."""
        model = SCMToolsModel()
        model.n_donors = 10
        model.n_treated_units = 1
        model.outcome_var = "outcome"
        model.covariates = ["cov1"]
        model.date_var = "ds"
        # pyrefly: ignore [bad-argument-type]
        model.treatment_ds = pd.Timestamp("2024-01-01")
        model.unit_id_var = "unit_id"
        model.treatment_ds_var = "treatment_date"

        self.assertEqual(model.n_donors, 10)
        self.assertEqual(model.n_treated_units, 1)
        self.assertEqual(model.outcome_var, "outcome")
        self.assertEqual(model.covariates, ["cov1"])
        self.assertEqual(model.date_var, "ds")
        self.assertEqual(model.treatment_ds, pd.Timestamp("2024-01-01"))
        self.assertEqual(model.unit_id_var, "unit_id")
        self.assertEqual(model.treatment_ds_var, "treatment_date")


class TestStoreParameters(TestCase):
    """Verify _store_parameters() persists fit-time configuration (outcome var,
    covariates, date var, unit ID, treatment date) on the model instance."""

    def test_store_parameters(self) -> None:
        """Stored parameters should be retrievable via model properties."""
        model = SCMToolsModel()
        model._store_parameters(
            outcome_var="y",
            covariates=["x1", "x2"],
            date_var="ds",
            unit_id_var="unit",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-06-01"),
        )
        self.assertEqual(model.outcome_var, "y")
        self.assertEqual(model.covariates, ["x1", "x2"])
        self.assertEqual(model.date_var, "ds")
        self.assertEqual(model.unit_id_var, "unit")
        self.assertEqual(model.treatment_ds, pd.Timestamp("2024-06-01"))

    def test_store_parameters_with_treatment_ds_var(self) -> None:
        """When a treatment_ds_var column name is provided, it should be stored
        on the internal _treatment_ds_var attribute."""
        model = SCMToolsModel()
        model._store_parameters(
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit",
            treatment_ds_var="treatment_date_col",
        )
        self.assertEqual(model._treatment_ds_var, "treatment_date_col")


class TestSCMBaseInit(TestCase):
    """Verify SCMBase constructor sets SCM-specific defaults (optimization
    library, solver, placebo analysis flags)."""

    def test_default_scm_params(self) -> None:
        """Default SCMBase should use scipy/SLSQP, print weights, and enable
        placebo analysis."""
        model = _ConcreteSCMBase()
        self.assertEqual(model.optimization_library, "scipy")
        self.assertEqual(model.scipy_solver, "SLSQP")
        self.assertTrue(model.print_weights)
        self.assertTrue(model.do_placebo_analysis)
        self.assertEqual(model.placebo_results, {})

    def test_normalization_parameters_raises_before_fit(self) -> None:
        """Accessing normalization_parameters before fit should raise
        AttributeError."""
        model = _ConcreteSCMBase()
        with self.assertRaises(AttributeError):
            _ = model.normalization_parameters


class TestSCMBasePostFitProperties(TestCase):
    """Verify the post-fit wide-matrix and weight properties on SCMBase that
    are consumed by the inference classes: pre-fit access raises
    AttributeError; post-fit access returns the persisted value."""

    def test_wide_matrix_properties_raise_before_fit(self) -> None:
        """`df_all_periods`, `df_pre_period`, `df_all_periods_long` should
        all raise AttributeError before fit (or before they're assigned)."""
        model = _ConcreteSCMBase()
        for prop in ("df_all_periods", "df_pre_period", "df_all_periods_long"):
            with self.assertRaisesRegex(
                AttributeError, prop, msg=f"{prop} should raise"
            ):
                getattr(model, prop)

    def test_wide_matrix_properties_readable_after_set(self) -> None:
        """After assigning the backing fields via the setters, the properties
        should return the assigned DataFrame."""
        model = _ConcreteSCMBase()
        all_periods = pd.DataFrame({"y": [1, 2, 3]})
        pre_period = pd.DataFrame({"y": [1, 2]})
        all_periods_long = pd.DataFrame({"unit": ["a", "b"], "y": [1, 2]})
        model.df_all_periods = all_periods
        model.df_pre_period = pre_period
        model.df_all_periods_long = all_periods_long
        pd.testing.assert_frame_equal(model.df_all_periods, all_periods)
        pd.testing.assert_frame_equal(model.df_pre_period, pre_period)
        pd.testing.assert_frame_equal(model.df_all_periods_long, all_periods_long)

    def test_weights_properties_raise_before_fit(self) -> None:
        """`unit_weights` and `time_weights` should raise AttributeError when
        `main_results` is empty (pre-fit)."""
        model = _ConcreteSCMBase()
        with self.assertRaisesRegex(AttributeError, "unit_weights"):
            _ = model.unit_weights
        with self.assertRaisesRegex(AttributeError, "time_weights"):
            _ = model.time_weights

    def test_unit_weights_delegates_to_main_results(self) -> None:
        """All SCMTools estimators store unit weights under `KEY_UNIT_WEIGHTS`;
        the property should return that value."""
        model = _ConcreteSCMBase()
        weights = pd.Series([0.4, 0.6], index=["d1", "d2"])
        model.main_results = {KEY_UNIT_WEIGHTS: weights}
        pd.testing.assert_series_equal(model.unit_weights, weights)

    def test_time_weights_delegates_to_main_results(self) -> None:
        """When `KEY_TIME_WEIGHTS` is present on `main_results`, the property
        should return that value."""
        model = _ConcreteSCMBase()
        weights = pd.Series([0.3, 0.7])
        model.main_results = {KEY_TIME_WEIGHTS: weights}
        pd.testing.assert_series_equal(model.time_weights, weights)

    def test_time_weights_raises_for_sc_style_estimator(self) -> None:
        """SC-style fits don't produce time weights; even with a populated
        `main_results` (unit weights only), accessing `time_weights` should
        raise with a message that distinguishes "not-applicable" from
        "not-fitted-yet"."""
        model = _ConcreteSCMBase()
        model.main_results = {
            KEY_UNIT_WEIGHTS: pd.Series([0.5, 0.5], index=["d1", "d2"])
        }
        with self.assertRaisesRegex(AttributeError, "does not produce time weights"):
            _ = model.time_weights


class TestValidateLibraryAndSolver(TestCase):
    """Verify _validate_library_and_solver() accepts valid optimization library
    and solver combinations and rejects invalid ones."""

    def test_valid_library_and_solver(self) -> None:
        """scipy with SLSQP should be accepted without error."""
        model = _ConcreteSCMBase(optimization_library="scipy", scipy_solver="SLSQP")
        model._validate_library_and_solver()  # Should not raise

    def test_valid_cvxpy(self) -> None:
        """cvxpy should be accepted as a valid optimization library."""
        model = _ConcreteSCMBase(optimization_library="cvxpy", scipy_solver="SLSQP")
        model._validate_library_and_solver()  # Should not raise

    def test_invalid_library_raises(self) -> None:
        """An unrecognized optimization library should raise ValueError."""
        model = _ConcreteSCMBase(optimization_library="invalid_lib")
        with self.assertRaises(ValueError):
            model._validate_library_and_solver()

    def test_invalid_solver_raises(self) -> None:
        """An unrecognized scipy solver should raise ValueError."""
        model = _ConcreteSCMBase(scipy_solver="invalid_solver")
        with self.assertRaises(ValueError):
            model._validate_library_and_solver()


class TestLegacyFitUnitInBothFrames(TestCase):
    """The deprecated frame-based `fit` rejects a unit that is in both
    `df_treated` and `df_donor`, for every model that takes that path, before
    any fitting."""

    def test_unit_in_both_frames_raises(self) -> None:
        dates = pd.date_range("2024-01-01", periods=4)
        df_treated = pd.DataFrame({"ds": dates, "unit": "a", "y": 1.0})
        df_donor = pd.concat(
            [pd.DataFrame({"ds": dates, "unit": u, "y": 2.0}) for u in ("a", "b")]
        )
        for model in (
            SCModel(verbose=False),
            ASCModel(verbose=False),
            RegularizedSCModel(verbose=False),
            SDIDModel(verbose=False),
            GSDIDModel(verbose=False),
            DIDModel(verbose=False),
            Mean2Model(verbose=False),
        ):
            with self.subTest(model=type(model).__name__):
                with patch.object(
                    type(model), "_fit_from_frames", autospec=True
                ) as fit_from_frames:
                    with self.assertRaisesRegex(
                        ValueError,
                        r"Units in both df_treated and df_donor: 'a'\. Each unit "
                        r"must be either treated or a donor\.",
                    ):
                        model.fit(
                            df_treated=df_treated,
                            df_donor=df_donor,
                            outcome_var="y",
                            covariates=[],
                            date_var="ds",
                            unit_id_var="unit",
                            treatment_ds=dates[2],
                        )
                fit_from_frames.assert_not_called()

    def test_more_than_five_units_are_counted(self) -> None:
        dates = pd.date_range("2024-01-01", periods=4)
        units = [f"u{i}" for i in range(7)]
        frame = pd.concat(
            [pd.DataFrame({"ds": dates, "unit": u, "y": 1.0}) for u in units]
        )
        with self.assertRaisesRegex(
            ValueError, r": 'u0', 'u1', 'u2', 'u3', 'u4' and 2 more\."
        ):
            SCModel(verbose=False).fit(
                df_treated=frame,
                df_donor=frame,
                outcome_var="y",
                covariates=[],
                date_var="ds",
                unit_id_var="unit",
                treatment_ds=dates[2],
            )


class TestValidateInputs(TestCase):
    """Verify _validate_inputs() validates the treated and donor DataFrames,
    ensures required columns exist, resolves the treatment date (from a direct
    value or a column), and rejects ambiguous or missing treatment dates."""

    def test_valid_inputs(self) -> None:
        """Valid DataFrames with matching columns should return the treatment
        date as a Timestamp."""
        model = _ConcreteSCMBase()
        df_treated = pd.DataFrame({"ds": [1, 2], "outcome": [10, 20]})
        df_donor = pd.DataFrame({"ds": [1, 2], "outcome": [5, 15]})
        result = model._validate_inputs(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="outcome",
            date_var="ds",
            treatment_ds_var=None,
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-01"),
        )
        self.assertEqual(result, pd.Timestamp("2024-01-01"))

    def test_no_treatment_date_raises(self) -> None:
        """Omitting both treatment_ds and treatment_ds_var should raise
        ValueError."""
        model = _ConcreteSCMBase()
        df = pd.DataFrame({"ds": [1], "outcome": [1]})
        with self.assertRaises(ValueError):
            model._validate_inputs(
                df_treated=df,
                df_donor=df,
                outcome_var="outcome",
                date_var="ds",
                treatment_ds_var=None,
                treatment_ds=None,
            )

    def test_missing_outcome_var_raises(self) -> None:
        """When the outcome column is missing from the donor DataFrame,
        ValueError should be raised."""
        model = _ConcreteSCMBase()
        df_treated = pd.DataFrame({"ds": [1], "outcome": [1]})
        df_donor = pd.DataFrame({"ds": [1], "value": [1]})
        with self.assertRaises(ValueError):
            model._validate_inputs(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="outcome",
                date_var="ds",
                treatment_ds_var=None,
                # pyrefly: ignore [bad-argument-type]
                treatment_ds=pd.Timestamp("2024-01-01"),
            )

    def test_missing_date_var_raises(self) -> None:
        """When the date column is missing from the donor DataFrame,
        ValueError should be raised."""
        model = _ConcreteSCMBase()
        df_treated = pd.DataFrame({"ds": [1], "outcome": [1]})
        df_donor = pd.DataFrame({"date": [1], "outcome": [1]})
        with self.assertRaises(ValueError):
            model._validate_inputs(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="outcome",
                date_var="ds",
                treatment_ds_var=None,
                # pyrefly: ignore [bad-argument-type]
                treatment_ds=pd.Timestamp("2024-01-01"),
            )

    def test_treatment_ds_from_column(self) -> None:
        """When treatment_ds_var points to a column with a single unique date,
        that date should be returned as the treatment Timestamp."""
        model = _ConcreteSCMBase()
        df_treated = pd.DataFrame(
            {
                "ds": [1, 2],
                "outcome": [10, 20],
                "treat_date": [pd.Timestamp("2024-03-01"), pd.Timestamp("2024-03-01")],
            }
        )
        df_donor = pd.DataFrame({"ds": [1, 2], "outcome": [5, 15]})
        result = model._validate_inputs(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="outcome",
            date_var="ds",
            treatment_ds_var="treat_date",
            treatment_ds=None,
        )
        self.assertEqual(result, pd.Timestamp("2024-03-01"))

    def test_multiple_treatment_dates_raises(self) -> None:
        """When treatment_ds_var column contains multiple distinct dates,
        ValueError should be raised (ambiguous treatment date)."""
        model = _ConcreteSCMBase()
        df_treated = pd.DataFrame(
            {
                "ds": [1, 2],
                "outcome": [10, 20],
                "treat_date": [pd.Timestamp("2024-03-01"), pd.Timestamp("2024-04-01")],
            }
        )
        df_donor = pd.DataFrame({"ds": [1, 2], "outcome": [5, 15]})
        with self.assertRaises(ValueError):
            model._validate_inputs(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="outcome",
                date_var="ds",
                treatment_ds_var="treat_date",
                treatment_ds=None,
            )

    def test_string_treatment_ds_converted(self) -> None:
        """A string treatment_ds should be automatically converted to a
        pd.Timestamp."""
        model = _ConcreteSCMBase()
        df = pd.DataFrame({"ds": [1], "outcome": [1]})
        result = model._validate_inputs(
            df_treated=df,
            df_donor=df,
            outcome_var="outcome",
            date_var="ds",
            treatment_ds_var=None,
            # pyre-ignore[6]: Testing runtime str-to-Timestamp coercion
            treatment_ds="2024-01-15",
        )
        self.assertIsInstance(result, pd.Timestamp)
        self.assertEqual(result, pd.Timestamp("2024-01-15"))


class TestSCMBasePredictResiduals(TestCase):
    """Verify the `predict()` / `residuals()` methods on `SCMBase`. Both are
    cache lookups against `main_results[KEY_PREDICTED]` and `KEY_OBSERVED`;
    they raise `AttributeError` with `_NOT_FITTED_MSG` before fit."""

    def test_predict_raises_before_fit(self) -> None:
        model = _ConcreteSCMBase()
        with self.assertRaisesRegex(AttributeError, "predict"):
            model.predict()

    def test_residuals_raises_before_fit(self) -> None:
        model = _ConcreteSCMBase()
        with self.assertRaisesRegex(AttributeError, "residuals"):
            model.residuals()

    def test_predict_returns_main_results_predicted(self) -> None:
        model = _ConcreteSCMBase()
        predicted_df = pd.DataFrame({"y": [1.0, 2.0, 3.0]})
        model.main_results = {KEY_PREDICTED: predicted_df}
        result = model.predict()
        pd.testing.assert_frame_equal(result, predicted_df)

    def test_residuals_returns_observed_minus_predicted(self) -> None:
        model = _ConcreteSCMBase()
        observed_df = pd.DataFrame({"y": [10.0, 20.0, 30.0]})
        predicted_df = pd.DataFrame({"y": [1.0, 2.0, 3.0]})
        model.main_results = {
            KEY_OBSERVED: observed_df,
            KEY_PREDICTED: predicted_df,
        }
        result = model.residuals()
        pd.testing.assert_frame_equal(result, pd.DataFrame({"y": [9.0, 18.0, 27.0]}))


class TestBoundsToCiFrame(TestCase):
    """`_bounds_to_ci_frame` adapts a `compute_bounds` dict into the 2-row
    (AVERAGE_EFFECT, RELATIVE_EFFECT) CI frame consumed by the headline /
    collate / plotting / comparison paths."""

    def test_clt_bounds_full_row(self) -> None:
        """A CLT-style dict (value + se + df) yields lower/upper/SE and a
        Student-t p-value on AVERAGE_EFFECT; RELATIVE_EFFECT divides the
        outcome-scale fields by |avg_predicted| but copies the p-value."""
        model = _ConcreteSCMBase(confidence_level=0.9)
        lo, hi = ci_col(0.9, "Lower"), ci_col(0.9, "Upper")
        bounds = {
            "value": -10.0,
            "lower_ci": -22.0,
            "upper_ci": 2.0,
            "se": 6.0,
            "df": 37,
        }
        frame = model._bounds_to_ci_frame(bounds, avg_predicted=73.0)
        self.assertEqual(list(frame.index), [AVERAGE_EFFECT, RELATIVE_EFFECT])
        self.assertEqual(list(frame.columns), [lo, hi, COL_SE, COL_P_VALUE])
        self.assertAlmostEqual(frame.loc[AVERAGE_EFFECT, lo], -22.0)
        self.assertAlmostEqual(frame.loc[AVERAGE_EFFECT, hi], 2.0)
        self.assertAlmostEqual(frame.loc[AVERAGE_EFFECT, COL_SE], 6.0)
        # RELATIVE row = AVERAGE / |avg_predicted| on the outcome-scale fields.
        self.assertAlmostEqual(frame.loc[RELATIVE_EFFECT, lo], -22.0 / 73.0)
        self.assertAlmostEqual(frame.loc[RELATIVE_EFFECT, hi], 2.0 / 73.0)
        self.assertAlmostEqual(frame.loc[RELATIVE_EFFECT, COL_SE], 6.0 / 73.0)
        # p-value is a probability: finite, in [0, 1], and copied to RELATIVE.
        p = frame.loc[AVERAGE_EFFECT, COL_P_VALUE]
        self.assertTrue(0.0 <= p <= 1.0)
        self.assertAlmostEqual(frame.loc[RELATIVE_EFFECT, COL_P_VALUE], p)

    def test_inversion_bounds_no_se_or_pvalue(self) -> None:
        """A test-inversion dict (no se/df) yields NaN SE and NaN p-value but
        still divides the CI bounds for the RELATIVE row."""
        model = _ConcreteSCMBase(confidence_level=0.9)
        lo, hi = ci_col(0.9, "Lower"), ci_col(0.9, "Upper")
        bounds = {
            "value": -10.0,
            "lower_ci": -19.0,
            "upper_ci": -1.5,
            "method": "inversion",
        }
        frame = model._bounds_to_ci_frame(bounds, avg_predicted=73.0)
        self.assertTrue(math.isnan(frame.loc[AVERAGE_EFFECT, COL_SE]))
        self.assertTrue(math.isnan(frame.loc[AVERAGE_EFFECT, COL_P_VALUE]))
        self.assertAlmostEqual(frame.loc[AVERAGE_EFFECT, lo], -19.0)
        self.assertAlmostEqual(frame.loc[RELATIVE_EFFECT, hi], -1.5 / 73.0)

    def test_none_bound_becomes_nan(self) -> None:
        """An unbounded inversion side (`None`) is coerced to NaN so the frame
        stays purely numeric for the float consumers."""
        model = _ConcreteSCMBase(confidence_level=0.9)
        lo, hi = ci_col(0.9, "Lower"), ci_col(0.9, "Upper")
        bounds = {"value": -10.0, "lower_ci": None, "upper_ci": -1.5}
        frame = model._bounds_to_ci_frame(bounds, avg_predicted=73.0)
        self.assertTrue(math.isnan(frame.loc[AVERAGE_EFFECT, lo]))
        self.assertTrue(math.isnan(frame.loc[RELATIVE_EFFECT, lo]))
        self.assertAlmostEqual(frame.loc[AVERAGE_EFFECT, hi], -1.5)

    def test_non_positive_avg_predicted_makes_relative_nan(self) -> None:
        """Non-positive baseline -> RELATIVE_EFFECT NaN; AVERAGE_EFFECT intact."""
        model = _ConcreteSCMBase(confidence_level=0.9)
        lo, hi = ci_col(0.9, "Lower"), ci_col(0.9, "Upper")
        bounds = {
            "value": -10.0,
            "lower_ci": -22.0,
            "upper_ci": 2.0,
            "se": 6.0,
            "df": 37,
        }
        for bad_baseline in (-5.0, 0.0):
            with warnings.catch_warnings(record=True) as w:
                warnings.simplefilter("always")
                frame = model._bounds_to_ci_frame(bounds, avg_predicted=bad_baseline)
                self.assertAlmostEqual(frame.loc[AVERAGE_EFFECT, lo], -22.0)
                self.assertAlmostEqual(frame.loc[AVERAGE_EFFECT, hi], 2.0)
                self.assertAlmostEqual(frame.loc[AVERAGE_EFFECT, COL_SE], 6.0)
                self.assertTrue(math.isnan(frame.loc[RELATIVE_EFFECT, lo]))
                self.assertTrue(math.isnan(frame.loc[RELATIVE_EFFECT, hi]))
                self.assertTrue(math.isnan(frame.loc[RELATIVE_EFFECT, COL_SE]))
                # p-value is copied (not divided), stays finite.
                p = frame.loc[AVERAGE_EFFECT, COL_P_VALUE]
                self.assertTrue(0.0 <= p <= 1.0)
                self.assertAlmostEqual(frame.loc[RELATIVE_EFFECT, COL_P_VALUE], p)
                self.assertTrue(any(issubclass(x.category, RuntimeWarning) for x in w))


class TestFitResult(TestCase):
    """`FitResult` is the typed snapshot returned by `SCMToolsModel.result()`.
    These cover the headline logic over a minimal model with set attributes; the
    end-to-end `result()` wiring is covered in test_sc_model."""

    def _mk(
        self,
        lower: float,
        upper: float,
        se: float = float("nan"),
        p: float = float("nan"),
        method: str = "placebo",
        ci_method: str = "inversion",
    ) -> FitResult:
        model = _ConcreteSCMBase(confidence_level=0.9)
        lo, hi = ci_col(0.9, "Lower"), ci_col(0.9, "Upper")
        model.main_results = {
            KEY_ESTIMATED_EFFECTS: pd.DataFrame(
                {"y": [-10.0, -0.14]}, index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT])
            )
        }
        model.cis_for_main_effects = pd.DataFrame(
            {lo: [lower], hi: [upper], COL_SE: [se], COL_P_VALUE: [p]},
            index=pd.Index([AVERAGE_EFFECT]),
        )
        model.inference_comparison = (
            pd.DataFrame([{"method": method, "ci_method": ci_method}])
            if method
            else pd.DataFrame()
        )
        return model.result()

    def test_scalars_and_tables(self) -> None:
        r = self._mk(-19.0, -1.5, se=6.0, p=0.04)
        self.assertAlmostEqual(r.att, -10.0)
        self.assertAlmostEqual(r.relative_att, -0.14)
        self.assertEqual(r.ci, (-19.0, -1.5))
        se, p_value = r.se, r.p_value
        assert se is not None and p_value is not None  # narrow Optional for pyre
        self.assertAlmostEqual(se, 6.0)
        self.assertAlmostEqual(p_value, 0.04)
        self.assertEqual(r.method, "placebo")
        self.assertEqual(r.ci_method, "inversion")

    def test_se_pvalue_none_when_absent(self) -> None:
        r = self._mk(-19.0, -1.5)  # NaN se/p (inversion)
        self.assertIsNone(r.se)
        self.assertIsNone(r.p_value)

    def _mk_with_relative(
        self,
        avg_lower: float,
        avg_upper: float,
        avg_se: float,
        denom: float,
    ) -> FitResult:
        """Builder whose CI frame carries both an `AVERAGE_EFFECT` and a
        `RELATIVE_EFFECT` row, as `_bounds_to_ci_frame` produces for SC/SDID
        (the relative row is the average row rescaled by `denom`)."""
        model = _ConcreteSCMBase(confidence_level=0.9)
        lo, hi = ci_col(0.9, "Lower"), ci_col(0.9, "Upper")
        model.main_results = {
            KEY_ESTIMATED_EFFECTS: pd.DataFrame(
                {"y": [-10.0, -0.14]}, index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT])
            )
        }
        model.cis_for_main_effects = pd.DataFrame(
            {
                lo: [avg_lower, avg_lower / denom],
                hi: [avg_upper, avg_upper / denom],
                COL_SE: [avg_se, avg_se / denom],
                COL_P_VALUE: [0.04, 0.04],
            },
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        )
        return model.result()

    def test_relative_ci_se_read_relative_row(self) -> None:
        r = self._mk_with_relative(-19.0, -1.5, avg_se=6.0, denom=70.0)
        self.assertAlmostEqual(r.relative_lower_ci, -19.0 / 70.0)
        self.assertAlmostEqual(r.relative_upper_ci, -1.5 / 70.0)
        self.assertEqual(r.relative_ci, (-19.0 / 70.0, -1.5 / 70.0))
        rel_se = r.relative_se
        assert rel_se is not None  # narrow Optional for pyre
        self.assertAlmostEqual(rel_se, 6.0 / 70.0)
        # The average-scale accessors are unchanged by the extra row.
        self.assertEqual(r.ci, (-19.0, -1.5))

    def test_relative_ci_se_nan_when_no_relative_row(self) -> None:
        # `_mk` builds an average-only CI frame (the DID/Staggered shape).
        r = self._mk(-19.0, -1.5, se=6.0, p=0.04)
        self.assertTrue(math.isnan(r.relative_lower_ci))
        self.assertTrue(math.isnan(r.relative_upper_ci))
        self.assertIsNone(r.relative_se)

    def test_significant_when_ci_excludes_zero(self) -> None:
        self.assertTrue(self._mk(-19.0, -1.5).is_significant)
        self.assertTrue(self._mk(1.5, 19.0).is_significant)

    def test_not_significant_when_ci_straddles_zero(self) -> None:
        self.assertFalse(self._mk(-19.0, 2.0).is_significant)

    def test_nan_bound_without_p_value_is_not_assessed(self) -> None:
        self.assertIsNone(self._mk(float("nan"), -1.5).is_significant)

    def test_summary_has_att_ci_engine_and_verdict(self) -> None:
        s = self._mk(-19.0, -1.5).summary()
        self.assertIn("ATT = -10.0000", s)
        self.assertIn("placebo/inversion", s)
        self.assertTrue(s.endswith("  significant"), s)
        self.assertTrue(self._mk(-19.0, 2.0).summary().endswith("  not significant"))

    def test_no_inference_summary(self) -> None:
        r = self._mk(float("nan"), float("nan"), method="")
        self.assertEqual(r.method, "")
        self.assertIn("no inference", r.summary())

    def test_without_bounds_the_p_value_decides(self) -> None:
        nan = float("nan")
        for p, expected, verdict in (
            (0.03, True, "significant (p = 0.03)"),
            (0.4, False, "not significant (p = 0.4)"),
            # Rejection is strict, and `1 - 0.9` is just below 0.1 in float64.
            (0.1, False, "not significant (p = 0.1)"),
            (1.0 - 0.9, False, "not significant (p = 0.1)"),
            (nan, None, "significance not assessed"),
        ):
            with self.subTest(p=p):
                r = self._mk(nan, nan, p=p)
                self.assertIs(r.is_significant, expected)
                self.assertTrue(r.summary().endswith(f"  {verdict}"), r.summary())
                self.assertIn("  no 90% CI  ", r.summary())


class TestSCMBaseHelperBranches(TestCase):
    """Defensive / guard branches on SCMBase helpers that the main-fit suites
    don't reach (the panels there are well-formed and the inference specs are
    distinct and recognized)."""

    def test_placebo_sensitivity_only_empty_passthrough(self) -> None:
        model = _ConcreteSCMBase()
        self.assertEqual(model._placebo_sensitivity_only({}), {})

    def test_spec_valid_for_shape_unknown_engine_is_false(self) -> None:
        model = _ConcreteSCMBase()
        model.n_treated_units = 1
        # pyrefly: ignore [bad-argument-type]
        self.assertFalse(model._spec_valid_for_shape(SimpleNamespace(name="nope")))

    def test_ci_cell_nan_when_row_or_col_absent(self) -> None:
        frame = pd.DataFrame({"a": [1.0]})
        self.assertTrue(math.isnan(SCMBase._ci_cell(frame, row=0, col="missing")))
        self.assertTrue(math.isnan(SCMBase._ci_cell(frame, row="nope", col="a")))

    def test_build_inference_comparison_skips_empty_frames(self) -> None:
        """An empty CI frame is skipped; `results` of only-empties yields an
        empty, correctly-columned frame."""
        model = _ConcreteSCMBase(confidence_level=0.9)
        out = model._build_inference_comparison(
            # pyrefly: ignore [bad-argument-type]
            [
                (
                    SimpleNamespace(label="x", ci_method="clt"),
                    pd.DataFrame(),
                    "clt",
                    "two",
                )
            ]
        )
        self.assertEqual(len(out), 0)
        self.assertIn("method", out.columns)
        self.assertIn("ci_method", out.columns)


class TestSCMBaseNotImplementedHooks(TestCase):
    """The base `SCMBase` declares several refit / inference hooks as
    `NotImplementedError` stubs so the inference layer can `hasattr`-probe support
    without every estimator paying the cost. `_ConcreteSCMBase` overrides only
    `_refit_with_pseudo_treated`, so the rest still raise."""

    def test_default_inference_specs_raises(self) -> None:
        model = _ConcreteSCMBase()
        with self.assertRaises(NotImplementedError):
            model.default_inference_specs(1, 5)

    def test_impose_null_raises_on_enter(self) -> None:
        model = _ConcreteSCMBase()
        with self.assertRaises(NotImplementedError):
            with model._impose_null(0.0):
                pass

    def test_refit_main_raises(self) -> None:
        model = _ConcreteSCMBase()
        with self.assertRaises(NotImplementedError):
            model._refit_main()

    def test_refit_with_jackknife_loo_raises(self) -> None:
        model = _ConcreteSCMBase()
        with self.assertRaises(NotImplementedError):
            model._refit_with_jackknife_loo("d1")

    def test_refit_with_bootstrap_resample_raises(self) -> None:
        model = _ConcreteSCMBase()
        with self.assertRaises(NotImplementedError):
            model._refit_with_bootstrap_resample(["d1", "d2"])


class TestUnitWeightsAttributeError(TestCase):
    """`unit_weights` raises a distinct "does not produce unit weights" message
    when `main_results` is populated but lacks `KEY_UNIT_WEIGHTS` (vs the
    not-fitted-yet message when `main_results` is empty)."""

    def test_unit_weights_raises_when_key_absent_but_results_present(self) -> None:
        model = _ConcreteSCMBase()
        model.main_results = {KEY_PREDICTED: pd.DataFrame({"y": [1.0]})}
        with self.assertRaisesRegex(AttributeError, "does not produce unit weights"):
            _ = model.unit_weights


class TestIterationRunSingleColumnContract(TestCase):
    """The three per-iteration runners enforce a single-column contract on each
    of the `KEY_OBSERVED` / `KEY_PREDICTED` / `KEY_ESTIMATED_EFFECTS` frames
    returned by their refit hook, so a multi-column frame raises a loud
    `ValueError` instead of silently collapsing column identity downstream."""

    @staticmethod
    def _two_col_results() -> dict:
        two_col = pd.DataFrame({"a": [1.0], "b": [2.0]})
        return {
            KEY_OBSERVED: two_col,
            KEY_PREDICTED: two_col.copy(),
            KEY_ESTIMATED_EFFECTS: two_col.copy(),
        }

    def test_iteration_run_rejects_multi_column(self) -> None:
        model = _ConcreteSCMBase()
        model._refit_with_pseudo_treated = (
            lambda donor_subset,
            *,
            include_treated_as_donor=False: self._two_col_results()
        )
        with self.assertRaisesRegex(ValueError, "single-column contract"):
            model._iteration_run(["d1"], "iter0")

    def test_bootstrap_iteration_run_rejects_multi_column(self) -> None:
        model = _ConcreteSCMBase()
        model._refit_with_bootstrap_resample = (
            lambda resampled_ids: self._two_col_results()
        )
        with self.assertRaisesRegex(ValueError, "single-column contract"):
            model._bootstrap_iteration_run(["d1", "d2"], "iter0")

    def test_jackknife_iteration_run_rejects_multi_column(self) -> None:
        model = _ConcreteSCMBase()
        model._refit_with_jackknife_loo = lambda unit_to_drop: self._two_col_results()
        with self.assertRaisesRegex(ValueError, "single-column contract"):
            model._jackknife_iteration_run("d1", "iter0")


class TestComputeInferenceLabelCollision(TestCase):
    """`_compute_inference` uniquifies bounds-store keys on label collision so two
    specs sharing a label both keep an entry (instead of the second overwriting
    the first). The dedup loop appends an incrementing `#<i>` suffix."""

    def test_colliding_labels_both_retained(self) -> None:
        model = _ConcreteSCMBase(confidence_level=0.9)
        # pyrefly: ignore [bad-argument-type]
        model.treatment_ds = pd.Timestamp("2024-01-02")
        dates = pd.to_datetime(["2024-01-01", "2024-01-02", "2024-01-03"])
        observed = pd.DataFrame({TREATED_COL: [10.0, 12.0, 14.0]}, index=dates)
        effects = pd.DataFrame(
            {TREATED_COL: [-2.0, -0.1]},
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        )
        model.main_results = {KEY_OBSERVED: observed, KEY_ESTIMATED_EFFECTS: effects}

        bounds = {
            "value": -2.0,
            "lower_ci": -4.0,
            "upper_ci": 0.5,
            "method": "clt",
        }

        def _mk_spec() -> SimpleNamespace:
            return SimpleNamespace(
                name="placebo",
                label="placebo",
                ci_method="clt",
                run=lambda estimator, **extra: dict(bounds),
            )

        _, comparison, bounds_by_label, _ = model._compute_inference(
            [_mk_spec(), _mk_spec()]  # pyrefly: ignore [bad-argument-type]
        )
        self.assertEqual(len(bounds_by_label), 2)
        self.assertIn("placebo", bounds_by_label)
        self.assertTrue(any(k.startswith("placebo#") for k in bounds_by_label))
        # Both specs contribute rows to the comparison view (2 effects each).
        self.assertEqual(int((comparison["method"] == "placebo").sum()), 4)


# The `_resolve_plot_args` keys the plot helpers read.
_RESOLVED: dict[str, object] = {
    "method": "SC",
    "labels": None,
    "n_treated": 1,
    "aggregation": None,
}


class TestPlotResultsBodies(TestCase):
    """`_plot_backdating_results` / `_plot_placebo_results` early-return on empty
    result dicts; with minimal non-empty dicts they reach the plotting calls.
    The underlying `plot_*` functions are patched to no-ops so the bodies run
    without a rendering backend, and we assert each was invoked."""

    @patch.object(plots, "plot_observed_v_counterfactual")
    def test_plot_backdating_results_invokes_plot(self, mock_plot: MagicMock) -> None:
        model = _ConcreteSCMBase(confidence_level=0.9)
        # pyrefly: ignore [bad-argument-type]
        model.treatment_ds = pd.Timestamp("2024-01-02")
        dates = pd.to_datetime(["2024-01-01", "2024-01-02"])
        frame = pd.DataFrame({TREATED_COL: [1.0, 2.0]}, index=dates)
        model.backdating_results = {
            KEY_OBSERVED: frame,
            KEY_PREDICTED: frame.copy(),
            KEY_ESTIMATED_EFFECTS: pd.DataFrame(
                {TREATED_COL: [-1.0]}, index=pd.Index([AVERAGE_EFFECT])
            ),
            KEY_PSEUDO_TREATMENT_DS: pd.Timestamp("2024-01-02"),
        }
        _label_a_fitted_shape(model)
        model._plot_backdating_results(
            resolved=_RESOLVED,
            date_cadence="Day",
            outcome_label="y",
            date_label="ds",
            treated_label="T",
            print_effects=False,
            rolling_window=1,
            show_figures=False,
            save_figures=False,
            file_path=None,
            width=100,
            height=100,
            date_tick=None,
            date_tickformat=None,
            universal_font_size=10,
        )
        mock_plot.assert_called_once()

    @patch.object(plots, "plot_placebo_pointwise_effects")
    @patch.object(plots, "plot_placebo_estimated_effects")
    def test_plot_placebo_results_invokes_both_plots(
        self, mock_estimated: MagicMock, mock_pointwise: MagicMock
    ) -> None:
        model = _ConcreteSCMBase(confidence_level=0.9)
        # pyrefly: ignore [bad-argument-type]
        model.treatment_ds = pd.Timestamp("2024-01-02")
        dates = pd.to_datetime(["2024-01-01", "2024-01-02"])
        frame = pd.DataFrame({"d1": [1.0, 2.0]}, index=dates)
        model.placebo_results = {
            KEY_ESTIMATED_EFFECTS: pd.DataFrame({"d1": [-0.1]}),
            KEY_OBSERVED: frame,
            KEY_PREDICTED: frame.copy(),
        }
        model.main_results = {KEY_UNIT_WEIGHTS: pd.Series([1.0], index=["d1"])}
        _label_a_fitted_shape(model)
        model._plot_placebo_results(
            resolved=_RESOLVED,
            weights_key=KEY_UNIT_WEIGHTS,
            date_cadence="Day",
            outcome_label="y",
            date_label="ds",
            treatment_date_label="Treatment Date",
            treated_label="T",
            rolling_window=1,
            show_figures=False,
            save_figures=False,
            file_path=None,
            width=100,
            height=100,
            date_tick=None,
            date_tickformat=None,
            universal_font_size=10,
        )
        mock_estimated.assert_called_once()
        mock_pointwise.assert_called_once()


class TestMethodDescription(TestCase):
    """Every plotting model names ITSELF in the plot subtitle, in one shared
    format, rather than inheriting its parent's label."""

    def test_every_plotting_model_has_its_own_label(self) -> None:
        models = (
            SCModel,
            ASCModel,
            RegularizedSCModel,
            SDIDModel,
            GSDIDModel,
            DIDModel,
            StaggeredDIDModel,
        )
        self.assertEqual(
            {m.__name__: m._estimator_label for m in models},
            {
                "SCModel": "SC",
                "ASCModel": "ASC",
                "RegularizedSCModel": "Regularized SC",
                "SDIDModel": "SDID",
                "GSDIDModel": "GSDID",
                "DIDModel": "DID",
                "StaggeredDIDModel": "Staggered DID",
            },
        )

    def test_singular_shape(self) -> None:
        model = _ConcreteSCMBase()
        _label_a_fitted_shape(model, n_donors=1)
        self.assertEqual(
            model._method_line(),
            "Stub on 1 Treated Unit & 1 Donor Unit · No Covariates",
        )

    def test_plural_shape_thousands_separated_and_covariates(self) -> None:
        model = _ConcreteSCMBase()
        _label_a_fitted_shape(model, n_treated=3172, n_donors=4951, covariates=["x1"])
        self.assertEqual(
            model._method_line(),
            "Stub on 3,172 Treated Units & 4,951 Donor Units · With Covariates",
        )

    def test_normalized_data_is_called_out_only_when_on(self) -> None:
        """Raw is the default and stays silent; `normalize_data=True` is the
        non-default the reader has to know about. Models without the knob
        (SDID / DID / Staggered) never show it."""
        on, off = SCModel(normalize_data=True), SCModel(normalize_data=False)
        _label_a_fitted_shape(on)
        _label_a_fitted_shape(off)
        self.assertEqual(
            on._method_line(),
            "SC on 1 Treated Unit & 2 Donor Units · No Covariates · Normalized Data",
        )
        self.assertEqual(
            off._method_line(),
            "SC on 1 Treated Unit & 2 Donor Units · No Covariates",
        )

    def test_every_estimator_name_heads_its_plots(self) -> None:
        """A variant reads as its specification name, not its model class's."""
        for name in get_args(ModelName):
            with self.subTest(name=name):
                model = build_model(name)
                _label_a_fitted_shape(model)
                self.assertEqual(model._method_line().partition(" on ")[0], name)
