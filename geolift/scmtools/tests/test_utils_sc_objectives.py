# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from unittest import TestCase

import numpy as np
import pandas as pd

from ..exceptions import SCMToolsWarning
from ..utils.sc_objectives import (
    calculate_errors,
    compute_mspe,
    compute_mspe_for_intercept,
    compute_mspe_for_intercept_jac,
    compute_mspe_jac,
    compute_mspe_jac_sum_to_one,
    compute_mspe_jac_w_regularization,
    compute_mspe_sum_to_one,
    compute_mspe_w_regularization,
    compute_treatment_effects,
    get_unit_weights,
    reverse_normalization,
)


class TestComputeMspe(TestCase):
    """Verify compute_mspe() computes mean squared prediction error
    between observed outcomes and the weighted combination of donor series."""

    def test_perfect_fit(self) -> None:
        """When weights perfectly reconstruct y, MSPE should be 0."""
        X = np.array([[1.0, 2.0], [3.0, 4.0], [5.0, 6.0]])
        w = np.array([0.5, 0.5])
        y = X.dot(w)
        mspe = compute_mspe(w, y, X, fit_intercept=False)
        self.assertAlmostEqual(mspe, 0.0, places=10)

    def test_with_intercept(self) -> None:
        """MSPE should be 0 when weights plus an intercept perfectly fit y."""
        X = np.array([[1.0, 2.0], [3.0, 4.0]])
        w = np.array([1.0, 0.3, 0.7])  # intercept + 2 weights
        X_aug = np.hstack((np.ones((2, 1)), X))
        y = X_aug.dot(w)
        mspe = compute_mspe(w, y, X, fit_intercept=True)
        self.assertAlmostEqual(mspe, 0.0, places=10)

    def test_nonzero_error(self) -> None:
        """MSPE should be positive when weights do not perfectly fit y."""
        X = np.array([[1.0], [2.0], [3.0]])
        w = np.array([1.0])
        y = np.array([2.0, 3.0, 4.0])  # y = X + 1
        mspe = compute_mspe(w, y, X, fit_intercept=False)
        self.assertGreater(mspe, 0.0)


class TestComputeMspeJac(TestCase):
    """Verify compute_mspe_jac() returns the correct gradient of the MSPE
    objective with respect to the donor weights."""

    def test_gradient_at_optimum_is_near_zero(self) -> None:
        """At the optimal weights, the Jacobian should be near zero."""
        X = np.array([[1.0, 0.0], [0.0, 1.0], [1.0, 1.0]])
        w = np.array([0.5, 0.5])
        y = X.dot(w)
        jac = compute_mspe_jac(w, y, X, fit_intercept=False)
        np.testing.assert_array_almost_equal(jac, np.zeros(2), decimal=10)

    def test_gradient_shape(self) -> None:
        """Gradient vector should have the same length as the weight vector."""
        X = np.array([[1.0, 2.0], [3.0, 4.0]])
        w = np.array([0.3, 0.7])
        y = np.array([1.0, 2.0])
        jac = compute_mspe_jac(w, y, X, fit_intercept=False)
        self.assertEqual(jac.shape, (2,))


class TestComputeMspeSumToOne(TestCase):
    """Verify compute_mspe_sum_to_one() correctly computes MSPE when the last
    donor weight is implicitly derived as 1 - sum(other weights)."""

    def test_sum_to_one_constraint(self) -> None:
        """When only N-1 weights are passed, the last is implied = 1 - sum(others)."""
        X = np.array([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0]])
        w = np.array([0.3, 0.3])  # last weight = 1 - 0.3 - 0.3 = 0.4
        w_full = np.append(w, 0.4)
        y = X.dot(w_full)
        mspe = compute_mspe_sum_to_one(w, y, X, fit_intercept=False)
        self.assertAlmostEqual(mspe, 0.0, places=10)


class TestComputeMspeJacSumToOne(TestCase):
    """Verify the Jacobian of the sum-to-one MSPE matches the free-parameter
    shape that `scipy.optimize.minimize` expects."""

    def test_gradient_shape_matches_free_parameters(self) -> None:
        """scipy expects `jac.shape == x0.shape`. Caller passes the reduced
        free-parameter vector `w` (length N-1 where N is donor count; the
        last donor weight is implicit slack), so jac is also length N-1."""
        X = np.array([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0]])
        w = np.array([0.3, 0.3])
        y = np.array([1.0, 2.0])
        jac = compute_mspe_jac_sum_to_one(w, y, X, fit_intercept=False)
        self.assertEqual(jac.shape, w.shape)

    def test_gradient_shape_with_intercept(self) -> None:
        """With `fit_intercept=True` the free-parameter vector is
        `[intercept, w_1, ..., w_{N-1}]` (length N), so jac is length N."""
        X = np.array([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0], [7.0, 8.0, 9.0]])
        w = np.array([1.0, 0.3, 0.3])
        y = np.array([1.0, 2.0, 3.0])
        jac = compute_mspe_jac_sum_to_one(w, y, X, fit_intercept=True)
        self.assertEqual(jac.shape, w.shape)


class TestComputeMspeForIntercept(TestCase):
    """Verify compute_mspe_for_intercept() optimizes the intercept term
    while holding donor weights fixed under a sum-to-one constraint."""

    def test_optimal_intercept(self) -> None:
        """At the true intercept value, the MSPE should be 0."""
        # X has 2 donor columns, w has 1 weight (second = 1 - sum(w))
        X = np.array([[1.0, 2.0], [3.0, 4.0], [5.0, 6.0]])
        w = np.array([0.5])  # second weight = 1 - 0.5 = 0.5
        w_full = np.append(w, 1 - w.sum())
        # y = intercept + X @ w_full, solve for intercept = 2.0
        y = 2.0 + X.dot(w_full)
        mspe = compute_mspe_for_intercept(np.array([2.0]), y, w, X)
        self.assertAlmostEqual(mspe, 0.0, places=10)


class TestComputeMspeForInterceptJac(TestCase):
    """Verify the Jacobian of the intercept-only MSPE objective."""

    def test_jac_at_optimum(self) -> None:
        """At the optimal intercept, the gradient should be 0."""
        X = np.array([[1.0, 2.0], [3.0, 4.0], [5.0, 6.0]])
        w = np.array([0.5])
        w_full = np.append(w, 1 - w.sum())
        y = 2.0 + X.dot(w_full)
        jac = compute_mspe_for_intercept_jac(np.array([2.0]), y, w, X)
        self.assertAlmostEqual(jac, 0.0, places=10)


class TestComputeMspeWithRegularization(TestCase):
    """Verify compute_mspe_w_regularization() adds a ridge penalty to the
    sum-to-one residual sum of squares to discourage extreme weights."""

    def test_regularization_increases_objective(self) -> None:
        """A positive regularization parameter should increase the objective
        value compared to no regularization."""
        X = np.array([[1.0, 2.0], [3.0, 4.0]])
        w = np.array([0.5, 0.3])  # intercept + 1 weight (sum-to-one fills last)
        y = np.array([1.0, 2.0])
        mspe_no_reg = compute_mspe_w_regularization(w, y, X, 0.0)
        mspe_with_reg = compute_mspe_w_regularization(w, y, X, 1.0)
        self.assertGreaterEqual(mspe_with_reg, mspe_no_reg)

    def test_objective_is_cvxpys_sum_of_squares_plus_penalty(self) -> None:
        """The residual term is a sum, not a mean, so callers' `T * zeta**2`
        penalty means what it does in cvxpy."""
        X = np.array([[1.0, 2.0], [3.0, 4.0], [0.0, 1.0]])
        w = np.array([0.5, 0.3])
        y = np.array([1.0, 2.0, 0.5])
        w_full = np.array([0.5, 0.3, 0.7])
        rss = np.sum((y - np.hstack((np.ones((3, 1)), X)).dot(w_full)) ** 2)
        self.assertAlmostEqual(
            compute_mspe_w_regularization(w, y, X, 2.0),
            rss + 2.0 * (0.3**2 + 0.7**2),
            places=10,
        )


class TestComputeMspeJacWithRegularization(TestCase):
    """Verify the gradient of the regularized sum-of-squares objective."""

    def test_gradient_shape(self) -> None:
        """Gradient vector should match the weight vector shape."""
        X = np.array([[1.0, 2.0], [3.0, 4.0]])
        w = np.array([0.5, 0.3])
        y = np.array([1.0, 2.0])
        jac = compute_mspe_jac_w_regularization(w, y, X, 0.5)
        self.assertEqual(jac.shape, w.shape)

    def test_gradient_matches_finite_differences(self) -> None:
        X = np.array([[1.0, 2.0, 0.5], [3.0, 4.0, 1.0], [0.0, 1.0, 2.0]])
        w = np.array([0.5, 0.3, 0.2])
        y = np.array([1.0, 2.0, 0.5])

        def objective(v: np.ndarray) -> float:
            v_full = np.append(v, 1 - v[1:].sum())
            resid = y - np.hstack((np.ones((3, 1)), X)).dot(v_full)
            return float(np.sum(resid**2) + 0.5 * np.sum(v_full[1:] ** 2))

        step = 1e-6
        numeric = np.array(
            [
                (objective(w + step * e) - objective(w - step * e)) / (2 * step)
                for e in np.eye(3)
            ]
        )
        np.testing.assert_allclose(
            compute_mspe_jac_w_regularization(w, y, X, 0.5), numeric, atol=1e-6
        )


class TestCalculateErrors(TestCase):
    """Verify calculate_errors() computes the correct error metric (squared,
    absolute, or mean) between predicted and actual outcome series."""

    def test_squared_error(self) -> None:
        """Perfect predictions should yield zero squared error."""
        y_true = np.array([1.0, 2.0, 3.0])
        y_pred = np.array([1.0, 2.0, 3.0])
        self.assertAlmostEqual(calculate_errors(y_true, y_pred, "squared"), 0.0)

    def test_squared_error_nonzero(self) -> None:
        """Uniform unit errors should produce MSE = 1.0."""
        y_true = np.array([1.0, 2.0, 3.0])
        y_pred = np.array([2.0, 3.0, 4.0])
        # MSE = (1 + 1 + 1) / 3 = 1.0
        self.assertAlmostEqual(calculate_errors(y_true, y_pred, "squared"), 1.0)

    def test_absolute_error(self) -> None:
        """Mean absolute error should average the absolute residuals."""
        y_true = np.array([1.0, 2.0, 3.0])
        y_pred = np.array([2.0, 1.0, 5.0])
        # MAE = (1 + 1 + 2) / 3
        self.assertAlmostEqual(calculate_errors(y_true, y_pred, "absolute"), 4.0 / 3.0)

    def test_mean_error(self) -> None:
        """Mean error should average the signed residuals (actual - predicted)."""
        y_true = np.array([1.0, 2.0, 3.0])
        y_pred = np.array([2.0, 3.0, 4.0])
        # Mean Error = mean([-1, -1, -1]) = -1
        self.assertAlmostEqual(calculate_errors(y_true, y_pred, "mean"), -1.0)

    def test_unknown_type_defaults_to_squared(self) -> None:
        """An unrecognized error type should fall back to squared error."""
        y_true = np.array([1.0, 2.0, 3.0])
        y_pred = np.array([2.0, 3.0, 4.0])
        with self.assertWarnsRegex(SCMToolsWarning, "'unknown_type' is not"):
            result = calculate_errors(y_true, y_pred, "unknown_type")
        expected = calculate_errors(y_true, y_pred, "squared")
        self.assertAlmostEqual(result, expected)


class TestReverseNormalization(TestCase):
    """Verify reverse_normalization() undoes z-score normalization by
    applying stored mean and standard deviation back to the data."""

    def test_identity_with_defaults(self) -> None:
        """With default parameters (mean=0, sd=1), data should be unchanged."""
        df = pd.DataFrame({"a": [1.0, 2.0, 3.0]})
        result = reverse_normalization(df)
        pd.testing.assert_frame_equal(result, df)

    def test_reverse_z_score(self) -> None:
        """Reversing z-score normalization should recover the original scale."""
        df = pd.DataFrame({"a": [0.0, 1.0, -1.0]})
        result = reverse_normalization(
            df, normalization_mean=10.0, normalization_sd=2.0
        )
        expected = pd.DataFrame({"a": [10.0, 12.0, 8.0]})
        pd.testing.assert_frame_equal(result, expected)


class TestComputeTreatmentEffects(TestCase):
    """Verify compute_treatment_effects() calculates post-treatment differences
    between the observed and synthetic control series."""

    def test_no_treatment_effect(self) -> None:
        """When observed equals predicted, the average effect should be 0."""
        dates = pd.date_range("2024-01-01", periods=6)
        treatment_ds = pd.Timestamp("2024-01-04")
        observed = pd.DataFrame({"y": [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]}, index=dates)
        predicted = pd.DataFrame({"y": [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]}, index=dates)
        # pyrefly: ignore [bad-argument-type]
        effects = compute_treatment_effects(observed, predicted, treatment_ds)
        self.assertAlmostEqual(effects.loc["Average Effect", "y"], 0.0, places=5)

    def test_positive_treatment_effect(self) -> None:
        """When observed exceeds predicted post-treatment, the average effect
        should equal the mean post-period gap."""
        dates = pd.date_range("2024-01-01", periods=4)
        treatment_ds = pd.Timestamp("2024-01-03")
        observed = pd.DataFrame({"y": [1.0, 2.0, 5.0, 6.0]}, index=dates)
        predicted = pd.DataFrame({"y": [1.0, 2.0, 3.0, 4.0]}, index=dates)
        # pyrefly: ignore [bad-argument-type]
        effects = compute_treatment_effects(observed, predicted, treatment_ds)
        # Post-period: obs=[5,6] mean=5.5, pred=[3,4] mean=3.5, effect=2.0
        self.assertAlmostEqual(effects.loc["Average Effect", "y"], 2.0, places=5)


class TestGetUnitWeights(TestCase):
    """Verify get_unit_weights() extracts donor weights from model results,
    strips the 'x_' prefix, and returns them sorted by weight descending."""

    def test_returns_sorted_weights(self) -> None:
        """Weights should be sorted descending; the highest-weighted donor first."""
        main_results = {
            "weights": pd.DataFrame(
                {"weight": [0.1, 0.5, 0.4]},
                index=pd.Index(["x_unit_A", "x_unit_B", "x_unit_C"]),
            )
        }
        result = get_unit_weights(main_results, weights_key="weights")
        assert result is not None
        self.assertEqual(result.iloc[0]["unit"], "unit_B")  # highest weight
        self.assertEqual(result.iloc[0]["weight"], 0.5)

    def test_missing_key_returns_none(self) -> None:
        """When the weights key is missing from results, None is returned."""
        result = get_unit_weights({}, weights_key="weights")
        self.assertIsNone(result)

    def test_exclude_intercept(self) -> None:
        """With include_intercept=False, the Intercept row should be excluded."""
        main_results = {
            "weights": pd.DataFrame(
                {"weight": [2.0, 0.5, 0.5]},
                index=pd.Index(["Intercept", "x_unit_A", "x_unit_B"]),
            )
        }
        result = get_unit_weights(
            main_results, weights_key="weights", include_intercept=False
        )
        assert result is not None
        self.assertNotIn("Intercept", result["unit"].values)

    def test_strips_x_prefix(self) -> None:
        """The 'x_' prefix on donor index names should be stripped in output."""
        main_results = {
            "weights": pd.DataFrame(
                {"weight": [0.7]},
                index=pd.Index(["x_my_unit"]),
            )
        }
        result = get_unit_weights(main_results, weights_key="weights")
        assert isinstance(result, pd.DataFrame)
        self.assertEqual(result.iloc[0]["unit"], "my_unit")
