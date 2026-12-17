# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Synthetic-control objectives and their gradients, prediction errors, and the
effect, MSPE-ratio and unit-weight tables built from a fit."""

import re
from typing import Any, Dict, Optional, Union

import numpy as np
import pandas as pd
from sklearn.metrics import mean_squared_error

from .constants import (
    AVERAGE_EFFECT,
    COL_UNIT,
    COL_WEIGHT,
    EPSILON,
    INTERCEPT,
    KEY_UNIT_WEIGHTS,
    MSPE_RATIO,
    POST_PERIOD_MSPE,
    PRE_PERIOD_MSPE,
    RELATIVE_EFFECT,
)
from .main import _renamed, vprint, warn_caller
from .stats import relative_effect_denom


def compute_mspe(
    w: np.ndarray, y: np.ndarray, X: np.ndarray, fit_intercept: bool
) -> float:
    X_augmented = np.hstack((np.ones((X.shape[0], 1)), X)) if fit_intercept else X

    return np.mean((y - X_augmented.dot(w)) ** 2)


def compute_mspe_jac(
    w: np.ndarray, y: np.ndarray, X: np.ndarray, fit_intercept: bool
) -> np.ndarray:
    X_augmented = np.hstack((np.ones((X.shape[0], 1)), X)) if fit_intercept else X

    return -2 / len(y) * X_augmented.T.dot(y - X_augmented.dot(w))


def compute_mspe_sum_to_one(
    w: np.ndarray, y: np.ndarray, X: np.ndarray, fit_intercept: bool
) -> float:
    X_augmented = np.hstack((np.ones((X.shape[0], 1)), X)) if fit_intercept else X
    w_full = (
        np.append(w, 1 - np.sum(w[1:]))
        if fit_intercept
        else np.append(w, 1 - np.sum(w))
    )

    return np.mean((y - X_augmented.dot(w_full)) ** 2)


def compute_mspe_jac_sum_to_one(
    w: np.ndarray, y: np.ndarray, X: np.ndarray, fit_intercept: bool
) -> np.ndarray:
    # d/dw of the sum-to-one-constrained MSPE, w.r.t. the free weights only.
    X_augmented = np.hstack((np.ones((X.shape[0], 1)), X)) if fit_intercept else X
    w_full = (
        np.append(w, 1 - np.sum(w[1:]))
        if fit_intercept
        else np.append(w, 1 - np.sum(w))
    )
    residuals = y - X_augmented.dot(w_full)

    # `jac` is sized to the free-parameter vector `w`, not the full weight
    # vector: the last donor weight is the dependent slack and has no own
    # gradient component. `X_diff = X[:, j] - X[:, -1]` is the per-free-donor
    # delta against the dependent column.
    jac = np.zeros_like(w)
    X_diff = X[:, :-1] - X[:, [-1]]
    if fit_intercept:
        jac[0] = -2.0 / len(y) * np.sum(residuals)
        jac[1:] = -2.0 / len(y) * X_diff.T.dot(residuals)
    else:
        jac = -2.0 / len(y) * X_diff.T.dot(residuals)

    return jac


def compute_mspe_for_intercept(
    w_intercept: Union[float, np.ndarray],
    y: np.ndarray,
    w: np.ndarray,
    X: np.ndarray,
) -> float:
    # `w_intercept` is float when called directly, or a 1-element ndarray when
    # scipy.optimize.minimize passes the optimizer's parameter vector. Both
    # broadcast correctly against `X.dot(w)`.
    w = np.append(w, 1 - w.sum())
    residuals = y - (w_intercept + X.dot(w))
    return np.mean(residuals**2)


def compute_mspe_for_intercept_jac(
    w_intercept: Union[float, np.ndarray],
    y: np.ndarray,
    w: np.ndarray,
    X: np.ndarray,
) -> float:
    # See note on `compute_mspe_for_intercept` re: `w_intercept` types.
    w = np.append(w, 1 - w.sum())
    residuals = y - (w_intercept + X.dot(w))
    return -2.0 * np.mean(residuals)


def compute_mspe_w_regularization(
    w: np.ndarray, y: np.ndarray, X: np.ndarray, regularization_parameter: float
) -> float:
    # cvxpy's SDID objective: the sum (not mean) of squared residuals plus the
    # penalty, which callers scale as `T * zeta**2` for that sum.
    X_augmented = np.hstack((np.ones((X.shape[0], 1)), X))
    w_full = np.append(w, 1 - np.sum(w[1:]))

    rss = np.sum((y - X_augmented.dot(w_full)) ** 2)

    l2_penalty = regularization_parameter * np.sum(w_full[1:] ** 2)

    return rss + l2_penalty


def compute_mspe_jac_w_regularization(
    w: np.ndarray, y: np.ndarray, X: np.ndarray, regularization_parameter: float
) -> np.ndarray:
    # d/dw of the sum-to-one-constrained sum of squared residuals plus the L2
    # penalty on the donor weights (the intercept term is unpenalized).
    X_augmented = np.hstack((np.ones((X.shape[0], 1)), X))
    w_full = np.append(w, 1 - np.sum(w[1:]))
    residuals = y - X_augmented.dot(w_full)

    jac = np.zeros_like(w)
    jac[0] = -2.0 * np.sum(residuals)  # intercept jacobian

    X_diff = X[:, :-1] - X[:, [-1]]
    jac[1:] = -2.0 * X_diff.T.dot(residuals)  # jacobian for donor units

    l2_gradient = np.zeros_like(jac)  # jacobian for l2 penalty
    l2_gradient[1:] = regularization_parameter * (2 * w[1:] - 2 * (1 - np.sum(w[1:])))
    jac += l2_gradient

    return jac


def calculate_errors(
    y_true: np.ndarray,
    y_pred: np.ndarray,
    error_type: str = "squared",
) -> float:
    if error_type == "squared":
        return mean_squared_error(y_true, y_pred)
    elif error_type == "absolute":
        return float(np.mean(np.abs(y_true - y_pred)))
    elif (
        error_type == "mean"
    ):  ## available for study but "mean" errors strongly not recommended.
        return float(np.mean(y_true - y_pred))

    warn_caller(
        f"error_type {error_type!r} is not 'squared', 'absolute' or 'mean'; "
        "using squared error."
    )
    vprint(
        f"error type {error_type} not recognized (must be 'squared','mean', or 'absolute'). Defaulting to squared error."
    )
    return mean_squared_error(y_true, y_pred)


calculateErrors = _renamed(calculate_errors, "calculateErrors")


def reverse_normalization(
    df: pd.DataFrame,
    normalization_mean: float = 0.00,
    normalization_sd: float = 1.00,
) -> pd.DataFrame:
    """
    Reverts data to its original scale if it was previously normalized.

    Args:
        df (pd.DataFrame): The data.
        normalization_mean (float, optional): The mean used for normalization. Defaults to 0.00.
        normalization_sd (float, optional): The standard deviation used for normalization. Defaults to 1.00.

    Returns:
        pd.DataFrame: The unnormalized  data.
    """

    df = (df * normalization_sd) + normalization_mean

    return df


def compute_treatment_effects(
    observed: pd.DataFrame,
    predicted: pd.DataFrame,
    treatment_ds: pd.Timestamp,
) -> pd.DataFrame:
    """
    Computes the average and relative treatment effects by comparing the observed outcomes with the predicted counterfactuals.

    Args:
        observed (pd.DataFrame): A pandas DataFrame containing the observed outcomes.
        predicted (pd.DataFrame): A pandas DataFrame containing the predicted counterfactuals.
        treatment_ds (pd.Timestamp): A pandas Timestamp representing the treatment date.

    Returns:
        pd.DataFrame: A DataFrame containing the estimated average and relative treatment effects.

    Notes:
        The relative effect is NaN where the post-period counterfactual mean
        is not positive.
    """

    estimated_effects = {}
    observed_post_period = observed[observed.index >= treatment_ds]
    predicted_post_period = predicted[predicted.index >= treatment_ds]

    avg_observed_per_period = observed_post_period.mean().values
    avg_predicted_per_period = predicted_post_period.mean().values

    average_effect = avg_observed_per_period - avg_predicted_per_period
    relative_effect = average_effect / relative_effect_denom(avg_predicted_per_period)

    average_effect = pd.DataFrame(average_effect).T
    average_effect.columns = predicted.columns
    average_effect.index = [AVERAGE_EFFECT]

    relative_effect = pd.DataFrame(relative_effect).T
    relative_effect.columns = predicted.columns
    relative_effect.index = [RELATIVE_EFFECT]

    estimated_effects = pd.concat([average_effect, relative_effect])

    return estimated_effects


def compute_mspe_ratio(
    observed: pd.DataFrame,
    predicted: pd.DataFrame,
    treatment_ds: pd.Timestamp,
) -> pd.DataFrame:
    """
    Computes the Mean Squared Prediction Error (MSPE) ratio between the post-treatment and pre-treatment periods.

    Args:
        observed (pd.DataFrame): A pandas DataFrame containing the observed outcomes.
        predicted (pd.DataFrame): A pandas DataFrame containing the predicted counterfactuals.
        treatment_ds (pd.Timestamp): A pandas Timestamp representing the treatment date.

    Returns:
        pd.DataFrame: A DataFrame containing the MSPE for the post-treatment period, the MSPE for the pre-treatment period, and the MSPE ratio.

    Notes:
        The ratio adds `EPSILON` to the pre-treatment MSPE to avoid division by
        zero.
    """

    results = pd.DataFrame(
        {
            POST_PERIOD_MSPE: (
                (
                    observed[observed.index >= treatment_ds]
                    - predicted[predicted.index >= treatment_ds]
                )
                ** 2
            ).mean(axis=0),
            PRE_PERIOD_MSPE: (
                (
                    observed[observed.index < treatment_ds]
                    - predicted[predicted.index < treatment_ds]
                )
                ** 2
            ).mean(axis=0),
        }
    )
    results[MSPE_RATIO] = results[POST_PERIOD_MSPE] / (
        results[PRE_PERIOD_MSPE] + EPSILON
    )
    results = results.T

    return results


def get_unit_weights(
    main_results: Dict[str, Any],
    weights_key: str = KEY_UNIT_WEIGHTS,
    include_intercept: bool = True,
    intercept_scale: float = 1.0,
) -> Optional[pd.DataFrame]:
    """
    Extract unit weights from model results into a sorted DataFrame.

    Parameters:
        main_results: The model's main_results dict.
        weights_key: The key in main_results that holds the unit weights.
            Defaults to `KEY_UNIT_WEIGHTS`, where SCMTools estimators store
            them.
        include_intercept: Whether to include the intercept row.
        intercept_scale: Multiplies the intercept, the stored solver-unit
            value, into outcome units.

    Returns:
        A DataFrame with ``unit`` and ``weight`` columns, sorted
        descending by weight, or None if the weights have not been
        estimated.
    """
    if weights_key not in main_results:
        warn_caller("Unit weights are not estimated yet; call fit() first.")
        vprint("Unit weights not yet estimated. Run fit() first.")
        return None

    dw = pd.DataFrame(main_results[weights_key], copy=True)
    dw.insert(
        0,
        COL_UNIT,
        np.array([re.sub("^x_", "", unit) for unit in dw.index]),
    )
    dw.columns = [COL_UNIT, COL_WEIGHT]
    dw.loc[dw[COL_UNIT] == INTERCEPT, COL_WEIGHT] *= intercept_scale
    dw = dw if include_intercept else dw[dw[COL_UNIT] != INTERCEPT]
    dw = dw.sort_values(COL_WEIGHT, ascending=False).reset_index(drop=True)

    return dw
