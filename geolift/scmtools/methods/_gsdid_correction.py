# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Ridge outcome correction and donor-weight validation for GSDID."""

from dataclasses import dataclass

import numpy as np
import pandas as pd

from ..components._solvers import (
    _generate_aug_lambdas,
    _ridge_loo_cv_lambda,
    _solve_ridge_augmentation,
)
from ..exceptions import NumericalError
from ..utils.constants import COL_UNIT, COL_WEIGHT, INTERCEPT, NORM_MEAN, NORM_STD
from ..utils.sc_objectives import reverse_normalization
from .base import SCMBase


@dataclass(frozen=True)
class _RidgeCorrection:
    """A fit's ridge correction and pre-treatment imbalance diagnostics.

    ``by_period`` follows the panel's date order; ``c`` is its post-treatment
    mean. ``ridge_lambda`` is the selected or pinned penalty. ``delta_norm``
    is the Euclidean norm of the treated mean minus donor-weighted outcomes
    over pre-treatment dates, before augmentation.
    """

    c: float
    ridge_lambda: float
    delta_norm: float
    by_period: np.ndarray


def _normalize_to_sum_one(weights: np.ndarray) -> np.ndarray:
    total = float(weights.sum())
    if np.isfinite(total) and abs(total) > 1e-12:
        return weights / total
    return weights


def _ridge_correction(
    *,
    df_all_periods: pd.DataFrame,
    treated_columns: list[str],
    donor_columns: list[str],
    treatment_ds: pd.Timestamp,
    normalization_parameters: pd.Series,
    unit_weights: pd.Series,
    time_weights: pd.Series,
    ridge_lambda: float | None = None,
    n_lambda: int = 20,
    lambda_min_ratio: float = 1e-8,
    min_1se: bool = True,
) -> _RidgeCorrection:
    """Centered ridge augmentation of the donor time-differenced outcome.

    The solver includes an unpenalized donor intercept. Pre-treatment
    profiles are centered across donors, retaining their levels over time.
    """
    mean = normalization_parameters[NORM_MEAN]
    sd = normalization_parameters[NORM_STD]
    raw = (
        df_all_periods
        if mean == 0.0 and sd == 1.0
        else reverse_normalization(df_all_periods, mean, sd)
    )
    omega = _normalize_to_sum_one(
        unit_weights.drop(INTERCEPT).reindex(donor_columns).to_numpy(dtype=float)
    )
    pre_mask = raw.index < treatment_ds
    post_mask = raw.index >= treatment_ds
    lam = _normalize_to_sum_one(
        time_weights.drop(INTERCEPT).reindex(raw.index[pre_mask]).to_numpy(dtype=float)
    )
    donor_pre = raw.loc[pre_mask, donor_columns]
    b = donor_pre.to_numpy(dtype=float)
    a = raw.loc[pre_mask, treated_columns].mean(axis=1).to_numpy(dtype=float)
    g_by_period = raw[donor_columns].to_numpy(dtype=float) - b.T @ lam
    g = g_by_period[post_mask].mean(axis=0)
    delta_norm = float(np.linalg.norm(a - b @ omega))
    if ridge_lambda is None:
        lambdas = _generate_aug_lambdas(donor_pre, lambda_min_ratio, n_lambda)
        ridge_lambda = float(_ridge_loo_cv_lambda(b.T, g, lambdas).best_lambda(min_1se))
    w_ridge = _solve_ridge_augmentation(a, b, omega, float(ridge_lambda))
    by_period = g_by_period @ w_ridge
    return _RidgeCorrection(
        c=float(by_period[post_mask].mean()),
        ridge_lambda=float(ridge_lambda),
        delta_norm=delta_norm,
        by_period=by_period,
    )


def _learner_weights(
    learner: SCMBase,
    prediction: pd.Series,
    raw: pd.DataFrame,
    donor_columns: list[str],
) -> pd.Series:
    getter = getattr(learner, "get_unit_weights", None)
    if not callable(getter):
        raise TypeError("An augmented base must expose get_unit_weights().")
    frame = getter(include_intercept=False)
    if not isinstance(frame, pd.DataFrame) or not {COL_UNIT, COL_WEIGHT}.issubset(
        frame.columns
    ):
        raise ValueError("Base donor weights must have unit and weight columns.")
    if frame[COL_UNIT].isna().any() or frame[COL_UNIT].duplicated().any():
        raise ValueError("Base donor weights must have unique donor identities.")
    if not frame[COL_UNIT].isin(donor_columns).all():
        raise ValueError("Base donor weights contain an unknown donor identity.")
    weights = frame.set_index(COL_UNIT)[COL_WEIGHT].astype(float)
    if not np.isfinite(weights.to_numpy()).all():
        raise NumericalError("Base donor weights contain a NaN or infinite value.")
    total = float(weights.sum())
    if not np.isfinite(total) or not np.isclose(total, 1.0, rtol=0.0, atol=1e-8):
        raise ValueError("An augmented base requires donor weights that sum to one.")
    weights = weights.reindex(donor_columns, fill_value=0.0)
    donor_path = raw[donor_columns].to_numpy(dtype=float) @ weights.to_numpy(
        dtype=float
    )
    residual = prediction.to_numpy(dtype=float) - donor_path
    scale = max(
        1.0, float(np.max(np.abs(prediction))), float(np.max(np.abs(donor_path)))
    )
    if not np.isfinite(residual).all() or not np.allclose(
        residual, residual[0], rtol=0.0, atol=1e-8 * scale
    ):
        raise ValueError(
            "An augmented base prediction must equal its donor-weight path plus a constant intercept."
        )
    return weights
