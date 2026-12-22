# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Numerical SDID fits on the wide outcome panel for resampling."""

from __future__ import annotations

from typing import TYPE_CHECKING

import numpy as np
import pandas as pd

from ..components._solvers import (
    _direct_simplex,
    _min_norm_among_ties,
    _solve_ridge_augmentation,
)
from ..exceptions import NumericalError
from ..utils.constants import (
    AVERAGE_EFFECT,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    NORM_MEAN,
    NORM_STD,
    RELATIVE_EFFECT,
    TREATED_COL,
)
from ..utils.stats import relative_effect_denom

if TYPE_CHECKING:
    from ..methods.sdid_model import SDIDModel


def _learned_weights(y: np.ndarray, X: np.ndarray, penalty: float) -> np.ndarray | None:
    """Preserve the estimator's solver and minimum-norm choice on flat fits."""
    fit = _direct_simplex(y, X, intercept=True, penalty=penalty)
    if fit is None:
        return None
    weights = _min_norm_among_ties(y, X, fit[0], direct=True)
    return weights[1:] / weights[1:].sum()


def _time_weights(X: np.ndarray, post: np.ndarray) -> np.ndarray | None:
    """Each donor occurrence contributes to both the scale and the fit."""
    means = X.mean(axis=0)
    zeta = 1e-6 * np.diff(X, axis=0).std()
    return _learned_weights(post - means, X.T - means[:, None], X.shape[1] * zeta**2)


def _placebo_prediction(
    donor_panel: np.ndarray,
    observed: np.ndarray,
    *,
    n_pre: int,
    zeta: float,
    use_time_weights: bool,
    ridge: float | None,
    scale: float,
) -> np.ndarray | None:
    """Fit the donor path and align it to the weighted pre-treatment outcome."""
    X, y = donor_panel[:n_pre], observed[:n_pre]
    unit_weights = _learned_weights(y, X, n_pre * zeta**2)
    if unit_weights is None:
        return None
    if use_time_weights:
        time_weights = _time_weights(X, donor_panel[n_pre:].mean(axis=0))
        if time_weights is None:
            return None
    else:
        time_weights = np.full(n_pre, 1.0 / n_pre)

    if ridge is not None:
        unit_weights = unit_weights + _solve_ridge_augmentation(
            scale * y, scale * X, unit_weights, ridge
        )
    path = donor_panel @ unit_weights
    intercept = time_weights @ (y - path[:n_pre])
    return path + intercept


def placebo_refit(
    est: SDIDModel, treated: list[str], donors: list[str]
) -> dict[str, pd.DataFrame] | None:
    """Fit one donors-only contrast, leaving dispatch and redraws to the engine.

    Retain the full predicted path for studentization and MSPE ratios. Decline
    unsupported panels or unsuccessful solves so the usual block refit runs.
    """
    from ..methods.gsdid_model import GSDIDModel
    from ..methods.sdid_model import SDIDModel

    if (
        type(est) not in (SDIDModel, GSDIDModel)
        or est.covariates
        or est.optimization_library != "cvxpy"
        or not donors
        or not treated
        or len(set(treated)) != len(treated)
        or not set(treated).issubset(est.donor_columns)
    ):
        return None
    ridge = None
    if isinstance(est, GSDIDModel):
        if est._base_factory is not None:
            return None
        if est.correction == "augmentation":
            ridge = est._ridge_lambda
            if ridge is None or ridge <= 0:
                return None

    panel = est.df_all_periods
    n_pre = len(est.df_pre_period)
    scale = float(est.treated_normalization[NORM_STD])
    if (
        not panel.index.is_monotonic_increasing
        or n_pre != (panel.index < est.treatment_ds).sum()
        or n_pre < 2
        or est.treated_normalization[NORM_MEAN] != 0
        or not np.isfinite(scale)
        or scale <= 0
    ):
        return None
    values = panel.to_numpy(dtype=float)
    donor_panel = values[:, panel.columns.get_indexer_for(donors)]
    observed = values[:, panel.columns.get_indexer_for(treated)].mean(axis=1)
    if not np.isfinite(donor_panel).all() or not np.isfinite(observed).all():
        return None

    try:
        zeta = est._unit_penalty(
            est.df_pre_period,
            treated,
            donors,
            len(panel) - n_pre,
            est.placebo_unit_regularization_parameter,
            verbose=False,
        )
        predicted = _placebo_prediction(
            donor_panel,
            observed,
            n_pre=n_pre,
            zeta=zeta,
            use_time_weights=est.use_time_weights,
            ridge=ridge,
            scale=scale,
        )
    except (np.linalg.LinAlgError, NumericalError, FloatingPointError):
        return None
    if predicted is None or not np.isfinite(predicted).all():
        return None

    post_mean = scale * observed[n_pre:].mean()
    effect = scale * (observed[n_pre:] - predicted[n_pre:]).mean()
    relative = effect / float(relative_effect_denom(post_mean - effect))
    return {
        KEY_OBSERVED: pd.DataFrame({TREATED_COL: scale * observed}, index=panel.index),
        KEY_PREDICTED: pd.DataFrame(
            {TREATED_COL: scale * predicted}, index=panel.index
        ),
        KEY_ESTIMATED_EFFECTS: pd.DataFrame(
            {TREATED_COL: [effect, relative]},
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        ),
    }
