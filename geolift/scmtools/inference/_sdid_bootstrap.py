# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Scalar bootstrap effects for native SDID and GSDID with frozen unit penalties."""

from __future__ import annotations

from collections.abc import Iterable
from typing import TYPE_CHECKING

import numpy as np
import pandas as pd

from ..components._solvers import (
    _direct_simplex,
    _is_exact_fit,
    _min_norm_among_ties,
    _solve_ridge_augmentation,
)
from ..exceptions import NumericalError
from ..utils.constants import NORM_STD

if TYPE_CHECKING:
    from ..methods.base import SCMBase


def _simplex_weights(y: np.ndarray, X: np.ndarray, penalty: float) -> np.ndarray | None:
    """Solve centered ridge on the simplex, accepting only a verified optimum.

    Solve the equality constraint on the current support. Remove negative
    coordinates and restore any excluded coordinate with negative reduced
    gradient. A singular system or a cycle goes back to the general solver.
    """
    centered = X - X.mean(axis=0)
    target = y - y.mean()
    gram = centered.T @ centered + penalty * np.eye(X.shape[1])
    rhs = centered.T @ target
    if np.linalg.cond(gram) > 1e10:
        return None
    active = np.ones(len(rhs), dtype=bool)
    tolerance = 1e-10 * max(np.max(np.abs(gram)), np.max(np.abs(rhs)))
    for _ in range(12):
        system = gram[active][:, active]
        targets = np.column_stack((rhs[active], np.ones(len(system))))
        z = np.linalg.solve(system, targets)
        multiplier = (z[:, 0].sum() - 1) / z[:, 1].sum()
        weights = np.zeros(len(rhs))
        weights[active] = z[:, 0] - multiplier * z[:, 1]
        if not np.isfinite(weights).all() or abs(weights.sum() - 1) > 1e-10:
            return None
        if weights.min() < 0:
            active[weights < 0] = False
            continue
        gradient = gram @ weights - rhs + multiplier
        if np.max(np.abs(gradient[active])) > tolerance:
            return None
        if np.any(gradient < -tolerance):
            active[gradient < -tolerance] = True
            continue
        if _is_exact_fit(target, target - centered @ weights):
            return None  # Retain the model's minimum-norm tie breaking.
        return weights
    return None


def _learned_weights(y: np.ndarray, X: np.ndarray, penalty: float) -> np.ndarray | None:
    """Preserve the estimator's solver and minimum-norm choice on flat fits."""
    fit = _direct_simplex(y, X, intercept=True, penalty=penalty)
    if fit is None:
        return None
    weights = fit[0]
    if _is_exact_fit(y, y - weights[0] - X @ weights[1:]):
        weights = _min_norm_among_ties(
            pd.Series(y), pd.DataFrame(X), weights, direct=True
        )
    return weights[1:] / weights[1:].sum()


def frozen_penalty_effects(
    est: SCMBase, draws: Iterable[tuple[list[str], str]]
) -> pd.Series | None:
    """Compute ATTs directly from the wide panel or decline the whole sweep.

    The caller can replay the same seeded stream with its usual failure and
    redraw policy. Never substitute a different draw for a fast-path miss.
    """
    from ..methods.gsdid_model import GSDIDModel
    from ..methods.sdid_model import SDIDModel

    if not isinstance(est, SDIDModel) or type(est) not in (SDIDModel, GSDIDModel):
        return None
    if (
        not est._fast_resample
        or est.covariates
        or est.optimization_library != "cvxpy"
        or est._bootstrap_unit_regularization_parameter is None
    ):
        return None
    ridge = None
    if isinstance(est, GSDIDModel):
        ridge = est._ridge_lambda
        if est._base_factory is not None or ridge is None or ridge <= 0:
            return None

    panel = est.df_all_periods
    scales = est.normalization_parameters.loc[NORM_STD]
    scale = float(scales.iloc[0])
    if not (scale > 0 and (scales == scale).all()):
        return None
    n_pre = len(est.df_pre_period)
    if (
        not panel.index.is_monotonic_increasing
        or n_pre != (panel.index < est.treatment_ds).sum()
    ):
        return None
    values = panel.to_numpy(dtype=float)
    if not np.isfinite(values).all():
        return None
    pre = values[:n_pre]
    post = values[n_pre:].mean(axis=0)
    uniform_changes = post - pre.mean(axis=0)
    penalty = n_pre * est._bootstrap_unit_regularization_parameter**2
    columns = {name: i for i, name in enumerate(panel.columns)}
    treated = set(est.treated_columns)
    effects = {}
    for ids, label in draws:
        t = [columns[name] for name in ids if name in treated]
        d = [columns[name] for name in ids if name not in treated]
        y = pre[:, t].mean(axis=1)
        X = pre[:, d]
        # Equal source columns share their total weight equally. Collapsing
        # copies changes the ridge penalty, so only do it for zero penalty.
        try:
            changes = uniform_changes
            if est.use_time_weights:
                weights = _learned_weights(y, X, penalty)
                if weights is None:
                    return None
                # Each occurrence contributes to both the scale and the fit.
                # Fit on donor rows with their pre-period means removed.
                means = X.mean(axis=0)
                zeta = 1e-6 * np.diff(X, axis=0).std()
                time = _learned_weights(
                    post[d] - means, X.T - means[:, None], len(d) * zeta**2
                )
                if time is None:
                    return None
                changes = post - time @ pre
            elif penalty == 0:
                unique, inverse, counts = np.unique(
                    d, return_inverse=True, return_counts=True
                )
                total = _simplex_weights(y, pre[:, unique], penalty)
                if total is None:
                    return None
                weights = (total / counts)[inverse]
            else:
                weights = _simplex_weights(y, X, penalty)
                if weights is None:
                    return None
            if ridge is not None:
                # The augmentation penalty was tuned in original outcome units.
                weights = weights + _solve_ridge_augmentation(
                    y, X, weights, ridge / scale**2
                )
        except (np.linalg.LinAlgError, NumericalError, FloatingPointError):
            return None
        effects[label] = scale * (changes[t].mean() - changes[d] @ weights)
        if not np.isfinite(effects[label]):
            return None
    return pd.Series(effects)
