# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Rolling-origin held-out error for SCMTools model candidates."""

from __future__ import annotations

import numpy as np
import pandas as pd

from ...configs import StudyConfig
from ...utils.constants import KEY_OBSERVED, KEY_PREDICTED, validate_int
from ...utils.main import warn_caller
from ._common import (
    _fit_fold,
    _fold_mse,
    _FoldCache,
    _treated_series,
    aggregation_for,
    backdated_study,
    build_model,
    DEFAULT_N_FOLDS,
    FoldFailure,
    ModelName,
)


DEFAULT_BLOCK_SIZE: int = 5


def rolling_origin_windows(
    study: StudyConfig,
    *,
    block_size: int = DEFAULT_BLOCK_SIZE,
    n_folds: int = DEFAULT_N_FOLDS,
) -> list[pd.DatetimeIndex]:
    """Returns the scored windows, earliest first.

    Args:
        study: The study; windows are cut from its pre-period.
        block_size: Periods per window. Counts panel periods, not calendar days,
            so the windows follow whatever cadence the panel is on.
        n_folds: Most windows: the last `n_folds` blocks before
            `study.treatment_ds`, less any that would leave no earlier period.

    Returns:
        Each window's periods.

    Raises:
        TypeError: `block_size` is not an int.
        ValueError: `block_size` is below 1.
    """
    validate_int("block_size", block_size, minimum=1)
    periods = pd.DatetimeIndex(
        pd.to_datetime(study.panel[study.date_var]).drop_duplicates().sort_values()
    )
    origin = int((periods < study.treatment_ds).sum())
    starts = [origin - k * block_size for k in range(n_folds, 0, -1)]
    return [periods[start : start + block_size] for start in starts if start >= 1]


def rolling_origin_fold_mses(
    model: ModelName,
    *,
    study: StudyConfig,
    block_size: int = DEFAULT_BLOCK_SIZE,
    n_folds: int = DEFAULT_N_FOLDS,
    _cache: _FoldCache | None = None,
) -> list[float]:
    """Returns each window's walk-forward MSE, earliest first.

    Each fold refits on the periods through its window's end, treated from the
    window's start, so no fold sees a later period.

    Args:
        model: Candidate name, fit in prediction-only mode.
        study: The study; windows follow `rolling_origin_windows`.
        block_size: Periods per window.
        n_folds: Most windows.

    Returns:
        The MSEs, empty when no window leaves an earlier period.

    Raises:
        TypeError: `block_size` is not an int.
        ValueError: `block_size` is below 1.
        FoldFailure: A fold's refit or scoring failed.
    """
    windows = rolling_origin_windows(study, block_size=block_size, n_folds=n_folds)
    mses: list[float] = []
    for fold, window in enumerate(windows):
        try:
            fold_study = backdated_study(
                study,
                window[0],
                n_post=len(window),
                aggregation_method=aggregation_for(model),
            )
            estimator = build_model(model, prediction_only=True)
            _fit_fold(estimator, fold_study, fold, _cache)
            observed = _treated_series(estimator, KEY_OBSERVED)
            predicted = _treated_series(estimator, KEY_PREDICTED)
            mses.append(_fold_mse(observed, predicted, window))
        except Exception as error:
            raise FoldFailure(
                f"fold {fold}: {type(error).__name__}: {error}"
            ) from error
    return mses


def rolling_origin_mse_objective(
    model: ModelName,
    *,
    study: StudyConfig,
    block_size: int = DEFAULT_BLOCK_SIZE,
    n_folds: int = DEFAULT_N_FOLDS,
) -> float:
    """Returns the mean of `rolling_origin_fold_mses`.

    Args:
        model: Candidate name, fit in prediction-only mode.
        study: The study.
        block_size: Periods per window.
        n_folds: Most windows.

    Returns:
        The mean fold MSE, or `inf` when a fold fails or no window is usable.

    Raises:
        TypeError: `block_size` is not an int.
        ValueError: `block_size` is below 1.
    """
    try:
        mses = rolling_origin_fold_mses(
            model, study=study, block_size=block_size, n_folds=n_folds
        )
    except FoldFailure as error:
        warn_caller(f"Rolling-origin CV failed for {model}, scored inf: {error}")
        return float("inf")
    return float(np.mean(mses)) if mses else float("inf")


__all__ = [
    "DEFAULT_BLOCK_SIZE",
    "rolling_origin_fold_mses",
    "rolling_origin_mse_objective",
    "rolling_origin_windows",
]
