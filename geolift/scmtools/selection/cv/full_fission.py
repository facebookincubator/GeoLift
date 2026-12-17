# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""K-fold Poisson-fission error for SCMTools model candidates.

Scored on the pre-treatment period only, against the per-period treated mean,
the scale `KEY_PREDICTED` is reported on.
"""

from __future__ import annotations

import warnings

import numpy as np
import pandas as pd

from ...configs import StudyConfig
from ...exceptions import SCMToolsWarning
from ...utils.constants import KEY_PREDICTED, validate_int
from ...utils.main import warn_caller
from ._common import (
    _fit_fold,
    _fold_mse,
    _FoldCache,
    _treated_series,
    aggregation_for,
    build_model,
    build_study,
    FoldFailure,
    ModelName,
)
from ._multinomial import equal_multinomial


def full_fission_fold_mses(
    model: ModelName,
    *,
    study: StudyConfig,
    K: int = 5,
    seed: int = 0,
    _cache: _FoldCache | None = None,
) -> list[float]:
    """Returns each fold's K-fold Poisson-fission prediction MSE over the
    pre-period.

    Args:
        model: Candidate name, fit in prediction-only mode.
        study: The study. Its rows are split in date, then unit, order, with
            the treated units' post-period outcomes set to 0, so the scores
            cannot depend on them. The other outcomes are rounded to
            nonnegative integer counts and split into `K` multinomial pieces,
            with a warning when they are not counts already.
        K: Number of folds, at least 2.
        seed: Seed for the multinomial split.

    Returns:
        The MSEs, in fold order.

    Raises:
        TypeError: `K` is not an int.
        ValueError: `K` is below 2.
        FoldFailure: The split, or a fold's refit or scoring, failed.
    """
    validate_int("K", K, minimum=2)
    if _cache is not None and _cache.fission is not None:
        folds = _cache.fission
    else:
        folds = _prepare_fission(study, K, seed)
        if _cache is not None:
            _cache.fission = folds

    mses: list[float] = []
    for fold, (train_panel, test_by_date) in enumerate(
        zip(folds["train"], folds["test_by_date"])
    ):
        try:
            fold_study = build_study(
                study,
                panel=train_panel,
                aggregation_method=aggregation_for(model),
            )
            estimator = build_model(model, prediction_only=True)
            _fit_fold(estimator, fold_study, fold, _cache)
            observed = test_by_date.set_axis(pd.to_datetime(test_by_date.index))
            # `KEY_PREDICTED` spans every period, but after treatment starts the
            # treated outcome carries the effect while the prediction stays an
            # untreated counterfactual, so those residuals measure tau rather
            # than predictive error. Matches the rolling-origin scoring window.
            days = observed.index[observed.index < study.treatment_ds]
            predicted = _treated_series(estimator, KEY_PREDICTED) / (K - 1)
            mses.append(_fold_mse(observed, predicted, days))
        except Exception as error:
            raise FoldFailure(
                f"fold {fold}: {type(error).__name__}: {error}"
            ) from error
    return mses


def _prepare_fission(study: StudyConfig, K: int, seed: int) -> dict[str, list]:
    try:
        # Date order draws every pre-period piece before any post-period one,
        # and the unit tie-break keeps row order from changing the split.
        panel = study.panel.sort_values([study.date_var, study.unit_id_var])
        # Treated post-period outcomes never enter the split. Donor post-period
        # pieces stay: SDID's time weights and GSDID's correction fit on donors.
        treated_post = (panel[study.treatment_var] == 1) & (
            panel[study.date_var] >= study.treatment_ds
        )
        panel.loc[treated_post, study.outcome_var] = 0
        return _full_fission_split(
            panel,
            K=K,
            rng=np.random.default_rng(seed),
            outcome_var=study.outcome_var,
            date_var=study.date_var,
            treatment_var=study.treatment_var,
        )
    except Exception as error:
        raise FoldFailure(f"split: {type(error).__name__}: {error}") from error


def full_fission_mse_objective(
    model: ModelName,
    *,
    study: StudyConfig,
    K: int = 5,
    seed: int = 0,
) -> float:
    """Returns the mean of `full_fission_fold_mses`.

    Args:
        model: Candidate name, fit in prediction-only mode.
        study: The study.
        K: Number of folds, at least 2.
        seed: Seed for the multinomial split.

    Returns:
        The mean fold MSE, or `inf` when the split or any fold fails.

    Raises:
        TypeError: `K` is not an int.
        ValueError: `K` is below 2.
    """
    try:
        mses = full_fission_fold_mses(model, study=study, K=K, seed=seed)
    except FoldFailure as error:
        warn_caller(f"Full-fission CV failed for {model}, scored inf: {error}")
        return float("inf")
    return float(np.mean(mses))


def _full_fission_split(
    panel: pd.DataFrame,
    *,
    K: int,
    rng: np.random.Generator,
    outcome_var: str,
    date_var: str,
    treatment_var: str,
) -> dict[str, list]:
    """Partition each rounded count into K multinomial pieces."""
    counts = panel[outcome_var].to_numpy(dtype=float)
    if ((counts < 0) | (counts != np.floor(counts))).any():
        warnings.warn(
            f"Full-fission CV is suited to count outcomes; `{outcome_var}` is "
            "rounded and clipped at zero to split it.",
            SCMToolsWarning,
            stacklevel=2,
        )
    integer_counts = np.maximum(np.rint(counts).astype(np.int64), np.int64(0))
    pieces = np.stack(
        [equal_multinomial(rng, int(count), K) for count in integer_counts], axis=0
    ).astype(np.int64)

    train_panels: list[pd.DataFrame] = []
    test_by_date: list[pd.Series] = []
    for fold in range(K):
        test_counts = pieces[:, fold].astype(float)
        train_panel = panel.copy()
        train_panel[outcome_var] = integer_counts.astype(float) - test_counts
        train_panels.append(train_panel)
        test_rows = panel[[date_var, treatment_var]].copy()
        test_rows["_y_test"] = test_counts
        # Mean rather than sum: `KEY_PREDICTED` is the per-period average over
        # treated units on both the aggregated and the native multi-treated
        # path, so a sum would be off by a factor of the treated-unit count.
        test_by_date.append(
            test_rows[test_rows[treatment_var] == 1].groupby(date_var)["_y_test"].mean()
        )
    return {"train": train_panels, "test_by_date": test_by_date}


__all__ = [
    "full_fission_fold_mses",
    "full_fission_mse_objective",
]
