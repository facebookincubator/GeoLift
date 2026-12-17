# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Shared model-selection cross-validation building blocks."""

from __future__ import annotations

from collections.abc import Callable, Sequence
from dataclasses import dataclass, field
from typing import Any, cast, Literal, Protocol

import numpy as np
import pandas as pd

from ...configs import _MODEL_BASE_DEFAULTS, StudyConfig
from ...exceptions import SCMToolsError
from ...inference.config import InferenceSpec
from ...methods._sdid_estimation import _SDIDFold
from ...methods.asc_model import ASCModel
from ...methods.base import SCMToolsModel
from ...methods.gsdid_model import GSDIDModel
from ...methods.sc_model import SCModel
from ...methods.sdid_model import SDIDModel
from ...utils.constants import CITails, TREATED_COL

ModelName = Literal[
    "SC", "SC_noInt", "ASC", "ASC_noInt", "SDID", "SDID_noTW", "GSDID", "GSDID_noTW"
]
Objective = Callable[..., float]

DEFAULT_N_FOLDS: int = 5


class FoldFailure(SCMToolsError, RuntimeError):
    """A CV fold whose refit or scoring failed, leaving its candidate unscored."""


@dataclass(frozen=True)
class CVScore:
    """One candidate's held-out CV score.

    Attributes:
        model: Candidate name.
        score: Mean fold MSE; `inf` when a fold failed or none was usable.
        error: Why `score` is `inf`, or why the candidate could not be refit.
        fold_mses: Each fold's MSE, in fold order (earliest first for rolling
            origin); empty when a fold failed.
    """

    model: ModelName
    score: float
    error: str = ""
    fold_mses: tuple[float, ...] = ()


class SupportsStudyFit(Protocol):
    """Structural type for estimators that accept ``fit(study=...)``."""

    def fit(self, *, study: StudyConfig) -> object: ...


@dataclass
class _FoldCache:
    """Owned by one scoreboard, never shared with a full-study fit.

    All four SDID candidates use the same unaggregated fold, differ only
    in time weighting and augmentation, and fit the same donor weights.
    """

    fission: dict[str, list] | None = None
    sdid: dict[int, _SDIDFold] = field(default_factory=dict)


def _fit_fold(
    estimator: SCMToolsModel, study: StudyConfig, fold: int, cache: _FoldCache | None
) -> None:
    if cache is not None and isinstance(estimator, SDIDModel):
        estimator._cv_fold = cache.sdid.setdefault(fold, _SDIDFold())
        try:
            estimator.fit(study=study)
        finally:
            estimator._cv_fold = None
    else:
        cast(SupportsStudyFit, estimator).fit(study=study)


def build_model(
    model: ModelName,
    *,
    inference: Sequence[InferenceSpec] | None = None,
    do_backdating: bool = _MODEL_BASE_DEFAULTS["do_backdating"],
    confidence_level: float = _MODEL_BASE_DEFAULTS["confidence_level"],
    prediction_only: bool = False,
    ci_tails: CITails = _MODEL_BASE_DEFAULTS["ci_tails"],
    diagnostics: bool = True,
) -> SCMToolsModel:
    """Build one supported frequentist SCMTools estimator.

    ``diagnostics=False`` disables backdating, placebo sensitivity, and display
    work but keeps the requested inference. ``prediction_only`` also disables
    inference. Neither changes identity-affecting estimator options.
    """
    quiet = prediction_only or not diagnostics
    kwargs: dict[str, Any] = {
        "do_backdating": False if quiet else do_backdating,
        "confidence_level": confidence_level,
        "ci_tails": ci_tails,
    }
    if quiet:
        kwargs.update(
            {
                "do_placebo_analysis": False,
                "print_weights": False,
                "verbose": False,
            }
        )
    if prediction_only:
        kwargs["inference"] = []
    elif inference is not None:
        kwargs["inference"] = inference

    if model == "SC":
        return SCModel(**kwargs)  # pyre-ignore[6]
    if model == "SC_noInt":
        # pyrefly: ignore[bad-argument-type]
        return SCModel(fit_intercept=False, **kwargs)
    if model == "ASC":
        return ASCModel(lambda_=None, **kwargs)  # pyre-ignore[6]
    if model == "ASC_noInt":
        # pyrefly: ignore[bad-argument-type]
        return ASCModel(lambda_=None, fit_intercept=False, **kwargs)
    if model == "SDID":
        return SDIDModel(**kwargs)  # pyre-ignore[6]
    if model == "SDID_noTW":
        # pyrefly: ignore[bad-argument-type]
        return SDIDModel(use_time_weights=False, **kwargs)
    if model == "GSDID":
        return GSDIDModel(**kwargs)  # pyre-ignore[6]
    if model == "GSDID_noTW":
        return GSDIDModel(use_time_weights=False, **kwargs)  # pyre-ignore[6]
    raise ValueError(f"Unknown model name {model!r}")


def build_study(
    study: StudyConfig,
    *,
    panel: pd.DataFrame | None = None,
    treatment_ds: pd.Timestamp | None = None,
    aggregation_method: str | None = None,
) -> StudyConfig:
    """Rebuild a study while preserving the caller's column roles and covariates."""
    return StudyConfig(
        panel=study.panel.copy() if panel is None else panel,
        outcome_var=study.outcome_var,
        unit_id_var=study.unit_id_var,
        date_var=study.date_var,
        treatment_var=study.treatment_var,
        treatment_ds=study.treatment_ds if treatment_ds is None else treatment_ds,
        covariates=study.covariates,
        aggregation_method=aggregation_method,
    )


def _treated_series(model: object, key: str) -> pd.Series:
    """The treated column of `model.main_results[key]`, indexed by date; empty
    when the fit recorded none."""
    frame = (getattr(model, "main_results", None) or {}).get(key)
    if frame is None or frame.empty:
        return pd.Series(dtype=float)
    return frame[TREATED_COL].astype(float).set_axis(pd.to_datetime(frame.index))


def _fold_mse(
    observed: pd.Series, predicted: pd.Series, days: pd.DatetimeIndex
) -> float:
    """MSE over `days`; a missing or non-finite value on any of them raises."""
    residual = (observed.reindex(days) - predicted.reindex(days)).to_numpy(float)
    if residual.size == 0 or not np.isfinite(residual).all():
        raise ValueError("no scored day, or a missing or non-finite value on one")
    return float(np.mean(residual * residual))


def aggregation_for(model: ModelName) -> str | None:
    """Return the treated-unit aggregation required by a candidate.

    The SC and ASC variants are single-treated estimators, so a multi-treated study
    has to be collapsed to its treated mean before they can fit. The SDiD family
    handles multiple treated units natively.
    """
    return "mean" if model in ("SC", "SC_noInt", "ASC", "ASC_noInt") else None


def backdated_study(
    study: StudyConfig,
    pseudo_treatment_ds: "pd.Timestamp",
    *,
    n_post: int | None = None,
    aggregation_method: str | None = None,
) -> StudyConfig:
    """Builds the study for a backdated cutoff, such as a rolling-origin CV fold.

    Restricts the panel to the REAL pre-period (so no real post-treatment data leaks
    in) and treats `pseudo_treatment_ds` as the treatment date. The REAL treated unit
    is retained, so tracking is tested on its own trajectory at a null (effect-0)
    cutoff, catching treated-specific mistracking.

    Args:
        study: The real study.
        pseudo_treatment_ds: The backdated cutoff.
        n_post: Truncates the pseudo-post window to that many periods. Pass the
            real post-period length so each draw scores a window as long as the
            real one; otherwise the window runs to the end of the real
            pre-period, and averaging over a longer window flatters coverage and
            width.
        aggregation_method: Treated-unit aggregation passed to the
            `StudyConfig`.

    Returns:
        The placebo study.

    Raises:
        ValueError: `n_post` is below 1, or no real pre-period date falls on or
            after `pseudo_treatment_ds`.
    """
    date_var = study.date_var
    pre_only = study.panel[study.panel[date_var] < study.treatment_ds]
    if n_post is not None:
        window = [d for d in study.pre_periods if d >= pseudo_treatment_ds][:n_post]
        if n_post < 1 or not window:
            raise ValueError(
                f"The pseudo-post window is empty (n_post={n_post}, cutoff "
                f"{pseudo_treatment_ds}); it needs n_post >= 1 and a cutoff "
                "inside the real pre-period."
            )
        pre_only = pre_only[pre_only[date_var] <= window[-1]]
    return StudyConfig(
        panel=pre_only.copy(),
        outcome_var=study.outcome_var,
        unit_id_var=study.unit_id_var,
        date_var=date_var,
        covariates=study.covariates,
        treatment_var=study.treatment_var,
        treatment_ds=pseudo_treatment_ds,
        aggregation_method=aggregation_method,
    )


__all__ = [
    "CVScore",
    "DEFAULT_N_FOLDS",
    "FoldFailure",
    "ModelName",
    "Objective",
    "SupportsStudyFit",
    "aggregation_for",
    "backdated_study",
    "build_model",
    "build_study",
]
