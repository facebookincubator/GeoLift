# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Select a fitted SCMTools estimator by held-out cross-validation error."""

from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass, field, replace
from typing import cast, ClassVar, get_args, Literal

import numpy as np

from ...configs import _MODEL_BASE_DEFAULTS, StudyConfig
from ...exceptions import _boundary
from ...inference.config import InferenceSpec
from ...methods._model_base import routed
from ...methods.base import SCMToolsModel
from ...utils.constants import validate_confidence_level, validate_int
from ...utils.main import warn_caller
from ._common import (
    _FoldCache,
    aggregation_for,
    build_model,
    build_study,
    CVScore,
    DEFAULT_N_FOLDS,
    FoldFailure,
    ModelName,
    SupportsStudyFit,
)
from .full_fission import full_fission_fold_mses
from .rolling_origin import DEFAULT_BLOCK_SIZE, rolling_origin_fold_mses


CVObjective = Literal["rolling_origin", "full_fission"]
DEFAULT_CANDIDATES: tuple[ModelName, ...] = (
    "SC",
    "SC_noInt",
    "ASC",
    "ASC_noInt",
    "SDID",
    "SDID_noTW",
    "GSDID",
    "GSDID_noTW",
)
_MULTI_TREATED_CANDIDATES: tuple[ModelName, ...] = (
    "SDID",
    "SDID_noTW",
    "GSDID",
    "GSDID_noTW",
)


@_boundary
@dataclass
class CVSelection:
    """The winning full-pre fit and every candidate's held-out score.

    Attributes:
        estimator: The winning candidate, or None when no candidate qualified.
        objective: The held-out objective used.
        score: The winner's held-out score; `inf` when there is no winner.
        model: The winner's full-pre fit; None when there is no winner or after
            `release_models`.
        candidates: Every candidate's score and error, in candidate order.
        error: Why there is no winner; empty otherwise.
    """

    engine: ClassVar[str] = "python"

    estimator: ModelName | None
    objective: CVObjective
    score: float
    model: SCMToolsModel | None
    candidates: list[CVScore] = field(default_factory=list)
    error: str = ""

    def release_models(self) -> None:
        """Drops the retained winner model after the caller extracts its result."""
        self.model = None


@_boundary
def select_estimator_by_cv(
    study: StudyConfig,
    *,
    candidates: Sequence[ModelName] | None = None,
    objective: CVObjective,
    block_size: int = DEFAULT_BLOCK_SIZE,
    n_folds: int = DEFAULT_N_FOLDS,
    seed: int = 0,
    K: int = 5,
    inference: Sequence[InferenceSpec] | None = None,
    confidence_level: float = _MODEL_BASE_DEFAULTS["confidence_level"],
    diagnostics: bool = True,
) -> CVSelection:
    """Scores every candidate, refits the finite scorers on the full
    pre-period from the lowest score up, and returns the first that refits.

    Args:
        study: The study to select on.
        candidates: Candidate model names, at least one; an explicit sequence
            overrides the default. With one treated unit in `study.panel`,
            defaults to SC, SC_noInt, ASC, ASC_noInt, SDID, SDID_noTW, GSDID
            and GSDID_noTW. With more, defaults to SDID, SDID_noTW, GSDID and
            GSDID_noTW.
        objective: Held-out error to score by: "rolling_origin" or "full_fission".
        block_size: Periods per rolling-origin window, at least 1;
            rolling-origin only.
        n_folds: Most rolling-origin windows; rolling-origin only.
        seed: Seed for the full-fission split; full-fission only.
        K: Number of full-fission folds, at least 2; full-fission only.
        inference: Inference specs for the full-pre refits; None uses each
            model's default.
        confidence_level: Confidence level of the full-pre refits.
        diagnostics: Run backdating and sensitivity diagnostics on the
            returned fit. Disable when only the winner and scores are needed.

    Returns:
        The selection. The winner is the lowest finite score whose full-pre
        refit succeeds, ties going to the earlier candidate; candidates after
        it are not refit. Fold and refit failures are recorded per candidate
        rather than raised, and when no candidate is eligible `estimator` and
        `model` are None and `error` says why.

    Raises:
        TypeError: `block_size`, `K` or `confidence_level` has the wrong type.
        ValueError: `candidates` is empty, `objective` is unknown, or
            `block_size`, `K` or `confidence_level` is out of range; raised
            before any fit.
    """
    if (rust := routed("select_estimator_by_cv")) is not None:
        return rust(
            study,
            candidates=candidates,
            objective=objective,
            block_size=block_size,
            n_folds=n_folds,
            seed=seed,
            K=K,
            inference=inference,
            confidence_level=confidence_level,
            diagnostics=diagnostics,
        )
    if objective not in get_args(CVObjective):
        raise _unknown_objective(objective)
    if objective == "rolling_origin":
        validate_int("block_size", block_size, minimum=1)
    else:
        validate_int("K", K, minimum=2)
    validate_confidence_level(confidence_level)
    if inference is not None:
        inference = tuple(inference)
    candidates = tuple(
        (
            DEFAULT_CANDIDATES
            if len(study.treated_units) == 1
            else _MULTI_TREATED_CANDIDATES
        )
        if candidates is None
        else candidates
    )
    if not candidates:
        raise ValueError("`candidates` must name at least one model.")
    cache = _FoldCache()
    scoreboard = [
        score_cv_candidate(
            candidate,
            study=study,
            objective=objective,
            block_size=block_size,
            n_folds=n_folds,
            seed=seed,
            K=K,
            _cache=cache,
        )
        for candidate in candidates
    ]

    del cache  # Release the fission panels before the full refit.
    ranked = sorted(
        (i for i, scored in enumerate(scoreboard) if math.isfinite(scored.score)),
        key=lambda i: scoreboard[i].score,
    )
    for i in ranked:
        candidate = scoreboard[i].model
        try:
            full_study = build_study(
                study, aggregation_method=aggregation_for(candidate)
            )
            estimator = build_model(
                candidate,
                inference=inference,
                diagnostics=diagnostics,
                confidence_level=confidence_level,
            )
            cast(SupportsStudyFit, estimator).fit(study=full_study)
        except Exception as error:
            warn_caller(f"Full-pre refit failed for {candidate}, excluded: {error}")
            scoreboard[i] = replace(
                scoreboard[i], error=f"full-pre refit failed: {error}"
            )
            continue
        return CVSelection(
            estimator=candidate,
            objective=objective,
            score=scoreboard[i].score,
            model=estimator,
            candidates=scoreboard,
        )
    return CVSelection(
        estimator=None,
        objective=objective,
        score=float("inf"),
        model=None,
        candidates=scoreboard,
        error="no candidate produced both a finite CV score and a usable full-pre fit",
    )


def _unknown_objective(objective: str) -> ValueError:
    return ValueError(f"Unknown CV objective {objective!r}")


def score_cv_candidate(
    model: ModelName,
    *,
    study: StudyConfig,
    objective: CVObjective,
    block_size: int = DEFAULT_BLOCK_SIZE,
    n_folds: int = DEFAULT_N_FOLDS,
    seed: int = 0,
    K: int = 5,
    _cache: _FoldCache | None = None,
) -> CVScore:
    """Scores one candidate by held-out error.

    Args:
        model: Candidate name.
        study: The study to score on.
        objective: "rolling_origin" or "full_fission".
        block_size: Periods per rolling-origin window; rolling-origin only.
        n_folds: Most rolling-origin windows; rolling-origin only.
        seed: Seed for the full-fission split; full-fission only.
        K: Number of full-fission folds; full-fission only.

    Returns:
        The mean and per-fold MSEs, or an `inf` score with the reason when a fold
        fails or none is usable.

    Raises:
        ValueError: `objective` is unknown or its parameters are invalid.
    """
    try:
        if objective == "rolling_origin":
            mses = rolling_origin_fold_mses(
                model,
                study=study,
                block_size=block_size,
                n_folds=n_folds,
                _cache=_cache,
            )
        elif objective == "full_fission":
            mses = full_fission_fold_mses(
                model, study=study, K=K, seed=seed, _cache=_cache
            )
        else:
            raise _unknown_objective(objective)
    except FoldFailure as error:
        return CVScore(model=model, score=float("inf"), error=str(error))
    if not mses:
        return CVScore(model=model, score=float("inf"), error="no usable fold")
    return CVScore(model=model, score=float(np.mean(mses)), fold_mses=tuple(mses))


__all__ = [
    "CVObjective",
    "CVSelection",
    "DEFAULT_CANDIDATES",
    "score_cv_candidate",
    "select_estimator_by_cv",
]
