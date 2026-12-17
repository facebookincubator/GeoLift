# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Design-stage estimator selection, run only when `DesignConfig.selection` is set.

Candidates are scored by held-out prediction MSE on the training window only,
with the `selection.cv` objectives on a pseudo-study treated from the last
training day. Rolling origin scores the last five 5-day blocks before that day,
each fold seeing days through its block's end only. Full fission sets the treated
units' outcomes from that day on aside, splits every other training count into five
seed-0 multinomial pieces shared by all candidates and scores every day before it.
A failed fold disqualifies a candidate; the lowest mean MSE wins, ties keeping
candidate order. The assignment being scored was itself chosen on the same training
days.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import get_args, Literal

from ..configs import StudyConfig
from ..selection.cv._common import CVScore, DEFAULT_N_FOLDS, ModelName
from ..selection.cv.rolling_origin import DEFAULT_BLOCK_SIZE, rolling_origin_windows
from ..selection.cv.select import CVObjective, score_cv_candidate

SINGLE_UNIT_CANDIDATES: tuple[ModelName, ...] = get_args(ModelName)
MULTI_UNIT_CANDIDATES: tuple[ModelName, ...] = (
    "SDID",
    "SDID_noTW",
    "GSDID",
    "GSDID_noTW",
)
ROLLING_SCORED_PERIODS = DEFAULT_BLOCK_SIZE * DEFAULT_N_FOLDS


@dataclass(frozen=True)
class DesignSelection:
    """Every candidate's score or failure, and the winner.

    Attributes:
        objective: "rolling_origin" or "full_fission".
        status: "selected", or "unavailable" when no candidate scored every fold or
            selection failed.
        winner: Lowest mean MSE, ties keeping candidate order.
        candidates: Each candidate's score, in candidate order.
        scored_periods: Training days scored per candidate.
        score_windows: First and last scored dates, one pair per rolling
            block or one for fission.
        reason: Why the status is "unavailable".
    """

    objective: CVObjective
    status: Literal["selected", "unavailable"]
    winner: str | None
    candidates: tuple[CVScore, ...]
    scored_periods: int
    score_windows: tuple[tuple[str, str], ...]
    reason: str | None = None


def select_estimator(
    objective: CVObjective, study: StudyConfig, n_treated: int
) -> DesignSelection:
    """Score every candidate on `study`'s pre-period and pick the winner."""
    names = SINGLE_UNIT_CANDIDATES if n_treated == 1 else MULTI_UNIT_CANDIDATES
    scores = tuple(
        score_cv_candidate(n, study=study, objective=objective) for n in names
    )
    windows = (
        rolling_origin_windows(study)
        if objective == "rolling_origin"
        else [study.pre_periods]
    )
    usable = [s for s in scores if math.isfinite(s.score)]
    winner = min(usable, key=lambda s: s.score) if usable else None
    return DesignSelection(
        objective=objective,
        status="selected" if winner else "unavailable",
        winner=winner.model if winner else None,
        candidates=scores,
        scored_periods=sum(len(w) for w in windows),
        score_windows=tuple(
            (w[0].date().isoformat(), w[-1].date().isoformat()) for w in windows
        ),
        reason=None if winner else "no candidate scored every fold",
    )
