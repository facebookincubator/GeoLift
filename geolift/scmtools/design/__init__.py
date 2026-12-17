# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Experiment design; see `design.py`."""

from ._candidate_types import (
    CandidateMethod,
    CandidateSource,
    DesignCandidate,
    DesignCandidatesResult,
)
from .candidates import design_candidates, evaluate_design_candidate
from .design import (
    design_study,
    DesignConfig,
    DesignResult,
    Detectability,
    ExcludedUnit,
    HistoricalWindow,
    model_from_specification,
)

__all__ = [
    "CandidateMethod",
    "CandidateSource",
    "DesignCandidate",
    "DesignCandidatesResult",
    "design_candidates",
    "evaluate_design_candidate",
    "DesignConfig",
    "DesignResult",
    "Detectability",
    "ExcludedUnit",
    "HistoricalWindow",
    "design_study",
    "model_from_specification",
]
