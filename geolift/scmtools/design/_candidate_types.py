# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Candidate methods, assignment sources and inspectable design collections."""

from __future__ import annotations

import json
from collections.abc import Mapping, Sequence
from dataclasses import asdict, dataclass, field
from typing import Any, cast, ClassVar, get_args, Literal, TYPE_CHECKING

from ..exceptions import _boundary
from ..utils.jsonable import jsonable

if TYPE_CHECKING:
    from .design import _PreparedDesign, DesignResult, Detectability, HistoricalWindow

AssignmentMethod = Literal["factor", "random"]


@_boundary
@dataclass(frozen=True)
class CandidateMethod:
    """An assignment method and its sampling options.

    `name` is "factor" or "random". `budget_aware` applies to random sampling.
    Deterministic methods run once; stochastic methods repeat within the draw
    limit. Future stochastic selectors share the same seeded draw interface.
    """

    name: AssignmentMethod
    budget_aware: bool = False

    def __post_init__(self) -> None:
        if self.name not in get_args(AssignmentMethod):
            raise ValueError(
                f"unknown candidate method {self.name!r}; expected {get_args(AssignmentMethod)}."
            )
        if not isinstance(self.budget_aware, bool):
            raise TypeError("candidate `budget_aware` must be a bool.")
        if self.name == "factor" and self.budget_aware:
            raise ValueError("factor candidates do not support `budget_aware`.")

    @property
    def stochastic(self) -> bool:
        return self.name == "random"


def normalize_methods(
    methods: Sequence[CandidateMethod | str], budget_aware: bool
) -> tuple[CandidateMethod, ...]:
    if isinstance(methods, (str, bytes)):
        raise TypeError("`methods` must be a sequence of candidate methods.")
    result = tuple(
        method
        if isinstance(method, CandidateMethod)
        else CandidateMethod(
            cast(AssignmentMethod, method),
            budget_aware if method == "random" else False,
        )
        for method in methods
    )
    if not result or len(set(result)) != len(result):
        raise ValueError(
            "`methods` must be nonempty and contain no repeated method/options pairs."
        )
    return result


@_boundary
@dataclass(frozen=True)
class CandidateSource:
    """A producing method, seed and zero-based draw within that method.

    Stochastic draws use a seed-local stream. Reproduce a later draw by
    replaying that method's earlier draws with the same request. Factor has
    no seed. Duplicate assignments retain all their producing sources.
    """

    method: CandidateMethod
    seed: int | None
    draw: int


@_boundary
@dataclass(frozen=True)
class DesignCandidate:
    """An assignment snapshot, training-only validation and every source.

    `candidate_id` is the assignment hash. `design` uses the normal cost,
    eligibility and exclusion fields; its final detectability is not evaluated
    until `evaluate_design_candidate`. `score` is guarded relative MDE, or
    average MDE for an average-scale request; None means validation cannot
    rank this candidate. A failed validation keeps the assignment visible.
    """

    candidate_id: str
    design: DesignResult
    validation: Detectability
    score: float | None
    sources: tuple[CandidateSource, ...]

    def to_dict(self) -> dict[str, Any]:
        return cast(dict[str, Any], jsonable(asdict(self)))


@_boundary
@dataclass(frozen=True, kw_only=True)
class DesignCandidatesResult:
    """Unique assignments in generation order, with bounded-search evidence.

    `status` is "complete" when the requested count was reached, "partial" when
    fewer unique assignments were found, or a normal design failure status.
    `termination` distinguishes the count target, draw limit and exhausted
    deterministic methods. `trials` records every draw, including duplicates
    and numerical failures. `best` reads validation scores only.

    JSON preserves candidate evidence, not the private prepared panel needed
    for final evaluation. Keep the live collection to evaluate a choice.
    """

    engine: ClassVar[str] = "python"

    status: Literal[
        "complete", "partial", "infeasible", "insufficient_history", "search_failed"
    ]
    termination: str
    methods: tuple[CandidateMethod, ...]
    requested_candidates: int
    validation_periods: int
    candidates: tuple[DesignCandidate, ...] = ()
    draws: int = 0
    duplicates: int = 0
    trials: tuple[Mapping[str, Any], ...] = ()
    reason: str | None = None
    _prepared: _PreparedDesign = field(repr=False, compare=False)

    @property
    def best(self) -> DesignCandidate | None:
        usable = [
            candidate for candidate in self.candidates if candidate.score is not None
        ]
        return (
            min(usable, key=lambda candidate: cast(float, candidate.score))
            if usable
            else None
        )

    @property
    def window(self) -> HistoricalWindow:
        return self._prepared.result.window

    def to_dict(self) -> dict[str, Any]:
        """Version 3: `status` reads "complete" and the trials' statuses follow
        `DesignResult` version 6; version 2 used "ok"."""
        shared = self._prepared.result.to_dict()
        return {
            "schema_version": 3,
            "status": self.status,
            "termination": self.termination,
            "reason": self.reason,
            "methods": jsonable([asdict(method) for method in self.methods]),
            "requested_candidates": self.requested_candidates,
            "validation_periods": self.validation_periods,
            "cost_arm": shared["cost_arm"],
            "requested_cost_share": shared["requested_cost_share"],
            "excluded_cost": shared["excluded_cost"],
            "zero_filled_cells": shared["zero_filled_cells"],
            "draws": self.draws,
            "duplicates": self.duplicates,
            "window": shared["window"],
            "provenance": shared["provenance"],
            "total_cost": shared["total_cost"],
            "excluded_units": shared["excluded_units"],
            "cost_arm_ineligible_units": shared["cost_arm_ineligible_units"],
            "unmet_constraints": shared["unmet_constraints"],
            "validity_warnings": shared["validity_warnings"],
            "trials": jsonable(self.trials),
            "candidates": [candidate.to_dict() for candidate in self.candidates],
        }

    def to_json(self) -> str:
        return json.dumps(self.to_dict(), allow_nan=False, sort_keys=True)
