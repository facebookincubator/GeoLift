# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Mixed-method geo candidates with the same presets and handoff as GeoLift design."""

from __future__ import annotations

import json
import warnings
from collections.abc import Mapping, Sequence
from dataclasses import dataclass, field
from typing import Any, cast, Literal

from .design import (
    _boundary,
    _excluded_records,
    _geo_design_result,
    _geo_error,
    _geo_provenance,
    _geo_text,
    _geo_warning,
    _run_with_fallback,
    _saved_provenance,
    _with_exposed_cap,
    GeoDesignConfig,
    GeoDesignResult,
)
from .scmtools import (
    CandidateMethod,
    CandidateSource,
    design_candidates,
    DesignCandidate,
    DesignCandidatesResult,
    Detectability,
    evaluate_design_candidate,
    HistoricalWindow,
)


@_boundary
@dataclass(frozen=True)
class GeoDesignCandidate:
    """A geo assignment, validation score and every producing method/source.

    `candidate_id` is the geo assignment hash. `design` has holdout/exposed and
    treated/donor geos with the normal geo presets; final MDE is not evaluated.
    `validation` and `score` read training periods only. Failed validation keeps
    the assignment visible. Choose by ID with `evaluate_geo_design_candidate`.
    """

    candidate_id: str
    design: GeoDesignResult
    _candidate: DesignCandidate = field(repr=False, compare=False)

    @property
    def validation(self) -> Detectability:
        return self._candidate.validation

    @property
    def score(self) -> float | None:
        return self._candidate.score

    @property
    def sources(self) -> tuple[CandidateSource, ...]:
        return self._candidate.sources

    def to_dict(self) -> dict[str, Any]:
        record = self._candidate.to_dict()
        return {
            "candidate_id": self.candidate_id,
            "design": self.design.to_dict(),
            "validation": record["validation"],
            "score": self.score,
            "sources": record["sources"],
        }


@_boundary
@dataclass(frozen=True)
class GeoDesignCandidatesResult:
    """Geo candidates in generation order, with draw/exhaustion evidence.

    The core collection is available as `design`. Properties mirror its counts
    and status. JSON uses geo names and IDs; it omits the prepared panel. Keep
    this live result to evaluate a chosen candidate. `best` uses validation only.
    """

    candidates: tuple[GeoDesignCandidate, ...]
    design: DesignCandidatesResult = field(repr=False, compare=False)
    _config: GeoDesignConfig = field(repr=False, compare=False)
    # The fallback warning, kept in every design's `validity_warnings`.
    _note: str | None = field(default=None, repr=False, compare=False)

    @property
    def status(
        self,
    ) -> Literal[
        "complete", "partial", "infeasible", "insufficient_history", "search_failed"
    ]:
        return self.design.status

    @property
    def termination(self) -> str:
        return self.design.termination

    @property
    def methods(self) -> tuple[CandidateMethod, ...]:
        return self.design.methods

    @property
    def requested_candidates(self) -> int:
        return self.design.requested_candidates

    @property
    def validation_periods(self) -> int:
        return self.design.validation_periods

    @property
    def draws(self) -> int:
        return self.design.draws

    @property
    def duplicates(self) -> int:
        return self.design.duplicates

    @property
    def window(self) -> HistoricalWindow:
        return self.design.window

    @property
    def reason(self) -> str | None:
        reason = self.design.reason
        return _geo_text(reason, self._config.intervention) if reason else None

    @property
    def best(self) -> GeoDesignCandidate | None:
        best = self.design.best
        return next(
            (
                candidate
                for candidate in self.candidates
                if best and candidate._candidate.candidate_id == best.candidate_id
            ),
            None,
        )

    @property
    def trials(self) -> tuple[Mapping[str, Any], ...]:
        ids = {
            candidate._candidate.candidate_id: candidate.candidate_id
            for candidate in self.candidates
        }
        return tuple(
            _geo_trial(trial, ids, self._config) for trial in self.design.trials
        )

    def to_dict(self) -> dict[str, Any]:
        """Version 3: `status` reads "complete" and the trials' statuses follow
        SCMTools design result version 6; version 2 used "ok"."""
        record = self.design.to_dict()
        provenance = _geo_provenance(
            record["provenance"], self._config.intervention, None
        )
        return {
            "schema_version": 3,
            "status": self.status,
            "termination": self.termination,
            "intervention": self._config.intervention.value,
            "reason": self.reason,
            "requested_candidates": self.requested_candidates,
            "validation_periods": self.validation_periods,
            "requested_holdout_share": self._config.holdout_share,
            "excluded_volume": record["excluded_cost"],
            "zero_filled_cells": record["zero_filled_cells"],
            "methods": record["methods"],
            "draws": self.draws,
            "duplicates": self.duplicates,
            "window": record["window"],
            "volume_denominator": record["total_cost"],
            "provenance": _saved_provenance(
                provenance,
                _with_exposed_cap(
                    self._config, provenance, has_holdout=bool(self.candidates)
                ),
            ),
            "excluded_geos": _excluded_records(record["excluded_units"]),
            "ineligible_holdout_geos": _excluded_records(
                record["cost_arm_ineligible_units"]
            ),
            "unmet_constraints": [
                _geo_text(reason, self._config.intervention)
                for reason in record["unmet_constraints"]
            ],
            "validity_warnings": [
                _geo_text(reason, self._config.intervention)
                for reason in record["validity_warnings"]
            ]
            + ([] if self._note is None else [self._note]),
            "trials": list(self.trials),
            "candidates": [candidate.to_dict() for candidate in self.candidates],
        }

    def to_json(self) -> str:
        return json.dumps(self.to_dict(), allow_nan=False, sort_keys=True)


def _geo_trial(
    trial: Mapping[str, Any], ids: Mapping[str, str], config: GeoDesignConfig
) -> dict[str, Any]:
    reason = trial["reason"]
    return {
        **{key: value for key, value in trial.items() if key != "treated_unit_ids"},
        "treated_geos": list(trial["treated_unit_ids"]),
        "candidate_id": ids.get(trial["candidate_id"]),
        "duplicate_of": ids.get(trial["duplicate_of"]),
        "reason": _geo_text(reason, config.intervention) if reason else None,
    }


def _geo_candidates(
    config: GeoDesignConfig, core: DesignCandidatesResult, note: str | None
) -> GeoDesignCandidatesResult:
    candidates = []
    for candidate in core.candidates:
        geo = _geo_design_result(config, candidate.design, note)
        candidates.append(
            GeoDesignCandidate(
                cast(str, geo.provenance["assignment_hash"]), geo, candidate
            )
        )
    return GeoDesignCandidatesResult(tuple(candidates), core, config, note)


@_boundary
def design_geo_candidates(
    config: GeoDesignConfig,
    *,
    methods: Sequence[CandidateMethod | str] = ("random",),
    n_candidates: int = 10,
    max_draws: int = 100,
    validation_periods: int | None = None,
) -> GeoDesignCandidatesResult:
    """Generate and validate unique geo assignments with one prepared panel.

    Supports factor and random methods, both interventions, forced/excluded
    geos, volume columns and per-geo guards, with the default size limits and
    fallback of `GeoDesignConfig`. Methods and draw limits follow
    SCMTools `design_candidates`. The final test block is evaluated only after
    choosing. A fixed `holdout_geos` requests one assignment and must use
    `design_geo_study`, so it is never silently randomized here.

    Examples:
        >>> import pandas as pd
        >>> from geolift import GeoDesignConfig, design_geo_candidates
        >>> panel = pd.MultiIndex.from_product(
        ...     [[f"com-{500+i}" for i in range(6)], pd.date_range("2025-01-01", periods=17)],
        ...     names=["geo", "ds"],
        ... ).to_frame(index=False)
        >>> panel["y"] = 30.0 + panel["geo"].str[-1].astype(int) + panel["ds"].dt.day % 3
        >>> config = GeoDesignConfig(
        ...     panel=panel, outcome_var="y", geo_var="geo", date_var="ds",
        ...     intervention="GO_DARK", holdout_share=0.2,
        ...     training_periods=14, test_periods=3, inference=[],
        ... )
        >>> choices = design_geo_candidates(config, methods=("factor", "random"), n_candidates=2)
        >>> choices.status, len(choices.candidates)
        ('complete', 2)

        Every one of the six geos holds more than the GO_DARK default cap of
        `holdout_share / 5`, so the search reran without the cap and kept a note:

        >>> choices.candidates[0].design.validity_warnings[-1].split(":")[0]
        'dropped the GO_DARK default max_geo_share=0.04'
    """
    if config.holdout_geos is not None:
        raise ValueError("`holdout_geos` fixes one assignment; use `design_geo_study`.")
    core, messages, note = _run_with_fallback(
        config,
        lambda design: design_candidates(
            design,
            methods=methods,
            n_candidates=n_candidates,
            max_draws=max_draws,
            validation_periods=validation_periods,
        ),
        lambda core: (core.status, core.reason),
    )
    for message, category in messages:
        warnings.warn(message, category, stacklevel=2)
    return _geo_candidates(config, core, note)


@_boundary
def evaluate_geo_design_candidate(
    result: GeoDesignCandidatesResult, candidate_id: str
) -> GeoDesignResult:
    """Evaluate a chosen geo candidate on the final reserved MDE block.

    Reuses the panel snapshot, geo presets and complete assignment. Unknown
    IDs raise ValueError. The returned result has the normal declaration and
    analysis handoff, including the estimator and inference specification.
    """
    candidate = next(
        (item for item in result.candidates if item.candidate_id == candidate_id), None
    )
    if candidate is None:
        raise ValueError(f"unknown geo design candidate {candidate_id!r}.")
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        try:
            core = evaluate_design_candidate(
                result.design, candidate._candidate.candidate_id
            )
        except (TypeError, ValueError) as exc:
            raise _geo_error(exc, result._config.intervention) from exc
    for warning in caught:
        warnings.warn(
            _geo_warning(warning, result._config.intervention),
            warning.category,
            stacklevel=2,
        )
    return _geo_design_result(result._config, core, result._note)
