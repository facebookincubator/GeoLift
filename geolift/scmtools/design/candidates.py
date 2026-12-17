# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Generate mixed-method candidates; evaluate the reserved block after choosing."""

from __future__ import annotations

from collections.abc import Sequence
from dataclasses import asdict, replace

import numpy as np

from ..exceptions import _boundary
from ..methods._model_base import routed
from ..utils.jsonable import jsonable
from ..utils.parallel import single_threaded_blas
from ._candidate_types import CandidateMethod, DesignCandidatesResult, normalize_methods
from .design import (
    _candidate_search,
    _candidate_validation_config,
    _evaluate_design,
    _method_config,
    _prepare_design,
    _with_test_lengths,
    DesignConfig,
    DesignResult,
)


def _positive_int(name: str, value: object) -> int:
    if isinstance(value, bool) or not isinstance(value, (int, np.integer)) or value < 1:
        raise ValueError(f"`{name}` must be a positive int; got {value!r}.")
    return int(value)


@_boundary
def design_candidates(
    config: DesignConfig,
    *,
    methods: Sequence[CandidateMethod | str] = ("random",),
    n_candidates: int = 10,
    max_draws: int = 100,
    validation_periods: int | None = None,
) -> DesignCandidatesResult:
    """Generate unique candidates using one prepared panel and constraint set.

    Methods run in caller order, round-robin. Deterministic methods run once;
    stochastic methods repeat up to `max_draws` total attempts. Strings inherit
    the request's random budget option; explicit `CandidateMethod` overrides it.
    Every assignment has the same cost denominator, guards and forced units.
    Validation uses the training tail (default: `test_periods`); final test
    periods never rank candidates. Disabled inference keeps assignments with
    an unavailable score. Returns fewer candidates with a reason on exhaustion.

    Examples:
        >>> import pandas as pd
        >>> from geolift.scmtools import DesignConfig, design_candidates
        >>> panel = pd.MultiIndex.from_product(
        ...     [range(6), pd.date_range("2025-01-01", periods=17)],
        ...     names=["unit", "ds"],
        ... ).to_frame(index=False)
        >>> panel["y"] = 30.0 + 2 * panel["unit"] + panel["ds"].dt.day % 3
        >>> config = DesignConfig(
        ...     panel=panel, outcome_var="y", unit_id_var="unit", date_var="ds",
        ...     frequency="D", cost_arm="treated", cost_share=0.2,
        ...     training_periods=14, test_periods=3, inference=[],
        ... )
        >>> choices = design_candidates(config, methods=("factor", "random"), n_candidates=2)
        >>> choices.status, len(choices.candidates)
        ('complete', 2)
        >>> choices.candidates[0].design.detectability.status
        'not_evaluated'

    See `evaluate_design_candidate` for evaluating a chosen assignment.
    """
    if (rust := routed("design_candidates")) is not None:
        return rust(
            config,
            methods=methods,
            n_candidates=n_candidates,
            max_draws=max_draws,
            validation_periods=validation_periods,
        )
    names = normalize_methods(methods, config.budget_aware)
    count = _positive_int("n_candidates", n_candidates)
    limit = _positive_int("max_draws", max_draws)
    periods = _positive_int(
        "validation_periods",
        validation_periods
        if validation_periods is not None
        else config.validation_periods or config.test_periods,
    )
    validation = _candidate_validation_config(config, periods)
    with single_threaded_blas():
        return _candidate_search(
            _prepare_design(config), names, count, limit, validation
        )


@_boundary
def evaluate_design_candidate(
    result: DesignCandidatesResult, candidate_id: str
) -> DesignResult:
    """Evaluate one stored assignment on the final reserved block.

    Reuses the prepared window and constraints, even if the caller subsequently
    edits the input panel. Unknown IDs raise ValueError. Estimator selection
    runs on the full training window before the final fit, and
    `mde_test_periods` fills `mde_by_test_periods`, as in `design_study`.
    """
    if (rust := routed("evaluate_design_candidate", result)) is not None:
        return rust(result, candidate_id)
    candidate = next(
        (item for item in result.candidates if item.candidate_id == candidate_id), None
    )
    if candidate is None:
        raise ValueError(f"unknown design candidate {candidate_id!r}.")
    config = _method_config(result._prepared.config, candidate.sources[0].method)
    with single_threaded_blas():
        evaluated = _evaluate_design(result._prepared, candidate.design, config=config)
        if config.mde_test_periods:
            evaluated = _with_test_lengths(result._prepared, evaluated, config=config)
    return replace(
        evaluated,
        provenance={
            **evaluated.provenance,
            "candidate_sources": jsonable(
                [asdict(source) for source in candidate.sources]
            ),
        },
    )
