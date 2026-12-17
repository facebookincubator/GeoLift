# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Observable, pre-fit inference routing for donor-cell staggered SDID."""

from __future__ import annotations

from typing import TypeAlias

from ..configs import StaggeredCells
from ..exceptions import InferenceWarning
from .staggered_bootstrap import StaggeredBootstrap
from .staggered_placebo import StaggeredPlacebo


StaggeredInferenceSpec: TypeAlias = StaggeredBootstrap | StaggeredPlacebo
_DONOR_RICH_THRESHOLD = 30
_BENCHMARK_MIN_MULTI_TREATED = 10


class StaggeredInferenceWarning(InferenceWarning):
    """Warning about the calibration or execution of staggered SDID inference."""


def resolve_staggered_inference(
    requested: tuple[StaggeredInferenceSpec, ...] | None,
    *,
    n_treated_units: int,
) -> tuple[StaggeredInferenceSpec, ...]:
    """Returns the inference specs a staggered SDID fit runs.

    Args:
        requested: The caller's specs; None selects the default.
        n_treated_units: Total treated units in the study.

    Returns:
        `requested` when given; otherwise `StaggeredPlacebo()` for one treated
        unit and `StaggeredBootstrap(freeze_regularization=True)` for more.
    """
    if requested is not None:
        return requested
    if n_treated_units == 1:
        return (StaggeredPlacebo(),)
    return (StaggeredBootstrap(freeze_regularization=True),)


def staggered_inference_notices(
    cells: StaggeredCells,
    *,
    n_treated_units: int,
    inference: tuple[StaggeredInferenceSpec, ...],
) -> tuple[str, ...]:
    """Returns calibration notices for a staggered SDID study.

    Args:
        cells: The donor cells.
        n_treated_units: Total treated units in the study.
        inference: The specs the fit runs; empty gives no notices.

    Returns:
        A notice when the smallest donor pool has fewer than 30 units, and one
        when there are 2 to 9 treated units.
    """
    if not inference:
        return ()
    notices: list[str] = []
    min_pool = min(len(cell.donor_units) for cell in cells)
    if min_pool < _DONOR_RICH_THRESHOLD:
        notices.append(
            f"The smallest donor pool has {min_pool} units, below the "
            f"donor-rich threshold of {_DONOR_RICH_THRESHOLD} used to benchmark "
            "staggered inference. Interval calibration may be weaker in "
            "donor-poor studies."
        )
    if 1 < n_treated_units < _BENCHMARK_MIN_MULTI_TREATED:
        notices.append(
            f"This study has {n_treated_units} total treated units. Staggered "
            "multi-treated inference was benchmarked with at least 10; calibration "
            "for 2 to 9 is not established."
        )
    return tuple(notices)


__all__ = [
    "StaggeredInferenceSpec",
    "StaggeredInferenceWarning",
    "resolve_staggered_inference",
    "staggered_inference_notices",
]
