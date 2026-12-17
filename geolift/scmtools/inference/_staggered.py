# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Refit-failure helpers shared by the inference engines, and helpers for the
donor-cell staggered coordinators."""

# Cap on draws per requested replicate when draws are rejected.
MAX_ATTEMPT_MULTIPLIER = 10


def minimum_remaining_donors(n_cells: int) -> int:
    """Preserve ordinary SDID for one cell; require two for joint inference."""
    return 1 if n_cells == 1 else 2


__all__ = [
    "MAX_ATTEMPT_MULTIPLIER",
    "minimum_remaining_donors",
]
