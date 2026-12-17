# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Circular daily block resampling shared by the Google-calibrated GeoX generators."""

from __future__ import annotations

import numpy as np


def sample_circular_blocks(
    values: np.ndarray,
    *,
    n_output: int,
    block_days: int,
    rng: np.random.Generator,
) -> np.ndarray:
    """Sample overlapping circular blocks along the first array axis."""
    if values.ndim < 1 or values.shape[0] == 0:
        raise ValueError("values must have a non-empty first axis")
    if n_output < 0:
        raise ValueError("n_output must be non-negative")
    if block_days <= 0:
        raise ValueError("block_days must be positive")
    if n_output == 0:
        return values[:0].copy()

    n_blocks = (n_output + block_days - 1) // block_days
    starts = rng.integers(0, values.shape[0], size=n_blocks)
    offsets = np.arange(block_days, dtype=int)
    indices = (starts[:, None] + offsets[None, :]) % values.shape[0]
    return values[indices.reshape(-1)[:n_output]].copy()
