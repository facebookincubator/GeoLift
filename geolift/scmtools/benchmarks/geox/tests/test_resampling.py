# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import unittest

import numpy as np

from ..resampling import sample_circular_blocks


class CircularBlockResamplingTest(unittest.TestCase):
    def test_uses_daily_starts_wraps_and_preserves_row_vectors(self) -> None:
        values = np.column_stack((np.arange(5), np.arange(5) + 100))
        sampled = sample_circular_blocks(
            values,
            n_output=9,
            block_days=4,
            rng=np.random.default_rng(0),
        )
        self.assertEqual(sampled.shape, (9, 2))
        np.testing.assert_array_equal(sampled[:, 1] - sampled[:, 0], np.full(9, 100))
        for block_start in range(0, 9, 4):
            block = sampled[block_start : block_start + 4, 0]
            self.assertTrue((np.diff(block) % 5 == 1).all())
        self.assertTrue((sampled[[0, 4, 8], 0] % 4 != 0).any())

    def test_zero_output_preserves_trailing_shape(self) -> None:
        values = np.ones((5, 3))
        sampled = sample_circular_blocks(
            values,
            n_output=0,
            block_days=4,
            rng=np.random.default_rng(1),
        )
        self.assertEqual(sampled.shape, (0, 3))
