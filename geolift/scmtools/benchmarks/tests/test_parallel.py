# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for `benchmarks.parallel.parallel_reps`."""

import os
from unittest import TestCase

from ..parallel import parallel_reps


def _square(x: int) -> int:
    return x * x


class ParallelRepsTest(TestCase):
    def test_serial_matches_pooled_and_preserves_order(self) -> None:
        """The serial (`workers=1`) and pooled (`workers>1`) paths return the same
        results in `items` order: reps are independent, so the layout can't change
        the result."""
        items = list(range(6))
        expected = [x * x for x in items]
        self.assertEqual(parallel_reps(items, _square, workers=1), expected)
        # Save/restore the env var the pooled path pins in-process (harmless if
        # `create_pool` degrades to its serial stand-in under the test cgroup).
        prev = os.environ.get("SCMTOOLS_MAX_WORKERS")
        try:
            self.assertEqual(parallel_reps(items, _square, workers=3), expected)
        finally:
            if prev is None:
                os.environ.pop("SCMTOOLS_MAX_WORKERS", None)
            else:
                os.environ["SCMTOOLS_MAX_WORKERS"] = prev

    def test_empty_items(self) -> None:
        self.assertEqual(parallel_reps([], _square, workers=4), [])
