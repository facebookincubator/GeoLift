# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import unittest

from ..utils.constants import usable_degrees_of_freedom


class UsableDegreesOfFreedomTest(unittest.TestCase):
    def test_accepts_whole_replicate_counts(self) -> None:
        for recorded, expected in ((12, 12), (12.0, 12), ("99", 99), (1, 1)):
            with self.subTest(recorded=recorded):
                self.assertEqual(usable_degrees_of_freedom(recorded), expected)

    def test_rejects_anything_a_t_cutoff_cannot_use(self) -> None:
        # 9.5 is the one that matters: a bare `int()` would truncate it to 9 and
        # shift the MDE silently rather than saying anything.
        for recorded in (9.5, 0, -1, None, float("nan"), float("inf"), "twelve"):
            with self.subTest(recorded=recorded):
                self.assertIsNone(usable_degrees_of_freedom(recorded))
