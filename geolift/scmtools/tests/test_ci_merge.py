# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import math
import unittest

from ..inference.ci_merge import (
    majority_vote_hull,
    majority_vote_union,
    merge,
    merged_confidence_level,
)
from ..inference.result import InferenceResult


def _res(
    lower: float,
    upper: float,
    *,
    value: float | None = None,
    level: float = 0.95,
    name: str | None = None,
) -> InferenceResult:
    return InferenceResult(
        value=(lower + upper) / 2.0 if value is None else value,
        lower_ci=lower,
        upper_ci=upper,
        confidence_level=level,
        ci_method="clt",
        name=name,
    )


class CIMergeTest(unittest.TestCase):
    def test_empty(self) -> None:
        self.assertEqual(majority_vote_union([]), [])
        self.assertIsNone(majority_vote_hull([]))

    def test_single_ci_passes_through(self) -> None:
        # K=1 permits only tau=1, which requires the single available vote.
        self.assertEqual(majority_vote_union([(0.0, 1.0)]), [(0.0, 1.0)])
        self.assertEqual(majority_vote_hull([(0.0, 1.0)]), (0.0, 1.0))

    def test_three_overlapping(self) -> None:
        cis = [(0.0, 2.0), (1.0, 3.0), (0.5, 2.5)]
        self.assertEqual(majority_vote_union(cis), [(0.5, 2.5)])
        self.assertEqual(majority_vote_hull(cis), (0.5, 2.5))

    def test_default_tau_two_includes_even_k_ties(self) -> None:
        cis = [(0.0, 1.0), (5.0, 6.0)]
        self.assertEqual(majority_vote_union(cis), cis)
        self.assertEqual(majority_vote_hull(cis), (0.0, 6.0))

    def test_tau_two_is_majority_for_odd_k(self) -> None:
        # K=5 and tau=2 require ceil(5/2)=3 votes, so only the left region survives.
        cis = [(0.0, 1.0), (0.0, 1.0), (0.0, 1.0), (5.0, 6.0), (5.0, 6.0)]
        self.assertEqual(majority_vote_union(cis), [(0.0, 1.0)])

    def test_tau_one_is_full_intersection(self) -> None:
        cis = [(0.0, 2.0), (1.0, 3.0), (0.5, 2.5)]
        self.assertEqual(majority_vote_union(cis, tau=1.0), [(1.0, 2.0)])

    def test_tau_k_is_union(self) -> None:
        cis = [(0.0, 1.0), (5.0, 6.0)]
        self.assertEqual(majority_vote_union(cis, tau=2.0), cis)

    def test_non_integer_tau_uses_ceiling_vote_count(self) -> None:
        # K=5 and tau=2.5 require ceil(2)=2 votes, retaining both regions.
        cis = [(0.0, 1.0), (0.0, 1.0), (0.0, 1.0), (5.0, 6.0), (5.0, 6.0)]
        self.assertEqual(majority_vote_union(cis, tau=2.5), [(0.0, 1.0), (5.0, 6.0)])

    def test_tau_boundary_does_not_change_vote_count_from_rounding(self) -> None:
        # These quotients are mathematically integral but can land just above or
        # below the integer in binary floating point.
        cis = [(0.0, 1.0)] * 15 + [(2.0, 3.0)] * 6
        self.assertEqual(majority_vote_union(cis, tau=1.4), [(0.0, 1.0)])

        cis = [(0.0, 1.0)] * 3 + [(2.0, 3.0)]
        self.assertEqual(majority_vote_union(cis, tau=4 / 3), [(0.0, 1.0)])

    def test_touching_intervals_preserve_singleton_intersection(self) -> None:
        # At tau=1 both votes are required. Closed intervals share the point 1.
        cis = [(0.0, 1.0), (1.0, 2.0)]
        self.assertEqual(majority_vote_union(cis, tau=1.0), [(1.0, 1.0)])
        self.assertEqual(majority_vote_hull(cis, tau=1.0), (1.0, 1.0))

    def test_singleton_component_is_not_joined_across_a_gap(self) -> None:
        cis = [(0.0, 1.0), (1.0, 2.0), (3.0, 4.0), (3.0, 4.0)]
        self.assertEqual(
            majority_vote_union(cis, tau=2.0),
            [(1.0, 1.0), (3.0, 4.0)],
        )

    def test_adjacent_floats_do_not_turn_singleton_into_interval(self) -> None:
        next_float = math.nextafter(1.0, math.inf)
        cis = [(0.0, 1.0), (1.0, next_float)]
        self.assertEqual(majority_vote_union(cis, tau=1.0), [(1.0, 1.0)])

    def test_large_finite_endpoints_do_not_overflow(self) -> None:
        self.assertEqual(
            majority_vote_union([(1e308, 1.1e308)]),
            [(1e308, 1.1e308)],
        )

    def test_raw_helpers_reject_invalid_intervals(self) -> None:
        with self.assertRaisesRegex(ValueError, "non-finite"):
            majority_vote_union([(0.0, float("nan"))])
        with self.assertRaisesRegex(ValueError, "inverted"):
            majority_vote_hull([(2.0, 1.0)])


class MergedConfidenceLevelTest(unittest.TestCase):
    def test_default_tau_two_uses_exact_finite_k_bound(self) -> None:
        # K=4 requires 2 votes, so 3 misses are needed to drop the true value.
        self.assertAlmostEqual(merged_confidence_level(4, 0.95), 1.0 - 4 * 0.05 / 3)
        # K=3 requires 2 votes, so 2 misses are needed.
        self.assertAlmostEqual(merged_confidence_level(3, 0.95), 0.925)

    def test_intersection_is_bonferroni_bound(self) -> None:
        self.assertAlmostEqual(
            merged_confidence_level(3, 0.95, tau=1.0), 1.0 - 3 * 0.05
        )

    def test_union_preserves_level(self) -> None:
        self.assertAlmostEqual(merged_confidence_level(5, 0.95, tau=5.0), 0.95)

    def test_non_integer_tau_uses_exact_vote_count(self) -> None:
        # K=5, tau=2.5 requires 2 votes, so 4 misses are needed.
        self.assertAlmostEqual(
            merged_confidence_level(5, 0.95, tau=2.5), 1.0 - 5 * 0.05 / 4
        )

    def test_tau_boundary_uses_intended_exact_vote_count(self) -> None:
        # K=21, tau=1.4 requires 15 votes, so 7 misses are needed.
        self.assertAlmostEqual(
            merged_confidence_level(21, 0.95, tau=1.4),
            1.0 - 21 * 0.05 / 7,
        )
        # K=4, tau=4/3 requires 3 votes, so 2 misses are needed.
        self.assertAlmostEqual(
            merged_confidence_level(4, 0.95, tau=4 / 3),
            0.90,
        )

    def test_single_input_preserves_level(self) -> None:
        self.assertAlmostEqual(merged_confidence_level(1, 0.90), 0.90)

    def test_clamped_at_zero(self) -> None:
        self.assertEqual(merged_confidence_level(3, 0.5, tau=1.0), 0.0)

    def test_invalid_args(self) -> None:
        with self.assertRaises(ValueError):
            merged_confidence_level(0, 0.95)
        with self.assertRaises(ValueError):
            merged_confidence_level(3, 1.5)
        with self.assertRaisesRegex(ValueError, "tau"):
            merged_confidence_level(3, 0.95, tau=0.5)
        with self.assertRaisesRegex(ValueError, "tau"):
            merged_confidence_level(3, 0.95, tau=3.5)


class MergeTest(unittest.TestCase):
    def test_merge_returns_hull_with_adjusted_level(self) -> None:
        results = [_res(0.0, 2.0), _res(1.0, 3.0), _res(0.5, 2.5)]
        merged = merge(results)
        self.assertEqual(merged.ci_method, "majority_vote")
        self.assertEqual(merged.name, "majority_vote")
        self.assertEqual(merged.ci, (0.5, 2.5))
        # K=3 and tau=2 require 2 votes; two misses drop the true value, so
        # the Markov bound is 1 - 3*alpha/2 = 0.925.
        self.assertAlmostEqual(merged.confidence_level, 0.925)
        self.assertEqual(
            merged.extras,
            {
                "union_parts": [(0.5, 2.5)],
                "n_inputs": 3,
                "input_confidence_level": 0.95,
                "tau": 2.0,
                "min_votes": 2,
                "names": [None, None, None],
            },
        )

    def test_merge_value_is_median(self) -> None:
        results = [
            _res(0.0, 2.0, value=1.0),
            _res(1.0, 3.0, value=2.0),
            _res(0.5, 2.5, value=1.5),
        ]
        self.assertAlmostEqual(merge(results).value, 1.5)

    def test_merge_single_input_preserves_level(self) -> None:
        merged = merge([_res(0.0, 1.0, level=0.9)])
        self.assertAlmostEqual(merged.confidence_level, 0.9)
        self.assertEqual(merged.ci, (0.0, 1.0))

    def test_merge_empty_inputs_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "at least one"):
            merge([])

    def test_merge_mismatched_levels_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "confidence_level"):
            merge([_res(0.0, 1.0, level=0.95), _res(0.0, 1.0, level=0.90)])

    def test_merge_uses_lowest_level_within_tolerance(self) -> None:
        merged = merge(
            [
                _res(0.0, 1.0, level=0.9500000009),
                _res(0.0, 1.0, level=0.95),
            ]
        )
        self.assertEqual(merged.confidence_level, 0.95)
        self.assertEqual(merged.extras["input_confidence_level"], 0.95)

    def test_merge_invalid_level_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, r"in \[0, 1\]"):
            merge([_res(0.0, 1.0, level=1.5)])

    def test_merge_non_finite_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "non-finite"):
            merge([_res(0.0, float("nan")), _res(0.0, 1.0)])
        with self.assertRaisesRegex(ValueError, "non-finite"):
            merge([_res(float("-inf"), 1.0), _res(0.0, 1.0)])

    def test_merge_inverted_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "inverted"):
            merge([_res(2.0, 1.0), _res(0.0, 1.0)])

    def test_merge_empty_region_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "empty"):
            merge([_res(0.0, 1.0), _res(5.0, 6.0)], tau=1.0)
