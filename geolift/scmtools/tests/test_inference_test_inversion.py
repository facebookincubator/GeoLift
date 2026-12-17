# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Unit tests for ``inference/_test_inversion.py`` primitives.

These primitives are pure functions; tests exercise them directly without
fitting an estimator. Estimator-level tests (e.g., that
``_impose_null`` + ``SCModel._refit_main`` plus
``find_ci_bound`` produces a sensible CI) belong in the strategy-class
test files (``test_placebo.py`` / ``test_permutation.py``) where
``confidence_interval_att`` is wired up."""

from unittest import TestCase

import numpy as np
import pandas as pd

from ..inference._test_inversion import (
    compute_step_size_from_gaps,
    find_ci_bound,
    grid_search,
    rank_bound,
    rank_inversion_radius,
    rank_quantile_notes,
    root_search,
    validate_params,
)


class ValidateParamsTest(TestCase):
    """Each test passes explicit kwargs (rather than ``**dict``-unpacking
    a shared dict) so pyrefly can verify the argument types: unpacking a
    ``dict[str, Any]`` would erase the type info ``validate_params``
    needs."""

    def test_happy_path(self) -> None:
        validate_params(alpha=0.05, max_iter=50, tol=0.1, step_sz=1.0, step_sz_div=20.0)

    def test_alpha_out_of_range(self) -> None:
        with self.assertRaisesRegex(ValueError, "alpha"):
            validate_params(
                alpha=1.0, max_iter=50, tol=0.1, step_sz=1.0, step_sz_div=20.0
            )
        with self.assertRaisesRegex(ValueError, "alpha"):
            validate_params(
                alpha=0.0, max_iter=50, tol=0.1, step_sz=1.0, step_sz_div=20.0
            )

    def test_max_iter_below_one(self) -> None:
        with self.assertRaisesRegex(ValueError, "max_iter"):
            validate_params(
                alpha=0.05, max_iter=0, tol=0.1, step_sz=1.0, step_sz_div=20.0
            )

    def test_step_sz_must_exceed_tol(self) -> None:
        with self.assertRaisesRegex(ValueError, "step_sz.*tol"):
            validate_params(
                alpha=0.05, max_iter=50, tol=0.1, step_sz=0.05, step_sz_div=20.0
            )

    def test_step_sz_none_ok(self) -> None:
        validate_params(
            alpha=0.05, max_iter=50, tol=0.1, step_sz=None, step_sz_div=20.0
        )

    def test_step_sz_div_negative(self) -> None:
        with self.assertRaisesRegex(ValueError, "step_sz_div"):
            validate_params(
                alpha=0.05, max_iter=50, tol=0.1, step_sz=1.0, step_sz_div=-1.0
            )

    def test_alpha_type_error(self) -> None:
        with self.assertRaisesRegex(TypeError, "alpha"):
            validate_params(
                # pyrefly: ignore [bad-argument-type]
                alpha="0.05",
                max_iter=50,
                tol=0.1,
                step_sz=1.0,
                step_sz_div=20.0,
            )

    def test_max_iter_type_error(self) -> None:
        with self.assertRaisesRegex(TypeError, "max_iter"):
            validate_params(
                alpha=0.05,
                # pyrefly: ignore [bad-argument-type]
                max_iter=1.5,
                tol=0.1,
                step_sz=1.0,
                step_sz_div=20.0,
            )

    def test_tol_type_error(self) -> None:
        """A non-float `tol` routes through `_validate_positive_float`, which
        raises `TypeError` before the value-range checks."""
        with self.assertRaisesRegex(TypeError, "tol"):
            validate_params(
                alpha=0.05,
                max_iter=50,
                # pyrefly: ignore [bad-argument-type]
                tol="0.1",
                step_sz=1.0,
                step_sz_div=20.0,
            )


class RootSearchTest(TestCase):
    """``root_search`` brackets the first point in ``direction`` where ``fn``
    flips from positive to non-positive, then bisects the bracket to ``tol``,
    returning the last point still inside the acceptance region (``fn > 0``)."""

    def test_linear_function_upper_bound(self) -> None:
        # fn(x) = 1 - x. Root at x = 1, positive for x < 1.
        # Searching upward from 0 should converge near 1.
        result = root_search(
            fn=lambda x: 1.0 - x,
            x0=0.0,
            direction=1,
            tol=1e-4,
            step_sz=0.5,
            max_iter=50,
        )
        self.assertAlmostEqual(result, 1.0, delta=0.01)

    def test_linear_function_lower_bound(self) -> None:
        # fn(x) = x + 1. Root at x = -1, positive for x > -1.
        # Searching downward from 0 should converge near -1.
        result = root_search(
            fn=lambda x: x + 1.0,
            x0=0.0,
            direction=-1,
            tol=1e-4,
            step_sz=0.5,
            max_iter=50,
        )
        self.assertAlmostEqual(result, -1.0, delta=0.01)

    def test_plateau_does_not_trap_search(self) -> None:
        """A step-function ``fn`` (constant-positive plateau, then negative)
        must converge to the plateau boundary, not a point inside the plateau."""
        result = root_search(
            fn=lambda x: 0.4 if x < 3.0 else -0.1,
            x0=0.0,
            direction=1,
            tol=1e-4,
            step_sz=0.5,
            max_iter=50,
        )
        self.assertAlmostEqual(result, 3.0, delta=0.01)

    def test_raises_when_boundary_cannot_be_bracketed(self) -> None:
        # Constant positive function: the boundary is never reached, so the
        # bracketing loop exhausts ``max_iter`` and raises.
        with self.assertRaisesRegex(RuntimeError, "within 5 iterations"):
            root_search(
                fn=lambda x: 1.0,
                x0=0.0,
                direction=1,
                tol=1e-4,
                step_sz=0.5,
                max_iter=5,
            )

    def test_raises_when_start_already_rejects(self) -> None:
        """If ``fn(x0) <= 0`` the starting point is already outside the
        acceptance region, so there is no inside edge to bracket: the search
        must raise immediately rather than return a spurious bound."""
        with self.assertRaisesRegex(RuntimeError, "already rejects"):
            root_search(
                fn=lambda x: -1.0,  # x0 itself rejects
                x0=0.0,
                direction=1,
                tol=0.001,
                step_sz=0.002,
                max_iter=20,
            )


class GridSearchFallbackTest(TestCase):
    def test_locates_sign_change_upward(self) -> None:
        # fn(x) = 2 - x. Root at x = 2; positive for x < 2.
        # Grid from x0=0 upward should find sign change.
        result = grid_search(
            fn=lambda x: 2.0 - x,
            x0=0.0,
            step_sz=1.0,
            direction=1,
            n_std=4.0,
            n_points=100,
        )
        self.assertAlmostEqual(result, 2.0, delta=0.1)

    def test_locates_sign_change_downward(self) -> None:
        # fn(x) = x + 3. Root at x = -3; positive for x > -3.
        result = grid_search(
            fn=lambda x: x + 3.0,
            x0=0.0,
            step_sz=1.0,
            direction=-1,
            n_std=5.0,
            n_points=100,
        )
        self.assertAlmostEqual(result, -3.0, delta=0.1)

    def test_no_sign_change_returns_min_abs(self) -> None:
        # fn(x) = 1 everywhere on the grid: no sign change.
        # Fallback returns the grid point with min |fn|, which is any of them.
        result = grid_search(
            fn=lambda x: 1.0,
            x0=0.0,
            step_sz=1.0,
            direction=1,
            n_std=4.0,
            n_points=10,
        )
        # All grid values yield fn=1, so the first one (x0 itself) wins via argmin.
        self.assertGreaterEqual(result, 0.0)
        self.assertLessEqual(result, 4.0)


class FindCiBoundTest(TestCase):
    """``find_ci_bound`` wraps ``root_search`` with a fallback. p_value_fn(g)
    is decreasing for g moving away from the null; the bound is where
    p_value_fn(g) = alpha."""

    def test_upper_bound_via_root_search(self) -> None:
        # p_value(g) = 1 / (1 + g^2). For g >= 0, decreasing.
        # p_value(g) = alpha → g = sqrt(1/alpha - 1).
        alpha = 0.1
        expected = (1.0 / alpha - 1.0) ** 0.5
        result = find_ci_bound(
            p_value_fn=lambda g: 1.0 / (1.0 + g * g),
            alpha=alpha,
            x0=0.0,
            direction=1,
            tol=1e-3,
            step_sz=0.5,
            max_iter=50,
        )
        self.assertAlmostEqual(result, expected, delta=0.05)

    def test_fallback_engaged_when_root_search_fails(self) -> None:
        # The sign change sits at g=5, but the tiny step (0.1) and small
        # `max_iter` (3) mean the geometric bracketing reaches only ~0.4
        # before exhausting its iterations: `root_search` raises without
        # bracketing. `find_ci_bound` should then fall back to grid search,
        # whose wider `fallback_std` span does reach the sign change.
        def p(g: float) -> float:
            return 0.2 if g < 5.0 else 0.0  # alpha=0.1, p_value-alpha sign flips at 5

        result = find_ci_bound(
            p_value_fn=p,
            alpha=0.1,
            x0=0.0,
            direction=1,
            tol=1e-3,
            step_sz=0.1,
            max_iter=3,  # too few to bracket the sign change at 5.0
            fallback_std=2.0,
            verbose=False,
        )
        self.assertGreaterEqual(result, 4.0)
        self.assertLessEqual(result, 6.0)


class ComputeStepSizeFromGapsTest(TestCase):
    def test_multi_period_uses_std(self) -> None:
        gaps = pd.Series([1.0, 2.0, 3.0, 4.0, 5.0])
        expected_std = float(np.std(gaps))
        # step_sz = 2.5 * std / 20 with default args
        expected = 2.5 * expected_std / 20.0
        result = compute_step_size_from_gaps(gaps, tol=0.001)
        self.assertAlmostEqual(result, expected, places=6)

    def test_single_period_default_factor(self) -> None:
        gaps = pd.Series([4.0])
        # factor = |4| / 2 = 2.0; step_sz = 2.5 * 2 / 20 = 0.25
        result = compute_step_size_from_gaps(gaps, tol=0.001)
        self.assertAlmostEqual(result, 0.25, places=6)

    def test_single_period_override_factor(self) -> None:
        gaps = pd.Series([4.0])
        result = compute_step_size_from_gaps(gaps, tol=0.001, single_period_factor=1.0)
        # step_sz = 2.5 * 1 / 20 = 0.125
        self.assertAlmostEqual(result, 0.125, places=6)

    def test_floor_at_1_1_times_tol(self) -> None:
        # Tiny gaps → tiny step → floor kicks in.
        gaps = pd.Series([1e-8, 2e-8, 3e-8])
        result = compute_step_size_from_gaps(gaps, tol=0.1)
        self.assertAlmostEqual(result, 0.11, places=6)  # 1.1 * 0.1

    def test_non_positive_step_sz_div_raises(self) -> None:
        """`compute_step_size_from_gaps` is exported and may be called outside
        `validate_params`, so it guards its own divisor."""
        with self.assertRaisesRegex(ValueError, "step_sz_div"):
            compute_step_size_from_gaps(
                pd.Series([1.0, 2.0]), tol=0.001, step_sz_div=0.0
            )


def _reference_radius(magnitudes: np.ndarray, alpha: float) -> float:
    """Brute-force CI radius: the largest donor magnitude ``d`` for which the
    two-sided rank p-value ``(#{|m| >= d} + 1) / (n + 1)`` still clears
    ``alpha``; ``+inf`` if even the most extreme rank cannot reject. Mirrors
    the definition `rank_inversion_radius` inverts, computed the slow,
    obvious way for cross-checking."""
    n = magnitudes.size
    if 1.0 / (n + 1) >= alpha:
        return float("inf")
    best = 0.0
    for d in sorted(set(magnitudes.tolist())):
        count = int(np.sum(magnitudes >= d))
        p = (count + 1) / (n + 1)
        if p >= alpha:
            best = float(d)
    return best


class RankInversionRadiusTest(TestCase):
    """Closed-form inverse of the two-sided rank placebo p-value
    ``p(d) = (#{|donor| >= d} + 1) / (n + 1)``. The CI is ``att ± radius``."""

    def test_finite_exact_order_statistic(self) -> None:
        # n = 9, alpha = 0.3: 1/(n+1) = 0.1 < 0.3 → finite. Smallest count k
        # with (k+1)/10 >= 0.3 is k = 2, so radius = 2nd-largest magnitude = 8.
        mags = np.arange(1.0, 10.0)  # 1..9
        self.assertEqual(rank_inversion_radius(mags, alpha=0.3), 8.0)

    def test_k_equals_one_is_max_magnitude(self) -> None:
        # n = 3, alpha = 0.4: 1/4 = 0.25 < 0.4 → finite. k = 1 → radius = max.
        mags = np.array([0.5, 3.0, 1.2])
        self.assertEqual(rank_inversion_radius(mags, alpha=0.4), 3.0)

    def test_unbounded_when_too_few_donors(self) -> None:
        # n = 3, alpha = 0.05: min p = 1/4 = 0.25 >= 0.05 → cannot reject.
        mags = np.array([1.0, 2.0, 3.0])
        self.assertEqual(rank_inversion_radius(mags, alpha=0.05), float("inf"))

    def test_boundary_alpha_equals_min_p_is_unbounded(self) -> None:
        # n = 19, alpha = 0.05: min p = 1/20 = 0.05; `>=` → still unbounded.
        mags = np.arange(1.0, 20.0)  # 19 values
        self.assertEqual(rank_inversion_radius(mags, alpha=0.05), float("inf"))

    def test_just_above_min_p_is_finite_and_max(self) -> None:
        # n = 20, alpha = 0.05: min p = 1/21 ≈ 0.0476 < 0.05 → finite. k = 1.
        mags = np.arange(1.0, 21.0)  # 20 values, max = 20
        self.assertEqual(rank_inversion_radius(mags, alpha=0.05), 20.0)

    def test_ties_counted_together(self) -> None:
        # Magnitudes with ties at the top: [2, 2, 2, 5], n = 4, alpha = 0.5.
        # 1/5 = 0.2 < 0.5 → finite. k = smallest with (k+1)/5 >= 0.5 → k = 2.
        # 2nd-largest magnitude = 2.0 (5 is the largest, then the tied 2s).
        mags = np.array([2.0, 2.0, 2.0, 5.0])
        radius = rank_inversion_radius(mags, alpha=0.5)
        self.assertEqual(radius, 2.0)
        # Sanity: p at d=2 counts all four (|m| >= 2) → (4+1)/5 = 1.0 >= 0.5.
        self.assertGreaterEqual((int(np.sum(mags >= radius)) + 1) / 5, 0.5)

    def test_monotone_in_alpha(self) -> None:
        # Tighter (larger) alpha never widens the interval.
        mags = np.arange(1.0, 50.0)
        prev = rank_inversion_radius(mags, alpha=0.02)
        for alpha in (0.05, 0.1, 0.2, 0.5, 0.9):
            cur = rank_inversion_radius(mags, alpha=alpha)
            self.assertLessEqual(cur, prev)
            prev = cur

    def test_matches_brute_force_reference(self) -> None:
        rng = np.random.default_rng(7)
        for _ in range(50):
            n = int(rng.integers(3, 60))
            mags = np.abs(rng.normal(0, 5, size=n))
            for alpha in (0.01, 0.05, 0.1, 0.25, 0.5):
                self.assertEqual(
                    rank_inversion_radius(mags, alpha=alpha),
                    _reference_radius(mags, alpha=alpha),
                    msg=f"n={n}, alpha={alpha}",
                )

    def test_alpha_out_of_range_raises(self) -> None:
        mags = np.array([1.0, 2.0, 3.0])
        with self.assertRaisesRegex(ValueError, "alpha"):
            rank_inversion_radius(mags, alpha=0.0)
        with self.assertRaisesRegex(ValueError, "alpha"):
            rank_inversion_radius(mags, alpha=1.0)

    def test_empty_magnitudes_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "non-empty"):
            rank_inversion_radius(np.array([]), alpha=0.05)


def _directional_p(donors: np.ndarray, att: float, tails: str) -> float:
    """`(1 + count) / (n + 1)`, computed the slow obvious way: the definition
    `rank_bound` inverts, so the duality checks below cross-check the closed
    form against it rather than against another production helper."""
    count = int(np.sum(donors >= att) if tails == "lower" else np.sum(donors <= att))
    return (1 + count) / (donors.size + 1)


class RankBoundTest(TestCase):
    """Directional fixed-pool rank inversion. Same convention as the two-sided
    radius: strict rejection (`accept iff p >= alpha`), inclusive ties, the
    `_RANK_EPS` exact-integer guard, plus a direction-dependent unbounded
    sentinel that a scalar cutoff could not express."""

    def test_duality_holds_exactly(self) -> None:
        """The core property: the interval excludes zero
        exactly when the reported rank p-value is strictly below alpha."""
        donors = np.array([-2.0, -1.0, 0.0, 1.0, 2.0])
        for alpha in (0.05, 0.10, 0.20, 0.35, 0.5):
            for att in (-3.0, -1.5, 0.0, 1.5, 3.0):
                for tails in ("lower", "upper"):
                    with self.subTest(alpha=alpha, att=att, tails=tails):
                        lo, hi = rank_bound(donors, att, alpha, tails)
                        excludes_zero = (lo > 0 and hi > 0) or (lo < 0 and hi < 0)
                        rejects = _directional_p(donors, att, tails) < alpha
                        self.assertEqual(excludes_zero, rejects)

    def test_the_regression_case_no_longer_contradicts_its_p_value(self) -> None:
        """Five donors at alpha=.10: the minimum attainable p is 1/6 = .1667, so
        no tau0 can be rejected."""
        donors = np.array([-2.0, -1.0, 0.0, 1.0, 2.0])
        self.assertEqual(
            rank_bound(donors, 3.0, 0.10, "lower"), (float("-inf"), float("inf"))
        )
        self.assertAlmostEqual(_directional_p(donors, 3.0, "lower"), 1 / 6, places=12)

    def test_unbounded_sentinel_is_direction_correct(self) -> None:
        """A single `+inf` cutoff would invert the `"upper"` interval."""
        donors = np.array([1.0, 2.0, 3.0])  # min p = 1/4 = 0.25
        for tails in ("lower", "upper"):
            with self.subTest(tails=tails):
                lo, hi = rank_bound(donors, 5.0, 0.05, tails)
                self.assertEqual((lo, hi), (float("-inf"), float("inf")))
                self.assertLess(lo, hi)

    def test_boundary_alpha_equals_min_p_is_unbounded(self) -> None:
        # n = 19, alpha = 0.05: min p = 1/20 = 0.05 exactly; `>=` → unbounded.
        donors = np.arange(1.0, 20.0)
        self.assertEqual(
            rank_bound(donors, 50.0, 0.05, "lower"), (float("-inf"), float("inf"))
        )

    def test_exact_integer_threshold_uses_the_epsilon_guard(self) -> None:
        """n = 9, alpha = 0.3: `alpha * (n + 1) - 1` is 2 in exact arithmetic but
        2.0000000000000004 in float64. Without `_RANK_EPS` `ceil` gives k = 3;
        with it, k = 2: the second-largest donor, matching the two-sided
        helper's pinned case."""
        donors = np.arange(1.0, 10.0)  # 1..9
        lo, _ = rank_bound(donors, 100.0, 0.3, "lower")
        self.assertEqual(lo, 100.0 - 8.0)

    def test_upper_takes_the_kth_smallest(self) -> None:
        donors = np.arange(1.0, 10.0)
        _, hi = rank_bound(donors, 100.0, 0.3, "upper")
        self.assertEqual(hi, 100.0 - 2.0)

    def test_ties_are_counted_inclusively(self) -> None:
        """`>=` / `<=`, matching the two-sided form: repeated donor values must
        not be skipped by the order statistic."""
        donors = np.array([1.0, 1.0, 1.0, 5.0, 5.0, 5.0, 9.0])
        lo, _ = rank_bound(donors, 20.0, 0.30, "lower")
        # k = max(1, ceil(0.3 * 8 - 1 - eps)) = 2 → second-largest = 5.0.
        self.assertEqual(lo, 15.0)

    def test_rejects_bad_arguments(self) -> None:
        donors = np.arange(1.0, 30.0)
        with self.assertRaisesRegex(ValueError, "alpha"):
            rank_bound(donors, 1.0, 0.0, "lower")
        with self.assertRaisesRegex(ValueError, "tails"):
            # pyrefly: ignore [bad-argument-type]
            rank_bound(donors, 1.0, 0.05, "two")
        with self.assertRaisesRegex(ValueError, "non-empty"):
            rank_bound(np.array([]), 1.0, 0.05, "lower")


class RankQuantileNotesTest(TestCase):
    """Feasibility and stability are separate conditions on separate counts."""

    def test_feasible_but_sparse_still_warns(self) -> None:
        """25 donors at alpha=.05: rejection IS attainable (1/26 < .05), so the
        feasibility clause must stay silent while the stability one fires."""
        note = rank_quantile_notes(25, alpha=0.05, confidence_level=0.95)
        self.assertIsNotNone(note)
        self.assertNotIn("cannot reject", note)
        self.assertIn("unstable", note)

    def test_infeasible_names_the_attainable_floor(self) -> None:
        note = rank_quantile_notes(5, alpha=0.10, confidence_level=0.90)
        self.assertIn("cannot reject", str(note))

    def test_silent_when_feasible_and_well_resolved(self) -> None:
        self.assertIsNone(rank_quantile_notes(200, alpha=0.05, confidence_level=0.95))


class ConfidenceLevelBoundaryTest(TestCase):
    """`alpha = 1 - 0.95` is 0.050000000000000044 in float64; the too-few-donors
    rule must still treat 19 donors as unable to reject."""

    _ALPHA: float = 1 - 0.95

    def test_two_sided_radius_is_unbounded_at_nineteen(self) -> None:
        radius = rank_inversion_radius(np.arange(1.0, 20.0), self._ALPHA)
        self.assertEqual(radius, float("inf"))

    def test_one_sided_bound_is_unbounded_at_nineteen(self) -> None:
        self.assertEqual(
            rank_bound(np.arange(1.0, 20.0), 50.0, self._ALPHA, "lower"),
            (float("-inf"), float("inf")),
        )

    def test_notes_say_nineteen_cannot_reject(self) -> None:
        note = rank_quantile_notes(19, alpha=self._ALPHA, confidence_level=0.95)
        self.assertIn("cannot reject", str(note))

    def test_twenty_donors_stay_finite(self) -> None:
        self.assertEqual(rank_inversion_radius(np.arange(1.0, 21.0), self._ALPHA), 20.0)
