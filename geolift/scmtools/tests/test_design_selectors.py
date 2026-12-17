# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import unittest

import numpy as np
import pandas as pd

from ..design import selectors


def _fit(noise: list[float], levels: list[float] | None = None) -> selectors.FactorFit:
    n = len(noise)
    return selectors.FactorFit(
        unit_ids=tuple("abcdefgh"[:n]),
        loadings=np.ones((n, 1)),
        noise=np.array(noise),
        levels=np.ones(n) if levels is None else np.array(levels),
    )


class FitFactorsTest(unittest.TestCase):
    def test_reduces_factor_count_and_reports_mean_levels(self) -> None:
        rng = np.random.default_rng(0)
        outcomes = pd.DataFrame(
            rng.poisson(20, size=(3, 40)), index=pd.Index([1, 2, 3])
        )

        fit = selectors.fit_factors(outcomes)

        self.assertEqual(fit.unit_ids, (1, 2, 3))
        self.assertEqual(fit.loadings.shape, (3, 1))
        np.testing.assert_allclose(fit.levels, outcomes.to_numpy().mean(axis=1))
        self.assertTrue((fit.noise > 1e-6).all())


class DonorCostArmSelectorTest(unittest.TestCase):
    def test_moves_to_donors_the_unit_that_minimizes_treated_variance(self) -> None:
        # Treated-arm objectives after moving a, b, c: 10.25, 4.25, 6.5.
        volumes = pd.Series({"a": 10.0, "b": 10.0, "c": 10.0})

        treated = selectors.select_donor_cost_arm(
            _fit([9.0, 1.0, 4.0]), volumes, ["a", "b", "c"], target=9.0
        )

        self.assertEqual(treated, ["a", "c"])

    def test_returns_none_when_the_treated_arm_would_empty(self) -> None:
        volumes = pd.Series({"a": 10.0, "b": 10.0})

        self.assertIsNone(
            selectors.select_donor_cost_arm(
                _fit([1.0, 1.0]), volumes, ["a", "b"], target=20.0
            )
        )

    def test_keeps_adding_donors_until_the_minimum_count(self) -> None:
        volumes = pd.Series({"a": 10.0, "b": 10.0, "c": 10.0})

        treated = selectors.select_donor_cost_arm(
            _fit([9.0, 1.0, 4.0]), volumes, ["a", "b", "c"], target=9.0, min_count=2
        )

        self.assertEqual(len(treated or []), 1)


class TreatedCostArmSelectorTest(unittest.TestCase):
    def test_fills_lowest_scores_until_target(self) -> None:
        volumes = pd.Series({"a": 5.0, "b": 5.0, "c": 5.0, "d": 5.0})

        treated = selectors.select_treated_cost_arm(
            _fit([4.0, 1.0, 3.0, 2.0]), volumes, ["a", "b", "c", "d"], target=8.0
        )

        self.assertEqual(treated, ["b", "d"])

    def test_keeps_adding_in_score_order_until_the_minimum_count(self) -> None:
        volumes = pd.Series({"a": 5.0, "b": 5.0, "c": 5.0, "d": 5.0})

        treated = selectors.select_treated_cost_arm(
            _fit([4.0, 1.0, 3.0, 2.0]),
            volumes,
            ["a", "b", "c", "d"],
            target=8.0,
            min_count=3,
        )

        self.assertEqual(treated, ["b", "d", "c"])

    def test_a_minimum_count_beyond_the_candidates_returns_none(self) -> None:
        volumes = pd.Series({"a": 5.0, "b": 5.0})

        self.assertIsNone(
            selectors.select_treated_cost_arm(
                _fit([1.0, 1.0]), volumes, ["a", "b"], target=0.0, min_count=3
            )
        )

    def test_ties_keep_the_earliest_unit(self) -> None:
        volumes = pd.Series({"a": 5.0, "b": 5.0, "c": 5.0})

        treated = selectors.select_treated_cost_arm(
            _fit([1.0, 1.0, 1.0]), volumes, ["a", "b", "c"], target=5.0
        )

        self.assertEqual(treated, ["a"])

    def test_unreachable_target_returns_none(self) -> None:
        volumes = pd.Series({"a": 5.0, "b": 5.0})

        self.assertIsNone(
            selectors.select_treated_cost_arm(
                _fit([1.0, 1.0]), volumes, ["a"], target=8.0
            )
        )

    def test_non_finite_score_raises(self) -> None:
        volumes = pd.Series({"a": 5.0, "b": 5.0})

        with self.assertRaisesRegex(FloatingPointError, "non-finite"):
            selectors.select_treated_cost_arm(
                _fit([np.inf, 1.0]), volumes, ["a", "b"], target=5.0
            )


class RandomCostArmSelectorTest(unittest.TestCase):
    def test_feasible_high_target_keeps_cheapest_unit_in_other_arm(self) -> None:
        costs = pd.Series({"a": 1.0, "b": 99.0})
        for seed in range(10):
            with self.subTest(seed=seed):
                self.assertEqual(
                    selectors.select_random_cost_arm(
                        costs, ["a", "b"], 90.0, np.random.default_rng(seed)
                    ),
                    ["b"],
                )

    def test_forced_cost_counts_and_unreachable_target_fails(self) -> None:
        costs = pd.Series({"a": 4.0, "b": 3.0, "c": 2.0})
        rng = np.random.default_rng(0)
        self.assertEqual(
            selectors.select_random_cost_arm(costs, ["b"], 4.0, rng, ["a"]),
            ["a"],
        )
        self.assertIsNone(
            selectors.select_random_cost_arm(costs, ["b"], 8.0, rng, ["a"])
        )


class BudgetAwareRandomSelectorTest(unittest.TestCase):
    def test_samples_fitting_units_instead_of_overshooting_with_large_unit(
        self,
    ) -> None:
        costs = pd.Series({"large": 20.0, "a": 4.0, "b": 6.0, "donor": 10.0})
        for seed in range(20):
            with self.subTest(seed=seed):
                chosen = selectors.select_random_cost_arm(
                    costs,
                    ["large", "a", "b"],
                    10.0,
                    np.random.default_rng(seed),
                    budget_aware=True,
                )
                self.assertCountEqual(chosen or (), ["a", "b"])

    def test_smallest_crossing_unit_preserves_minimum_target(self) -> None:
        costs = pd.Series({"a": 3.0, "b": 5.0, "c": 9.0, "donor": 20.0})
        chosen = selectors.select_random_cost_arm(
            costs, ["a", "b", "c"], 4.0, np.random.default_rng(0), budget_aware=True
        )
        self.assertEqual(chosen, ["a", "b"])
        self.assertEqual(float(costs.loc[chosen].sum()), 8.0)

    def test_fitting_unit_is_skipped_if_it_would_make_split_infeasible(self) -> None:
        costs = pd.Series({"a": 1.0, "b": 99.0})
        for seed in range(10):
            with self.subTest(seed=seed):
                self.assertEqual(
                    selectors.select_random_cost_arm(
                        costs,
                        ["a", "b"],
                        90.0,
                        np.random.default_rng(seed),
                        budget_aware=True,
                    ),
                    ["b"],
                )

    def test_zero_cost_units_and_forced_cost_do_not_block_progress(self) -> None:
        costs = pd.Series(
            {"forced": 4.0, "zero": 0.0, "a": 2.0, "b": 4.0, "donor": 10.0}
        )
        chosen = selectors.select_random_cost_arm(
            costs,
            ["zero", "a", "b"],
            6.0,
            np.random.default_rng(0),
            ["forced"],
            budget_aware=True,
        )
        self.assertIn("forced", chosen or ())
        self.assertIn("a", chosen or ())
        self.assertNotIn("b", chosen or ())
        self.assertEqual(float(costs.loc[chosen or []].sum()), 6.0)

    def test_fitting_choices_vary_with_seed(self) -> None:
        costs = pd.Series({"a": 4.0, "b": 4.0, "c": 4.0, "donor": 10.0})
        choices = {
            tuple(
                selectors.select_random_cost_arm(
                    costs,
                    ["a", "b", "c"],
                    4.0,
                    np.random.default_rng(seed),
                    budget_aware=True,
                )
                or ()
            )
            for seed in range(20)
        }
        self.assertEqual(choices, {("a",), ("b",), ("c",)})
