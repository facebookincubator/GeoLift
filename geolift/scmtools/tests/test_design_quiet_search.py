# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import unittest
import zlib

import numpy as np
import pandas as pd

from ..design import quiet_search
from ..exceptions import SCMToolsWarning


def _outcomes(
    seed: int, units: int = 30, days: int = 450, sparse: int = 0
) -> pd.DataFrame:
    """Made-up daily outcomes, unit by date; the first `sparse` units are
    positive on about 3% of days."""
    rng = np.random.default_rng(seed)
    size = np.exp(rng.standard_normal(units) * 1.2)
    weekday = np.arange(days)[:, None] % 7
    week = 1 + 0.2 * np.sin(2 * np.pi * weekday / 7 + rng.random(units))
    trend = 1 + (rng.random(units) - 0.5) * np.linspace(0, 1, days)[:, None]
    noise = np.exp(rng.standard_normal((days, units)) * 0.3)
    daily = 1000 * size * week * trend * noise
    for unit in range(sparse):
        daily[:, unit] = np.where(rng.random(days) < 0.03, daily[:, unit], 0)
    return pd.DataFrame(
        daily.T,
        index=pd.Index([f"unit_{unit:02d}" for unit in range(units)]),
        columns=pd.date_range("2024-01-01", periods=days),
    )


def _share(outcomes: pd.DataFrame, arm: list) -> float:
    last_year = outcomes.iloc[:, -365:].sum(axis=1)
    return float(last_year.loc[arm].sum() / last_year.sum())


def _positive_days(outcomes: pd.DataFrame, days: int = 28) -> pd.Series:
    return (outcomes.iloc[:, -365:] > 0).mean(axis=1) * days


# Arms of the implementation the rule was validated with, which seeded its
# draws with [crc32 of a test's name, seed]. A different arm here means the
# rule is no longer the validated one.
_RECORDED: tuple[tuple[str, dict[str, int], float, int, int, list[int]], ...] = (
    ("panel-a", {"seed": 1}, 0.10, 5, 0, [10, 13, 17, 19, 20]),
    (
        "panel-b",
        {"seed": 2, "units": 48, "sparse": 6},
        0.15,
        5,
        3,
        [6, 10, 12, 13, 15, 18, 19, 22, 33, 40],
    ),
    (
        "panel-c",
        {"seed": 3, "units": 20, "sparse": 3},
        0.05,
        3,
        1,
        [5, 11, 12, 15, 17, 19],
    ),
    (
        "panel-d",
        {"seed": 4, "units": 51, "days": 800, "sparse": 8},
        0.25,
        8,
        0,
        [9, 12, 18, 22, 23, 26, 27, 28, 30, 31, 33, 36, 40, 42, 45, 47],
    ),
    (
        "panel-e",
        {"seed": 0, "units": 40, "sparse": 8},
        0.10,
        5,
        0,
        [12, 13, 14, 18, 33],
    ),
)


class QuietCostArmSelectorTest(unittest.TestCase):
    def test_matches_the_recorded_arms(self) -> None:
        for name, panel, cost_share, min_count, seed, expected in _RECORDED:
            with self.subTest(name=name):
                arm = quiet_search.select_quiet_cost_arm(
                    _outcomes(**panel),
                    cost_share,
                    min_count,
                    seed=[zlib.crc32(name.encode()), seed],
                )

                self.assertEqual(arm, [f"unit_{unit:02d}" for unit in expected])

    def test_same_seed_gives_the_same_arm(self) -> None:
        outcomes = _outcomes(seed=5)

        first = quiet_search.select_quiet_cost_arm(outcomes, 0.10, 5, seed=7)
        second = quiet_search.select_quiet_cost_arm(outcomes, 0.10, 5, seed=7)

        self.assertTrue(first)
        self.assertEqual(first, second)

    def test_share_lands_in_the_band_with_the_minimum_count(self) -> None:
        outcomes = _outcomes(seed=6, units=40)
        for cost_share, min_count in [(0.05, 5), (0.10, 5), (0.20, 8), (0.30, 5)]:
            with self.subTest(cost_share=cost_share, min_count=min_count):
                arm = quiet_search.select_quiet_cost_arm(
                    outcomes, cost_share, min_count
                )

                self.assertGreaterEqual(len(arm), min_count)
                self.assertEqual(len(set(arm)), len(arm))
                share = _share(outcomes, arm)
                self.assertGreaterEqual(share, cost_share - 1e-9)
                self.assertLessEqual(share, cost_share + quiet_search._OVER + 1e-9)

    def test_a_nearly_always_zero_unit_is_left_out(self) -> None:
        outcomes = _outcomes(seed=0, units=40, sparse=8)
        positive_days = _positive_days(outcomes)
        daily = np.ascontiguousarray(outcomes.to_numpy(dtype=float).T)
        shares, covariance = quiet_search._drift_covariance(daily, 28)
        unguarded = quiet_search._search(
            shares,
            covariance,
            daily[-365:].sum(0) > 0,
            0.10,
            5,
            np.random.default_rng(0),
        )
        assert unguarded is not None
        # Without the guard this panel's arm has a unit that is nearly always zero.
        self.assertTrue((positive_days[unguarded] < quiet_search._POSITIVE_DAYS).any())

        arm = quiet_search.select_quiet_cost_arm(outcomes, 0.10, 5, seed=0)

        self.assertGreaterEqual(len(arm), 5)
        self.assertTrue((positive_days.loc[arm] >= quiet_search._POSITIVE_DAYS).all())
        self.assertGreaterEqual(_share(outcomes, arm), 0.10 - 1e-9)
        self.assertLessEqual(_share(outcomes, arm), 0.10 + quiet_search._OVER + 1e-9)

    def test_a_unit_without_an_outcome_is_never_chosen(self) -> None:
        outcomes = _outcomes(seed=7)
        outcomes.loc[["unit_03", "unit_11"]] = 0.0

        arm = quiet_search.select_quiet_cost_arm(outcomes, 0.10, 5)

        self.assertTrue(arm)
        self.assertFalse({"unit_03", "unit_11"} & set(arm))

    def test_short_history_returns_no_arm_with_a_warning(self) -> None:
        outcomes = _outcomes(seed=8, days=100)

        with self.assertWarnsRegex(SCMToolsWarning, "only 100 days of history"):
            self.assertEqual(quiet_search.select_quiet_cost_arm(outcomes, 0.10, 5), [])

    def test_too_few_units_with_an_outcome_returns_no_arm_with_a_warning(self) -> None:
        outcomes = _outcomes(seed=9, units=9)

        with self.assertWarnsRegex(SCMToolsWarning, "only 9 units have an outcome"):
            self.assertEqual(quiet_search.select_quiet_cost_arm(outcomes, 0.10, 5), [])

    def test_unreachable_share_returns_no_arm_with_a_warning(self) -> None:
        # Five of ten units of about the same size hold half, never a tenth.
        jitter = 1 + 0.1 * np.random.default_rng(10).random((10, 450))
        outcomes = pd.DataFrame(
            1000.0 * jitter, index=pd.Index([f"unit_{unit:02d}" for unit in range(10)])
        )

        with self.assertWarnsRegex(
            SCMToolsWarning, "no set of 5 or more units holds between 10% and 13%"
        ):
            self.assertEqual(quiet_search.select_quiet_cost_arm(outcomes, 0.10, 5), [])
