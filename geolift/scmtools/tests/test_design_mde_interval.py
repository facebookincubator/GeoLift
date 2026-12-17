# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for the GPQ intervals on a design's MDE and power."""

from __future__ import annotations

import json
import math
import warnings
from statistics import NormalDist
from typing import Any
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd

from ..design import (
    design as design_module,
    design_study,
    DesignConfig,
    DesignResult,
    mde_interval,
)
from ..design.design import Detectability
from ..inference.config import Jackknife, Placebo

_START = pd.Timestamp("2025-01-01")


def _panel(n_days: int = 80, n_units: int = 12, seed: int = 0) -> pd.DataFrame:
    """Daily counts: unit scale x shared weekly cycle with unit-specific loading."""
    rng = np.random.default_rng(seed)
    days = np.arange(n_days)
    cycle = 0.2 * np.sin(2 * np.pi * days / 7) + 0.002 * days
    frames = []
    for unit in range(n_units):
        mean = rng.uniform(40, 120) * (1 + rng.uniform(0.6, 1.4) * cycle)
        frames.append(
            pd.DataFrame(
                {
                    "unit": unit,
                    "ds": pd.date_range(_START, periods=n_days, freq="D"),
                    "conversions": rng.poisson(mean).astype(float),
                }
            )
        )
    return pd.concat(frames, ignore_index=True)


def _design(**overrides: Any) -> DesignResult:
    kwargs: dict[str, Any] = {
        "panel": _panel(),
        "outcome_var": "conversions",
        "unit_id_var": "unit",
        "date_var": "ds",
        "frequency": "D",
        "cost_arm": "treated",
        "cost_share": 0.05,
        "training_periods": 30,
        "test_periods": 7,
        "forced_treated_units": [0],
        "inference": [Placebo()],
        "mde_windows": 1,
        "effect_sizes": [0.02, 0.05, 0.1],
        "effect_scale": "relative",
    }
    kwargs.update(overrides)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return design_study(DesignConfig(**kwargs))


def _found(result: DesignResult) -> Detectability:
    found = result.detectability
    assert found.status == "estimated" and found.mde is not None
    return found


class IntervalMathTest(TestCase):
    def test_draws_are_seeded(self) -> None:
        kwargs: dict[str, Any] = {
            "windows": 4,
            "degrees_of_freedom": 11,
            "mean_se": 2.0,
            "rms": 3.0,
        }
        first = mde_interval.interval_draws(**kwargs)
        second = mde_interval.interval_draws(**kwargs)
        for a, b in zip(first, second):
            np.testing.assert_array_equal(a, b)

    def test_more_windows_narrow_the_interval(self) -> None:
        widths = []
        for windows in (2, 4):
            draws = mde_interval.interval_draws(
                windows=windows,
                degrees_of_freedom=11,
                mean_se=1.0,
                rms=1.5,
            )
            lower, upper = mde_interval.mde_bounds(draws, 0.0, 2.2, 0.84, 0.05)
            widths.append(upper - lower)
        self.assertLess(widths[1], widths[0])

    def test_se_growth_widens_the_mde_and_its_draws_solve_the_quadratic(
        self,
    ) -> None:
        draws = mde_interval.interval_draws(
            windows=4, degrees_of_freedom=11, mean_se=1.0, rms=1.5
        )
        flat = mde_interval.mde_bounds(draws, 0.0, 2.2, 0.84, 0.05)
        grown = mde_interval.mde_bounds(draws, 0.1, 2.2, 0.84, 0.05)
        tau, spread = draws
        [(low, high)] = mde_interval.power_bounds(draws, 0.1, 2.2, [grown[1]], 0.05)

        self.assertGreater(grown[0], flat[0])
        self.assertGreater(grown[1], flat[1])
        # The draw at the upper MDE bound sits at the target power exactly.
        self.assertAlmostEqual(low, NormalDist().cdf(0.84), places=9)
        self.assertLess(low, high)
        self.assertEqual(len(tau), len(spread))

    def test_the_order_statistic_survives_float_alpha(self) -> None:
        values = np.arange(2000.0)
        self.assertEqual(mde_interval.bounds(values, 1 - 0.95), (49.0, 1950.0))


class WindowDfTest(TestCase):
    def test_moments_of_the_window_se_squares_bounded_by_the_engine_df(self) -> None:
        ses = [1.0, 1.2, 0.9, 1.1]
        squares = np.square(ses)
        df = 2 * squares.mean() ** 2 / squares.var(ddof=1)
        cases = [
            (ses, 24, min(df, 24.0)),
            ([1.0, 1.0001], 24, 24.0),
            ([1.0, 1.0, 10.0], 24, 1.0),
            ([1.0, 1.0], 24, 24),
            ([1.0], 24, 24),
        ]
        for window_ses, engine_df, expected in cases:
            with self.subTest(ses=window_ses, engine_df=engine_df):
                found = design_module._window_df(window_ses, engine_df)
                self.assertAlmostEqual(found, expected)


class DesignIntervalTest(TestCase):
    def _assert_interval(self, found: Detectability) -> None:
        mde = found.mde
        assert mde is not None
        for interval, point in (
            (found.average_mde_interval, mde.average_mde),
            (found.relative_mde_interval, found.relative_mde),
        ):
            assert interval is not None and point is not None
            self.assertLess(interval[0], point)
            self.assertLess(point, interval[1])

    def _assert_band_crosses_target_at_the_ends(self, found: Detectability) -> None:
        interval = found.relative_mde_interval
        assert interval is not None
        (_, _, upper_edge), (_, lower_edge, _) = found.power_interval(
            list(interval), "relative"
        )
        self.assertAlmostEqual(upper_edge, cast_float(found.target_power), places=9)
        self.assertAlmostEqual(lower_edge, cast_float(found.target_power), places=9)

    def test_one_window(self) -> None:
        found = _found(_design())
        self.assertEqual(found.mde_windows_used, 1)
        self.assertTrue(math.isnan(found.mde_window_terms[0][2]))
        mde = found.mde
        assert mde is not None
        self.assertEqual(found.mde_window_terms[0][4], mde.degrees_of_freedom)
        self._assert_interval(found)
        self._assert_band_crosses_target_at_the_ends(found)

    def test_two_and_four_windows(self) -> None:
        widths = []
        for windows in (2, 4):
            found = _found(_design(mde_windows=windows))
            mde = found.mde
            assert mde is not None
            for _, _, _, _, df in found.mde_window_terms:
                assert df is not None
                self.assertGreaterEqual(df, 1.0)
                self.assertLessEqual(df, cast_float(mde.degrees_of_freedom))
            self.assertEqual(found.mde_windows_used, windows)
            self._assert_interval(found)
            self._assert_band_crosses_target_at_the_ends(found)
            lower, upper = found.relative_mde_interval or (0.0, 0.0)
            widths.append((upper - lower) / cast_float(found.relative_mde))
        self.assertLess(widths[1], widths[0])

    def test_power_band_brackets_the_curve(self) -> None:
        found = _found(_design(mde_windows=2))
        self.assertEqual(len(found.power_curve_interval), len(found.power_curve))
        for (effect, power), (band_effect, lower, upper) in zip(
            found.power_curve, found.power_curve_interval
        ):
            self.assertEqual(effect, band_effect)
            self.assertLessEqual(lower, power)
            self.assertLessEqual(power, upper)

    def test_an_unreachable_design_keeps_the_band_but_has_no_mde_interval(
        self,
    ) -> None:
        with patch.object(design_module, "_se_growth", return_value=1.0):
            found = _design(
                mde_windows=4,
                cost_arm="donor",
                cost_share=0.5,
                forced_treated_units=[],
                estimator="SDID",
                inference=[Jackknife()],
            ).detectability

        self.assertEqual(found.status, "unreachable")
        self.assertIsNone(found.average_mde_interval)
        self.assertIsNone(found.relative_mde_interval)
        self.assertEqual(len(found.power_curve_interval), len(found.power_curve))
        for (_, power), (_, lower, upper) in zip(
            found.power_curve, found.power_curve_interval
        ):
            self.assertLessEqual(lower, power)
            self.assertLessEqual(power, upper)

    def test_reproducible(self) -> None:
        first = _found(_design(mde_windows=2))
        second = _found(_design(mde_windows=2))
        self.assertEqual(first.relative_mde_interval, second.relative_mde_interval)
        self.assertEqual(first.power_curve_interval, second.power_curve_interval)

    def test_lengths_and_serialization(self) -> None:
        result = _design(mde_windows=2, mde_test_periods=[3, 7])
        table = result.mde_by_test_periods
        assert table is not None
        self.assertTrue(
            (table["relative_mde_lower"] < table["relative_mde"]).all()
            and (table["relative_mde"] < table["relative_mde_upper"]).all()
        )
        record = json.loads(result.to_json())
        found = record["detectability"]
        self.assertEqual(
            found["relative_mde_interval"],
            list(_found(result).relative_mde_interval or ()),
        )
        self.assertEqual(len(found["power_curve_interval"]), 3)
        self.assertIn("relative_mde_upper", record["mde_by_test_periods"][0])


def cast_float(value: float | None) -> float:
    assert value is not None
    return value
