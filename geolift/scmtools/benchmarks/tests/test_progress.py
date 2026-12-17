# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import unittest
from collections.abc import Callable

from ..progress import eta_seconds, hms, Progress


class HmsTest(unittest.TestCase):
    def test_seconds_only(self) -> None:
        self.assertEqual(hms(0), "0s")
        self.assertEqual(hms(9), "9s")
        self.assertEqual(hms(59.4), "59s")

    def test_minutes_and_seconds(self) -> None:
        self.assertEqual(hms(70), "1m10s")
        self.assertEqual(hms(45 * 60 + 12), "45m12s")

    def test_hours_drop_seconds(self) -> None:
        self.assertEqual(hms(3600), "1h00m")
        self.assertEqual(hms(3600 + 61), "1h01m")

    def test_negative_clamps_to_zero(self) -> None:
        self.assertEqual(hms(-5), "0s")


class EtaSecondsTest(unittest.TestCase):
    def test_none_before_progress_and_when_complete(self) -> None:
        self.assertIsNone(eta_seconds(0.0, 10.0, 5.0))
        self.assertIsNone(eta_seconds(10.0, 10.0, 5.0))
        self.assertIsNone(eta_seconds(11.0, 10.0, 5.0))
        self.assertIsNone(eta_seconds(1.0, 0.0, 5.0))

    def test_projects_remaining_from_fraction(self) -> None:
        # 2 of 10 units in 5s -> 8 units at 2.5s/unit = 20s left.
        r1 = eta_seconds(2.0, 10.0, 5.0)
        assert r1 is not None
        self.assertAlmostEqual(r1, 20.0)
        # halfway in 100s -> 100s left.
        r2 = eta_seconds(5.0, 10.0, 100.0)
        assert r2 is not None
        self.assertAlmostEqual(r2, 100.0)


class ProgressTest(unittest.TestCase):
    def _clock(self, ticks: list[float]) -> Callable[[], float]:
        # Returns a callable yielding successive tick values (last repeats).
        state: dict[str, int] = {"i": 0}

        def clock() -> float:
            i = min(state["i"], len(ticks) - 1)
            state["i"] += 1
            return ticks[i]

        return clock

    def test_line_reports_pct_elapsed_and_eta(self) -> None:
        # t0=0 (ctor); after advancing 1 of 4, clock reads 10s.
        p = Progress(4.0, clock=self._clock([0.0, 10.0]))
        p.advance(1.0)
        line = p.line("A1")
        self.assertIn("A1", line)
        self.assertIn("25%", line)
        self.assertIn("10s elapsed", line)
        self.assertIn("~30s left", line)  # 3 units left at 10s/unit

    def test_no_eta_before_any_progress(self) -> None:
        p = Progress(4.0, clock=self._clock([0.0, 3.0]))
        line = p.line()
        self.assertIn("0%", line)
        self.assertNotIn("left", line)

    def test_cost_weighted_projection(self) -> None:
        # Weighted total 16 (e.g. n_treated 1+5+10); finishing the weight-1 unit in
        # 4s projects the remaining weight-15 at the same per-weight rate = 60s = 1m00s.
        p = Progress(16.0, clock=self._clock([0.0, 4.0]))
        p.advance(1.0)
        self.assertIn("~1m00s left", p.line())
