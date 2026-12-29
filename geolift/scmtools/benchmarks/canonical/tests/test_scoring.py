# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import unittest
from typing import cast

from .. import report, scoring
from ..contract import Estimate
from ..scoring import CellScore


def _req(v: float | None) -> float:
    """Assert a metric is present and return it (narrows Optional for the checker)."""
    assert v is not None
    return v


def _score(
    ests: list[Estimate],
    taus: list[float],
    *,
    method: str = "m",
    effect: float = 0.10,
) -> CellScore:
    return scoring.score_cell(
        ests,
        taus,
        0.05,
        method=method,
        scenario="S1",
        shape_label="nt5_nc10",
        n_treated=5,
        n_control=10,
        effect=effect,
        family="counts",
        scale="relative",
    )


def _cs(
    rmse: float,
    is_: float,
    scenario: str = "S1",
    shape_label: str = "s",
    effect: float = 0.10,
    power: float | None = None,
    false_lift_rate: float | None = None,
    false_drop_rate: float | None = None,
) -> CellScore:
    return CellScore(
        method="m",
        scenario=scenario,
        shape_label=shape_label,
        n_treated=5,
        n_control=10,
        effect=effect,
        family="counts",
        scale="relative",
        n=1,
        n_fail=0,
        failure_rate=0.0,
        cell_failed=False,
        n_point=1,
        n_interval=1,
        point_output_rate=1.0,
        interval_output_rate=1.0,
        interval_metric_scope="attempted_replications",
        inference_status_summary=None,
        inference_warning_rate=0.0,
        assignment_applicability=None,
        point_equivalence_summary=None,
        rmse=rmse,
        mc_se_rmse=None,
        interval_score=is_,
        mc_se_is=None,
        bias=None,
        variance=None,
        mc_se_bias=None,
        coverage=None,
        mc_se_coverage=None,
        size=None,
        mc_se_size=None,
        false_lift_rate=false_lift_rate,
        mc_se_false_lift=None,
        false_drop_rate=false_drop_rate,
        mc_se_false_drop=None,
        power=power,
        mc_se_power=None,
        wrong_sign_rate=None,
        mc_se_wrong_sign=None,
        mean_width=None,
        se_over_sd=None,
    )


class ScoreCellTest(unittest.TestCase):
    def test_perfect_coverage_and_rejection(self) -> None:
        ests = [Estimate(0.10, 0.05, 0.15) for _ in range(10)]
        s = _score(ests, [0.10] * 10)
        self.assertEqual(s.coverage, 1.0)  # true 0.10 in [0.05, 0.15]
        self.assertEqual(s.power, 1.0)  # 0 not in [0.05, 0.15]
        self.assertIsNone(s.size)  # set only at effect 0
        bias, rmse = _req(s.bias), _req(s.rmse)
        self.assertAlmostEqual(bias, 0.0, places=12)
        self.assertAlmostEqual(rmse, 0.0, places=12)

    def test_rmse_bias_variance_decomposition(self) -> None:
        ests = [Estimate(0.12, 0.0, 0.2), Estimate(0.08, 0.0, 0.2)]
        s = _score(ests, [0.10, 0.10])
        # errors +0.02 / -0.02: bias 0, rmse 0.02, variance 0.0004.
        bias, rmse, var = _req(s.bias), _req(s.rmse), _req(s.variance)
        self.assertAlmostEqual(bias, 0.0, places=12)
        self.assertAlmostEqual(rmse, 0.02, places=12)
        self.assertAlmostEqual(bias**2 + var, rmse**2, places=12)

    def test_interval_score_penalizes_miscoverage(self) -> None:
        # true 0.10 > hi -0.05: IS = width + (2/alpha)(true - hi).
        s = _score([Estimate(0.0, -0.10, -0.05)], [0.10])
        expected = 0.05 + (2.0 / 0.05) * (0.10 - (-0.05))
        self.assertAlmostEqual(_req(s.interval_score), expected, places=10)

    def test_failure_counts_as_non_cover_non_reject(self) -> None:
        s = _score([Estimate(error="boom"), Estimate(0.10, 0.05, 0.15)], [0.10, 0.10])
        self.assertEqual(s.n, 2)
        self.assertEqual(s.n_fail, 1)
        self.assertEqual(s.failure_rate, 0.5)
        self.assertEqual(s.coverage, 0.5)  # failure does not cover
        self.assertEqual(s.power, 0.5)  # failure does not reject

    def test_point_only_output_does_not_change_existing_method_metrics(self) -> None:
        estimates = [Estimate(1.0), Estimate(0.10, 0.05, 0.15)]
        score = _score(estimates, [0.10, 0.10])
        self.assertEqual(score.n_point, 2)
        self.assertEqual(score.n_interval, 1)
        self.assertAlmostEqual(_req(score.rmse), 0.0)

    def test_meridian_point_metrics_include_point_only_output(self) -> None:
        estimates = [Estimate(1.0), Estimate(0.10, 0.05, 0.15)]
        score = _score(estimates, [0.10, 0.10], method="MeridianGeoX")
        self.assertEqual(score.n_point, 2)
        self.assertEqual(score.n_interval, 1)
        self.assertAlmostEqual(_req(score.rmse), (0.81 / 2.0) ** 0.5)

    def test_cell_failed_flag(self) -> None:
        ests = [Estimate(error="x")] * 6 + [Estimate(0.1, 0.05, 0.15)] * 94
        s = _score(ests, [0.10] * 100)
        self.assertTrue(s.cell_failed)  # 6% > 5%

    def test_null_rejections_split_into_false_lifts_and_false_drops(self) -> None:
        ests = [
            Estimate(0.10, 0.05, 0.15),  # false lift
            Estimate(0.08, 0.01, 0.20),  # false lift
            Estimate(-0.10, -0.15, -0.05),  # false drop
            Estimate(0.0, -0.05, 0.05),  # no rejection
        ]
        s = _score(ests, [0.0] * 4, effect=0.0)
        self.assertEqual(
            (s.size, s.false_lift_rate, s.false_drop_rate), (0.75, 0.5, 0.25)
        )
        self.assertAlmostEqual(_req(s.mc_se_false_lift), (0.5 * 0.5 / 4) ** 0.5)
        self.assertIsNone(s.wrong_sign_rate)  # no effect, so no wrong side

    def test_wrong_sign_rate_counts_rejections_opposite_the_effect(self) -> None:
        ests = [
            Estimate(0.10, 0.05, 0.15),  # right sign
            Estimate(-0.10, -0.15, -0.05),  # wrong sign
            Estimate(0.0, -0.05, 0.05),  # no rejection
            Estimate(error="boom"),  # failure: neither
        ]
        s = _score(ests, [0.10] * 4)
        self.assertEqual((s.power, s.wrong_sign_rate), (0.5, 0.25))
        self.assertIsNone(s.false_lift_rate)  # set only at effect 0
        drop = _score(ests, [-0.10] * 4, effect=-0.10)
        self.assertEqual((drop.power, drop.wrong_sign_rate), (0.5, 0.25))

    def test_misaligned_lengths_raise(self) -> None:
        with self.assertRaises(ValueError):
            _score([Estimate(0.1, 0.0, 0.2)], [0.1, 0.1])


class AttachSizeTest(unittest.TestCase):
    def test_size_comes_from_the_same_methods_effect_zero_cell(self) -> None:
        null = _cs(
            0.1,
            0.1,
            effect=0.0,
            power=0.04,
            false_lift_rate=0.03,
            false_drop_rate=0.01,
        )
        other_shape_null = _cs(0.1, 0.1, shape_label="t", effect=0.0, power=0.5)
        effect = _cs(0.1, 0.1, effect=0.10, power=0.9)
        orphan = _cs(0.1, 0.1, shape_label="u", effect=0.10, power=0.7)
        out = scoring.attach_size([effect, orphan], [null, other_shape_null])
        self.assertEqual([(s.size, s.power) for s in out], [(0.04, 0.9), (None, 0.7)])
        self.assertEqual(
            [(s.false_lift_rate, s.false_drop_rate) for s in out],
            [(0.03, 0.01), (None, None)],
        )
        (null_out,) = scoring.attach_size([null])
        self.assertEqual((null_out.size, null_out.power), (0.04, 0.04))


class GateAndRankingTest(unittest.TestCase):
    def test_size_gate_critical_count(self) -> None:
        # Exact one-sided Bonferroni gate at alpha=0.05, R=500, C=32: k*=41 (rate
        # ~0.082).
        self.assertEqual(scoring.size_gate_critical_count(0.05, 500, 32), 41)

    def test_size_gate_critical_count_rejects_degenerate(self) -> None:
        with self.assertRaises(ValueError):
            scoring.size_gate_critical_count(0.05, 500, 0)  # n_tests == 0
        with self.assertRaises(ValueError):
            scoring.size_gate_critical_count(0.05, 0, 32)  # n_reps == 0

    def test_size_violation(self) -> None:
        crit = scoring.size_gate_critical_count(0.05, 500, 32)  # k* = 41
        self.assertEqual(crit, 41)
        self.assertTrue(scoring.size_violation(41, crit))  # count reaches k*
        self.assertFalse(scoring.size_violation(40, crit))  # one below the boundary
        self.assertFalse(scoring.size_violation(None, crit))
        # No gate (critical_count=None, i.e. no tau=0 cells) never flags a violation.
        self.assertFalse(scoring.size_violation(500, None))

    def test_mde80_interpolation(self) -> None:
        mde = scoring.mde80([(0.0, 0.05), (0.05, 0.5), (0.10, 0.9)])
        self.assertAlmostEqual(_req(mde), 0.0875, places=4)

    def test_mde80_is_separate_for_lifts_and_drops(self) -> None:
        def lift_and_drop(cells: list[CellScore]) -> tuple[object, object]:
            ((*_, lift, drop),) = report.mde_rows(cells)
            return lift, drop

        curve = [(0.0, 0.05), (0.05, 0.5), (0.10, 0.9), (-0.05, 0.3), (-0.10, 0.6)]
        cells = [_cs(0.1, 0.1, effect=e, power=p) for e, p in curve]
        lift, drop = lift_and_drop(cells)
        self.assertAlmostEqual(cast(float, lift), 0.0875)
        self.assertIsNone(drop)  # drops reach only 60% power
        cells.append(_cs(0.1, 0.1, effect=-0.15, power=1.0))
        self.assertAlmostEqual(cast(float, lift_and_drop(cells)[1]), -0.125)
        lifts_only = [c for c in cells if c.effect >= 0]
        self.assertIsNone(lift_and_drop(lifts_only)[1])  # no drop cells: not measured

    def test_mde80_unreached(self) -> None:
        self.assertIsNone(scoring.mde80([(0.0, 0.1), (0.10, 0.5)]))

    def test_dominates(self) -> None:
        self.assertTrue(scoring.dominates([_cs(1.0, 1.0)], [_cs(2.0, 2.0)]))
        self.assertFalse(scoring.dominates([_cs(2.0, 2.0)], [_cs(1.0, 1.0)]))
        self.assertFalse(
            scoring.dominates([_cs(1.0, 2.0)], [_cs(1.0, 1.0)])
        )  # worse on IS
        self.assertFalse(scoring.dominates([_cs(1.0, 1.0)], [_cs(1.0, 1.0)]))  # tie

    def test_dominates_matches_cells_by_key_not_position(self) -> None:
        # Same two cells (effect 0.0 and 0.10) listed in DIFFERENT orders. By cell:
        # a beats b at effect 0.0 (1<5) but is worse at effect 0.10 (4>3) -> a does
        # NOT dominate. A positional zip would pair a's 0.0-cell against b's
        # 0.10-cell and wrongly report dominance; key-matching gets it right.
        a = [_cs(1.0, 1.0, effect=0.0), _cs(4.0, 4.0, effect=0.10)]
        b = [_cs(3.0, 3.0, effect=0.10), _cs(5.0, 5.0, effect=0.0)]
        self.assertFalse(scoring.dominates(a, b))
        # Genuine dominance across two cells, still in mismatched order.
        a2 = [_cs(1.0, 1.0, effect=0.0), _cs(1.0, 1.0, effect=0.10)]
        b2 = [_cs(2.0, 2.0, effect=0.10), _cs(2.0, 2.0, effect=0.0)]
        self.assertTrue(scoring.dominates(a2, b2))
