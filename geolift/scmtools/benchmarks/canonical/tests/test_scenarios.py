# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import unittest

from .. import scenarios as sc


class ScenariosTest(unittest.TestCase):
    def test_core_cell_count(self) -> None:
        # 4 core scenarios x 8 shapes x 7 effects.
        self.assertEqual(len(sc.iter_cells()), 224)

    def test_optional_cell_count(self) -> None:
        # + 2 optional scenarios x 8 shapes x 7 effects.
        self.assertEqual(len(sc.iter_cells(include_optional=True)), 336)

    def test_eight_shapes(self) -> None:
        self.assertEqual(len(sc.SHAPES), 8)
        self.assertIn(sc.Shape(5, 3), sc.SHAPES)  # R=1/2 control-scarce
        self.assertIn(sc.Shape(25, 75), sc.SHAPES)  # R=3 control-rich
        self.assertIn(sc.Shape(1, 10), sc.SHAPES)  # single-treated

    def test_size_test_counts(self) -> None:
        self.assertEqual(sc.n_size_tests(), 32)
        self.assertEqual(sc.n_size_tests(include_optional=True), 48)

    def test_effect_grid(self) -> None:
        # No effect, the lifts results/ was run on, then the drops that mirror them.
        self.assertEqual(sc.EFFECTS, (0.0, 0.05, 0.10, 0.15, -0.05, -0.10, -0.15))

    def test_canonical_shape(self) -> None:
        self.assertEqual(sc.CANONICAL_SHAPE, sc.Shape(25, 50))

    def test_size_test_count_counts_only_tau0_pairs(self) -> None:
        # C = distinct (scenario, shape) pairs that have a tau=0 cell. A grid whose
        # effects exclude 0 contributes zero size tests (the gate is skipped).
        no_null = sc.iter_cells(scenarios=("S1",), effects=(0.05, 0.10))
        self.assertEqual(
            len({(c.scenario, c.shape.label) for c in no_null if c.effect == 0.0}), 0
        )
        with_null = sc.iter_cells(scenarios=("S1",), effects=(0.0, 0.10))
        self.assertEqual(
            len({(c.scenario, c.shape.label) for c in with_null if c.effect == 0.0}), 8
        )

    def test_control_scarce_eligibility(self) -> None:
        scarce = sc.Cell("S1", sc.Shape(25, 13), 0.10)
        self.assertFalse(sc.eligible(scarce, requires_controls_ge_treated=True))
        self.assertTrue(sc.eligible(scarce))

    def test_scenario_order_and_overrides(self) -> None:
        # Core first (S1-S4), optional last (S5-S6).
        self.assertEqual(sc.CORE_SCENARIOS, ("S1", "S2", "S3", "S4"))
        self.assertEqual(sc.OPTIONAL_SCENARIOS, ("S5", "S6"))
        self.assertEqual(sc.SCENARIOS["S1"].overrides, {})
        self.assertIn("serial_phi", sc.SCENARIOS["S2"].overrides)  # Dependence
        self.assertIn("outliers_enabled", sc.SCENARIOS["S3"].overrides)  # Robustness
        self.assertIn("spillover_enabled", sc.SCENARIOS["S4"].overrides)  # Spillover
        self.assertIn("het_sd_frac", sc.SCENARIOS["S5"].overrides)  # Heterogeneity
        self.assertIn(
            "loading_shift_enabled", sc.SCENARIOS["S6"].overrides
        )  # Divergent

    def test_explicit_subset(self) -> None:
        cells = sc.iter_cells(scenarios=("S1",), effects=(0.0, 0.10))
        self.assertEqual(len(cells), 8 * 2)
        self.assertTrue(all(c.scenario == "S1" for c in cells))
