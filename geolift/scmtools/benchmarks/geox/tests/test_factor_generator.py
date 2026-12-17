# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import unittest
from importlib.util import find_spec

if any(find_spec(name) is None for name in ("meridian_geox",)):
    raise unittest.SkipTest("needs the geolift[benchmarks] extra (meridian_geox)")

import numpy as np

from ..factor_generator import fit_google_factor_generator
from ..google_example import load_google_single_cell_example


class FactorGeneratorTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.example = load_google_single_cell_example()
        cls.generator = fit_google_factor_generator(cls.example.design_data)

    def test_fit_records_prespecified_selection_evidence(self) -> None:
        generator = self.generator
        self.assertEqual(len(generator.candidate_scores), 25)
        self.assertEqual(
            {
                (score.factor_count, score.ridge_penalty)
                for score in generator.candidate_scores
            },
            {
                (factor_count, ridge_penalty)
                for factor_count in (1, 2, 3, 4, 5)
                for ridge_penalty in (0.0001, 0.001, 0.01, 0.1, 1.0)
            },
        )
        expected = min(
            generator.candidate_scores,
            key=lambda score: (
                score.validation_mse,
                score.factor_count,
                -score.ridge_penalty,
            ),
        )
        self.assertEqual(generator.selected_factor_count, expected.factor_count)
        self.assertEqual(generator.selected_ridge_penalty, expected.ridge_penalty)
        self.assertEqual(generator.validation_mse, expected.validation_mse)
        self.assertTrue(np.isfinite(generator.validation_mse))
        self.assertLess(generator.spectral_radius, 1.0)
        self.assertGreaterEqual(generator.residual_block_days, 3)
        self.assertLessEqual(generator.residual_block_days, 14)
        self.assertTrue(
            all(
                np.isfinite(score.validation_mse)
                for score in generator.candidate_scores
            )
        )

    def test_sample_is_complete_positive_and_deterministic(self) -> None:
        first = self.generator.sample(seed=7)
        second = self.generator.sample(seed=7)
        self.assertEqual(list(first.columns), ["date", "location", "conversions"])
        self.assertEqual(first["location"].nunique(), 114)
        self.assertEqual(first["date"].nunique(), 121)
        self.assertEqual(len(first), 114 * 121)
        self.assertTrue(np.isfinite(first["conversions"]).all())
        self.assertTrue((first["conversions"] > 0.0).all())
        np.testing.assert_array_equal(
            first["conversions"].to_numpy(),
            second["conversions"].to_numpy(),
        )

    def test_different_seeds_change_the_panel(self) -> None:
        first = self.generator.sample(seed=1)
        second = self.generator.sample(seed=2)
        self.assertFalse(
            np.array_equal(
                first["conversions"].to_numpy(),
                second["conversions"].to_numpy(),
            )
        )
