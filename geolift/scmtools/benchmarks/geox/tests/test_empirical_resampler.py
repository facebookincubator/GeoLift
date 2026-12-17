# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import unittest
from importlib.util import find_spec

if any(find_spec(name) is None for name in ("meridian_geox",)):
    raise unittest.SkipTest("needs the geolift[benchmarks] extra (meridian_geox)")

import numpy as np
import pandas as pd

from ..empirical_resampler import EmpiricalResampleConfig, resample_google_panel
from ..google_example import load_google_single_cell_example


class EmpiricalResamplerTest(unittest.TestCase):
    def test_resample_is_complete_positive_and_deterministic(self) -> None:
        example = load_google_single_cell_example()
        first = resample_google_panel(example.design_data, seed=7)
        second = resample_google_panel(example.design_data, seed=7)
        self.assertEqual(first["location"].nunique(), 114)
        self.assertEqual(first["date"].nunique(), 121)
        self.assertEqual(len(first), 114 * 121)
        self.assertEqual(list(first.columns), ["date", "location", "conversions"])
        self.assertTrue((first["conversions"] > 0.0).all())
        np.testing.assert_array_equal(
            first["conversions"].to_numpy(),
            second["conversions"].to_numpy(),
        )
        expected_dates = pd.date_range(first["date"].min(), periods=121, freq="D")
        self.assertTrue(
            np.array_equal(first["date"].drop_duplicates().to_numpy(), expected_dates)
        )

    def test_different_seeds_change_the_panel(self) -> None:
        data = load_google_single_cell_example().design_data
        first = resample_google_panel(data, seed=1)
        second = resample_google_panel(data, seed=2)
        self.assertFalse(
            np.array_equal(
                first["conversions"].to_numpy(), second["conversions"].to_numpy()
            )
        )

    def test_supports_prespecified_daily_block_lengths(self) -> None:
        data = load_google_single_cell_example().design_data
        primary = resample_google_panel(data, seed=3)
        explicit_primary = resample_google_panel(
            data,
            seed=3,
            config=EmpiricalResampleConfig(block_days=14),
        )
        shorter_memory = resample_google_panel(
            data,
            seed=3,
            config=EmpiricalResampleConfig(block_days=7),
        )
        self.assertEqual(len(primary), 114 * 121)
        self.assertEqual(len(shorter_memory), 114 * 121)
        np.testing.assert_array_equal(
            primary["conversions"].to_numpy(),
            explicit_primary["conversions"].to_numpy(),
        )
        self.assertFalse(
            np.array_equal(
                primary["conversions"].to_numpy(),
                shorter_memory["conversions"].to_numpy(),
            )
        )

    def test_rejects_nonpositive_block_length(self) -> None:
        data = load_google_single_cell_example().design_data
        with self.assertRaisesRegex(ValueError, "block_days must be positive"):
            resample_google_panel(
                data,
                seed=1,
                config=EmpiricalResampleConfig(block_days=0),
            )
