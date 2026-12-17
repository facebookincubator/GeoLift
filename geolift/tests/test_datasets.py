# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import importlib
import sys
import unittest

import numpy as np
import pandas as pd
from parameterized import parameterized

from ..datasets import simulate_lift, simulated_example_panel


class PackageAttributeTest(unittest.TestCase):
    def test_datasets_is_a_lazy_package_attribute(self) -> None:
        package = importlib.import_module(__name__.rsplit(".", 2)[0])
        module = sys.modules[f"{package.__name__}.datasets"]
        # The import above already bound the attribute; call the lazy hook directly.
        self.assertIs(package.__getattr__("datasets"), module)
        self.assertIn("datasets", dir(package))
        self.assertIn("datasets", package.__all__)


class SimulatedExamplePanelTest(unittest.TestCase):
    def test_shape_columns_and_calendar(self) -> None:
        panel = simulated_example_panel()
        self.assertEqual(panel.shape, (25 * 180, 3))
        self.assertEqual(panel.columns.tolist(), ["geo", "date", "conversions"])
        self.assertEqual(
            sorted(panel["geo"].unique()), [f"com-{2001 + i}" for i in range(25)]
        )
        self.assertEqual(panel["date"].min(), pd.Timestamp("2030-07-03"))
        self.assertEqual(panel["date"].max(), pd.Timestamp("2030-12-29"))
        self.assertEqual(panel["conversions"].dtype, np.float64)

    @parameterized.expand(
        [
            ("seed_0", 0, [1054.0, 1079.0, 1053.0], 129538.0, 219125.0, 3504383.0),
            ("seed_7", 7, [899.0, 933.0, 917.0], 116541.0, 136323.0, 3037335.0),
        ]
    )
    def test_pinned_draws(
        self,
        _: str,
        seed: int,
        first_days: list[float],
        first_geo_total: float,
        last_geo_total: float,
        total: float,
    ) -> None:
        # The days from Aug 19 keep their original draws; earlier history was
        # added before them.
        full = simulated_example_panel(seed)
        panel = full[full["date"] >= "2030-08-19"]
        self.assertEqual(full.iloc[0]["geo"], "com-2001")
        self.assertEqual(panel["conversions"].head(3).tolist(), first_days)
        totals = panel.groupby("geo")["conversions"].sum()
        self.assertEqual(totals["com-2001"], first_geo_total)
        self.assertEqual(totals["com-2025"], last_geo_total)
        self.assertEqual(panel["conversions"].sum(), total)


class SimulateLiftTest(unittest.TestCase):
    def test_changes_only_the_holdout_from_the_start(self) -> None:
        panel = simulated_example_panel()
        before = panel.copy()
        observed = simulate_lift(panel, ["com-2003", "com-2010"], "2030-12-16")
        hit = panel["geo"].isin(["com-2003", "com-2010"]) & (
            panel["date"] >= "2030-12-16"
        )
        np.testing.assert_allclose(
            observed["conversions"][hit], 0.9 * panel["conversions"][hit]
        )
        pd.testing.assert_frame_equal(observed[~hit], panel[~hit])
        pd.testing.assert_frame_equal(panel, before)

    def test_custom_columns_and_lift(self) -> None:
        panel = pd.DataFrame(
            {"g": ["a", "a", "b"], "ds": ["2030-01-01", "2030-01-02", "2030-01-02"]}
        ).assign(y=[10, 10, 10])
        observed = simulate_lift(
            panel, ["a"], "2030-01-02", 0.5, geo_var="g", date_var="ds", outcome_var="y"
        )
        self.assertEqual(observed["y"].tolist(), [10, 15, 10])
