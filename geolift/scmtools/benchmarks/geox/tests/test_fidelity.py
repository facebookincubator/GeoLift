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

from ..fidelity import summarize_panel
from ..fidelity_metrics import (
    fidelity_gate_failures,
    FidelitySignature,
    passes_fidelity_gates,
)


class FidelityTest(unittest.TestCase):
    def test_gates_report_material_departures(self) -> None:
        source = FidelitySignature(100.0, 100.0, 0.0, 0.9, 0.7, 0.4, 0.1, 0.6)
        passing = FidelitySignature(80.0, 130.0, 1.0, 0.8, 0.55, -4.0, 0.15, 0.5)
        failing = FidelitySignature(79.0, 131.0, 1.0, 0.79, 0.54, -4.0, 0.16, 0.49)

        self.assertTrue(passes_fidelity_gates(source, passing))
        self.assertEqual(
            fidelity_gate_failures(source, failing),
            [
                "geo_mean",
                "geo_variance",
                "acf_1",
                "acf_7",
                "first_eigen_share",
                "cross_correlation",
            ],
        )

    def test_reports_prespecified_panel_geometry(self) -> None:
        dates = pd.date_range("2020-01-01", periods=91, freq="D")
        values = np.exp(
            np.arange(91)[:, None] * 0.001
            + np.array([[0.0, 0.2, 0.4]])
            + 0.02 * np.sin(np.arange(91)[:, None] + np.arange(3)[None, :])
        )
        panel = pd.DataFrame(
            {
                "date": np.repeat(dates.to_numpy(), 3),
                "location": np.tile(np.array(["1", "2", "3"]), 91),
                "conversions": values.reshape(-1),
            }
        )
        rows = summarize_panel(panel, generator="test", iteration=2)

        metrics = {row.metric for row in rows}
        self.assertEqual(
            metrics,
            {
                "geo_mean",
                "geo_variance",
                "common_trend",
                "weekday_effect",
                "within_geo_acf_lag_1",
                "within_geo_acf_lag_7",
                "within_geo_acf_lag_14",
                "cross_geo_correlation",
                "covariance_eigenvalue_share",
            },
        )
        self.assertTrue(all(np.isfinite(row.value) for row in rows))
        self.assertTrue(all(row.generator == "test" for row in rows))
