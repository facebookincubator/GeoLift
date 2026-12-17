# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import unittest
from importlib.util import find_spec
from typing import cast
from unittest import mock

if any(find_spec(name) is None for name in ("meridian_geox",)):
    raise unittest.SkipTest("needs the geolift[benchmarks] extra (meridian_geox)")

import numpy as np
import pandas as pd
from meridian_geox import api

from .. import realization
from ..walkthrough import notebook_analysis_config, SelectedWalkthroughDesign


class GeoXRealizationTest(unittest.TestCase):
    def _panel(self) -> pd.DataFrame:
        dates = pd.date_range("2020-01-01", periods=121, freq="D")
        return pd.DataFrame(
            {
                "date": np.repeat(dates.to_numpy(), 3),
                "location": np.tile(np.array(["1", "2", "3"]), 121),
                "conversions": np.tile(np.array([10.0, 20.0, 1000.0]), 121),
            }
        )

    def _design(self) -> api.Design:
        return api.Design(
            designs={
                api.CELL_1: api.PerCellDesign(
                    treatment_geos={"1"},
                    minimum_detectable_effect=0.1,
                    design_implied_cpic=1.0,
                    p_value=0.5,
                    budget=1.0,
                )
            },
            control_geos={"2"},
            excluded_geos={"3"},
        )

    def _analysis_result(self, design: api.Design) -> api.AnalysisResult:
        estimate = api.Estimate(
            point_estimate=29.0,
            lower_bound=0.0,
            upper_bound=58.0,
            standard_deviation=14.5,
            p_value=0.5,
        )
        return api.AnalysisResult(
            results={
                api.CELL_1: api.AnalysisMetrics(
                    lift=estimate,
                    percent_lift=estimate,
                )
            },
            analysis_config=notebook_analysis_config(design),
            excluded_dates={
                cast(pd.Timestamp, pd.Timestamp("2020-01-02")),
                cast(pd.Timestamp, pd.Timestamp("2020-04-02")),
            },
        )

    def test_injects_effect_and_builds_one_common_truth_panel(self) -> None:
        design = self._design()
        selected = SelectedWalkthroughDesign("design", design, pd.DataFrame())
        with mock.patch.object(
            realization,
            "run_walkthrough_analysis_data",
            return_value=self._analysis_result(design),
        ) as analyze:
            result = realization.realize_geox_panel(
                self._panel(),
                selected,
                effect=0.10,
            )

        analyzed = analyze.call_args.args[0]
        treated_post = analyzed.loc[
            (analyzed["location"] == "1")
            & (analyzed["date"] >= pd.Timestamp("2020-04-01")),
            "conversions",
        ]
        self.assertTrue((treated_post == 11.0).all())
        self.assertEqual(result.panel.n_treated, 1)
        self.assertEqual(result.panel.n_control, 1)
        self.assertEqual(set(result.panel.df["location"]), {"1", "2"})
        self.assertEqual(len(result.panel.post_periods), 29)
        self.assertEqual(min(result.panel.post_periods), 90)
        self.assertEqual(result.panel.true_cf_mean, 10.0)
        self.assertEqual(result.panel.true_tau, 0.10)
        self.assertEqual(result.native_estimate.tau_hat, 0.10)
        self.assertEqual(result.native_estimate.lo, 0.0)
        self.assertEqual(result.native_estimate.hi, 0.20)
        self.assertNotIn(
            pd.Timestamp("2020-04-02"),
            set(result.panel.df["date"]),
        )
