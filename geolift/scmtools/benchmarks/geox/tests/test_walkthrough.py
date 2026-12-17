# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import unittest
from importlib.util import find_spec
from types import SimpleNamespace
from unittest import mock

if any(find_spec(name) is None for name in ("meridian_geox",)):
    raise unittest.SkipTest("needs the geolift[benchmarks] extra (meridian_geox)")

import pandas as pd
from meridian_geox import api

from .. import walkthrough
from ..google_example import load_google_single_cell_example


class WalkthroughTest(unittest.TestCase):
    def test_design_runs_notebook_contract_and_selects_first_ranked(self) -> None:
        example = load_google_single_cell_example()
        metrics = pd.DataFrame([{"design_id": "first"}, {"design_id": "second"}])
        design_set = SimpleNamespace(
            design_metrics=metrics,
            designs={"first": example.saved_design, "second": example.saved_design},
        )
        with mock.patch.object(
            walkthrough.design, "run_design", return_value=design_set
        ) as run_design:
            selected = walkthrough.run_walkthrough_design(example)

        design_data, config, constraints, quality = run_design.call_args.args
        self.assertIs(design_data, example.design_data)
        self.assertEqual(config.methodology, api.Methodology.TBR)
        self.assertEqual(
            config.geo_assignment_rule, api.GeoAssignmentRule.STRATIFIED_SAMPLING
        )
        self.assertEqual(constraints.excluded_geos, {"105"})
        self.assertTrue(quality.exclude_outlier_dates)
        self.assertEqual(selected.design_id, "first")
        self.assertIs(selected.artifact, example.saved_design)
        self.assertIs(selected.metrics, metrics)

    def test_analysis_runs_once_with_selected_design(self) -> None:
        example = load_google_single_cell_example()
        expected = mock.Mock(spec=api.AnalysisResult)
        with mock.patch.object(
            walkthrough.analysis, "analyze", return_value=expected
        ) as analyze:
            actual = walkthrough.run_walkthrough_analysis(example, example.saved_design)

        analysis_data, config, quality = analyze.call_args.args
        self.assertIs(analysis_data, example.analysis_data)
        self.assertIs(config.design, example.saved_design)
        self.assertEqual(config.analysis_start_date, pd.Timestamp("2020-04-01"))
        self.assertEqual(config.analysis_end_date, pd.Timestamp("2020-04-30"))
        self.assertTrue(quality.exclude_outlier_dates)
        self.assertIs(actual, expected)

    def test_effective_panel_applies_geox_exclusions(self) -> None:
        example = load_google_single_cell_example()
        result = mock.Mock(spec=api.AnalysisResult)
        result.excluded_geos = {"105"}
        result.excluded_dates = {pd.Timestamp("2020-02-01")}
        effective = walkthrough.effective_analysis_data(example, result)
        self.assertNotIn("105", set(effective["location"]))
        self.assertNotIn(pd.Timestamp("2020-02-01"), set(effective["date"]))
