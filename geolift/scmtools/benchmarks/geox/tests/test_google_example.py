# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import unittest
from importlib.util import find_spec

if any(find_spec(name) is None for name in ("meridian_geox",)):
    raise unittest.SkipTest("needs the geolift[benchmarks] extra (meridian_geox)")

from meridian_geox import api

from ..google_example import load_google_single_cell_example


class GoogleSingleCellExampleTest(unittest.TestCase):
    def test_resources_match_walkthrough_contract(self) -> None:
        example = load_google_single_cell_example()
        self.assertEqual(example.package_version, "1.0.1")
        self.assertEqual(example.design_data["location"].nunique(), 114)
        self.assertEqual(example.design_data["date"].nunique(), 91)
        self.assertEqual(example.analysis_data["date"].nunique(), 121)
        self.assertEqual(
            set(example.design_data.columns),
            {"date", "location", "conversions", "spend"},
        )

        design = example.saved_design
        assert design.design_config is not None
        assert design.constraints is not None
        config = design.design_config
        self.assertEqual(config.experiment_duration.days, 30)
        self.assertEqual(config.methodology, api.Methodology.TBR)
        self.assertEqual(
            config.geo_assignment_rule, api.GeoAssignmentRule.STRATIFIED_SAMPLING
        )
        self.assertEqual(config.alpha, 0.10)
        self.assertEqual(config.power, 0.80)
        self.assertEqual(config.design_output_count, 5)
        self.assertEqual(config.n_candidates, 100_000)
        self.assertEqual(config.n_ranked_candidates, 100)
        self.assertEqual(config.min_r2, 0.80)
        self.assertEqual(config.num_strata, 4)
        self.assertEqual(design.constraints.max_conversions_percent, 0.30)
        self.assertEqual(design.excluded_geos, {"105"})
        self.assertEqual(len(design.designs[api.CELL_1].treatment_geos), 27)
        self.assertEqual(len(design.control_geos), 86)
