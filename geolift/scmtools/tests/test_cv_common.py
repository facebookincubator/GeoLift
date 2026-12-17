# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import unittest
from typing import cast

import pandas as pd

from ..configs import StudyConfig
from ..methods.asc_model import ASCModel
from ..methods.base import SCMToolsModel
from ..methods.gsdid_model import GSDIDModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..selection.cv._common import aggregation_for, build_model, build_study, ModelName


class BuildModelTest(unittest.TestCase):
    def test_dispatches_all_supported_candidates(self) -> None:
        expected: tuple[tuple[ModelName, type[SCMToolsModel]], ...] = (
            ("SC", SCModel),
            ("SC_noInt", SCModel),
            ("ASC", ASCModel),
            ("ASC_noInt", ASCModel),
            ("SDID", SDIDModel),
            ("GSDID", GSDIDModel),
            ("GSDID_noTW", GSDIDModel),
        )
        for name, model_type in expected:
            with self.subTest(name=name):
                model = build_model(
                    name,
                    inference=[],
                    do_backdating=False,
                    confidence_level=0.9,
                )
                self.assertIsInstance(model, model_type)
                self.assertFalse(model.do_backdating)
                self.assertEqual(model.confidence_level, 0.9)

    def test_preserves_candidate_specific_constructor_options(self) -> None:
        asc = cast(ASCModel, build_model("ASC"))
        no_time_weights = cast(GSDIDModel, build_model("GSDID_noTW"))

        self.assertIsNone(asc.lambda_)
        self.assertFalse(no_time_weights.use_time_weights)

    def test_noint_variants_drop_only_the_default_intercept(self) -> None:
        cases: tuple[tuple[ModelName, bool], ...] = (
            ("SC", True),
            ("SC_noInt", False),
            ("ASC", True),
            ("ASC_noInt", False),
        )
        for name, fit_intercept in cases:
            with self.subTest(name=name):
                self.assertIs(
                    cast(SCModel, build_model(name)).fit_intercept, fit_intercept
                )
        self.assertIsNone(cast(ASCModel, build_model("ASC_noInt")).lambda_)

    def test_prediction_only_disables_non_prediction_work(self) -> None:
        model = cast(SCModel, build_model("SC", prediction_only=True))

        self.assertEqual(model.inference, [])
        self.assertFalse(model.do_backdating)
        self.assertFalse(model.do_placebo_analysis)
        self.assertFalse(model.print_weights)
        self.assertFalse(model.verbose)

    def test_unknown_model_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "Unknown model name"):
            # pyrefly: ignore[bad-argument-type]: intentional invalid input
            build_model("not-a-model")


class BuildStudyTest(unittest.TestCase):
    def test_preserves_caller_column_roles_and_covariates(self) -> None:
        dates = pd.date_range("2025-01-01", periods=3, freq="D")
        panel = pd.DataFrame(
            {
                "market": ["treated"] * 3 + ["donor"] * 3,
                "day": list(dates) * 2,
                "conversions": [10.0, 11.0, 12.0, 9.0, 10.0, 11.0],
                "treated": [1] * 3 + [0] * 3,
                "spend": [5.0] * 6,
            }
        )
        study = StudyConfig(
            panel=panel,
            outcome_var="conversions",
            unit_id_var="market",
            date_var="day",
            treatment_var="treated",
            treatment_ds=dates[2],
            covariates=("spend",),
        )
        replacement = panel.assign(conversions=panel["conversions"] + 1.0)

        rebuilt = build_study(
            study,
            panel=replacement,
            treatment_ds=dates[1],
            aggregation_method="mean",
        )

        self.assertEqual(rebuilt.outcome_var, "conversions")
        self.assertEqual(rebuilt.unit_id_var, "market")
        self.assertEqual(rebuilt.date_var, "day")
        self.assertEqual(rebuilt.treatment_var, "treated")
        self.assertEqual(rebuilt.covariates, ("spend",))
        self.assertEqual(rebuilt.treatment_ds, dates[1])
        pd.testing.assert_frame_equal(rebuilt.panel, replacement)


class AggregationForTest(unittest.TestCase):
    def test_maps_candidates_to_required_aggregation(self) -> None:
        for name in ("SC", "SC_noInt", "ASC", "ASC_noInt"):
            with self.subTest(name=name):
                self.assertEqual(aggregation_for(name), "mean")
        self.assertIsNone(aggregation_for("SDID"))
        self.assertIsNone(aggregation_for("GSDID"))
        self.assertIsNone(aggregation_for("GSDID_noTW"))
