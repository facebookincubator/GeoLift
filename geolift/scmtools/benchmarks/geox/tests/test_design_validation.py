# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import unittest
from importlib.util import find_spec
from unittest import mock

if any(find_spec(name) is None for name in ("meridian_geox",)):
    raise unittest.SkipTest("needs the geolift[benchmarks] extra (meridian_geox)")

import pandas as pd
from meridian_geox import api

from .. import design_validation
from ..google_example import load_google_single_cell_example
from ..walkthrough import notebook_analysis_config, SelectedWalkthroughDesign


class _FakeGenerator:
    name = "factor"

    def __init__(self, panel: pd.DataFrame) -> None:
        self._panel = panel

    def sample(self, *, seed: int) -> pd.DataFrame:
        del seed
        return self._panel.copy()

    def evidence(self) -> dict[str, object]:
        return {}


class DesignValidationTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.example = load_google_single_cell_example()
        cls.generator = _FakeGenerator(
            cls.example.analysis_data[["date", "location", "conversions"]]
        )

    def _selected_design(self) -> SelectedWalkthroughDesign:
        return SelectedWalkthroughDesign(
            design_id="design-id",
            artifact=self.example.saved_design,
            metrics=pd.DataFrame(
                [
                    {
                        "r2": 0.9,
                        "mde": 0.1,
                        "p_value (AA)": 0.5,
                        "treatment_conversions_pct": 30.0,
                    }
                ]
            ),
        )

    def _analysis_result(self) -> api.AnalysisResult:
        estimate = api.Estimate(
            point_estimate=0.0,
            lower_bound=-0.1,
            upper_bound=0.1,
            standard_deviation=0.05,
            p_value=0.9,
        )
        return api.AnalysisResult(
            results={
                api.CELL_1: api.AnalysisMetrics(
                    lift=estimate,
                    percent_lift=estimate,
                )
            },
            analysis_config=notebook_analysis_config(self.example.saved_design),
        )

    def test_attempt_uses_walkthrough_seams_and_records_outputs(self) -> None:
        with (
            mock.patch.object(
                design_validation,
                "run_walkthrough_design_data",
                return_value=self._selected_design(),
            ) as run_design,
            mock.patch.object(
                design_validation,
                "run_walkthrough_analysis_data",
                return_value=self._analysis_result(),
            ),
        ):
            attempt = design_validation.run_design_attempt(
                self.generator,
                rep=2,
                seed=44,
            )

        design_data = run_design.call_args.args[0]
        self.assertEqual(design_data["date"].nunique(), 91)
        self.assertEqual(
            list(design_data.columns),
            ["date", "location", "conversions"],
        )
        self.assertTrue(attempt.design_success)
        self.assertTrue(attempt.analysis_success)
        self.assertTrue(attempt.interval_output)
        self.assertEqual(attempt.r2, 0.9)
        self.assertEqual(attempt.mde, 0.1)
        self.assertEqual(attempt.aa_p_value, 0.5)
        self.assertIsNotNone(attempt.assignment_hash)

    def test_design_failure_is_one_recorded_attempt(self) -> None:
        with mock.patch.object(
            design_validation,
            "run_walkthrough_design_data",
            side_effect=ValueError("no eligible designs"),
        ):
            attempt = design_validation.run_design_attempt(
                self.generator,
                rep=0,
                seed=42,
            )

        self.assertFalse(attempt.design_success)
        self.assertEqual(attempt.design_error, "no eligible designs")
        self.assertEqual(attempt.placebo_support, "not_attempted")
        self.assertFalse(attempt.interval_output)

    def test_analysis_failure_records_placebo_shortage(self) -> None:
        with (
            mock.patch.object(
                design_validation,
                "run_walkthrough_design_data",
                return_value=self._selected_design(),
            ),
            mock.patch.object(
                design_validation,
                "run_walkthrough_analysis_data",
                side_effect=ValueError(
                    "Insufficient valid placebo candidates (found 4)"
                ),
            ),
        ):
            attempt = design_validation.run_design_attempt(
                self.generator,
                rep=0,
                seed=42,
            )

        self.assertTrue(attempt.design_success)
        self.assertFalse(attempt.analysis_success)
        self.assertEqual(attempt.placebo_support, "fewer_than_10")
        self.assertIn("found 4", attempt.analysis_error or "")

    def test_validation_skips_completed_replications(self) -> None:
        expected = design_validation.DesignAttempt(
            scenario="factor",
            rep=1,
            seed=43,
            design_success=False,
            design_error="failed",
            design_id=None,
            assignment_hash=None,
            n_treated=None,
            n_control=None,
            n_excluded_geos=None,
            n_excluded_dates=None,
            r2=None,
            mde=None,
            aa_p_value=None,
            treatment_conversions_pct=None,
            design_seconds=0.1,
            analysis_success=False,
            analysis_error=None,
            placebo_support="not_attempted",
            interval_output=False,
            point_estimate=None,
            lower_bound=None,
            upper_bound=None,
            p_value=None,
            analysis_seconds=0.0,
        )
        with mock.patch.object(
            design_validation,
            "parallel_reps",
            return_value=[expected],
        ) as parallel:
            results = design_validation.run_design_validation(
                self.generator,
                reps=2,
                seed=42,
                workers=3,
                completed={0},
            )

        tasks, _worker, workers = parallel.call_args.args
        self.assertEqual([(task.rep, task.seed) for task in tasks], [(1, 43)])
        self.assertEqual(workers, 3)
        self.assertEqual(results.iloc[0]["design_error"], "failed")
