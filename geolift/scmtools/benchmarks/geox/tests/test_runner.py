# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import argparse
import tempfile
import unittest
from collections.abc import Callable, Sequence
from dataclasses import asdict, fields
from importlib.util import find_spec
from unittest import mock

if any(find_spec(name) is None for name in ("diff_diff", "meridian_geox")):
    raise unittest.SkipTest(
        "needs the geolift[benchmarks] extra (diff_diff, meridian_geox)"
    )

import pandas as pd

from ...canonical.contract import Estimate, PanelData
from .. import runner
from ..google_example import load_google_single_cell_example
from ..walkthrough import SelectedWalkthroughDesign


class _Generator:
    name = "factor"

    def sample(self, *, seed: int) -> pd.DataFrame:
        del seed
        return pd.DataFrame()

    def evidence(self) -> dict[str, object]:
        return {}


class _Method:
    name = "SC"

    def fit(self, panel: PanelData) -> Estimate:
        del panel
        return Estimate(tau_hat=0.1, lo=0.0, hi=0.2)


class RunnerCheckpointTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.example = load_google_single_cell_example()

    def test_task_records_design_failure_once_per_effect(self) -> None:
        generator = mock.Mock()
        generator.name = "factor"
        generator.sample.return_value = self.example.analysis_data
        task = runner.BenchmarkTask(generator, 0, 42, (0.0, 0.1), ("SC",))
        with mock.patch.object(
            runner,
            "run_walkthrough_design_data",
            side_effect=ValueError("no design"),
        ):
            results = runner.run_task(task)

        self.assertEqual([result.effect for result in results], [0.0, 0.1])
        self.assertTrue(all(result.method == "DESIGN" for result in results))
        self.assertTrue(all(result.design_error == "no design" for result in results))

    def test_task_fits_canonical_and_native_methods_on_each_effect(self) -> None:
        generator = mock.Mock()
        generator.name = "factor"
        generator.sample.return_value = self.example.analysis_data
        selected = SelectedWalkthroughDesign(
            "design",
            self.example.saved_design,
            pd.DataFrame(
                [
                    {
                        "r2": 0.9,
                        "mde": 0.1,
                        "p_value (AA)": 0.5,
                    }
                ]
            ),
        )
        panel = mock.Mock(n_treated=27, n_control=86, true_cf_mean=10.0)
        realized = mock.Mock(
            panel=panel,
            native_estimate=Estimate(tau_hat=0.1, lo=0.0, hi=0.2),
            excluded_geos=("3", "4"),
            excluded_dates=(pd.Timestamp("2020-01-02"),),
        )
        task = runner.BenchmarkTask(
            generator,
            0,
            42,
            (0.0, 0.1),
            ("SC", "MeridianGeoX"),
        )
        with (
            mock.patch.object(
                runner, "run_walkthrough_design_data", return_value=selected
            ),
            mock.patch.object(runner, "realize_geox_panel", return_value=realized),
            mock.patch.object(
                runner.adapters, "build_methods", return_value=[_Method()]
            ),
        ):
            results = runner.run_task(task)

        self.assertEqual(len(results), 4)
        self.assertCountEqual(
            [result.method for result in results],
            ["SC", "MeridianGeoX", "SC", "MeridianGeoX"],
        )
        self.assertTrue(all(result.assignment_hash for result in results))
        self.assertTrue(all(result.n_excluded_geos == 2 for result in results))
        self.assertTrue(all(result.n_excluded_dates == 1 for result in results))

    def test_inference_expands_rows_and_unrunnable_ones_are_not_scored(self) -> None:
        """Permutation inversion over ~86 donors exceeds the library's refit cap,
        so the row is dumped as not applicable and only the native row is scored."""
        generator = mock.Mock()
        generator.name = "factor"
        generator.sample.return_value = self.example.analysis_data
        selected = SelectedWalkthroughDesign(
            "design",
            self.example.saved_design,
            pd.DataFrame([{"r2": 0.9, "mde": 0.1, "p_value (AA)": 0.5}]),
        )
        realized = mock.Mock(
            panel=mock.Mock(n_treated=27, n_control=86, true_cf_mean=10.0),
            native_estimate=Estimate(tau_hat=0.1, lo=0.0, hi=0.2),
            excluded_geos=(),
            excluded_dates=(),
        )
        task = runner.BenchmarkTask(
            generator,
            0,
            42,
            (0.0,),
            ("SC", "MeridianGeoX"),
            ("permutation_inversion",),
        )
        with (
            mock.patch.object(
                runner, "run_walkthrough_design_data", return_value=selected
            ),
            mock.patch.object(runner, "realize_geox_panel", return_value=realized),
        ):
            results = runner.run_task(task)

        self.assertEqual(
            [result.method for result in results],
            ["SC[permutation_inversion]", "MeridianGeoX"],
        )
        self.assertRegex(results[0].not_applicable or "", "max_total_fits")
        self.assertIsNone(results[0].error)
        scored = runner._method_replications(
            pd.DataFrame(asdict(result) for result in results)
        )
        self.assertEqual([r.method for r in scored], ["MeridianGeoX"])

    def test_task_records_a_realization_failure_for_every_method(self) -> None:
        generator = mock.Mock()
        generator.name = "factor"
        generator.sample.return_value = self.example.analysis_data
        selected = SelectedWalkthroughDesign(
            "design",
            self.example.saved_design,
            pd.DataFrame([{"r2": 0.9, "mde": 0.1, "p_value (AA)": 0.5}]),
        )
        task = runner.BenchmarkTask(generator, 0, 42, (0.0,), ("SC", "MeridianGeoX"))
        with (
            mock.patch.object(
                runner, "run_walkthrough_design_data", return_value=selected
            ),
            mock.patch.object(
                runner, "realize_geox_panel", side_effect=ValueError("bad panel")
            ),
        ):
            results = runner.run_task(task)

        self.assertEqual([result.method for result in results], ["SC", "MeridianGeoX"])
        self.assertTrue(
            all(result.error == "ValueError: bad panel" for result in results)
        )

    def test_completed_batches_are_flushed_and_resumable(self) -> None:
        args = argparse.Namespace(reps=3, seed=42, workers=2)

        def execute(
            tasks: Sequence[runner.BenchmarkTask],
            _worker: Callable[[runner.BenchmarkTask], list[runner.RawFit]],
            _workers: int,
        ) -> list[list[runner.RawFit]]:
            return [
                [
                    runner.RawFit(
                        scenario=task.generator.name,
                        rep=task.rep,
                        seed=task.seed,
                        effect=0.0,
                        method="DESIGN",
                        design_success=False,
                        design_error="failed",
                        design_id=None,
                        assignment_hash=None,
                        r2=None,
                        mde=None,
                        aa_p_value=None,
                        n_excluded_geos=None,
                        n_excluded_dates=None,
                        n_treated=None,
                        n_control=None,
                        true_tau=0.0,
                        true_cf_mean=None,
                        tau_hat=None,
                        lo=None,
                        hi=None,
                        se=None,
                        engine=None,
                        ci_method=None,
                        df=None,
                        seconds=None,
                        pick=None,
                        point_status=None,
                        inference_status=None,
                        inference_error=None,
                        inference_warning=None,
                        error=None,
                    )
                ]
                for task in tasks
            ]

        with tempfile.TemporaryDirectory() as directory:
            path = f"{directory}/raw.csv"
            with mock.patch.object(runner, "parallel_reps", side_effect=execute) as run:
                current = runner.run_pending_tasks(
                    args,
                    [_Generator()],
                    (0.0,),
                    ("SC",),
                    pd.DataFrame(),
                    path,
                )
            checkpoint = pd.read_csv(path)

        self.assertEqual(run.call_count, 2)
        self.assertEqual(list(current["rep"]), [0, 1, 2])
        self.assertEqual(
            [c for c in ("scenario", "rep", "df") if c not in checkpoint], []
        )
        self.assertEqual(list(checkpoint["rep"]), [0, 1, 2])


class ReadPriorRawTest(unittest.TestCase):
    def test_missing_file_resumes_from_nothing(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            self.assertTrue(runner._read_prior_raw(f"{directory}/raw.csv").empty)

    def test_pre_rename_raw_csv_fails_with_a_clear_message(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            path = f"{directory}/raw.csv"
            with open(path, "w") as f:
                f.write("generator,iteration,seed,effect,method,degrees_of_freedom\n")
                f.write("factor,0,42,0.0,SC,19\n")
            with self.assertRaisesRegex(
                SystemExit,
                r"incompatible columns.*'generator,iteration.*fresh --out-dir",
            ):
                runner._read_prior_raw(path)

    def test_current_raw_csv_is_read_back(self) -> None:
        columns = [field.name for field in fields(runner.RawFit)]
        with tempfile.TemporaryDirectory() as directory:
            path = f"{directory}/raw.csv"
            pd.DataFrame([dict.fromkeys(columns)], columns=columns).to_csv(
                path, index=False
            )
            prior = runner._read_prior_raw(path)
        self.assertEqual(list(prior.columns), columns)
        self.assertEqual(len(prior), 1)


class DefaultMethodsTest(unittest.TestCase):
    def test_a_bare_run_fits_the_shared_scmtools_rows(self) -> None:
        """A bare run fits the eight shared SCMTools rows beside the external tools;
        `SC_noInt` and `ASC_noInt` are opt-in through `--methods`."""
        external = {
            "GeoLift-Legacy",
            "CausalPy",
            "GoogleMM",
            "CausalImpact",
            "MeridianGeoX",
            "FectGsynth",
            "DiffDiffSDID_placebo",
            "DiffDiffSDID_bootstrap",
        }
        methods = runner._parse_csv(runner._parser().parse_args([]).methods)
        self.assertEqual(
            [m for m in methods if m not in external],
            [
                "SC",
                "ASC",
                "SDID",
                "SDID_noTW",
                "GSDID",
                "GSDID_noTW",
                "CV_rolling",
                "CV_fission",
            ],
        )
