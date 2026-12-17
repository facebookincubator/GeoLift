# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import os
import tempfile
import unittest
from dataclasses import asdict, fields
from importlib.util import find_spec
from unittest import mock

if any(find_spec(name) is None for name in ("diff_diff", "meridian_geox")):
    raise unittest.SkipTest(
        "needs the geolift[benchmarks] extra (diff_diff, meridian_geox)"
    )

import pandas as pd

from ...canonical.contract import Estimate, PanelData
from .. import neutral, runner
from ..generators import build_panel_generator
from ..google_example import load_google_single_cell_example


class _Method:
    def __init__(self, name: str) -> None:
        self.name = name

    def fit(self, panel: PanelData) -> Estimate:
        return Estimate(tau_hat=panel.true_tau, lo=-1.0, hi=1.0)


class NeutralHoldoutTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.example = load_google_single_cell_example()

    def test_first_published_holdout_is_reproduced(self) -> None:
        """Replication 0 of `empirical_selected` draws the published first holdout."""
        generator = build_panel_generator(
            self.example.design_data, "empirical_selected"
        )
        treated, target, share = neutral.draw_neutral_holdout(
            generator.sample(seed=42), 42
        )

        self.assertEqual(len(treated), 25)
        self.assertEqual(target, 0.20253407706228527)
        self.assertEqual(share, 0.18558092492944026)
        self.assertEqual(
            neutral._holdout_hash(treated),
            "456ecd7a7271b7d5b6ee8c07877df9a575390899be570fca48f696b17f0f534e",
        )

    def test_task_fits_every_method_on_one_holdout_at_alpha_05(self) -> None:
        """Every effect reuses one holdout, and MeridianGeoX is built like any method."""
        generator = mock.Mock()
        generator.name = "factor"
        generator.sample.return_value = self.example.analysis_data
        task = runner.BenchmarkTask(
            generator, 0, 42, (0.0, 0.1), ("SC", "MeridianGeoX")
        )
        with mock.patch.object(
            neutral.adapters,
            "build_methods",
            return_value=[_Method("SC"), _Method("MeridianGeoX")],
        ) as build:
            fits = neutral.run_neutral_task(task)

        build.assert_called_once_with(("SC", "MeridianGeoX"), 0.05, None, seed=42)
        self.assertEqual(
            [(fit.effect, fit.method, fit.tau_hat) for fit in fits],
            [
                (0.0, "SC", 0.0),
                (0.0, "MeridianGeoX", 0.0),
                (0.1, "SC", 0.1),
                (0.1, "MeridianGeoX", 0.1),
            ],
        )
        holdouts = {
            (
                fit.target_share,
                fit.share,
                fit.assignment_hash,
                fit.n_treated,
                fit.n_control,
            )
            for fit in fits
        }
        treated, target, share = neutral.draw_neutral_holdout(
            self.example.analysis_data, 42
        )
        self.assertEqual(
            holdouts,
            {
                (
                    target,
                    share,
                    neutral._holdout_hash(treated),
                    len(treated),
                    114 - len(treated),
                )
            },
        )

    def test_neutral_run_writes_one_holdout_row_per_replication(self) -> None:
        """`--holdout neutral` writes the holdout columns and resumes from its raw.csv."""
        rows = [
            asdict(
                neutral.NeutralFit(
                    "factor",
                    0,
                    42,
                    effect,
                    "SC",
                    True,
                    None,
                    target_share=0.2,
                    share=0.19,
                    assignment_hash="hash",
                    n_treated=25,
                    n_control=89,
                    true_tau=effect,
                    tau_hat=effect,
                    lo=-1.0,
                    hi=1.0,
                )
            )
            for effect in (0.0, 0.1)
        ]
        with tempfile.TemporaryDirectory() as directory:
            args = runner._parser().parse_args(
                ["--holdout", "neutral", "--out-dir", directory]
            )
            runner._write_artifacts(args, pd.DataFrame(rows), ("factor",))
            designs = pd.read_csv(os.path.join(directory, "designs.csv"))
            prior = runner._read_prior_raw(
                os.path.join(directory, "raw.csv"), neutral.NeutralFit
            )

        self.assertEqual(list(designs.columns), neutral.HOLDOUT_COLUMNS)
        self.assertEqual(len(designs), 1)
        self.assertEqual(
            list(prior.columns), [field.name for field in fields(neutral.NeutralFit)]
        )
