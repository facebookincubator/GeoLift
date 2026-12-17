# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import unittest
from types import SimpleNamespace
from unittest import mock

import pandas as pd

from .. import generators


class GeneratorRegistryTest(unittest.TestCase):
    def test_factor_variant_freezes_fit_and_exposes_selection_evidence(self) -> None:
        expected = pd.DataFrame({"conversions": [2.0]})
        model = SimpleNamespace(
            selected_factor_count=2,
            selected_ridge_penalty=1.0,
            validation_mse=0.01,
            spectral_radius=0.9,
            residual_block_days=7,
            candidate_scores=tuple(range(25)),
            sample=mock.Mock(return_value=expected),
        )
        design_data = pd.DataFrame({"conversions": [1.0]})
        with mock.patch.object(
            generators, "fit_google_factor_generator", return_value=model
        ) as fit:
            generator = generators.build_panel_generator(design_data, "factor")

        self.assertIs(generator.sample(seed=9), expected)
        fit.assert_called_once_with(design_data)
        model.sample.assert_called_once_with(seed=9)
        self.assertEqual(
            generator.evidence(),
            {
                "selected_factor_count": 2,
                "selected_ridge_penalty": 1.0,
                "validation_mse": 0.01,
                "spectral_radius": 0.9,
                "residual_block_days": 7,
                "candidate_count": 25,
            },
        )

    def test_empirical_variants_share_resampler_with_frozen_blocks(self) -> None:
        design_data = pd.DataFrame({"conversions": [1.0]})
        expected = pd.DataFrame({"conversions": [2.0]})
        with mock.patch.object(
            generators, "resample_google_panel", return_value=expected
        ) as resample:
            primary = generators.build_panel_generator(design_data, "empirical_14")
            shorter = generators.build_panel_generator(design_data, "empirical_7")
            self.assertIs(primary.sample(seed=4), expected)
            self.assertIs(shorter.sample(seed=5), expected)

        self.assertEqual(primary.evidence(), {"block_days": 14})
        self.assertEqual(shorter.evidence(), {"block_days": 7})
        self.assertEqual(resample.call_args_list[0].kwargs["config"].block_days, 14)
        self.assertEqual(resample.call_args_list[1].kwargs["config"].block_days, 7)

    def test_selected_empirical_variant_freezes_fidelity_choice(self) -> None:
        design_data = pd.DataFrame({"conversions": [1.0]})
        with mock.patch.object(
            generators,
            "_select_empirical_block_days",
            return_value=(35, {"passing_block_days": [35, 42]}),
        ):
            generator = generators.build_panel_generator(
                design_data, "empirical_selected"
            )

        self.assertEqual(
            generator.evidence(),
            {"block_days": 35, "passing_block_days": [35, 42]},
        )

    def test_empirical_selection_minimizes_loss_among_passing_candidates(self) -> None:
        source = generators.FidelitySignature(1.0, 1.0, 0.0, 0.9, 0.7, 0.4, 0.1, 0.6)
        candidate_14 = generators.FidelitySignature(
            14.0, 1.0, 0.0, 0.9, 0.7, 0.4, 0.1, 0.6
        )
        candidate_21 = generators.FidelitySignature(
            21.0, 1.0, 0.0, 0.9, 0.7, 0.4, 0.1, 0.6
        )
        with (
            mock.patch.object(generators, "_BLOCK_CANDIDATES", (14, 21)),
            mock.patch.object(generators, "_SELECTION_REPS", 2),
            mock.patch.object(
                generators,
                "fidelity_signature",
                side_effect=[
                    source,
                    candidate_14,
                    candidate_14,
                    candidate_21,
                    candidate_21,
                ],
            ),
            mock.patch.object(generators, "resample_google_panel"),
            mock.patch.object(
                generators,
                "fidelity_loss",
                side_effect=lambda _source, candidate: candidate.geo_mean,
            ),
            mock.patch.object(
                generators,
                "fidelity_gate_failures",
                side_effect=lambda _source, candidate: (
                    [] if candidate.geo_mean == 21.0 else ["acf_7"]
                ),
            ),
        ):
            selected, evidence = generators._select_empirical_block_days(pd.DataFrame())

        self.assertEqual(selected, 21)
        self.assertEqual(evidence["passing_block_days"], [21])
        self.assertEqual(evidence["fidelity_losses"], {14: 14.0, 21: 21.0})

    def test_unknown_generator_is_rejected(self) -> None:
        with self.assertRaisesRegex(ValueError, "unknown generator"):
            generators.build_panel_generator(pd.DataFrame(), "unknown")
