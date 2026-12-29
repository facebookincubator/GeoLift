# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import itertools
import unittest
from unittest.mock import patch

import numpy as np

from .. import generator as gen
from ..generator import GeneratorConfig


class GeneratorTest(unittest.TestCase):
    def test_frame_structure(self) -> None:
        cfg = GeneratorConfig()
        p = gen.generate(
            cfg,
            scenario="S1",
            n_treated=5,
            n_control=20,
            effect=0.10,
            family="counts",
            seed=1,
        )
        self.assertEqual(len(p.df), 25 * (cfg.n_pre + cfg.n_post))
        self.assertEqual(int(p.df.loc[p.df["treat"] == 1, "unit"].nunique()), 5)
        self.assertEqual(len(p.post_periods), cfg.n_post)
        self.assertEqual(p.scale, "relative")
        self.assertAlmostEqual(p.true_tau, 0.10, places=6)
        self.assertGreater(p.true_cf_mean, 0.0)

    def test_heterogeneous_lift_uses_pooled_counterfactual(self) -> None:
        # A 20% lift on 900 and no lift on 100 gives 180 / 1000 across the arm.
        cfg = GeneratorConfig()
        means = np.repeat([[100.0], [900.0], [500.0]], cfg.n_pre + cfg.n_post, axis=1)
        with (
            patch.object(gen, "_select_treated", return_value=np.array([0, 1])),
            patch.object(gen, "_mean_matrix", return_value=means),
            patch.object(gen, "_per_unit_tau", return_value=np.array([0.0, 0.2])),
        ):
            for family, expected in (
                ("counts", 0.18),
                ("revenue", 0.18),
                ("gaussian", 90.0),
            ):
                panel = gen.generate(
                    cfg,
                    scenario="S5",
                    n_treated=2,
                    n_control=1,
                    effect=0.10,
                    family=family,
                    seed=1,
                )
                self.assertAlmostEqual(panel.true_tau, expected, msg=family)

    def test_homogeneous_lift_is_exactly_effect(self) -> None:
        # Equal lifts give exactly `effect`, not a rounded pooled ratio.
        for n_treated, effect, seed in itertools.product(
            (5, 25), (0.05, 0.10, 0.15, -0.05, -0.10, -0.15), range(10)
        ):
            p = gen.generate(
                GeneratorConfig(),
                scenario="S1",
                n_treated=n_treated,
                n_control=10,
                effect=effect,
                family="counts",
                seed=seed,
            )
            self.assertEqual(p.true_tau, effect, msg=(n_treated, effect, seed))

    def test_a_drop_mirrors_its_lift(self) -> None:
        # Same seed: same markets and counterfactual, the effect's sign flipped. Under
        # S5 the larger markets get the larger drops, as they get the larger lifts.
        for scenario in ("S1", "S5"):
            lift, drop = (
                gen.generate(
                    GeneratorConfig(),
                    scenario=scenario,
                    n_treated=25,
                    n_control=50,
                    effect=effect,
                    family="counts",
                    seed=3,
                )
                for effect in (0.10, -0.10)
            )
            self.assertEqual(drop.true_cf_mean, lift.true_cf_mean, msg=scenario)
            self.assertAlmostEqual(drop.true_tau, -lift.true_tau, msg=scenario)
            treated = sorted(lift.df[lift.df.treat == 1].unit.unique())
            self.assertEqual(treated, sorted(drop.df[drop.df.treat == 1].unit.unique()))

    def test_gaussian_reports_level_scale(self) -> None:
        p = gen.generate(
            GeneratorConfig(),
            scenario="S1",
            n_treated=5,
            n_control=20,
            effect=0.10,
            family="gaussian",
            seed=2,
        )
        self.assertEqual(p.scale, "level")
        self.assertGreater(p.true_tau, 0.0)  # level ATT, not the fraction

    def test_ar1_factor_stationary_variance(self) -> None:
        f = gen._ar1_factors(np.random.default_rng(0), 2, 20000, 0.9)
        self.assertAlmostEqual(float(f.var(axis=1).mean()), 1.0, delta=0.15)

    def test_weekly_season_amplitude_and_period(self) -> None:
        s = gen._weekly_season(np.random.default_rng(0), 21, 0.12)
        self.assertAlmostEqual(float(np.max(np.abs(s))), 0.12, places=6)
        np.testing.assert_allclose(s[:7], s[7:14])

    def test_log_sizes_p90_p10_ratio(self) -> None:
        sizes = np.exp(
            gen._log_sizes(np.random.default_rng(0), GeneratorConfig(), 200000)
        )
        ratio = float(np.percentile(sizes, 90) / np.percentile(sizes, 10))
        self.assertTrue(6.5 < ratio < 9.5, f"P90/P10 ratio {ratio} not ~8x")

    def test_counts_family_moments(self) -> None:
        mu = np.full((1, 300000), 100.0)
        y = gen._draw_family(np.random.default_rng(0), mu, "counts", GeneratorConfig())
        self.assertAlmostEqual(float(y.mean()), 100.0, delta=1.5)
        self.assertAlmostEqual(float(y.var()), 100.0 + 100.0**2 / 4.0, delta=300.0)

    def test_tweedie_mean_and_zeros(self) -> None:
        mu = np.full((1, 300000), 1.0)
        y = gen._draw_tweedie(np.random.default_rng(0), mu, 1.5, 1.0)
        self.assertAlmostEqual(float(y.mean()), 1.0, delta=0.05)
        self.assertGreater(float((y == 0.0).mean()), 0.05)

    def test_gaussian_family_moments(self) -> None:
        mu = np.full((1, 200000), 50.0)
        y = gen._draw_family(
            np.random.default_rng(0), mu, "gaussian", GeneratorConfig()
        )
        self.assertAlmostEqual(float(y.mean()), 50.0, delta=0.5)
        self.assertAlmostEqual(float(y.std()), 0.5 * 50.0, delta=1.0)

    def test_per_unit_tau_mean_equals_effect(self) -> None:
        tau = gen._per_unit_tau(
            np.random.default_rng(0),
            10,
            0.10,
            0.5,
            1.0,
            np.random.default_rng(1).standard_normal(10),
        )
        self.assertAlmostEqual(float(tau.mean()), 0.10, places=6)
        self.assertGreater(float(tau.std()), 0.0)

    def test_per_unit_tau_homogeneous_when_no_het(self) -> None:
        tau = gen._per_unit_tau(
            np.random.default_rng(0), 10, 0.10, 0.0, 0.0, np.zeros(10)
        )
        np.testing.assert_allclose(tau, 0.10)

    def test_scenario_overrides_applied(self) -> None:
        # S3 is the compound robustness scenario.
        s3 = gen.apply_scenario(GeneratorConfig(), "S3")
        self.assertEqual(s3.n_pre, 30)
        self.assertTrue(s3.outliers_enabled)
        self.assertEqual(s3.size_log_sd, 1.3)
        self.assertEqual(s3.treated_selection, "edge_of_hull")
        s2 = gen.apply_scenario(GeneratorConfig(), "S2")
        self.assertEqual(s2.serial_phi, (0.6, 0.25, 0.1))
        self.assertEqual(s2.factor_strength, 0.30)
