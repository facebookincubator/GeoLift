# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Unit tests for the heterogeneous per-unit effect helpers in ``dgps``."""

from __future__ import annotations

import unittest
from importlib.util import find_spec

if any(find_spec(name) is None for name in ("diff_diff",)):
    raise unittest.SkipTest("needs the geolift[benchmarks] extra (diff_diff)")

import numpy as np
import pandas as pd

from ..dgps import (
    apply_heterogeneous_effect,
    make_effect_vector,
    make_geo_calibrated,
    Panel,
)


def _toy_panel(n_treated: int, n_donor: int, n_pre: int, n_post: int) -> Panel:
    """Minimal multi-treated panel (no effect) for exercising the injector.

    Units ``0..n_treated-1`` are treated; the rest are donors. Outcome is a
    deterministic ``unit*100 + period`` so we can assert exactly what changed.
    """
    n_units = n_treated + n_donor
    n_per = n_pre + n_post
    rows = []
    for u in range(n_units):
        treated_unit = u < n_treated
        for t in range(n_per):
            rows.append(
                {
                    "unit": u,
                    "period": t,
                    "outcome": float(u * 100 + t),
                    "treat": int(treated_unit),
                    "treated": int(treated_unit and t >= n_pre),
                }
            )
    df = pd.DataFrame(rows)
    df["date"] = pd.Timestamp("2018-01-01") + pd.to_timedelta(df["period"], unit="D")
    treatment_ds = pd.Timestamp("2018-01-01") + pd.Timedelta(days=n_pre)
    assert isinstance(treatment_ds, pd.Timestamp)  # narrow NaTType | Timestamp
    return Panel(
        family="SDID",
        df=df,
        true_att=0.0,
        outcome_var="outcome",
        unit_id_var="unit",
        date_var="date",
        treatment_var="treat",
        treatment_ds=treatment_ds,
        dd_time="period",
        post_periods=list(range(n_pre, n_per)),
    )


class MakeEffectVectorTest(unittest.TestCase):
    def test_additive_is_demeaned_to_mu(self) -> None:
        rng = np.random.default_rng(0)
        v = make_effect_vector(rng, n_treated=12, mu=2.0, het_sd=1.0)
        # Equal-weight ATT is exactly mu; dispersion is present.
        self.assertAlmostEqual(float(np.mean(v)), 2.0, places=12)
        self.assertGreater(float(np.std(v)), 0.0)

    def test_additive_dispersion_matches_het_sd(self) -> None:
        rng = np.random.default_rng(1)
        v = make_effect_vector(rng, n_treated=200, mu=0.0, het_sd=1.5)
        # delta is scaled to exactly het_sd (population SD over the vector).
        self.assertAlmostEqual(float(np.std(v)), 1.5, places=6)

    def test_multiplicative_mean_is_mu_dispersion_scales(self) -> None:
        rng = np.random.default_rng(2)
        v = make_effect_vector(
            rng, n_treated=200, mu=2.0, het_sd=0.5, effect_model="multiplicative"
        )
        self.assertAlmostEqual(float(np.mean(v)), 2.0, places=10)
        # sd(tau) = |mu| * sd(delta) = 2.0 * 0.5.
        self.assertAlmostEqual(float(np.std(v)), 1.0, places=6)

    def test_zero_het_sd_is_homogeneous(self) -> None:
        rng = np.random.default_rng(3)
        v = make_effect_vector(rng, n_treated=8, mu=1.3, het_sd=0.0)
        self.assertTrue(np.allclose(v, 1.3))

    def test_single_treated_unit_has_no_dispersion(self) -> None:
        rng = np.random.default_rng(4)
        v = make_effect_vector(rng, n_treated=1, mu=2.0, het_sd=5.0)
        self.assertEqual(v.shape, (1,))
        self.assertAlmostEqual(float(v[0]), 2.0, places=12)

    def test_size_correlation(self) -> None:
        rng = np.random.default_rng(5)
        sizes = np.arange(50, dtype=float)
        v = make_effect_vector(
            rng, n_treated=50, mu=0.0, het_sd=1.0, het_corr=1.0, sizes=sizes
        )
        # Fully size-driven -> effects strongly rank-correlated with size.
        corr = float(np.corrcoef(v, sizes)[0, 1])
        self.assertGreater(corr, 0.95)

    def test_invalid_args_raise(self) -> None:
        rng = np.random.default_rng(6)
        with self.assertRaises(ValueError):
            make_effect_vector(rng, n_treated=5, mu=1.0, het_sd=-1.0)
        with self.assertRaises(ValueError):
            make_effect_vector(rng, n_treated=5, mu=1.0, het_sd=1.0, het_corr=2.0)
        with self.assertRaises(ValueError):
            make_effect_vector(
                rng, n_treated=5, mu=1.0, het_sd=1.0, effect_model="bogus"
            )


class ApplyHeterogeneousEffectTest(unittest.TestCase):
    def test_adds_to_treated_post_only(self) -> None:
        panel = _toy_panel(n_treated=3, n_donor=4, n_pre=5, n_post=2)
        base = panel.df.set_index(["unit", "period"])["outcome"].to_dict()
        vec = np.array([10.0, 20.0, 30.0])
        out = apply_heterogeneous_effect(panel, vec)
        got = out.df.set_index(["unit", "period"])["outcome"].to_dict()
        for (u, t), y0 in base.items():
            expected = y0 + (vec[u] if (u < 3 and t >= 5) else 0.0)
            self.assertAlmostEqual(got[(u, t)], expected, places=10)

    def test_true_att_is_equal_weight_mean(self) -> None:
        panel = _toy_panel(n_treated=4, n_donor=3, n_pre=4, n_post=3)
        vec = np.array([1.0, 2.0, 3.0, 6.0])
        out = apply_heterogeneous_effect(panel, vec)
        self.assertAlmostEqual(out.true_att, 3.0, places=12)

    def test_donors_and_pre_unchanged(self) -> None:
        panel = _toy_panel(n_treated=2, n_donor=3, n_pre=4, n_post=2)
        out = apply_heterogeneous_effect(panel, np.array([5.0, 7.0]))
        merged = panel.df.merge(
            out.df, on=["unit", "period"], suffixes=("_base", "_new")
        )
        donor_or_pre = (merged["unit"] >= 2) | (merged["period"] < 4)
        sub = merged[donor_or_pre]
        self.assertTrue(np.allclose(sub["outcome_base"], sub["outcome_new"]))

    def test_length_mismatch_raises(self) -> None:
        panel = _toy_panel(n_treated=3, n_donor=2, n_pre=3, n_post=2)
        with self.assertRaises(ValueError):
            apply_heterogeneous_effect(panel, np.array([1.0, 2.0]))

    def test_original_panel_not_mutated(self) -> None:
        panel = _toy_panel(n_treated=2, n_donor=2, n_pre=3, n_post=2)
        before = panel.df["outcome"].to_numpy().copy()
        apply_heterogeneous_effect(panel, np.array([100.0, 200.0]))
        self.assertTrue(np.array_equal(panel.df["outcome"].to_numpy(), before))


class GeoCalibratedDgpTest(unittest.TestCase):
    def _panel(
        self,
        *,
        n_units: int = 400,
        n_pre: int = 30,
        n_post: int = 14,
        n_treated: int = 30,
        seed: int = 7,
        size_cv: float = 3.0,
    ) -> Panel:
        return make_geo_calibrated(
            0.0,
            n_units=n_units,
            n_pre=n_pre,
            n_post=n_post,
            n_treated=n_treated,
            seed=seed,
            size_cv=size_cv,
        )

    def test_panel_structure(self) -> None:
        p = self._panel()
        self.assertEqual(p.family, "GeoCalib")
        self.assertEqual(len(p.df), 400 * (30 + 14))
        self.assertEqual(p.post_periods, list(range(30, 44)))
        # exactly n_treated treated units.
        n_treated_units = p.df.loc[p.df["treat"] == 1, "unit"].nunique()
        self.assertEqual(n_treated_units, 30)

    def test_counts_are_nonnegative_integers(self) -> None:
        y = self._panel().df["outcome"].to_numpy()
        self.assertTrue((y >= 0).all())
        self.assertTrue(np.allclose(y, np.round(y)))

    def test_is_deterministic(self) -> None:
        a = self._panel(seed=11).df["outcome"].to_numpy()
        b = self._panel(seed=11).df["outcome"].to_numpy()
        self.assertTrue(np.array_equal(a, b))

    def test_cross_market_size_is_skewed(self) -> None:
        # Per-market mean level should carry the log-normal size dispersion (CV well
        # above a non-skewed panel's ~0.2).
        df = self._panel(size_cv=3.0).df
        market_mean = df.groupby("unit")["outcome"].mean().to_numpy()
        cv = float(market_mean.std() / market_mean.mean())
        self.assertGreater(cv, 1.0)

    def test_counts_are_overdispersed(self) -> None:
        # Within-market Fano factor (var/mean over time) should exceed 1 (Poisson).
        df = self._panel().df
        g = df.groupby("unit")["outcome"]
        fano = (g.var() / g.mean().replace(0.0, np.nan)).dropna()
        self.assertGreater(float(fano.mean()), 1.0)


if __name__ == "__main__":
    unittest.main()
