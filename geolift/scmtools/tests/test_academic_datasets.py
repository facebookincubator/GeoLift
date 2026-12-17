# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""End-to-end smoke tests on the academic datasets bundled with SCMTools.

Scenarios:
- Single treated unit (Abadie et al. 2010): SC, SC+covariates, SDID, DID on
  `abadie_et_al_2010.csv`
- Multiple treated units: Mean2, DID, SDID on `cheng_hoekstra_2013.csv` and
  `carey_et_al_2020.csv`

Each scenario runs the model at its default constructor flags with a few
overrides (`remove_outliers=False` for SC on Abadie et al. (2010);
`backdating_test_split=0.35` for the multi-treated panels). Per scenario the
test asserts:

1. `.fit()` returns without raising.
2. `collate_results()` returns the expected row / column structure.
3. The "Average Effect" Estimate lands within ~15% of a recorded baseline
   (ballpark: survives solver-tolerance drift but catches sign flips and
   order-of-magnitude regressions).
4. The Estimate sign matches the documented academic finding, where the effect
   is statistically non-null (the Cheng and Hoekstra (2013) DID
   scenario, p~0.37, is sign-agnostic).
5. (Two scenarios only) The inference engines run end-to-end on the
   real panel and return finite, ATT-bracketing CIs: placebo / permutation /
   jackknife on single-treated SC (`AbadieEtAl2010Test.test_sc_no_covariates`), and
   the Algorithm 3 jackknife on multi-treated SDID (`ChengHoekstra2013Test.test_sdid`).
   These are smoke checks (no cross-method numeric agreement; the methods
   legitimately differ; the unit suites verify each formula). Bootstrap and
   dynamic permutation inversion are intentionally skipped here for cost.

Refresh the expected values after an intended estimator change.

Runtime: ~1 min. Run with `SCMTOOLS_MAX_WORKERS=1` to keep inference in-process
rather than spawning a per-test multiprocessing pool. Set
`SCMTOOLS_SKIP_ACADEMIC=1` to skip the whole module for fast iteration."""

import os
import unittest
from pathlib import Path
from typing import Any
from unittest import TestCase

import numpy as np
import pandas as pd

from ..configs import StaggeredCells, StaggeredStudyConfig
from ..inference.jackknife import JackknifeInference
from ..inference.permutation import PermutationInference
from ..inference.placebo import PlaceboInference
from ..methods.did_model import DIDModel
from ..methods.mean2_model import Mean2Model
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..methods.staggered_sdid_model import StaggeredSDIDModel


_DATA_DIR: Path = Path(__file__).resolve().parent.parent / "datasets" / "data"
# Datasets without verified redistribution terms are not released; their tests skip.
_INTERNAL_DATA_DIR: Path = (
    Path(__file__).resolve().parent.parent / "internal" / "datasets" / "data"
)
_NO_INTERNAL_DATA = "dataset not distributed with the public package"
_BALLPARK_REL_TOL: float = 0.15  # ±15% drift permitted on the ATT estimate

_SKIP_REASON = (
    "SCMTOOLS_SKIP_ACADEMIC=1; skipping academic smoke tests for fast iteration"
)
_SKIP_ACADEMIC = os.environ.get("SCMTOOLS_SKIP_ACADEMIC") == "1"


def _assert_ballpark(
    test: TestCase, actual: float, expected: float, label: str
) -> None:
    """Assert `actual` is within `_BALLPARK_REL_TOL` of `expected` by magnitude,
    with a small absolute floor so values near zero don't trip on relative
    tolerance alone."""
    delta = max(abs(expected) * _BALLPARK_REL_TOL, 1e-3)
    test.assertAlmostEqual(
        actual,
        expected,
        delta=delta,
        msg=f"{label}: expected {expected} ± {delta:.4g}, got {actual}",
    )


def _by_effect(df: pd.DataFrame) -> pd.DataFrame:
    """`collate_results()` returns a DataFrame with `RangeIndex` and a column
    `Effect` carrying the row labels ('Average Effect' / 'Relative Effect').
    Re-index by `Effect` for ergonomic `.loc[row, col]` access in tests."""
    return df.set_index("Effect")


def _assert_collate_shape(test: TestCase, df: pd.DataFrame) -> None:
    """Returned DataFrame must have an 'Effect' column carrying both effect
    labels and at least the Estimate + p-value columns."""
    test.assertIn("Effect", df.columns)
    test.assertIn("Estimate", df.columns)
    test.assertIn("p-value", df.columns)
    effects = set(df["Effect"])
    test.assertIn("Average Effect", effects)
    test.assertIn("Relative Effect", effects)


def _assert_ci_smoke(
    test: TestCase, result: dict, expected_att: float, label: str
) -> None:
    """End-to-end smoke check on a `compute_bounds` result: the engine ran on a
    real academic panel and returned a finite interval bracketing a sane point
    estimate.

    This guards ONLY against real-data-only failures the unit suites can't
    surface on their tiny synthetic panels: errors, non-finite / `None`
    bounds, degenerate zero-width or implausibly exploded intervals. It does
    NOT assert numeric agreement across methods: the CI methods legitimately
    differ (different reference distributions), and `test_placebo` /
    `test_permutation` / `test_jackknife` already check each method's formula.

    Callers must pick symmetric / closed-form methods (clt, placebo inversion)
    so `value` is always bracketed: the empirical `quantile` shifts `att` by
    donor percentiles and need not contain it."""
    value = result["value"]
    lower = result["lower_ci"]
    upper = result["upper_ci"]
    # Check the point estimate is finite FIRST: a NaN/inf `value` would make the
    # `assertLessEqual` ordering checks below both fail (NaN comparisons are
    # always False) and misreport as a bound-ordering violation rather than the
    # real cause.
    test.assertTrue(
        np.isfinite(value), f"{label}: non-finite point estimate (value={value})"
    )
    _assert_ballpark(test, value, expected_att, f"{label} value")
    test.assertIsNotNone(lower, f"{label}: lower_ci is None")
    test.assertIsNotNone(upper, f"{label}: upper_ci is None")
    test.assertTrue(
        np.isfinite(lower) and np.isfinite(upper),
        f"{label}: non-finite CI [{lower}, {upper}]",
    )
    test.assertLessEqual(lower, value, f"{label}: lower_ci above value")
    test.assertLessEqual(value, upper, f"{label}: value above upper_ci")
    half_width = (upper - lower) / 2.0
    test.assertGreater(half_width, 0.0, f"{label}: degenerate zero-width CI")
    test.assertLess(
        half_width,
        10.0 * (abs(value) + 1.0),
        f"{label}: implausibly wide CI (half_width={half_width}, value={value})",
    )


@unittest.skipIf(_SKIP_ACADEMIC, _SKIP_REASON)
class AbadieEtAl2010Test(TestCase):
    """Abadie, Diamond and Hainmueller (2010): single-treated, CA vs 38
    donor states. Documented finding: a negative ATT on `cigsale`."""

    def setUp(self) -> None:
        df = pd.read_csv(_DATA_DIR / "abadie_et_al_2010.csv")
        df["statename"] = df["statename"].astype(str)
        df["year"] = pd.to_datetime(df["year"].astype(str), format="%Y")
        df["treatment"] = df["california"].apply(lambda x: "treated" if x else "donor")
        self.df_treated = df.loc[df["treatment"] == "treated", :]
        self.df_donor = df.loc[df["treatment"] == "donor", :]
        self.treatment_ds = pd.to_datetime("1989", format="%Y")

    def _fit_kwargs(self, covariates: list[str] | None = None) -> dict[str, Any]:
        return {
            "df_treated": self.df_treated,
            "df_donor": self.df_donor,
            "outcome_var": "cigsale",
            "covariates": covariates or [],
            "date_var": "year",
            "treatment_ds": self.treatment_ds,
            "unit_id_var": "statename",
        }

    def test_sc_no_covariates(self) -> None:
        model = SCModel(decimals=2, remove_outliers=False, confidence_level=0.8)
        model.fit(**self._fit_kwargs())
        results = model.collate_results(treated_label="California")
        _assert_collate_shape(self, results)
        att = _by_effect(results).loc["Average Effect", "Estimate"]
        self.assertLess(att, 0, "SC no-cov ATT should be negative")
        _assert_ballpark(self, att, -11.11, "SC no-cov ATT")

        # --- CI engine smoke checks (reuse the fitted single-treated SC model).
        # Real-data execution of all three single-treated engines; finite,
        # ATT-bracketing intervals only (symmetric / closed-form methods so
        # `value` is always bracketed). Cross-method numeric agreement is NOT
        # asserted: see `_assert_ci_smoke`. Bootstrap is single-treated-invalid
        # (covered by `test_bootstrap`); dynamic permutation inversion is too
        # expensive for the academic panel (covered by `test_permutation`).
        _assert_ci_smoke(
            self,
            PlaceboInference().compute_bounds(model),
            -11.11,
            "SC placebo inversion",
        )
        _assert_ci_smoke(
            self,
            PermutationInference().compute_bounds(model, method="clt"),
            -11.11,
            "SC permutation clt",
        )
        _assert_ci_smoke(
            self, JackknifeInference().compute_bounds(model), -11.11, "SC jackknife"
        )

    def test_sc_with_covariates(self) -> None:
        model = SCModel(decimals=2, remove_outliers=False, confidence_level=0.8)
        model.fit(**self._fit_kwargs(covariates=["retprice"]))
        results = model.collate_results(treated_label="California")
        _assert_collate_shape(self, results)
        att = _by_effect(results).loc["Average Effect", "Estimate"]
        self.assertLess(att, 0, "SC w/cov ATT should be negative")
        _assert_ballpark(self, att, -26.21, "SC w/cov ATT")

    def test_sdid(self) -> None:
        model = SDIDModel(decimals=2, confidence_level=0.8)
        model.fit(**self._fit_kwargs())
        results = model.collate_results(treated_label="California")
        _assert_collate_shape(self, results)
        att = _by_effect(results).loc["Average Effect", "Estimate"]
        self.assertLess(att, 0, "SDID ATT should be negative")
        _assert_ballpark(self, att, -15.27, "SDID ATT")

    def test_did(self) -> None:
        model = DIDModel(decimals=2, confidence_level=0.8)
        model.fit(**self._fit_kwargs())
        results = model.collate_results(treated_label="California")
        _assert_collate_shape(self, results)
        att = _by_effect(results).loc["Average Effect", "Estimate"]
        self.assertLess(att, 0, "DID ATT should be negative")
        _assert_ballpark(self, att, -27.35, "DID ATT")


@unittest.skipIf(_SKIP_ACADEMIC, _SKIP_REASON)
@unittest.skipUnless(_INTERNAL_DATA_DIR.is_dir(), _NO_INTERNAL_DATA)
class CareyEtAl2020Test(TestCase):
    """Carey et al. (2020), 2014 cohort (`carey_et_al_2020.csv`,
    multi-treated). Documented finding: positive ATT; `dins` rose ~7-9
    percentage points."""

    def setUp(self) -> None:
        df = pd.read_csv(_INTERNAL_DATA_DIR / "carey_et_al_2020.csv")
        df = df[(df["yexp2"] == 2014) | (df["yexp2"].isna())]
        df = df.assign(
            treatment=lambda x: np.where(x["yexp2"] == 2014, "treated", "donor")
        )
        df["stfips"] = df["stfips"].astype(str)
        df["year"] = pd.to_datetime(df["year"].astype(str), format="%Y")
        self.df_treated = df.loc[df["treatment"] == "treated", :]
        self.df_donor = df.loc[df["treatment"] == "donor", :]
        self.treatment_ds = pd.to_datetime("2014", format="%Y")

    def _fit_kwargs(self) -> dict[str, Any]:
        return {
            "df_treated": self.df_treated,
            "df_donor": self.df_donor,
            "outcome_var": "dins",
            "covariates": [],
            "date_var": "year",
            "treatment_ds": self.treatment_ds,
            "unit_id_var": "stfips",
        }

    def test_mean2(self) -> None:
        model = Mean2Model(decimals=4, confidence_level=0.8, backdating_test_split=0.35)
        model.fit(**self._fit_kwargs())
        results = model.collate_results(treated_label="carey_et_al_2020_cohort2014")
        _assert_collate_shape(self, results)
        att = _by_effect(results).loc["Average Effect", "Estimate"]
        self.assertGreater(att, 0, "Mean2 ATT should be positive")
        _assert_ballpark(self, att, 0.0863, "Mean2 ATT")

    def test_did(self) -> None:
        model = DIDModel(decimals=4, confidence_level=0.8, backdating_test_split=0.35)
        model.fit(**self._fit_kwargs())
        results = model.collate_results(treated_label="carey_et_al_2020_cohort2014")
        _assert_collate_shape(self, results)
        att = _by_effect(results).loc["Average Effect", "Estimate"]
        self.assertGreater(att, 0, "DID ATT should be positive")
        _assert_ballpark(self, att, 0.0749, "DID ATT")

    def test_sdid(self) -> None:
        # `placebo_iterations=10` (vs default 100) keeps multi-treated SDID
        # placebo + jackknife inside the test timeout. The test
        # asserts only on the main-fit ATT: the placebo distribution isn't
        # used for any assertion.
        model = SDIDModel(
            decimals=4,
            confidence_level=0.8,
            backdating_test_split=0.35,
            placebo_iterations=10,
        )
        model.fit(**self._fit_kwargs())
        results = model.collate_results(treated_label="carey_et_al_2020_cohort2014")
        _assert_collate_shape(self, results)
        att = _by_effect(results).loc["Average Effect", "Estimate"]
        self.assertGreater(att, 0, "SDID ATT should be positive")
        _assert_ballpark(self, att, 0.0732, "SDID ATT")


@unittest.skipIf(_SKIP_ACADEMIC, _SKIP_REASON)
@unittest.skipUnless(_INTERNAL_DATA_DIR.is_dir(), _NO_INTERNAL_DATA)
class ChengHoekstra2013Test(TestCase):
    """Cheng and Hoekstra (2013), 2006 cohort (`cheng_hoekstra_2013.csv`,
    multi-treated). Mean2 + SDID show positive ATT; the DID effect is
    statistically null (p~0.37), so the DID test is sign-agnostic and only
    checks ballpark."""

    def setUp(self) -> None:
        df = pd.read_csv(_INTERNAL_DATA_DIR / "cheng_hoekstra_2013.csv")
        df = df[(df["treatment_date"] == 2006) | (df["treatment_date"].isna())]
        df = df.assign(
            treatment=lambda x: np.where(
                x["treatment_date"] == 2006, "treated", "donor"
            )
        )
        df["state"] = df["state"].astype(str)
        df["year"] = pd.to_datetime(df["year"].astype(str), format="%Y")
        self.df_treated = df.loc[df["treatment"] == "treated", :]
        self.df_donor = df.loc[df["treatment"] == "donor", :]
        self.treatment_ds = pd.to_datetime("2006", format="%Y")

    def _fit_kwargs(self) -> dict[str, Any]:
        return {
            "df_treated": self.df_treated,
            "df_donor": self.df_donor,
            "outcome_var": "l_homicide",
            "covariates": [],
            "date_var": "year",
            "treatment_ds": self.treatment_ds,
            "unit_id_var": "state",
        }

    def test_mean2(self) -> None:
        model = Mean2Model(decimals=4, confidence_level=0.8, backdating_test_split=0.35)
        model.fit(**self._fit_kwargs())
        results = model.collate_results(treated_label="cheng_hoekstra_2013_cohort2006")
        _assert_collate_shape(self, results)
        att = _by_effect(results).loc["Average Effect", "Estimate"]
        self.assertGreater(att, 0, "Mean2 ATT should be positive")
        _assert_ballpark(self, att, 0.2695, "Mean2 ATT")

    def test_did(self) -> None:
        # This DID is the one scenario where the ATT is statistically null
        # (p~0.37): assert ballpark + structure only.
        model = DIDModel(decimals=4, confidence_level=0.8, backdating_test_split=0.35)
        model.fit(**self._fit_kwargs())
        results = model.collate_results(treated_label="cheng_hoekstra_2013_cohort2006")
        _assert_collate_shape(self, results)
        att = _by_effect(results).loc["Average Effect", "Estimate"]
        _assert_ballpark(self, att, 0.0894, "DID ATT")

    def test_sdid(self) -> None:
        # `placebo_iterations=10` (vs default 100) keeps multi-treated SDID
        # placebo + jackknife inside the test timeout. The test
        # asserts only on the main-fit ATT: the placebo distribution isn't
        # used for any assertion.
        model = SDIDModel(
            decimals=4,
            confidence_level=0.8,
            backdating_test_split=0.35,
            placebo_iterations=10,
        )
        model.fit(**self._fit_kwargs())
        results = model.collate_results(treated_label="cheng_hoekstra_2013_cohort2006")
        _assert_collate_shape(self, results)
        att = _by_effect(results).loc["Average Effect", "Estimate"]
        self.assertGreater(att, 0, "SDID ATT should be positive")
        _assert_ballpark(self, att, 0.1048, "SDID ATT")

        # --- CI engine smoke check (reuse the fitted multi-treated SDID model).
        # Exercises the Algorithm 3 jackknife (frozen-weight LOO over all units)
        # on a real multi-treated panel: cheap (no weight re-optimization).
        # Placebo-on-SDID and the bootstrap are skipped here for cost (full
        # SDID refits); both are covered in the unit suites.
        _assert_ci_smoke(
            self, JackknifeInference().compute_bounds(model), 0.1048, "SDID jackknife"
        )


@unittest.skipIf(_SKIP_ACADEMIC, _SKIP_REASON)
@unittest.skipUnless(_INTERNAL_DATA_DIR.is_dir(), _NO_INTERNAL_DATA)
class StaggeredAcademicTest(TestCase):
    """Full-panel staggered API smoke checks for bundled examples."""

    def _fit(
        self,
        *,
        filename: str,
        outcome_var: str,
        unit_id_var: str,
        treatment_year_var: str | None = None,
        treatment_indicator_var: str | None = None,
    ) -> tuple[StaggeredStudyConfig, StaggeredSDIDModel]:
        panel = pd.read_csv(_INTERNAL_DATA_DIR / filename)
        panel[unit_id_var] = panel[unit_id_var].astype(str)
        panel["year"] = pd.to_datetime(panel["year"].astype(str), format="%Y")
        if treatment_indicator_var is not None:
            adoption_dates = (
                panel.loc[panel[treatment_indicator_var] == 1]
                .groupby(unit_id_var)["year"]
                .min()
            )
            panel["first_treat"] = panel[unit_id_var].map(adoption_dates)
        else:
            if treatment_year_var is None:
                raise ValueError(
                    "Supply `treatment_year_var` or `treatment_indicator_var`."
                )
            panel["first_treat"] = panel[treatment_year_var].map(
                lambda year: (
                    pd.NaT
                    if pd.isna(year)
                    else pd.Timestamp(year=int(year), month=1, day=1)
                )
            )
        study = StaggeredStudyConfig(
            panel=panel,
            outcome_var=outcome_var,
            unit_id_var=unit_id_var,
            date_var="year",
            treatment_ds_var="first_treat",
        )
        model = StaggeredSDIDModel(
            inference=[],
            cv_for_regularization=False,
            verbose=False,
        ).fit(
            study=study,
            cells=StaggeredCells.common_pool(study=study),
        )
        return study, model

    def test_cheng_hoekstra_2013_full_staggered_panel(self) -> None:
        study, model = self._fit(
            filename="cheng_hoekstra_2013.csv",
            outcome_var="l_homicide",
            unit_id_var="state",
            treatment_year_var="treatment_date",
        )
        self.assertEqual(len(study.control_units), 29)
        self.assertEqual(sorted(model.cell_effects["n_treated"]), [1, 2, 3, 4, 11])
        self.assertAlmostEqual(float(model.cell_effects["weight"].sum()), 1.0)
        self.assertTrue(np.isfinite(model.result().att))
        self.assertFalse(model.event_study.empty)

    def test_carey_et_al_2020_full_staggered_panel(self) -> None:
        study, model = self._fit(
            filename="carey_et_al_2020.csv",
            outcome_var="dins",
            unit_id_var="stfips",
            treatment_year_var="yexp2",
        )
        self.assertEqual(len(study.control_units), 16)
        self.assertEqual(sorted(model.cell_effects["n_treated"]), [1, 2, 2, 3, 22])
        self.assertAlmostEqual(float(model.cell_effects["weight"].sum()), 1.0)
        self.assertTrue(np.isfinite(model.result().att))
        self.assertFalse(model.event_study.empty)

    def test_bhalotra_et_al_2023_full_staggered_panel(self) -> None:
        study, model = self._fit(
            filename="bhalotra_et_al_2023.csv",
            outcome_var="womparl",
            unit_id_var="country",
            treatment_indicator_var="quota",
        )
        self.assertEqual(len(study.control_units), 110)
        self.assertEqual(
            sorted(model.cell_effects["n_treated"]),
            [1, 1, 1, 1, 1, 2, 2],
        )
        self.assertAlmostEqual(float(model.cell_effects["weight"].sum()), 1.0)
        self.assertAlmostEqual(model.result().att, 8.0381, delta=0.02)
        self.assertFalse(model.event_study.empty)
