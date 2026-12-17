# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import io
import warnings
from contextlib import redirect_stdout
from typing import Any, cast
from unittest import TestCase

import numpy as np
import pandas as pd

from ..configs import StudyConfig
from ..exceptions import _PACKAGE_TAG, SCMToolsWarning
from ..inference.config import Placebo
from ..methods.asc_model import ASCModel
from ..methods.did_model import DIDModel
from ..methods.gsdid_model import GSDIDModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..utils.constants import KEY_PREDICTED, KEY_UNIT_WEIGHTS
from ..utils.data_prep import (
    aggregate_df_by_time_period,
    check_donor_quality,
    complete_zero_grid,
    get_top_donors,
    prep_data_for_modeling,
    winsorize_data,
)

_QUIET: dict[str, Any] = {
    "do_backdating": False,
    "do_placebo_analysis": False,
    "print_weights": False,
    "verbose": False,
    "inference": [],
}


class TestPrepDataForScModeling(TestCase):
    """Verify prep_data_for_modeling() pivots treated and donor panel data
    into the wide-format matrices needed for synthetic control optimization,
    splits pre/post treatment periods, and computes normalization parameters."""

    def _make_panel(self) -> tuple:
        """Create a simple panel dataset for testing."""
        dates = pd.date_range("2024-01-01", periods=6, freq="D")
        treatment_ds = pd.Timestamp("2024-01-04")

        df_treated = pd.DataFrame(
            {
                "ds": np.tile(dates, 1),
                "unit_id": "treated",
                "outcome": [10.0, 12.0, 11.0, 15.0, 16.0, 14.0],
            }
        )
        df_donor = pd.DataFrame(
            {
                "ds": np.tile(dates, 2),
                "unit_id": np.repeat(["donor_A", "donor_B"], 6),
                "outcome": [9.0, 11.0, 10.0, 14.0, 15.0, 13.0]
                + [8.0, 10.0, 9.0, 12.0, 13.0, 11.0],
            }
        )
        return df_treated, df_donor, treatment_ds

    def test_output_shapes(self) -> None:
        """Output DataFrames should have the correct dimensions: one row per
        date, one column per unit (y + donors), and pre-treatment subset
        should only contain rows before the treatment date."""
        df_treated, df_donor, treatment_ds = self._make_panel()
        df_all, df_pre, norm_params, _ = prep_data_for_modeling(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="outcome",
            covariates=[],
            date_var="ds",
            treatment_ds=treatment_ds,
            unit_id_var="unit_id",
        )
        # df_all should have 6 dates (rows), 3 columns (y, x_donor_A, x_donor_B)
        self.assertEqual(df_all.shape[0], 6)
        self.assertEqual(df_all.shape[1], 3)
        # df_pre should have 3 pre-treatment dates
        self.assertEqual(df_pre.shape[0], 3)
        # norm_params should have 2 rows (mean, std) and same columns as df_all
        self.assertEqual(norm_params.shape[0], 2)
        self.assertEqual(list(norm_params.index), ["mean", "std"])

    def test_columns_named_correctly(self) -> None:
        """The treated unit column should be named 'y' and all donor columns
        should be prefixed with 'x_'."""
        df_treated, df_donor, treatment_ds = self._make_panel()
        df_all, _, _, _ = prep_data_for_modeling(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="outcome",
            covariates=[],
            date_var="ds",
            treatment_ds=treatment_ds,
            unit_id_var="unit_id",
        )
        # Single treated unit should be "y", donors prefixed with "x_"
        self.assertIn("y", df_all.columns)
        self.assertTrue(all(c.startswith("x_") for c in df_all.columns if c != "y"))

    def test_no_normalization(self) -> None:
        """When normalize_data=False, the returned normalization means should
        all be 0 and standard deviations should all be 1 (identity transform)."""
        df_treated, df_donor, treatment_ds = self._make_panel()
        _, _, norm_params, _ = prep_data_for_modeling(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="outcome",
            covariates=[],
            date_var="ds",
            treatment_ds=treatment_ds,
            unit_id_var="unit_id",
            normalize_data=False,
        )
        # With no normalization, means should be 0 and stds should be 1
        self.assertTrue((norm_params.loc["mean"] == 0.0).all())
        self.assertTrue((norm_params.loc["std"] == 1.0).all())

    def test_scaling_factor_uses_larger_of_treated_and_donor_level(self) -> None:
        """The power-of-ten factor uses the larger of the treated and donor levels."""
        dates = pd.date_range("2024-01-01", periods=6, freq="D")
        small = [1.0, 2.0, 3.0, 2.0, 1.0, 3.0]
        large = [40000.0, 40100.0, 39900.0, 40200.0, 40050.0, 39950.0]
        for case, treated, donor in (
            ("donor_dominant", small, large),
            ("treated_dominant", large, small),
        ):
            with self.subTest(case=case):
                _, _, norm_params, _ = prep_data_for_modeling(
                    df_treated=pd.DataFrame(
                        {"ds": dates, "unit_id": "treated", "outcome": treated}
                    ),
                    df_donor=pd.DataFrame(
                        {
                            "ds": np.tile(dates, 2),
                            "unit_id": np.repeat(["donor_A", "donor_B"], 6),
                            "outcome": donor + donor[::-1],
                        }
                    ),
                    outcome_var="outcome",
                    covariates=[],
                    date_var="ds",
                    treatment_ds=cast(pd.Timestamp, pd.Timestamp("2024-01-04")),
                    unit_id_var="unit_id",
                    normalize_data=False,
                )
                self.assertEqual(norm_params.loc["std"].tolist(), [1000.0] * 3)

    def test_empty_treated_raises(self) -> None:
        """An empty treated DataFrame should raise ValueError."""
        _, df_donor, treatment_ds = self._make_panel()
        with self.assertRaises(ValueError):
            prep_data_for_modeling(
                df_treated=pd.DataFrame(),
                df_donor=df_donor,
                outcome_var="outcome",
                covariates=[],
                date_var="ds",
                treatment_ds=treatment_ds,
                unit_id_var="unit_id",
            )

    def test_na_values_raise(self) -> None:
        """NaN values in the outcome column should raise ValueError."""
        df_treated, df_donor, treatment_ds = self._make_panel()
        df_treated.loc[0, "outcome"] = np.nan
        with self.assertRaises(ValueError):
            prep_data_for_modeling(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="outcome",
                covariates=[],
                date_var="ds",
                treatment_ds=treatment_ds,
                unit_id_var="unit_id",
            )

    def test_disjoint_dates_complete_rather_than_raise(self) -> None:
        """A disjoint sparse panel and its explicit-zero equivalent are the same
        panel under the assumption, so it must not be rejected."""
        df_treated = pd.DataFrame(
            {
                "ds": pd.date_range("2024-01-01", periods=4, freq="D"),
                "unit_id": "treated",
                "outcome": [1.0, 2.0, 3.0, 4.0],
            }
        )
        df_donor = pd.DataFrame(
            {
                "ds": pd.date_range("2024-02-01", periods=4, freq="D"),
                "unit_id": "donor_A",
                "outcome": [5.0, 6.0, 7.0, 8.0],
            }
        )
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            df_all_periods, _, _, df_long = prep_data_for_modeling(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="outcome",
                covariates=[],
                date_var="ds",
                # pyrefly: ignore [bad-argument-type]
                treatment_ds=pd.Timestamp("2024-01-03"),
                unit_id_var="unit_id",
            )
        # Both units span the union of dates, wide and long alike.
        self.assertEqual(len(df_all_periods), 8)
        self.assertEqual(len(df_long), 16)

    def test_duplicate_unit_date_rows_raise(self) -> None:
        """A duplicate is averaged in the wide panel and kept in the long one,
        handing the weights and the effect different data."""
        dates = pd.date_range("2024-01-01", periods=4, freq="D")
        df_donor = pd.DataFrame(
            {"ds": dates, "unit_id": "donor_A", "outcome": [5.0, 6.0, 7.0, 8.0]}
        )
        with_duplicate = cast(
            pd.DataFrame, pd.concat([df_donor, df_donor.iloc[[1]]], ignore_index=True)
        )
        with self.assertRaisesRegex(ValueError, r"duplicate \(unit, date\) row"):
            prep_data_for_modeling(
                df_treated=pd.DataFrame(
                    {"ds": dates, "unit_id": "treated", "outcome": [1.0, 2.0, 3.0, 4.0]}
                ),
                df_donor=with_duplicate,
                outcome_var="outcome",
                covariates=[],
                date_var="ds",
                # pyrefly: ignore [bad-argument-type]
                treatment_ds=pd.Timestamp("2024-01-03"),
                unit_id_var="unit_id",
            )


class ZeroCompletionTest(TestCase):
    """With `zero_fill=True` an absent ``(unit, date)`` row is a zero outcome, so a
    sparse panel and the same panel with explicit zero rows must be indistinguishable."""

    @staticmethod
    def _panels(
        n_treated: int = 1,
    ) -> tuple[pd.DataFrame, pd.DataFrame, pd.Timestamp]:
        """One cell absent, and the same panel with that cell written as 0. At
        `n_treated > 1` the hole sits on a TREATED unit, which is what exercises
        completion-before-aggregation."""
        dates = pd.date_range("2024-01-01", periods=12, freq="D")
        rng = np.random.RandomState(0)
        treated_units = [f"treated_{i}" for i in range(n_treated)]
        rows = []
        for unit in [*treated_units, "donor_A", "donor_B", "donor_C"]:
            level = 100.0 if unit in treated_units else 90.0
            for i, date in enumerate(dates):
                rows.append(
                    {
                        "ds": date,
                        "unit_id": unit,
                        "outcome": float(level + i + rng.normal(0, 1)),
                        "treat": int(unit in treated_units),
                    }
                )
        explicit = pd.DataFrame(rows)
        holed_unit = treated_units[-1] if n_treated > 1 else "donor_B"
        hole = (explicit["unit_id"] == holed_unit) & (explicit["ds"] == dates[9])
        explicit.loc[hole, "outcome"] = 0.0
        return explicit[~hole], explicit, cast(pd.Timestamp, dates[8])

    def _study(self, panel: pd.DataFrame, treatment_ds: pd.Timestamp) -> StudyConfig:
        return StudyConfig(
            panel=panel,
            outcome_var="outcome",
            unit_id_var="unit_id",
            date_var="ds",
            treatment_var="treat",
            treatment_ds=treatment_ds,
            zero_fill=True,
        )

    def test_default_completion_warns_with_the_filled_count(self) -> None:
        """The deprecated `fit(df_treated, df_donor, ...)` path completes with these
        defaults."""
        sparse, _explicit, _treatment_ds = self._panels()
        with self.assertWarnsRegex(
            SCMToolsWarning, r"Imputed 1 missing \(unit, date\)"
        ):
            _, n_filled = complete_zero_grid(
                sparse,
                dates=pd.Index(sorted(sparse["ds"].unique())),
                outcome_var="outcome",
                date_var="ds",
                unit_id_var="unit_id",
                covariates=[],
            )
        self.assertEqual(n_filled, 1)

    def test_sparse_and_explicit_zero_panels_agree(self) -> None:
        sparse, explicit, treatment_ds = self._panels()
        for name, factory in (
            ("SC", lambda: SCModel(remove_outliers=False, **_QUIET)),
            ("ASC", lambda: ASCModel(**_QUIET)),
            ("SDID", lambda: SDIDModel(**_QUIET)),
            ("GSDID", lambda: GSDIDModel(**_QUIET)),
        ):
            with self.subTest(model=name):
                fits = []
                for panel in (sparse, explicit):
                    model = factory()
                    with warnings.catch_warnings():
                        warnings.simplefilter("ignore")
                        model.fit(study=self._study(panel, treatment_ds))
                    fits.append(model)
                self.assertAlmostEqual(
                    fits[0].result().att, fits[1].result().att, places=10
                )
                np.testing.assert_allclose(
                    fits[0].main_results[KEY_PREDICTED].to_numpy(dtype=float),
                    fits[1].main_results[KEY_PREDICTED].to_numpy(dtype=float),
                    rtol=1e-10,
                    atol=1e-10,
                )
                np.testing.assert_allclose(
                    fits[0].main_results[KEY_UNIT_WEIGHTS].to_numpy(dtype=float),
                    fits[1].main_results[KEY_UNIT_WEIGHTS].to_numpy(dtype=float),
                    rtol=1e-10,
                    atol=1e-10,
                )

    def test_zero_fill_counts_the_filled_cells(self) -> None:
        sparse, _explicit, treatment_ds = self._panels(n_treated=2)
        self.assertEqual(self._study(sparse, treatment_ds).zero_filled_cells, 1)

    def test_zero_is_a_raw_outcome_not_a_normalized_one(self) -> None:
        """Filling after `_normalize_panel` would impute `NORM_MEAN`: the
        pre-period mean whenever `normalize_data=True`."""
        sparse, explicit, treatment_ds = self._panels()
        fits = []
        for panel in (sparse, explicit):
            model = SCModel(normalize_data=True, remove_outliers=False, **_QUIET)
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                model.fit(study=self._study(panel, treatment_ds))
            fits.append(model)
        self.assertAlmostEqual(fits[0].result().att, fits[1].result().att, places=10)

    def test_covariates_block_completion(self) -> None:
        """Zero is assumable for an outcome, not for a population or a price."""
        sparse, _explicit, treatment_ds = self._panels()
        sparse = sparse.assign(spend=1.0)
        for zero_fill in (False, True):
            with self.subTest(zero_fill=zero_fill):
                with self.assertRaisesRegex(
                    ValueError, "covariate value cannot be assumed"
                ):
                    StudyConfig(
                        panel=sparse,
                        outcome_var="outcome",
                        unit_id_var="unit_id",
                        date_var="ds",
                        treatment_var="treat",
                        treatment_ds=treatment_ds,
                        covariates=("spend",),
                        zero_fill=zero_fill,
                    )

    def test_intervals_agree_under_real_inference(self) -> None:
        """The other parity tests fit with `inference=[]`. The studentizer divides
        by the pre-period residual, so the interval has to match too."""
        sparse, explicit, treatment_ds = self._panels()
        routed: dict[str, Any] = {
            **_QUIET,
            "inference": [Placebo(ci_method="clt")],
        }
        for name, factory in (
            ("SC", lambda: SCModel(remove_outliers=False, **routed)),
            ("SDID", lambda: SDIDModel(**routed)),
        ):
            with self.subTest(model=name):
                results = []
                for panel in (sparse, explicit):
                    model = factory()
                    with warnings.catch_warnings():
                        warnings.simplefilter("ignore")
                        model.fit(study=self._study(panel, treatment_ds))
                    results.append(model.result())
                self.assertEqual(results[0].ci, results[1].ci)
                self.assertEqual(results[0].p_value, results[1].p_value)
                self.assertTrue(all(np.isfinite(results[0].ci)))

    def test_entry_points_agree_for_models_without_data_prep(self) -> None:
        """`DIDModel` / `Mean2Model` never reach `prep_data_for_modeling`, so
        completion has to happen at the `fit` boundary or `study=` and the legacy
        frames would answer differently for the same panel."""
        sparse, _explicit, treatment_ds = self._panels()
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            from_study = DIDModel(verbose=False)
            from_study.fit(study=self._study(sparse, treatment_ds))
            from_frames = DIDModel(verbose=False)
            from_frames.fit(
                df_treated=sparse[sparse["treat"] == 1],
                df_donor=sparse[sparse["treat"] == 0],
                outcome_var="outcome",
                covariates=[],
                date_var="ds",
                unit_id_var="unit_id",
                treatment_ds=treatment_ds,
            )
        self.assertAlmostEqual(
            from_study.result().att, from_frames.result().att, places=10
        )

    def test_aggregated_study_completes_before_collapsing(self) -> None:
        """The treated mean must cover ALL treated units, including one absent
        (and so assumed zero) at a date."""
        sparse, explicit, treatment_ds = self._panels(n_treated=2)
        atts = []
        for panel in (sparse, explicit):
            model = SCModel(remove_outliers=False, **_QUIET)
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                model.fit(
                    study=StudyConfig(
                        panel=panel,
                        outcome_var="outcome",
                        unit_id_var="unit_id",
                        date_var="ds",
                        treatment_var="treat",
                        treatment_ds=treatment_ds,
                        aggregation_method="mean",
                        zero_fill=True,
                    )
                )
            atts.append(model.result().att)
        self.assertAlmostEqual(atts[0], atts[1], places=10)


class TestCheckDonorQuality(TestCase):
    """Verify check_donor_quality() warns, whatever `verbose` is, when the
    donors' pre-period levels are far from the treated unit's."""

    _DATES = pd.date_range("2024-01-01", periods=4)
    _TREATMENT_DS = pd.Timestamp("2024-01-03")

    def _check(self, treated: list[float], donors: dict[str, list[float]]) -> str:
        """Runs the check quietly on one treated unit and `donors`, returning
        what it printed."""
        df_treated = pd.DataFrame(
            {"ds": self._DATES, "unit_id": "treated", "outcome": treated}
        )
        df_donor = pd.concat(
            pd.DataFrame({"ds": self._DATES, "unit_id": unit, "outcome": values})
            for unit, values in donors.items()
        )
        buf = io.StringIO()
        with redirect_stdout(buf):
            check_donor_quality(
                df_treated,
                df_donor,
                "outcome",
                "ds",
                "unit_id",
                # pyrefly: ignore [bad-argument-type]
                self._TREATMENT_DS,
                verbose=False,
            )
        return buf.getvalue()

    def test_no_warnings_when_similar(self) -> None:
        with warnings.catch_warnings():
            warnings.simplefilter("error", SCMToolsWarning)
            printed = self._check([10, 11, 12, 13], {"donor_A": [9, 10, 11, 12]})
        self.assertEqual(printed, "")

    def test_level_gap_warns_with_both_averages(self) -> None:
        with self.assertWarnsRegex(
            SCMToolsWarning,
            r"treated pre-period average of outcome \(10\.500\) differs from "
            r"the donor average \(31\.500\) by more than 2x",
        ):
            printed = self._check([10, 11, 12, 13], {"donor_A": [31, 32, 33, 34]})
        self.assertEqual(printed, "")

    def test_far_donors_warn_with_count_and_threshold(self) -> None:
        with self.assertWarnsRegex(
            SCMToolsWarning,
            rf"^{_PACKAGE_TAG}: 2 of 3 donors average more than 20x or less than 1/20 "
            r"of the treated level of outcome; such donors widen intervals",
        ):
            self._check(
                [10, 11, 12, 13],
                {
                    "donor_A": [9, 10, 11, 12],
                    "donor_high": [300, 310, 320, 330],
                    "donor_low": [0.1, 0.2, 0.3, 0.4],
                },
            )

    def test_non_positive_level_is_silent(self) -> None:
        with warnings.catch_warnings():
            warnings.simplefilter("error", SCMToolsWarning)
            self._check([-10, -11, -12, -13], {"donor_A": [500, 510, 520, 530]})


class TestAggregateDfByTimePeriod(TestCase):
    """Verify aggregate_df_by_time_period() correctly rolls up daily panel data
    to coarser time periods (week, month) and optionally collapses the entire
    post-treatment period into a single observation."""

    def _make_daily_panel(self) -> pd.DataFrame:
        dates = pd.date_range("2024-01-01", periods=14, freq="D")
        units = ["A", "B"]
        rows = []
        for u in units:
            for d in dates:
                rows.append({"unit": u, "ds": d, "value": 1.0})
        return pd.DataFrame(rows)

    def test_weekly_aggregation(self) -> None:
        """Weekly aggregation should reduce the number of unique dates while
        preserving the total sum of the outcome variable."""
        df = self._make_daily_panel()
        result = aggregate_df_by_time_period(
            df=df,
            agg_period="week",
            unit_id_var="unit",
            date_var="ds",
            outcome_var="value",
        )
        # Each unit should have weekly aggregated rows
        self.assertLess(result["ds"].nunique(), 14)
        # Sum of all values should be preserved
        self.assertAlmostEqual(result["value"].sum(), df["value"].sum())

    def test_monthly_aggregation(self) -> None:
        """Monthly aggregation should reduce the number of unique dates."""
        df = self._make_daily_panel()
        result = aggregate_df_by_time_period(
            df=df,
            agg_period="month",
            unit_id_var="unit",
            date_var="ds",
            outcome_var="value",
        )
        self.assertLess(result["ds"].nunique(), 14)

    def test_invalid_period_raises(self) -> None:
        """An unsupported aggregation period (e.g. 'quarter') should raise
        ValueError."""
        df = self._make_daily_panel()
        with self.assertRaises(ValueError):
            aggregate_df_by_time_period(
                df=df,
                agg_period="quarter",
                unit_id_var="unit",
                date_var="ds",
                outcome_var="value",
            )

    def test_missing_column_raises(self) -> None:
        """Referencing a non-existent date column should raise ValueError."""
        df = self._make_daily_panel()
        with self.assertRaises(ValueError):
            aggregate_df_by_time_period(
                df=df,
                agg_period="week",
                unit_id_var="unit",
                date_var="nonexistent",
                outcome_var="value",
            )

    def test_aggregate_entire_post_period(self) -> None:
        """When aggregate_entire_post_period=True, all post-treatment dates
        should be collapsed into a single date."""
        df = self._make_daily_panel()
        treatment_ds = pd.Timestamp("2024-01-08")
        result = aggregate_df_by_time_period(
            df=df,
            agg_period="day",
            unit_id_var="unit",
            date_var="ds",
            outcome_var="value",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=treatment_ds,
            aggregate_entire_post_period=True,
        )
        # Post-treatment dates should be collapsed
        post_dates = result[result["ds"] >= treatment_ds]["ds"].nunique()
        self.assertEqual(post_dates, 1)

    def test_aggregate_entire_post_without_treatment_ds_raises(self) -> None:
        """Requesting post-period aggregation without providing treatment_ds
        should raise ValueError."""
        df = self._make_daily_panel()
        with self.assertRaises(ValueError):
            aggregate_df_by_time_period(
                df=df,
                agg_period="week",
                unit_id_var="unit",
                date_var="ds",
                outcome_var="value",
                aggregate_entire_post_period=True,
            )

    def test_uneven_last_day_per_unit_produces_aligned_dates(self) -> None:
        """Units with different last-observed daily dates within the same
        aggregation period must still produce the same output date (the
        period-end date, not the per-unit `max` observed date), or
        `prep_data_for_modeling`'s cross-unit date alignment check trips. Holds
        for every supported `agg_period`."""
        # Per-period last-observed days that differ across units:
        #   week:  Unit A ends Wed (Jan 10), Unit B ends Fri (Jan 12).
        #   month: Unit A ends Jan 28, Unit B ends Jan 31.
        cases = {
            "week": (
                pd.date_range("2024-01-01", "2024-01-10", freq="D"),
                pd.date_range("2024-01-01", "2024-01-12", freq="D"),
            ),
            "month": (
                pd.date_range("2024-01-01", "2024-01-28", freq="D"),
                pd.date_range("2024-01-01", "2024-01-31", freq="D"),
            ),
        }
        for agg_period, (dates_a, dates_b) in cases.items():
            with self.subTest(agg_period=agg_period):
                rows = [{"unit": "A", "ds": d, "value": 1.0} for d in dates_a]
                rows += [{"unit": "B", "ds": d, "value": 1.0} for d in dates_b]
                df = pd.DataFrame(rows)

                result = aggregate_df_by_time_period(
                    df=df,
                    agg_period=agg_period,
                    unit_id_var="unit",
                    date_var="ds",
                    outcome_var="value",
                )

                # Both units observed at least one overlapping period; the
                # output ds must match across them for any overlapping period.
                per_unit_periods = result.groupby("unit")["ds"].apply(set)
                shared = per_unit_periods["A"] & per_unit_periods["B"]
                self.assertGreater(
                    len(shared),
                    0,
                    msg=f"agg_period={agg_period!r}: units share periods but no matching output ds.",
                )
                # Output dtype stays datetime64 (not object / Python date).
                self.assertTrue(pd.api.types.is_datetime64_any_dtype(result["ds"]))


class TestWinsorizeData(TestCase):
    """Verify winsorize_data() clips extreme values per date at the specified
    percentile threshold, without modifying the original DataFrame."""

    def test_basic_winsorization(self) -> None:
        """An extreme outlier should be clipped to the threshold percentile."""
        # Create many observations per date so per-date winsorization can clip
        n_per_date = 200
        dates = np.repeat(pd.Timestamp("2024-01-01"), n_per_date)
        values = list(range(n_per_date - 1)) + [1_000_000]  # outlier
        df = pd.DataFrame({"ds": dates, "value": values})
        result = winsorize_data(df, "value", "ds", wins_threshold=0.98)
        # The outlier should be clipped
        self.assertLess(result["value"].max(), 1_000_000)

    def test_invalid_threshold_raises(self) -> None:
        """A threshold > 1.0 should raise ValueError."""
        df = pd.DataFrame(
            {
                "ds": pd.date_range("2024-01-01", periods=5),
                "value": [1, 2, 3, 4, 5],
            }
        )
        with self.assertRaises(ValueError):
            winsorize_data(df, "value", "ds", wins_threshold=1.5)

    def test_zero_threshold_raises(self) -> None:
        """A threshold of 0.0 should raise ValueError."""
        df = pd.DataFrame(
            {
                "ds": pd.date_range("2024-01-01", periods=5),
                "value": [1, 2, 3, 4, 5],
            }
        )
        with self.assertRaises(ValueError):
            winsorize_data(df, "value", "ds", wins_threshold=0.0)

    def test_missing_column_raises(self) -> None:
        """Referencing a non-existent column should raise ValueError."""
        df = pd.DataFrame(
            {
                "ds": pd.date_range("2024-01-01", periods=5),
                "value": [1, 2, 3, 4, 5],
            }
        )
        with self.assertRaises(ValueError):
            winsorize_data(df, "nonexistent", "ds")

    def test_does_not_modify_original(self) -> None:
        """Winsorization should return a new DataFrame; the input should be
        left unchanged."""
        df = pd.DataFrame(
            {
                "ds": pd.date_range("2024-01-01", periods=5),
                "value": [1.0, 2.0, 3.0, 4.0, 100.0],
            }
        )
        original_max = df["value"].max()
        winsorize_data(df, "value", "ds", wins_threshold=0.8)
        self.assertEqual(df["value"].max(), original_max)  # original unchanged

    def test_group_var_winsorizes_groups_separately(self) -> None:
        """With group_var, each group is clipped against its own per-date
        distribution. A within-group outlier that is only mid-range in the
        pooled distribution is clipped when grouping is on but not when off."""
        date = pd.Timestamp("2024-01-01")
        # Group A: 1..99 plus a within-group outlier (200) that is small
        # relative to group B. Group B: 1000..1099 (dominates the pooled tail).
        a_vals = list(range(1, 100)) + [200]
        b_vals = list(range(1000, 1100))
        df = pd.DataFrame(
            {
                "ds": [date] * 200,
                "grp": ["A"] * 100 + ["B"] * 100,
                "value": a_vals + b_vals,
            }
        )
        grouped = winsorize_data(
            df, "value", "ds", wins_threshold=0.98, group_var="grp"
        )
        joint = winsorize_data(df, "value", "ds", wins_threshold=0.98)
        a_grouped_max = grouped.loc[grouped["grp"] == "A", "value"].max()
        a_joint_max = joint.loc[joint["grp"] == "A", "value"].max()
        # Grouped: 200 is the top of group A -> clipped down.
        self.assertLess(a_grouped_max, 200)
        # Joint: 200 is mid-pool (group B owns the upper tail) -> untouched.
        self.assertEqual(a_joint_max, 200)

    def test_group_var_missing_column_raises(self) -> None:
        """A non-existent group_var should raise ValueError."""
        df = pd.DataFrame(
            {
                "ds": pd.date_range("2024-01-01", periods=5),
                "value": [1, 2, 3, 4, 5],
            }
        )
        with self.assertRaises(ValueError):
            winsorize_data(df, "value", "ds", group_var="nonexistent")


class TestGetTopDonors(TestCase):
    """get_top_donors: ranks donors by pre-period correlation; the additive
    `study=` form matches the legacy two-frame call, and `return_study=` yields
    a StudyConfig filtered to the treated unit(s) + top-N donors."""

    def _make_panel(self) -> pd.DataFrame:
        dates = pd.date_range("2024-01-01", periods=10, freq="D")
        # Pre-period (first 6) drives the correlation ranking: D0/D1 track the
        # treated trend closely; D2/D3 weakly; D4 is anti-correlated (dropped by
        # restrict_to_positively_correlated_donors=True).
        series = {
            "T": [1, 2, 3, 4, 5, 6, 7, 7, 7, 7],
            "D0": [1, 2, 3, 4, 5, 6, 0, 0, 0, 0],
            "D1": [1, 2, 3, 4, 5, 7, 0, 0, 0, 0],
            "D2": [1, 3, 2, 5, 4, 6, 0, 0, 0, 0],
            "D3": [3, 1, 4, 2, 6, 5, 0, 0, 0, 0],
            "D4": [6, 5, 4, 3, 2, 1, 0, 0, 0, 0],
        }
        rows: list[dict[str, object]] = []
        for uid, vals in series.items():
            for d, v in zip(dates, vals):
                rows.append(
                    {
                        "unit_id": uid,
                        "unit_name": uid,
                        "ds": d,
                        "outcome": float(v),
                        "treated": 1 if uid == "T" else 0,
                    }
                )
        return pd.DataFrame(rows)

    def _study(self, panel: pd.DataFrame) -> StudyConfig:
        return StudyConfig(
            panel=panel,
            outcome_var="outcome",
            unit_id_var="unit_id",
            date_var="ds",
            treatment_var="treated",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-07"),
        )

    def test_study_form_matches_legacy(self) -> None:
        panel = self._make_panel()
        legacy = cast(
            pd.DataFrame,
            get_top_donors(
                df_treated=panel[panel["treated"] == 1],
                df_donor=panel[panel["treated"] == 0],
                outcome_var="outcome",
                date_var="ds",
                # pyrefly: ignore [bad-argument-type]
                treatment_ds=pd.Timestamp("2024-01-07"),
                key_id_features=["unit_id"],
                other_matching_features=[],
                n_top_donors=2,
                restrict_to_positively_correlated_donors=True,
            ),
        )
        via_study = cast(
            pd.DataFrame,
            get_top_donors(
                study=self._study(panel),
                key_id_features=["unit_id"],
                other_matching_features=[],
                n_top_donors=2,
                restrict_to_positively_correlated_donors=True,
            ),
        )
        self.assertCountEqual(via_study["unit_id"].tolist(), legacy["unit_id"].tolist())
        self.assertCountEqual(via_study["unit_id"].tolist(), ["D0", "D1"])

    def test_return_study_filters_panel(self) -> None:
        panel = self._make_panel()
        refined = get_top_donors(
            study=self._study(panel),
            key_id_features=["unit_id"],
            other_matching_features=[],
            n_top_donors=2,
            restrict_to_positively_correlated_donors=True,
            return_study=True,
        )
        self.assertIsInstance(refined, StudyConfig)
        rp = refined.panel
        self.assertEqual(set(rp.loc[rp["treated"] == 0, "unit_id"]), {"D0", "D1"})
        self.assertIn("T", set(rp.loc[rp["treated"] == 1, "unit_id"]))

    def test_mutual_exclusivity_raises(self) -> None:
        panel = self._make_panel()
        with self.assertRaises(ValueError):
            get_top_donors(
                df_treated=panel,
                study=self._study(panel),
                key_id_features=["unit_id"],
                other_matching_features=[],
                n_top_donors=2,
            )

    def test_return_study_without_study_raises(self) -> None:
        panel = self._make_panel()
        with self.assertRaises(ValueError):
            get_top_donors(
                df_treated=panel[panel["treated"] == 1],
                df_donor=panel[panel["treated"] == 0],
                outcome_var="outcome",
                date_var="ds",
                # pyrefly: ignore [bad-argument-type]
                treatment_ds=pd.Timestamp("2024-01-07"),
                key_id_features=["unit_id"],
                other_matching_features=[],
                n_top_donors=2,
                return_study=True,
            )

    def test_return_study_requires_unit_id_in_key_features(self) -> None:
        panel = self._make_panel()
        with self.assertRaises(ValueError):
            get_top_donors(
                study=self._study(panel),
                key_id_features=["unit_name"],
                other_matching_features=[],
                n_top_donors=2,
                return_study=True,
            )
