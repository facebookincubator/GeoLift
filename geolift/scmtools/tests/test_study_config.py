# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import os
import warnings
from dataclasses import FrozenInstanceError, replace
from typing import cast
from unittest import TestCase

import pandas as pd

from ..configs import (
    AggregationMethod,
    AggregationState,
    StaggeredStudyConfig,
    StudyConfig,
)
from ..exceptions import SCMToolsWarning


def _ts(s: str) -> pd.Timestamp:
    """`pd.Timestamp(str)` returns `Timestamp | NaTType` per pyre; narrow it."""
    return cast(pd.Timestamp, pd.Timestamp(s))


def _make_panel(
    treated_units: list[str],
    control_units: list[str],
    n_periods: int = 6,
    treatment_var: str = "treated",
) -> pd.DataFrame:
    """Build a small balanced panel for StudyConfig tests.

    Adds a binary `treatment_var` column (1 = treated, 0 = control) and two
    candidate covariate columns `x1`, `x2` so coverage tests can exercise
    multi-covariate inputs against the panel-shape validation.
    """
    rows = []
    for unit in treated_units + control_units:
        is_treated = 1 if unit in treated_units else 0
        for t in range(n_periods):
            rows.append(
                {
                    "unit": unit,
                    "ds": pd.Timestamp("2024-01-01") + pd.Timedelta(days=t),
                    treatment_var: is_treated,
                    "y": float(hash((unit, t)) % 100),
                    "x1": float(hash((unit, t, "x1")) % 50),
                    "x2": float(hash((unit, t, "x2")) % 50),
                }
            )
    return pd.DataFrame(rows)


class StudyConfigConstructionTest(TestCase):
    def setUp(self) -> None:
        self.panel = _make_panel(["T1"], ["C1", "C2", "C3"])

    def test_minimal_construction(self) -> None:
        cfg = StudyConfig(
            panel=self.panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=_ts("2024-01-04"),
        )
        self.assertEqual(cfg.treated_units, ("T1",))
        self.assertEqual(cfg.outcome_var, "y")
        self.assertEqual(cfg.covariates, ())

    def test_treated_and_control_units_derived_from_column(self) -> None:
        cfg = StudyConfig(
            panel=self.panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=_ts("2024-01-04"),
        )
        self.assertEqual(cfg.treated_units, ("T1",))
        self.assertEqual(set(cfg.control_units), {"C1", "C2", "C3"})

    def test_treated_units_with_many_treated(self) -> None:
        panel = _make_panel(["T1", "T2", "T3"], ["C1", "C2"])
        cfg = StudyConfig(
            panel=panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=_ts("2024-01-04"),
        )
        self.assertEqual(set(cfg.treated_units), {"T1", "T2", "T3"})
        self.assertEqual(set(cfg.control_units), {"C1", "C2"})

    def test_frozen_rejects_mutation(self) -> None:
        cfg = StudyConfig(
            panel=self.panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=_ts("2024-01-04"),
        )
        with self.assertRaises(FrozenInstanceError):
            # pyrefly: ignore [read-only]
            cfg.outcome_var = "z"  # type: ignore[misc]


class BaseStudyConfigValidationTest(TestCase):
    """Panel-shape validations on `BaseStudyConfig` (apply to both `StudyConfig`
    and `StaggeredStudyConfig`): fail fast at construction with clear messages,
    rather than deep inside `prep_data_for_modeling` or `_runStaggeredDID`."""

    def setUp(self) -> None:
        self.panel = _make_panel(["T1"], ["C1", "C2"], n_periods=6)

    def _build(self, **overrides: object) -> StudyConfig:
        defaults: dict[str, object] = {
            "panel": self.panel,
            "outcome_var": "y",
            "unit_id_var": "unit",
            "date_var": "ds",
            "treatment_var": "treated",
            "treatment_ds": _ts("2024-01-04"),
        }
        defaults.update(overrides)
        # pyrefly: ignore [bad-argument-type]
        return StudyConfig(**defaults)

    def test_non_dataframe_panel_rejected(self) -> None:
        for panel in (self.panel.to_dict("records"), self.panel.to_dict(), None):
            with self.subTest(panel=type(panel).__name__):
                with self.assertRaisesRegex(TypeError, "must be a DataFrame"):
                    self._build(panel=panel)

    def test_panel_is_copied(self) -> None:
        panel = self.panel.copy()
        cfg = self._build(panel=panel)
        panel["y"] = 0.0
        self.assertTrue((cfg.panel["y"] != 0.0).any())

    def test_non_numeric_outcome_rejected(self) -> None:
        for values in (
            self.panel["y"].astype(str),
            self.panel["y"] > 50,
            self.panel["y"].astype(complex),
        ):
            with self.subTest(dtype=str(values.dtype)):
                with self.assertRaisesRegex(TypeError, "must be numeric"):
                    self._build(panel=self.panel.assign(y=values))

    def test_infinite_outcome_rejected(self) -> None:
        panel = self.panel.copy()
        panel.loc[0, "y"] = float("inf")
        with self.assertRaisesRegex(ValueError, "infinite"):
            self._build(panel=panel)

    def test_numeric_dates_rejected(self) -> None:
        panel = self.panel.assign(ds=self.panel["ds"].dt.day + 2000)
        with self.assertRaisesRegex(
            TypeError, r'pd\.to_datetime\(df\[col\], unit="s"\)'
        ):
            self._build(panel=panel)

    def test_numbers_stored_as_objects_rejected(self) -> None:
        panel = self.panel.assign(ds=(self.panel["ds"].dt.day + 2000).astype(object))
        with self.assertRaisesRegex(TypeError, "holds numbers"):
            self._build(panel=panel)

    def test_all_missing_dates_report_missing_values(self) -> None:
        with self.assertRaisesRegex(ValueError, "NaN values in required columns"):
            self._build(panel=self.panel.assign(ds=float("nan")))

    def test_string_dates_become_timestamps(self) -> None:
        panel = self.panel.assign(ds=self.panel["ds"].dt.strftime("%Y-%m-%d"))
        cfg = self._build(panel=panel)
        self.assertTrue(pd.api.types.is_datetime64_any_dtype(cfg.panel["ds"]))

    def test_bool_unit_ids_rejected(self) -> None:
        with self.assertRaisesRegex(TypeError, "unit IDs"):
            self._build(panel=self.panel.assign(unit=self.panel["unit"] == "T1"))

    def test_aggregated_study_with_numeric_ids_can_be_rebuilt(self) -> None:
        panel = _make_panel(["T1", "T2"], ["C1", "C2"])
        panel["unit"] = panel["unit"].map({"T1": 1, "T2": 2, "C1": 3, "C2": 4})
        study = self._build(panel=panel, aggregation_method="mean")
        rebuilt = replace(study)
        self.assertEqual(rebuilt.treated_units, ("agg_treated",))

    def test_unevenly_spaced_dates_warn(self) -> None:
        panel = self.panel[self.panel["ds"] != _ts("2024-01-03")]
        with self.assertWarnsRegex(SCMToolsWarning, "unevenly spaced") as caught:
            self._build(panel=panel)
        # Points at the caller's line, so a second study warns too.
        self.assertEqual(os.path.basename(caught.filename), os.path.basename(__file__))

    def test_evenly_spaced_dates_do_not_warn(self) -> None:
        mid_month = pd.date_range("2024-01-01", periods=6, freq="MS") + pd.Timedelta(
            days=14
        )
        monthly = self.panel.assign(
            ds=self.panel["ds"].map(
                dict(zip(sorted(self.panel["ds"].unique()), mid_month))
            )
        )
        for name, panel, start in (
            ("daily", self.panel, "2024-01-04"),
            ("monthly on the 15th", monthly, "2024-03-15"),
        ):
            with self.subTest(name), warnings.catch_warnings():
                warnings.simplefilter("error", SCMToolsWarning)
                self._build(panel=panel, treatment_ds=_ts(start))

    def test_a_missing_date_raises_without_a_spacing_warning(self) -> None:
        panel = self.panel.copy()
        panel.loc[0, "ds"] = pd.NaT
        with warnings.catch_warnings():
            warnings.simplefilter("error", SCMToolsWarning)
            with self.assertRaisesRegex(ValueError, "NaN"):
                self._build(panel=panel)

    def test_empty_panel_rejected(self) -> None:
        with self.assertRaisesRegex(ValueError, "`panel` is empty"):
            self._build(panel=self.panel.iloc[0:0])

    def test_missing_outcome_var_rejected(self) -> None:
        with self.assertRaisesRegex(ValueError, "`outcome_var` 'missing'"):
            self._build(outcome_var="missing")

    def test_missing_unit_id_var_rejected(self) -> None:
        with self.assertRaisesRegex(ValueError, "`unit_id_var` 'missing'"):
            self._build(unit_id_var="missing")

    def test_missing_date_var_rejected(self) -> None:
        with self.assertRaisesRegex(ValueError, "`date_var` 'missing'"):
            self._build(date_var="missing")

    def test_missing_covariate_rejected(self) -> None:
        with self.assertRaisesRegex(ValueError, "covariates"):
            self._build(covariates=["x1", "does_not_exist"])

    def test_present_covariates_accepted(self) -> None:
        cfg = self._build(covariates=("x1", "x2"))
        self.assertEqual(cfg.covariates, ("x1", "x2"))

    def test_single_period_rejected(self) -> None:
        panel = _make_panel(["T1"], ["C1"], n_periods=1)
        with self.assertRaisesRegex(ValueError, "at least 2 time periods"):
            self._build(panel=panel)

    def test_nan_in_outcome_var_rejected(self) -> None:
        panel = self.panel.copy()
        panel.loc[0, "y"] = float("nan")
        with self.assertRaisesRegex(ValueError, "NaN values in required columns"):
            self._build(panel=panel)

    def test_nan_in_unit_id_var_rejected(self) -> None:
        panel = self.panel.copy()
        panel.loc[0, "unit"] = None
        with self.assertRaisesRegex(ValueError, "NaN values in required columns"):
            self._build(panel=panel)

    def test_nan_in_date_var_rejected(self) -> None:
        panel = self.panel.copy()
        panel.loc[0, "ds"] = pd.NaT
        with self.assertRaisesRegex(ValueError, "NaN values in required columns"):
            self._build(panel=panel)

    def test_pd_na_in_nullable_outcome_rejected(self) -> None:
        panel = self.panel.assign(y=self.panel["y"].astype("Float64"))
        panel.loc[0, "y"] = pd.NA
        with self.assertRaisesRegex(ValueError, "NaN values in required columns"):
            self._build(panel=panel)

    def test_nullable_outcome_and_covariate_stored_as_float64(self) -> None:
        panel = self.panel.astype({"y": "Int64", "x1": "Float64"})
        cfg = self._build(panel=panel, covariates=("x1",))
        self.assertEqual(cfg.panel["y"].dtype, "float64")
        self.assertEqual(cfg.panel["x1"].dtype, "float64")

    def test_object_covariate_of_numbers_stored_as_float64(self) -> None:
        """An `object` column of numbers is stored as float64 with the same values;
        labels and numeric strings keep their dtype."""
        panel = self.panel.assign(
            x1=self.panel["x1"].astype(object),
            x2=[f"label{i % 3}" for i in range(len(self.panel))],
            x3=self.panel["x2"].astype(str),
        )
        cfg = self._build(panel=panel, covariates=("x1", "x2", "x3"))
        self.assertEqual(cfg.panel["x1"].dtype, "float64")
        pd.testing.assert_series_equal(cfg.panel["x1"], self.panel["x1"])
        self.assertEqual(cfg.panel["x2"].dtype, panel["x2"].dtype)
        self.assertEqual(cfg.panel["x3"].dtype, panel["x3"].dtype)

    def test_nan_in_covariate_rejected(self) -> None:
        panel = self.panel.copy()
        panel.loc[0, "x1"] = float("nan")
        with self.assertRaisesRegex(ValueError, "NaN values in required columns"):
            self._build(panel=panel, covariates=("x1",))

    def test_duplicate_covariates_silently_deduped(self) -> None:
        """Duplicates in `covariates` are silently deduplicated at the
        boundary (preserves first-occurrence order via `dict.fromkeys`).
        Covariates is semantically a set: each column name carries one
        meaning, so duplicates are noise rather than signal."""
        cfg = self._build(covariates=("x2", "x1", "x1", "x2"))
        self.assertEqual(cfg.covariates, ("x2", "x1"))
        self.assertIsInstance(cfg.covariates, tuple)

    def test_covariate_collision_with_outcome_var_rejected(self) -> None:
        with self.assertRaisesRegex(ValueError, "another field"):
            self._build(covariates=("y",))

    def test_covariate_collision_with_unit_id_var_rejected(self) -> None:
        with self.assertRaisesRegex(ValueError, "another field"):
            self._build(covariates=("unit",))

    def test_covariate_collision_with_date_var_rejected(self) -> None:
        with self.assertRaisesRegex(ValueError, "another field"):
            self._build(covariates=("ds",))


class StudyConfigValidationTest(TestCase):
    def setUp(self) -> None:
        self.panel = _make_panel(["T1"], ["C1", "C2"], n_periods=10)

    def _build(self, **overrides: object) -> StudyConfig:
        defaults: dict[str, object] = {
            "panel": self.panel,
            "outcome_var": "y",
            "unit_id_var": "unit",
            "date_var": "ds",
            "treatment_var": "treated",
            "treatment_ds": _ts("2024-01-05"),
        }
        defaults.update(overrides)
        # pyrefly: ignore [bad-argument-type]
        return StudyConfig(**defaults)

    def test_missing_treatment_var_column_rejected(self) -> None:
        with self.assertRaisesRegex(ValueError, "not a column in panel"):
            self._build(treatment_var="does_not_exist")

    def test_no_treated_rows_rejected(self) -> None:
        # All rows have treated=0
        panel = _make_panel([], ["C1", "C2"])
        with self.assertRaisesRegex(ValueError, "No rows in panel"):
            self._build(panel=panel)

    def test_no_donor_rows_rejected(self) -> None:
        # All rows have treated=1
        panel = _make_panel(["T1", "T2"], [])
        with self.assertRaisesRegex(ValueError, "No donor"):
            self._build(panel=panel)

    def test_nan_in_treatment_var_rejected(self) -> None:
        """NaN rows in treatment_var would silently become donors via !=1
        logic: reject at construction with a clear message."""
        panel = self.panel.copy()
        panel.loc[0, "treated"] = float("nan")
        with self.assertRaisesRegex(ValueError, "`treatment_var`.+contains NaN values"):
            self._build(panel=panel)

    def test_treatment_var_non_binary_value_rejected(self) -> None:
        """Strict {0, 1}: a value of 2 in treatment_var is silently treated
        as a donor under the `!= 1` logic. Reject at construction."""
        panel = self.panel.copy()
        panel.loc[0, "treated"] = 2
        with self.assertRaisesRegex(ValueError, "must contain only the values"):
            self._build(panel=panel)

    def test_treatment_var_fractional_value_rejected(self) -> None:
        """Fractional treatment intensity (e.g. 0.5) is rejected too."""
        panel = self.panel.astype({"treated": float})
        panel.loc[0, "treated"] = 0.5
        with self.assertRaisesRegex(ValueError, "must contain only the values"):
            self._build(panel=panel)

    def test_covariate_collision_with_treatment_var_rejected(self) -> None:
        with self.assertRaisesRegex(
            ValueError, "cannot include the same column as `treatment_var`"
        ):
            self._build(covariates=("treated",))

    def test_time_varying_treatment_rejected(self) -> None:
        """A unit flagged 0 before `treatment_ds` and 1 after would land in both
        arms. A balanced panel skips zero-filling, so the check must not depend
        on it."""
        panel = self.panel.copy()
        before = (panel["unit"] == "T1") & (panel["ds"] < _ts("2024-01-05"))
        panel.loc[before, "treated"] = 0
        first_c1 = (panel["unit"] == "C1") & (panel["ds"] == _ts("2024-01-01"))
        for name, frame in (("balanced", panel), ("sparse", panel[~first_c1])):
            with (
                self.subTest(name),
                self.assertRaisesRegex(
                    ValueError, r"changes within unit\(s\) \['T1'\]"
                ),
            ):
                self._build(panel=frame)

    def test_missing_cells_raise_without_zero_fill(self) -> None:
        panel = self.panel.copy()
        dropped = (panel["unit"] == "T1") & (panel["ds"] == _ts("2024-01-02"))
        with self.assertRaisesRegex(ValueError, "missing 1 .* zero_fill=True"):
            self._build(panel=panel[~dropped])

    def test_zero_fill_completes_missing_cells_with_zero(self) -> None:
        panel = self.panel.copy()
        dropped = (panel["unit"] == "T1") & (panel["ds"] == _ts("2024-01-02"))
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            study = self._build(panel=panel[~dropped], zero_fill=True)
        self.assertEqual(study.zero_filled_cells, 1)
        self.assertEqual(len(study.panel), len(panel))
        restored = study.panel[
            (study.panel["unit"] == "T1") & (study.panel["ds"] == _ts("2024-01-02"))
        ]
        self.assertEqual(len(restored), 1)
        self.assertEqual(float(restored["y"].iloc[0]), 0.0)
        # The completed row keeps its unit's treatment assignment.
        self.assertEqual(int(restored["treated"].iloc[0]), 1)
        self.assertFalse(any("Imputed" in str(w.message) for w in caught))

    def test_treatment_start_before_panel_rejected(self) -> None:
        with self.assertRaisesRegex(ValueError, "within panel date range"):
            self._build(treatment_ds=_ts("2023-12-01"))

    def test_treatment_start_after_panel_rejected(self) -> None:
        with self.assertRaisesRegex(ValueError, "within panel date range"):
            self._build(treatment_ds=_ts("2025-01-01"))

    def test_treatment_start_at_panel_min_rejected(self) -> None:
        """Pre-period would be empty."""
        with self.assertRaisesRegex(ValueError, "within panel date range"):
            self._build(treatment_ds=_ts("2024-01-01"))

    def test_invalid_aggregation_method_rejected(self) -> None:
        panel = _make_panel(["T1", "T2"], ["C1"])
        with self.assertRaisesRegex(ValueError, "aggregation_method"):
            self._build(panel=panel, aggregation_method="banana")


class StudyConfigStateTest(TestCase):
    def setUp(self) -> None:
        self.panel_single = _make_panel(["T1"], ["C1", "C2", "C3"])
        self.panel_multi = _make_panel(["T1", "T2"], ["C1", "C2", "C3"])

    def test_native_single(self) -> None:
        cfg = StudyConfig(
            panel=self.panel_single,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=_ts("2024-01-04"),
        )
        self.assertEqual(cfg.state, AggregationState.NATIVE_SINGLE)
        self.assertTrue(cfg.has_scalar_treated)

    def test_native_multi(self) -> None:
        cfg = StudyConfig(
            panel=self.panel_multi,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=_ts("2024-01-04"),
        )
        self.assertEqual(cfg.state, AggregationState.NATIVE_MULTI)
        self.assertFalse(cfg.has_scalar_treated)

    def test_aggregated_via_constructor(self) -> None:
        """User can request aggregation at construction; panel is collapsed."""
        cfg = StudyConfig(
            panel=self.panel_multi,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=_ts("2024-01-04"),
            aggregation_method="mean",
        )
        self.assertEqual(cfg.state, AggregationState.AGGREGATED)
        self.assertTrue(cfg.has_scalar_treated)
        self.assertEqual(cfg.treated_units, ("agg_treated",))


class StudyConfigPeriodsTest(TestCase):
    def setUp(self) -> None:
        self.panel = _make_panel(["T1"], ["C1"], n_periods=10)

    def test_pre_periods_excludes_treatment_start(self) -> None:
        cfg = StudyConfig(
            panel=self.panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=_ts("2024-01-05"),
        )
        self.assertEqual(len(cfg.pre_periods), 4)
        self.assertEqual(cfg.pre_periods.max(), _ts("2024-01-04"))

    def test_post_periods_includes_treatment_start(self) -> None:
        cfg = StudyConfig(
            panel=self.panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=_ts("2024-01-05"),
        )
        self.assertEqual(cfg.post_periods.min(), _ts("2024-01-05"))
        self.assertEqual(len(cfg.post_periods), 6)

    def test_panel_bounds_named_accessors(self) -> None:
        """`panel_start_ds` / `panel_end_ds` are named scalar accessors for
        the panel's date bounds: sugar over `pre_periods[0]` /
        `post_periods[-1]` matching the `treatment_ds` naming convention."""
        cfg = StudyConfig(
            panel=self.panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=_ts("2024-01-05"),
        )
        self.assertEqual(cfg.panel_start_ds, _ts("2024-01-01"))
        self.assertEqual(cfg.panel_end_ds, _ts("2024-01-10"))
        # Equivalent to the indexed forms.
        self.assertEqual(cfg.panel_start_ds, cfg.pre_periods[0])
        self.assertEqual(cfg.panel_end_ds, cfg.post_periods[-1])


class StudyConfigAggregationTest(TestCase):
    def setUp(self) -> None:
        self.panel = _make_panel(["T1", "T2"], ["C1", "C2", "C3"], n_periods=5)

    def _build(self, **overrides: object) -> StudyConfig:
        defaults: dict[str, object] = {
            "panel": self.panel,
            "outcome_var": "y",
            "unit_id_var": "unit",
            "date_var": "ds",
            "covariates": ("x1",),
            "treatment_var": "treated",
            "treatment_ds": _ts("2024-01-04"),
        }
        defaults.update(overrides)
        # pyrefly: ignore [bad-argument-type]
        return StudyConfig(**defaults)

    def test_mean_aggregation(self) -> None:
        agg = self._build(aggregation_method="mean")
        self.assertEqual(agg.treated_units, ("agg_treated",))
        self.assertIs(agg.aggregation_method, AggregationMethod.MEAN)
        agg_panel = agg.panel[agg.panel["unit"] == "agg_treated"]
        self.assertEqual(len(agg_panel), 5)
        # Mean of T1 and T2 outcomes per period.
        t_panel = self.panel[self.panel["unit"].isin(["T1", "T2"])]
        expected = t_panel.groupby("ds")["y"].mean()
        actual = agg_panel.set_index("ds")["y"]
        pd.testing.assert_series_equal(
            expected.sort_index(), actual.sort_index(), check_names=False
        )

    def test_sum_aggregation(self) -> None:
        agg = self._build(aggregation_method="sum")
        self.assertIs(agg.aggregation_method, AggregationMethod.SUM)
        t_panel = self.panel[self.panel["unit"].isin(["T1", "T2"])]
        expected_sum = t_panel.groupby("ds")["y"].sum()
        agg_panel = agg.panel[agg.panel["unit"] == "agg_treated"]
        actual = agg_panel.set_index("ds")["y"]
        pd.testing.assert_series_equal(
            expected_sum.sort_index(), actual.sort_index(), check_names=False
        )

    def test_sum_aggregation_scales_donors_by_the_treated_count(self) -> None:
        agg = self._build(aggregation_method="sum")
        mean = self._build(aggregation_method="mean")
        keys = ["unit", "ds"]
        donors = self.panel[self.panel["treated"] == 0].set_index(keys).sort_index()
        for built, scale in ((agg, 2), (mean, 1)):
            actual = built.panel[built.panel["treated"] == 0]
            actual = actual.set_index(keys).sort_index()
            for column in ("y", "x1"):
                pd.testing.assert_series_equal(
                    actual[column], donors[column] * scale, check_dtype=False
                )
        # The input panel is left as it was.
        pd.testing.assert_frame_equal(
            self.panel, _make_panel(["T1", "T2"], ["C1", "C2", "C3"], n_periods=5)
        )

    def test_aggregation_covariates(self) -> None:
        agg = self._build(aggregation_method="mean")
        self.assertIn("x1", agg.panel.columns)
        t_panel = self.panel[self.panel["unit"].isin(["T1", "T2"])]
        expected_x1 = t_panel.groupby("ds")["x1"].mean()
        actual_x1 = agg.panel[agg.panel["unit"] == "agg_treated"].set_index("ds")["x1"]
        pd.testing.assert_series_equal(
            expected_x1.sort_index(), actual_x1.sort_index(), check_names=False
        )

    def test_after_the_fact_aggregation_via_replace(self) -> None:
        """Post-construction aggregation idiom: `dataclasses.replace`. Equivalent
        to constructing with `aggregation_method=` set from the start: the
        same `__post_init__` codepath runs."""
        from_ctor = self._build(aggregation_method="mean")
        from_replace = replace(self._build(), aggregation_method="mean")
        self.assertEqual(from_ctor.state, from_replace.state)
        self.assertEqual(from_ctor.treated_units, from_replace.treated_units)
        pd.testing.assert_frame_equal(
            from_ctor.panel.sort_values(["unit", "ds"]).reset_index(drop=True),
            from_replace.panel.sort_values(["unit", "ds"]).reset_index(drop=True),
        )

    def test_single_treated_aggregation_at_construction_is_noop(self) -> None:
        """aggregation_method='mean' with a single treated unit must not rename
        the unit or alter the panel; there's nothing to collapse, so the state
        stays native."""
        cfg = StudyConfig(
            panel=_make_panel(["T1"], ["C1", "C2"]),
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=_ts("2024-01-04"),
            aggregation_method="mean",
        )
        self.assertEqual(cfg.treated_units, ("T1",))
        self.assertEqual(cfg.state, AggregationState.NATIVE_SINGLE)

    def test_n_treated_before_aggregation_with_aggregation(self) -> None:
        """When `aggregation_method` collapses multiple treated units into one
        `agg_treated` row, `n_treated_before_aggregation` must record the
        original count so downstream consumers (e.g. a `predict`/`att` that
        wants to recover total conversions from a mean-aggregated fit) can
        undo the aggregation."""
        cfg = self._build(aggregation_method="mean")
        self.assertEqual(cfg.n_treated_before_aggregation, 2)
        # And `treated_units` post-aggregation collapses to one synthetic unit.
        self.assertEqual(cfg.treated_units, ("agg_treated",))

    def test_n_treated_before_aggregation_without_aggregation(self) -> None:
        """When `aggregation_method=None`, the field equals the live treated
        count (no aggregation happened)."""
        cfg = self._build()
        self.assertEqual(cfg.n_treated_before_aggregation, 2)
        self.assertEqual(len(cfg.treated_units), 2)

    def test_n_treated_before_aggregation_single_treated(self) -> None:
        """Single-treated panel: 1 regardless of `aggregation_method`."""
        for agg in (None, "mean"):
            with self.subTest(aggregation_method=agg):
                cfg = StudyConfig(
                    panel=_make_panel(["T1"], ["C1", "C2"]),
                    outcome_var="y",
                    unit_id_var="unit",
                    date_var="ds",
                    treatment_var="treated",
                    treatment_ds=_ts("2024-01-04"),
                    aggregation_method=agg,
                )
                self.assertEqual(cfg.n_treated_before_aggregation, 1)

    def test_aggregation_method_string_coerced_to_enum(self) -> None:
        """Strings are accepted at the boundary for ergonomic call sites and
        coerced to `AggregationMethod` members; the stored attribute is
        always the enum (or `None`)."""
        for s, expected in (
            ("mean", AggregationMethod.MEAN),
            ("sum", AggregationMethod.SUM),
        ):
            with self.subTest(input=s):
                cfg = self._build(aggregation_method=s)
                self.assertIs(cfg.aggregation_method, expected)

    def test_aggregation_method_enum_passes_through(self) -> None:
        """Passing an `AggregationMethod` member directly stores it as-is."""
        cfg = self._build(aggregation_method=AggregationMethod.SUM)
        self.assertIs(cfg.aggregation_method, AggregationMethod.SUM)
        # Same numerical effect as the string form.
        agg_panel = cfg.panel[cfg.panel["unit"] == "agg_treated"]
        t_panel = self.panel[self.panel["unit"].isin(["T1", "T2"])]
        expected = t_panel.groupby("ds")["y"].sum().sort_index()
        pd.testing.assert_series_equal(
            expected,
            agg_panel.set_index("ds")["y"].sort_index(),
            check_names=False,
        )


class StudyConfigToLegacySplitTest(TestCase):
    def setUp(self) -> None:
        self.panel = _make_panel(["T1", "T2"], ["C1", "C2", "C3"], n_periods=5)
        self.cfg = StudyConfig(
            panel=self.panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=_ts("2024-01-04"),
        )

    def test_split_partitions_panel(self) -> None:
        df_treated, df_donor = self.cfg.to_legacy_split()
        self.assertEqual(set(df_treated["unit"].unique()), {"T1", "T2"})
        self.assertEqual(set(df_donor["unit"].unique()), {"C1", "C2", "C3"})
        self.assertEqual(len(df_treated) + len(df_donor), len(self.panel))

    def test_split_returns_defensive_copies(self) -> None:
        """Mutating the returned frames must NOT mutate the original panel."""
        df_treated, df_donor = self.cfg.to_legacy_split()
        df_treated["y"] = 999.0
        df_donor["y"] = 999.0
        self.assertNotEqual(self.panel["y"].iloc[0], 999.0)

    def test_split_after_aggregation(self) -> None:
        """After aggregation, the synthetic unit is the only treated row."""
        agg = replace(self.cfg, aggregation_method="mean")
        df_treated, df_donor = agg.to_legacy_split()
        self.assertEqual(set(df_treated["unit"].unique()), {"agg_treated"})
        self.assertEqual(set(df_donor["unit"].unique()), {"C1", "C2", "C3"})


class StudyConfigFromLegacyTest(TestCase):
    def test_from_legacy_round_trip(self) -> None:
        df_treated = _make_panel(["T1"], [])
        df_donor = _make_panel([], ["C1", "C2"])
        cfg = StudyConfig.from_legacy(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            date_var="ds",
            unit_id_var="unit",
            treatment_ds=_ts("2024-01-04"),
        )
        self.assertEqual(cfg.treated_units, ("T1",))
        self.assertEqual(set(cfg.control_units), {"C1", "C2"})
        self.assertEqual(cfg.outcome_var, "y")

    def test_from_legacy_preserves_optional_fields(self) -> None:
        df_treated = _make_panel(["T1"], [])
        df_donor = _make_panel([], ["C1"])
        cfg = StudyConfig.from_legacy(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            date_var="ds",
            unit_id_var="unit",
            treatment_ds=_ts("2024-01-04"),
            covariates=["x1"],
        )
        self.assertEqual(cfg.covariates, ("x1",))

    def test_from_legacy_with_aggregation_method(self) -> None:
        """from_legacy should forward aggregation_method to the constructor,
        triggering aggregation at construction."""
        df_treated = _make_panel(["T1", "T2"], [])
        df_donor = _make_panel([], ["C1", "C2"])
        cfg = StudyConfig.from_legacy(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            date_var="ds",
            unit_id_var="unit",
            treatment_ds=_ts("2024-01-04"),
            aggregation_method="mean",
        )
        self.assertEqual(cfg.treated_units, ("agg_treated",))
        self.assertEqual(cfg.state, AggregationState.AGGREGATED)

    def test_from_legacy_with_treatment_ds_var(self) -> None:
        df_treated = _make_panel(["T1"], [])
        df_treated = df_treated.assign(treat_ds=_ts("2024-01-04"))
        df_donor = _make_panel([], ["C1"]).assign(treat_ds=pd.NaT)
        cfg = StudyConfig.from_legacy(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            date_var="ds",
            unit_id_var="unit",
            treatment_ds_var="treat_ds",
        )
        self.assertEqual(cfg.treatment_ds, _ts("2024-01-04"))

    def test_from_legacy_treatment_ds_var_rejects_multiple_values(self) -> None:
        df_treated = _make_panel(["T1", "T2"], [])
        df_treated.loc[df_treated["unit"] == "T1", "treat_ds"] = _ts("2024-01-04")
        df_treated.loc[df_treated["unit"] == "T2", "treat_ds"] = _ts("2024-01-05")
        df_donor = _make_panel([], ["C1"]).assign(treat_ds=pd.NaT)
        with self.assertRaisesRegex(ValueError, "Only one unique value"):
            StudyConfig.from_legacy(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="y",
                date_var="ds",
                unit_id_var="unit",
                treatment_ds_var="treat_ds",
            )

    def test_from_legacy_requires_one_treatment_input(self) -> None:
        df_treated = _make_panel(["T1"], [])
        df_donor = _make_panel([], ["C1"])
        with self.assertRaisesRegex(ValueError, "exactly one"):
            StudyConfig.from_legacy(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="y",
                date_var="ds",
                unit_id_var="unit",
            )

    def test_from_legacy_invalid_treatment_ds_var_value_raises(self) -> None:
        """Invalid date-like values flow through `from_legacy` and surface
        via `StudyConfig.__post_init__`'s single coercion path."""
        df_treated = _make_panel(["T1"], []).assign(treat_ds="not-a-date")
        df_donor = _make_panel([], ["C1"]).assign(treat_ds=pd.NaT)
        with self.assertRaisesRegex(ValueError, "cannot be coerced to pd.Timestamp"):
            StudyConfig.from_legacy(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="y",
                date_var="ds",
                unit_id_var="unit",
                treatment_ds_var="treat_ds",
            )

    def test_from_legacy_all_nat_treatment_ds_var_rejected(self) -> None:
        """`nunique()` excludes NaT by default and `unique()[0]` would yield
        NaT, which silently passes the range check downstream. Closed by
        `from_legacy`'s `dropna().unique()` check (path-specific error) AND
        `StudyConfig.__post_init__`'s NaT defense (catches direct kwargs too).
        Verifies the from_legacy-specific message fires first."""
        df_treated = _make_panel(["T1"], []).assign(treat_ds=pd.NaT)
        df_donor = _make_panel([], ["C1"]).assign(treat_ds=pd.NaT)
        with self.assertRaisesRegex(ValueError, "entirely null"):
            StudyConfig.from_legacy(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="y",
                date_var="ds",
                unit_id_var="unit",
                treatment_ds_var="treat_ds",
            )

    def test_from_legacy_mixed_nat_and_real_value_works(self) -> None:
        """A column with some NaT rows and one real value is still valid:
        `dropna().unique()` picks the real value, whichever comes first in
        `unique()`."""
        df_treated = _make_panel(["T1", "T2"], [])
        # T1 has NaT, T2 has a real date; both treated by construction.
        df_treated.loc[df_treated["unit"] == "T1", "treat_ds"] = pd.NaT
        df_treated.loc[df_treated["unit"] == "T2", "treat_ds"] = _ts("2024-01-04")
        df_donor = _make_panel([], ["C1"]).assign(treat_ds=pd.NaT)
        cfg = StudyConfig.from_legacy(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            date_var="ds",
            unit_id_var="unit",
            treatment_ds_var="treat_ds",
        )
        self.assertEqual(cfg.treatment_ds, _ts("2024-01-04"))

    def test_from_legacy_rejects_both_treatment_inputs(self) -> None:
        df_treated = _make_panel(["T1"], []).assign(treat_ds=_ts("2024-01-04"))
        df_donor = _make_panel([], ["C1"]).assign(treat_ds=pd.NaT)
        with self.assertRaisesRegex(ValueError, "not both"):
            StudyConfig.from_legacy(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="y",
                date_var="ds",
                unit_id_var="unit",
                treatment_ds=_ts("2024-01-04"),
                treatment_ds_var="treat_ds",
            )


class StaggeredStudyConfigTest(TestCase):
    def test_construction_and_derived_units(self) -> None:
        rows = []
        for unit, treat_date in [
            ("T1", _ts("2024-01-05")),
            ("T2", _ts("2024-01-07")),
            ("C1", pd.NaT),
            ("C2", pd.NaT),
        ]:
            for t in range(10):
                rows.append(
                    {
                        "unit": unit,
                        "ds": pd.Timestamp("2024-01-01") + pd.Timedelta(days=t),
                        "treat_ds": treat_date,
                        "y": 1.0,
                    }
                )
        panel = pd.DataFrame(rows)
        cfg = StaggeredStudyConfig(
            panel=panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_ds_var="treat_ds",
        )
        self.assertEqual(set(cfg.treated_units), {"T1", "T2"})
        self.assertEqual(set(cfg.control_units), {"C1", "C2"})
        self.assertEqual(cfg.treatment_ds_var, "treat_ds")

    def test_to_legacy_returns_defensive_copy(self) -> None:
        """`to_legacy()` returns the panel as a single frame; mutating it must
        NOT mutate the config's panel (mirrors `to_legacy_split()`)."""
        rows = []
        for unit, treat_date in [("T1", _ts("2024-01-05")), ("C1", pd.NaT)]:
            for t in range(6):
                rows.append(
                    {
                        "unit": unit,
                        "ds": pd.Timestamp("2024-01-01") + pd.Timedelta(days=t),
                        "treat_ds": treat_date,
                        "y": 1.0,
                    }
                )
        panel = pd.DataFrame(rows)
        cfg = StaggeredStudyConfig(
            panel=panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_ds_var="treat_ds",
        )
        df = cfg.to_legacy()
        self.assertEqual(len(df), len(panel))
        self.assertEqual(set(df["unit"].unique()), {"T1", "C1"})
        df["y"] = 999.0
        self.assertFalse((cfg.panel["y"] == 999.0).any())


class CovariatesCoercionTest(TestCase):
    """`BaseStudyConfig.__post_init__` coerces `covariates` to tuple so the
    frozen-immutability and replace-aliasing invariants hold regardless of
    input type (list, tuple, generator, etc.). The annotation is strict so
    Pyre nudges first-party callers toward tuple literals, but runtime
    coercion is the safety net for dynamic callers (JSON deserialization,
    `**kwargs` spreads, tests building kwargs dicts).

    Note: `StudyConfig` instances are not hashable in any case because the
    `panel: pd.DataFrame` field makes the auto-generated `__hash__` raise."""

    def setUp(self) -> None:
        self.panel = _make_panel(["T1"], ["C1", "C2"])

    def _build(self, covariates: object) -> StudyConfig:
        return StudyConfig(
            panel=self.panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=_ts("2024-01-04"),
            # pyrefly: ignore [bad-argument-type]
            covariates=covariates,
        )

    def test_default_is_empty_tuple(self) -> None:
        cfg = StudyConfig(
            panel=self.panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=_ts("2024-01-04"),
        )
        self.assertEqual(cfg.covariates, ())
        self.assertIsInstance(cfg.covariates, tuple)

    def test_list_input_coerced_to_tuple(self) -> None:
        cfg = self._build(["x1", "x2"])
        self.assertEqual(cfg.covariates, ("x1", "x2"))
        self.assertIsInstance(cfg.covariates, tuple)

    def test_tuple_input_preserved(self) -> None:
        cfg = self._build(("x1",))
        self.assertEqual(cfg.covariates, ("x1",))
        self.assertIsInstance(cfg.covariates, tuple)

    def test_generator_input_coerced_to_tuple(self) -> None:
        cfg = self._build(s for s in ("x1", "x2"))
        self.assertEqual(cfg.covariates, ("x1", "x2"))
        self.assertIsInstance(cfg.covariates, tuple)

    def test_staggered_also_coerces(self) -> None:
        rows = []
        for unit, treat_date in [("T1", _ts("2024-01-05")), ("C1", pd.NaT)]:
            for t in range(5):
                rows.append(
                    {
                        "unit": unit,
                        "ds": pd.Timestamp("2024-01-01") + pd.Timedelta(days=t),
                        "treat_ds": treat_date,
                        "y": 1.0,
                        "x1": float(t),
                    }
                )
        panel = pd.DataFrame(rows)
        cfg = StaggeredStudyConfig(
            panel=panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_ds_var="treat_ds",
            covariates=["x1"],
        )
        self.assertEqual(cfg.covariates, ("x1",))
        self.assertIsInstance(cfg.covariates, tuple)


class TreatmentDsCoercionTest(TestCase):
    """`StudyConfig.__post_init__` coerces `treatment_ds` to `pd.Timestamp`
    regardless of input type, mirroring the legacy `fit()` boundary coercion.
    The annotation is strict
    (`pd.Timestamp`) so Pyre nudges first-party callers; runtime coercion
    catches dynamic callers passing strings, python `datetime` objects, etc."""

    def setUp(self) -> None:
        self.panel = _make_panel(["T1"], ["C1", "C2"], n_periods=10)

    def _build(self, treatment_ds: object) -> StudyConfig:
        return StudyConfig(
            panel=self.panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=treatment_ds,
        )

    def test_string_input_coerced(self) -> None:
        cfg = self._build("2024-01-05")
        self.assertIsInstance(cfg.treatment_ds, pd.Timestamp)
        self.assertEqual(cfg.treatment_ds, _ts("2024-01-05"))

    def test_python_datetime_input_coerced(self) -> None:
        import datetime as _dt

        cfg = self._build(_dt.datetime(2024, 1, 5))
        self.assertIsInstance(cfg.treatment_ds, pd.Timestamp)
        self.assertEqual(cfg.treatment_ds, _ts("2024-01-05"))

    def test_timestamp_input_preserved(self) -> None:
        cfg = self._build(_ts("2024-01-05"))
        self.assertIsInstance(cfg.treatment_ds, pd.Timestamp)
        self.assertEqual(cfg.treatment_ds, _ts("2024-01-05"))

    def test_nat_input_rejected(self) -> None:
        """`pd.NaT` is a subclass-like sentinel of `pd.Timestamp` whose
        comparisons against any timestamp always return False: without an
        explicit NaT guard, the downstream range check would pass silently
        and we'd produce an empty pre/post split."""
        with self.assertRaisesRegex(ValueError, "NaT/null after coercion"):
            self._build(pd.NaT)

    def test_none_input_rejected(self) -> None:
        """`pd.Timestamp(None)` also yields NaT: same trap, same fix."""
        with self.assertRaisesRegex(ValueError, "NaT/null after coercion"):
            self._build(None)


class StaggeredStudyConfigTreatmentDsVarTest(TestCase):
    """`StaggeredStudyConfig.__post_init__` validates that `treatment_ds_var`
    names a real column and coerces its values to datetime64. NaT (never-
    treated) is preserved. Invalid values raise rather than silently becoming
    NaT, since silent NaT would mistakenly mark units as never-treated."""

    def _panel(self, treat_col_values: list[object]) -> pd.DataFrame:
        rows = []
        for unit, treat_val in zip(["T1", "T2", "C1"], treat_col_values):
            for t in range(5):
                rows.append(
                    {
                        "unit": unit,
                        "ds": pd.Timestamp("2024-01-01") + pd.Timedelta(days=t),
                        "treat_ds": treat_val,
                        "y": 1.0,
                    }
                )
        return pd.DataFrame(rows)

    def test_string_column_coerced_to_datetime(self) -> None:
        panel = self._panel(["2024-01-05", "2024-01-07", None])
        cfg = StaggeredStudyConfig(
            panel=panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_ds_var="treat_ds",
        )
        self.assertTrue(
            pd.api.types.is_datetime64_any_dtype(cfg.panel["treat_ds"]),
            f"Expected datetime64 dtype, got {cfg.panel['treat_ds'].dtype}",
        )
        self.assertEqual(set(cfg.treated_units), {"T1", "T2"})
        self.assertEqual(set(cfg.control_units), {"C1"})

    def test_datetime_column_preserved(self) -> None:
        panel = self._panel([_ts("2024-01-05"), _ts("2024-01-07"), pd.NaT])
        cfg = StaggeredStudyConfig(
            panel=panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_ds_var="treat_ds",
        )
        self.assertTrue(pd.api.types.is_datetime64_any_dtype(cfg.panel["treat_ds"]))

    def test_missing_treatment_ds_var_column_raises(self) -> None:
        panel = self._panel([_ts("2024-01-05"), _ts("2024-01-07"), pd.NaT])
        with self.assertRaisesRegex(ValueError, "not a column in panel"):
            StaggeredStudyConfig(
                panel=panel,
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
                treatment_ds_var="does_not_exist",
            )

    def test_numeric_column_raises(self) -> None:
        panel = self._panel([2006.0, 2007.0, None])
        with self.assertRaisesRegex(TypeError, "holds numbers"):
            StaggeredStudyConfig(
                panel=panel,
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
                treatment_ds_var="treat_ds",
            )

    def test_numbers_stored_as_objects_raise(self) -> None:
        panel = self._panel([2006, 2007, None])
        panel["treat_ds"] = panel["treat_ds"].astype(object)
        with self.assertRaisesRegex(TypeError, "holds numbers"):
            StaggeredStudyConfig(
                panel=panel,
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
                treatment_ds_var="treat_ds",
            )

    def test_all_missing_column_reports_no_treated_unit(self) -> None:
        panel = self._panel([float("nan")] * 3)
        with self.assertRaisesRegex(ValueError, "No rows in panel where"):
            StaggeredStudyConfig(
                panel=panel,
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
                treatment_ds_var="treat_ds",
            )

    def test_invalid_column_values_raise(self) -> None:
        panel = self._panel(["not-a-date", "also-bad", None])
        with self.assertRaisesRegex(ValueError, "cannot be converted to Timestamp"):
            StaggeredStudyConfig(
                panel=panel,
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
                treatment_ds_var="treat_ds",
            )

    def test_caller_panel_not_mutated_by_coercion(self) -> None:
        """`assign` returns a copy: the caller's panel reference keeps its
        original (object-dtype) treat_ds column."""
        panel = self._panel(["2024-01-05", "2024-01-07", None])
        original_dtype = panel["treat_ds"].dtype
        _ = StaggeredStudyConfig(
            panel=panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_ds_var="treat_ds",
        )
        self.assertEqual(panel["treat_ds"].dtype, original_dtype)

    def test_no_treated_units_rejected(self) -> None:
        """All units have NaT for treatment_ds_var → no treated unit."""
        panel = self._panel([pd.NaT, pd.NaT, pd.NaT])
        with self.assertRaisesRegex(ValueError, "at least one treated unit"):
            StaggeredStudyConfig(
                panel=panel,
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
                treatment_ds_var="treat_ds",
            )

    def test_no_donor_units_rejected(self) -> None:
        """All units have a treatment date → no never-treated donor."""
        panel = self._panel([_ts("2024-01-05"), _ts("2024-01-07"), _ts("2024-01-09")])
        with self.assertRaisesRegex(ValueError, "never-treated donor unit"):
            StaggeredStudyConfig(
                panel=panel,
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
                treatment_ds_var="treat_ds",
            )

    def test_covariate_collision_with_treatment_ds_var_rejected(self) -> None:
        panel = self._panel([_ts("2024-01-05"), _ts("2024-01-07"), pd.NaT])
        with self.assertRaisesRegex(
            ValueError, "cannot include the same column as `treatment_ds_var`"
        ):
            StaggeredStudyConfig(
                panel=panel,
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
                treatment_ds_var="treat_ds",
                covariates=["treat_ds"],
            )
