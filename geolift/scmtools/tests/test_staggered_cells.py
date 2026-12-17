# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from dataclasses import replace
from typing import Any, cast
from unittest import TestCase

import pandas as pd

from ..configs import StaggeredCellConfig, StaggeredCells, StaggeredStudyConfig


def _ts(value: str) -> pd.Timestamp:
    return cast(pd.Timestamp, pd.Timestamp(value))


def _panel(
    assignments: dict[str, pd.Timestamp | None] | None = None,
) -> pd.DataFrame:
    assignments = assignments or {
        "T1": _ts("2024-01-05"),
        "T2": _ts("2024-01-05"),
        "T3": _ts("2024-01-07"),
        "C1": None,
        "C2": None,
        "C3": None,
        "C4": None,
    }
    rows: list[dict[str, object]] = []
    for unit, treatment_ds in assignments.items():
        for offset in range(10):
            rows.append(
                {
                    "unit": unit,
                    "ds": _ts("2024-01-01") + pd.Timedelta(days=offset),
                    "first_treat": treatment_ds,
                    "outcome": float(offset),
                }
            )
    return pd.DataFrame(rows)


def _study(
    assignments: dict[str, pd.Timestamp | None] | None = None,
) -> StaggeredStudyConfig:
    return StaggeredStudyConfig(
        panel=_panel(assignments),
        outcome_var="outcome",
        unit_id_var="unit",
        date_var="ds",
        treatment_ds_var="first_treat",
    )


def _valid_cells() -> StaggeredCells:
    return StaggeredCells(
        cells=(
            StaggeredCellConfig(
                treated_units=("T1", "T2"),
                donor_units=("C1", "C2", "C3"),
                post_end_ds=_ts("2024-01-09"),
            ),
            StaggeredCellConfig(
                treated_units=("T3",),
                donor_units=("C2", "C3", "C4"),
                post_end_ds=_ts("2024-01-09"),
            ),
        ),
    )


class StaggeredCellConfigTest(TestCase):
    def test_date_selections_are_sorted_immutable_snapshots(self) -> None:
        pre = [_ts("2024-01-03"), _ts("2024-01-01")]
        cell = StaggeredCellConfig(
            treated_units=("T1",),
            donor_units=("C1",),
            pre_dates=pre,
            post_dates=[_ts("2024-01-07"), _ts("2024-01-05")],
        )
        pre.append(_ts("2024-01-04"))
        self.assertEqual(cell.pre_dates, (_ts("2024-01-01"), _ts("2024-01-03")))
        self.assertEqual(cell.post_dates, (_ts("2024-01-05"), _ts("2024-01-07")))

    def test_rejects_empty_duplicate_null_and_scalar_date_selections(self) -> None:
        cell = StaggeredCellConfig(treated_units=("T1",), donor_units=("C1",))
        cases = (
            ([], ValueError, "non-empty"),
            ([_ts("2024-01-01")] * 2, ValueError, "unique dates"),
            ([pd.NaT], ValueError, "NaT/null"),
            (["invalid"], ValueError, "cannot be coerced"),
            ("2024-01-01", TypeError, "sequence of dates"),
        )
        for name in ("pre_dates", "post_dates"):
            for values, error, pattern in cases:
                with (
                    self.subTest(name=name, values=values),
                    self.assertRaisesRegex(error, pattern),
                ):
                    replace(cell, **{name: cast(Any, values)})

    def test_normalizes_sequences_to_tuples(self) -> None:
        cell = StaggeredCellConfig(
            treated_units=["T1"],
            donor_units=["C1", "C2"],
            post_end_ds=_ts("2024-01-09"),
        )
        self.assertEqual(cell.treated_units, ("T1",))
        self.assertEqual(cell.donor_units, ("C1", "C2"))

    def test_rejects_empty_duplicate_and_overlapping_units(self) -> None:
        cases = (
            (
                {"treated_units": (), "donor_units": ("C1",)},
                "treated_units.*at least one",
            ),
            (
                {"treated_units": ("T1",), "donor_units": ()},
                "donor_units.*at least one",
            ),
            (
                {"treated_units": ("T1", "T1"), "donor_units": ("C1",)},
                "treated_units.*duplicate",
            ),
            (
                {
                    "treated_units": ("T1",),
                    "donor_units": ("C1", "C1"),
                },
                "donor_units.*duplicate",
            ),
            (
                {
                    "treated_units": ("T1",),
                    "donor_units": ("T1", "C1"),
                },
                "cannot appear.*donor pool",
            ),
        )
        for kwargs, pattern in cases:
            with (
                self.subTest(pattern=pattern),
                self.assertRaisesRegex(ValueError, pattern),
            ):
                # pyrefly: ignore [bad-argument-type]
                StaggeredCellConfig(**kwargs)

    def test_rejects_nat_post_end(self) -> None:
        with self.assertRaisesRegex(ValueError, "post_end_ds.*NaT"):
            StaggeredCellConfig(
                treated_units=("T1",),
                donor_units=("C1",),
                # pyrefly: ignore [bad-argument-type]
                post_end_ds=pd.NaT,
            )


class StaggeredStudyTreatmentDateContractTest(TestCase):
    def test_rejects_two_treatment_dates_within_one_unit(self) -> None:
        panel = _panel()
        mask = (panel["unit"] == "T1") & (panel["ds"] == _ts("2024-01-03"))
        panel.loc[mask, "first_treat"] = _ts("2024-01-06")
        with self.assertRaisesRegex(ValueError, "constant within each unit"):
            StaggeredStudyConfig(
                panel=panel,
                outcome_var="outcome",
                unit_id_var="unit",
                date_var="ds",
                treatment_ds_var="first_treat",
            )

    def test_rejects_mixed_null_and_treatment_date_within_one_unit(self) -> None:
        panel = _panel()
        mask = (panel["unit"] == "T1") & (panel["ds"] == _ts("2024-01-03"))
        panel.loc[mask, "first_treat"] = pd.NaT
        with self.assertRaisesRegex(ValueError, "constant within each unit"):
            StaggeredStudyConfig(
                panel=panel,
                outcome_var="outcome",
                unit_id_var="unit",
                date_var="ds",
                treatment_ds_var="first_treat",
            )

    def test_exposes_one_date_or_none_per_unit(self) -> None:
        dates = _study().unit_treatment_dates
        self.assertEqual(dates["T1"], _ts("2024-01-05"))
        self.assertIsNone(dates["C1"])


class StaggeredCellsFactoryTest(TestCase):
    def test_factories_group_by_both_selected_windows(self) -> None:
        study = _study()
        pre = {
            unit: [_ts("2024-01-01"), _ts("2024-01-03")] for unit in study.treated_units
        }
        post = {
            unit: [_ts("2024-01-07"), _ts("2024-01-09")] for unit in study.treated_units
        }
        for field in ("pre_dates", "post_dates"):
            for common in (True, False):
                with self.subTest(field=field, common=common):
                    selections = {"pre_dates": dict(pre), "post_dates": dict(post)}
                    selections[field]["T2"] = (
                        [_ts("2024-01-01"), _ts("2024-01-02")]
                        if field == "pre_dates"
                        else [_ts("2024-01-08"), _ts("2024-01-09")]
                    )
                    cells = (
                        StaggeredCells.common_pool(study=study, **selections)
                        if common
                        else StaggeredCells.from_donor_pools(
                            study=study,
                            donor_pools={
                                unit: study.control_units
                                for unit in study.treated_units
                            },
                            **selections,
                        )
                    )
                    self.assertEqual(
                        [c.treated_units for c in cells],
                        [("T1",), ("T2",), ("T3",)],
                    )
        merged = StaggeredCells.common_pool(study=study, pre_dates=pre, post_dates=post)
        self.assertEqual(merged.cells[0].treated_units, ("T1", "T2"))

    def test_factory_date_maps_require_exact_treated_keys(self) -> None:
        for name in ("pre_dates", "post_dates"):
            kwargs: dict[str, Any] = {name: {"T1": [_ts("2024-01-01")]}}
            with (
                self.subTest(name=name),
                self.assertRaisesRegex(ValueError, name + ".*exactly one entry"),
            ):
                StaggeredCells.common_pool(study=_study(), **kwargs)

    def test_post_dates_cannot_be_combined_with_post_periods(self) -> None:
        study = _study()
        with self.assertRaisesRegex(ValueError, "post_dates.*post_periods.*not both"):
            StaggeredCells.common_pool(
                study=study,
                post_periods=2,
                post_dates={unit: [_ts("2024-01-09")] for unit in study.treated_units},
            )

    def test_common_pool_builds_one_cell_per_adoption_cohort(self) -> None:
        study = _study()
        cells = StaggeredCells.common_pool(study=study)
        self.assertEqual(len(cells), 2)
        first, second = cells
        self.assertEqual(first.treated_units, ("T1", "T2"))
        self.assertEqual(second.treated_units, ("T3",))
        self.assertEqual(set(first.donor_units), set(study.control_units))
        self.assertTrue(all(cell.post_end_ds is None for cell in cells))

    def test_common_pool_can_require_equal_post_periods(self) -> None:
        study = _study()
        cells = StaggeredCells.common_pool(study=study, post_periods=3)
        post_end_by_adoption = {
            study.unit_treatment_dates[cell.treated_units[0]]: cell.post_end_ds
            for cell in cells
        }
        self.assertEqual(
            post_end_by_adoption,
            {
                _ts("2024-01-05"): _ts("2024-01-07"),
                _ts("2024-01-07"): _ts("2024-01-09"),
            },
        )

    def test_post_periods_uses_observed_dates_not_calendar_arithmetic(self) -> None:
        panel = _panel()
        panel = panel[panel["ds"] != _ts("2024-01-06")]
        study = StaggeredStudyConfig(
            panel=panel,
            outcome_var="outcome",
            unit_id_var="unit",
            date_var="ds",
            treatment_ds_var="first_treat",
        )
        cells = StaggeredCells.common_pool(study=study, post_periods=2)
        post_end_by_adoption = {
            study.unit_treatment_dates[cell.treated_units[0]]: cell.post_end_ds
            for cell in cells
        }
        self.assertEqual(post_end_by_adoption[_ts("2024-01-05")], _ts("2024-01-07"))

    def test_post_periods_requires_full_horizon_for_every_cohort(self) -> None:
        with self.assertRaisesRegex(
            ValueError,
            "post_periods=5.*2024-01-07.*4 available",
        ):
            StaggeredCells.common_pool(study=_study(), post_periods=5)

    def test_post_periods_must_be_a_positive_integer(self) -> None:
        for value, error, pattern in (
            (0, ValueError, "at least 1"),
            (False, TypeError, "positive int or None"),
            (1.5, TypeError, "positive int or None"),
        ):
            with self.subTest(value=value), self.assertRaisesRegex(error, pattern):
                # pyrefly: ignore [bad-argument-type]
                StaggeredCells.common_pool(study=_study(), post_periods=value)

    def test_donor_pools_merge_identical_canonical_cells(self) -> None:
        study = _study()
        cells = StaggeredCells.from_donor_pools(
            study=study,
            donor_pools={
                "T1": ("C2", "C1"),
                "T2": ("C1", "C2"),
                "T3": ("C2", "C3"),
            },
        )
        self.assertEqual(len(cells), 2)
        first, second = cells
        self.assertEqual(first.treated_units, ("T1", "T2"))
        self.assertEqual(first.donor_units, ("C1", "C2"))
        self.assertEqual(second.treated_units, ("T3",))

    def test_donor_pools_apply_equal_post_periods(self) -> None:
        study = _study()
        cells = StaggeredCells.from_donor_pools(
            study=study,
            donor_pools={
                "T1": ("C1", "C2"),
                "T2": ("C1", "C2"),
                "T3": ("C2", "C3"),
            },
            post_periods=2,
        )
        self.assertEqual(
            [cell.post_end_ds for cell in cells],
            [_ts("2024-01-06"), _ts("2024-01-08")],
        )

    def test_donor_pools_require_exact_treated_unit_keys(self) -> None:
        study = _study()
        with self.assertRaisesRegex(ValueError, "exactly one entry.*missing=.*T3"):
            StaggeredCells.from_donor_pools(
                study=study,
                donor_pools={
                    "T1": ("C1", "C2"),
                    "T2": ("C1", "C2"),
                    "not_treated": ("C1", "C2"),
                },
            )


class StaggeredCellsValidationTest(TestCase):
    def test_date_selections_must_be_observed_and_on_the_correct_side(self) -> None:
        cases = (
            ("pre_dates", [_ts("2023-12-31")], "observed dates"),
            ("pre_dates", [_ts("2024-01-05")], "before adoption_ds"),
            ("post_dates", [_ts("2024-01-04")], "between adoption_ds and post_end_ds"),
            ("post_dates", [_ts("2024-01-10")], "between adoption_ds and post_end_ds"),
            ("post_dates", [_ts("2024-01-11")], "observed dates"),
        )
        for name, dates, pattern in cases:
            cells = _valid_cells()
            first, second = cells
            updates: dict[str, Any] = {name: dates}
            with (
                self.subTest(name=name, dates=dates),
                self.assertRaisesRegex(ValueError, pattern),
            ):
                replace(
                    cells,
                    cells=(replace(first, **updates), second),
                ).validate_for(_study())

    def test_explicit_full_windows_are_canonical_with_defaults(self) -> None:
        study = _study()
        cells = StaggeredCells(
            cells=(
                StaggeredCellConfig(treated_units=("T1",), donor_units=("C1", "C2")),
                StaggeredCellConfig(
                    treated_units=("T2",),
                    donor_units=("C2", "C1"),
                    pre_dates=tuple(study._unique_dates[:4]),
                    post_dates=tuple(study._unique_dates[4:]),
                ),
                StaggeredCellConfig(treated_units=("T3",), donor_units=("C2", "C3")),
            )
        )
        with self.assertRaisesRegex(ValueError, "merge them.*canonical cell"):
            cells.validate_for(study)

    def test_valid_explicit_cells_return_themselves(self) -> None:
        cells = _valid_cells()
        self.assertIs(cells.validate_for(_study()), cells)

    def test_rejects_duplicate_treated_assignment(self) -> None:
        with self.assertRaisesRegex(ValueError, "appears in cells 0 and 1"):
            StaggeredCells(
                cells=(
                    StaggeredCellConfig(treated_units=("T1",), donor_units=("C1",)),
                    StaggeredCellConfig(treated_units=("T1",), donor_units=("C2",)),
                ),
            )

    def test_rejects_incomplete_treated_partition(self) -> None:
        cells = StaggeredCells(
            cells=(
                StaggeredCellConfig(
                    treated_units=("T1", "T2"),
                    donor_units=("C1", "C2"),
                ),
            ),
        )
        with self.assertRaisesRegex(ValueError, "partition.*missing=.*T3"):
            cells.validate_for(_study())

    def test_rejects_mixed_adoption_dates_in_one_cell(self) -> None:
        cells = StaggeredCells(
            cells=(
                StaggeredCellConfig(
                    treated_units=("T1", "T3"),
                    donor_units=("C1", "C2"),
                ),
                StaggeredCellConfig(treated_units=("T2",), donor_units=("C2", "C3")),
            ),
        )
        with self.assertRaisesRegex(ValueError, "share one non-null adoption date"):
            cells.validate_for(_study())

    def test_rejects_treated_or_unknown_donors(self) -> None:
        for donors, pattern in (
            (("T3", "C1"), "must be never treated.*T3"),
            (("C1", "unknown"), "belong to the study.*unknown"),
        ):
            with (
                self.subTest(donors=donors),
                self.assertRaisesRegex(ValueError, pattern),
            ):
                StaggeredCells(
                    cells=(
                        StaggeredCellConfig(
                            treated_units=("T1", "T2"),
                            donor_units=donors,
                        ),
                        StaggeredCellConfig(
                            treated_units=("T3",),
                            donor_units=("C2", "C3"),
                        ),
                    ),
                ).validate_for(_study())

    def test_rejects_invalid_windows(self) -> None:
        cases = (
            (_ts("2024-01-04"), "adoption_ds <= post_end_ds"),
            (_ts("2024-01-11"), "post_end_ds <= panel_end"),
        )
        for post_end, pattern in cases:
            with (
                self.subTest(pattern=pattern),
                self.assertRaisesRegex(ValueError, pattern),
            ):
                StaggeredCells(
                    cells=(
                        StaggeredCellConfig(
                            treated_units=("T1", "T2"),
                            donor_units=("C1", "C2"),
                            post_end_ds=post_end,
                        ),
                        StaggeredCellConfig(
                            treated_units=("T3",),
                            donor_units=("C2", "C3"),
                            post_end_ds=_ts("2024-01-09"),
                        ),
                    ),
                ).validate_for(_study())

    def test_rejects_split_of_one_canonical_cell(self) -> None:
        cells = StaggeredCells(
            cells=(
                StaggeredCellConfig(treated_units=("T1",), donor_units=("C1", "C2")),
                StaggeredCellConfig(treated_units=("T2",), donor_units=("C2", "C1")),
                StaggeredCellConfig(treated_units=("T3",), donor_units=("C2", "C3")),
            ),
        )
        with self.assertRaisesRegex(ValueError, "merge them.*canonical cell"):
            cells.validate_for(_study())
