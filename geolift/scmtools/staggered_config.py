# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Staggered-treatment study configuration: `StaggeredStudyConfig` for studies with
per-unit treatment dates, and `StaggeredCellConfig` and `StaggeredCells`, the
reusable donor-cell layout for staggered estimators."""

from __future__ import annotations

from collections.abc import Hashable, Iterator, Mapping, Sequence
from dataclasses import dataclass, replace
from functools import cached_property
from typing import cast

import numpy as np
import pandas as pd

from .exceptions import _boundary
from .study_config import _coerce_timestamp, _holds_numbers, BaseStudyConfig


@_boundary
@dataclass(frozen=True, kw_only=True)
class StaggeredStudyConfig(BaseStudyConfig):
    """Staggered-treatment study: per-unit treatment dates carried in a panel column.

    Attributes:
        panel: Long-format panel, one row per unit and date; the role and
            covariate columns must be non-null.
        outcome_var: Numeric, finite outcome column.
        unit_id_var: Unit ID column; IDs must not be bool.
        date_var: Date column of datetime64 values (pandas Timestamps) or date
            strings, which are parsed; the panel needs at least two dates.
            Numeric columns, including Unix times, raise because their unit is
            ambiguous; convert them first, e.g. `pd.to_datetime(df[col],
            unit="s")` for Unix seconds.
        covariates: Covariate columns, stored deduplicated as a tuple.
        zero_fill: Fill an absent unit-date with a zero outcome; without it,
            `StaggeredSDIDModel` raises at fit. `StaggeredDIDModel` fits an
            unbalanced panel as given either way.
        treatment_ds_var: Column holding the unit's treatment date, or null for
            never-treated units; constant within a unit and coerced to
            datetime. Numeric columns raise, as for `date_var`. The staggered
            models read it from this config.
    """

    treatment_ds_var: str

    def __post_init__(self) -> None:
        # Checked before `super()`: the column is null for never-treated units,
        # so the base NaN check would otherwise raise a misleading error first.
        # `covariates` is not yet a tuple here.
        if self.treatment_ds_var in tuple(self.covariates):
            raise ValueError(
                f"`covariates` cannot include the same column as `treatment_ds_var` "
                f"({self.treatment_ds_var!r})."
            )
        super().__post_init__()  # coerces `covariates` to tuple
        duplicated = self.panel.duplicated([self.unit_id_var, self.date_var])
        if duplicated.any():
            units = self.panel.loc[duplicated, self.unit_id_var].unique().tolist()
            raise ValueError(
                f"`panel` has duplicate ({self.unit_id_var!r}, {self.date_var!r}) "
                f"rows; it needs one row per unit and date. Units: "
                f"{sorted(units, key=str)}."
            )
        if self.treatment_ds_var not in self.panel.columns:
            raise ValueError(
                f"`treatment_ds_var` {self.treatment_ds_var!r} is not a column "
                f"in panel; available columns: {list(self.panel.columns)}"
            )
        col = self.panel[self.treatment_ds_var]
        if _holds_numbers(col):
            raise TypeError(
                f"`treatment_ds_var` column {self.treatment_ds_var!r} holds numbers, "
                "whose unit is ambiguous (pandas would read them as nanoseconds "
                'since 1970); convert it first, e.g. pd.to_datetime(df[col], unit="s") '
                'for Unix seconds, or pd.to_datetime(df[col].astype(str), format="%Y") '
                "for years."
            )
        # Coerce the per-unit treatment-date column to datetime64 if it isn't
        # already. NaT (never-treated) is preserved; invalid values raise.
        if not pd.api.types.is_datetime64_any_dtype(col):
            try:
                coerced = pd.to_datetime(col, errors="raise")
            except (ValueError, TypeError) as e:
                raise ValueError(
                    f"Column {self.treatment_ds_var!r} contains values that "
                    f"cannot be converted to Timestamp: {e}"
                ) from e
            self.panel[self.treatment_ds_var] = coerced

        self._validate_unit_treatment_dates()

        # Treated = unit has a non-null treatment date; donor = unit's treatment
        # date is NaT throughout the panel. Both sets must be non-empty.
        treated_mask = self.panel[self.treatment_ds_var].notna()
        if not treated_mask.any():
            raise ValueError(
                f"No rows in panel where {self.treatment_ds_var!r} is non-null; "
                "staggered study needs at least one treated unit with a treatment date."
            )
        if not (~treated_mask).any():
            raise ValueError(
                f"No rows in panel where {self.treatment_ds_var!r} is null; "
                "staggered study needs at least one never-treated donor unit."
            )

    def _validate_unit_treatment_dates(self) -> None:
        """Require one constant treatment date, or all-NaT, within each unit."""
        inconsistent: list[str] = []
        for unit, group in self.panel.groupby(self.unit_id_var, sort=False):
            values = group[self.treatment_ds_var]
            non_null = values.dropna().unique()
            if len(non_null) > 1 or (len(non_null) == 1 and values.isna().any()):
                inconsistent.append(str(unit))
        if inconsistent:
            raise ValueError(
                f"Column {self.treatment_ds_var!r} must be constant within each "
                "unit (one treatment date or all null); inconsistent units: "
                f"{inconsistent}."
            )

    @cached_property
    def unit_treatment_dates(self) -> dict[str, pd.Timestamp | None]:
        """Each unit's treatment date, None for never-treated units."""
        result: dict[str, pd.Timestamp | None] = {}
        for unit, group in self.panel.groupby(self.unit_id_var, sort=False):
            values = group[self.treatment_ds_var].dropna().unique()
            result[cast(str, unit)] = (
                None
                if len(values) == 0
                else cast(pd.Timestamp, pd.Timestamp(values[0]))
            )
        return result

    @property
    def _rows_by_unit(self) -> dict[Hashable, np.ndarray]:
        """Positional panel rows per unit, rebuilt when the panel's row index changes."""
        index, rows = self.__dict__.get("_rows_by_unit_cache", (None, {}))
        if index is not self.panel.index:
            index = self.panel.index
            rows = self.panel.groupby(self.unit_id_var, sort=False).indices
            self.__dict__["_rows_by_unit_cache"] = (index, rows)
        return rows

    @cached_property
    def treated_units(self) -> tuple[str, ...]:
        """IDs of the units with a treatment date, by adoption date then ID as
        str, so the panel's row order does not matter."""
        dates = self.unit_treatment_dates
        return tuple(
            sorted(
                (unit for unit, date in dates.items() if date is not None),
                key=lambda unit: (dates[unit], str(unit)),
            )
        )

    @cached_property
    def control_units(self) -> tuple[str, ...]:
        """IDs of the never-treated units."""
        control_mask = self.panel[self.treatment_ds_var].isna()
        return tuple(self.panel.loc[control_mask, self.unit_id_var].unique().tolist())

    def to_legacy(self) -> pd.DataFrame:
        """Returns the study as the single frame `StaggeredDIDModel.fit` takes.

        The panel carries per-unit treatment dates in `treatment_ds_var`, with
        no fixed `treatment_ds` and no treated/donor split, so this is one frame,
        not a pair.

        Returns:
            A copy of `panel`, since the staggered pipeline sorts and reindexes
            in place.
        """
        return self.panel.copy()


@_boundary
@dataclass(frozen=True, kw_only=True)
class StaggeredCellConfig:
    """One canonical cell in a staggered cell layout.

    Attributes:
        treated_units: Treated unit IDs, stored as a tuple; non-empty and
            unique.
        donor_units: Donor unit IDs, stored as a tuple; non-empty, unique and
            disjoint from `treated_units`.
        post_end_ds: Last post-period date, inclusive; None uses the panel's
            last date.
        pre_dates: Observed dates selected before adoption, stored sorted;
            None uses every date before adoption.
        post_dates: Observed dates selected from adoption on, stored sorted;
            None uses every date from adoption through `post_end_ds`.
    """

    treated_units: Sequence[str]
    donor_units: Sequence[str]
    post_end_ds: pd.Timestamp | None = None
    pre_dates: Sequence[pd.Timestamp] | None = None
    post_dates: Sequence[pd.Timestamp] | None = None

    def __post_init__(self) -> None:
        if isinstance(self.treated_units, (str, bytes)):
            raise TypeError(
                "`treated_units` must be a sequence of unit IDs, not a string."
            )
        if isinstance(self.donor_units, (str, bytes)):
            raise TypeError(
                "`donor_units` must be a sequence of unit IDs, not a string."
            )

        treated = tuple(self.treated_units)
        donors = tuple(self.donor_units)
        if not treated:
            raise ValueError("`treated_units` must contain at least one unit.")
        if not donors:
            raise ValueError("`donor_units` must contain at least one unit.")
        if len(set(treated)) != len(treated):
            raise ValueError("`treated_units` contains duplicate unit IDs.")
        if len(set(donors)) != len(donors):
            raise ValueError("`donor_units` contains duplicate unit IDs.")
        overlap = set(treated) & set(donors)
        if overlap:
            raise ValueError(
                "Treated units cannot appear in the same cell's donor pool; "
                f"overlap: {sorted(overlap, key=str)}."
            )
        object.__setattr__(self, "treated_units", treated)
        object.__setattr__(self, "donor_units", donors)
        if self.post_end_ds is not None:
            object.__setattr__(
                self,
                "post_end_ds",
                _coerce_timestamp(self.post_end_ds, field_name="post_end_ds"),
            )
        for name in ("pre_dates", "post_dates"):
            object.__setattr__(
                self, name, self._normalize_dates(getattr(self, name), name=name)
            )

    @staticmethod
    def _normalize_dates(
        values: Sequence[pd.Timestamp] | None, *, name: str
    ) -> tuple[pd.Timestamp, ...] | None:
        if values is None:
            return None
        if isinstance(values, (str, bytes)):
            raise TypeError(f"`{name}` must be a sequence of dates.")
        dates = tuple(_coerce_timestamp(v, field_name=name) for v in values)
        if not dates or len(set(dates)) != len(dates):
            raise ValueError(f"`{name}` must be non-empty and contain unique dates.")
        return tuple(sorted(dates))

    def resolve_dates(
        self, *, adoption_ds: pd.Timestamp, dates: pd.DatetimeIndex
    ) -> tuple[pd.DatetimeIndex, pd.DatetimeIndex]:
        """Resolves the cell's observed pre and post dates.

        Args:
            adoption_ds: The cell's adoption date.
            dates: The panel's unique dates, ascending.

        Returns:
            `(pre, post)` dates; `post` respects the inclusive `post_end_ds`.

        Raises:
            ValueError: `post_end_ds` falls outside `[adoption_ds, dates[-1]]`, or
                a selection is empty, not in `dates`, or on the wrong side of
                adoption.
        """
        post_end = self.post_end_ds or dates[-1]
        if post_end < adoption_ds or post_end > dates[-1]:
            raise ValueError("Cell needs adoption_ds <= post_end_ds <= panel_end.")
        pre = (
            dates[dates < adoption_ds]
            if self.pre_dates is None
            else pd.DatetimeIndex(self.pre_dates)
        )
        post = (
            dates[(dates >= adoption_ds) & (dates <= post_end)]
            if self.post_dates is None
            else pd.DatetimeIndex(self.post_dates)
        )
        for name, selected in (("pre_dates", pre), ("post_dates", post)):
            if selected.empty or not selected.isin(dates).all():
                raise ValueError(f"`{name}` must select observed dates in the panel.")
        if not (pre < adoption_ds).all():
            raise ValueError("`pre_dates` must be before adoption_ds.")
        if not ((post >= adoption_ds) & (post <= post_end)).all():
            raise ValueError(
                "`post_dates` must lie between adoption_ds and post_end_ds."
            )
        return pre, post


@_boundary
@dataclass(frozen=True, kw_only=True)
class StaggeredCells:
    """Reusable donor-cell layout for staggered estimators.

    `validate_for` binds the immutable cells to a `StaggeredStudyConfig` and
    enforces the mathematical partition, permanent-donor, and canonical-cell
    contracts. The factories return already-validated cells. Iterating yields
    the cells; `len` counts them.

    Attributes:
        cells: The cells, stored as a tuple; their treated sets must be
            disjoint.
    """

    cells: Sequence[StaggeredCellConfig]

    def __post_init__(self) -> None:
        cells = tuple(self.cells)
        if not cells:
            raise ValueError("`cells` must contain at least one staggered cell.")
        if any(not isinstance(cell, StaggeredCellConfig) for cell in cells):
            raise TypeError("Every item in `cells` must be a StaggeredCellConfig.")
        owners: dict[str, int] = {}
        for index, cell in enumerate(cells):
            for unit in cell.treated_units:
                if unit in owners:
                    raise ValueError(
                        f"Treated unit {unit!r} appears in cells "
                        f"{owners[unit]} and {index}; treated sets must be disjoint."
                    )
                owners[unit] = index
        object.__setattr__(self, "cells", cells)

    def __iter__(self) -> Iterator[StaggeredCellConfig]:
        return iter(self.cells)

    def __len__(self) -> int:
        return len(self.cells)

    def _validate_treated_partition(self, study: StaggeredStudyConfig) -> None:
        expected_treated = set(study.treated_units)
        actual_treated = {unit for cell in self.cells for unit in cell.treated_units}
        missing = sorted(expected_treated - actual_treated, key=str)
        unknown = sorted(actual_treated - expected_treated, key=str)
        if missing or unknown:
            raise ValueError(
                "Staggered cells must partition the study's treated units; "
                f"missing={missing}, unknown={unknown}."
            )

    @staticmethod
    def _validate_unit_maps(
        study: StaggeredStudyConfig,
        maps: Mapping[str, Mapping[str, object] | None],
    ) -> None:
        expected = set(study.treated_units)
        for name, values in maps.items():
            if values is None:
                continue
            missing = sorted(expected - set(values), key=str)
            unknown = sorted(set(values) - expected, key=str)
            if missing or unknown:
                raise ValueError(
                    f"`{name}` must have exactly one entry per treated unit; "
                    f"missing={missing}, unknown={unknown}."
                )

    @staticmethod
    def _adoption_ds_for_cell(
        *,
        cell: StaggeredCellConfig,
        index: int,
        unit_dates: Mapping[str, pd.Timestamp | None],
    ) -> pd.Timestamp:
        adoption_dates = {unit_dates[unit] for unit in cell.treated_units}
        if len(adoption_dates) != 1 or None in adoption_dates:
            raise ValueError(
                f"Cell {index} treated units must share one non-null adoption date; "
                f"got {sorted(adoption_dates, key=str)}."
            )
        return cast(pd.Timestamp, next(iter(adoption_dates)))

    def _validate_donors(
        self,
        *,
        cell: StaggeredCellConfig,
        index: int,
        unit_dates: Mapping[str, pd.Timestamp | None],
    ) -> None:
        unknown = sorted(set(cell.donor_units) - set(unit_dates), key=str)
        if unknown:
            raise ValueError(
                f"Cell {index} donor units must belong to the study; "
                f"unknown units: {unknown}."
            )
        nonpermanent = sorted(
            (unit for unit in cell.donor_units if unit_dates[unit] is not None),
            key=str,
        )
        if nonpermanent:
            raise ValueError(
                f"Cell {index} donor units must be never treated; "
                f"invalid units: {nonpermanent}."
            )

    def validate_for(self, study: StaggeredStudyConfig) -> "StaggeredCells":
        """Validates these cells against a staggered study.

        Args:
            study: The study the cells will run on.

        Returns:
            These cells, or a copy with each unit ID replaced by the equal panel
            ID when one differs in type (an int ID naming a float panel ID).

        Raises:
            ValueError: The cells do not partition the study's treated units, a
                cell's treated units lack one shared adoption date, a donor is
                unknown or ever treated, a cell's dates are invalid, or two
                cells share adoption date, donors and selected dates.
        """
        panel_ids = {unit: unit for unit in study.unit_treatment_dates}

        def canonical(units: Sequence[str]) -> list[str]:
            return [panel_ids.get(unit, unit) for unit in units]

        cells = self
        if any(
            type(panel_ids.get(unit, unit)) is not type(unit)
            for cell in self.cells
            for unit in (*cell.treated_units, *cell.donor_units)
        ):
            cells = replace(
                self,
                cells=[
                    replace(
                        cell,
                        treated_units=canonical(cell.treated_units),
                        donor_units=canonical(cell.donor_units),
                    )
                    for cell in self.cells
                ],
            )
        cells._validate(study)
        return cells

    def _validate(self, study: StaggeredStudyConfig) -> None:
        self._validate_treated_partition(study)
        unit_dates = study.unit_treatment_dates
        dates = pd.DatetimeIndex(study._unique_dates)
        canonical_owners: dict[
            tuple[
                pd.Timestamp,
                frozenset[str],
                tuple[pd.Timestamp, ...],
                tuple[pd.Timestamp, ...],
            ],
            int,
        ] = {}

        for index, cell in enumerate(self.cells):
            adoption_ds = self._adoption_ds_for_cell(
                cell=cell, index=index, unit_dates=unit_dates
            )
            pre, post = cell.resolve_dates(adoption_ds=adoption_ds, dates=dates)
            self._validate_donors(
                cell=cell,
                index=index,
                unit_dates=unit_dates,
            )

            key = (
                adoption_ds,
                frozenset(cell.donor_units),
                tuple(pre),
                tuple(post),
            )
            if key in canonical_owners:
                raise ValueError(
                    f"Cells {canonical_owners[key]} and {index} have the same "
                    "adoption date, donor pool, and selected dates; merge them into one "
                    "canonical cell."
                )
            canonical_owners[key] = index

    @classmethod
    def common_pool(
        cls,
        *,
        study: StaggeredStudyConfig,
        donor_units: Sequence[str] | None = None,
        post_periods: int | None = None,
        pre_dates: Mapping[str, Sequence[pd.Timestamp]] | None = None,
        post_dates: Mapping[str, Sequence[pd.Timestamp]] | None = None,
    ) -> "StaggeredCells":
        """Builds cells that all share one donor pool.

        Treated units are grouped by adoption and selected dates.

        Args:
            study: The staggered study.
            donor_units: The shared donors; None uses the study's never-treated
                units.
            post_periods: Observed post dates per cohort, counted from adoption;
                None runs through the panel's last date.
            pre_dates: Pre-period dates per treated unit.
            post_dates: Post-period dates per treated unit; an alternative to
                `post_periods`.

        Returns:
            The validated cells.
        """
        donors = study.control_units if donor_units is None else donor_units
        return cls.from_donor_pools(
            study=study,
            donor_pools={unit: donors for unit in study.treated_units},
            post_periods=post_periods,
            pre_dates=pre_dates,
            post_dates=post_dates,
        )

    @staticmethod
    def _post_ends_by_adoption(
        study: StaggeredStudyConfig,
        post_periods: int | None,
    ) -> dict[pd.Timestamp, pd.Timestamp]:
        if post_periods is None:
            return {}
        if isinstance(post_periods, bool) or not isinstance(post_periods, int):
            raise TypeError("`post_periods` must be a positive int or None.")
        if post_periods < 1:
            raise ValueError("`post_periods` must be at least 1.")

        dates = pd.DatetimeIndex(study._unique_dates)
        adoption_dates = sorted(
            {
                cast(pd.Timestamp, adoption_ds)
                for adoption_ds in study.unit_treatment_dates.values()
                if adoption_ds is not None
            }
        )
        post_ends: dict[pd.Timestamp, pd.Timestamp] = {}
        insufficient: list[str] = []
        for adoption_ds in adoption_dates:
            eligible = dates[dates >= adoption_ds]
            if len(eligible) < post_periods:
                insufficient.append(
                    f"{adoption_ds:%Y-%m-%d} ({len(eligible)} available)"
                )
                continue
            post_ends[adoption_ds] = cast(pd.Timestamp, eligible[post_periods - 1])
        if insufficient:
            raise ValueError(
                f"`post_periods={post_periods}` requires that many observed "
                "post periods for every cohort; insufficient cohorts: "
                f"{insufficient}."
            )
        return post_ends

    @classmethod
    def from_donor_pools(
        cls,
        *,
        study: StaggeredStudyConfig,
        donor_pools: Mapping[str, Sequence[str]],
        post_periods: int | None = None,
        pre_dates: Mapping[str, Sequence[pd.Timestamp]] | None = None,
        post_dates: Mapping[str, Sequence[pd.Timestamp]] | None = None,
    ) -> "StaggeredCells":
        """Builds cells from each treated unit's donor pool.

        Treated units are grouped by adoption, donors, and resolved pre/post
        dates.

        Args:
            study: The staggered study.
            donor_pools: Donor IDs per treated unit.
            post_periods: Observed post dates per cohort, counted from adoption;
                None runs through the panel's last date.
            pre_dates: Pre-period dates per treated unit.
            post_dates: Post-period dates per treated unit; an alternative to
                `post_periods`.

        Returns:
            The validated cells.

        Raises:
            ValueError: A map lacks exactly one entry per treated unit, both
                `post_dates` and `post_periods` are given, `post_periods` is
                below 1 or exceeds a cohort's post dates, or the cells fail
                `validate_for`.
            TypeError: `post_periods` is not an int.
        """
        cls._validate_unit_maps(
            study,
            {
                "donor_pools": donor_pools,
                "pre_dates": pre_dates,
                "post_dates": post_dates,
            },
        )
        if post_dates is not None and post_periods is not None:
            raise ValueError("Use `post_dates` or `post_periods`, not both.")

        post_ends = cls._post_ends_by_adoption(study, post_periods)
        grouped: dict[
            tuple[
                pd.Timestamp,
                tuple[str, ...],
                tuple[pd.Timestamp, ...],
                tuple[pd.Timestamp, ...],
            ],
            tuple[StaggeredCellConfig, list[str]],
        ] = {}
        unit_dates = study.unit_treatment_dates
        for unit in study.treated_units:
            adoption_ds = cast(pd.Timestamp, unit_dates[unit])
            singleton = StaggeredCellConfig(
                treated_units=(unit,),
                donor_units=donor_pools[unit],
                post_end_ds=post_ends.get(adoption_ds),
                pre_dates=None if pre_dates is None else pre_dates[unit],
                post_dates=None if post_dates is None else post_dates[unit],
            )
            donors = tuple(sorted(singleton.donor_units, key=str))
            pre, post = singleton.resolve_dates(
                adoption_ds=adoption_ds, dates=study._unique_dates
            )
            key = (adoption_ds, donors, tuple(pre), tuple(post))
            grouped.setdefault(key, (singleton, []))[1].append(unit)

        cells = tuple(
            replace(cell, treated_units=tuple(treated), donor_units=key[1])
            for key, (cell, treated) in grouped.items()
        )
        return cls(cells=cells).validate_for(study)
