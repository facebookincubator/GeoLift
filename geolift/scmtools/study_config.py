# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Fixed-start study configuration: `StudyConfig`, the `BaseStudyConfig` fields it
shares with staggered studies, and the `AggregationState` and `AggregationMethod`
enums."""

from __future__ import annotations

import warnings
from collections.abc import Sequence
from dataclasses import dataclass, field
from enum import Enum
from functools import cached_property
from typing import Any, cast

import numpy as np
import pandas as pd

from .exceptions import _boundary, SCMToolsWarning
from .utils.constants import COL_TREATED


class AggregationState(Enum):
    """How a `StudyConfig` arrived at its current shape.

    Attributes:
        NATIVE_SINGLE: One treated unit from the input panel.
        NATIVE_MULTI: Several treated units, never collapsed.
        AGGREGATED: `aggregation_method` collapsed several treated units
            into one synthetic unit; with one treated unit nothing is
            collapsed and the state is `NATIVE_SINGLE`.
    """

    NATIVE_SINGLE = "native_single"
    NATIVE_MULTI = "native_multi"
    AGGREGATED = "aggregated"


class AggregationMethod(Enum):
    """Treated-unit collapse strategy for `StudyConfig.aggregation_method`.

    Constructors accept either a member (`AggregationMethod.MEAN`) or the
    string value (`"mean"`); strings are coerced at the dataclass boundary.

    Attributes:
        MEAN: Per-period mean of treated outcomes and covariates. Keeps the
            synthetic unit on the donors' scale, so the simplex stays inside
            the donor convex hull.
        SUM: Per-period sum; preserves totals. Donor outcomes and covariates
            are multiplied by the number of treated units (`donor_scale`), so
            the fit equals the MEAN fit with every amount multiplied by that
            number.
    """

    MEAN = "mean"
    SUM = "sum"

    def donor_scale(self, n_treated: int) -> int:
        """Factor that puts each donor on the aggregated arm's scale: the
        summed arm carries `n_treated` copies of every movement the units
        share, each donor one."""
        return n_treated if self is AggregationMethod.SUM else 1


def _coerce_timestamp(value: Any, *, field_name: str) -> pd.Timestamp:
    """Coerce a date-like config value and reject NaT."""
    try:
        coerced = pd.Timestamp(value)
    except (TypeError, ValueError) as e:
        raise ValueError(
            f"`{field_name}` value {value!r} cannot be coerced to pd.Timestamp: {e}."
        ) from e
    # pyrefly: ignore[invalid-argument]
    if pd.isna(coerced):
        raise ValueError(f"`{field_name}` cannot be NaT/null.")
    return cast(pd.Timestamp, coerced)


def _evenly_spaced(dates: pd.DatetimeIndex) -> bool:
    """Whether `dates` has a frequency `pd.infer_freq` names, or steps a fixed
    number of calendar months on a fixed day, such as monthly on the 15th."""
    if len(dates) < 3:
        return True
    with warnings.catch_warnings():
        # pandas 3 warns here with a deprecation callers cannot act on.
        warnings.simplefilter("ignore", DeprecationWarning)
        if pd.infer_freq(dates) is not None:
            return True
    parts = pd.Series(dates).dt
    steps = np.diff(parts.year * 12 + parts.month)
    return bool((steps > 0).all() and (steps == steps[0]).all()) and bool(
        (parts.day == parts.day.iloc[0]).all()
    )


def _as_float64_if_numeric(column: pd.Series) -> pd.Series:
    """`column` as float64 when it has a numeric dtype or is an `object` column whose
    values are all real numbers (bools included); otherwise, such as labels or numeric
    strings, unchanged."""
    numbers = (int, float, np.integer, np.floating, np.bool_)
    if pd.api.types.is_numeric_dtype(column) or (
        column.dtype == object and all(isinstance(v, numbers) for v in column)
    ):
        return column.astype("float64")
    return column


def _holds_numbers(column: pd.Series) -> bool:
    """Whether a date column holds numbers, by dtype or, for an object column, by
    value; pandas would read them as nanoseconds since 1970."""
    if not column.notna().any():
        return False
    if pd.api.types.is_numeric_dtype(column):
        return True
    return pd.api.types.infer_dtype(column, skipna=True) in {
        "integer",
        "floating",
        "decimal",
        "mixed-integer",
        "mixed-integer-float",
    }


@dataclass(frozen=True, kw_only=True)
class BaseStudyConfig:
    """Fields shared by every study configuration.

    Attributes:
        panel: Long-format panel, one row per unit and date, copied at
            construction; the role and covariate columns must be non-null.
            The outcome and numeric covariates, `object` columns of numbers
            included, are stored as float64, so nullable dtypes such as
            `Float64` and `Int64` are accepted.
        outcome_var: Numeric, finite outcome column.
        unit_id_var: Unit ID column; IDs must not be bool.
        date_var: Date column of datetime64 values (pandas Timestamps) or date
            strings, which are parsed; the panel needs at least two dates.
            Numeric columns, including Unix times, raise because their unit is
            ambiguous; convert them first, e.g. `pd.to_datetime(df[col],
            unit="s")` for Unix seconds.
        covariates: Covariate columns, stored deduplicated as a tuple.
        zero_fill: Fill an absent unit-date with a zero outcome; covariates are
            never filled. Without it, `StudyConfig` raises at construction and
            `StaggeredSDIDModel` at fit; `StaggeredDIDModel` fits an unbalanced
            panel as given either way.
    """

    panel: pd.DataFrame
    outcome_var: str
    unit_id_var: str
    date_var: str
    covariates: Sequence[str] = ()
    zero_fill: bool = False

    @cached_property
    def _unique_dates(self) -> pd.DatetimeIndex:
        """Sorted unique values of `panel[date_var]`. First read after date
        strings are parsed; aggregation keeps the date set."""
        return pd.DatetimeIndex(sorted(self.panel[self.date_var].unique()))

    def _validate_column_types(self) -> None:
        """Reject non-numeric, complex or infinite outcomes, numeric dates and bool
        unit IDs, and parse date strings into timestamps."""
        outcome = self.panel[self.outcome_var]
        dtypes = pd.api.types
        if (
            not dtypes.is_numeric_dtype(outcome)
            or dtypes.is_bool_dtype(outcome)
            or dtypes.is_complex_dtype(outcome)
        ):
            raise TypeError(
                f"`outcome_var` column {self.outcome_var!r} must be numeric; got "
                f"{outcome.dtype}."
            )
        if np.isinf(outcome.to_numpy(dtype=float, na_value=np.nan)).any():
            raise ValueError(
                f"`outcome_var` column {self.outcome_var!r} contains infinite values."
            )
        dates = self.panel[self.date_var]
        if _holds_numbers(dates):
            raise TypeError(
                f"`date_var` column {self.date_var!r} holds numbers, whose unit is "
                "ambiguous (pandas would read them as nanoseconds since 1970); "
                'convert it first, e.g. pd.to_datetime(df[col], unit="s") for Unix '
                'seconds, or pd.to_datetime(df[col].astype(str), format="%Y") for '
                'years or format="%Y%m%d".'
            )
        if not pd.api.types.is_datetime64_any_dtype(dates):
            try:
                self.panel[self.date_var] = pd.to_datetime(dates)
            except (TypeError, ValueError) as e:
                raise ValueError(
                    f"`date_var` column {self.date_var!r} cannot be parsed as "
                    f"dates: {e}"
                ) from e
        ids = self.panel[self.unit_id_var].dropna().unique()
        if any(isinstance(unit, (bool, np.bool_)) for unit in ids):
            raise TypeError(f"unit IDs in {self.unit_id_var!r} must not be bool.")

    def __post_init__(self) -> None:
        if not isinstance(self.panel, pd.DataFrame):
            raise TypeError(
                f"`panel` must be a DataFrame; got {type(self.panel).__name__}."
            )
        object.__setattr__(self, "panel", self.panel.copy())
        # A deduplicated tuple: immutable, hashable, first-occurrence order.
        object.__setattr__(self, "covariates", tuple(dict.fromkeys(self.covariates)))

        if len(self.panel) == 0:
            raise ValueError("`panel` is empty; cannot construct a study.")

        cols = set(self.panel.columns)
        for field_name, value in (
            ("outcome_var", self.outcome_var),
            ("unit_id_var", self.unit_id_var),
            ("date_var", self.date_var),
        ):
            if value not in cols:
                raise ValueError(
                    f"`{field_name}` {value!r} is not a column in panel; "
                    f"available columns: {sorted(cols)}"
                )

        missing_covariates = [cov for cov in self.covariates if cov not in cols]
        if missing_covariates:
            raise ValueError(
                f"`covariates` references columns not in panel: {missing_covariates}; "
                f"available columns: {sorted(cols)}"
            )

        # A covariate naming a role column would overwrite that column when
        # covariates are stacked.
        reserved = {
            "outcome_var": self.outcome_var,
            "unit_id_var": self.unit_id_var,
            "date_var": self.date_var,
        }
        collisions = {
            field: value
            for field, value in reserved.items()
            if value in self.covariates
        }
        if collisions:
            raise ValueError(
                f"`covariates` cannot include the same column as another field: {collisions}."
            )

        self._validate_column_types()
        # `treatment_var` is checked in `StudyConfig`: `StaggeredStudyConfig`'s
        # `treatment_ds_var` is null for never-treated units.
        na_check_cols = [
            self.outcome_var,
            self.date_var,
            self.unit_id_var,
            *self.covariates,
        ]
        na_cols = [c for c in na_check_cols if self.panel[c].isna().any()]
        if na_cols:
            raise ValueError(
                f"`panel` contains NaN values in required columns {na_cols}; "
                "all of outcome_var, date_var, unit_id_var, and every covariate "
                "must be non-null on every row."
            )
        # Nullable extension dtypes (`Float64`, `Int64`) break the weight solvers, and
        # so do `object` columns of numbers.
        for c in dict.fromkeys((self.outcome_var, *self.covariates)):
            self.panel[c] = _as_float64_if_numeric(self.panel[c])
        if len(self._unique_dates) < 2:
            raise ValueError(
                f"`panel` has {len(self._unique_dates)} unique value(s) in "
                f"{self.date_var!r}; need at least 2 time periods to define a "
                "pre/post split."
            )
        if not _evenly_spaced(self._unique_dates):
            warnings.warn(
                f"`panel` dates in {self.date_var!r} are unevenly spaced, e.g. a "
                "date is missing for every unit. Periods count observed dates, so "
                "each gap counts as one period.",
                SCMToolsWarning,
                stacklevel=4,
            )


@_boundary
@dataclass(frozen=True, kw_only=True)
class StudyConfig(BaseStudyConfig):
    """Fixed-start study: every treated unit shares one `treatment_ds`.

    If `aggregation_method` is set and there are several treated units, the
    treated rows are collapsed at construction into one synthetic unit named
    "agg_treated"; users do not need to pre-aggregate. Aggregation enables
    inference methods that operate on a single treated residual series
    (conformal; the residual-based Efron/Tukey and jackknife+ flavors of
    jackknife). It does NOT enable `SDIDModel`'s Algorithm 3 jackknife, which
    requires `N_treated >= 2` and runs on multi-treated panels natively, so
    aggregating makes it inapplicable.

    Used by `SCModel`, `SDIDModel`, `DIDModel` and `Mean2Model`. For staggered
    studies (per-unit treatment dates), use `StaggeredStudyConfig` instead.

    Attributes:
        panel: Long-format panel, one row per unit and date. An absent
            unit-date raises unless `zero_fill`; aggregation is applied after.
        outcome_var: Numeric, finite outcome column.
        unit_id_var: Unit ID column; IDs must not be bool.
        date_var: Date column of datetime64 values (pandas Timestamps) or date
            strings, which are parsed. Numeric columns, including Unix times,
            raise; convert them first, e.g. `pd.to_datetime(df[col], unit="s")`.
        covariates: Covariate columns, stored deduplicated as a tuple.
        zero_fill: Fill an absent unit-date with a zero outcome instead of
            raising; covariates are never filled.
        treatment_var: Binary {0, 1} column, constant within each unit; 1 marks
            treated units. Both sides must be non-empty.
        treatment_ds: First treated date, after the panel's first date and no
            later than its last; coerced to `pd.Timestamp`.
        aggregation_method: `AggregationMethod` member or its string value
            ("mean" / "sum"), stored as the member; None keeps treated units
            separate.
        n_treated_before_aggregation: Treated-unit count before aggregation,
            e.g. to scale a mean back to a total. Derived, not an argument.
        zero_filled_cells: Unit-dates this construction filled with a zero
            outcome; a study rebuilt from an already filled panel reports 0.
            Derived, not an argument.

    Examples:
        >>> import pandas as pd
        >>> from geolift.scmtools import StudyConfig
        >>> from geolift.scmtools.datasets import load_abadie_et_al_2010
        >>> df = load_abadie_et_al_2010()
        >>> df["year"] = pd.to_datetime(df["year"].astype(str), format="%Y")
        >>> df["treated"] = df["california"].astype(int)
        >>> study = StudyConfig(
        ...     panel=df,
        ...     outcome_var="cigsale",
        ...     unit_id_var="statename",
        ...     date_var="year",
        ...     treatment_var="treated",
        ...     treatment_ds="1989-01-01",
        ... )
        >>> study.treated_units, len(study.control_units)
        (('California',), 38)
        >>> len(study.pre_periods), len(study.post_periods)
        (19, 12)
    """

    treatment_var: str
    treatment_ds: pd.Timestamp
    aggregation_method: AggregationMethod | str | None = None
    n_treated_before_aggregation: int = field(init=False, default=0)
    zero_filled_cells: int = field(init=False, default=0)

    def __post_init__(self) -> None:
        super().__post_init__()
        self._coerce_treatment_ds()
        self._coerce_aggregation_method()
        self._validate_treatment_var_column()
        self._complete_zero_grid()
        treated_mask = self._compute_treated_mask()
        self._validate_treatment_assignment(treated_mask)
        self._validate_treatment_ds_in_range()
        self._record_n_treated_before_aggregation(treated_mask)
        self._maybe_apply_aggregation()

    def _complete_zero_grid(self) -> None:
        """Raise on absent `(unit, date)` rows, or with `zero_fill` fill them
        with a zero outcome.

        Must precede `_maybe_apply_aggregation`: the treated mean is taken over the
        units present at each date, so a sparse treated unit would be averaged out
        of its assumed zero with no way to recover it. See `complete_zero_grid`."""
        # Local import: `utils.data_prep` pulls in scipy, and `configs` is
        # imported by everything.
        from .utils.data_prep import complete_zero_grid

        panel, n_imputed = complete_zero_grid(
            self.panel,
            dates=pd.Index(self.panel[self.date_var].unique()).sort_values(),
            outcome_var=self.outcome_var,
            date_var=self.date_var,
            unit_id_var=self.unit_id_var,
            covariates=list(self.covariates or []),
            unit_constant_cols=[self.treatment_var],
            zero_fill=self.zero_fill,
            warn=False,
        )
        if n_imputed:
            object.__setattr__(self, "panel", panel)
            object.__setattr__(self, "zero_filled_cells", n_imputed)

    def _coerce_aggregation_method(self) -> None:
        """Coerce string inputs (`"mean"` / `"sum"`) to `AggregationMethod`
        members at the boundary. After this runs, `self.aggregation_method`
        is always either an `AggregationMethod` member or `None`."""
        method = self.aggregation_method
        if method is None or isinstance(method, AggregationMethod):
            return
        try:
            coerced = AggregationMethod(method)
        except ValueError as e:
            valid = [m.value for m in AggregationMethod]
            raise ValueError(
                f"`aggregation_method` must be one of {valid} (or an "
                f"`AggregationMethod` member), got {method!r}."
            ) from e
        object.__setattr__(self, "aggregation_method", coerced)

    def _record_n_treated_before_aggregation(self, treated_mask: pd.Series) -> None:
        """Capture the pre-aggregation treated-unit count. Must run BEFORE
        `_maybe_apply_aggregation` since that step replaces multi-treated
        rows with a single `agg_treated` row."""
        n = int(self.panel.loc[treated_mask, self.unit_id_var].nunique())
        object.__setattr__(self, "n_treated_before_aggregation", n)

    def _coerce_treatment_ds(self) -> None:
        """Coerce `treatment_ds` to `pd.Timestamp`; strings and `datetime`
        objects are accepted."""
        if not isinstance(self.treatment_ds, pd.Timestamp):
            try:
                coerced = pd.Timestamp(self.treatment_ds)
            except (ValueError, TypeError) as e:
                raise ValueError(
                    f"`treatment_ds` value {self.treatment_ds!r} cannot be coerced "
                    f"to pd.Timestamp: {e}. Pass a date-like value."
                ) from e
            object.__setattr__(self, "treatment_ds", coerced)
        # `pd.Timestamp(pd.NaT)` is NaT and passes the isinstance check, and a
        # NaT would pass the range check and leave the pre/post split empty.
        if pd.isna(self.treatment_ds):
            raise ValueError(
                "`treatment_ds` is NaT/null after coercion; pass a valid "
                "date-like value. (Common cause: `from_legacy(treatment_ds_var=col)` "
                "where `col` contains no non-null values, so no treated unit has "
                "a treatment date set.)"
            )

    def _validate_treatment_var_column(self) -> None:
        """Validate the `treatment_var` column: present, NaN-free, strict
        `{0, 1}` values, constant within each unit, and not also listed as a
        covariate."""
        if self.treatment_var not in self.panel.columns:
            raise ValueError(
                f"`treatment_var` {self.treatment_var!r} is not a column in panel; "
                f"available columns: {list(self.panel.columns)}"
            )
        if self.panel[self.treatment_var].isna().any():
            raise ValueError(
                f"`treatment_var` column {self.treatment_var!r} contains NaN values; "
                "NaN rows would silently be classified as donors via the `!= 1` "
                "logic. Set the column explicitly to 0 for donor rows."
            )
        # Strict {0, 1}: a third value is an error, not a silent donor.
        invalid_values = sorted(
            v for v in self.panel[self.treatment_var].unique() if v not in (0, 1)
        )
        if invalid_values:
            raise ValueError(
                f"`treatment_var` column {self.treatment_var!r} must contain only "
                f"the values {{0, 1}}; found {invalid_values}."
            )
        n_values = self.panel.groupby(self.unit_id_var)[self.treatment_var].nunique()
        varying = n_values.index[n_values > 1].tolist()
        if varying:
            raise ValueError(
                f"`treatment_var` column {self.treatment_var!r} changes within "
                f"unit(s) {varying[:3]}; it marks treated units, so it must be "
                "constant per unit. For a 0-before / 1-after indicator, pass a "
                "per-unit flag and set `treatment_ds` instead."
            )
        if self.treatment_var in self.covariates:
            raise ValueError(
                f"`covariates` cannot include the same column as `treatment_var` "
                f"({self.treatment_var!r})."
            )

    def _validate_treatment_assignment(self, treated_mask: pd.Series) -> None:
        """Validate that treated and donor sides are both non-empty. No
        shared-date check: `_complete_zero_grid` has already given every unit
        every date."""
        if not treated_mask.any():
            raise ValueError(
                f"No rows in panel where {self.treatment_var!r} == 1; "
                "expected binary {0, 1} convention for treatment assignment."
            )
        if not (~treated_mask).any():
            raise ValueError(
                f"No donor (control) rows in panel where {self.treatment_var!r} != 1; "
                "need both treated and donor units to fit a synthetic control."
            )

    def _validate_treatment_ds_in_range(self) -> None:
        """Validate that `treatment_ds` falls strictly inside the panel date
        range, so both pre- and post-periods are non-empty."""
        t_min, t_max = self._unique_dates.min(), self._unique_dates.max()
        if self.treatment_ds <= t_min or self.treatment_ds > t_max:
            raise ValueError(
                f"`treatment_ds` ({self.treatment_ds}) must be strictly within "
                f"panel date range ({t_min}, {t_max}]; the pre-period or post-period "
                "would be empty."
            )

    def _maybe_apply_aggregation(self) -> None:
        """Collapse the treated rows into one `agg_treated` unit per period
        when `aggregation_method` is set and there is more than one treated
        unit."""
        if self.aggregation_method is None:
            return
        if self.n_treated_before_aggregation > 1:
            object.__setattr__(self, "panel", self._aggregate_panel())

    def _aggregate_panel(self) -> pd.DataFrame:
        """Collapse treated rows into one synthetic unit per time period."""
        treated_mask = self._compute_treated_mask()
        treated_panel = self.panel[treated_mask]
        control_panel = self.panel[~treated_mask]

        # `_coerce_aggregation_method` has already made this a member.
        method = cast(AggregationMethod, self.aggregation_method)
        agg_cols = [self.outcome_var, *self.covariates]
        agg_treated = (
            treated_panel.groupby(self.date_var)[agg_cols]
            .agg(method.value)
            .reset_index()
        )
        agg_treated[self.unit_id_var] = "agg_treated"
        agg_treated[self.treatment_var] = 1

        # Without this a summed arm is fitted against donors a fraction of
        # its size, and any shared trend biases the effect.
        scale = method.donor_scale(self.n_treated_before_aggregation)
        if scale != 1:
            control_panel = control_panel.copy()
            control_panel[agg_cols] = control_panel[agg_cols] * scale

        return pd.concat([control_panel, agg_treated], ignore_index=True)

    def _compute_treated_mask(self) -> pd.Series:
        """Treated mask against the current `self.panel`. Construction uses
        this rather than the cached `_treated_mask`, because aggregation
        replaces the panel."""
        return self.panel[self.treatment_var] == 1

    @cached_property
    def _treated_mask(self) -> pd.Series:
        """Cached treated-row mask aligned to `panel.index`; the panel does not
        change after construction."""
        return self._compute_treated_mask()

    @cached_property
    def treated_units(self) -> tuple[str, ...]:
        """IDs of the treated units ("agg_treated" after aggregation)."""
        return tuple(
            self.panel.loc[self._treated_mask, self.unit_id_var].unique().tolist()
        )

    @cached_property
    def control_units(self) -> tuple[str, ...]:
        """IDs of the donor units."""
        return tuple(
            self.panel.loc[~self._treated_mask, self.unit_id_var].unique().tolist()
        )

    @cached_property
    def state(self) -> AggregationState:
        """How the study arrived at its current shape."""
        if (
            self.aggregation_method is not None
            and self.n_treated_before_aggregation > 1
        ):
            return AggregationState.AGGREGATED
        if len(self.treated_units) == 1:
            return AggregationState.NATIVE_SINGLE
        return AggregationState.NATIVE_MULTI

    @cached_property
    def has_scalar_treated(self) -> bool:
        """Whether single-treated-series inference is valid for this study.

        Covers conformal and the residual-based Efron/Tukey and jackknife+
        flavors of jackknife. It does not cover `SDIDModel`'s Algorithm 3
        jackknife, which needs `N_treated >= 2`, so jackknife callers must
        still check their own formula.
        """
        return self.state in (
            AggregationState.NATIVE_SINGLE,
            AggregationState.AGGREGATED,
        )

    @cached_property
    def pre_periods(self) -> pd.DatetimeIndex:
        """Panel dates before `treatment_ds`."""
        return self._unique_dates[self._unique_dates < self.treatment_ds]

    @cached_property
    def post_periods(self) -> pd.DatetimeIndex:
        """Panel dates on or after `treatment_ds`."""
        return self._unique_dates[self._unique_dates >= self.treatment_ds]

    @cached_property
    def panel_start_ds(self) -> pd.Timestamp:
        """The earliest date in `panel`."""
        return cast(pd.Timestamp, self._unique_dates[0])

    @cached_property
    def panel_end_ds(self) -> pd.Timestamp:
        """The latest date in `panel`."""
        return cast(pd.Timestamp, self._unique_dates[-1])

    def to_legacy_split(self) -> tuple[pd.DataFrame, pd.DataFrame]:
        """Splits `panel` into treated and donor frames.

        The frames are copies, so utilities that mutate their input in place
        leave `panel` unchanged.

        Returns:
            `(df_treated, df_donor)` long-format frames.
        """
        df_treated = self.panel[self._treated_mask].copy()
        df_donor = self.panel[~self._treated_mask].copy()
        return df_treated, df_donor

    @classmethod
    def from_legacy(
        cls,
        df_treated: pd.DataFrame,
        df_donor: pd.DataFrame,
        outcome_var: str,
        date_var: str,
        unit_id_var: str,
        treatment_ds: pd.Timestamp | None = None,
        treatment_ds_var: str | None = None,
        covariates: list[str] | None = None,
        aggregation_method: AggregationMethod | str | None = None,
        zero_fill: bool = False,
    ) -> "StudyConfig":
        """Builds a `StudyConfig` from separate treated and donor frames.

        Concatenates the two frames into a single panel with an added binary
        treatment column (named via `COL_TREATED`): 1 for `df_treated` rows,
        0 for `df_donor` rows. Exactly one of `treatment_ds` and
        `treatment_ds_var` must be given.

        Args:
            df_treated: Long-format rows of the treated units.
            df_donor: Long-format rows of the donor units.
            outcome_var: Outcome column.
            date_var: Date column.
            unit_id_var: Unit ID column.
            treatment_ds: Treatment start date.
            treatment_ds_var: Column of `df_treated` whose single non-null
                value is the treatment date.
            covariates: Covariate columns.
            aggregation_method: As in `StudyConfig`.
            zero_fill: As in `StudyConfig`.

        Returns:
            The study.

        Raises:
            ValueError: Neither or both of `treatment_ds` and
                `treatment_ds_var` are given, or `treatment_ds_var` is entirely
                null or holds more than one date.
        """
        if treatment_ds is None and treatment_ds_var is None:
            raise ValueError(
                "Must specify exactly one of `treatment_ds` or `treatment_ds_var`."
            )
        if treatment_ds is not None and treatment_ds_var is not None:
            raise ValueError(
                "Specify exactly one of `treatment_ds` or `treatment_ds_var`, not both."
            )
        if treatment_ds_var is not None:
            # `dropna()` first, so an all-null column is caught below.
            distinct = df_treated[treatment_ds_var].dropna().unique()
            if len(distinct) == 0:
                raise ValueError(
                    f"Column {treatment_ds_var!r} in df_treated is entirely null; "
                    "cannot infer a treatment date. Pass `treatment_ds` directly, "
                    "or verify the column has valid date values for treated units."
                )
            if len(distinct) > 1:
                raise ValueError(
                    f"Only one unique value is allowed for {treatment_ds_var!r}; "
                    "use `StaggeredStudyConfig` for per-unit treatment dates."
                )
            # Extract raw value; `StudyConfig.__post_init__` coerces to
            # `pd.Timestamp` and surfaces a clear error on invalid values.
            treatment_ds = distinct[0]

        df_t = df_treated.assign(**{COL_TREATED: 1})
        df_d = df_donor.assign(**{COL_TREATED: 0})
        panel = pd.concat([df_t, df_d], ignore_index=True)

        return cls(
            panel=panel,
            outcome_var=outcome_var,
            unit_id_var=unit_id_var,
            date_var=date_var,
            treatment_var=COL_TREATED,
            treatment_ds=cast(pd.Timestamp, treatment_ds),
            covariates=tuple(covariates or ()),
            aggregation_method=aggregation_method,
            zero_fill=zero_fill,
        )
