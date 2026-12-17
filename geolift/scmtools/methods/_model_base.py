# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""`SCMToolsModel`, the base class of every SCMTools model, and the
`fit(study=...)` mixin."""

import warnings
from collections.abc import Callable, Mapping
from contextlib import contextmanager
from dataclasses import dataclass
from types import ModuleType
from typing import Any, cast, ClassVar, Generator, Self, TypeVar

import pandas as pd

from ..configs import (
    _MODEL_DEFAULT,
    _PLOT_BASE_DEFAULTS,
    ModelConfig,
    PLOT_STYLES,
    resolve_model_config,
    StudyConfig,
)
from ..study_config import _as_float64_if_numeric, AggregationMethod
from ..utils import plot_text, plots, plots_geolift
from ..utils.constants import CITails
from ..utils.data_prep import complete_zero_grid
from ..utils.parallel import single_threaded_blas
from ..utils.plots import prep_date
from .fit_result import FitResult


def plot_module(style: str | None = None) -> ModuleType:
    """The `utils` module that draws `style`: `plots` for "classic" (None),
    `plots_geolift` for "geolift".

    Raises:
        ValueError: `style` is not one of `PLOT_STYLES`.
    """
    resolved = _PLOT_BASE_DEFAULTS["style"] if style is None else style
    if resolved not in PLOT_STYLES:
        raise ValueError(f"`style` must be one of {PLOT_STYLES}; got {resolved!r}.")
    return plots if resolved == "classic" else plots_geolift


def _object_numbers_as_float64(df: pd.DataFrame, covariates: list[str]) -> pd.DataFrame:
    """`df` with each `object` covariate column of real numbers as float64, as
    `StudyConfig` stores it; other columns, such as labels, unchanged."""
    columns = [
        c
        for c in dict.fromkeys(covariates)
        if c in df.columns and isinstance(df[c], pd.Series) and df[c].dtype == object
    ]
    if not columns:
        return df
    df = df.copy()
    for c in columns:
        df[c] = _as_float64_if_numeric(df[c])
    return df


_T = TypeVar("_T")

try:
    # Optional usage logging and engine switch, absent from the external package.
    # pyrefly: ignore[missing-import]
    from ..internal.engine import model_class, routed  # @manual

    # pyrefly: ignore[missing-import]
    from ..internal.telemetry import log_scmtools_usage  # @manual
except ModuleNotFoundError as error:
    # Only the internal modules may be missing; anything else is a real error.
    _internal = f"{__name__.rsplit('.', 2)[0]}.internal"
    if error.name not in (_internal, f"{_internal}.engine", f"{_internal}.telemetry"):
        raise

    def log_scmtools_usage(model_name: str, engine: str = "python") -> None:
        return None

    def model_class(cls: type[_T]) -> type[_T]:
        return cls

    def routed(name: str, result: object = None) -> Callable[..., Any] | None:
        return None


def _restore(cls: type[_T]) -> _T:
    # Allocates `cls` without `SCMToolsModel.__new__`, so the switch does not run.
    return object.__new__(cls)


def own_model(cls: type[_T], /, *args: Any, **kwargs: Any) -> _T:
    """`cls(*args, **kwargs)` as SCMTools' own model whatever `SCMTOOLS_ENGINE` says.

    A model builds its parts (cells, base learners, backdating refits) with it, so a
    model running on SCMTools, such as a caller's subclass, runs on it throughout.
    """
    model = _restore(cls)
    model.__init__(*args, **kwargs)
    return model


@dataclass(frozen=True, kw_only=True)
class _CollateSpec:
    """Per-model knobs consumed by `FitResult.to_frame`."""

    # Rename main_results[KEY_ESTIMATED_EFFECTS] column to COL_ESTIMATE. Also
    # gates the analogous rename on the backdating block (the two always agree
    # in practice: SC/SDID rename for CI alignment, DID/Mean2 keep TREATED_COL).
    rename_main_to_estimate: bool
    # Concat self.cis_for_main_effects after the main block.
    include_main_cis: bool
    # `(*_results-attr-name, column-prefix)` pairs for optional summary blocks.
    optional_summary_sources: tuple[tuple[str, str], ...]
    # `(col_name, attr_name)` pairs inserted at the front, in positional order
    # (entry 0 → col index 0, entry 1 → col index 1, ...).
    leading_scalar_cols: tuple[tuple[str, str], ...]
    # Column name for the treated-label slot when `treated_label` is provided.
    treated_label_col: str


class _StudyFitMixin:
    """Shared `fit(study=...)` overload for the single-treatment-date models
    (`SCModel`, `SDIDModel`, `DIDModel`, `Mean2Model`). Concrete models implement
    `_fit_from_frames(df_treated, df_donor, outcome_var, covariates, date_var,
    unit_id_var, treatment_ds_var=, treatment_ds=)`; this mixin adds the
    keyword-only `study=` dispatch on top. `StaggeredDIDModel` has its own
    `fit(study=...)`.

    A fit records the study's `aggregation_method` and
    `n_treated_before_aggregation`; both stay None after a legacy fit.
    """

    aggregation_method: AggregationMethod | None = None
    n_treated_before_aggregation: int | None = None

    def _fit_from_frames(
        self,
        df_treated: pd.DataFrame,
        df_donor: pd.DataFrame,
        outcome_var: str,
        covariates: list[str],
        date_var: str,
        unit_id_var: str,
        treatment_ds_var: str | None = None,
        treatment_ds: pd.Timestamp | None = None,
    ) -> Self:
        raise NotImplementedError

    def fit(
        self,
        df_treated: pd.DataFrame | None = None,
        df_donor: pd.DataFrame | None = None,
        outcome_var: str | None = None,
        covariates: list[str] | None = None,
        date_var: str | None = None,
        unit_id_var: str | None = None,
        treatment_ds_var: str | None = None,
        treatment_ds: pd.Timestamp | None = None,
        *,
        study: StudyConfig | None = None,
    ) -> Self:
        """Fits the model to a study.

        fit() with positional/frame arguments is deprecated and will be removed
        in a future release; use fit(study=StudyConfig(...)) instead. Pass one
        form, not both.

        Args:
            df_treated: Deprecated. Treated units' long panel.
            df_donor: Deprecated. Donor units' long panel.
            outcome_var: Deprecated. Outcome column.
            covariates: Deprecated. Covariate columns.
            date_var: Deprecated. Date column.
            unit_id_var: Deprecated. Unit ID column.
            treatment_ds_var: Deprecated. Column holding the treatment date.
            treatment_ds: Deprecated. Treatment start date.
            study: The study to fit.

        Returns:
            The fitted model.

        Raises:
            ValueError: Both forms are given, the deprecated form is missing
                a required argument, or a unit is in both `df_treated` and
                `df_donor`.
        """
        self.aggregation_method = None
        self.n_treated_before_aggregation = None
        self.backdating_results: dict = {}
        self.final_solver: str | None = None
        if study is not None:
            self.aggregation_method = cast(
                AggregationMethod | None, study.aggregation_method
            )
            self.n_treated_before_aggregation = study.n_treated_before_aggregation
        if study is not None:
            if any(
                arg is not None
                for arg in (
                    df_treated,
                    df_donor,
                    outcome_var,
                    covariates,
                    date_var,
                    unit_id_var,
                    treatment_ds_var,
                    treatment_ds,
                )
            ):
                raise ValueError(
                    "Pass either `study=` or the legacy fit arguments, not both."
                )
            with single_threaded_blas():
                return self._fit_from_study(study)

        if (
            df_treated is None
            or df_donor is None
            or outcome_var is None
            or covariates is None
            or date_var is None
            or unit_id_var is None
        ):
            raise ValueError(
                "Legacy fit requires df_treated, df_donor, outcome_var, "
                "covariates, date_var, and unit_id_var (or call "
                "fit(study=...) instead)."
            )
        both = pd.Index(pd.unique(df_treated[unit_id_var])).intersection(
            pd.unique(df_donor[unit_id_var])
        )
        if len(both) > 0:
            shown = ", ".join(repr(u) for u in both[:5])
            more = f" and {len(both) - 5} more" if len(both) > 5 else ""
            raise ValueError(
                f"Units in both df_treated and df_donor: {shown}{more}. Each unit "
                "must be either treated or a donor."
            )
        warnings.warn(
            "fit() with positional/frame arguments is deprecated and will be "
            "removed in a future release; use fit(study=StudyConfig(...)) "
            "instead.",
            FutureWarning,
            stacklevel=2,
        )
        # This deprecated path still fills absent rows with zeros, as
        # `StudyConfig(zero_fill=True)` does. `DIDModel` / `Mean2Model` never reach
        # `prep_data_for_modeling`, which is where SC / SDID would otherwise do it.
        all_dates = pd.Index(
            pd.unique(pd.concat([df_treated[date_var], df_donor[date_var]]))
        ).sort_values()
        completion = {
            "dates": all_dates,
            "outcome_var": outcome_var,
            "date_var": date_var,
            "unit_id_var": unit_id_var,
            "covariates": covariates,
        }
        df_treated, _ = complete_zero_grid(
            _object_numbers_as_float64(df_treated, covariates), **completion
        )
        df_donor, _ = complete_zero_grid(
            _object_numbers_as_float64(df_donor, covariates), **completion
        )

        with single_threaded_blas():
            return self._fit_from_frames(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var=outcome_var,
                covariates=covariates,
                date_var=date_var,
                unit_id_var=unit_id_var,
                treatment_ds_var=treatment_ds_var,
                treatment_ds=treatment_ds,
            )

    def _fit_from_study(self, study: StudyConfig) -> Self:
        """Adapt a `StudyConfig` onto `_fit_from_frames` via `to_legacy_split()`
        (defensive copies; the util pipeline mutates in place). `treatment_ds`
        is concrete on a `StudyConfig`, so `treatment_ds_var` is unused; any
        aggregation was applied at config construction.
        """
        df_treated, df_donor = study.to_legacy_split()
        return self._fit_from_frames(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var=study.outcome_var,
            covariates=list(study.covariates),
            date_var=study.date_var,
            unit_id_var=study.unit_id_var,
            treatment_ds=study.treatment_ds,
        )


def _wording(resolved: Mapping[str, Any]) -> dict[str, Any]:
    """The text arguments of every plot function, from `_resolve_plot_args`: the
    estimator line, `labels` and what the treated default is built from."""
    return {
        "method": resolved["method"],
        "labels": resolved["labels"],
        "n_treated_units": resolved["n_treated"],
        "aggregation_method": resolved["aggregation"],
    }


class SCMToolsModel:
    """Base class for all SCMTools models.

    Centralizes parameters and state common to every method.

    Args:
        confidence_level: Confidence level of every interval and test, a number
            strictly between 0 and 1. Defaults to 0.95.
        ci_tails: "two" (default), or the finite bound of a one-sided interval:
            "lower" gives `[att - t*se, +inf)` and tests a positive effect.
            One-sided needs `confidence_level > 0.5`.
        do_backdating: Whether to run the backdating check, a refit at a pseudo
            treatment date inside the pre-period. Defaults to True.
        backdating_test_split: Trailing fraction of the pre-period that the
            backdating check treats as post-treatment. Defaults to 0.3.
        decimals: Decimal places for printed results, a non-negative int.
            Defaults to 4.
        verbose: Whether to print diagnostic output; correctness notices print
            regardless. Defaults to True.
        config: Shared base arguments. Explicit keyword arguments override it,
            and it overrides the defaults.

    Raises:
        TypeError: `confidence_level` is not a number, `decimals` is not an
            int, or a flag is not a bool; a bool is not a number. Subclasses
            check their own flags and counts the same way.
        ValueError: `confidence_level` is not strictly between 0 and 1 (above
            0.5 when one-sided), `decimals` is negative, or `ci_tails` is
            unknown.
    """

    _NOT_FITTED_MSG = (
        "This attribute is only available after calling fit(). Please call fit() first."
    )
    # Subclasses that expose `collate_results()` must override.
    # `StaggeredDIDModel` does not and never calls `_collate_results_from_spec`.
    _COLLATE_SPEC: ClassVar[_CollateSpec]

    # Estimator name as it appears in plot titles. Every model that plots must
    # set it; `Mean2Model` has no `plot()` and so leaves it unset.
    _estimator_label: ClassVar[str]

    def __new__(cls, *args: Any, **kwargs: Any) -> Self:
        # Under `SCMTOOLS_ENGINE=rust` SCMTools' own classes build scmrust's model,
        # which Python then does not pass to `__init__`.
        if (rust := model_class(cls)) is not cls:
            return rust(*args, **kwargs)
        return super().__new__(cls)

    def __reduce__(self) -> tuple[Any, ...]:
        # Copies and unpickled copies, in pool workers too, skip `__new__`: a model
        # on SCMTools stays on it.
        return (_restore, (type(self),), self.__dict__)

    def warm_start_from(self, other: "SCMToolsModel") -> Self:
        """Reuse another estimator's resolved tuning parameters on later fits.

        The source and receiver must have the same concrete estimator type.
        Subclasses copy their resolved penalties; models without reusable
        tuning parameters return unchanged. Unresolved parameters raise
        ``ValueError``. Predictions, fitted weights, study data and inference
        results are fitted anew, and the source is left unchanged. Parameters
        use the source fit's scale, so callers must use compatible scaling.

        Returns:
            This estimator, ready for ``fit(study=...)``.

        Examples:
            >>> from geolift.scmtools import SCModel
            >>> model = SCModel(verbose=False)
            >>> model.warm_start_from(SCModel(verbose=False)) is model
            True
        """
        if type(other) is not type(self):
            raise TypeError("warm_start_from requires the same estimator type.")
        return self

    def __init__(
        self,
        *,
        confidence_level: float = _MODEL_DEFAULT["confidence_level"],
        ci_tails: CITails = _MODEL_DEFAULT["ci_tails"],
        do_backdating: bool = _MODEL_DEFAULT["do_backdating"],
        backdating_test_split: float = _MODEL_DEFAULT["backdating_test_split"],
        decimals: int = _MODEL_DEFAULT["decimals"],
        verbose: bool = _MODEL_DEFAULT["verbose"],
        config: ModelConfig | None = None,
    ) -> None:
        # Resolve the base constructor args with precedence
        # explicit kwarg > `config` (a `ModelConfig`) > default. The args above
        # default to `default(...)` markers so the resolver can tell an explicit
        # value from a signature default. Subclasses forward `config` plus their
        # base args, markers included, so this is the single resolution site,
        # and it checks every value it returns.
        resolved = resolve_model_config(
            config,
            confidence_level=confidence_level,
            ci_tails=ci_tails,
            do_backdating=do_backdating,
            backdating_test_split=backdating_test_split,
            decimals=decimals,
            verbose=verbose,
        )
        self.confidence_level = resolved["confidence_level"]
        self.decimals = resolved["decimals"]
        self.verbose = resolved["verbose"]
        # Sidedness of every interval this fit reports. `"lower"` / `"upper"`
        # name which bound is FINITE, and the implied test runs the other way:
        # `p_value_test_type` owns that inversion.
        self.ci_tails: CITails = resolved["ci_tails"]
        if self.ci_tails != "two" and not self.confidence_level > 0.5:
            # A one-sided level at or below 50% puts the cutoff at or below the
            # point estimate, and it breaks the `one-sided(1-a) == two-sided
            # (1-2a)` identity the DiD path is built on.
            raise ValueError(
                f"one-sided intervals need confidence_level > 0.5; got "
                f"{self.confidence_level!r} with ci_tails={self.ci_tails!r}."
            )

        self.do_backdating = resolved["do_backdating"]
        self.backdating_test_split = resolved["backdating_test_split"]

        # Backing stores for post-fit attributes.  Exposed through properties that raise a clear error when accessed before fit().
        self._n_donors: int | None = None
        self._n_treated_units: int | None = None
        self._outcome_var: str | None = None
        self._covariates: list[str] | None = None
        self._date_var: str | None = None
        self._treatment_ds: pd.Timestamp | None = None
        self._unit_id_var: str | None = None
        self._treatment_ds_var: str | None = None

        self.main_results: dict = {}
        self.backdating_results: dict = {}
        # Declared here so `FitResult` capture type-checks; only
        # SCMBase subclasses populate it.
        self.cis_for_main_effects: pd.DataFrame = pd.DataFrame()

        log_scmtools_usage(type(self).__name__)

    # ------------------------------------------------------------------
    # Properties – guaranteed non-Optional after fit()
    # ------------------------------------------------------------------

    @property
    def CIs_for_main_effects(self) -> pd.DataFrame:  # noqa: N802
        """CIs_for_main_effects is deprecated and will be removed in a future
        release; use cis_for_main_effects instead."""
        warnings.warn(
            "CIs_for_main_effects is deprecated and will be removed in a future "
            "release; use cis_for_main_effects instead.",
            FutureWarning,
            stacklevel=2,
        )
        return self.cis_for_main_effects

    @property
    def n_donors(self) -> int:
        """Number of donor units."""
        if self._n_donors is None:
            raise AttributeError(f"n_donors: {self._NOT_FITTED_MSG}")
        return self._n_donors

    @n_donors.setter
    def n_donors(self, value: int) -> None:
        self._n_donors = value

    @property
    def n_treated_units(self) -> int:
        """Number of treated units."""
        if self._n_treated_units is None:
            raise AttributeError(f"n_treated_units: {self._NOT_FITTED_MSG}")
        return self._n_treated_units

    @n_treated_units.setter
    def n_treated_units(self, value: int) -> None:
        self._n_treated_units = value

    @property
    def outcome_var(self) -> str:
        """Outcome column name."""
        if self._outcome_var is None:
            raise AttributeError(f"outcome_var: {self._NOT_FITTED_MSG}")
        return self._outcome_var

    @outcome_var.setter
    def outcome_var(self, value: str) -> None:
        self._outcome_var = value

    @property
    def covariates(self) -> list[str]:
        """Covariate column names."""
        if self._covariates is None:
            raise AttributeError(f"covariates: {self._NOT_FITTED_MSG}")
        return self._covariates

    @covariates.setter
    def covariates(self, value: list[str]) -> None:
        self._covariates = value

    @property
    def _panel_shape(self) -> str:
        """`N Treated Units & M Donor Units`: the panel the fit ran on."""
        treated_suffix = "s" if self.n_treated_units > 1 else ""
        donor_suffix = "s" if self.n_donors > 1 else ""
        return (
            f"{self.n_treated_units:,} Treated Unit{treated_suffix} "
            f"& {self.n_donors:,} Donor Unit{donor_suffix}"
        )

    def _treated_shape(self) -> tuple[int, str | None]:
        """The treated units the plotted series stands for, and the aggregation
        method when the fit collapsed several of them into one."""
        n = getattr(self, "n_treated_before_aggregation", None)
        method = getattr(self, "aggregation_method", None)
        if method is not None and n is not None and n > 1:
            return n, method.value
        return self.n_treated_units, None

    def _method_line(self, labels: Mapping[str, str] | None = None) -> str:
        """The estimator line under every plot title, `GSDID on 2 Treated Units &
        23 Donor Units · No Covariates`, with the panel nouns from the wording table
        and `labels`; an aggregated fit counts the units it collapsed, `2 Treated
        Units (Mean)`. Shared by all models so the plots read alike; subclasses vary
        only `_estimator_label`, and a variant adds its suffix as its specification
        name does (`GSDID_noTW`, `SC_noInt`).

        `normalize_data` is an SC-family knob (absent on SDID / DID / Staggered),
        and only its non-default True is called out: raw is the norm and would
        be noise on every other plot."""
        n_treated, aggregation = self._treated_shape()
        counts = plot_text.counts(
            n_treated,
            self.n_donors,
            bool(self.covariates),
            bool(getattr(self, "normalize_data", False)),
            plot_text.words(labels),
            aggregation,
        )
        label = self._estimator_label
        if label in ("SDID", "GSDID") and not getattr(self, "use_time_weights", True):
            label += "_noTW"
        elif label in ("SC", "ASC") and not getattr(self, "fit_intercept", True):
            label += "_noInt"
        return f"{label} on {counts}"

    @property
    def date_var(self) -> str:
        """Date column name."""
        if self._date_var is None:
            raise AttributeError(f"date_var: {self._NOT_FITTED_MSG}")
        return self._date_var

    @date_var.setter
    def date_var(self, value: str) -> None:
        self._date_var = value

    @property
    def treatment_ds(self) -> pd.Timestamp:
        """First post-treatment date."""
        if self._treatment_ds is None:
            raise AttributeError(f"treatment_ds: {self._NOT_FITTED_MSG}")
        return self._treatment_ds

    @treatment_ds.setter
    def treatment_ds(self, value: pd.Timestamp) -> None:
        self._treatment_ds = value

    @property
    def unit_id_var(self) -> str:
        """Unit ID column name."""
        if self._unit_id_var is None:
            raise AttributeError(f"unit_id_var: {self._NOT_FITTED_MSG}")
        return self._unit_id_var

    @unit_id_var.setter
    def unit_id_var(self, value: str) -> None:
        self._unit_id_var = value

    @property
    def treatment_ds_var(self) -> str:
        """Treatment-date column name; set only by the staggered models."""
        if self._treatment_ds_var is None:
            raise AttributeError(f"treatment_ds_var: {self._NOT_FITTED_MSG}")
        return self._treatment_ds_var

    @treatment_ds_var.setter
    def treatment_ds_var(self, value: str) -> None:
        self._treatment_ds_var = value

    # ------------------------------------------------------------------
    # Shared helpers
    # ------------------------------------------------------------------

    def _resolve_plot_args(
        self,
        date_cadence: str = "Day",
        outcome_label: str | None = None,
        date_label: str | None = None,
        treatment_date_label: str | None = None,
        treated_label: str | None = None,
        date_tick: str | None = None,
        date_tickformat: str | None = None,
        labels: Mapping[str, str] | None = None,
    ) -> dict[str, Any]:
        """
        Resolve the common plot arguments shared across all models.

        A label the caller passed is returned unchanged; only the axis defaults
        the caller left as None are filled in here. A None `treated_label` or
        `treatment_date_label` stays None, so each plot function picks its own
        default text and file name: the treated default from `n_treated` and
        `aggregation`, the treatment-date default in the classic style only.

        Parameters:
            date_cadence: The cadence of the dates in the data.
            outcome_label: Label for the outcome variable; None uses
                `outcome_var` with underscores as spaces and each word
                capitalized (`plot_text.column_label`).
            date_label: Label for the date axis; None uses `date_var` the same way.
            treatment_date_label: Label for the treatment date annotation.
            treated_label: Label for treated units.
            date_tick: Plotly `dtick` of the date axis; None picks the spacing
                from the plotted dates.
            date_tickformat: strftime format of date ticks; None picks it from
                the plotted dates.
            labels: Wording overrides for this call; unknown keys raise.

        Returns:
            dict with resolved keys: outcome_label, date_label,
                treatment_date_label, treated_label, date_tick,
                date_tickformat, labels, method, n_treated, aggregation.
        """
        # Validates the cadence only; a None tick or format is filled per figure
        # from the span of its plotted dates (`utils.plots.date_ticks`).
        prep_date(date_cadence=date_cadence)
        if outcome_label is None:
            outcome_label = plot_text.column_label(self.outcome_var)
        if date_label is None:
            date_label = plot_text.column_label(self.date_var)
        n_treated, aggregation = self._treated_shape()
        return {
            "outcome_label": outcome_label,
            "date_label": date_label,
            "treatment_date_label": treatment_date_label,
            "treated_label": treated_label,
            "date_tick": date_tick,
            "date_tickformat": date_tickformat,
            "labels": dict(labels) if labels else None,
            "method": self._method_line(labels),
            "n_treated": n_treated,
            "aggregation": aggregation,
        }

    def result(self) -> FitResult:
        """Returns the typed result handle over this fit.

        The single entry point for the fit's outputs: headline scalars (`att`,
        `ci`, `se`, `p_value`, `is_significant`, `method`), the underlying tables
        (`effects`, `cis`, `comparison`, `placebo_summary`, `backdating`), a
        one-line `summary()`, the wide `to_frame()` export behind
        `collate_results()`, tidy tables, and `to_json()`. Accessors degrade
        gracefully where a model lacks a feature.

        Returns:
            A `FitResult` snapshot of the current fit; a later refit does not
            change it.

        Raises:
            AttributeError: The model has not been fitted.
        """
        if not self.main_results:
            raise AttributeError(f"result(): {self._NOT_FITTED_MSG}")
        return FitResult(self)

    def _collate_results_from_spec(
        self,
        treated_label: str | None,
    ) -> pd.DataFrame:
        """Assemble the `collate_results()` DataFrame from `self._COLLATE_SPEC`.

        Builds it off a fresh `FitResult` snapshot, whose `to_frame` holds the
        assembly, so the export and `result().to_frame()` cannot diverge."""
        return FitResult(self).to_frame(treated_label)

    def _store_parameters(
        self,
        outcome_var: str,
        covariates: list[str],
        date_var: str,
        unit_id_var: str,
        treatment_ds: pd.Timestamp | None = None,
        treatment_ds_var: str | None = None,
    ) -> None:
        """
        Store the core modelling parameters on the instance.

        Parameters:
            outcome_var (str): The name of the outcome variable.
            covariates (list): The names of the covariate variables.
            date_var (str): The name of the date variable.
            unit_id_var (str): The name of the unit ID variable.
            treatment_ds (pd.Timestamp, optional): The date of the treatment.
            treatment_ds_var (str, optional): The name of the column containing
                the treatment date (used by StaggeredDIDModel).
        """
        self.outcome_var = outcome_var
        self.covariates = covariates
        self.date_var = date_var
        self.unit_id_var = unit_id_var
        if treatment_ds is not None:
            self.treatment_ds = treatment_ds
        if treatment_ds_var is not None:
            self._treatment_ds_var = treatment_ds_var

    @contextmanager
    def _with_ci_tails(self, ci_tails: CITails) -> Generator[None, None, None]:
        """Temporarily override the fit's sidedness, then restore.

        Falsification diagnostics stay two-sided even on a one-sided fit: their
        acceptance rule is "does the interval contain 0", which a one-sided
        interval satisfies on its open side by construction. The override is on
        the estimator because the engines read `est.ci_tails` to build the
        bounds; a frame-level relabel would leave the numbers one-sided."""
        saved = self.ci_tails
        self.ci_tails = ci_tails
        try:
            yield
        finally:
            self.ci_tails = saved
