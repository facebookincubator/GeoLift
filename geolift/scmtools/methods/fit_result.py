# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Typed, detached result of a fitted model.

`FitResult` is the single, discoverable entry point for a fit's outputs, returned
by `SCMToolsModel.result()`. It is a **snapshot**: building it copies every
table and scalar it serves off the model, so refitting or mutating that model
afterwards does not change a result already taken. Call `model.result()` again
for the new fit. The raw attributes (`main_results`, `cis_for_main_effects`,
`inference_comparison`, ...) remain on the model for power users.

Works across every model. Accessors degrade gracefully where a model lacks a
feature (e.g. DID/Mean2 have no `inference_comparison`; `StaggeredDIDModel` has no
`to_frame()` export) rather than raising, except `to_frame()`, which raises a
clear error on a model without a collate spec.

Serialization. `to_dict()` / `to_json()` follow the `utils.jsonable` convention:
`null` is unavailable and `"Infinity"` / `"-Infinity"` is unbounded, so no NaN or infinity
is ever written as a JSON number. Both carry `schema_version`
(`FIT_RESULT_SCHEMA_VERSION`) and `provenance`.

Pickling. A result pickles for transport within one SCMTools version, e.g.
across a process pool. It is not a storage format: unpickling a result written
under another schema version raises. Persist `to_json()` instead.
"""

from __future__ import annotations

import json
import math
import platform
import sys
from collections.abc import Mapping
from dataclasses import asdict, dataclass, is_dataclass
from typing import Any, cast, ClassVar, TYPE_CHECKING

import numpy as np
import pandas as pd

from .. import __version__
from ..exceptions import _boundary
from ..inference.result import InferenceResult
from ..utils.constants import (
    AVERAGE_EFFECT,
    ci_col,
    CITails,
    COL_EFFECT,
    COL_ESTIMATE,
    COL_P_VALUE,
    COL_SE,
    INTERCEPT,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_SUMMARY,
    KEY_TIME_WEIGHTS,
    KEY_UNIT_WEIGHTS,
    RELATIVE_EFFECT,
    TREATED_COL,
    usable_degrees_of_freedom,
    validate_ci_tails,
)
from ..utils.jsonable import jsonable
from ..utils.main import format_ci_interval

if TYPE_CHECKING:
    from .base import _CollateSpec, SCMToolsModel
    from .staggered_sdid_model import StaggeredSDIDModel

# Version of the `to_dict()` layout and of the pickled state. Bump it when a key
# is renamed, removed or changes meaning; adding a key does not need a bump.
# Version 2 renames the staggered ridge diagnostic to gsdid_regularization_parameter.
# Version 3: an inference engine that formed an interval reads "succeeded"; version 2 used "ok".
FIT_RESULT_SCHEMA_VERSION = 3

_WEIGHT_COLUMNS: list[str] = ["axis", "key", "weight"]
_PATH_COLUMNS: list[str] = ["date", "series", "observed", "predicted", "effect", "post"]
# Bounds-dict keys copied into `inference_table`, in column order.
_ENGINE_KEYS: tuple[str, ...] = (
    "value",
    "lower_ci",
    "upper_ci",
    "se",
    "df",
    "p_value",
    "n_replicates",
    "valid_draws",
    "attempts",
    "rejected_draws",
    "invalid_draw_rate",
)
_LIBRARIES: tuple[str, ...] = ("numpy", "pandas", "scipy", "cvxpy")
_SOLVER_SETTINGS: tuple[str, ...] = ("optimization_library", "scipy_solver")


def _detach(value: object) -> Any:
    """Copies pandas and numpy objects and the containers holding them.

    Anything else (scalars, strings, opaque objects) is shared, which is safe
    because a refit reassigns rather than mutates them."""
    if isinstance(value, (pd.DataFrame, pd.Series)):
        return value.copy(deep=True)
    if isinstance(value, np.ndarray):
        return value.copy()
    if isinstance(value, Mapping):
        return {key: _detach(val) for key, val in value.items()}
    if isinstance(value, list):
        return [_detach(val) for val in value]
    if isinstance(value, tuple):
        return tuple(_detach(val) for val in value)
    return value


def _spec_record(spec: object) -> dict[str, Any]:
    """An inference spec as `{"name", "label", **fields}`."""
    fields = asdict(spec) if is_dataclass(spec) and not isinstance(spec, type) else {}
    name = getattr(spec, "name", type(spec).__name__)
    return {"name": name, "label": getattr(spec, "label", name), **fields}


def _inference_specs(model: object) -> tuple[list[dict[str, Any]], str]:
    """The specs the model was given or resolved, and where they came from.

    `"resolved"` is the staggered models' resolved list, `"requested"` an
    explicit `inference=[...]`, and `"default"` routing by panel shape: the
    specs the fit resolved from the model's `default_inference_specs`, empty
    for a model without an `inference=` surface."""
    resolved = getattr(model, "_resolved_inference", None)
    if resolved:
        return [_spec_record(spec) for spec in resolved], "resolved"
    requested = getattr(model, "inference", None)
    if isinstance(requested, (list, tuple)):
        return [_spec_record(spec) for spec in requested], "requested"
    default = getattr(model, "_inference_resolved", ())
    return [_spec_record(spec) for spec in default], "default"


def _provenance(model: object) -> dict[str, Any]:
    specs, routing = _inference_specs(model)
    return {
        "schema_version": FIT_RESULT_SCHEMA_VERSION,
        "scmtools_version": __version__,
        "estimator": type(model).__name__,
        "python_version": platform.python_version(),
        # Read from modules already loaded, so recording them imports nothing;
        # a library the fit never touched reads `None`.
        "library_versions": {
            name: getattr(sys.modules.get(name), "__version__", None)
            for name in _LIBRARIES
        },
        "solver": {
            name: getattr(model, name)
            for name in _SOLVER_SETTINGS
            if hasattr(model, name)
        },
        "inference_routing": routing,
        "inference_specs": specs,
        "seeds": {str(spec["label"]): spec["seed"] for spec in specs if "seed" in spec},
        "dropped_donors": list(getattr(model, "outliers", None) or []),
    }


@dataclass(frozen=True)
class _FitState:
    """Everything a `FitResult` reads, copied off the model at construction."""

    estimator: str
    main_results: Mapping[str, Any]
    cis: pd.DataFrame
    comparison: pd.DataFrame
    placebo_results: Mapping[str, Any]
    backdating_results: Mapping[str, Any]
    inference_bounds: Mapping[str, Mapping[str, Any]]
    inference_failures: Mapping[str, str]
    confidence_level: float
    model_ci_tails: str
    n_treated_units: int | None
    n_donors: int | None
    treatment_ds: pd.Timestamp | None
    collate_spec: "_CollateSpec | None"
    collate_attrs: Mapping[str, Any]
    provenance: Mapping[str, Any]
    # Defaulted, so a result pickled before these fields existed still loads.
    aggregation_method: str | None = None
    n_treated_before_aggregation: int | None = None
    # The outcome's power-of-ten factor at `normalize_data=False`; None when the
    # fit z-scored or scaled nothing.
    outcome_scale: float | None = None
    # The solver behind the main fit's weights; None for a model without weights.
    final_solver: str | None = None


def _capture(model: "SCMToolsModel") -> _FitState:
    spec = cast("_CollateSpec | None", getattr(type(model), "_COLLATE_SPEC", None))
    names: tuple[str, ...] = ()
    if spec is not None:
        names = tuple(name for name, _ in spec.optional_summary_sources) + tuple(
            name for _, name in spec.leading_scalar_cols
        )
    return _FitState(
        estimator=type(model).__name__,
        main_results=_detach(getattr(model, "main_results", {}) or {}),
        cis=_detach(getattr(model, "cis_for_main_effects", pd.DataFrame())),
        comparison=_detach(getattr(model, "inference_comparison", pd.DataFrame())),
        placebo_results=_detach(getattr(model, "placebo_results", {}) or {}),
        backdating_results=_detach(getattr(model, "backdating_results", {}) or {}),
        inference_bounds=_detach(getattr(model, "_inference_bounds", {})),
        inference_failures=dict(getattr(model, "inference_failures", {})),
        confidence_level=model.confidence_level,
        model_ci_tails=str(getattr(model, "ci_tails", "two")),
        n_treated_units=getattr(model, "n_treated_units", None),
        n_donors=getattr(model, "n_donors", None),
        treatment_ds=getattr(model, "treatment_ds", None),
        collate_spec=spec,
        collate_attrs={
            name: _detach(getattr(model, name))
            for name in names
            if hasattr(model, name)
        },
        provenance=_provenance(model),
        final_solver=getattr(model, "final_solver", None),
        aggregation_method=getattr(
            getattr(model, "aggregation_method", None), "value", None
        ),
        n_treated_before_aggregation=getattr(
            model, "n_treated_before_aggregation", None
        ),
        outcome_scale=getattr(model, "_scale_factors", {}).get(
            getattr(model, "outcome_var", None)
        ),
    )


def _as_frame(values: pd.DataFrame | pd.Series) -> pd.DataFrame:
    return values.to_frame() if isinstance(values, pd.Series) else values


def _long(frame: pd.DataFrame, name: str) -> pd.DataFrame:
    """Date-by-series frame to `date`, `series`, `name` rows."""
    wide = frame.rename_axis(index="date", columns="series").reset_index()
    return wide.melt(id_vars="date", var_name="series", value_name=name)


def _significance(
    lower: float,
    upper: float,
    p_value: float | None,
    confidence_level: float,
    metric: str | None,
) -> bool | None:
    """`FitResult.is_significant` from the headline scalars and the headline
    engine's metric. The Rust engine's result applies it too."""
    if not (math.isnan(lower) or math.isnan(upper)):
        return (lower > 0 and upper > 0) or (lower < 0 and upper < 0)
    if p_value is None:
        return None
    alpha = 1.0 - confidence_level
    # `1 - 0.95` is just above 0.05 in float64, and rejection is strict.
    rejected = p_value < alpha and not math.isclose(p_value, alpha)
    return None if rejected and metric == "mspe_ratio" else rejected


def _headline_line(result: Any) -> str:
    """The first line of `FitResult.summary()` for `result`, a `FitResult` or the
    Rust engine's result: effect, interval, engine and `is_significant` in words,
    with the p-value when no interval is there to show what decided it."""
    pct = f"{result.confidence_level * 100:.4g}"
    engine = f"{result.method}/{result.ci_method}" if result.method else "no inference"
    label = "CI" if result.ci_tails == "two" else "one-sided CI"
    lower, upper, p_value = result.lower_ci, result.upper_ci, result.p_value
    if math.isnan(lower) and math.isnan(upper):
        interval = f"no {pct}% {label}"
    else:
        interval = f"{pct}% {label} {format_ci_interval(lower, upper)}"
    significant = result.is_significant
    if significant is None and p_value is None:
        verdict = "significance not assessed"
    elif significant is None:
        verdict = f"effect detected (p = {p_value:.4g}), its average not tested"
    else:
        verdict = "significant" if significant else "not significant"
        if math.isnan(lower) or math.isnan(upper):
            verdict = f"{verdict} (p = {p_value:.4g})"
    return f"ATT = {result.att:.4f}  {interval}  ({engine})  {verdict}"


@_boundary
class FitResult:
    """Typed snapshot of a fitted model (see module docstring). Refitting the
    model leaves it unchanged; its table properties return the snapshot's own
    frames, so copy one before editing it.

    Args:
        model: The fitted model to copy from.

    Examples:
        `model.result()` returns one after `fit`:

        >>> import pandas as pd
        >>> from geolift.scmtools import DIDModel, StudyConfig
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
        >>> result = DIDModel(do_backdating=False, verbose=False).fit(study=study).result()
        >>> result.n_treated_units, result.n_donors
        (1, 38)
        >>> result.lower_ci < result.att < result.upper_ci
        True
        >>> result.is_significant
        True
    """

    engine: ClassVar[str] = "python"

    def __init__(self, model: "SCMToolsModel") -> None:
        self._schema_version: int = FIT_RESULT_SCHEMA_VERSION
        self._state: _FitState = _capture(model)

    def __setstate__(self, state: dict[str, Any]) -> None:
        version = state.get("_schema_version")
        if version != FIT_RESULT_SCHEMA_VERSION:
            raise ValueError(
                f"cannot unpickle a FitResult with schema version {version!r}; "
                f"this release reads version {FIT_RESULT_SCHEMA_VERSION}. A "
                f"pickled result is for transport within one version; persist "
                f"`to_json()` instead."
            )
        self.__dict__.update(state)

    # ------------------------------------------------------------------
    # Underlying tables (named handles; empty frame where absent)
    # ------------------------------------------------------------------

    @property
    def effects(self) -> pd.DataFrame:
        """Main estimated effects (`AVERAGE_EFFECT` / `RELATIVE_EFFECT` rows)."""
        return self._state.main_results.get(KEY_ESTIMATED_EFFECTS, pd.DataFrame())

    @property
    def cis(self) -> pd.DataFrame:
        """Headline CI frame (`cis_for_main_effects`)."""
        return self._state.cis

    @property
    def comparison(self) -> pd.DataFrame:
        """Long-form CI comparison across the selected inference engines.

        Populated by SC/SDID; empty for models without an `inference=` surface.
        """
        return self._state.comparison

    @property
    def placebo_summary(self) -> pd.DataFrame:
        """Placebo sensitivity summary (`KEY_SUMMARY`); empty if not run."""
        return self._state.placebo_results.get(KEY_SUMMARY, pd.DataFrame())

    @property
    def backdating(self) -> pd.DataFrame:
        """Backdating estimated effects and CIs; empty if backdating did not run."""
        return self._state.backdating_results.get(KEY_ESTIMATED_EFFECTS, pd.DataFrame())

    @property
    def loo_effects(self) -> pd.Series:
        """Leave-one-out ATTs from the jackknife engine, one per dropped unit.

        Indexed by the per-drop label (e.g. `minus_<unit>`); empty when jackknife
        was not a selected engine. The raw input to LOO robustness diagnostics
        (sign stability, coefficient of variation). The run's `loo_scope`
        (`"all_units"` for the SDID Algorithm-3 jackknife, `"controls_only"` for
        the single-treated Efron-Tukey jackknife) is on the underlying
        `model._inference_bounds` entry.
        """
        for bounds in self._state.inference_bounds.values():
            loo = bounds.get("loo_effects")
            if loo is not None:
                return loo
        return pd.Series(dtype=float)

    @property
    def inference_failures(self) -> Mapping[str, str]:
        """Why each requested engine that produced no bounds failed, by label."""
        return self._state.inference_failures

    @property
    def provenance(self) -> Mapping[str, Any]:
        """How the result was produced, for audit.

        Keys: `schema_version`, `scmtools_version`, `estimator`,
        `python_version`, `library_versions` (numpy, pandas, scipy, cvxpy;
        `None` for one the process had not loaded), `solver` (the model's
        configured `optimization_library` / `scipy_solver`, not which backend
        solved each problem), `inference_routing`, `inference_specs`, `seeds`
        (by engine label) and `dropped_donors` (unit IDs `remove_outliers`
        dropped before the fit; empty when it is off). Under `"default"`
        routing the specs are the model's resolved default specs, recorded
        like requested ones.
        """
        return self._state.provenance

    # ------------------------------------------------------------------
    # Tidy tables (one observation per row; empty frame where absent)
    # ------------------------------------------------------------------

    @property
    def weights(self) -> pd.DataFrame:
        """Unit and time weights of the main fit: `axis`, `key`, `weight`.

        `axis` is `"unit"` (donor weights; SC and SDID families) or `"time"`
        (pre-period weights; SDID family). A fitted intercept appears with key
        `INTERCEPT`, in outcome units when the fit scaled the outcome by a power
        of ten, in z-score units when it z-scored. Empty for DID / Mean 2.0.
        """
        scale = self._state.outcome_scale or 1.0
        rows: list[dict[str, Any]] = []
        for axis, key in (("unit", KEY_UNIT_WEIGHTS), ("time", KEY_TIME_WEIGHTS)):
            stored = self._state.main_results.get(key)
            if stored is None:
                continue
            series = stored.iloc[:, 0] if isinstance(stored, pd.DataFrame) else stored
            rows.extend(
                {
                    "axis": axis,
                    "key": label,
                    "weight": float(value) * (scale if label == INTERCEPT else 1.0),
                }
                for label, value in series.items()
            )
        return pd.DataFrame(rows, columns=_WEIGHT_COLUMNS)

    @property
    def effect_path(self) -> pd.DataFrame:
        """Observed, counterfactual and gap by date and treated series.

        Columns `date`, `series` (the treated column the model fit), `observed`,
        `predicted`, `effect` (observed minus predicted, as `model.residuals()`)
        and `post` (on or after `treatment_ds`; `None` when the model records
        no treatment date). Pre-period gaps are in-sample fit residuals, not
        effects. Empty when the model stores no counterfactual path.
        """
        main = self._state.main_results
        if KEY_OBSERVED not in main or KEY_PREDICTED not in main:
            return pd.DataFrame(columns=_PATH_COLUMNS)
        observed = _as_frame(main[KEY_OBSERVED])
        predicted = _as_frame(main[KEY_PREDICTED])
        path = _long(observed, "observed").merge(
            _long(predicted, "predicted"), on=["date", "series"], how="outer"
        )
        path = path.merge(
            _long(observed - predicted, "effect"), on=["date", "series"], how="left"
        )
        treatment_ds = self._state.treatment_ds
        path["post"] = (
            None if treatment_ds is None else path["date"] >= pd.Timestamp(treatment_ds)
        )
        return path[_PATH_COLUMNS]

    @property
    def inference_table(self) -> pd.DataFrame:
        """One row per requested inference engine, run or not, with draw counts.

        Columns `engine` (the spec label), `status`, `reason`, `ci_method`,
        `ci_tails` and the bounds keys `value`, `lower_ci`, `upper_ci`, `se`,
        `df`, `p_value`, `n_replicates`, `valid_draws`, `attempts`,
        `rejected_draws`, `invalid_draw_rate`, missing where an engine does
        not report one. `status` is the engine's own (`"succeeded"` unless it
        returned a structured `"inference_unavailable"`), `"failed"` for an
        engine that raised, or `"not_run"` for one dropped as invalid for the
        panel; `reason` explains any status but `"succeeded"`. The first `"succeeded"` row
        is the headline engine, else the first `"inference_unavailable"` one.
        """
        rows: list[dict[str, Any]] = []
        for label, bounds in self._state.inference_bounds.items():
            row: dict[str, Any] = {
                "engine": label,
                "status": bounds.get("status", "succeeded"),
                "reason": bounds.get("status_reason", bounds.get("reason")),
                "ci_method": bounds.get("method"),
                "ci_tails": bounds.get("ci_tails", "two"),
            }
            row.update({key: bounds.get(key) for key in _ENGINE_KEYS})
            rows.append(row)
        for label, reason in self._state.inference_failures.items():
            status = "not_run" if reason.startswith("not run") else "failed"
            rows.append({"engine": label, "status": status, "reason": reason})
        columns = ["engine", "status", "reason", "ci_method", "ci_tails"]
        return pd.DataFrame(rows, columns=columns + list(_ENGINE_KEYS))

    # ------------------------------------------------------------------
    # Headline scalars (the first selected inference spec)
    # ------------------------------------------------------------------

    def _effect(self, row: str) -> float:
        eff = self.effects
        if eff.empty or row not in eff.index:
            return float("nan")
        return float(eff.loc[row].iloc[0])

    def _ci_cell(self, col: str, row: str = AVERAGE_EFFECT) -> float:
        """One CI-frame cell, falling back to the estimated-effects frame.

        DID, Mean 2.0 and `StaggeredDIDModel` build their interval in the model,
        leave `cis_for_main_effects` empty and write the same `ci_col` headers
        into the estimated-effects frame. The fallback applies only when `cis`
        is empty, so an SC or SDID fit never reads a bound from the wrong frame.
        `pd.isna` because `StaggeredDIDModel` writes `pd.NA` for a bound it
        could not form, and `float(pd.NA)` raises."""
        frame = self.cis
        if frame.empty:
            frame = self.effects
        if frame.empty or row not in frame.index or col not in frame.columns:
            return float("nan")
        value = frame.loc[row, col]
        return float("nan") if pd.isna(value) else float(value)

    def _headline_bounds(self) -> tuple[str, Mapping[str, Any]] | None:
        items = self._state.inference_bounds.items()
        return next(
            (
                item
                for item in items
                if item[1].get("status", "succeeded") == "succeeded"
            ),
            next(iter(items), None),
        )

    @property
    def inference_result(self) -> InferenceResult | None:
        """The headline engine's typed result, or `None` if no engine returned bounds.

        `None` under `inference=[]` or when every selected engine raised.
        Structured `inference_unavailable` outcomes remain available through
        `extras`, including their status and reason. The result matches
        `cis_for_main_effects`; engine metadata such as `df`, `n_donors` and
        `n_replicates` is preserved in `extras`.
        """
        headline = self._headline_bounds()
        if headline is None:
            return None
        label, bounds = headline
        return InferenceResult.from_bounds(bounds, name=label)

    @property
    def degrees_of_freedom(self) -> int | None:
        """Degrees of freedom behind the headline CI's critical value, or `None`.

        `None` where the engine reports none (test-inversion / conformal CIs,
        `inference=[]`). This is a unit count, not a residual df:
        `n_treated_units + n_donors - 1` for the bootstrap, `n_donors - 1` for
        the placebo, `n_units - 1` for the jackknife (`n_donors - 1` on its
        controls-only variant). It pairs with `se`: the CLT-style engines emit
        both or neither. A non-integral recorded value reads as `None` rather
        than being truncated, the same rule `power/` applies.
        """
        result = self.inference_result
        if result is None:
            return None
        return usable_degrees_of_freedom(result.extras.get("df"))

    @property
    def confidence_level(self) -> float:
        """The model's confidence level."""
        return self._state.confidence_level

    @property
    def ci_tails(self) -> CITails:
        """Sidedness of the headline interval: `"two"`, `"lower"` or `"upper"`.

        `"lower"` / `"upper"` name which bound is FINITE. The untested side is
        `±inf`, so `is_significant` still reads correctly and needs no special
        case.

        Read from the headline engine's recorded value, which also labels the CI
        columns the accessors look up; engines that record none (placebo
        inversion, conformal) read as two-sided. Falls back to the model's
        `ci_tails` only when no engine ran (DID, Mean 2.0 and `StaggeredDIDModel`
        build their own intervals).
        """
        headline = self._headline_bounds()
        if headline is not None:
            return validate_ci_tails(str(headline[1].get("ci_tails", "two")))
        return cast(CITails, self._state.model_ci_tails)

    @property
    def n_treated_units(self) -> int | None:
        """Number of treated units, or `None` if the model does not track it."""
        return self._state.n_treated_units

    @property
    def n_donors(self) -> int | None:
        """Number of donor units, or `None` if the model does not track it."""
        return self._state.n_donors

    @property
    def final_solver(self) -> str | None:
        """The solver that produced the main fit's weights ("CLARABEL", "OSQP",
        "SCS", "CLARABEL_UNREGULARIZED", "SLSQP" or "trust-constr"; "ElasticNet" or "Ridge" for
        `RegularizedSCModel`); anything but the first one tried ("CLARABEL" in cvxpy,
        the requested `scipy_solver`) is a fallback. `None` for a model without
        weights (DID, Mean2). Not in `to_dict()`."""
        return self._state.final_solver

    @property
    def aggregation_method(self) -> str | None:
        """The study's `aggregation_method` (`"mean"` / `"sum"`), or `None`."""
        return self._state.aggregation_method

    @property
    def n_treated_before_aggregation(self) -> int | None:
        """The study's treated-unit count before any aggregation, or `None` when the
        model was not fit from a `StudyConfig`."""
        return self._state.n_treated_before_aggregation

    @property
    def att(self) -> float:
        """Headline average treatment effect (point estimate)."""
        return self._effect(AVERAGE_EFFECT)

    @property
    def relative_att(self) -> float:
        """Headline relative treatment effect (point estimate)."""
        return self._effect(RELATIVE_EFFECT)

    @property
    def relative_lower_ci(self) -> float:
        """Lower CI bound on the scale of `relative_att`.

        For SC/SDID this is the average-effect bound rescaled by the fitted
        counterfactual level, so it ignores uncertainty in that denominator;
        `NaN` for models without a relative CI row (e.g. DID/Staggered).
        """
        return self._ci_cell(
            ci_col(self.confidence_level, "Lower", self.ci_tails), RELATIVE_EFFECT
        )

    @property
    def relative_upper_ci(self) -> float:
        """Upper CI bound on the scale of `relative_att` (see `relative_lower_ci`)."""
        return self._ci_cell(
            ci_col(self.confidence_level, "Upper", self.ci_tails), RELATIVE_EFFECT
        )

    @property
    def relative_ci(self) -> tuple[float, float]:
        """Scale-matched CI for `relative_att` as a `(lower, upper)` tuple."""
        return (self.relative_lower_ci, self.relative_upper_ci)

    @property
    def relative_se(self) -> float | None:
        """Standard error on the scale of `relative_att`, or `None` where absent.

        Absent for test-inversion / conformal CIs, `inference=[]`, or a model
        without a relative CI row. See `relative_lower_ci` for the rescale
        caveat.
        """
        value = self._ci_cell(COL_SE, RELATIVE_EFFECT)
        return None if math.isnan(value) else value

    @property
    def lower_ci(self) -> float:
        """Lower bound of the headline interval.

        `-inf` when `ci_tails` leaves that side open, `NaN` when no interval was
        produced at all. Covers every model: SC / SDID read the engine's CI
        frame, DID / Mean 2.0 / Staggered the estimated-effects frame their own
        builder wrote. `method` / `ci_method` stay empty for the latter, as they
        ran no inference engine, so a summary line can pair a real interval with
        `(no inference)`.
        """
        return self._ci_cell(ci_col(self.confidence_level, "Lower", self.ci_tails))

    @property
    def upper_ci(self) -> float:
        """Upper bound of the headline interval (see `lower_ci`)."""
        return self._ci_cell(ci_col(self.confidence_level, "Upper", self.ci_tails))

    @property
    def ci(self) -> tuple[float, float]:
        """Headline CI as a `(lower, upper)` tuple."""
        return (self.lower_ci, self.upper_ci)

    @property
    def se(self) -> float | None:
        """Standard error of the headline effect, or `None` where absent.

        Absent for test-inversion / conformal CIs, which carry none, and under
        `inference=[]`.
        """
        value = self._ci_cell(COL_SE)
        return None if math.isnan(value) else value

    @property
    def p_value(self) -> float | None:
        """p-value of the headline effect, or `None` where unavailable.

        Its direction follows `ci_tails`, so it is two-sided only on a two-sided
        fit.
        """
        value = self._ci_cell(COL_P_VALUE)
        return None if math.isnan(value) else value

    def _headline_row(self) -> pd.Series | None:
        """The headline engine's first comparison row (see `_headline_bounds`)."""
        comp = self.comparison
        if comp.empty:
            return None
        headline = self._headline_bounds()
        rows = comp[comp["method"] == headline[0]] if headline else comp
        return (rows if not rows.empty else comp).iloc[0]

    @property
    def method(self) -> str:
        """Headline inference engine label (e.g. `placebo`), or `""` if none ran."""
        row = self._headline_row()
        return "" if row is None else str(row["method"])

    @property
    def ci_method(self) -> str:
        """Headline CI construction (e.g. `inversion`, `clt`), or `""`."""
        row = self._headline_row()
        return "" if row is None else str(row["ci_method"])

    @property
    def is_significant(self) -> bool | None:
        """Whether the fit found a nonzero average effect, at `confidence_level`.

        - `True`: it did; a zero average effect is rejected.
        - `False`: it was tested and not rejected. The data are compatible with
          no effect, which is not evidence that there is none.
        - `None`: it was not tested. No inference ran or it failed, or the engine
          detected an effect without testing its average (below).

        The interval decides when it has both bounds: `True` if it excludes zero.
        Otherwise the p-value does, rejecting strictly below
        `1 - confidence_level`, as the test inversions do. The exception is an
        MSPE-ratio inversion that rejects zero but returns no interval: effects
        that cancel out over the post-period do that too, so the average stays
        untested. `None` is falsy; compare with `is False` to mean "tested and
        not significant".
        """
        headline = self._headline_bounds()
        metric = None if headline is None else headline[1].get("metric")
        return _significance(
            self.lower_ci, self.upper_ci, self.p_value, self.confidence_level, metric
        )

    # ------------------------------------------------------------------
    # Views
    # ------------------------------------------------------------------

    def to_frame(self, treated_label: str | None = None) -> pd.DataFrame:
        """Returns the wide, export-oriented results table.

        The canonical source for `model.collate_results()`: main effects + CIs,
        backdating, the placebo sensitivity block, and leading scalar columns,
        per the model's collate spec.

        Args:
            treated_label: If set, written to a leading treated-label column.

        Returns:
            One row per effect.

        Raises:
            NotImplementedError: The model has no collate spec (e.g.
                `StaggeredDIDModel`).
        """
        state = self._state
        spec = state.collate_spec
        if spec is None:
            raise NotImplementedError(
                f"{state.estimator} does not support a collated export "
                f"frame; read `.effects` / `.comparison` or the model's results "
                f"attributes directly."
            )
        # Copy so the snapshot's own frame is never renamed in place.
        collated = state.main_results[KEY_ESTIMATED_EFFECTS].copy()
        if spec.rename_main_to_estimate:
            collated.columns = [COL_ESTIMATE]
        if spec.include_main_cis:
            collated = pd.concat([collated, state.cis], axis=1)
        if state.backdating_results:
            backdating = state.backdating_results[KEY_ESTIMATED_EFFECTS]
            if spec.rename_main_to_estimate:
                backdating = backdating.rename(columns={TREATED_COL: COL_ESTIMATE})
            collated = pd.concat(
                [collated, backdating.add_prefix("[Backdating] ")], axis=1
            )
        for attr_name, prefix in spec.optional_summary_sources:
            results = state.collate_attrs.get(attr_name)
            # An inference-only placebo carries no `KEY_SUMMARY` (it is the
            # sensitivity output), so guard on its presence rather than just a
            # truthy results dict.
            if results and KEY_SUMMARY in results:
                summary = results[KEY_SUMMARY].add_prefix(prefix)
                collated = pd.concat([collated, summary], axis=1)
        collated = collated.reset_index().rename(columns={"index": COL_EFFECT})
        for index, (col_name, attr_name) in enumerate(spec.leading_scalar_cols):
            if attr_name not in state.collate_attrs:
                raise AttributeError(
                    f"{state.estimator} has no attribute {attr_name!r}"
                )
            collated.insert(index, col_name, state.collate_attrs[attr_name])
        if treated_label is not None:
            collated.insert(0, spec.treated_label_col, treated_label)
        return collated

    def _headline(self) -> dict[str, Any]:
        return {
            "att": self.att,
            "relative_att": self.relative_att,
            "lower_ci": self.lower_ci,
            "upper_ci": self.upper_ci,
            "relative_lower_ci": self.relative_lower_ci,
            "relative_upper_ci": self.relative_upper_ci,
            "se": self.se,
            "relative_se": self.relative_se,
            "p_value": self.p_value,
            "is_significant": self.is_significant,
            "confidence_level": self.confidence_level,
            "ci_tails": self.ci_tails,
            "method": self.method,
            "ci_method": self.ci_method,
            "degrees_of_freedom": self.degrees_of_freedom,
            "n_treated_units": self.n_treated_units,
            "n_donors": self.n_donors,
            "aggregation_method": self.aggregation_method,
            "n_treated_before_aggregation": self.n_treated_before_aggregation,
        }

    def _tables(self) -> dict[str, pd.DataFrame]:
        return {
            "effects": self.effects,
            "cis": self.cis,
            "comparison": self.comparison,
            "inference": self.inference_table,
            "weights": self.weights,
            "effect_path": self.effect_path,
            "placebo_summary": self.placebo_summary,
            "backdating": self.backdating,
        }

    def to_dict(self) -> dict[str, Any]:
        """Returns the result as plain JSON values.

        `null` is unavailable and `"Infinity"` / `"-Infinity"` unbounded (see the module
        docstring); `inference_failures` and the `inference` table's `reason`
        say why an engine produced nothing.

        Returns:
            `schema_version`, `estimator`, `headline` (the scalar accessors),
            `tables` (each table as a list of row objects, the index included as
            columns), `inference_failures` and `provenance`.
        """
        return {
            "schema_version": FIT_RESULT_SCHEMA_VERSION,
            "estimator": self._state.estimator,
            "headline": jsonable(self._headline()),
            "tables": {name: jsonable(frame) for name, frame in self._tables().items()},
            "inference_failures": jsonable(self.inference_failures),
            "provenance": jsonable(self.provenance),
        }

    def to_json(self) -> str:
        """Returns `to_dict()` as strict JSON (no NaN or infinity numbers)."""
        return json.dumps(self.to_dict(), allow_nan=False, sort_keys=True)

    def summary(self) -> str:
        """Returns a one-line headline of the fit, plus a second line such as
        `2 treated units averaged into one (mean)` when the fit collapsed several
        treated units.

        A one-sided interval renders its open side with a round bracket, e.g.
        `90% one-sided CI (-inf, -1.48]`, so the sidedness is visible without
        reading `ci_tails`. The interval is formatted as in the plot annotation.

        Without an interval the line says `no 90% CI` and the verdict shows the
        p-value that decided it, or `significance not assessed` when nothing was
        tested (see `is_significant`).

        Returns:
            The headline, e.g.
                `ATT = -10.3863  90% CI [-19.29, -1.48]  (placebo/inversion)  significant`.
        """
        line = _headline_line(self)
        n, method = self.n_treated_before_aggregation, self.aggregation_method
        if method is None or n is None or n <= 1:
            return line
        verb = "summed" if method == "sum" else "averaged"
        return f"{line}\n{n:,} treated units {verb} into one ({method})"

    def __str__(self) -> str:
        return self.summary()

    def __repr__(self) -> str:
        """Echo `summary()` rather than the default object repr, so a bare
        `model.result()` shows the headline as a cell's last expression."""
        return self.summary()


class StaggeredFitResult(FitResult):
    """Typed result snapshot for donor-cell staggered estimators.

    Args:
        model: The fitted `StaggeredSDIDModel` (or subclass) to copy from.
    """

    def __init__(self, model: "StaggeredSDIDModel") -> None:
        super().__init__(model)
        self._cells: dict[str, pd.DataFrame] = {
            "cell_effects": model.cell_effects,
            "cell_diagnostics": model.cell_diagnostics,
            "cell_weights": model.cell_weights,
            "event_study": model.event_study,
            "cell_path": model.residuals(),
        }

    @property
    def cell_effects(self) -> pd.DataFrame:
        """Per-cell effects and aggregation weights, indexed by `cell_id`."""
        return self._cells["cell_effects"]

    @property
    def cell_diagnostics(self) -> pd.DataFrame:
        """Per-cell pre-period RMSPE, regularization parameters and effective donors."""
        return self._cells["cell_diagnostics"]

    @property
    def cell_weights(self) -> pd.DataFrame:
        """Unit and time weights of every cell, one row per weight."""
        return self._cells["cell_weights"]

    @property
    def event_study(self) -> pd.DataFrame:
        """Support-aware pre-fit gaps and post-treatment event-time effects."""
        return self._cells["event_study"]

    @property
    def weights(self) -> pd.DataFrame:
        """Every cell's unit and time weights; `cell_weights` (see `FitResult`)."""
        return self.cell_weights

    @property
    def effect_path(self) -> pd.DataFrame:
        """Observed, counterfactual and gap by cell and date: `model.residuals()`.

        Columns include `cell_id`, the date column, `event_time`, `period`
        (`"pre_fit"` or `"post_treatment"`), `observed`, `predicted` and
        `residual`.
        """
        return self._cells["cell_path"]

    def _tables(self) -> dict[str, pd.DataFrame]:
        return {
            **super()._tables(),
            "cell_effects": self.cell_effects,
            "cell_diagnostics": self.cell_diagnostics,
            "event_study": self.event_study,
        }


__all__ = ["FIT_RESULT_SCHEMA_VERSION", "FitResult", "StaggeredFitResult"]
