# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Analysis of a GEO_LIFT study in geo terms.

`analyze_geo_study` maps a study onto SCMTools: the saved holdout geos are the
holdout arm, the intervention picks which arm is treated, and the saved
specification supplies the estimator, inference, confidence level and
aggregation. Explicit settings survive estimator selection unless overridden.
An estimator the design defaulted, or none saved, is
chosen by rolling-origin cross-validation unless the call passes `estimator`
or `selection`. Effect signs stay raw, so a GO_DARK
study of an effective campaign reports a negative effect.
The analysis runs on the caller's own geo-by-day panel. `ALL_OTHER_GEOS`
analyzes the exposed arm saved from a design, dropping other panel geos with a
warning, and otherwise every panel geo outside the holdout. Geos the settings
record as switched mid-study are left out, with a warning. Settings for a
submitted study are checked against Meta's record when the caller passes a
`connection`; without one, the result flags them as not checked.

The study's times become panel days in the timezone the settings keep from the
study's start, unless the caller passes another: a study that starts at midnight
in New York starts on that day there. Settings without one, such as those read
from Meta's record, use `DEFAULT_TIMEZONE`, US Pacific. The first treated day is
the calendar date of `start_time`; when the caller passes neither a timezone nor
that day, a start that is not at midnight warns. The last post-period day,
inclusive, is the panel's last day, capped at the declared end day: the date of
`end_time`, or the day before when `end_time` is at midnight, since the end is
exclusive. A panel that stops before the declared end day is analyzed through
its last day, with a warning that the result keeps in `validity_warnings`, and
`panel_complete` is False. A caller can pass either day instead.
"""

from __future__ import annotations

import contextlib
import io
import json
import math
import warnings
from collections.abc import Collection, Mapping, Sequence
from dataclasses import dataclass, field, replace
from datetime import datetime, timedelta
from enum import Enum
from typing import Any, cast, Literal, TypedDict
from zoneinfo import ZoneInfo

import pandas as pd

from .declaration import _CI_METHODS, SavedSettings
from .design import (
    _aligned,
    _boundary,
    _check_estimator_name,
    _geo_list,
    _outcome_rows,
    _plot_words,
    DEFAULT_ESTIMATORS,
    InferenceEngine,
    Intervention,
    Selection,
)
from .geo import (
    _mixed_levels_message,
    _panel_days,
    _skipped_days_message,
    geo_study_config,
    GeoLevel,
    KNOWN_GEO_LEVELS,
    known_levels,
    treated_and_donor_geos,
)
from .scmtools import (
    _untagged,
    CVSelection,
    FitResult,
    inference_to_dict,
    model_from_specification,
    ModelConfig,
    NumericalError,
    PlotConfig,
    SCModel,
    SCMToolsWarning,
    SDIDModel,
    select_estimator_by_cv,
    StudyConfig,
)
from .submission import (
    Connection,
    read_geo_study,
    reconcile_settings,
    StudyDeclarationAPIError,
)

SCHEMA_VERSION = 2
DEFAULT_TIMEZONE = "America/Los_Angeles"


class _AllOtherGeos(Enum):
    ALL_OTHER_GEOS = "ALL_OTHER_GEOS"


#: `exposed` value meaning the settings' saved exposed arm, or every panel geo
#: outside the holdout when the settings save none.
ALL_OTHER_GEOS = _AllOtherGeos.ALL_OTHER_GEOS

AnalysisStatus = Literal[
    "succeeded", "fit_failed", "inference_unavailable", "inference_disabled"
]
EstimatorSource = Literal["saved", "default", "override", "selected"]
MetaRecordCheck = Literal["matched", "followed", "not_checked", "stopped"]
# How the summary words each status, in the order its outcome list shows them.
_FIT_OUTCOMES: dict[str, str] = {
    "succeeded": "succeeded",
    "fit_failed": "fit failed",
    "inference_unavailable": "no interval",
    "inference_disabled": "inference turned off",
}
_META_RECORD_TEXT: dict[str, str] = {
    "matched": "checked; it matches the saved settings",
    "followed": "checked; the settings now follow it (see validity_warnings)",
    "not_checked": "not checked; pass connection=CONNECTION to check it",
    "stopped": "not read; the study was stopped",
}

_SINGLE_TREATED_ESTIMATORS: frozenset[str] = frozenset(
    {"SC", "SC_noInt", "ASC", "ASC_noInt"}
)
_UNDEFINED_RELATIVE = (
    "the relative effect is undefined: the fitted post-period counterfactual "
    "mean is not positive."
)
_INFERENCE_FIELDS: frozenset[str] = frozenset(
    {
        "lower_ci",
        "upper_ci",
        "relative_lower_ci",
        "relative_upper_ci",
        "se",
        "relative_se",
        "p_value",
        "degrees_of_freedom",
    }
)


class CandidateScore(TypedDict):
    """One candidate's held-out cross-validated mean squared error."""

    model: str
    score: float | None  # None when the candidate failed
    error: str | None


class SelectionRecord(TypedDict):
    """What `analyze_geo_study(selection=...)` did: the objective, the winning
    estimator (None when none won, with `error`), and each candidate's score,
    in candidate order."""

    objective: Selection
    estimator: str | None
    error: str | None
    candidates: list[CandidateScore]


def _count(n: int, noun: str) -> str:
    return f"{n} {noun}{'' if n == 1 else 's'}"


def _arm_list(geos: Sequence[str], arm: str) -> tuple[str, ...]:
    """`_geo_list` pieces led by the count and arm, e.g. `3 holdout geos: ...`."""
    if not geos:
        return (_count(0, f"{arm} geo"),)
    first, *rest = _geo_list(geos)
    return (f"{_count(len(geos), f'{arm} geo')}:{first.partition(':')[2]}", *rest)


@_boundary
@dataclass(frozen=True, kw_only=True)
class GeoAnalysis:
    """The SCMTools result of a GEO_LIFT study, with its geo context.

    `status` is "succeeded" when the headline interval is available, "fit_failed" when
    the fit raised SCMTools' `NumericalError`, e.g. a solver that did not
    converge, "inference_unavailable" when no engine produced an interval, and
    "inference_disabled" when inference is `[]`, as saved or passed.
    Caller errors and any other exception from the fit raise instead.

    Attributes:
        status: Outcome of the analysis.
        reason: Why `status` is not "succeeded".
        settings: The settings analyzed, reconciled with Meta's record when
            checked, with `exposed_geos` set to the exposed arm.
        intervention: LAUNCH treats the exposed geos; GO_DARK the holdout geos.
        geo_levels: Names of the distinct known geo levels among the treated
            and donor geos, sorted; more than one needs `allow_mixed_levels`.
        holdout_geos: The holdout geos analyzed, sorted: the settings'
            `holdout_geos` less any `switched_geos`.
        exposed_geos: The exposed geos analyzed, sorted; `ALL_OTHER_GEOS`
            resolved, less any `switched_geos`.
        treated_geos: Geos whose exposure changes, sorted.
        donor_geos: Geos that keep their exposure, sorted.
        treatment_ds: First treated day.
        post_end_ds: Last post-period day.
        panel_complete: False when the panel stops before the declared end day
            and the post-period ends on the panel's last day instead, with a
            warning; True otherwise, including when the caller passes
            `post_end_ds`.
        validity_warnings: The text of each warning the analysis emitted
            about the result's validity, once each: settings that differ from
            Meta's record or were not checked against it, the panel stopping before
            the declared end day, days absent for every geo that were skipped,
            panel geos dropped outside the saved arms,
            switched geos left out, geo IDs that mix known levels, a change to
            the saved specification, a selection's warnings, and every
            `Warning` (including `InferenceWarning`) the fit raised,
            such as donors far from the treated level. The fit's warnings are
            also re-emitted. Empty when none fired.
        timezone: The timezone that turned a saved time into
            `treatment_ds` or `post_end_ds`; None when the caller passed both.
        estimator: SCMTools estimator name, e.g. "GSDID".
        estimator_source: "saved" from the specification, "default" from the
            treated-geo count when the specification names none, "override"
            from a call's `estimator` other than the saved one, or "selected"
            by its `selection`.
        aggregation_method: How the treated geos were collapsed, if at all.
        zero_filled_cells: Geo-days filled with a zero outcome.
        result: The fit, or None when it failed.
        selection: The `SelectionRecord` when the call passed `selection`;
            None otherwise.
        meta_record: How settings with a study ID were checked against Meta's
            record: "matched" or "followed" (the settings now follow it) after
            a read with `connection`, "not_checked" without one, or "stopped"
            for a study `stop_geo_study` stopped, which is not read. None for
            settings without a study ID.

    `plot` draws the fit with SCMTools' plots; the fitted model behind them is
    kept only in memory, never in `to_dict` or `to_json`. `summary()`, which is
    also the repr, gives an overview as plain text.
    """

    status: AnalysisStatus
    reason: str | None
    settings: SavedSettings
    intervention: Intervention
    geo_levels: tuple[str, ...]
    holdout_geos: tuple[str, ...]
    exposed_geos: tuple[str, ...]
    treated_geos: tuple[str, ...]
    donor_geos: tuple[str, ...]
    treatment_ds: pd.Timestamp
    post_end_ds: pd.Timestamp
    panel_complete: bool
    timezone: str | None
    estimator: str
    estimator_source: EstimatorSource
    aggregation_method: str | None
    zero_filled_cells: int
    result: FitResult | None
    validity_warnings: tuple[str, ...] = ()
    selection: SelectionRecord | None = None
    meta_record: MetaRecordCheck | None = None
    _model: SCModel | SDIDModel | None = field(default=None, repr=False, compare=False)

    def plot(self, **kwargs: Any) -> None:
        """Plots the fit with the fitted SCMTools model's `plot`, in the GeoLift
        style unless `style` is passed; `style="classic"` draws SCMTools' plots.

        Draws observed against counterfactual outcomes of the treated geos
        (the holdout under GO_DARK, the exposed geos under LAUNCH), titled
        with the relative effect and its interval, with the time weights under
        an SDID-family fit; then the daily gap and its running total, which
        ends at the days times the average effect; the same two charts for the
        backdating check; the placebo check for one treated geo; and the
        top-weighted donor geos' trends. The plots name the treated arm
        ("Holdout Geo", "Holdout Geos (Mean)", "Exposed Geos (Sum)") and count
        holdout or exposed geos and donor geos; a `config`'s labels and then the
        call's `labels` win over these geo words, as does `treated_label`.

        Args:
            **kwargs: Passed to the model's `plot`, e.g. `style`,
                `show_figures`, `save_figures`, `file_path`, `outcome_label`,
                `labels` or `show_weighted_donor_trends`.

        Raises:
            ValueError: The fit failed, or the analysis was built other than
                by `analyze_geo_study`, so it holds no fit.
        """
        if self._model is None:
            raise ValueError(
                f"there is no fit to plot: {self.reason}"
                if self.status == "fit_failed"
                else "there is no fit to plot; `analyze_geo_study` keeps it."
            )
        geo_words = _plot_words(self.intervention)
        # The geo words are this wrapper's defaults, under a `config`'s labels;
        # SCMTools merges the call's `labels` over both.
        config = kwargs.pop("config", None)
        given: dict[str, Any] = config.as_kwargs() if config is not None else {}
        given["labels"] = {**geo_words, **(given.get("labels") or {})}
        self._model.plot(
            style=kwargs.pop("style", "geolift"),
            config=PlotConfig(**given),
            **kwargs,
        )

    def _study_days_analyzed(self) -> int | None:
        """Study days the fit's path holds; None without a dated path. Fewer
        than the calendar days means days absent for every geo were skipped."""
        path = None if self.result is None else self.result.effect_path
        if path is None or not len(path) or path["post"].isna().any():
            return None
        days = pd.DatetimeIndex(path.loc[path["post"].astype(bool), "date"]).unique()
        return int(((days >= self.treatment_ds) & (days <= self.post_end_ds)).sum())

    def summary(self) -> str:
        """The fit's outcome, estimator, arms, study days, effect and warnings, as
        aligned plain-text lines for `print`.

        The Fit row gives the outcome in words, such as `succeeded` or `no
        interval`, with its detail, and the row under it lists every outcome.
        The Estimator row says where the estimator came from. The Treated and
        Donors rows name their arm (holdout or exposed) and list its geos: the
        count and at most 30 geos, wrapped at 88 characters. The effect line
        gives the effect in outcome units per day, its interval and engine, and
        whether it is significant at the interval's level; the relative effect
        and its interval follow as percentages. When the fit collapsed several
        treated geos, an Aggregation row says how, e.g. "2 holdout geos averaged
        into one (mean)". When the call selected the estimator, a Selection row
        gives each candidate's held-out mean squared error, lowest first,
        marking the winner and the candidates that failed. For settings with
        a study ID, a Meta's record row under the fit says whether they were
        checked against Meta's record.
        An unavailable value shows its reason.
        """
        go_dark = self.intervention is Intervention.GO_DARK
        treated, donors = ("holdout", "exposed") if go_dark else ("exposed", "holdout")
        days = (self.post_end_ds - self.treatment_ds).days + 1
        first, last = self.treatment_ds.date(), self.post_end_ds.date()
        span = f"{first} to {last} ({_count(days, 'day')})"
        analyzed = self._study_days_analyzed()
        if analyzed is not None and analyzed < days:
            span = (
                f"{first} to {last} ({analyzed} of {_count(days, 'day')}; "
                f"{days - analyzed} absent for every geo)"
            )
        warned = len(self.validity_warnings)
        result = self.result
        rows: list[tuple[str, str | tuple[str, ...]]] = [
            *_outcome_rows(
                "Fit",
                _FIT_OUTCOMES,
                self.status,
                self.reason or "fit and interval available",
            ),
            *(
                []
                if self.meta_record is None
                else [("Meta's record", _META_RECORD_TEXT[self.meta_record])]
            ),
            ("Estimator", self._estimator_line()),
            *self._selection_rows(),
            ("Treated", _arm_list(self.treated_geos, treated)),
            ("Donors", _arm_list(self.donor_geos, donors)),
            ("Study days", span),
            ("Effect", self._effect()),
        ]
        n = None if result is None else result.n_treated_before_aggregation
        method = None if result is None else result.aggregation_method
        if method is not None and n is not None and n > 1:
            verb = "summed" if method == "sum" else "averaged"
            rows.append(
                ("Aggregation", f"{n} {treated} geos {verb} into one ({method})")
            )
        rows += [
            ("Relative effect", self._relative_effect()),
            ("Validity warnings", str(warned) if warned else "none"),
        ]
        return _aligned(rows)

    def _estimator_line(self) -> str:
        source = self.estimator_source
        if source == "selected" and self.selection is not None:
            how = f"chosen by {self.selection['objective']} cross-validation"
        elif source == "default":
            count = (
                "one treated geo"
                if len(self.treated_geos) == 1
                else "several treated geos"
            )
            how = f"GeoLift's default for {count}"
        else:
            how = (
                "from the saved settings"
                if source == "saved"
                else "passed to this call"
            )
        return f"{self.estimator}, {how}"

    def _effect(self) -> str:
        """The effect per day with its interval, engine and whether it is
        significant at the interval's level; with no interval, the p-value
        decides, as in `FitResult.summary()`."""
        result = self.result
        if result is None:
            return f"unavailable: {self.reason}"
        att = f"ATT = {result.att:.4f}"
        bounds = _bounds(result.lower_ci, result.upper_ci, ".4f")
        if not result.method or (bounds is None and result.p_value is None):
            return f"{att}  no interval"
        level = f"{result.confidence_level * 100:.4g}"
        label = "CI" if result.ci_tails == "two" else "one-sided CI"
        interval = (
            f"no {level}% {label}" if bounds is None else f"{level}% {label} {bounds}"
        )
        method = result.ci_method
        engine = ", ".join(
            [
                result.method,
                *(
                    []
                    if method is None
                    else [_CI_METHODS.get(method, f"{method} interval")]
                ),
            ]
        )
        return f"{att}  {interval}  ({engine})  {_verdict(result, bounds is None)}"

    def _selection_rows(self) -> list[tuple[str, tuple[str, ...]]]:
        record = self.selection
        if record is None:
            return []
        scored = sorted(
            record["candidates"],
            key=lambda c: math.inf if c["score"] is None else c["score"],
        )
        pieces = [f"{record['objective']} mean MSE:"]
        for c in scored:
            score = "failed" if c["score"] is None else f"{c['score']:.4g}"
            winner = " (winner)" if c["model"] == record["estimator"] else ""
            pieces.append(f"{c['model']} {score}{winner},")
        pieces[-1] = pieces[-1].removesuffix(",")
        return [("Selection", tuple(pieces))]

    def _relative_effect(self) -> str:
        result = self.result
        if result is None:
            return f"unavailable: {self.reason}"
        if not math.isfinite(result.relative_att):
            return f"unavailable: {_UNDEFINED_RELATIVE}"
        effect = f"{result.relative_att:.2%}"
        lower, upper = result.relative_ci
        if math.isnan(lower) or math.isnan(upper):
            why = (
                self.reason
                if self.status != "succeeded"
                else f"the headline engine {result.method!r} does not report it."
            )
            return f"{effect}  CI unavailable: {why}"
        level = f"{result.confidence_level * 100:.4g}"
        label = "CI" if result.ci_tails == "two" else "one-sided CI"
        return f"{effect}  {level}% {label} {_bounds(lower, upper, '.2%')}"

    def __repr__(self) -> str:
        """`summary()`, so a bare analysis as a cell's last expression shows it."""
        return self.summary()

    def _unavailable(self, result: Mapping[str, Any] | None) -> dict[str, str]:
        """Why each null headline value of `result`, a `FitResult.to_dict()`,
        is null; `{"result": reason}` when the fit failed."""
        if result is None:
            return {"result": self.reason or "the fit failed."}
        headline = result["headline"]
        return {
            name: self._null_reason(name, headline)
            for name, value in headline.items()
            if value is None
        }

    def _null_reason(self, name: str, headline: Mapping[str, Any]) -> str:
        inference = name in _INFERENCE_FIELDS or name == "is_significant"
        if inference and self.status != "succeeded":
            return self.reason or self.status
        if name.startswith("relative_") and headline["relative_att"] is None:
            return _UNDEFINED_RELATIVE
        if name == "is_significant":
            return (
                f"the headline engine {headline['method']!r} did not test the average "
                "effect."
            )
        if name in _INFERENCE_FIELDS:
            return f"the headline engine {headline['method']!r} does not report it."
        return f"{self.estimator} does not report it."

    def to_dict(self) -> dict[str, Any]:
        """Plain JSON values under a top-level `schema_version`.

        `result` is `FitResult.to_dict()`, where `null` is unavailable and
        `"Infinity"` / `"-Infinity"` unbounded; `unavailable` gives the reason for each
        null headline value, and `result` itself is null when the fit failed.
        Version 2: `status` and the engines' statuses read "succeeded"; version 1
        used "ok".
        """
        result = None if self.result is None else self.result.to_dict()
        return {
            "schema_version": SCHEMA_VERSION,
            "status": self.status,
            "reason": self.reason,
            "validity_warnings": list(self.validity_warnings),
            "unavailable": self._unavailable(result),
            "geo": {
                "intervention": self.intervention.value,
                "levels": list(self.geo_levels),
                "holdout_geos": list(self.holdout_geos),
                "exposed_geos": list(self.exposed_geos),
                "treated_geos": list(self.treated_geos),
                "donor_geos": list(self.donor_geos),
                "treatment_ds": self.treatment_ds.date().isoformat(),
                "post_end_ds": self.post_end_ds.date().isoformat(),
                "panel_complete": self.panel_complete,
                "timezone": self.timezone,
                "zero_filled_cells": self.zero_filled_cells,
            },
            "analysis": {
                "estimator": self.estimator,
                "estimator_source": self.estimator_source,
                "aggregation_method": self.aggregation_method,
                "selection": None if self.selection is None else dict(self.selection),
                "meta_record": self.meta_record,
            },
            "settings": self.settings.to_dict(),
            "result": result,
        }

    def to_json(self) -> str:
        return json.dumps(self.to_dict(), allow_nan=False, sort_keys=True)


def _route(
    specification: Mapping[str, Any], n_treated: int
) -> tuple[dict[str, Any], EstimatorSource, str | None]:
    """The specification to build the model from, where its estimator came
    from, and the treated-geo aggregation."""
    spec = dict(specification)
    source: EstimatorSource = "saved"
    if spec.get("estimator") is None:
        single, several = DEFAULT_ESTIMATORS
        spec["estimator"] = single if n_treated == 1 else several
        source = "default"
    aggregation = spec.get("aggregation_method")
    if (
        aggregation is None
        and n_treated > 1
        and spec["estimator"] in _SINGLE_TREATED_ESTIMATORS
    ):
        aggregation = "mean"
    return spec, source, aggregation


def _check_choices(
    estimator: str | None,
    selection: Selection | None,
    aggregation_method: str | None,
    confidence_level: float | None,
    ci_tails: str | None,
) -> None:
    _check_estimator_name("`estimator`", estimator)
    # The models' type and range checks, before any read or fit.
    overrides: dict[str, Any] = {
        "confidence_level": confidence_level,
        "ci_tails": ci_tails,
    }
    ModelConfig(
        **{name: value for name, value in overrides.items() if value is not None}
    )
    if selection is not None and (estimator, aggregation_method) != (None, None):
        raise ValueError(
            "`selection` chooses the estimator and keeps a saved explicit "
            "aggregation, else gives each candidate its own; pass neither "
            "`estimator` nor `aggregation_method` with it."
        )
    if estimator is not None:
        try:
            model_from_specification(
                {"estimator": estimator, "confidence_level": 0.95, "ci_tails": "two"}
            )
        except ValueError:
            raise ValueError(
                f"`estimator` {estimator!r} is not an estimator: use 'SC', 'ASC', "
                "'SDID' or 'GSDID', or a variant: 'SC_noInt' or 'ASC_noInt' without "
                "the intercept, 'SDID_noTW' or 'GSDID_noTW' without time weights."
            ) from None


def _with_overrides(
    specification: Mapping[str, Any],
    estimator: str | None,
    inference: Sequence[InferenceEngine] | None,
    confidence_level: float | None,
    ci_tails: str | None,
    aggregation_method: str | None,
) -> tuple[dict[str, Any], list[str], list[str]]:
    """The specification to fit, with the call's values over the saved ones;
    each change to a saved value, as text; and those of the changes that follow
    from the estimator. Keep the design's resolved defaults when CV picks
    the same estimator. A specification saved without the default flags keeps
    its inference as chosen and treats its aggregation as a default, which is
    how it was saved."""
    spec = dict(specification)
    changes: list[str] = []
    follows: list[str] = []
    if estimator not in (None, specification.get("estimator")):
        dropped = [
            key
            for key, passed, defaulted in (
                ("inference", inference, spec.get("inference_default") is True),
                (
                    "aggregation_method",
                    aggregation_method,
                    spec.get("aggregation_default") is not False,
                ),
            )
            if passed is None and defaulted and spec.get(key) is not None
        ]
        for key in dropped:
            spec[key] = None
        if dropped:
            changes.append(
                f"the saved {' and '.join(dropped)} dropped for {estimator!r}"
            )
            follows.append(changes[-1])
    for key, value in (
        ("estimator", estimator),
        (
            "inference",
            None if inference is None else [inference_to_dict(e) for e in inference],
        ),
        ("confidence_level", confidence_level),
        ("ci_tails", ci_tails),
        ("aggregation_method", aggregation_method),
    ):
        if value is None:
            continue
        saved = specification.get(key)
        unset = key not in specification or (key == "estimator" and saved is None)
        if not unset and saved != value:
            changes.insert(0, f"{key} {_shown(value)} instead of {_shown(saved)}")
            if key == "estimator":
                follows.append(changes[0])
        spec[key] = value
    return spec, changes, follows


def _departure(
    changes: Sequence[str], follows: Collection[str], automatic: bool
) -> list[str]:
    """Notes for the changes to saved values. Each warns, except, when
    `automatic`, the ones in `follows`, which only get a note."""
    quiet = [change for change in changes if automatic and change in follows]
    loud = [change for change in changes if change not in quiet]
    notes: list[str] = []
    for group, warn in ((loud, True), (quiet, False)):
        if not group:
            continue
        notes.append(
            "the analysis departs from the saved specification: "
            f"{'; '.join(group)}. A design's MDE and power describe the saved "
            "specification, not this readout."
        )
        if warn:
            warnings.warn(notes[-1], SCMToolsWarning, stacklevel=3)
    return notes


def _shown(value: object) -> str:
    """A specification value for a message; inference lists show engine names."""
    if isinstance(value, list):
        return "[" + ", ".join(str(e.get("name", e)) for e in value) + "]"
    return repr(value)


def _objective(
    estimator: str | None, selection: Selection | None, saved: Mapping[str, Any]
) -> Selection | None:
    """The cross-validation objective to choose the estimator by: `selection`,
    or "rolling_origin" when the call chooses nothing and the design defaulted
    its estimator or saved none."""
    if estimator is not None or selection is not None:
        return selection
    if saved.get("estimator") is None or saved.get("estimator_default") is True:
        return "rolling_origin"
    return None


def _select_estimator(
    study: StudyConfig,
    objective: Selection,
    verbose: bool,
    automatic: bool,
    saved: str | None,
) -> tuple[str | None, SelectionRecord, list[str]]:
    """The cross-validated winner on `study`'s pre-period (None when none
    won), its record, and the text of each warning it raised, which it
    re-emits. When `automatic`, it adds a note naming the winner and the
    `saved` estimator the design defaulted to, or that none was saved. When
    none won, it adds a note that also warns unless `automatic`. Unless
    `verbose`, the candidates' fit reports are dropped."""
    report = (
        contextlib.nullcontext()
        if verbose
        else contextlib.redirect_stdout(io.StringIO())
    )
    with warnings.catch_warnings(record=True) as caught, report:
        warnings.simplefilter("always")
        # Each fold's study repeats the engine's gap warning; the analysis
        # names the skipped days once.
        warnings.filterwarnings("ignore", ".*unevenly spaced", SCMToolsWarning)
        # The final fit below provides diagnostics. This model only verifies
        # that the winning candidate fits the full study.
        cv = select_estimator_by_cv(
            study, objective=objective, inference=[], diagnostics=False
        )
    cv.release_models()
    for warning in caught:
        warnings.warn(str(warning.message), warning.category, stacklevel=3)
    notes = [
        _untagged(str(w.message))
        for w in caught
        if issubclass(w.category, SCMToolsWarning)
    ]
    if cv.estimator is None:
        notes.append(
            f"cross-validated selection chose no estimator ({cv.error}), so the "
            "analysis fits the saved or default estimator."
        )
        if not automatic:
            warnings.warn(notes[-1], SCMToolsWarning, stacklevel=3)
    elif automatic:
        reason = (
            "no estimator was saved, so rolling-origin cross-validation chose "
            f"{cv.estimator}"
            if saved is None
            else f"the design used {saved}, GeoLift's default, so rolling-origin "
            f"cross-validation chose {cv.estimator} for the analysis"
        )
        notes.append(f"{reason}; pass `estimator=` to fit one estimator instead.")
    return cv.estimator, _selection_record(cv), notes


def _selection_record(cv: CVSelection) -> SelectionRecord:
    """The JSON-ready record of a cross-validated selection."""
    return {
        "objective": cv.objective,
        "estimator": cv.estimator,
        "error": cv.error or None,
        "candidates": [
            {
                "model": c.model,
                "score": c.score if math.isfinite(c.score) else None,
                "error": c.error or None,
            }
            for c in cv.candidates
        ],
    }


def _bounds(lower: float, upper: float, fmt: str) -> str | None:
    """`[lower, upper]`, with a round bracket on an infinite side; None when
    either bound is missing."""
    if math.isnan(lower) or math.isnan(upper):
        return None
    low = "-inf" if math.isinf(lower) else format(lower, fmt)
    high = "inf" if math.isinf(upper) else format(upper, fmt)
    opened = "(" if math.isinf(lower) else "["
    closed = ")" if math.isinf(upper) else "]"
    return f"{opened}{low}, {high}{closed}"


def _verdict(result: FitResult, no_interval: bool) -> str:
    """`result.is_significant` in the words of `FitResult.summary()`, with the
    p-value when no interval is there to show what decided it."""
    significant, p_value = result.is_significant, result.p_value
    if significant is None and p_value is None:
        return "significance not assessed"
    if significant is None:
        return f"effect detected (p = {p_value:.4g}), its average not tested"
    verdict = "significant" if significant else "not significant"
    return f"{verdict} (p = {p_value:.4g})" if no_interval else verdict


def _inference_status(
    spec: Mapping[str, Any], result: FitResult
) -> tuple[AnalysisStatus, str | None]:
    if spec.get("inference") == []:
        return "inference_disabled", "inference is disabled (inference=[])."
    table = result.inference_table
    if result.inference_result is None:
        reasons = [r for r in table["reason"] if isinstance(r, str)]
        return "inference_unavailable", "; ".join(reasons) or (
            "no inference engine produced an interval."
        )
    headline = table.iloc[0]
    if headline["status"] != "succeeded":
        return "inference_unavailable", str(headline["reason"])
    return "succeeded", None


def _day(name: str, value: pd.Timestamp | str) -> pd.Timestamp:
    day = pd.Timestamp(value)
    if not isinstance(day, pd.Timestamp) or day != day.normalize():
        raise ValueError(f"`{name}` must be a calendar day; got {value!r}.")
    return day


def _study_day(
    name: str, given: pd.Timestamp | str | None, time: datetime, timezone: str
) -> tuple[pd.Timestamp, bool]:
    """`given` as a day, else the calendar date of `time` in `timezone`, and
    whether the date was derived."""
    if given is not None:
        return _day(name, given), False
    return _day(name, time.astimezone(ZoneInfo(timezone)).date().isoformat()), True


def _study_timezone_message(settings: SavedSettings, timezone: str) -> str | None:
    """The warning when the study does not start at midnight in `timezone`, the
    usual sign that its days are in another timezone, else None."""
    local = settings.start_time.astimezone(ZoneInfo(timezone))
    if (local.hour, local.minute, local.second) == (0, 0, 0):
        return None
    source = (
        "the default, since the settings hold no timezone"
        if settings.timezone is None
        else "the settings' timezone"
    )
    return (
        f"`start_time` is {local:%Y-%m-%d %H:%M:%S} in {timezone} ({source}), not "
        f"midnight; the first treated day is {local.date().isoformat()}. If the "
        "panel's days are in another timezone, pass `timezone=`; to set the day "
        "itself, pass `treatment_ds=`."
    )


def _post_end_day(
    given: pd.Timestamp | str | None,
    panel: pd.DataFrame,
    date_var: str,
    end_time: datetime,
    timezone: str,
) -> tuple[pd.Timestamp, bool, str | None]:
    """`given` as a day, else the panel's last day capped at the declared end
    day, whether the declared end day was derived, and the warning emitted
    when the panel stops before it."""
    if given is not None:
        return _day("post_end_ds", given), False, None
    # `end_time` is exclusive and in whole seconds, so the last study second
    # sets the day.
    declared, _ = _study_day(
        "post_end_ds", None, end_time - timedelta(seconds=1), timezone
    )
    last = pd.Timestamp(pd.to_datetime(panel[date_var]).max())
    if not isinstance(last, pd.Timestamp) or pd.isna(last):
        raise ValueError("the panel has no dates.")
    if last >= declared:
        return declared, True, None
    message = (
        f"the panel ends on {last.date().isoformat()}, before the declared end "
        f"day {declared.date().isoformat()} in {timezone}; the post-period runs "
        "through the panel's last day."
    )
    warnings.warn(message, SCMToolsWarning, stacklevel=3)
    return last, True, message


def _exposed_arm(
    exposed: Collection[str] | _AllOtherGeos,
    panel: pd.DataFrame,
    geo_var: str,
    holdout: Collection[str],
) -> tuple[str, ...]:
    if exposed is ALL_OTHER_GEOS:
        if geo_var not in panel.columns:
            raise ValueError(f"`geo_var` {geo_var!r} is not a column in panel.")
        exposed = set(panel[geo_var].dropna()) - set(holdout)
    if isinstance(exposed, str):
        raise TypeError(
            f"`exposed` must be geo IDs or ALL_OTHER_GEOS; got {exposed!r}."
        )
    return tuple(sorted(exposed))


def _keep_saved_arms(
    panel: pd.DataFrame, geo_var: str, geos: Collection[str]
) -> tuple[pd.DataFrame, str | None]:
    """The panel without geos outside `geos`, and a warning naming the dropped
    geos, or None when none were dropped. Rows with no geo code stay, so
    `geo_study_config` still rejects them."""
    if geo_var not in panel.columns:
        raise ValueError(f"`geo_var` {geo_var!r} is not a column in panel.")
    keep = panel[geo_var].isin(geos) | panel[geo_var].isna()
    dropped = sorted(map(str, set(panel.loc[~keep, geo_var])))
    if not dropped:
        return panel, None
    message = (
        f"`ALL_OTHER_GEOS` analyzes the saved exposed arm, so {len(dropped)} "
        f"panel geos outside the saved arms were dropped, e.g. {dropped[:5]}; "
        "set `exposed_geos=None` on the settings to analyze every panel geo."
    )
    warnings.warn(message, SCMToolsWarning, stacklevel=3)
    return panel[keep], message


def _leave_out_switched(
    panel: pd.DataFrame,
    geo_var: str,
    switched: Collection[str],
    arms: Collection[str],
) -> tuple[pd.DataFrame, str | None]:
    """The panel without the switched geos, and a warning naming those in the
    arms or the panel, or None when there are none."""
    if not switched:
        return panel, None
    if geo_var not in panel.columns:
        raise ValueError(f"`geo_var` {geo_var!r} is not a column in panel.")
    left_out = sorted(set(switched) & (set(arms) | set(panel[geo_var].dropna())))
    if not left_out:
        return panel, None
    message = (
        f"geos {left_out[:5]} switched arms after the study started, so they are "
        "left out of the analysis."
    )
    warnings.warn(message, SCMToolsWarning, stacklevel=3)
    return panel[~panel[geo_var].isin(switched)], message


def _checked_against_meta(
    settings: SavedSettings, connection: Connection | None
) -> tuple[SavedSettings, list[str], MetaRecordCheck | None]:
    """The settings to analyze, the warnings checking them gave, and how they
    were checked, as `GeoAnalysis.meta_record` records it.

    Settings for a submitted study are reconciled with Meta's record when a
    `connection` is passed, and kept as saved with a warning otherwise.
    Unsubmitted settings, and a study `stop_geo_study` stopped, which Meta no
    longer shows, are kept as saved; one stopped before its start is refused."""
    stop = settings.canceled_time
    if stop is not None and stop <= settings.start_time:
        raise ValueError(
            f"study {settings.study_id} was stopped at {stop}, before its start "
            f"{settings.start_time}, so it never ran and there is nothing to "
            "analyze."
        )
    if settings.study_id is None:
        return settings, [], None
    if stop is not None:
        return settings, [], "stopped"
    if connection is None:
        message = (
            f"the settings for study {settings.study_id} were not checked against "
            "Meta's record; pass `connection=CONNECTION` to check them."
        )
        warnings.warn(message, SCMToolsWarning, stacklevel=3)
        return settings, [message], "not_checked"
    try:
        study = read_geo_study(settings.study_id, **connection)
    except StudyDeclarationAPIError as exc:
        raise StudyDeclarationAPIError(
            f"reading study {settings.study_id} to check the settings failed "
            f"({exc.message}); fix that and retry, or leave out `connection` to "
            "analyze the saved settings as they are.",
            code=exc.code,
            error_subcode=exc.error_subcode,
            fbtrace_id=exc.fbtrace_id,
            error_data=exc.error_data,
            hint=exc.hint,
        ) from exc
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        checked = reconcile_settings(settings, study)
    for warning in caught:
        warnings.warn(str(warning.message), warning.category, stacklevel=3)
    messages = [_untagged(str(warning.message)) for warning in caught]
    return checked, messages, "followed" if messages else "matched"


@_boundary
def analyze_geo_study(
    panel: pd.DataFrame,
    settings: SavedSettings,
    *,
    exposed: Collection[str] | _AllOtherGeos,
    outcome_var: str,
    geo_var: str,
    date_var: str,
    estimator: str | None = None,
    selection: Selection | None = None,
    inference: Sequence[InferenceEngine] | None = None,
    confidence_level: float | None = None,
    ci_tails: Literal["two", "lower", "upper"] | None = None,
    aggregation_method: Literal["mean", "sum"] | None = None,
    treatment_ds: pd.Timestamp | str | None = None,
    post_end_ds: pd.Timestamp | str | None = None,
    timezone: str | None = None,
    zero_fill: bool = False,
    levels: Sequence[GeoLevel] = KNOWN_GEO_LEVELS,
    allow_mixed_levels: bool = False,
    verbose: bool = False,
    connection: Connection | None = None,
) -> GeoAnalysis:
    """Analyzes a GEO_LIFT study on a geo-by-day panel.

    Settings that hold a `study_id` are first checked against Meta's record
    when `connection` is passed: the study is read and the settings
    reconciled with it, each difference warning. Without a `connection` they
    are analyzed as saved, with a warning and a Meta's record row in the
    summary saying they were not checked. Settings without a `study_id`, and
    a study `stop_geo_study` stopped, which Meta no longer shows, are analyzed
    as saved; a study stopped before its start is refused.

    The holdout geos are the settings' `holdout_geos`. The first treated
    day defaults to the calendar date of `start_time` in `timezone`. The last
    post-period day, inclusive, defaults to the panel's last day capped at the
    declared end day, the date of `end_time` in `timezone`, or the day before
    when `end_time` is at midnight, since the end is exclusive. When the panel
    stops before the declared end day, the analysis runs through the panel's
    last day, warns, and records `panel_complete=False`. Rows after the last
    day are dropped, and the panel must then cover every day through it for
    exactly the holdout and exposed geos; see `geo_study_config`. The saved
    specification's estimator, inference, confidence level, sidedness and
    aggregation are used unless the call passes its own; changing a saved
    value warns, since a design's MDE and power describe the saved
    specification. With neither `estimator` nor `selection`, an estimator the
    design defaulted, or none saved, is chosen as `selection="rolling_origin"`
    chooses it, with a note in `validity_warnings` instead of a warning; when
    it chooses none, the analysis fits the saved estimator, or GeoLift's
    default estimator for the treated-geo count. SC or ASC, with or without the
    intercept, gets mean aggregation with several treated geos unless the
    specification or the call sets one.

    Args:
        panel: One row per geo and day.
        settings: The study's saved settings.
        exposed: The exposed arm, or `ALL_OTHER_GEOS`. Required: it is never
            assumed. `ALL_OTHER_GEOS` analyzes the exposed arm the settings
            save, as `from_design` does, and drops other panel geos with a
            warning; with no saved arm it means every panel geo not in the
            holdout. To analyze every panel geo anyway, pass
            `dataclasses.replace(settings, exposed_geos=None)`. An explicit
            arm must match a saved one. The settings' `switched_geos` are left
            out of both arms and the panel.
        outcome_var: Outcome column.
        geo_var: Geo ID column.
        date_var: Day column.
        estimator: An estimator to fit instead of the saved one: "SC", "ASC",
            "SDID", "GSDID" or a variant ("SC_noInt", "ASC_noInt" without the
            intercept; "SDID_noTW", "GSDID_noTW" without time weights).
            Changing estimators recomputes defaults for inference and
            aggregation. Explicit design choices survive unless overridden.
            Settings saved without the default flags keep their inference and
            treat their aggregation as a default.
        selection: "rolling_origin" or "full_fission" to choose the estimator
            by that cross-validated prediction error on the pre-period days,
            preserving explicit settings as for `estimator`. A saved explicit
            aggregation applies to both selection and fitting. Candidates are
            all eight estimators for one treated series and the SDID family
            for more.
            Not with `estimator` or `aggregation_method`. The record is in
            `selection`; with no winner the analysis fits the saved or default
            estimator and warns.
        inference: SCMTools inference engines to use instead of the saved
            ones; `[]` disables inference.
        confidence_level: Confidence level to use instead of the saved one.
        ci_tails: "two", or the finite bound of a one-sided interval, instead
            of the saved sidedness.
        aggregation_method: "mean" or "sum" to collapse several treated geos,
            instead of the saved or default aggregation.
        treatment_ds: First treated day, overriding the saved start's.
        post_end_ds: Last post-period day, overriding the panel's last day and
            the declared end day.
        timezone: IANA timezone that turns the saved times into days, for a
            panel whose days are in another timezone than the study's; by
            default the settings' `timezone`, else `DEFAULT_TIMEZONE`. When it is
            not passed, a first treated day from a `start_time` that is not
            midnight there warns.
        zero_fill: Fill absent geo-days with a zero outcome.
        levels: Known geo levels, for the mixed-level check; by default
            Comscore markets, US states and US ZIP codes.
        allow_mixed_levels: Analyze geos that mix known levels, which we
            strongly recommend against since their areas can overlap; it
            warns. Without it, a mix raises.
        verbose: True prints the SCMTools fit report: progress, sample sizes,
            weight and effect tables and the runtime. The default, False,
            leaves the result unchanged and silences the report, though
            SCMTools still prints a notice when it drops an inference engine;
            warnings still warn and reach `validity_warnings`.
        connection: The token and API settings to read the study with, to
            check settings that hold a `study_id` against Meta's record.

    Returns:
        The analysis, whose settings are the ones analyzed, reconciled with
        Meta's record when checked, and record the exposed arm. A fit that
        raises `NumericalError` is reported as "fit_failed"; any other
        exception from the fit propagates.

    Warns:
        Warning: The settings differ from Meta's record or were not
            checked against it, a passed value or what a passed `selection`
            chose changes a saved one, a passed `selection` chose no estimator,
            `start_time` is not midnight in the timezone that turns it into the
            first treated day when neither `timezone` nor `treatment_ds` is
            passed, the panel ends before the
            declared end day,
            `ALL_OTHER_GEOS` drops panel geos outside the saved arms, switched
            geos are left out, the geo IDs mix known levels under
            `allow_mixed_levels`, or the fit
            warned, re-emitted after the fit; for example donors far from the
            treated level, or a dropped inference engine (`InferenceWarning`).
            The result's `validity_warnings` records each.

    Raises:
        ValueError: The study was stopped before its start, `selection` is
            passed with `estimator` or
            `aggregation_method`, `estimator` names a cross-validation
            objective or no estimator, `selection` is unknown, the arms are
            empty or overlap, leaving out the switched geos empties an arm,
            the geos mix known levels without
            `allow_mixed_levels`, the exposed arm differs from one the
            settings already record, a date is not a calendar day,
            `confidence_level` is not strictly between 0 and 1, `ci_tails` is
            unknown, or the panel fails a `geo_study_config` or
            `model_from_specification` check.
        TypeError: `exposed` is a bare string, a column has the wrong type, or
            `confidence_level` is not a number.
        StudyDeclarationAPIError: Reading the study to check the settings
            failed; the error says why.
        zoneinfo.ZoneInfoNotFoundError: `timezone` is not a known IANA
            timezone and a day is derived from it.
    """
    _check_choices(estimator, selection, aggregation_method, confidence_level, ci_tails)
    settings, checked_warnings, meta_record = _checked_against_meta(
        settings, connection
    )
    holdout = tuple(sorted(settings.holdout_geos))
    dropped_warning: str | None = None
    if exposed is ALL_OTHER_GEOS and settings.exposed_geos is not None:
        exposed_geos = tuple(settings.exposed_geos)
        panel, dropped_warning = _keep_saved_arms(
            panel, geo_var, {*holdout, *exposed_geos}
        )
    else:
        exposed_geos = _exposed_arm(exposed, panel, geo_var, holdout)
        if settings.exposed_geos is not None and settings.exposed_geos != exposed_geos:
            raise ValueError(
                "the settings record the exposed arm "
                f"{list(settings.exposed_geos)[:5]} ({len(settings.exposed_geos)} "
                f"geos), not {exposed_geos[:5]} ({len(exposed_geos)} geos)."
            )
    switched = set(settings.switched_geos)
    panel, switched_warning = _leave_out_switched(
        panel, geo_var, switched, {*holdout, *exposed_geos}
    )
    analyzed_holdout = tuple(g for g in holdout if g not in switched)
    analyzed_exposed = tuple(g for g in exposed_geos if g not in switched)
    for arm, geos, analyzed in (
        ("holdout", holdout, analyzed_holdout),
        ("exposed arm", exposed_geos, analyzed_exposed),
    ):
        if geos and not analyzed:
            raise ValueError(
                f"every geo in the {arm} switched arms after the study started "
                f"({sorted(geos)[:5]}), so leaving out the switched geos leaves "
                "it empty and there is nothing to analyze."
            )
    treated, donors = treated_and_donor_geos(
        settings.intervention, holdout=analyzed_holdout, exposed=analyzed_exposed
    )
    zone = settings.timezone or DEFAULT_TIMEZONE if timezone is None else timezone
    start, start_derived = _study_day(
        "treatment_ds", treatment_ds, settings.start_time, zone
    )
    if date_var not in panel.columns:
        raise ValueError(f"`date_var` {date_var!r} is not a column in panel.")
    end, end_derived, end_warning = _post_end_day(
        post_end_ds, panel, date_var, settings.end_time, zone
    )
    timezone_warning = None
    if timezone is None and start_derived:
        timezone_warning = _study_timezone_message(settings, zone)
        if timezone_warning is not None:
            warnings.warn(timezone_warning, SCMToolsWarning, stacklevel=2)
    window = panel[pd.to_datetime(panel[date_var]) <= end]
    roles: dict[str, Any] = {
        "outcome_var": outcome_var,
        "geo_var": geo_var,
        "date_var": date_var,
        "treated_geos": treated,
        "donor_geos": donors,
        "treatment_ds": start,
        "last_date": end,
        "zero_fill": zero_fill,
        "levels": levels,
        "allow_mixed_levels": allow_mixed_levels,
    }
    notes: list[str] = []
    record: SelectionRecord | None = None
    chosen = estimator
    objective = _objective(estimator, selection, settings.specification)
    automatic = objective != selection
    if objective is not None:
        # The fit's own study build below repeats any warning.
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            saved = settings.specification
            aggregation = (
                saved.get("aggregation_method")
                if saved.get("aggregation_default") is False
                else None
            )
            scored = geo_study_config(window, aggregation_method=aggregation, **roles)
        chosen, record, notes = _select_estimator(
            scored,
            objective,
            verbose,
            automatic,
            settings.specification.get("estimator"),
        )
    selected = record is not None and chosen is not None
    spec, changes, follows = _with_overrides(
        settings.specification,
        chosen,
        inference,
        confidence_level,
        ci_tails,
        aggregation_method,
    )
    spec, source, aggregation = _route(spec, len(treated))
    if selected or estimator not in (None, settings.specification.get("estimator")):
        source = "selected" if selected else "override"
    notes += _departure(changes, follows, automatic)
    study = geo_study_config(window, aggregation_method=aggregation, **roles)
    skipped_warning = _skipped_days_message(_panel_days(window, date_var), start)
    # Every estimator a specification can name is in the SC or SDID family.
    model = cast(SCModel | SDIDModel, model_from_specification(spec))
    model.verbose = verbose
    result: FitResult | None = None
    status: AnalysisStatus = "fit_failed"
    reason: str | None
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        try:
            model.fit(study=study)
        except NumericalError as exc:
            reason = f"{type(exc).__name__}: {_untagged(str(exc))}"
        else:
            result = model.result()
            status, reason = _inference_status(spec, result)
    for warning in caught:
        warnings.warn(str(warning.message), warning.category, stacklevel=2)
    fit_warnings = [
        _untagged(str(warning.message))
        for warning in caught
        if issubclass(warning.category, SCMToolsWarning)
    ]
    found = known_levels([*treated, *donors], levels)
    return GeoAnalysis(
        status=status,
        reason=reason,
        settings=replace(settings, exposed_geos=exposed_geos),
        intervention=settings.intervention,
        geo_levels=tuple(level.name for level in found),
        holdout_geos=analyzed_holdout,
        exposed_geos=analyzed_exposed,
        treated_geos=treated,
        donor_geos=donors,
        treatment_ds=start,
        post_end_ds=end,
        panel_complete=end_warning is None,
        timezone=zone if start_derived or end_derived else None,
        estimator=str(spec["estimator"]),
        estimator_source=source,
        aggregation_method=aggregation,
        zero_filled_cells=study.zero_filled_cells,
        result=result,
        selection=record,
        meta_record=meta_record,
        _model=None if result is None else model,
        validity_warnings=tuple(
            dict.fromkeys(
                w
                for w in (
                    *checked_warnings,
                    timezone_warning,
                    end_warning,
                    skipped_warning,
                    dropped_warning,
                    switched_warning,
                    _mixed_levels_message(found),
                    *notes,
                    *fit_warnings,
                )
                if w is not None
            )
        ),
    )
