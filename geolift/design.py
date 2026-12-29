# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Geo experiment design: SCMTools `design_study` with the geo presets.

The presets: LAUNCH or GO_DARK names the treated arm; the holdout (unexposed)
arm is filled to a required share of training outcome volume, or of
`volume_var`, or fixed by `holdout_geos`, which evaluates exactly that holdout;
geos can be forced into either arm, and per-geo caps keep geos out of the
holdout (under GO_DARK, unless set: none at or above a fifth of the holdout
share; under LAUNCH with most of the volume held out, none at or above a fifth of
the exposed share is exposed); geos with no training volume are left out, and
at least five must remain; the panel is daily; the relative MDE is rejected when
its SE is below 1e-6 or the reserved block's relative effect is at least 50% in
magnitude; and an unset estimator is ASC for one treated geo and GSDID without
time weights (GSDID_noTW) for more.

Geo IDs need not be well-formed geo codes here; `SavedSettings.from_design` needs
strings, and only `StudyDeclaration.to_payload` checks the code format.
"""

from __future__ import annotations

import hashlib
import json
import math
import os
import re
import sys
import warnings
from collections.abc import Callable, Iterable, Mapping, Sequence
from dataclasses import dataclass, field, fields, replace
from enum import StrEnum
from typing import Any, cast, Final, get_args, Literal, TypedDict, TypeVar

import pandas as pd

from .scmtools import (
    _call_boundary,
    _untagged,
    Bootstrap,
    Conformal,
    design_study,
    DesignConfig,
    DesignResult,
    Detectability,
    ExcludedUnit,
    HistoricalWindow,
    Jackknife,
    Permutation,
    Placebo,
    SCMToolsWarning,
)

GeoId = int | str
_T = TypeVar("_T")
_GEOLIFT_CALLS: Callable[[Any], Any] = _call_boundary(
    "GeoLift", os.path.dirname(os.path.abspath(__file__)), capture_warnings=True
)


def _boundary(obj: _T) -> _T:
    """`obj` with what a direct call warns or raises starting "GeoLift: "."""
    return _GEOLIFT_CALLS(obj)


AssignmentStatus = Literal[
    "assigned", "insufficient_history", "infeasible", "search_failed"
]
# The SCMTools inference engines `DesignConfig` accepts; the staggered ones are not.
InferenceEngine = Bootstrap | Conformal | Jackknife | Permutation | Placebo

MIN_ELIGIBLE_GEOS = 5
MIN_RELATIVE_SE = 1e-6
MAX_ABS_RELATIVE_EFFECT = 0.50
FREQUENCY = "D"
# Estimators for one treated geo and for more when none is set.
DEFAULT_ESTIMATORS: Final = ("ASC", "GSDID_noTW")
# Cross-validation objectives `analyze_geo_study` can select an estimator by.
Selection = Literal["rolling_origin", "full_fission"]
# Version of `GeoDesignResult.to_dict()`. Bump it when a key is renamed,
# removed or changes meaning.
GEO_DESIGN_SCHEMA_VERSION = 6
# The holdout share a fixed holdout requests: its forced geos already meet
# it, so the search adds none.
_FIXED_HOLDOUT_SHARE = sys.float_info.min
# The GO_DARK default for an unset `max_geo_share` is `holdout_share` over this;
# a small LAUNCH holds out the geos with the exposed share over this or more.
_CAP_DIVISOR = 5
# Geos a summary's geo list shows before counting the rest.
_LISTED_GEOS = 30
# Largest donor weights a summary shows.
_LISTED_WEIGHTS = 5
# Width a summary's geo list wraps at, label column included.
_LINE_WIDTH = 88
# Settings that shape the search, which a fixed holdout skips.
_SEARCH_SETTINGS: tuple[str, ...] = (
    "holdout_share",
    "forced_holdout_geos",
    "forced_exposed_geos",
    "max_geo_share",
    "min_geo_outcome",
    "max_geo_outcome",
    "min_holdout_geos",
)

_GEO_REASONS: dict[str, str] = {
    "zero_training_cost": "zero_training_volume",
    "below_min_unit_outcome": "below_min_geo_outcome",
    "above_max_unit_outcome": "above_max_geo_outcome",
    "at_or_above_max_unit_share": "at_or_above_max_geo_share",
}


class Intervention(StrEnum):
    """Exposure state the treated geos switch to.

    Attributes:
        LAUNCH: Exposure turns on in the treated geos, which form the exposed
            arm.
        GO_DARK: Exposure turns off in the treated geos, which form the holdout
            arm.
    """

    LAUNCH = "LAUNCH"
    GO_DARK = "GO_DARK"


# An intervention as the enum or its string value.
InterventionName = Intervention | Literal["LAUNCH", "GO_DARK"]


def _holdout_arm(intervention: Intervention) -> Literal["treated", "donor"]:
    return "treated" if intervention is Intervention.GO_DARK else "donor"


def _geo_names(intervention: Intervention, fixed: bool = False) -> dict[str, str]:
    """SCMTools `DesignConfig` field names and their geo names; `fixed` when
    `holdout_geos` fixes the holdout, which the core forces."""
    holdout = _holdout_arm(intervention)
    exposed = "donor" if holdout == "treated" else "treated"
    return {
        "unit_id_var": "geo_var",
        "cost_var": "volume_var",
        "cost_share": "holdout_share",
        "excluded_units": "excluded_geos",
        f"forced_{holdout}_units": "holdout_geos" if fixed else "forced_holdout_geos",
        f"forced_{exposed}_units": "forced_exposed_geos",
        "max_unit_share": "max_geo_share",
        "min_unit_outcome": "min_geo_outcome",
        "max_unit_outcome": "max_geo_outcome",
        "min_cost_arm_units": "min_holdout_geos",
    }


def _plot_words(intervention: Intervention) -> dict[str, str]:
    """Plot wording in geo terms: the treated arm by its name ("Holdout Geos"
    under GO_DARK, "Exposed Geos" under LAUNCH), donor geos and days."""
    arm = "Holdout" if intervention is Intervention.GO_DARK else "Exposed"
    return {
        "treated_unit": f"{arm} Geo",
        "treated_units": f"{arm} Geos",
        "donor_unit": "Donor Geo",
        "donor_units": "Donor Geos",
        "donor": "Donor Geo",
        "donors": "Donor Geos",
        "donor_placebos": "Donor Geo Placebos",
        "period": "Day",
        "periods": "Days",
    }


def _geo_text(text: str, intervention: Intervention, fixed: bool = False) -> str:
    """An SCMTools message in geo, holdout and volume terms."""
    arm = _holdout_arm(intervention)
    holdout_name = "holdout_geos" if fixed else "forced_holdout_geos"
    if fixed:
        text = text.replace("forced units", "holdout units")
    for core, geo in (
        ("positive-cost units", "positive-volume geos"),
        ("positive training cost", "positive training volume"),
        (
            f"the forced {arm} units leave the other arm empty",
            f"`{holdout_name}` leave the exposed arm empty",
        ),
        (f"join the {arm} arm", "join the holdout"),
        (f"eligible {arm}-arm cost", "eligible holdout volume"),
        (f"{arm}-cost-arm selector", "holdout selector"),
        ("the smallest unit in the other arm", "the smallest geo exposed"),
        (f"{arm}-arm units", "holdout geos"),
        (
            "treated units",
            "holdout geos" if arm == "treated" else "exposed geos",
        ),
        ("the other arm empty", "the exposed arm empty"),
        ("the cost target", "the holdout target"),
        ("required periods", "required days"),
        ("periods needed", "days needed"),
        ("training periods are short", "training days are short"),
        ("-period test window", "-day test window"),
        ("periods) is recommended", "days) is recommended"),
        ("period is absent for every unit", "day is absent for every geo"),
        ("periods are absent for every unit", "days are absent for every geo"),
        (
            "more calendar time than its period count",
            "more calendar days than its day count",
        ),
        (
            "period the assignment was selected on is a test period",
            "day the holdout was selected on is a test day",
        ),
    ):
        text = text.replace(core, geo)
    for core, geo in _geo_names(intervention, fixed).items():
        text = re.sub(rf"\b{core}\b", geo, text)
    return re.sub(r"\bunit(s?)\b", r"geo\1", text)


def _geo_warning(
    warning: warnings.WarningMessage, intervention: Intervention, fixed: bool = False
) -> str:
    """A caught warning's text: in geo terms for SCMTools' own warnings,
    unchanged for every other."""
    text = _untagged(str(warning.message))
    if issubclass(warning.category, SCMToolsWarning):
        return _geo_text(text, intervention, fixed)
    return text


def _geo_error(
    exc: TypeError | ValueError, intervention: Intervention, fixed: bool = False
) -> Exception:
    return type(exc)(_geo_text(_untagged(str(exc)), intervention, fixed))


def _geo_list(geos: Sequence[GeoId]) -> tuple[str, ...]:
    """`N: g1, g2, ...` as pieces for `_aligned` to wrap between, listing at
    most `_LISTED_GEOS` geos and then `… and M more`."""
    names = [str(geo) for geo in geos]
    if not names:
        return ("0",)
    listed = names[:_LISTED_GEOS]
    hidden = len(names) - len(listed)
    pieces = [f"{name}," for name in listed[:-1]]
    pieces.append(f"{listed[-1]}," if hidden else listed[-1])
    pieces[0] = f"{len(names)}: {pieces[0]}"
    if hidden:
        pieces.append(f"… and {hidden} more")
    return tuple(pieces)


def _wrapped(pieces: Sequence[str], indent: int) -> str:
    """`pieces` joined by spaces, wrapped at `_LINE_WIDTH` characters with
    continuation lines indented by `indent`."""
    lines = [pieces[0]]
    for piece in pieces[1:]:
        if indent + len(lines[-1]) + 1 + len(piece) > _LINE_WIDTH:
            lines.append(piece)
        else:
            lines[-1] += f" {piece}"
    return f"\n{' ' * indent}".join(lines)


def _aligned(
    rows: Sequence[tuple[str, str | tuple[str, ...]]], min_width: int = 0
) -> str:
    """One `label  value` line per row, the values in one column at least
    `min_width` characters in. A value given as pieces, such as a `_geo_list`,
    wraps between them under the value column; a string stays on one line."""
    width = max(min_width, *(len(label) for label, _ in rows))
    return "\n".join(
        f"{label:<{width}}  "
        + (value if isinstance(value, str) else _wrapped(value, width + 2))
        for label, value in rows
    )


_TESTS = {
    "two": "two-sided",
    "lower": "one-sided, increase",
    "upper": "one-sided, decrease",
}


def _percent(fraction: float) -> str:
    return f"{round(100 * fraction, 2):g}%"


def _amount(value: float) -> str:
    """An average amount: two decimals from 1 up, three significant digits
    below, so a rate outcome does not print 0.00."""
    return f"{value:,.2f}" if abs(value) >= 1 else f"{value:.3g}"


def _per(found: Detectability, arm: str) -> str:
    """What an average effect is per: `per geo per day`, or `per day, summed
    over the <arm> geos` when the geos are summed before fitting."""
    if found.aggregation_method == "sum":
        return f"per day, summed over the {arm} geos"
    return "per geo per day"


def _power_line(found: Detectability, arm: str) -> str:
    """Each requested effect in its scale with its power, e.g. `5.00% relative
    effect: 100% power · 10.00% relative effect: 100% power`."""
    if found.effect_scale == "average":
        unit = f" {_per(found, arm)}"
        effects = [f"{_amount(effect)}{unit}" for effect, _ in found.power_curve]
    else:
        effects = [f"{effect:.2%} relative effect" for effect, _ in found.power_curve]
    return " · ".join(
        f"{effect}: {_percent(power)} power"
        for effect, (_, power) in zip(effects, found.power_curve)
    )


def _mde_line(found: Detectability, arm: str) -> str:
    """The MDE in reader words, e.g. `MDE 3.65% relative / 30.80 per geo per
    day · 95% interval 3.17% to 5.87% relative / 26.86 to 49.45 per geo per day
    · 80% power · 95% two-sided · GSDID, bootstrap CI, 4 windows` (the example
    panel with holdout com-2001 and com-2002), with the guarded relative MDE;
    summed geos read `per day, summed over the <arm> geos`."""
    mde = found.mde
    assert mde is not None
    relative = found.relative_mde
    scale = "relative unavailable" if relative is None else f"{relative:.2%} relative"
    pieces = [
        f"MDE {scale} / {_amount(cast(float, mde.average_mde))} {_per(found, arm)}"
    ]
    average = found.average_mde_interval
    if average is not None:
        rel = found.relative_mde_interval
        rel_words = "" if rel is None else f"{rel[0]:.2%} to {rel[1]:.2%} relative / "
        pieces.append(
            f"{_percent(1 - cast(float, mde.alpha))} interval {rel_words}"
            f"{_amount(average[0])} to {_amount(average[1])} {_per(found, arm)}"
        )
    return " · ".join([*pieces, *_test_words(found)])


def _unreachable_line(found: Detectability, arm: str) -> str:
    """Why a multi-window design has no MDE, in `_mde_line`'s words, e.g. `power
    peaks at 22% at 4.28% relative / 56.97 per geo per day · 80% power · 95%
    two-sided · GSDID, bootstrap CI, 4 windows`."""
    peaks = {scale: (effect, power) for scale, effect, power in found.mde_peak}
    effect, power = peaks["average"]
    if math.isinf(effect):
        peak = f"power only approaches {power:.0%} as the effect grows"
    else:
        relative = (
            peaks.get("relative") if found.relative_status == "available" else None
        )
        scale = (
            "relative unavailable"
            if relative is None
            else f"{relative[0]:.2%} relative"
        )
        peak = (
            f"power peaks at {power:.0%} at {scale} / "
            f"{_amount(effect)} {_per(found, arm)}"
        )
    return " · ".join([peak, *_test_words(found)])


def _test_words(found: Detectability) -> list[str]:
    """The target power, the test and the fit, as `_mde_line` ends."""
    mde = found.mde
    assert mde is not None
    windows = found.mde_windows_used
    fit = [str(found.estimator)]
    if mde.inference_method:
        fit.append(f"{mde.inference_method.split('[')[0]} CI")
    if windows is not None:
        fit.append(f"{windows} window{'' if windows == 1 else 's'}")
    return [
        f"{_percent(cast(float, found.target_power))} power",
        f"{_percent(1 - cast(float, mde.alpha))} {_TESTS[str(mde.ci_tails)]}",
        ", ".join(fit),
    ]


def _with_reason(status: str, reason: str | None) -> str:
    return status if reason is None else f"{status}: {reason}"


# How summaries word each status, in the order their outcome lists show them.
_SEARCH_OUTCOMES: dict[str, str] = {
    "assigned": "succeeded",
    "insufficient_history": "too little history",
    "infeasible": "no feasible holdout",
    "search_failed": "search failed",
}
_POWER_OUTCOMES: dict[str, str] = {
    "estimated": "succeeded",
    "unreachable": "MDE out of reach",
    "not_evaluated": "not run",
    "fit_failed": "fit failed",
    "no_standard_error": "no standard error",
    "inference_unavailable": "inference failed",
    "inference_disabled": "inference turned off",
}


def _outcome_rows(
    label: str, outcomes: Mapping[str, str], status: str, detail: str | None
) -> list[tuple[str, str | tuple[str, ...]]]:
    """A status as `label  <outcome>: <detail>`, then a row listing every outcome
    the status can take."""
    names = list(outcomes.values())
    listed = ("(possible outcomes:", *(f"{n}," for n in names[:-1]), f"{names[-1]})")
    return [(label, _with_reason(outcomes[status], detail)), ("", listed)]


class Columns(TypedDict):
    """The panel's column names, unpacked with `**` into `GeoDesignConfig` and
    `analyze_geo_study`."""

    outcome_var: str
    geo_var: str
    date_var: str


@_boundary
@dataclass(frozen=True, kw_only=True)
class GeoDesignConfig:
    """Inputs to `design_geo_study`.

    A geo's volume is its `volume_var` (default: the outcome) summed over the
    training days; total volume covers the positive-volume geos left after
    exclusions.

    Under GO_DARK, an unset `max_geo_share` defaults to `holdout_share / 5`;
    when the search cannot meet it, the design reruns without the cap and warns
    (kept in `validity_warnings`). A value you set never falls back:
    `max_geo_share=1.0` gives the design without the default, though its
    assignment hash records the cap.

    Under LAUNCH with `holdout_share` above 0.5, the default protects the smaller
    exposed arm. Geos with at least a fifth of the exposed share of total volume
    join the holdout before the search, except `forced_exposed_geos` and geos
    below `min_geo_outcome`. If these large geos and `forced_holdout_geos`
    together exceed `holdout_share`, or the search cannot meet the limit, the
    design runs without it and warns. Setting `max_geo_share` or `max_geo_outcome`
    disables this default.

    Attributes:
        panel: Daily panel, one row per geo and day.
        outcome_var: Numeric outcome column.
        geo_var: Geo ID column; IDs must be all int or all str.
        date_var: Date column, calendar days only.
        volume_var: Column that sizes the arms instead of the outcome, with a
            nonnegative training total per geo: a budget column splits budget,
            a column of ones splits geo counts.
        intervention: `LAUNCH` turns exposure on in the treated geos;
            `GO_DARK` turns it off. Strings are accepted.
        holdout_share: Target fraction of total volume in the holdout
            (unexposed) arm, in (0, 1); required unless `holdout_geos` is set.
            It also sets the default per-geo size limit; see `max_geo_share`.
        holdout_geos: A holdout chosen in advance: the design evaluates
            exactly these geos, every other positive-volume geo exposed,
            without a search, so `holdout_share`, the forced geos,
            `max_geo_share`, the outcome bounds and `min_holdout_geos` stay
            unset. Each must be a panel geo, not excluded; stored in ascending
            order.
        training_periods: Days that drive volume, eligibility and the holdout
            search, at least 2. Fewer than twice `test_periods` warns and is recorded in
            the result's `validity_warnings`.
        test_periods: Days after training, which feed only the MDE fit.
        evaluation_end_ds: Last day of the window; defaults to the last day of
            any non-excluded geo.
        target_power: Power the MDE is solved for.
        effect_sizes: Effects to report power at; needs `effect_scale`.
        effect_scale: "relative" (fraction of the counterfactual) or "average"
            (per-day outcome units).
        confidence_level: Confidence level of the test the MDE assumes.
        ci_tails: "two", or the finite bound of a one-sided test ("lower"
            tests a positive effect).
        estimator: Analysis estimator; when unset, the MDE assumes GeoLift's
            default estimator for the treated-geo count (`DEFAULT_ESTIMATORS`),
            and `analyze_geo_study` chooses by rolling-origin cross-validation.
            A cross-validation objective raises: selection runs in
            `analyze_geo_study`.
        inference: SCMTools inference engines (`Bootstrap`, `Conformal`,
            `Jackknife`, `Permutation` or `Placebo`); None uses the estimator's
            default and `[]` disables inference, and so the MDE.
        aggregation_method: "mean" or "sum" to collapse the treated geos;
            defaults to "mean" for SC/ASC with several treated geos.
        excluded_geos: Geos kept out of both arms and the total volume, and
            reported in the result. To restrict the design to a subset of
            geos, filter `panel` instead.
        forced_holdout_geos: Geos put in the holdout (unexposed) arm before
            the search; per-geo size constraints do not apply to
            them.
        forced_exposed_geos: Geos kept in the exposed arm.
        zero_fill: Treat missing geo-days as zero; a day missing for every geo
            is skipped, not filled.
        max_geo_share: A number keeps geos with at least that share of total
            volume out of the holdout, so they stay exposed unless forced.
            None defaults to `holdout_share / 5` under GO_DARK. Under LAUNCH
            above 0.5, with no `max_geo_outcome`, None instead keeps geos at
            or above `(1 - holdout_share) / 5` out of the exposed arm. To keep
            specific geos out of the launch, use `forced_holdout_geos`, not a
            numeric cap.
        min_geo_outcome: Per-geo floor; a geo whose training outcome total is
            below this cannot be held out.
        max_geo_outcome: Per-geo ceiling; a geo whose training outcome total
            exceeds this cannot be held out. Both outcome bounds are inclusive,
            independent of `volume_var`, and keep ineligible geos exposed.
        min_holdout_geos: Fewest geos in the holdout, forced geos included;
            the search keeps holding out geos past `holdout_share` until it
            holds this many. None sets no floor.
        mde_windows: Windows of `test_periods` days the MDE uses, newest first, as
            in SCMTools `DesignConfig.mde_windows`; 1 is the one-fit MDE. 2 or
            more solves power `Phi((d - c x SE(d)) / S) = target_power` with
            SE(d)^2 = SEbar^2 + v x d^2, S = max(SEbar, RMS) over the windows and
            v = CV^2 / n from the uneven sizes of the n geos the effect lands on;
            power that never reaches `target_power` gives the status
            "unreachable" and no MDE, and fewer than 6 such geos warns that the
            MDE may be optimistic when the SE can grow with the effect (not for
            a placebo SE or summed geos). Windows 2 and up reuse days the holdout was
            selected on, so a selected holdout can also make the MDE optimistic.
            Best-of-n skips historical test blocks overlapping its validation
            block. The summary prints the MDE's interval; coverage and caveats:
            see SCMTools `design.mde_interval`.
        mde_test_periods: Test lengths in days to also report the MDE at, in
            `result.mde_by_test_periods`, keeping the holdout, estimator and
            inference; each at most `test_periods`. None, the default, takes
            the weekly lengths below `test_periods` and `test_periods` itself
            (7, 14, 21, 28, 30 for 30 days); `[]` reports none.
        design_method: "factor", "random" or "best_of_n", respecting forced
            geos and eligibility. Best-of-n point-fits every draw, shortlists up
            to `n_shortlist` with the smallest absolute validation estimates, and runs
            inference only on those. The lowest usable shortlisted MDE wins.
        budget_aware: Prefer random geos fitting the unused holdout target;
            when none fits, take the smallest crossing geo. Applies to random
            and best-of-n sampling; whole geos can overshoot the target.
        n_designs: Maximum assignment draws to point-fit for "best_of_n".
        n_shortlist: Maximum point fits to shortlist for "best_of_n", default 5.
        validation_periods: Final training days used for best-of-n validation;
            defaults to `test_periods`. The final test block stays reserved.
        random_seed: Nonnegative integer seed for assignment sampling.
        design: The SCMTools `DesignConfig` these settings map to.
    """

    panel: pd.DataFrame = field(compare=False)
    outcome_var: str
    geo_var: str
    date_var: str
    volume_var: str | None = None
    intervention: Intervention
    holdout_share: float | None = None
    holdout_geos: Sequence[GeoId] | None = None
    training_periods: int
    test_periods: int
    evaluation_end_ds: pd.Timestamp | None = None
    target_power: float = 0.80
    effect_sizes: Sequence[float] | None = None
    effect_scale: Literal["relative", "average"] | None = None
    confidence_level: float = 0.95
    ci_tails: Literal["two", "lower", "upper"] = "two"
    estimator: str | None = None
    inference: Sequence[InferenceEngine] | None = None
    aggregation_method: Literal["mean", "sum"] | None = None
    excluded_geos: Sequence[GeoId] = ()
    forced_holdout_geos: Sequence[GeoId] = ()
    forced_exposed_geos: Sequence[GeoId] = ()
    zero_fill: bool = False
    max_geo_share: float | None = None
    min_geo_outcome: float | None = None
    max_geo_outcome: float | None = None
    min_holdout_geos: int | None = None
    mde_windows: int = 4
    mde_test_periods: Sequence[int] | None = None
    design_method: Literal["factor", "random", "best_of_n"] = "factor"
    random_seed: int = 0
    budget_aware: bool = False
    n_designs: int = 20
    n_shortlist: int = 5
    validation_periods: int | None = None
    design: DesignConfig = field(init=False, repr=False, compare=False)

    def __post_init__(self) -> None:  # noqa: C901
        _check_estimator_name("`estimator`", self.estimator)
        try:
            intervention = Intervention(self.intervention)
        except ValueError:
            raise ValueError(
                f"`intervention` must be 'LAUNCH' or 'GO_DARK'; got {self.intervention!r}."
            ) from None
        object.__setattr__(self, "intervention", intervention)
        fixed = self.holdout_geos is not None
        if fixed:
            self._check_holdout_geos()
        elif self.holdout_share is None:
            raise ValueError(
                "`holdout_share` is required unless `holdout_geos` fixes the holdout."
            )
        names = _geo_names(intervention, fixed)
        unmapped = {
            "intervention",
            "holdout_geos",
            "forced_holdout_geos",
            "mde_test_periods",
        }
        shared = [
            f.name
            for f in fields(self)
            if f.init and f.name not in names.values() and f.name not in unmapped
        ]
        core = {name: getattr(self, geo) for name, geo in names.items()}
        share = self.holdout_share
        # The GO_DARK cap default; a malformed share sets none so the core
        # reports it.
        defaulted = (
            not fixed
            and intervention is Intervention.GO_DARK
            and self.max_geo_share is None
            and isinstance(share, (int, float))
            and not isinstance(share, bool)
            and 0 < share < 1
        )
        if defaulted:
            core["max_unit_share"] = cast(float, share) / _CAP_DIVISOR
        if fixed:
            core["cost_share"] = _FIXED_HOLDOUT_SHARE
        try:
            design = DesignConfig(
                **{name: getattr(self, name) for name in shared},
                **core,
                mde_test_periods=self._test_lengths(),
                frequency=FREQUENCY,
                default_estimators=DEFAULT_ESTIMATORS,
                cost_arm=_holdout_arm(intervention),
                min_units=MIN_ELIGIBLE_GEOS,
                require_positive_cost=True,
                min_relative_se=MIN_RELATIVE_SE,
                max_abs_relative_effect=MAX_ABS_RELATIVE_EFFECT,
            )
        except (TypeError, ValueError) as exc:
            raise _geo_error(exc, intervention, fixed) from exc
        object.__setattr__(self, "design", design)
        for name in shared:
            object.__setattr__(self, name, getattr(design, name))
        for name, geo in names.items():
            if not (fixed and name == "cost_share") and not (
                defaulted and name == "max_unit_share"
            ):
                object.__setattr__(self, geo, getattr(design, name))
        if self.mde_test_periods is not None:
            object.__setattr__(self, "mde_test_periods", design.mde_test_periods)

    def _test_lengths(self) -> Sequence[int] | None:
        """`mde_test_periods`, with None taken as the weekly lengths below
        `test_periods` and `test_periods` itself; a malformed
        `test_periods` passes None so the core reports it."""
        days = self.test_periods
        if self.mde_test_periods is not None:
            return self.mde_test_periods
        if isinstance(days, bool) or not isinstance(days, int) or days < 1:
            return None
        return (*range(7, days, 7), days)

    def _check_holdout_geos(self) -> None:
        geos = self.holdout_geos
        if isinstance(geos, (str, bytes)) or not isinstance(geos, Sequence):
            raise TypeError(f"`holdout_geos` must be a list of geo IDs; got {geos!r}.")
        values = {name: getattr(self, name) for name in _SEARCH_SETTINGS}
        search = [
            name
            for name, value in values.items()
            if value is not None
            and not (isinstance(value, (list, tuple)) and not value)
        ]
        if search:
            raise ValueError(f"`holdout_geos` fixes the holdout; leave {search} unset.")
        if (
            self.design_method != "factor"
            or self.random_seed != 0
            or self.budget_aware
            or self.n_designs != 20
            or self.n_shortlist != 5
            or self.validation_periods is not None
        ):
            raise ValueError(
                "`holdout_geos` fixes the holdout; leave sampling settings unset."
            )
        if not geos:
            raise ValueError("`holdout_geos` must name at least one geo.")
        if self.geo_var in self.panel.columns:
            unknown = sorted(set(geos) - set(self.panel[self.geo_var]), key=str)
            if unknown:
                raise ValueError(f"`holdout_geos` {unknown[:5]} are not panel geos.")
        excluded = sorted(set(geos) & set(self.excluded_geos), key=str)
        if excluded:
            raise ValueError(f"`holdout_geos` {excluded[:5]} are also excluded.")


def _check_estimator_name(label: str, name: object) -> None:
    """Refuses a cross-validation objective named as an estimator: selection
    runs only in `analyze_geo_study`."""
    if name in get_args(Selection):
        raise ValueError(
            f"{label} {name!r} is a cross-validation objective, not an estimator. "
            "Selection runs at analysis: leave the estimator unset and "
            "`analyze_geo_study` chooses by rolling-origin cross-validation, or "
            'pass it `selection="full_fission"`.'
        )


@_boundary
@dataclass(frozen=True)
class ExcludedGeo:
    """A geo kept out of both arms or out of the holdout.

    Attributes:
        geo: The geo.
        reason: "caller_excluded", "zero_training_volume",
            "below_min_geo_outcome", "above_max_geo_outcome" or
            "at_or_above_max_geo_share".
    """

    geo: GeoId
    reason: str


def _excluded_geos(units: Iterable[ExcludedUnit]) -> tuple[ExcludedGeo, ...]:
    return tuple(
        ExcludedGeo(unit.unit_id, _GEO_REASONS.get(unit.reason, unit.reason))
        for unit in units
    )


def _excluded_records(units: Iterable[Mapping[str, Any]]) -> list[dict[str, Any]]:
    return [
        {
            "geo": unit["unit_id"],
            "reason": _GEO_REASONS.get(unit["reason"], unit["reason"]),
        }
        for unit in units
    ]


@_boundary
@dataclass(frozen=True)
class GeoDesignResult:
    """The proposed geo assignment, its detectability, and how it was made.

    Geo IDs ascend. An unavailable MDE never withdraws an assignment.
    `summary()`, which is also the repr, gives an overview as plain text.

    Attributes:
        assignment_status: "assigned"; "insufficient_history"; "infeasible", when no
            split meets the constraints; or "search_failed", a numerical
            failure or a search that stopped short of a feasible split.
        intervention: As requested.
        requested_holdout_share: As requested; None when `holdout_geos` fixed
            the holdout.
        window: The days read.
        specification: Settings the study declaration saves, under their own
            `schema_version`; see SCMTools `model_from_specification`.
        provenance: Settings and hash behind the assignment, for audit.
        design: The SCMTools `DesignResult` behind this one.
        assignment_reason: Why the status is not "assigned".
        unmet_constraints: Constraints an infeasible request misses.
        holdout_geos: Unexposed geos.
        exposed_geos: Exposed geos.
        treated_geos: Geos that receive the intervention: exposed under
            LAUNCH, holdout under GO_DARK. Mark these treated in the analysis
            `StudyConfig`.
        donor_geos: Geos that keep their exposure state; the donors.
        excluded_geos: Geos in neither arm, with reasons ("caller_excluded"
            or "zero_training_volume").
        ineligible_holdout_geos: Geos that the per-geo size constraints
            kept out of the holdout.
        volume_denominator: Total volume.
        excluded_volume: Volume of the caller-excluded geos.
        zero_filled_cells: Geo-days that `zero_fill` set to zero.
        realized_holdout_volume: The holdout arm's volume.
        realized_holdout_share: The holdout arm's share of total volume.
        detectability: MDE and power of the assignment.
        validity_warnings: The text of each warning the design emitted about
            its validity, in geo terms; empty when none fired.
        mde_by_test_periods: The SCMTools `DesignResult.mde_by_test_periods`
            table, one row per `mde_test_periods` length in days, with reasons in
            geo terms; None when no lengths were requested.
    """

    assignment_status: AssignmentStatus
    intervention: Intervention
    requested_holdout_share: float | None
    window: HistoricalWindow
    specification: Mapping[str, Any]
    provenance: Mapping[str, Any]
    design: DesignResult = field(repr=False, compare=False)
    assignment_reason: str | None = None
    unmet_constraints: tuple[str, ...] = ()
    holdout_geos: tuple[GeoId, ...] = ()
    exposed_geos: tuple[GeoId, ...] = ()
    treated_geos: tuple[GeoId, ...] = ()
    donor_geos: tuple[GeoId, ...] = ()
    excluded_geos: tuple[ExcludedGeo, ...] = ()
    ineligible_holdout_geos: tuple[ExcludedGeo, ...] = ()
    volume_denominator: float | None = None
    excluded_volume: float | None = None
    zero_filled_cells: int = 0
    realized_holdout_volume: float | None = None
    realized_holdout_share: float | None = None
    detectability: Detectability = field(
        default_factory=lambda: Detectability(status="not_evaluated")
    )
    validity_warnings: tuple[str, ...] = ()
    mde_by_test_periods: pd.DataFrame | None = field(default=None, compare=False)

    def to_dict(self) -> dict[str, Any]:
        """Plain JSON-ready values under a top-level `schema_version`.

        An unavailable number is `None` (a `*reason` field says why where one
        applies) and an unbounded one is `"Infinity"` / `"-Infinity"`, as in SCMTools.
        Version 2: the MDE and power curve can come from several windows; see
        `detectability.mde_windows_used`. Version 3: SCMTools design result
        version 4 (the SE growing with the effect, "unreachable" and its peak).
        Version 4: no `selection` record, since a design selects no estimator.
        Version 5: a failed holdout search reads "search_failed".
        Version 6: SCMTools design result version 6; version 5 used "ok".
        """
        record = self.design.to_dict()
        return {
            "schema_version": GEO_DESIGN_SCHEMA_VERSION,
            "assignment_status": record["assignment_status"],
            "intervention": self.intervention.value,
            "requested_holdout_share": self.requested_holdout_share,
            "window": record["window"],
            "specification": record["specification"],
            "provenance": _saved_provenance(
                _geo_provenance(
                    record["provenance"],
                    self.intervention,
                    self.provenance["assignment_hash"],
                ),
                self.provenance,
            ),
            "assignment_reason": self.assignment_reason,
            "unmet_constraints": list(self.unmet_constraints),
            "validity_warnings": list(self.validity_warnings),
            "holdout_geos": list(self.holdout_geos),
            "exposed_geos": list(self.exposed_geos),
            "treated_geos": record["treated_unit_ids"],
            "donor_geos": record["donor_unit_ids"],
            "excluded_geos": _excluded_records(record["excluded_units"]),
            "ineligible_holdout_geos": _excluded_records(
                record["cost_arm_ineligible_units"]
            ),
            "volume_denominator": record["total_cost"],
            "excluded_volume": record["excluded_cost"],
            "zero_filled_cells": record["zero_filled_cells"],
            "realized_holdout_volume": record["realized_cost"],
            "realized_holdout_share": record["realized_cost_share"],
            "detectability": record["detectability"],
            "mde_by_test_periods": None
            if self.mde_by_test_periods is None
            else [
                {**row, "reason": reason}
                for row, reason in zip(
                    record["mde_by_test_periods"], self.mde_by_test_periods["reason"]
                )
            ],
            "assignment_trials": [
                {
                    **{
                        key: value
                        for key, value in trial.items()
                        if key != "treated_unit_ids"
                    },
                    "treated_geos": trial["treated_unit_ids"],
                }
                for trial in record["assignment_trials"]
            ],
        }

    def to_json(self) -> str:
        return json.dumps(self.to_dict(), allow_nan=False, sort_keys=True)

    def summary(self) -> str:
        """The holdout search, its arms, the estimator and the power analysis, as
        aligned plain-text lines for `print`.

        The treated arm's row is named for it (holdout under GO_DARK, exposed
        under LAUNCH) and the other is the donor geos; each geo list gives the
        count and at most 30 geos, wrapped at 88 characters. The MDE line gives
        the guarded relative MDE, the average one per geo per day (per day over
        the summed geos when `aggregation_method="sum"`), the target power, the
        test, the estimator, the inference engine and the windows it used,
        followed by the power at each requested effect.
        A defaulted estimator reads `<name>, the default`, with a line under it
        saying `analyze_geo_study` chooses by rolling-origin cross-validation.
        The holdout search and power analysis rows give their outcome in words,
        such as `succeeded` or `no feasible holdout`, with its detail, and under
        each a row lists every outcome it can take. An unavailable value shows
        its reason. When the MDE fit
        ran, rows above it give its training-day RMSE, its relative effect on
        the test days and its five largest donor weights by magnitude.
        """
        estimator = self.specification.get("estimator")
        defaulted = estimator is not None and self.specification.get(
            "estimator_default"
        )
        chosen = (
            _with_reason("unavailable", self.detectability.reason)
            if estimator is None
            else f"{estimator}, the default"
            if defaulted
            else str(estimator)
        )
        share = self.realized_holdout_share
        return _aligned(
            [
                *_outcome_rows(
                    "Holdout search",
                    _SEARCH_OUTCOMES,
                    self.assignment_status,
                    self.assignment_reason
                    or "found a holdout that meets the constraints",
                ),
                ("Intervention", self.intervention.value),
                (f"{self._arm().capitalize()} geos", _geo_list(self.treated_geos)),
                (
                    "Donor geos"
                    if self.intervention is Intervention.GO_DARK
                    else "Donor geos (holdout)",
                    _geo_list(self.donor_geos),
                ),
                (
                    "Holdout share",
                    "unavailable"
                    if share is None
                    else f"{share:.1%} of training volume",
                ),
                ("Estimator", chosen),
                *(
                    [
                        (
                            "",
                            "the MDE assumes it; analysis chooses by rolling-origin "
                            "cross-validation",
                        )
                    ]
                    if defaulted
                    else []
                ),
                *self._fit_rows(),
                *self._detectability_rows(),
            ]
        )

    def _arm(self) -> str:
        """The treated arm's name: holdout under GO_DARK, exposed under LAUNCH."""
        return "holdout" if self.intervention is Intervention.GO_DARK else "exposed"

    def _fit_rows(self) -> list[tuple[str, str]]:
        found = self.detectability
        rows: list[tuple[str, str]] = []
        if found.pre_period_rmse is not None:
            relative = found.pre_period_relative_rmse
            scale = "" if relative is None else f" ({relative:.2%} of baseline)"
            rows.append(("Training fit", f"RMSE {found.pre_period_rmse:.4g}{scale}"))
        effect = None if found.mde is None else found.mde.relative_att
        if effect is not None and math.isfinite(effect):
            rows.append(("Test effect", f"{effect:+.2%} on the assumed-null test days"))
        weights = sorted(
            (pair for pair in found.unit_weights if pair[1] != 0),
            key=lambda pair: -abs(pair[1]),
        )
        if weights:
            listed = [
                f"{geo} {weight:.3f}" for geo, weight in weights[:_LISTED_WEIGHTS]
            ]
            if len(weights) > _LISTED_WEIGHTS:
                listed.append(f"… and {len(weights) - _LISTED_WEIGHTS} more")
            rows.append(("Donor weights", ", ".join(listed)))
        return rows

    def _detectability_rows(self) -> list[tuple[str, str | tuple[str, ...]]]:
        found = self.detectability
        estimated = found.status == "estimated" and found.mde is not None
        detail: str | None
        if found.status == "unreachable":
            detail = _unreachable_line(found, self._arm())
        elif estimated:
            detail = _mde_line(found, self._arm())
        else:
            detail = found.reason or (
                None
                if self.assignment_status == "assigned"
                else "no holdout to evaluate"
            )
        rows = _outcome_rows("Power analysis", _POWER_OUTCOMES, found.status, detail)
        if not estimated and found.status != "unreachable":
            return rows
        if found.relative_status != "available":
            rows.append(("", f"relative MDE not reported: {found.relative_reason}"))
        if found.power_curve:
            rows.append(("Power", _power_line(found, self._arm())))
        elif found.power_curve_reason is not None:
            rows.append(("Power", f"unavailable: {found.power_curve_reason}"))
        return rows

    def plot(self, **kwargs: Any) -> None:
        """Shows the figures `figures` draws, with the same arguments, and
        returns nothing, so a call ending a notebook cell prints nothing after
        them."""
        for figure in self.figures(**kwargs):
            figure.show()

    def figures(self, **kwargs: Any) -> list[Any]:
        """Draws the design's figures without showing them, with SCMTools
        `DesignResult.figures`, in the GeoLift style unless `style` is passed:
        the power curve, then the MDE by test length in days when
        `mde_by_test_periods` was computed. The plots name the treated arm,
        count holdout or exposed geos and donor geos, and give left-out
        reasons in geo terms; the call's `labels` win over these geo words.
        `plot` shows them.

        Args:
            **kwargs: Passed to `DesignResult.figures`, e.g. `style`, `labels`
                or `effect_scale`.

        Returns:
            The plotly figures, power curve first.
        """
        labels = {
            **_plot_words(self.intervention),
            **(kwargs.pop("labels", None) or {}),
        }
        worded = replace(
            self.design,
            mde_by_test_periods=self.mde_by_test_periods,
            assignment_reason=self.assignment_reason,
        )
        return worded.figures(
            style=kwargs.pop("style", "geolift"), labels=labels, **kwargs
        )

    def __repr__(self) -> str:
        """`summary()`, so a bare result as a cell's last expression shows it."""
        return self.summary()


def _geo_provenance(
    provenance: Mapping[str, Any],
    intervention: Intervention,
    assignment_hash: str | None,
) -> dict[str, Any]:
    holdout = _holdout_arm(intervention)
    exposed = "donor" if holdout == "treated" else "treated"
    return {
        "assignment_hash": assignment_hash,
        "design_method": provenance["design_method"],
        "random_seed": provenance["random_seed"],
        "budget_aware": provenance["budget_aware"],
        "n_designs": provenance["n_designs"],
        "n_shortlist": provenance["n_shortlist"],
        "validation_periods": provenance["validation_periods"],
        **(
            {"candidate_sources": provenance["candidate_sources"]}
            if "candidate_sources" in provenance
            else {}
        ),
        "volume_var": provenance["cost_var"],
        "zero_fill": provenance["zero_fill"],
        "max_geo_share": provenance["max_unit_share"],
        "min_geo_outcome": provenance["min_unit_outcome"],
        **(
            {"max_geo_outcome": provenance["max_unit_outcome"]}
            if provenance.get("max_unit_outcome") is not None
            else {}
        ),
        "min_holdout_geos": provenance["min_cost_arm_units"],
        "mde_windows": provenance["mde_windows"],
        "forced_holdout_geos": provenance[f"forced_{holdout}_units"],
        "forced_exposed_geos": provenance[f"forced_{exposed}_units"],
        "estimator_requested": provenance["estimator_requested"],
        "aggregation_requested": provenance["aggregation_requested"],
    }


def _saved_provenance(
    saved: dict[str, Any], provenance: Mapping[str, Any]
) -> dict[str, Any]:
    """Keep the core's JSON conversions but the geo design's holdout reasons."""
    saved["forced_holdout_geos"] = list(provenance["forced_holdout_geos"])
    if "large_geos_held_out" not in provenance:
        return saved
    return {
        **saved,
        "large_geos_held_out": list(provenance["large_geos_held_out"]),
        "max_exposed_geo_share": provenance["max_exposed_geo_share"],
    }


def _with_exposed_cap(
    config: GeoDesignConfig, provenance: dict[str, Any], *, has_holdout: bool
) -> dict[str, Any]:
    """Separate requested holdouts from those assigned by the LAUNCH limit."""
    cap = _exposed_cap(config)
    if cap is None:
        return provenance
    forced = config.forced_holdout_geos
    if not has_holdout:
        return {**provenance, "forced_holdout_geos": forced}
    requested = set(forced)
    large = tuple(g for g in provenance["forced_holdout_geos"] if g not in requested)
    if not large:
        return provenance
    return {
        **provenance,
        "forced_holdout_geos": forced,
        "max_exposed_geo_share": cap,
        "large_geos_held_out": large,
    }


def _tagged(ids: Sequence[GeoId]) -> list[list[object]]:
    return [[type(geo).__name__, geo] for geo in ids]


def _assignment_hash(
    config: GeoDesignConfig,
    core_provenance: Mapping[str, Any],
    window: HistoricalWindow,
    holdout: Sequence[GeoId],
    exposed: Sequence[GeoId],
) -> str:
    volume_var = None if config.volume_var == config.outcome_var else config.volume_var
    payload = {
        "intervention": config.intervention,
        "volume_var": volume_var,
        "forced": [
            _tagged(config.forced_holdout_geos),
            _tagged(config.forced_exposed_geos),
        ],
        "holdout": _tagged(holdout),
        "exposed": _tagged(exposed),
        "window": [window.training_start, window.evaluation_end],
        "periods": [config.training_periods, config.test_periods],
        "holdout_share": config.holdout_share,
        "excluded_units": _tagged(config.excluded_geos),
        "max_unit_share": core_provenance["max_unit_share"],
        "min_unit_outcome": config.min_geo_outcome,
        "zero_fill": config.zero_fill,
    }
    # Left out when unset, so hashes from before the floor existed still match.
    if config.min_holdout_geos is not None:
        payload["min_holdout_geos"] = config.min_holdout_geos
    encoded = json.dumps(payload, sort_keys=True, separators=(",", ":"))
    return hashlib.sha256(encoded.encode("utf-8")).hexdigest()


@_boundary
def design_geo_study(config: GeoDesignConfig) -> GeoDesignResult:
    """Proposes holdout and exposed geos, or takes `config.holdout_geos`, and
    evaluates the MDE.

    A search that cannot meet the default size limit of GO_DARK, or of a LAUNCH
    that holds out most of the volume, reruns without it and warns; see
    `GeoDesignConfig`. `max_geo_share=1.0`
    designs without the default.

    Args:
        config: The design request.

    Returns:
        The assignment. Insufficient history, infeasible constraints and
        selection failures are reported in `assignment_status`, not raised.
        Fit and inference failures land on `detectability` and keep the
        assignment.

    Raises:
        TypeError: The panel or a setting has the wrong type.
        ValueError: The panel or a setting is malformed.
    """
    core, messages, note = _run_with_fallback(
        config,
        design_study,
        lambda core: (core.assignment_status, core.assignment_reason),
    )
    for message, category in messages:
        warnings.warn(message, category, stacklevel=2)
    return _geo_design_result(config, core, note)


_Result = TypeVar("_Result")


def _stopped_short(status: str, reason: str | None) -> str | None:
    """The status and reason when the constraints were infeasible; a failed
    selection is not the cap's doing, so it gives None."""
    return _with_reason(status, reason or None) if status == "infeasible" else None


def _exposed_cap(config: GeoDesignConfig) -> float | None:
    """The share of total volume at which a geo is too large to be exposed: a
    fifth of the exposed share when a LAUNCH search exposes the smaller arm."""
    share = config.holdout_share
    if (
        config.intervention is not Intervention.LAUNCH
        or config.max_geo_share is not None
        or config.max_geo_outcome is not None
        or share is None
        or share <= 0.5
    ):
        return None
    return (1 - share) / _CAP_DIVISOR


def _large_geos(config: GeoDesignConfig, cap: float) -> tuple[list[GeoId], float]:
    """The geos to hold out because their share of training volume is at least
    `cap`, unless forced into an arm or below `min_geo_outcome`, and the share
    these and the forced holdout geos hold."""
    volume = config.volume_var or config.outcome_var
    rows = config.panel[~config.panel[config.geo_var].isin(config.excluded_geos)]
    days = pd.to_datetime(rows[config.date_var])
    last = days.max() if config.evaluation_end_ds is None else config.evaluation_end_ds
    calendar = sorted(days[days <= last].unique())
    training = calendar[-(config.training_periods + config.test_periods) :]
    training = training[: config.training_periods]
    by_geo = rows[days.isin(training)].groupby(config.geo_var)
    shares = by_geo[volume].sum()
    shares = shares / shares.sum()
    # A geo below the caller's floor can't be held out, so it stays exposed.
    floor = -math.inf if config.min_geo_outcome is None else config.min_geo_outcome
    eligible = (shares >= cap) & (by_geo[config.outcome_var].sum() >= floor)
    forced = {*config.forced_holdout_geos, *config.forced_exposed_geos}
    large = [cast(GeoId, geo) for geo in shares.index[eligible] if geo not in forced]
    return large, float(shares.reindex([*large, *config.forced_holdout_geos]).sum())


def _run_with_exposed_cap(
    config: GeoDesignConfig,
    run: Callable[[DesignConfig], _Result],
    outcome: Callable[[_Result], tuple[str, str | None]],
    cap: float,
) -> tuple[_Result, list[tuple[str, type[Warning]]], str | None]:
    """`_run_with_fallback` for a LAUNCH whose exposed arm is the small one."""
    try:
        large, held = _large_geos(config, cap)
    except (KeyError, TypeError, ValueError):
        large, held = [], 0.0  # a malformed panel, which the run below reports
    if not large:
        return *_caught(config, run, config.design), None
    share = cast(float, config.holdout_share)
    if held > share:  # feasible, but the holdout would outgrow the requested share
        first = (
            f"together with `forced_holdout_geos` they hold {held:.4g} of total "
            f"volume, above holdout_share={share:.4g}"
        )
    else:
        design = replace(
            config.design,
            forced_donor_units=(*config.design.forced_donor_units, *large),
        )
        result, messages = _caught(config, run, design)
        stopped = _stopped_short(*outcome(result))
        if stopped is None:
            return result, messages, None
        first = _geo_text(stopped, config.intervention)
    result, messages = _caught(config, run, config.design)
    if _stopped_short(*outcome(result)) is not None:
        return result, messages, None
    note = (
        f"dropped the LAUNCH default that holds out geos with {cap:.4g} or more of "
        f"total volume: it cannot hold at this holdout_share ({first}). Name the geos to "
        "hold out in `forced_holdout_geos` to keep them out of the exposed arm."
    )
    return result, [*messages, (note, SCMToolsWarning)], note


def _run_with_fallback(
    config: GeoDesignConfig,
    run: Callable[[DesignConfig], _Result],
    outcome: Callable[[_Result], tuple[str, str | None]],
) -> tuple[_Result, list[tuple[str, type[Warning]]], str | None]:
    """`run(config.design)`, rerun without the GO_DARK default cap when its
    `outcome` (status, reason) is infeasible. Returns the result, its warnings
    in geo terms (the note last) and the fallback note. A rerun that is still
    infeasible was not stopped by the cap alone, so it returns without the note
    and its reason names the constraint that binds. A LAUNCH that exposes the
    smaller arm limits that arm instead."""
    design = config.design
    exposed_cap = _exposed_cap(config)
    if exposed_cap is not None:
        return _run_with_exposed_cap(config, run, outcome, exposed_cap)
    result, messages = _caught(config, run, design)
    defaulted = config.max_geo_share is None and design.max_unit_share is not None
    first = _stopped_short(*outcome(result)) if defaulted else None
    if first is None:
        return result, messages, None
    result, messages = _caught(config, run, replace(design, max_unit_share=None))
    if _stopped_short(*outcome(result)) is not None:
        return result, messages, None
    note = (
        f"dropped the GO_DARK default max_geo_share={design.max_unit_share:.4g}: "
        f"the search could not meet it ({_geo_text(first, config.intervention)}). "
        "Set it to keep it."
    )
    return result, [*messages, (note, SCMToolsWarning)], note


def _caught(
    config: GeoDesignConfig,
    run: Callable[[DesignConfig], _Result],
    design: DesignConfig,
) -> tuple[_Result, list[tuple[str, type[Warning]]]]:
    """`run(design)` with its warnings caught and errors in geo terms."""
    intervention, fixed = config.intervention, config.holdout_geos is not None
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        try:
            result = run(design)
        except (TypeError, ValueError) as exc:
            raise _geo_error(exc, intervention, fixed) from exc
    cap = design.max_unit_share
    defaulted = config.max_geo_share is None and cap is not None
    texts = [_geo_warning(w, intervention, fixed) for w in caught]
    if defaulted:
        texts = [
            t.replace("`max_geo_share`", f"`max_geo_share` (GO_DARK default {cap:.4g})")
            if issubclass(w.category, SCMToolsWarning)
            else t
            for t, w in zip(texts, caught)
        ]
    return result, [(t, w.category) for t, w in zip(texts, caught)]


def _geo_design_result(
    config: GeoDesignConfig, core: DesignResult, note: str | None = None
) -> GeoDesignResult:
    intervention = config.intervention
    fixed = config.holdout_geos is not None
    treated, donors = core.treated_unit_ids, core.donor_unit_ids
    holdout, exposed = (
        (treated, donors) if intervention is Intervention.GO_DARK else (donors, treated)
    )
    assignment_hash = (
        None
        if core.provenance["assignment_hash"] is None
        else _assignment_hash(config, core.provenance, core.window, holdout, exposed)
    )
    reason = core.assignment_reason
    return GeoDesignResult(
        assignment_status=core.assignment_status,
        intervention=intervention,
        requested_holdout_share=config.holdout_share,
        window=core.window,
        specification=core.specification,
        provenance=_with_exposed_cap(
            config,
            _geo_provenance(core.provenance, intervention, assignment_hash),
            has_holdout=bool(holdout),
        ),
        design=core,
        assignment_reason=(
            None if reason is None else _geo_text(reason, intervention, fixed)
        ),
        unmet_constraints=tuple(
            _geo_text(text, intervention, fixed) for text in core.unmet_constraints
        ),
        holdout_geos=holdout,
        exposed_geos=exposed,
        treated_geos=treated,
        donor_geos=donors,
        excluded_geos=_excluded_geos(core.excluded_units),
        ineligible_holdout_geos=_excluded_geos(core.cost_arm_ineligible_units),
        volume_denominator=core.total_cost,
        excluded_volume=core.excluded_cost,
        zero_filled_cells=core.zero_filled_cells,
        realized_holdout_volume=core.realized_cost,
        realized_holdout_share=core.realized_cost_share,
        detectability=core.detectability,
        validity_warnings=tuple(
            _geo_text(text, intervention, fixed) for text in core.validity_warnings
        )
        + (() if note is None else (note,)),
        mde_by_test_periods=None
        if core.mde_by_test_periods is None
        else core.mde_by_test_periods.assign(
            reason=[
                _geo_text(reason, intervention, fixed)
                if isinstance(reason, str)
                else None
                for reason in core.mde_by_test_periods["reason"]
            ]
        ),
    )
