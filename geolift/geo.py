# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Geo codes and geo panels.

A geo code is a prefix naming the geo level plus an ID, e.g. `com-2001` for a
Comscore market or `r-3847` for a US state. Only well-formedness is checked
here: whether a code names a real geo needs the code list, which does not ship.
The levels are configuration (`GeoLevel`); `KNOWN_GEO_LEVELS` holds Comscore
markets, US states and US ZIP codes. Which levels and how many codes a study may
use is Meta's call: the Study Declaration API refuses a code it does not accept,
and `StudyDeclarationAPIError` explains why.

Code formats are checked only where a study is declared. An analysis accepts any
string geo IDs and needs only a panel whose geos are exactly the study's; IDs
that mix known levels, whose areas can overlap, raise unless the caller opts
in with `allow_mixed_levels=True`, which warns instead. Panel dates are
checked as given: the caller supplies `treatment_ds` and, when it knows them,
the first and last panel dates.
"""

from __future__ import annotations

import re
import warnings
from collections import Counter
from collections.abc import Collection, Iterable, Sequence
from dataclasses import dataclass

import pandas as pd

from .design import _boundary, Intervention
from .scmtools import AggregationMethod, SCMToolsWarning, StudyConfig

_TREATED = "__geolift_treated__"


@_boundary
@dataclass(frozen=True)
class GeoLevel:
    """A geo level: codes are `prefix` followed by an ID matching `id_pattern`.

    Attributes:
        name: Level name.
        prefix: Code prefix, including its separator, e.g. "com-".
        id_pattern: Regular expression the whole ID after the prefix matches.
    """

    name: str
    prefix: str
    id_pattern: str

    def matches(self, code: str) -> bool:
        return code.startswith(self.prefix) and bool(
            re.fullmatch(self.id_pattern, code[len(self.prefix) :])
        )


COMSCORE_MARKET = GeoLevel("Comscore market", "com-", r"[0-9]+")
US_STATE = GeoLevel("US state", "r-", r"[0-9]+")
US_ZIP_CODE = GeoLevel("US ZIP code", "z-1_", r"[0-9]{5}")
KNOWN_GEO_LEVELS: tuple[GeoLevel, ...] = (COMSCORE_MARKET, US_STATE, US_ZIP_CODE)


@_boundary
def geo_level(
    code: object, levels: Sequence[GeoLevel] = KNOWN_GEO_LEVELS
) -> GeoLevel | None:
    """The level `code` belongs to, or None when it is malformed or not a
    string."""
    if not isinstance(code, str):
        return None
    return next((level for level in levels if level.matches(code)), None)


@_boundary
@dataclass(frozen=True)
class GeoCodeSplit:
    """Codes split by well-formedness, each in input order.

    Attributes:
        well_formed: Codes of a known level.
        malformed: Everything else, including non-strings.
    """

    well_formed: tuple[str, ...]
    malformed: tuple[object, ...]


@_boundary
def split_geo_codes(
    codes: Iterable[object], levels: Sequence[GeoLevel] = KNOWN_GEO_LEVELS
) -> GeoCodeSplit:
    """Splits `codes` into well-formed and malformed codes.

    A well-formed code may still name no real geo; that check needs the code
    list.
    """
    well_formed: list[str] = []
    malformed: list[object] = []
    for code in codes:
        if isinstance(code, str) and geo_level(code, levels) is not None:
            well_formed.append(code)
        else:
            malformed.append(code)
    return GeoCodeSplit(tuple(well_formed), tuple(malformed))


@_boundary
def check_holdout_codes(
    codes: Sequence[object], levels: Sequence[GeoLevel] = KNOWN_GEO_LEVELS
) -> tuple[str, ...]:
    """Checks a holdout list before it is declared: at least one well-formed
    code, without repeats, levels mixed freely. Whether Meta accepts each code
    and the count is left to the API.

    Returns:
        The codes.

    Raises:
        ValueError: The list is empty, repeats a code, or holds a malformed
            code.
    """
    split = split_geo_codes(codes, levels)
    if split.malformed:
        raise ValueError(
            f"{len(split.malformed)} holdout codes are malformed, e.g. "
            f"{list(split.malformed[:5])}; known prefixes are "
            f"{[level.prefix for level in levels]}."
        )
    check_holdout_size(split.well_formed)
    return split.well_formed


def check_holdout_size(codes: Sequence[str]) -> None:
    """Checks that a holdout names at least one code, without repeats.

    Raises:
        ValueError: The list is empty or repeats a code.
    """
    if not codes:
        raise ValueError("the holdout must name at least one geo.")
    _reject_repeats("the holdout", codes)


def _reject_repeats(name: str, geos: Collection[str]) -> None:
    repeated = sorted(g for g, n in Counter(geos).items() if n > 1)
    if repeated:
        raise ValueError(f"{name} repeats {repeated[:5]}.")


@_boundary
def known_levels(
    codes: Iterable[object], levels: Sequence[GeoLevel] = KNOWN_GEO_LEVELS
) -> tuple[GeoLevel, ...]:
    """The distinct known levels among `codes`, by name; codes of no known
    level are ignored."""
    found = {
        level.prefix: level for code in codes if (level := geo_level(code, levels))
    }
    return tuple(sorted(found.values(), key=lambda level: level.name))


def _mixed_levels_message(found: Sequence[GeoLevel]) -> str | None:
    """The mixed-level warning for the known levels `found`, or None for at
    most one level."""
    if len(found) <= 1:
        return None
    return (
        f"the study's geo IDs mix the levels {[level.name for level in found]}; "
        "areas at different levels can overlap, so the effect may be biased, and "
        "we strongly recommend one level per study."
    )


def _check_mixed_levels(
    codes: Iterable[object], levels: Sequence[GeoLevel], allow: bool
) -> None:
    """Raises when `codes` hold IDs of more than one known level, whose areas
    can overlap, e.g. a ZIP code inside a Comscore market; warns instead when
    `allow`."""
    message = _mixed_levels_message(known_levels(codes, levels))
    if message is None:
        return
    if not allow:
        raise ValueError(
            f"{message} Pass `allow_mixed_levels=True` to analyze them anyway."
        )
    warnings.warn(message, SCMToolsWarning, stacklevel=3)


def _warn_mixed_for_analysis(
    codes: Iterable[object],
    levels: Sequence[GeoLevel] = KNOWN_GEO_LEVELS,
    stacklevel: int = 3,
) -> None:
    """Warns, before the study runs, when `codes` mix known levels: the API
    accepts the mix, but analysis will need `allow_mixed_levels=True`."""
    message = _mixed_levels_message(known_levels(codes, levels))
    if message is not None:
        warnings.warn(
            f"{message} Analysis will need `allow_mixed_levels=True`.",
            SCMToolsWarning,
            stacklevel=stacklevel,
        )


# How many geos Meta let one study hold out as of December 2026. The API checks
# the current limit, which can change, so GeoLift only warns past this one.
_HOLDOUT_LIMIT_DEC_2026 = 5_000


def _warn_large_holdout(
    intervention: Intervention | str, holdout: Sequence[str], stacklevel: int = 3
) -> None:
    """Warns when a holdout has more geos than Meta let one study hold out as of
    December 2026."""
    if len(holdout) <= _HOLDOUT_LIMIT_DEC_2026:
        return
    launch = (
        " Under LAUNCH the holdout is every geo that won't see the ads, usually most "
        "of the panel."
        if Intervention(intervention) is Intervention.LAUNCH
        else ""
    )
    warnings.warn(
        f"This study holds out {len(holdout):,} geos, more than the "
        f"{_HOLDOUT_LIMIT_DEC_2026:,} Meta let one study hold out as of December "
        f"2026.{launch} Check it before you declare it: `submit_geo_study(settings, "
        "..., validate=True)` checks Meta's current limit.",
        SCMToolsWarning,
        stacklevel=stacklevel,
    )


@_boundary
def treated_and_donor_geos(
    intervention: Intervention | str,
    *,
    holdout: Collection[str],
    exposed: Collection[str],
) -> tuple[tuple[str, ...], tuple[str, ...]]:
    """The treated and donor geos of a study, each sorted.

    Under LAUNCH the exposed geos are treated and the holdout geos are donors;
    under GO_DARK the holdout geos are treated. Exposed geos are never inferred
    from the holdout: pass them.

    Raises:
        ValueError: An arm is empty or repeats a geo, or the arms overlap.
    """
    arm = Intervention(intervention)
    if not holdout or not exposed:
        raise ValueError("both the holdout and the exposed arm need geos.")
    _reject_repeats("the holdout", holdout)
    _reject_repeats("the exposed arm", exposed)
    shared = sorted(set(holdout) & set(exposed))
    if shared:
        raise ValueError(f"geos in both arms: {shared[:5]}.")
    treated, donors = (
        (holdout, exposed) if arm is Intervention.GO_DARK else (exposed, holdout)
    )
    return tuple(sorted(treated)), tuple(sorted(donors))


def _panel_days(panel: pd.DataFrame, date_var: str) -> pd.DatetimeIndex:
    """The panel's distinct days, sorted. Numeric dates and times of day raise."""
    if date_var not in panel.columns:
        raise ValueError(f"`date_var` {date_var!r} is not a column in panel.")
    dates = panel[date_var]
    if pd.api.types.is_numeric_dtype(dates):
        raise TypeError(
            f"`date_var` column {date_var!r} holds numbers; convert it with "
            "pd.to_datetime(df[col].astype(str), format=...)."
        )
    days = pd.DatetimeIndex(pd.to_datetime(dates).unique()).sort_values()
    if any(day != day.normalize() for day in days):
        raise ValueError(f"`date_var` column {date_var!r} must hold calendar days.")
    return days


def _check_ends(
    days: pd.DatetimeIndex,
    first_date: pd.Timestamp | str | None,
    last_date: pd.Timestamp | str | None,
) -> pd.DatetimeIndex:
    """`days` sorted, after checking it starts and ends on `first_date` and
    `last_date` when they are given."""
    if not len(days):
        raise ValueError("the panel has no dates.")
    days = days.unique().sort_values()
    for name, expected, actual in (
        ("first_date", first_date, days[0]),
        ("last_date", last_date, days[-1]),
    ):
        if expected is not None and pd.Timestamp(expected) != actual:
            raise ValueError(
                f"the panel's {name.replace('_', ' ')} is "
                f"{actual.date().isoformat()}, not {pd.Timestamp(expected)}."
            )
    return days


def _skipped_days_message(
    days: pd.DatetimeIndex, treatment_ds: pd.Timestamp
) -> str | None:
    """The warning for the days inside `days`' range that no geo has, which a
    study skips, naming how many fall on or after `treatment_ds`; None when no
    day is absent."""
    absent = pd.date_range(days[0], days[-1], freq="D").difference(days)
    if not len(absent):
        return None
    n = len(absent)
    message = (
        f"{n} {'day is' if n == 1 else 'days are'} absent for every geo and "
        f"skipped, e.g. {[day.date().isoformat() for day in absent[:5]]}; "
        "periods count only the days the panel has."
    )
    during = int((absent >= treatment_ds).sum())
    if during:
        message += (
            f" {during} of them {'is' if during == 1 else 'are'} in the study "
            f"period, so the effect covers {during} fewer "
            f"{'day' if during == 1 else 'days'}."
        )
    return message


@_boundary
def check_daily_calendar(
    days: pd.DatetimeIndex,
    *,
    first_date: pd.Timestamp | str | None = None,
    last_date: pd.Timestamp | str | None = None,
) -> None:
    """Checks that `days` is every calendar day from its first to its last, and
    starts and ends on `first_date` and `last_date` when they are given.

    Raises:
        ValueError: A day is absent for every geo, or the panel starts or ends on
            another day.
    """
    days = _check_ends(days, first_date, last_date)
    missing = pd.date_range(days[0], days[-1], freq="D").difference(days)
    if len(missing):
        raise ValueError(
            f"{len(missing)} days are absent for every geo, e.g. "
            f"{[day.date().isoformat() for day in missing[:5]]}."
        )


@_boundary
def geo_study_config(
    panel: pd.DataFrame,
    *,
    outcome_var: str,
    geo_var: str,
    date_var: str,
    treated_geos: Collection[str],
    donor_geos: Collection[str],
    treatment_ds: pd.Timestamp | str,
    first_date: pd.Timestamp | str | None = None,
    last_date: pd.Timestamp | str | None = None,
    zero_fill: bool = False,
    aggregation_method: AggregationMethod | str | None = None,
    covariates: Sequence[str] = (),
    levels: Sequence[GeoLevel] = KNOWN_GEO_LEVELS,
    allow_mixed_levels: bool = False,
) -> StudyConfig:
    """Checks a geo-by-day panel against a study and builds its `StudyConfig`.

    The panel's geo IDs must be exactly the treated and donor geos. A day absent
    for every geo is skipped with a warning that names it, so the day after it
    is the next period. Any string IDs are accepted; IDs that
    mix known levels raise unless `allow_mixed_levels`, which warns instead. A geo-day absent for one geo raises unless
    `zero_fill`, which fills a zero outcome and counts the cells in
    `StudyConfig.zero_filled_cells`.

    Args:
        panel: One row per geo and day.
        outcome_var: Outcome column.
        geo_var: Geo code column.
        date_var: Day column.
        treated_geos: Geos whose exposure changes; see `treated_and_donor_geos`.
        donor_geos: Geos that keep their exposure.
        treatment_ds: First treated day.
        first_date: The panel's expected first day, if known.
        last_date: The panel's expected last day, if known.
        zero_fill: Fill absent geo-days with a zero outcome.
        aggregation_method: As in `StudyConfig`.
        covariates: As in `StudyConfig`; never filled.
        levels: Known geo levels, for the mixed-level check.
        allow_mixed_levels: Analyze IDs that mix known levels, with a warning,
            rather than raise.

    Returns:
        The study, with a treatment column named "__geolift_treated__".

    Raises:
        ValueError: IDs that mix known levels without `allow_mixed_levels`,
            a row with no geo code, a
            repeated geo, geos in both or neither arm, panel
            geos that differ
            from the study's, a panel that starts or ends on another day, or a
            `StudyConfig` rule,
            including an absent geo-day without
            `zero_fill`.
        TypeError: A column has the wrong type.
    """
    _reject_repeats("`treated_geos`", treated_geos)
    _reject_repeats("`donor_geos`", donor_geos)
    treated, donors = set(treated_geos), set(donor_geos)
    if not treated or not donors:
        raise ValueError("the study needs treated and donor geos.")
    shared = sorted(treated & donors)
    if shared:
        raise ValueError(f"geos both treated and donor: {shared[:5]}.")
    study_geos = treated | donors
    _check_mixed_levels(study_geos, levels, allow_mixed_levels)
    if geo_var not in panel.columns:
        raise ValueError(f"`geo_var` {geo_var!r} is not a column in panel.")
    if _TREATED in panel.columns:
        raise ValueError(f"the panel must not have a {_TREATED!r} column.")
    if panel[geo_var].isna().any():
        raise ValueError(f"`geo_var` column {geo_var!r} has rows with no geo code.")
    panel_geos = set(panel[geo_var].unique())
    missing = sorted(study_geos - panel_geos)
    extra = sorted(map(str, panel_geos - study_geos))
    if missing or extra:
        raise ValueError(
            "the panel's geos must match the study's exactly: "
            f"{len(missing)} missing, e.g. {missing[:5]}; {len(extra)} extra, "
            f"e.g. {extra[:5]}."
        )
    days = _check_ends(_panel_days(panel, date_var), first_date, last_date)
    start = pd.Timestamp(treatment_ds)
    if not isinstance(start, pd.Timestamp):
        raise ValueError(f"`treatment_ds` must be a date; got {treatment_ds!r}.")
    skipped = _skipped_days_message(days, start)
    if skipped is not None:
        warnings.warn(skipped, SCMToolsWarning, stacklevel=2)
    data = panel.assign(**{_TREATED: panel[geo_var].isin(treated).astype(int)})
    with warnings.catch_warnings():
        # The warning above names the skipped days.
        warnings.filterwarnings("ignore", ".*unevenly spaced", SCMToolsWarning)
        return StudyConfig(
            panel=data,
            outcome_var=outcome_var,
            unit_id_var=geo_var,
            date_var=date_var,
            covariates=covariates,
            treatment_var=_TREATED,
            treatment_ds=start,
            aggregation_method=aggregation_method,
            zero_fill=zero_fill,
        )
