# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""What the power plots draw, in both plot styles: the curves, MDE lines, axis
formats and ranges, every word, and the interval traces both styles share.
`plots` (classic) and `plots_geolift` add the look."""

from __future__ import annotations

import math
from collections.abc import Mapping, Sequence
from dataclasses import dataclass, replace
from typing import cast, Literal, TYPE_CHECKING

import numpy as np
import pandas as pd

from . import plot_text as pt
from .main import warn_caller

if TYPE_CHECKING:
    import plotly.graph_objects as go

    from ..design.design import Detectability
    from ..power.analysis import MdeResult

# Wording keys for each `ci_tails`: "lower" tests for an increase and "upper" for a
# decrease (`power.mde._power_at`).
_TAILS = {
    "two": "two_sided",
    "lower": "one_sided_increase",
    "upper": "one_sided_decrease",
}


@dataclass(frozen=True)
class Curve:
    """One candidate's power at each true effect, and its signed MDE; None for
    an unreachable target, which draws no marker."""

    label: str
    effects: list[float]
    powers: list[float]
    mde: float | None
    mde_power: float | None
    legend: str
    mde_text: str
    # Hover line under the MDE marker.
    detail: str
    # Power interval `(lower, upper)` at each effect and the signed MDE interval;
    # None without intervals.
    band: tuple[list[float], list[float]] | None = None
    mde_interval: tuple[float, float] | None = None


@dataclass(frozen=True)
class PowerCurve:
    head: str
    sub_lines: list[str]
    # Every candidate's label, drawn or left out, so colours stay fixed.
    labels: list[str]
    curves: list[Curve]
    targets: list[tuple[float, str]]
    x_title: str
    y_title: str
    fmt: str
    x_tickformat: str | None
    empty_text: str


@dataclass(frozen=True)
class MdeLine:
    label: str
    # The label, or the estimator for an unnamed table; picks the colour.
    color_key: str
    lengths: np.ndarray
    # Signed (negative for a decrease test); NaN where the length has no MDE.
    mdes: np.ndarray
    # Per length: "Analytic (1 Window)" or "Backtested (4 Windows)".
    hover: list[str]
    # Signed MDE interval ends above and below each MDE; NaN where absent, None
    # without intervals.
    top: np.ndarray | None = None
    bottom: np.ndarray | None = None


@dataclass(frozen=True)
class MdeByLength:
    head: str
    sub_lines: list[str]
    lines: list[MdeLine]
    empty: bool
    lengths: list[int]
    x_range: list[float]
    y_tickformat: str
    x_title: str
    y_title: str
    periods: str
    fmt: str
    empty_text: str


def _percent(p: float) -> str:
    return f"{p * 100:.4g}%"


def _test_name(level: float, tails: str, w: Mapping[str, str]) -> str:
    """`95% Two-Sided`: the confidence level and sidedness."""
    return f"{_percent(level)} {w[_TAILS[tails]] if tails in _TAILS else tails}"


def _shared(names: Sequence[str], what: str) -> str | None:
    """The one name every candidate shares, or None after warning that `what`
    differ."""
    distinct = sorted(set(names))
    if len(distinct) <= 1:
        return distinct[0] if distinct else None
    warn_caller(
        f"The candidates have different {what} ({'; '.join(distinct)}), so their "
        "power and MDEs are not comparable; each legend entry names its own."
    )
    return None


def _windows(n: int, w: Mapping[str, str]) -> str:
    return f"{n} {w['window' if n == 1 else 'windows']}"


def _basis(noun: str, counts: Sequence[int], ranged: bool, w: Mapping[str, str]) -> str:
    """`Analytic Power, Assuming No Effect in 1 Historical Window`, or
    `Backtested ... in 4 Historical Windows`. Different counts drop the count, or
    show their range when `ranged`; a mix of one and several drops the method."""
    lo, hi = min(counts), max(counts)
    method = w["analytic"] if hi == 1 else w["backtested"] if lo > 1 else ""
    if lo == hi:
        span = f"{lo} {w['historical_window' if lo == 1 else 'historical_windows']}"
    elif ranged:
        span = f"{lo}–{hi} {w['historical_windows']}"
    else:
        span = w["historical_windows"]
    return f"{method} {noun}, {w['assuming_no_effect']} {w['in']} {span}".strip()


def _left_out(where: str, reason: str, w: Mapping[str, str]) -> str:
    """`Left Out: SC at 7, 14 Periods (reason)`; the reason is shown as written."""
    where = f"{where} " if where else ""
    return f"{w['left_out']}: {where}({reason})"


def _head(title: str | None, short: str | None, text: str) -> str:
    """A caller's `title`, else `"<estimator>: <text>"`, or `text` alone."""
    return title if title is not None else pt.head("", short or "", text)


def _sub_lines(
    title: str | None,
    subtitle: str | None,
    detail: str,
    basis: str,
    note: str,
    left_out: list[str],
) -> list[str]:
    """A caller's `title` takes `subtitle` alone; a library title takes the panel,
    the basis of the numbers and any note. Left-out candidates follow either."""
    head = [subtitle or ""] if title is not None else [detail, basis, note]
    return head + left_out


def _span(found: Detectability, effect_scale: str) -> float:
    """Effect magnitude the default grid of an unreachable design scales by:
    its peak, or ten mean SEs when power only nears its peak."""
    effect = next(e for scale, e, _ in found.mde_peak if scale == effect_scale)
    if math.isfinite(effect):
        return effect
    return 10 * next(t[1] for t in found.mde_window_terms if t[0] == effect_scale)


def _effect_format(relative: bool, decimals: int) -> str:
    return f".{decimals}%" if relative else f",.{decimals}f"


def _percent_ticks(span: float) -> str:
    return ".0%" if span >= 0.05 else ".1%"


def power_curve(  # noqa: C901
    detectability: Detectability | Mapping[str, Detectability],
    effect_sizes: Sequence[float] | None,
    effect_scale: Literal["relative", "average"],
    method: str | None,
    decimals: int,
    title: str | None,
    subtitle: str | None,
    labels: Mapping[str, str] | None,
) -> PowerCurve:
    """The curves and words of `plot_power_curve`; see its docstring."""
    # Imported here: `power.analysis` imports `methods`, which imports the plots.
    from ..power.analysis import _validate_effect_scale

    _validate_effect_scale(effect_scale)
    if effect_sizes is not None and any(e < 0 for e in effect_sizes):
        raise ValueError(
            "effect_sizes are magnitudes and must be non-negative; a candidate with "
            "ci_tails='upper' is scored at their negatives."
        )
    w = pt.words(labels)
    named = isinstance(detectability, Mapping)
    candidates = (
        dict(detectability)
        if isinstance(detectability, Mapping)
        else {detectability.estimator or "": detectability}
    )
    relative = effect_scale == "relative"
    fmt = _effect_format(relative, decimals)
    drawn: dict[str, tuple[Detectability, MdeResult, float | None]] = {}
    dropped: dict[str, list[str]] = {}
    for label, found in candidates.items():
        try:
            found.power([0.0], effect_scale)
        except ValueError as exc:
            # The status error reads "...: None" when there is no reason.
            if found.status not in ("estimated", "unreachable") or found.mde is None:
                reason = found.reason or f"the detectability is {found.status}"
            else:
                reason = found.relative_reason or str(exc)
            dropped.setdefault(reason, []).append(label)
            continue
        mde = cast("MdeResult", found.mde)
        value = found.relative_mde if relative else mde.average_mde
        drawn[label] = (found, mde, value)
    short, detail = pt.split_method(method) if method else (None, "")
    if short is None and len(candidates) == 1:
        short = next(iter(candidates.values())).estimator
    tests = {
        label: _test_name(1 - cast(float, mde.alpha), cast(str, mde.ci_tails), w)
        for label, (_, mde, _) in drawn.items()
    }
    shared_test = _shared(list(tests.values()), "confidence levels or sidedness")
    targets = sorted(
        {cast(float, found.target_power) for found, _, _ in drawn.values()}
    )
    if len(targets) > 1:
        _shared([_percent(p) for p in targets], "target power")
    counts = {
        label: found.mde_windows_used or 1 for label, (found, _, _) in drawn.items()
    }
    shared_count = len(set(counts.values())) <= 1
    curves = []
    for label, (found, mde_result, value) in drawn.items():
        span = _span(found, effect_scale) if value is None else value
        grid = (
            {float(e) for e in effect_sizes}
            if effect_sizes is not None
            else {float(e) for e in np.linspace(0.0, 2.5 * span or 1.0, 41)}
        )
        peak = (
            next(e for scale, e, _ in found.mde_peak if scale == effect_scale)
            if value is None and effect_sizes is None
            else math.inf
        )
        point = value if value is not None else peak if math.isfinite(peak) else None
        raw = found.relative_mde_interval if relative else found.average_mde_interval
        ends = (abs(raw[0]), abs(raw[1])) if raw is not None and point == value else ()
        magnitudes = sorted(grid if point is None else grid | {point, *ends})
        sign = -1.0 if found.ci_tails == "upper" else 1.0
        effects = [sign * m for m in magnitudes]
        powers = [power for _, power in found.power(effects, effect_scale)]
        band, mde_interval = _intervals(found, effects, effect_scale, sign)
        if value is None:
            peak = next(p for s, _, p in found.mde_peak if s == effect_scale)
            mde_text = pt.join(w["target_unreachable"], f"{w['peak']} {peak:.0%}")
        else:
            mde_text = f"{w['mde']} {pt.num(sign * value, fmt)}"
            if mde_interval is not None:
                lo, hi = min(mde_interval), max(mde_interval)
                mde_text += f" {pt.interval(lo, hi, fmt)}"
        target = (
            f" {w['at']} {_percent(cast(float, found.target_power))} {w['power_axis']}"
            if len(targets) > 1
            else ""
        )
        legend = pt.join(
            mde_text + target, "" if shared_count else _windows(counts[label], w)
        )
        legend += "" if shared_test else f" ({tests[label]})"
        df = mde_result.degrees_of_freedom
        curves.append(
            Curve(
                label=label,
                effects=effects,
                powers=powers,
                mde=None if value is None else sign * value,
                mde_power=None if value is None else powers[magnitudes.index(value)],
                legend=f"{label} · {legend}" if named else legend,
                mde_text=mde_text,
                detail=(
                    ""
                    if df is None
                    else f"{pt.num(df, ',.4g')} {w['degrees_of_freedom']}"
                ),
                band=band,
                mde_interval=mde_interval,
            )
        )
    basis = (
        pt.join(
            _basis(w["power_axis"], list(counts.values()), False, w),
            shared_test or "",
            w["interval_band"] if any(c.band is not None for c in curves) else "",
        )
        if drawn
        else ""
    )
    note = (
        ""
        if relative
        else f"{w['average_effects']} {w['per']} {w['period']}, {w['not_totals']}"
    )
    left_out = [
        _left_out(", ".join(x for x in where if x), reason, w)
        for reason, where in dropped.items()
    ]
    span = max((abs(e) for curve in curves for e in curve.effects), default=0.0)
    return PowerCurve(
        head=_head(title, short, w["power_title"]),
        sub_lines=_sub_lines(title, subtitle, detail, basis, note, left_out),
        labels=list(candidates),
        curves=curves,
        targets=[(p, f"{w['target_power']} {_percent(p)}") for p in targets],
        x_title=w["relative_effect_axis" if relative else "average_effect_axis"],
        y_title=w["power_axis"],
        fmt=fmt,
        x_tickformat=_percent_ticks(span or 1.0) if relative else None,
        empty_text=w["no_mde"],
    )


def mde_by_length(
    mdes: pd.DataFrame | Mapping[str, pd.DataFrame],
    method: str | None,
    decimals: int,
    title: str | None,
    subtitle: str | None,
    labels: Mapping[str, str] | None,
) -> MdeByLength:
    """The lines and words of `plot_mde_by_test_length`; see its docstring."""
    w = pt.words(labels)
    tables = dict(mdes) if isinstance(mdes, Mapping) else {"": mdes}
    short, detail = pt.split_method(method) if method else ("", "")
    periods = w["periods"]
    fmt = _effect_format(True, decimals)
    lines: list[MdeLine] = []
    dropped: dict[tuple[str, str], list[int]] = {}
    counts: list[int] = []
    tests: dict[str, set[str]] = {}
    for label, table in tables.items():
        rows = table.sort_values("test_periods")
        ok = (rows["status"] == "estimated").to_numpy()
        who = label or short
        for length, status, reason in rows.loc[
            ~ok, ["test_periods", "status", "reason"]
        ].itertuples(index=False):
            text = reason if isinstance(reason, str) and reason else status
            dropped.setdefault((who, text), []).append(int(length))
        kept = rows[ok]
        counts += [int(n) for n in kept["mde_windows_used"].dropna()]
        tests[label] = {
            pt.join(f"{_percent(p)} {w['power_axis']}", _test_name(level, tails, w))
            for p, tails, level in kept[
                ["target_power", "ci_tails", "confidence_level"]
            ].itertuples(index=False)
        }
        sign = np.where(rows["ci_tails"] == "upper", -1.0, 1.0)
        values = sign * rows["relative_mde"].to_numpy(dtype=float)
        top = bottom = None
        if "relative_mde_lower" in rows:
            lower = sign * rows["relative_mde_lower"].to_numpy(dtype=float)
            upper = sign * rows["relative_mde_upper"].to_numpy(dtype=float)
            top, bottom = np.maximum(lower, upper), np.minimum(lower, upper)
        hover = [
            ""
            if pd.isna(n)
            else f"{w['analytic' if n == 1 else 'backtested']} ({_windows(int(n), w)})"
            for n in rows["mde_windows_used"]
        ]
        if top is not None and bottom is not None:
            hover = [
                f"{text}<br>{w['interval']} {pt.interval(lo, hi, fmt)}"
                if np.isfinite(lo) and np.isfinite(hi)
                else text
                for text, lo, hi in zip(hover, bottom, top)
            ]
        lines.append(
            MdeLine(
                label=label,
                color_key=who,
                lengths=rows["test_periods"].to_numpy(),
                mdes=np.where(ok, values, np.nan),
                hover=hover,
                top=top,
                bottom=bottom,
            )
        )
    shared_test = _shared(
        [t for names in tests.values() for t in names], "target power or tests"
    )
    if shared_test is None:
        lines = [
            replace(
                line, label=f"{line.label} ({'; '.join(sorted(tests[line.label]))})"
            )
            if line.label and tests[line.label]
            else line
            for line in lines
        ]
    basis = (
        pt.join(
            _basis(w["mde"], counts, True, w),
            shared_test or "",
            (
                w["interval_whiskers"]
                if any(line.top is not None for line in lines)
                else ""
            ),
        )
        if counts
        else ""
    )
    left_out = [
        _left_out(
            f"{who} {w['at']} " * bool(who)
            + f"{', '.join(map(str, lengths))} {periods}",
            reason,
            w,
        )
        for (who, reason), lengths in dropped.items()
    ]
    drawn = [abs(v) for line in lines for v in line.mdes if np.isfinite(v)]
    lengths = sorted({int(n) for line in lines for n in line.lengths})
    step = min(np.diff(lengths)) if len(lengths) > 1 else 1
    return MdeByLength(
        head=_head(title, short, w["mde_title"]),
        sub_lines=_sub_lines(title, subtitle, detail, basis, "", left_out),
        lines=lines,
        empty=not drawn,
        lengths=lengths,
        x_range=(
            [lengths[0] - 0.5 * step, lengths[-1] + 0.5 * step] if lengths else []
        ),
        y_tickformat=_percent_ticks(max(drawn, default=0.0)),
        x_title=f"{w['test_length']} ({periods})",
        y_title=w["relative_mde_axis"],
        periods=periods,
        fmt=fmt,
        empty_text=w["no_mde"],
    )


def _intervals(
    found: Detectability, effects: list[float], effect_scale: str, sign: float
) -> tuple[tuple[list[float], list[float]] | None, tuple[float, float] | None]:
    """The power interval at `effects` and the signed MDE interval; None for
    either the design does not give."""
    if not found.mde_window_terms:
        return None, None
    scale = cast(Literal["relative", "average"], effect_scale)
    rows = found.power_interval(effects, scale)
    band = ([lo for _, lo, _ in rows], [hi for _, _, hi in rows])
    interval = (
        found.relative_mde_interval
        if scale == "relative"
        else found.average_mde_interval
    )
    if interval is None:
        return band, None
    return band, (sign * interval[0], sign * interval[1])


def draw_target(
    fig: go.Figure, data: PowerCurve, target: float, text: str, line: dict[str, object]
) -> None:
    """The target-power line as a trace across the curves' effects, drawn before
    them: a shape would paint over the MDE whisker."""
    import plotly.graph_objects as go

    effects = [e for curve in data.curves for e in curve.effects]
    fig.add_trace(
        go.Scatter(
            x=[min(effects), max(effects)],
            y=[target, target],
            mode="lines",
            name=text,
            line=line,
            hoverinfo="skip",
            showlegend=False,
        )
    )


def draw_band(fig: go.Figure, curve: Curve, color: str) -> None:
    """`curve`'s power interval as a light band in its colour, outside the
    legend."""
    import plotly.graph_objects as go

    if curve.band is None:
        return
    lower, upper = curve.band
    fig.add_trace(
        go.Scatter(
            x=curve.effects + curve.effects[::-1],
            y=upper + lower[::-1],
            mode="lines",
            fill="toself",
            fillcolor=color,
            opacity=0.14,
            line={"width": 0},
            hoverinfo="skip",
            showlegend=False,
            legendgroup=curve.label,
        )
    )


def mde_whisker(curve: Curve, color: str, thickness: float) -> dict[str, object] | None:
    """Capless `error_x` for the MDE trace `[(mde, 0), (mde, mde_power)]`: the
    MDE interval through the MDE dot. None without an interval."""
    if curve.mde_interval is None or curve.mde is None:
        return None
    lo, hi = sorted(curve.mde_interval)
    return {
        "type": "data",
        "symmetric": False,
        "array": [0.0, hi - curve.mde],
        "arrayminus": [0.0, curve.mde - lo],
        "color": color,
        "thickness": thickness,
        "width": 0,
    }


def length_whiskers(
    line: MdeLine, color: str, thickness: float
) -> dict[str, object] | None:
    """Capless asymmetric `error_y` spanning each length's MDE interval; None
    without intervals."""
    if line.top is None or line.bottom is None:
        return None
    return {
        "type": "data",
        "symmetric": False,
        "array": line.top - line.mdes,
        "arrayminus": line.mdes - line.bottom,
        "color": color,
        "thickness": thickness,
        "width": 0,
    }


def warn_empty() -> None:
    warn_caller("Nothing can be drawn: every candidate was left out.")
