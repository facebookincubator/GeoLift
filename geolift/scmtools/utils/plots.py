# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import os
import re
from collections.abc import Callable, Mapping, Sequence
from dataclasses import dataclass
from functools import lru_cache
from typing import Any, Literal, Optional, Tuple, TYPE_CHECKING

import numpy as np
import pandas as pd

from . import plot_text as pt, power_plot_data as ppd
from .constants import (
    COL_LABEL,
    COL_LINE_TYPE,
    COL_LOWER,
    COL_NOBS,
    COL_POINT_EST,
    COL_UNIT,
    COL_UPPER,
    COL_WEIGHT,
    INTERCEPT,
    NORM_MEAN,
    NORM_STD,
    TREATED_COL,
)
from .main import get_default_file_path, today, vprint, warn_caller

if TYPE_CHECKING:
    import plotly.graph_objects as go

    from ..design.design import Detectability

_PRE_MEAN_COLOR = "#6B6B78"
_POST_MEAN_COLOR = "#CD0000"
_TREATMENT_COLOR = "#4A4A57"
# The treated series; a single design's power plots use it too.
_TREATED_COLOR = "#CD0000"
_LABEL_BG = "rgba(255, 255, 255, 0.85)"
# Px between a label's box and its anchor line or the plot edge.
_LABEL_GAP = 4
# Rendered line height as a multiple of the font size.
_LINE_H = 1.3


@lru_cache(maxsize=1)
def _template() -> Any:
    """plotly's default template, white gridlines included, on a soft blue-grey plot
    area. Set on each figure rather than as plotly's process-wide default."""
    import plotly.graph_objects as go
    import plotly.io as pio

    ours = go.layout.Template(layout={"plot_bgcolor": "#F3F5F9"})
    return pio.templates.merge_templates(pio.templates["plotly"], ours)


def _stacked_callout(
    name: str, value: str, size: float, muted: str
) -> tuple[str, float]:
    """A mean callout's markup, a small `muted` name over its bold value, and the
    value's font size; the caller colours the value."""
    text = (
        f'<span style="font-size:{0.75 * size:.1f}px;color:{muted}">{name}</span>'
        f"<br><b>{value}</b>"
    )
    return text, round(1.15 * size, 1)


def save_plot_as_png(
    fig: go.Figure,
    file_name: Optional[str] = None,
    file_path: Optional[str] = None,
) -> None:
    """
    Saves a plotly figure as a PNG file using kaleido package

    Args:
        fig (go.Figure): A plotly figure object.
        file_name (str): The name of the file to save.
        file_path (str): The path to save the file.
    """

    if file_path is None:
        file_path = get_default_file_path()
    if not file_path.endswith(os.path.sep):
        file_path += os.path.sep
    if file_name is None:
        file_name = f"scm_plot_{today()}.png"
    if not file_name.endswith(".png"):
        file_name += ".png"

    try:
        if not os.path.exists(file_path):
            os.makedirs(file_path)
            vprint(f"Created directory: {file_path}")
        fig.write_image(file_path + file_name)
        vprint(f"Saved figure to {file_path + file_name}")
    except FileNotFoundError:
        warn_caller(f"The figure was not saved: cannot create {file_path}.")
        vprint(f"Cannot create and save to directory: {file_path}")
    except Exception as e:
        warn_caller(f"The figure was not saved ({type(e).__name__}: {e}).")
        vprint(f"An error occurred while trying to save figure: {e}")


def prep_date(
    date_cadence: str = "Day",
    date_tick: Optional[str] = None,
    date_tickformat: Optional[str] = None,
) -> Tuple[str, str]:
    """
    Validate date cadence and set date_tick and date_tickformat.

    Args:
        date_cadence (str, optional): The cadence of the dates in the data. Defaults to "Day".
        date_tick (Optional[str], optional): The tick format for the date axis. Defaults to None.
        date_tickformat (Optional[str], optional): The tick format for the date axis. Defaults to None.
    """
    valid_date_cadence_list = [
        "year",
        "month",
        "week",
        "day",
    ]
    if date_cadence.lower() not in valid_date_cadence_list:
        raise ValueError(
            f"'{date_cadence}' is not a valid date_cadence. Valid options are: {valid_date_cadence_list}."
        )

    date_tick = (
        (
            "M12"
            if date_cadence.lower() == "year"
            else "M6"
            if date_cadence.lower() == "month"
            else "M3"
        )
        if date_tick is None
        else date_tick
    )
    date_tickformat = (
        ("%Y" if date_cadence.lower() == "year" else "%b-%Y")
        if date_tickformat is None
        else date_tickformat
    )

    return date_tick, date_tickformat


_DAY_MS = 86_400_000


def date_ticks(
    dates: Any, date_tick: str | int | None = None, tickformat: str | None = None
) -> tuple[str | int | None, str | None]:
    """Fill whichever of `date_tick` / `tickformat` the caller left as None from the
    span of the plotted `dates`, for roughly 4-10 ticks: weekly ("%b %d") up to ~10
    weeks, monthly up to ~9 months, quarterly up to ~3 years, else yearly ("%Y").
    Non-date or single-date axes are returned unchanged."""
    if date_tick is not None and tickformat is not None:
        return date_tick, tickformat
    index = pd.Index(dates).dropna()
    if len(index) < 2 or not pd.api.types.is_datetime64_any_dtype(index):
        return date_tick, tickformat
    days = (index.max() - index.min()).days
    auto_tick, auto_format = (
        (7 * _DAY_MS, "%b %d")
        if days <= 70
        else ("M1", "%b-%Y")
        if days <= 275
        else ("M3", "%b-%Y")
        if days <= 1100
        else ("M12", "%Y")
    )
    return (
        auto_tick if date_tick is None else date_tick,
        auto_format if tickformat is None else tickformat,
    )


# Average glyph advance as a fraction of the font size (px), used to estimate
# rendered text width since Plotly does not auto-wrap titles or legend entries.
# Treated labels skew uppercase/digits/"=" (wide glyphs), so this is on the
# generous side to wrap a touch early rather than let text bleed off-frame.
_GLYPH_W_FRAC = 0.60
# Fraction of the plot width the title may occupy before we wrap.
_TITLE_USABLE_FRAC = 0.92


def _wrap_label(
    text: str, line_chars: int, first_line_chars: Optional[int] = None
) -> str:
    """Greedily wrap ``text`` on spaces so no line exceeds the char budget,
    joining lines with ``<br>``. ``first_line_chars`` lets the first line carry a
    smaller budget (e.g. when a title prefix already occupies part of it)."""
    if first_line_chars is None:
        first_line_chars = line_chars
    words = text.split(" ")
    lines: list[str] = []
    current = ""
    budget = first_line_chars
    for w in words:
        candidate = w if not current else f"{current} {w}"
        if len(candidate) > budget and current:
            lines.append(current)
            current = w
            budget = line_chars
        else:
            current = candidate
    if current:
        lines.append(current)
    return "<br>".join(lines)


# Extra top-margin (px) per wrapped title line, so a multi-line title keeps the
# same breathing room as a single-line one instead of crowding the top edge.
_TITLE_LINE_PX = 22


# Px reserved around a single legend entry (marker line sample + gutters) on top
# of its text. Used to estimate the column a right-side vertical legend steals.
_LEGEND_SWATCH_PX = 40


def _right_legend_width(fig: go.Figure, legend_font_size: float) -> int:
    """Estimate the px width a right-side vertical legend reserves, from its widest
    entry label.

    Plotly draws a vertical (right) legend in its own column and shrinks the plot
    ("paper") area to fit it. A left-aligned title is rendered over that narrowed
    area, so the title-wrap budget must subtract this width or the first line
    bleeds under the legend and clips. Returns 0 when there are no legend entries.
    """
    names = [
        t.name
        for t in fig.data
        if t.name and getattr(t, "showlegend", None) is not False
    ]
    if not names:
        return 0
    max_chars = max(len(n) for n in names)
    return int(max_chars * _GLYPH_W_FRAC * legend_font_size + _LEGEND_SWATCH_PX)


def _title_text(
    head: str, sub_lines: list[str], width: int, size: float
) -> tuple[str, int]:
    """The bold title, wrapped so it never bleeds past `width`, over its subtitle
    lines. Returns the text and how many extra lines the title wrapped onto."""
    head_font = 1.2 * size
    usable_px = width * _TITLE_USABLE_FRAC
    chars = max(int(usable_px / max(_GLYPH_W_FRAC * head_font, 1.0)), 1)
    wrapped = _wrap_label(head, chars)
    text = f"<span style='font-size:{head_font:.0f}px'><b>{wrapped}</b></span>"
    lines = [s for s in sub_lines if s]
    if lines:
        text += "<br>" + "<br>".join(lines)
    return text, wrapped.count("<br>")


def _padded_range(*values: Any, include_zero: bool = False) -> list[float]:
    """Min and max of the finite `values` (and 0 if asked), padded by 4% of the span."""
    v = np.concatenate([np.asarray(a, dtype=float).ravel() for a in values])
    v = v[np.isfinite(v)]
    if include_zero or not v.size:
        v = np.append(v, 0.0)
    lo, hi = float(v.min()), float(v.max())
    pad = 0.04 * (hi - lo) or 0.04 * abs(hi) or 1.0
    return [lo - pad, hi + pad]


def _x_num(values: Any) -> np.ndarray:
    """Axis positions as floats: numbers as they are, dates as epoch nanoseconds."""
    arr = np.atleast_1d(np.asarray(values))
    if arr.dtype.kind in "biuf":
        return arr.astype(float)
    return pd.to_datetime(arr).asi8.astype(float)


# A label box (x0, x1, y0, y1) in px from the plot area's bottom-left corner.
_Box = tuple[float, float, float, float]


@dataclass
class _Canvas:
    """What a figure draws in its plot area, in px from the bottom-left corner: its
    lines and markers as segments (xa, ya, xb, yb) and its bars as boxes."""

    width: float
    height: float
    x_px: Callable[[Any], np.ndarray]
    y_px: Callable[[Any], np.ndarray]
    segments: np.ndarray
    rects: np.ndarray


def _canvas(fig: go.Figure) -> _Canvas:
    """Map `fig`'s traces to plot-area px from its size, margins and axis ranges; the
    primary y-axis range must be set. An unset margin takes plotly's default (100 px
    at the top, 80 px elsewhere), a right-side vertical legend's column is estimated,
    and any room plotly's automargin adds is not counted."""
    lay = fig.layout
    m = lay.margin
    left, right, top, bottom = (
        d if v is None else v for v, d in ((m.l, 80), (m.r, 80), (m.t, 100), (m.b, 80))
    )
    if lay.showlegend is not False and lay.legend.orientation != "h":
        right += _right_legend_width(fig, lay.legend.font.size or 12)
    width, height = lay.width - left - right, lay.height - top - bottom

    traces = [(t, _x_num(t.x)) for t in fig.data]

    def half_bar(t: Any, x: np.ndarray) -> float:
        # Bars are 0.8 of the narrowest spacing wide, at plotly's default gap.
        if t.type != "bar" or x.size < 2:
            return 0.0
        return 0.4 * float(np.diff(np.sort(x)).min())

    if lay.xaxis.range is not None:
        x_lo, x_hi = _x_num(lay.xaxis.range)
    else:
        x_lo = min(float(np.nanmin(x)) - half_bar(t, x) for t, x in traces)
        x_hi = max(float(np.nanmax(x)) + half_bar(t, x) for t, x in traces)
    x_scale = width / (x_hi - x_lo) if x_hi > x_lo else 0.0

    def x_px(v: Any) -> np.ndarray:
        return (_x_num(v) - x_lo) * x_scale

    def axis_px(lo_hi: Any) -> Callable[[Any], np.ndarray]:
        lo, hi = lo_hi
        return lambda v: (np.asarray(v, dtype=float) - lo) / (hi - lo) * height

    y_px = axis_px(lay.yaxis.range)
    segments, rects = [], []
    for t, xn in traces:
        to_y = axis_px(lay.yaxis2.range) if t.yaxis == "y2" else y_px
        x, y = (xn - x_lo) * x_scale, to_y(t.y)
        if t.type == "bar":
            hw = half_bar(t, xn) * x_scale
            rects += [(a - hw, a + hw, 0.0, b) for a, b in zip(x, y)]
            continue
        segments += [(a, b, a, b) for a, b in zip(x, y)]
        segments += list(zip(x[:-1], y[:-1], x[1:], y[1:]))
        err = t.error_y
        if err is not None and err.array is not None:
            mid = np.asarray(t.y, dtype=float)
            up = np.asarray(err.array, dtype=float)
            down = up if err.arrayminus is None else np.asarray(err.arrayminus, float)
            segments += list(zip(x, to_y(mid - down), x, to_y(mid + up)))
    seg = np.array(segments, dtype=float).reshape(-1, 4)
    seg = seg[np.isfinite(seg).all(axis=1)]
    box = np.array(rects, dtype=float).reshape(-1, 4)
    return _Canvas(width, height, x_px, y_px, seg, box[np.isfinite(box).all(axis=1)])


def _clearance(box: _Box, segments: np.ndarray, rects: np.ndarray) -> float:
    """Smallest px distance between `box` and the segments and rects inside its
    horizontal span; infinite when nothing is there."""
    x0, x1, y0, y1 = box
    xa, ya, xb, yb = segments.T
    lo, hi = np.maximum(np.minimum(xa, xb), x0), np.minimum(np.maximum(xa, xb), x1)
    flat = xa == xb
    slope = np.where(flat, 0.0, (yb - ya) / np.where(flat, 1.0, xb - xa))
    at_lo, at_hi = ya + slope * (lo - xa), ya + slope * (hi - xa)
    s_lo = np.where(flat, np.minimum(ya, yb), np.minimum(at_lo, at_hi))
    s_hi = np.where(flat, np.maximum(ya, yb), np.maximum(at_lo, at_hi))
    rx0, rx1, ry0, ry1 = rects.T
    in_span = np.concatenate([lo <= hi, (rx0 <= x1) & (rx1 >= x0)])
    o_lo, o_hi = np.concatenate([s_lo, ry0]), np.concatenate([s_hi, ry1])
    gaps = np.maximum(np.maximum(y0 - o_hi, o_lo - y1), 0.0)[in_span]
    return float(gaps.min()) if gaps.size else np.inf


def _coverage(box: _Box, segments: np.ndarray, rects: np.ndarray) -> float:
    """Px length of the segments and bars drawn inside `box`: each segment clipped to
    it, each bar's height within it."""
    x0, x1, y0, y1 = box
    xa, ya, xb, yb = segments.T
    dx, dy = xb - xa, yb - ya
    # Liang-Barsky: the segment is xa + t * dx, kept where every bound holds.
    t0, t1 = np.zeros_like(xa), np.ones_like(xa)
    inside = np.ones_like(xa, dtype=bool)
    for p, q in ((-dx, xa - x0), (dx, x1 - xa), (-dy, ya - y0), (dy, y1 - ya)):
        inside &= (p != 0) | (q >= 0)
        r = np.divide(q, p, out=np.zeros_like(q), where=p != 0)
        t0 = np.where(p < 0, np.maximum(t0, r), t0)
        t1 = np.where(p > 0, np.minimum(t1, r), t1)
    lines = np.where(inside, np.clip(t1 - t0, 0.0, None), 0.0) * np.hypot(dx, dy)
    rx0, rx1, ry0, ry1 = rects.T
    across = (rx0 < x1) & (rx1 > x0)
    bars = np.clip(np.minimum(ry1, y1) - np.maximum(ry0, y0), 0.0, None)[across]
    return float(lines.sum() + bars.sum())


def _pick(canvas: _Canvas, boxes: Sequence[_Box], placed: Sequence[_Box]) -> int:
    """Index of the candidate box with the most clearance from the drawn data and the
    labels already placed, never overlapping a placed label and preferring boxes that
    fit inside the plot area. When every box touches the data, the one covering the
    least of it wins; remaining ties go to the earlier candidate."""
    rects = np.vstack([canvas.rects, np.array(placed, dtype=float).reshape(-1, 4)])
    best, best_key = 0, None
    for i, box in enumerate(boxes):
        x0, x1, y0, y1 = box
        clear = all(x1 <= a or x0 >= b or y1 <= c or y0 >= d for a, b, c, d in placed)
        fits = x0 >= 0 and y0 >= 0 and x1 <= canvas.width and y1 <= canvas.height
        room = _clearance(box, canvas.segments, rects)
        key = (clear, fits, room, -_coverage(box, canvas.segments, canvas.rects))
        if best_key is None or key > best_key:
            best, best_key = i, key
    return best


def _means(observed: pd.Series, treatment_ds: pd.Timestamp) -> tuple[float, float]:
    """The observed pre- and post-treatment means (NaN for an empty period)."""
    pre = observed.index < treatment_ds
    return float(observed[pre].mean()), float(observed[~pre].mean())


def _mean_callouts(
    fig: go.Figure,
    observed: pd.Series,
    treatment_ds: pd.Timestamp,
    size: float,
    decimals: int,
    w: Mapping[str, str],
) -> list[_Box]:
    """The observed pre- and post-treatment means as dotted lines, each with a stacked
    callout (small grey name over its value, bold in the line's colour) at the left
    or right plot edge, just above or below its line, placed in turn by `_pick`
    (ties prefer left, then above). Returns the placed label boxes."""
    canvas = _canvas(fig)
    placed: list[_Box] = []
    pre, post = _means(observed, treatment_ds)
    for key, color, level in (
        ("pre", _PRE_MEAN_COLOR, pre),
        ("post", _POST_MEAN_COLOR, post),
    ):
        if not np.isfinite(level):
            continue
        fig.add_hline(y=level, line_color=color, line_width=2, line_dash="dot")
        name, value = f"{w[key]} {w['mean']}", pt.num(level, f",.{decimals}f")
        bw = _GLYPH_W_FRAC * size * max(0.75 * len(name), 1.15 * len(value)) + 4
        bh = _LINE_H * (0.75 + 1.15) * size + 4
        y = float(canvas.y_px(level))
        options = [
            (side, above, x0, y + _LABEL_GAP if above else y - _LABEL_GAP - bh)
            for side, x0 in (
                ("left", _LABEL_GAP),
                ("right", canvas.width - _LABEL_GAP - bw),
            )
            for above in (True, False)
        ]
        boxes = [(x0, x0 + bw, y0, y0 + bh) for _, _, x0, y0 in options]
        i = _pick(canvas, boxes, placed)
        side, above = options[i][:2]
        text, value_size = _stacked_callout(name, value, size, _PRE_MEAN_COLOR)
        fig.add_annotation(
            x=0 if side == "left" else 1,
            xref="paper",
            xanchor=side,
            xshift=_LABEL_GAP if side == "left" else -_LABEL_GAP,
            y=level,
            yref="y",
            yanchor="bottom" if above else "top",
            yshift=_LABEL_GAP if above else -_LABEL_GAP,
            align=side,
            showarrow=False,
            bgcolor=_LABEL_BG,
            borderpad=2,
            text=text,
            font={"size": value_size, "color": color},
        )
        placed.append(boxes[i])
    return placed


def plot_observed_v_counterfactual(  # noqa: C901
    observed: pd.DataFrame,
    predicted_counterfactual: pd.DataFrame,
    treatment_ds: pd.Timestamp,
    date_cadence: str,
    method: str,
    date_weights: Optional[pd.Series] = None,
    outcome_label: str = "Outcome",
    date_label: str = "Date",
    treatment_date_label: str | None = None,
    treated_label: str | None = None,
    print_effects: bool = False,
    estimated_effects: pd.DataFrame | None = None,
    estimated_effects_cis: pd.DataFrame | None = None,
    confidence_level: float | None = None,
    rolling_window: int = 1,
    show_figure: bool = True,
    save_figure: bool = False,
    file_path: Optional[str] = None,
    estimates_type: str = "",
    width: int = 1000,
    height: int = 600,
    date_tick: str | int | None = None,
    tickformat: str | None = None,
    universal_font_size: int = 13,
    decimals: int = 2,
    show_pointwise_effects: bool = True,
    title: str | None = None,
    subtitle: str | None = None,
    labels: Mapping[str, str] | None = None,
    n_treated_units: int = 1,
    aggregation_method: str | None = None,
    file_name: str | None = None,
) -> list[go.Figure]:
    """Plot observed and synthetic paths, with an optional gap panel. Passed text is
    drawn as given; `treated_label` defaults to `plot_text.treated_noun` of
    `n_treated_units` and `aggregation_method`, and `treatment_date_label` to
    "Treatment Date" ("Backdated Treatment Date" for backdating). `labels`
    overrides `LABELS` keys for this call; `file_name` names the saved fit figure.

    Returns:
        The observed-vs-counterfactual figure, then the gap figure if drawn.
    """
    import plotly.graph_objects as go

    w = pt.words(labels)
    size = universal_font_size
    treated_label, slug = pt.treated_name(
        treated_label, labels, "classic", n_treated_units, aggregation_method
    )
    if treatment_date_label is None:
        treatment_date_label = w[
            "backdated_treatment_date"
            if estimates_type == "backdating"
            else "treatment_date"
        ]
    if estimated_effects_cis is not None and estimated_effects_cis.empty:
        estimated_effects_cis = None  # A fit without inference stores an empty frame.
    date_tick, tickformat = date_ticks(observed.index, date_tick, tickformat)
    roll = pt.rolling_suffix(rolling_window, date_cadence, w)
    prefix = pt.estimates_prefix(estimates_type, w)
    short, detail = pt.split_method(method)
    effects = (
        estimated_effects if (print_effects and estimated_effects is not None) else None
    )
    if title is not None:
        head, sub_lines = title, [subtitle or ""]
    else:
        effect_head, effect_line = (
            pt.effect_text(
                effects,
                estimated_effects_cis,
                confidence_level,
                decimals,
                date_cadence,
                w,
            )
            if effects is not None
            else (f"{w['observed']} {w['vs']} {w['counterfactual']}", "")
        )
        head = pt.head(prefix, short, effect_head)
        sub_lines = [detail, effect_line]

    # Observed vs Predicted Counterfactual
    obs_line = observed[TREATED_COL].rolling(window=rolling_window).mean()
    cf_line = (
        predicted_counterfactual[TREATED_COL].rolling(window=rolling_window).mean()
    )
    fig = go.Figure(layout={"template": _template()})
    fig.add_trace(
        go.Scatter(
            x=observed.index,
            y=obs_line,
            name=treated_label,
            mode="lines",
            line={"color": _TREATED_COLOR},
        )
    )
    fig.add_trace(
        go.Scatter(
            x=predicted_counterfactual.index,
            y=cf_line,
            mode="lines",
            name=w["counterfactual"],
            line={"color": "#4f94cd"},
        )
    )

    gtitle, extra = _title_text(head, sub_lines, width, size)
    fig.update_layout(
        title={
            "text": gtitle,
            "font": {"size": size},
        },
        xaxis={
            "title": {
                "text": date_label,
                "font": {"size": size},
            },
            "dtick": date_tick,
            "tickangle": -45,
            "tickfont": {"size": size},
            "tickformat": tickformat,
        },
        yaxis={
            "title": {
                "text": f"{outcome_label}{roll}",
                "font": {"size": size},
            },
            "tickfont": {"size": size},
            # The means are of the raw series, which a rolling window can leave
            # outside the plotted lines.
            "range": _padded_range(
                obs_line, cf_line, _means(observed[TREATED_COL], treatment_ds)
            ),
        },
        legend={
            "yanchor": "bottom",
            "y": 1,
            "xanchor": "right",
            "orientation": "h",
            "x": 0.99,
            "title": "",
            "font": {"size": size},
        },
        width=width,
        height=height,
        hovermode="x unified",
        margin={"t": 125 + extra * _TITLE_LINE_PX},
    )

    if date_weights is not None:
        fig.add_trace(
            go.Bar(
                x=date_weights.index,
                y=date_weights,
                name=w["time_weights"],
                opacity=0.5,
                marker_color="#3B0B59",
                yaxis="y2",
            )
        )
        fig.update_layout(
            yaxis2={
                "title": {
                    "text": w["time_weights"],
                    "font": {"size": size},
                },
                "tickfont": {"size": size},
                "overlaying": "y",
                "side": "right",
                "range": [0, 1],
            }
        )

    placed = _mean_callouts(fig, observed[TREATED_COL], treatment_ds, size, decimals, w)
    _add_treatment_vline(fig, treatment_ds, treatment_date_label, size, placed)

    if show_figure:
        fig.show()
    if save_figure:
        fname = file_name or f"{slug}_{estimates_type}_{today()}.png"
        save_plot_as_png(fig, fname, file_path)

    figures = [fig]
    if not show_pointwise_effects:
        return figures

    # Pointwise Effects
    fig = go.Figure(layout={"template": _template()})
    y = (
        (observed[TREATED_COL] - predicted_counterfactual[TREATED_COL])
        .rolling(window=rolling_window)
        .mean()
    )
    # A zero gap still needs a non-empty range to place the labels against.
    max_y = float(y.abs().max()) or 1.0
    fig.add_trace(
        go.Scatter(
            x=observed.index,
            y=y,
            name=w["gap"],
            mode="lines",
            line={"color": "#4f94cd"},
        )
    )
    head2 = head if title is not None else pt.head(prefix, short, w["gap"])
    gtitle, extra = _title_text(head2, sub_lines, width, size)

    fig.update_layout(
        title={
            "text": gtitle,
            "font": {"size": size},
        },
        xaxis={
            "title": {
                "text": date_label,
                "font": {"size": size},
            },
            "dtick": date_tick,
            "tickangle": -45,
            "tickfont": {"size": size},
            "tickformat": tickformat,
        },
        yaxis={
            "title": {
                "text": f"{w['gap_axis']} {w['in']} {outcome_label}{roll}",
                "font": {"size": size},
            },
            "tickfont": {"size": size},
            "range": [-max_y, max_y],
            "rangemode": "tozero",
        },
        legend={
            "yanchor": "bottom",
            "y": 1,
            "xanchor": "right",
            "orientation": "h",
            "x": 0.99,
            "title": "",
            "font": {"size": size},
        },
        width=width,
        height=height,
        hovermode="x unified",
        margin={"t": 125 + extra * _TITLE_LINE_PX},
    )

    _add_treatment_vline(fig, treatment_ds, treatment_date_label, size)
    fig.add_hline(
        y=0,
        line_color="gray",
        line_dash="dot",
        line_width=2,
    )

    fig.update_traces(showlegend=True)
    if show_figure:
        fig.show()
    if save_figure:
        fname = f"{slug}_{estimates_type}_pointwise_{today()}.png"
        save_plot_as_png(fig, fname, file_path)
    figures.append(fig)
    return figures


def plot_placebo_pointwise_effects(
    observed_placebo: pd.DataFrame,
    predicted_placebo: pd.DataFrame,
    treatment_ds: pd.Timestamp,
    date_cadence: str,
    method: str,
    outcome_label: str = "Outcome",
    date_label: str = "Date",
    treatment_date_label: str | None = None,
    treated_label: str | None = None,
    rolling_window: int = 1,
    show_figure: bool = True,
    save_figure: bool = False,
    file_path: Optional[str] = None,
    width: int = 1000,
    height: int = 650,
    date_tick: str | int | None = None,
    tickformat: str | None = None,
    universal_font_size: int = 13,
    showlegend: bool = False,
    labels: Mapping[str, str] | None = None,
    n_treated_units: int = 1,
    aggregation_method: str | None = None,
    decimals: int = 2,
) -> list[go.Figure]:
    """Each donor's gap with that donor treated in turn. `decimals` sets the GeoLift
    look's hover precision and is unused here."""
    import plotly.graph_objects as go

    w = pt.words(labels)
    size = universal_font_size
    _, slug = pt.treated_name(
        treated_label, labels, "classic", n_treated_units, aggregation_method
    )
    if treatment_date_label is None:
        treatment_date_label = w["treatment_date"]
    obs_minus_pred = observed_placebo - predicted_placebo
    date_tick, tickformat = date_ticks(obs_minus_pred.index, date_tick, tickformat)
    obs_minus_pred.columns = obs_minus_pred.columns.str.replace("x_", "", regex=True)
    obs_minus_pred = obs_minus_pred.sort_index(axis=1)

    roll = pt.rolling_suffix(rolling_window, date_cadence, w)
    rolled = obs_minus_pred.rolling(window=rolling_window).mean()
    fig = go.Figure(layout={"template": _template()})
    for col in rolled.columns:
        fig.add_trace(
            go.Scatter(
                x=rolled.index,
                y=rolled[col],
                mode="lines",
                name=col,
                line={"width": 2},
                marker={"size": 1},
            )
        )

    short, detail = pt.split_method(method)
    gtitle, extra = _title_text(
        pt.placebo_title(short, w, None), [pt.placebo_subtitle(detail, w)], width, size
    )

    fig.update_layout(
        title={
            "text": gtitle,
            "font": {"size": size},
        },
        xaxis={
            "title": {
                "text": date_label,
                "font": {"size": size},
            },
            "dtick": date_tick,
            "tickangle": -45,
            "tickfont": {"size": size},
            "tickformat": tickformat,
        },
        yaxis={
            "title": {
                "text": f"{w['gap_axis']} {w['in']} {outcome_label}{roll}",
                "font": {"size": size},
            },
            "tickfont": {"size": size},
            "range": _padded_range(rolled, include_zero=True),
        },
        legend={
            "orientation": "h",
            "font": {"size": size - 1},
            "yanchor": "top",
            "y": -0.15,
        },
        legend_font_size=size - 1,
        showlegend=showlegend,
        width=width,
        height=height,
        margin={"t": 100 + extra * _TITLE_LINE_PX},
    )
    fig = _add_treatment_vline(fig, treatment_ds, treatment_date_label, size)
    if show_figure:
        fig.show()
    if save_figure:
        save_plot_as_png(fig, f"{slug}_placebo_{today()}.png", file_path)
    return [fig]


def plot_placebo_estimated_effects(
    estimated_effects: pd.DataFrame,
    weights: pd.Series,
    effects_name: str,
    method: str,
    treated_label: str | None = None,
    show_figure: bool = True,
    save_figure: bool = False,
    file_path: Optional[str] = None,
    decimals: int = 4,
    width: int = 1000,
    height: int = 650,
    universal_font_size: int = 13,
    labels: Mapping[str, str] | None = None,
    n_treated_units: int = 1,
    aggregation_method: str | None = None,
) -> list[go.Figure]:
    import plotly.graph_objects as go

    w = pt.words(labels)
    size = universal_font_size
    _, slug = pt.treated_name(
        treated_label, labels, "classic", n_treated_units, aggregation_method
    )
    sorted_weights = weights
    sorted_weights = sorted_weights[~sorted_weights.index.str.contains(INTERCEPT)]
    sorted_weights.index = sorted_weights.index.str.replace("x_", "", regex=True)
    sorted_weights = sorted_weights.sort_values(key=abs, ascending=False)

    effects = estimated_effects
    effects.columns = effects.columns.str.replace("x_", "", regex=True)
    effects = effects[sorted_weights.keys()]
    effects = effects.loc[effects_name]

    effects.index = effects.index.astype(str)

    effects_mean = effects.mean()
    effects_sd = effects.std()
    outliers = ~effects.between(
        effects_mean - 2 * effects_sd,
        effects_mean + 2 * effects_sd,
        inclusive="neither",
    )
    outliers_names = outliers[outliers].index.tolist()

    y_order = effects.index.tolist()  # freeze desired order (top→bottom)

    fig = go.Figure(layout={"template": _template()})
    fig.add_trace(
        go.Scatter(
            y=effects.index,
            x=effects.values,
            mode="markers",
            marker={"size": size / 2, "color": "blue"},
        )
    )
    # Lock y as categorical and freeze category order
    fig.update_yaxes(
        type="category",
        categoryorder="array",
        categoryarray=y_order,
    )

    fig.add_vline(
        x=effects_mean + 2 * effects_sd, line_color="red", line_width=2, line_dash="dot"
    )
    fig.add_vline(
        x=effects_mean - 2 * effects_sd, line_color="red", line_width=2, line_dash="dot"
    )

    fig.add_vline(x=effects_mean, line_color="#0000CD", line_width=2, line_dash="dot")
    fig.add_annotation(
        x=effects_mean,
        y=0.05,
        yref="paper",
        ax=75,
        arrowhead=1,
        arrowwidth=2,
        arrowcolor="#0000CD",
        text=w["mean"],
        font={"color": "#0000CD", "size": size},
    )

    fig.add_hline(
        y=len(sorted_weights[sorted_weights > 10**-decimals]) - 0.5,
        line_color="#008B00",
        line_dash="dot",
        line_width=2,
    )
    fig.add_annotation(
        x=effects_mean + 1.8 * effects_sd,
        y=len(sorted_weights[sorted_weights > 10**-decimals]) - 0.5,
        ax=-125,
        ay=25,
        arrowhead=1,
        arrowwidth=2,
        arrowcolor="#008B00",
        text=f"{w['weight']} {pt.weight_floor(decimals)} {w['above']}",
        font={"color": "#008B00", "size": size},
    )

    fig.add_hline(
        y=len(sorted_weights[sorted_weights > 0]) - 0.5,
        line_color="#CD8500",
        line_dash="dot",
        line_width=2,
    )
    fig.add_annotation(
        x=effects_mean - 1.8 * effects_sd,
        y=len(sorted_weights[sorted_weights > 0]) - 0.5,
        ax=125,
        ay=50,
        arrowhead=1,
        arrowwidth=2,
        arrowcolor="#CD8500",
        text=f"{w['nonzero_weight']} {w['above']}",
        font={"color": "#CD8500", "size": size},
    )

    for i, outlier_i in enumerate(outliers_names):
        fig.add_annotation(
            x=effects[outlier_i],
            y=y_order.index(outlier_i),
            yref="y",
            text=outliers_names[i],
            font={"color": "darkred", "size": size},
            ax=-50 if effects[outlier_i] > 0 else 50,
        )

    short, detail = pt.split_method(method)
    n_weighted = int((sorted_weights.abs() >= 10.0**-decimals).sum())
    gtitle, extra = _title_text(
        pt.placebo_effects_title(short, effects_name, w),
        [
            pt.placebo_effects_subtitle(
                n_weighted, len(sorted_weights), len(outliers_names), decimals, w
            ),
            detail,
        ],
        width,
        size,
    )
    fig.update_layout(
        title={
            "text": gtitle,
            "font": {"size": size},
        },
        xaxis={
            "title": {
                "text": f"{w['placebo']} {pt.effects_name_text(effects_name, w, False)}",
                "font": {"size": size},
            },
            "tickfont": {"size": size},
            "range": [-np.max(1.01 * abs(effects)), np.max(1.01 * abs(effects))],
            "rangemode": "tozero",
        },
        yaxis={
            "title": {"font": {"size": size}},
            "tickfont": {"size": size - 2},
            "type": "category",
            "showticklabels": False,
            "autorange": "reversed",
        },
        width=width,
        height=height,
        margin={"t": 100 + extra * _TITLE_LINE_PX},
    )
    if show_figure:
        fig.show()
    if save_figure:
        fname = (f"{slug}_placebo_outliers_{effects_name}s_{today()}.png").lower()
        save_plot_as_png(fig, fname, file_path)
    return [fig]


def _add_treatment_vline(
    fig: go.Figure,
    treatment_ds: pd.Timestamp | float,
    treatment_date_label: str,
    universal_font_size: int,
    placed: Sequence[_Box] = (),
) -> go.Figure:
    """The treatment-date line and its label, at the top or bottom of the line on
    either side, placed by `_pick` against the drawn data and the `placed` labels;
    ties prefer the line's left side (a right-anchored label), then the top. Call
    once the traces and y-axis range are set."""
    fig.add_vline(
        x=treatment_ds,
        line_color=_TREATMENT_COLOR,
        line_dash="dot",
        line_width=2,
    )
    canvas = _canvas(fig)
    size = universal_font_size
    bw = _GLYPH_W_FRAC * size * len(treatment_date_label) + 4
    bh = _LINE_H * size + 4
    x = float(canvas.x_px(treatment_ds)[0])
    options = [
        (side, top, x0, canvas.height - _LABEL_GAP - bh if top else _LABEL_GAP)
        for side, x0 in (("right", x - _LABEL_GAP - bw), ("left", x + _LABEL_GAP))
        for top in (True, False)
    ]
    boxes = [(x0, x0 + bw, y0, y0 + bh) for _, _, x0, y0 in options]
    anchor, top = options[_pick(canvas, boxes, placed)][:2]
    fig.add_annotation(
        x=treatment_ds,
        xanchor=anchor,
        xshift=-_LABEL_GAP if anchor == "right" else _LABEL_GAP,
        y=1 if top else 0,
        yref="paper",
        yanchor="top" if top else "bottom",
        yshift=-_LABEL_GAP if top else _LABEL_GAP,
        showarrow=False,
        bgcolor=_LABEL_BG,
        borderpad=2,
        text=treatment_date_label,
        font={"color": _TREATMENT_COLOR, "size": size},
    )
    return fig


def plot_event_study_results(
    effects: pd.DataFrame,
    treatment_ds: pd.Timestamp | float,
    method: str,
    confidence_level: float | None = None,
    outcome_label: str = "Outcome",
    date_label: str = "Date",
    date_var: Optional[str] = None,
    treatment_date_label: str | None = None,
    treated_label: str | None = None,
    show_figure: bool = True,
    save_figure: bool = False,
    file_path: Optional[str] = None,
    width: int = 1000,
    height: int = 650,
    date_tick: str | int | None = None,
    tickformat: str | None = None,
    universal_font_size: int = 13,
    decimals: int = 2,
    title: str | None = None,
    subtitle: str | None = None,
    yaxis_label: str | None = None,
    file_name: str | None = None,
    labels: Mapping[str, str] | None = None,
    n_treated_units: int = 1,
    aggregation_method: str | None = None,
) -> list[go.Figure]:
    """Event-study effects and their intervals by period. `treated_label` names
    only the saved file."""
    import plotly.graph_objects as go

    w = pt.words(labels)
    size = universal_font_size
    _, slug = pt.treated_name(
        treated_label,
        labels,
        "classic",
        n_treated_units,
        aggregation_method,
        several="treated_units",
    )
    if treatment_date_label is None:
        treatment_date_label = w["treatment_date"]
    xdata = effects.index if date_var is None else effects[date_var]
    date_tick, tickformat = date_ticks(xdata, date_tick, tickformat)
    support = (
        effects[COL_NOBS]
        if COL_NOBS in effects
        else pd.Series([None] * len(effects), index=effects.index)
    )

    fig = go.Figure(layout={"template": _template()})
    fig.add_trace(
        go.Scatter(
            x=xdata,
            y=effects[COL_POINT_EST],
            error_y={
                "type": "data",
                "symmetric": False,
                "array": effects[COL_UPPER] - effects[COL_POINT_EST],
                "arrayminus": effects[COL_POINT_EST] - effects[COL_LOWER],
            },
            hoverinfo="text",
            hovertext=[
                pt.event_hover(y, lo, hi, n, decimals, w)
                for y, lo, hi, n in zip(
                    effects[COL_POINT_EST],
                    effects[COL_LOWER],
                    effects[COL_UPPER],
                    support,
                )
            ],
            mode="lines+markers",
        )
    )

    has_ci = bool(effects[COL_UPPER].notna().any())
    short, detail = pt.split_method(method)
    if title is None:
        gtitle, extra = _title_text(
            f"{short} {w['event_study']}".strip(),
            [pt.event_subtitle(detail, has_ci, w)],
            width,
            size,
        )
    else:
        gtitle, extra = _title_text(title, [subtitle or ""], width, size)

    padding = (xdata.max() - xdata.min()) * 0.01
    confidence_level = None if pd.isna(effects[COL_UPPER].iloc[0]) else confidence_level
    fig.update_layout(
        title={
            "text": gtitle,
            "font": {"size": size},
        },
        xaxis={
            "title": {
                "text": date_label,
                "font": {"size": size},
            },
            "dtick": date_tick,
            "tickangle": -45,
            "tickfont": {"size": size},
            "tickformat": tickformat,
            "range": [
                xdata.min() - padding,
                xdata.max() + padding,
            ],
        },
        yaxis={
            "title": {
                "text": yaxis_label
                or pt.event_y_title(outcome_label, confidence_level, w),
                "font": {"size": size},
            },
            "tickfont": {"size": size},
            "range": _padded_range(
                effects[COL_POINT_EST],
                effects[COL_LOWER],
                effects[COL_UPPER],
                include_zero=True,
            ),
        },
        legend={
            "orientation": "h",
            "font": {"size": size - 1},
            "yanchor": "top",
            "y": -0.15,
        },
        legend_font_size=size - 1,
        width=width,
        height=height,
        hovermode="x unified",
        margin={"t": 100 + extra * _TITLE_LINE_PX},
    )

    fig = _add_treatment_vline(
        fig,
        treatment_ds,
        treatment_date_label,
        size,
    )
    fig.add_hline(
        y=0,
        line_color="gray",
        line_dash="dot",
        line_width=2,
    )

    fig.update_traces(
        marker={"size": size},
        error_y={"width": 0},
    )

    if show_figure:
        fig.show()
    if save_figure:
        fname = file_name or f"{slug}_placebo_{today()}.png"
        save_plot_as_png(fig, fname, file_path)
    return [fig]


def plot_raw_trends_of_weighted_units(
    dweights: pd.DataFrame,
    df_donor: pd.DataFrame,
    dobserved: pd.DataFrame,
    normalization_parameters: pd.DataFrame,
    top_n_units: int,
    include_intercept: bool,
    outcome_var: str,
    date_var: str,
    unit_id_var: str,
    outcome_label: Optional[str],
    date_label: Optional[str],
    treatment_ds: pd.Timestamp,
    treatment_date_label: str | None = None,
    treated_label: str | None = None,
    n_treated_units: int = 1,
    method: Optional[str] = None,
    show_figure: bool = True,
    save_figure: bool = False,
    file_path: Optional[str] = None,
    width: int = 1000,
    height: int = 450,
    date_tick: str | int | None = None,
    tickformat: str | None = None,
    universal_font_size: int = 13,
    decimals: int = 3,
    labels: Mapping[str, str] | None = None,
    aggregation_method: str | None = None,
) -> list[go.Figure]:
    """Plot raw trends of the top-weighted donor units against the treated series.

    `treated_label` names the treated series; it defaults to
    `plot_text.treated_noun` of `n_treated_units` and `aggregation_method`.

    Returns:
        A one-element list holding the figure.
    """
    import plotly.express as px

    w = pt.words(labels)
    size = universal_font_size
    if outcome_label is None:
        outcome_label = pt.column_label(outcome_var)
    if date_label is None:
        date_label = pt.column_label(date_var)
    treated_label, slug = pt.treated_name(
        treated_label, labels, "classic", n_treated_units, aggregation_method
    )
    if treatment_date_label is None:
        treatment_date_label = w["treatment_date"]
    date_tick, tickformat = date_ticks(df_donor[date_var], date_tick, tickformat)
    dtop = (
        dweights[(dweights[COL_UNIT] != INTERCEPT) & (dweights[COL_WEIGHT] > 1e-4)]
        .sort_values(COL_WEIGHT, ascending=False)
        .head(top_n_units)
    )
    dg = pd.merge(
        df_donor[[date_var, unit_id_var, outcome_var]],
        dtop,
        left_on=unit_id_var,
        right_on=COL_UNIT,
    )
    dg[COL_LABEL] = [
        f"{u} ({w['weight']} {wt:.{decimals}f})"
        for u, wt in zip(dg[unit_id_var], dg[COL_WEIGHT])
    ]
    dg = dg.sort_values([COL_WEIGHT, date_var], ascending=False).reset_index(drop=True)

    dobserved.columns = [outcome_var]
    dobserved.insert(0, date_var, dobserved.index)
    dobserved = dobserved.reset_index(drop=True)
    dobserved[COL_LABEL] = treated_label

    dg = pd.concat([dobserved, dg], ignore_index=True)

    ### add in intercept
    if include_intercept and (INTERCEPT in dweights[COL_UNIT].values):
        dint = pd.DataFrame({date_var: dg[date_var].unique()})
        dint[COL_LABEL] = INTERCEPT

        if TREATED_COL in normalization_parameters.columns:
            mean_y = normalization_parameters[TREATED_COL].loc[NORM_MEAN]
            sd_y = normalization_parameters[TREATED_COL].loc[NORM_STD]
        else:
            y_cols = [c for c in normalization_parameters.columns if c.startswith("y_")]
            mean_y = (
                normalization_parameters[y_cols].loc[[NORM_MEAN]].mean(axis=1).iloc[0]
            )
            sd_y = normalization_parameters[y_cols].loc[[NORM_STD]].mean(axis=1).iloc[0]
        dint[outcome_var] = (
            mean_y
            + sd_y * dweights[dweights[COL_UNIT] == INTERCEPT][COL_WEIGHT].iloc[0]
        )
        dg = pd.concat([dg, dint], ignore_index=True)

    dg[COL_LINE_TYPE] = dg[COL_LABEL].apply(
        lambda x: "dash" if x == INTERCEPT else "solid"
    )
    # plotly reads a datetime Series through the deprecated `.dt.to_pydatetime`.
    if pd.api.types.is_datetime64_any_dtype(dg[date_var]):
        dg[date_var] = dg[date_var].astype(object)

    fig = px.line(
        dg,
        template=_template(),
        x=date_var,
        y=outcome_var,
        color=COL_LABEL,
        line_dash=COL_LINE_TYPE,
        color_discrete_map={
            treated_label: "black",
            INTERCEPT: "gray",
        },
        line_dash_map={
            "solid": "solid",
            "dashed": "dashed",
        },
    )

    fig.add_hline(
        y=0,
        line_color="gray",
        line_dash="dot",
        line_width=2,
    )

    # remove solid and dash in labels
    for trace in fig.data:
        trace.name = re.sub(", solid$", "", trace.name)
        trace.name = re.sub(", dash$", "", trace.name)

    fig.add_hline(y=0, line_color="gray")
    # This plot uses a right-side vertical legend, which narrows the title area;
    # wrap the title against that reduced width, not the full figure width.
    legend_font_size = size - 1
    title_width = max(width - _right_legend_width(fig, legend_font_size), 1)
    short, detail = pt.split_method(method)
    gtitle, extra = _title_text(
        pt.donor_trends_title(short, len(dtop), w), [detail], title_width, size
    )

    fig.update_layout(
        title={
            "text": gtitle,
            "font": {"size": size},
        },
        xaxis={
            "title": {
                "text": date_label,
                "font": {"size": size},
            },
            "dtick": date_tick,
            "tickangle": -45,
            "tickfont": {"size": size},
            "tickformat": tickformat,
        },
        yaxis={
            "title": {
                "text": outcome_label,
                "font": {"size": size},
            },
            "tickfont": {"size": size},
            "range": _padded_range(dg[outcome_var], include_zero=True),
        },
        legend={
            "title": "",
            "font": {"size": legend_font_size},
        },
        width=width,
        height=height,
        hovermode="x unified",
        margin={"t": 60 + extra * _TITLE_LINE_PX},
    )
    _add_treatment_vline(fig, treatment_ds, treatment_date_label, size)
    if show_figure:
        fig.show()
    if save_figure:
        fname = f"{slug}_raw_trends_{today()}.png"
        save_plot_as_png(fig, fname, file_path)
    return [fig]


def _power_layout(
    fig: go.Figure,
    head: str,
    sub_lines: list[str],
    size: int,
    width: int,
    height: int,
    x_title: str,
    y_title: str,
) -> None:
    """Title, axes, legend and size as on the other classic plots; every subtitle
    line past the second adds a title line of top margin."""
    gtitle, extra = _title_text(head, sub_lines, width, size)
    extra += max(len([s for s in sub_lines if s]) - 2, 0)
    fig.update_layout(
        title={"text": gtitle, "font": {"size": size}},
        xaxis={
            "title": {"text": x_title, "font": {"size": size}},
            "tickfont": {"size": size},
        },
        yaxis={
            "title": {"text": y_title, "font": {"size": size}},
            "tickfont": {"size": size},
        },
        legend={
            "orientation": "h",
            "font": {"size": size - 1},
            "yanchor": "top",
            "y": -0.15,
        },
        legend_font_size=size - 1,
        width=width,
        height=height,
        margin={"t": 100 + extra * _TITLE_LINE_PX},
    )


def _empty_power_figure(
    head: str, sub_lines: list[str], text: str, size: int, width: int, height: int
) -> go.Figure:
    import plotly.graph_objects as go

    ppd.warn_empty()
    fig = go.Figure(layout={"template": _template()})
    fig.add_annotation(
        x=0.5,
        y=0.5,
        xref="paper",
        yref="paper",
        showarrow=False,
        text=text,
        font={"color": _TREATMENT_COLOR, "size": size},
    )
    _power_layout(fig, head, sub_lines, size, width, height, "", "")
    fig.update_xaxes(visible=False)
    fig.update_yaxes(visible=False)
    return fig


def _colorway() -> tuple[str, ...]:
    return tuple(_template().layout.colorway)


def plot_power_curve(
    detectability: Detectability | Mapping[str, Detectability],
    effect_sizes: Sequence[float] | None = None,
    effect_scale: Literal["relative", "average"] = "relative",
    method: str | None = None,
    show_figure: bool = True,
    save_figure: bool = False,
    file_path: Optional[str] = None,
    width: int = 1000,
    height: int = 600,
    universal_font_size: int = 13,
    decimals: int = 1,
    title: str | None = None,
    subtitle: str | None = None,
    labels: Mapping[str, str] | None = None,
) -> list[go.Figure]:
    """Power by true effect size from `Detectability.power`, with each design's MDE
    marked (an "unreachable" design draws no marker and names its peak in the
    legend) and a dotted line at each `target_power`. A design with intervals shades
    its power interval as a band and, when it is the only curve, draws the MDE
    interval as a whisker through the MDE dot. The arguments, words and data
    are those of `plots_geolift.plot_power_curve`; only the look differs.

    Returns:
        The figure, in a list.
    """
    import plotly.graph_objects as go

    data = ppd.power_curve(
        detectability,
        effect_sizes,
        effect_scale,
        method,
        decimals,
        title,
        subtitle,
        labels,
    )
    size = universal_font_size
    if not data.curves:
        fig = _empty_power_figure(
            data.head, data.sub_lines, data.empty_text, size, width, height
        )
    else:
        colorway = (
            _colorway() if isinstance(detectability, Mapping) else (_TREATED_COLOR,)
        )
        colors = {
            label: colorway[i % len(colorway)] for i, label in enumerate(data.labels)
        }
        fig = go.Figure(layout={"template": _template()})
        for target, text in data.targets:
            ppd.draw_target(
                fig, data, target, text, {"color": "gray", "dash": "dot", "width": 2}
            )
            fig.add_annotation(
                x=1,
                xref="paper",
                xanchor="right",
                y=target,
                yanchor="bottom",
                showarrow=False,
                bgcolor=_LABEL_BG,
                text=text,
                font={"color": _TREATMENT_COLOR, "size": size},
            )
        for curve in data.curves:
            color = colors[curve.label]
            name = f"<b>{curve.label}</b> " if curve.label else ""
            ppd.draw_band(fig, curve, color)
            fig.add_trace(
                go.Scatter(
                    x=curve.effects,
                    y=curve.powers,
                    mode="lines",
                    name=curve.legend,
                    legendgroup=curve.label,
                    line={"color": color, "width": 2},
                    hovertemplate=f"{name}%{{y:.0%}}<extra></extra>",
                    # Plotly hides a lone trace's legend, which holds the MDE text.
                    showlegend=True,
                )
            )
            if curve.mde is not None:
                fig.add_trace(
                    go.Scatter(
                        x=[curve.mde, curve.mde],
                        y=[0, curve.mde_power],
                        mode="lines+markers",
                        legendgroup=curve.label,
                        showlegend=False,
                        error_x=(
                            ppd.mde_whisker(curve, color, 2)
                            if len(data.curves) == 1
                            else None
                        ),
                        line={"color": color, "width": 2, "dash": "dot"},
                        marker={"size": [0, size], "color": color},
                        hovertemplate=(
                            f"{name}{curve.mde_text}<br>{curve.detail}<extra></extra>"
                        ),
                    )
                )
        _power_layout(
            fig,
            data.head,
            data.sub_lines,
            size,
            width,
            height,
            data.x_title,
            data.y_title,
        )
        fig.update_xaxes(tickformat=data.x_tickformat, hoverformat=data.fmt)
        fig.update_yaxes(tickformat=".0%", range=[0, 1.02])
    if show_figure:
        fig.show()
    if save_figure:
        save_plot_as_png(fig, f"power_curve_{today()}.png", file_path)
    return [fig]


def plot_mde_by_test_length(
    mdes: pd.DataFrame | Mapping[str, pd.DataFrame],
    method: str | None = None,
    show_figure: bool = True,
    save_figure: bool = False,
    file_path: Optional[str] = None,
    width: int = 1000,
    height: int = 500,
    universal_font_size: int = 13,
    decimals: int = 1,
    title: str | None = None,
    subtitle: str | None = None,
    labels: Mapping[str, str] | None = None,
) -> list[go.Figure]:
    """The relative MDE by test length from `DesignResult.mde_by_test_periods`, signed
    like the power curve; a design with intervals draws each length's MDE interval
    as a whisker. The arguments, words and data are those of
    `plots_geolift.plot_mde_by_test_length`; only the look differs.

    Returns:
        The figure, in a list.
    """
    import plotly.graph_objects as go

    data = ppd.mde_by_length(mdes, method, decimals, title, subtitle, labels)
    size = universal_font_size
    if data.empty:
        fig = _empty_power_figure(
            data.head, data.sub_lines, data.empty_text, size, width, height
        )
    else:
        colorway = _colorway() if isinstance(mdes, Mapping) else (_TREATED_COLOR,)
        keys = list(dict.fromkeys(line.color_key for line in data.lines))
        fig = go.Figure(layout={"template": _template()})
        for line in data.lines:
            name = f"<b>{line.label}</b> · " if line.label else ""
            color = colorway[keys.index(line.color_key) % len(colorway)]
            fig.add_trace(
                go.Scatter(
                    x=line.lengths,
                    y=line.mdes,
                    error_y=ppd.length_whiskers(line, color, 2),
                    customdata=line.hover,
                    name=line.label,
                    showlegend=bool(line.label),
                    mode="lines+markers",
                    connectgaps=False,
                    line={"color": color, "width": 2},
                    marker={"size": size / 2 + 2, "color": color},
                    hovertemplate=(
                        f"{name}%{{x}} {data.periods}: %{{y:{data.fmt}}}"
                        "<br>%{customdata}<extra></extra>"
                    ),
                )
            )
        _power_layout(
            fig,
            data.head,
            data.sub_lines,
            size,
            width,
            height,
            data.x_title,
            data.y_title,
        )
        fig.update_xaxes(tickmode="array", tickvals=data.lengths, range=data.x_range)
        fig.update_yaxes(tickformat=data.y_tickformat, rangemode="tozero")
    if show_figure:
        fig.show()
    if save_figure:
        save_plot_as_png(fig, f"mde_by_test_length_{today()}.png", file_path)
    return [fig]
