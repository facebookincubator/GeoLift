# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Plots for SCMTools fits in the GeoLift style, drawn when a model's `plot()` gets
`style="geolift"`; `utils/plots.py` draws the default "classic" style.

The public `plot_*` functions take the same arguments as their `utils/plots.py`
counterparts; the power plots (`plot_power_curve`, `plot_mde_by_test_length`) draw
`design.design_study` results from `utils/power_plot_data.py`, shared with the
classic style. Appearance is set once per
process: `use_theme()` picks a preset (GeoLift or neutral, light or dark) and
`set_labels()` renames any of the wording, all of which is in `LABELS`. Labels the
caller passes are drawn exactly as given. Each figure carries its own template, so
nothing touches plotly's global default.
"""

from __future__ import annotations

import os
import re
from collections.abc import Mapping, Sequence
from dataclasses import dataclass, replace
from functools import lru_cache
from typing import Any, Literal, TYPE_CHECKING

import numpy as np
import pandas as pd

from . import plot_text as pt, power_plot_data as ppd
from .constants import (
    AVERAGE_EFFECT,
    COL_LOWER,
    COL_NOBS,
    COL_POINT_EST,
    COL_UNIT,
    COL_UPPER,
    COL_WEIGHT,
    DONOR_COL_PREFIX,
    INTERCEPT,
    NORM_MEAN,
    NORM_STD,
    RELATIVE_EFFECT,
    TREATED_COL,
)
from .main import get_default_file_path, today, vprint, warn_caller
from .plots import _stacked_callout, date_ticks

if TYPE_CHECKING:
    import plotly.graph_objects as go

    from ..design.design import Detectability


# ---------------------------------------------------------------------------- theme


@dataclass(frozen=True)
class Theme:
    bg: str
    bg_soft: str
    fg: str
    fg_soft: str
    muted: str
    axis: str
    grid: str
    treated: str
    synth: str
    donor: str
    neg: str
    post: str
    gap: str
    series: tuple[str, ...]
    # The GeoLift docs site's font stack; it loads no webfont, so charts render in
    # the reader's UI font like the page around them.
    font: str = '"Inter", system-ui, -apple-system, "Segoe UI", Roboto, Helvetica, Arial, sans-serif'
    counterfactual_dash: str = "dot"
    # Plot-area fill of the lower panel in vertically stacked figures.
    lower_panel: str = "#E8EAED"


# Model colours from the GeoLift site tokens, stepped so every pair separates under
# protan/deutan/tritan simulation (all-pairs OKLab dE >= 10) and clears 3:1 contrast.
_GLX_LIGHT = (
    "#0064e0",
    "#6b2a99",
    "#b5441a",
    "#a88800",
    "#1a8f4a",
    "#0143b5",
    "#c24a8a",
    "#5b5b73",
)
_GLX_DARK = (
    "#3987e5",
    "#c9a0f5",
    "#e8703a",
    "#f0c419",
    "#3fbf73",
    "#9cc4ff",
    "#f08ac0",
    "#b9b9cc",
)
_NEUTRAL_LIGHT = (
    "#2a78d6",
    "#eb6834",
    "#1baf7a",
    "#eda100",
    "#e87ba4",
    "#008300",
    "#6250d6",
    "#e34948",
)
_NEUTRAL_DARK = (
    "#3987e5",
    "#d95926",
    "#199e70",
    "#c98500",
    "#d55181",
    "#008300",
    "#9085e9",
    "#e66767",
)

THEMES: dict[tuple[str, bool], Theme] = {
    ("geolift", False): Theme(
        bg="#ffffff",
        bg_soft="#f7f7fb",
        fg="#16162a",
        fg_soft="#4a4a63",
        muted="#75758c",
        axis="#c4c6d2",
        grid="#ececf3",
        treated="#0064e0",
        synth="#833ab4",
        donor="#b9bccb",
        neg="#d95926",
        post="rgba(0, 100, 224, 0.05)",
        gap="rgba(0, 100, 224, 0.20)",
        series=_GLX_LIGHT,
    ),
    ("geolift", True): Theme(
        bg="#0f0f1a",
        bg_soft="#161626",
        fg="#ececf5",
        fg_soft="#b9b9cc",
        muted="#8a8aa3",
        axis="#44455a",
        grid="#1f1f31",
        treated="#4d94ff",
        synth="#b98af0",
        donor="#4a4c63",
        neg="#f08a5d",
        post="rgba(77, 148, 255, 0.06)",
        gap="rgba(77, 148, 255, 0.26)",
        series=_GLX_DARK,
        lower_panel="#181826",
    ),
    ("neutral", False): Theme(
        bg="#fcfcfb",
        bg_soft="#f0efec",
        fg="#0b0b0b",
        fg_soft="#52514e",
        muted="#898781",
        axis="#c3c2b7",
        grid="#e1e0d9",
        treated="#0b0b0b",
        synth="#2a78d6",
        donor="#c3c2b7",
        neg="#e34948",
        post="rgba(42, 120, 214, 0.06)",
        gap="rgba(42, 120, 214, 0.18)",
        series=_NEUTRAL_LIGHT,
    ),
    ("neutral", True): Theme(
        bg="#1a1a19",
        bg_soft="#383835",
        fg="#f0efec",
        fg_soft="#c3c2b7",
        muted="#898781",
        axis="#383835",
        grid="#2c2c2a",
        treated="#f0efec",
        synth="#3987e5",
        donor="#52514e",
        neg="#e66767",
        post="rgba(57, 135, 229, 0.08)",
        gap="rgba(57, 135, 229, 0.24)",
        series=_NEUTRAL_DARK,
        lower_panel="#232322",
    ),
}

# The wording lives in `plot_text`, shared with the classic style; these names stay
# importable from here.
DEFAULT_LABELS = pt.DEFAULT_LABELS
LABELS = pt.LABELS
set_labels = pt.set_labels
_STATE: dict[str, Theme] = {"theme": THEMES[("geolift", False)]}


def use_theme(
    theme: str | Theme = "geolift", dark: bool = False, **overrides: Any
) -> Theme:
    """Set the look of every later figure: a preset name (`"geolift"`, `"neutral"`) or
    a `Theme`, with keyword overrides for single fields, e.g. `use_theme(treated="#c00")`."""
    base = theme if isinstance(theme, Theme) else THEMES[(theme, dark)]
    _STATE["theme"] = replace(base, **overrides)
    return _STATE["theme"]


def current_theme() -> Theme:
    return _STATE["theme"]


@lru_cache(maxsize=32)
def _template(t: Theme, size: float) -> Any:
    import plotly.graph_objects as go
    import plotly.io as pio

    axis = {
        "showgrid": True,
        "gridcolor": t.grid,
        "linecolor": t.axis,
        "tickcolor": t.axis,
        "ticks": "outside",
        "ticklen": 4,
        "zeroline": False,
        "tickfont": {"family": t.font, "size": round(size * 0.85, 1), "color": t.muted},
        "title": {"font": {"family": t.font, "size": size, "color": t.fg_soft}},
    }
    ours = go.layout.Template(
        layout={
            "font": {"family": t.font, "size": size, "color": t.fg_soft},
            "paper_bgcolor": t.bg,
            "plot_bgcolor": t.bg,
            "colorway": list(t.series),
            "xaxis": {**axis, "showgrid": False},
            "yaxis": axis,
            "legend": {
                "orientation": "h",
                "x": 0,
                "title": {"text": ""},
                "font": {"family": t.font, "size": size, "color": t.fg_soft},
            },
            "hoverlabel": {
                "bgcolor": t.bg,
                "bordercolor": t.axis,
                "font": {"family": t.font, "color": t.fg},
            },
            "hovermode": "x unified",
        }
    )
    return pio.templates.merge_templates(pio.templates["plotly_white"], ours)


def _new_figure(size: float, **subplots: Any) -> Any:
    import plotly.graph_objects as go
    from plotly.subplots import make_subplots

    fig = make_subplots(**subplots) if subplots else go.Figure()
    fig.update_layout(template=_template(current_theme(), size))
    return fig


# ---------------------------------------------------------------------------- shared helpers


def save_plot_as_png(
    fig: go.Figure,
    file_name: str | None = None,
    file_path: str | None = None,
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


# Average glyph advance as a fraction of the font size (px), used to estimate
# rendered text width since Plotly does not auto-wrap titles or legend entries.
_GLYPH_W_FRAC = 0.60
# Fraction of the plot width the title may occupy before we wrap.
_TITLE_USABLE_FRAC = 0.92


def _wrap_label(text: str, line_chars: int, first_line_chars: int | None = None) -> str:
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


# Px from the plot's left edge to the centre of a hand-placed y-axis title; the left
# margin is 90 px.
_Y_TITLE_SHIFT = -62


def _strip_prefix(names: Any) -> list[str]:
    return [str(n).removeprefix(DONOR_COL_PREFIX) for n in names]


def _finish(
    fig: go.Figure,
    head: str,
    sub_lines: list[str],
    size: float,
    width: int,
    height: int,
    x_title: str | None = None,
    y_title: str | None = None,
    date_tick: str | None = None,
    tickformat: str | None = None,
    x_span: Any = None,
    right: int = 80,
) -> None:
    """Title block, axis titles and size. Every wrapped title or subtitle line adds
    room, so the legend never collides with them. Legends sit above the plot and the
    time-weight axis is hidden, so the right margin is `right` px, small unless the
    figure draws something there."""
    t = current_theme()
    usable = width * _TITLE_USABLE_FRAC
    chars = max(int(usable / max(_GLYPH_W_FRAC * size, 1.0)), 20)
    head_chars = max(int(usable / max(_GLYPH_W_FRAC * 1.3 * size, 1.0)), 20)
    head = _wrap_label(head, head_chars)
    lines = [_wrap_label(s, chars) for s in sub_lines if s]
    text = f"<b>{head}</b>"
    if lines:
        text += (
            f"<br><span style='font-size:{size:.0f}px;color:{t.muted}'>"
            + "<br>".join(lines)
            + "</span>"
        )
    n_head = head.count("<br>") + 1
    n_sub = sum(line.count("<br>") + 1 for line in lines)
    head_px = 1.6 * size * n_head
    # Title, subtitle lines, then room for the legend and the pre/post labels above the plot.
    top = int(24 + head_px + n_sub * 1.35 * size + 56)
    total = height + max(0, top - 120) + 14
    top += 14
    fig.update_layout(
        title={
            "text": text,
            "x": 40 / width,
            "xref": "container",
            "xanchor": "left",
            "y": 1 - 28 / total,
            "yref": "container",
            "yanchor": "top",
            "font": {"family": t.font, "size": round(1.3 * size), "color": t.fg},
        },
        width=width,
        height=total,
        margin={"t": top, "l": 90, "r": right, "b": 80},
        legend={
            "x": 0.04,
            "xref": "paper",
            "yref": "container",
            "yanchor": "top",
            "y": 1 - (36 + head_px + n_sub * 1.35 * size) / total,
        },
    )
    fig.update_xaxes(title={"font": {"size": size, "color": t.muted}})
    fig.update_yaxes(title={"font": {"size": size}})
    if x_title is not None:
        fig.update_xaxes(title_text=x_title)
    if y_title is not None:
        fig.update_layout(yaxis_title_text=y_title)
    _ticks(fig, x_span, date_tick, tickformat)


def _ticks(
    fig: go.Figure, x_span: Any, date_tick: str | int | None, tickformat: str | None
) -> None:
    """A missing `date_tick` or `tickformat` comes from the span of `x_span`
    (`date_ticks`). Honour `date_tick` (`"M12"`, `"M6"`, ...) only while it yields a
    readable number of ticks; otherwise let plotly choose. `tickformat` always applies."""
    if x_span is not None:
        date_tick, tickformat = date_ticks(x_span, date_tick, tickformat)
    fig.update_xaxes(tickangle=0)
    if tickformat:
        fig.update_xaxes(tickformat=tickformat)
    if not date_tick:
        return
    months = re.fullmatch(r"M(\d+)", str(date_tick))
    if months is not None and x_span is not None and len(x_span) > 1:
        start, end = pd.Timestamp(min(x_span)), pd.Timestamp(max(x_span))
        if (end - start).days / (30.44 * int(months.group(1))) > 14:
            return
    fig.update_xaxes(dtick=date_tick)


def _shade_post(
    fig: go.Figure,
    t0: Any,
    end: Any,
    before: str | None,
    after: str | None,
    size: float,
    target: dict[str, Any] | None = None,
) -> None:
    t = current_theme()
    kw = target or {}
    fig.add_vrect(x0=t0, x1=end, fillcolor=t.post, line_width=0, layer="below", **kw)
    fig.add_vline(x=t0, line={"color": t.muted, "width": 1, "dash": "dot"}, **kw)
    for text, anchor, color in ((before, "right", t.muted), (after, "left", t.treated)):
        if text:
            fig.add_annotation(
                x=t0,
                y=1,
                yref="paper",
                yanchor="bottom",
                xanchor=anchor,
                showarrow=False,
                xshift=-6 if anchor == "right" else 6,
                text=text,
                font={"family": t.font, "size": round(size * 0.88, 1), "color": color},
            )


def _treatment_label(fig: go.Figure, t0: Any, label: str | None, size: float) -> None:
    """Draw the treatment-date label the caller passed; the library draws none."""
    if label is None:
        return
    t = current_theme()
    fig.add_annotation(
        x=t0,
        y=0,
        yref="paper",
        yanchor="bottom",
        xanchor="left",
        xshift=6,
        showarrow=False,
        text=label,
        font={"family": t.font, "size": round(size * 0.85, 1), "color": t.muted},
    )


def _emit(
    fig: go.Figure,
    show_figure: bool,
    save_figure: bool,
    file_path: str | None,
    fname: str,
) -> None:
    if show_figure:
        fig.show()
    if save_figure:
        save_plot_as_png(fig, fname, file_path)


def _time_weight_strip(
    fig: go.Figure, date_weights: pd.Series, size: float, w: Mapping[str, str]
) -> None:
    """Time weights as bars in row 2 of a two-row figure, with ticks at 0 and the
    largest weight. Call after `_finish`, which resets every axis title's font."""
    import plotly.graph_objects as go

    t = current_theme()
    kept = date_weights[date_weights.abs() >= 1e-4]
    top = float(kept.max()) if len(kept) and float(kept.max()) > 0 else 1.0
    fig.add_trace(
        go.Bar(
            x=kept.index,
            y=kept.values,
            name=w["time_weights"],
            showlegend=False,
            hovertemplate=f"<b>{w['time_weights']}</b>: %{{y:.2f}}<extra></extra>",
            marker={"color": t.synth, "opacity": 0.6, "line": {"width": 0}},
        ),
        2,
        1,
    )
    fig.update_yaxes(
        title={"text": w["time_weights"], "font": {"size": round(size * 0.75, 1)}},
        tickvals=[0, top],
        ticktext=["0", f"{top:.2f}"],
        showgrid=False,
        range=[0, 1.15 * top],
        fixedrange=True,
        row=2,
        col=1,
    )
    _lower_panel_fill(fig)


def _lower_panel_fill(fig: go.Figure) -> None:
    """Fill the lower panel of a two-row figure with the theme's `lower_panel`, first
    among the shapes so shading, lines, gridlines and data all draw over it."""
    fig.add_shape(
        type="rect",
        xref="x2 domain",
        yref="y2 domain",
        x0=0,
        x1=1,
        y0=0,
        y1=1,
        fillcolor=current_theme().lower_panel,
        line_width=0,
        layer="below",
    )
    shapes = fig.layout.shapes
    fig.layout.shapes = (shapes[-1], *shapes[:-1])


def _fit_y_to_highlighted(
    fig: go.Figure, highlighted: np.ndarray, rest: pd.DataFrame, w: Mapping[str, str]
) -> str:
    """Fit the y-axis to the highlighted series, padded by 8% of their span, and
    return the background-donor subtitle line, counting donors that leave the axis."""
    note = f"{w['other']} {w['donors']} {w['faded']}"
    values = highlighted[np.isfinite(highlighted)]
    if not values.size:
        return note
    lo, hi = float(values.min()), float(values.max())
    pad = 0.08 * (hi - lo) or 0.08 * abs(hi) or 1.0
    lo, hi = lo - pad, hi + pad
    fig.update_yaxes(range=[lo, hi])
    donors = rest.to_numpy(dtype=float)
    beyond = int(
        (np.isfinite(donors) & ((donors < lo) | (donors > hi))).any(axis=0).sum()
    )
    if not beyond:
        return note
    return pt.join(note, f"{beyond} {w['of']} {rest.shape[1]} {w['beyond_axis']}")


def _panel_titles(fig: go.Figure, titles: dict[str, str], size: float) -> None:
    """Rotated y-axis titles, one per subplot axis, all at one x position (an axis
    title would sit outside its own tick labels, whose widths differ). The font
    shrinks until the longest line fits inside its panel's height."""
    t = current_theme()
    layout = fig.layout
    plot_px = layout.height - layout.margin.t - layout.margin.b
    font = size
    for axis, text in titles.items():
        lo, hi = layout[f"yaxis{axis[1:]}"].domain
        longest = max(len(re.sub(r"<[^>]+>", "", line)) for line in text.split("<br>"))
        font = min(font, plot_px * (hi - lo) / (longest * _GLYPH_W_FRAC))
    for axis, text in titles.items():
        fig.add_annotation(
            x=0,
            xref="paper",
            xanchor="center",
            xshift=_Y_TITLE_SHIFT,
            y=0.5,
            yref=f"{axis} domain",
            yanchor="middle",
            textangle=-90,
            showarrow=False,
            text=text,
            font={"family": t.font, "size": round(font, 1), "color": t.fg_soft},
        )


def _period_means(
    fig: go.Figure,
    obs: pd.Series,
    t0: Any,
    size: float,
    decimals: int,
    w: Mapping[str, str],
    target: dict[str, int] | None = None,
) -> bool:
    """The treated series' pre- and post-treatment means as short ticks just past the
    panel's right edge, each labeled by a small muted name over its value, bold in
    the series colour. The higher mean's label sits just above its tick and the lower
    one's just below (equal means: pre above), so the two never overlap. Returns
    whether any mean was drawn."""
    t = current_theme()
    xref, yref = "x", "y"
    if target:
        panel = fig.get_subplot(target["row"], target["col"])
        xref = panel.xaxis.plotly_name.replace("axis", "")
        yref = panel.yaxis.plotly_name.replace("axis", "")
    means = [
        (f"{w[key]} {w['mean']}", color, float(part.mean()))
        for key, color, part in (
            ("pre", t.muted, obs[obs.index < t0].dropna()),
            ("post", t.treated, obs[obs.index >= t0].dropna()),
        )
        if not part.empty
    ]
    anchors = ["middle"]
    if len(means) == 2:
        anchors = ["bottom", "top"] if means[0][2] >= means[1][2] else ["top", "bottom"]
    for (label, color, level), anchor in zip(means, anchors):
        value = pt.num(level, f",.{decimals}f")
        text, value_size = _stacked_callout(label, value, size, t.muted)
        fig.add_shape(
            type="line",
            xref=f"{xref} domain",
            yref=yref,
            x0=1.0,
            x1=1.018,
            y0=level,
            y1=level,
            line={"color": color, "width": 2},
        )
        fig.add_annotation(
            x=1.024,
            xref=f"{xref} domain",
            y=level,
            yref=yref,
            xanchor="left",
            yanchor=anchor,
            align="left",
            showarrow=False,
            text=text,
            font={"family": t.font, "size": value_size, "color": color},
        )
    return bool(means)


def _cumulative_row(
    fig: go.Figure,
    gap: pd.Series,
    pred: pd.Series,
    treatment_ds: pd.Timestamp,
    cis: pd.DataFrame | None,
    decimals: int,
    date_cadence: str,
    w: Mapping[str, str],
) -> str:
    """Running total of the post-period gap in row 2; returns the caption spelling out
    how it becomes the point estimate."""
    import plotly.graph_objects as go

    t = current_theme()
    post = gap.index >= treatment_ds
    if not post.any():
        return ""
    cum = gap[post].cumsum()
    n, total = int(post.sum()), float(cum.iloc[-1])
    hover = f"<b>{w['cumulative']}</b>: %{{y:+,.{decimals}f}}<extra></extra>"
    fig.add_trace(
        go.Scatter(
            x=cum.index,
            y=cum,
            mode="lines",
            name=w["cumulative"],
            fill="tozeroy",
            fillcolor=t.gap,
            line={"color": t.treated, "width": 2},
            showlegend=False,
            hovertemplate=hover,
        ),
        2,
        1,
    )
    error = None
    if cis is not None:
        lo, hi = pt.ci_bounds(cis, AVERAGE_EFFECT)
        if np.isfinite(lo) and np.isfinite(hi):
            # The total is n x the average effect, so its interval is n x the average's.
            error = {
                "type": "data",
                "symmetric": False,
                "array": [n * hi - total],
                "arrayminus": [total - n * lo],
                "color": t.treated,
                "thickness": 1.5,
                "width": 6,
            }
    fig.add_trace(
        go.Scatter(
            x=[cum.index[-1]],
            y=[total],
            mode="markers",
            showlegend=False,
            error_y=error,
            marker={"size": 9, "color": t.treated, "line": {"color": t.bg, "width": 2}},
            hovertemplate=hover,
        ),
        2,
        1,
    )
    fig.add_hline(y=0, line={"color": t.axis, "width": 1}, row=2, col=1)
    return pt.gap_caption(gap, pred, treatment_ds, decimals, date_cadence, w)


# ---------------------------------------------------------------------------- public plots


def plot_observed_v_counterfactual(
    observed: pd.DataFrame,
    predicted_counterfactual: pd.DataFrame,
    treatment_ds: pd.Timestamp,
    date_cadence: str,
    method: str,
    date_weights: pd.Series | None = None,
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
    file_path: str | None = None,
    estimates_type: str = "",
    width: int = 1000,
    height: int = 600,
    date_tick: str | None = None,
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
    """Plot observed and synthetic paths, then (optionally) the gap with its running
    total, which ends at periods x the average effect. Passed text is drawn as given;
    `treated_label` defaults to `plot_text.treated_noun` of `n_treated_units` and
    `aggregation_method`, and the treatment-date label is drawn only when passed.
    `labels` overrides `LABELS` keys for this call; `file_name` names the saved fit
    figure.

    Returns:
        The observed-vs-counterfactual figure, then the gap figure if drawn.
    """
    import plotly.graph_objects as go

    t = current_theme()
    size = universal_font_size
    w = pt.words(labels)
    treated_label, slug = pt.treated_name(
        treated_label, labels, "geolift", n_treated_units, aggregation_method
    )
    if estimated_effects_cis is not None and estimated_effects_cis.empty:
        estimated_effects_cis = None  # A fit without inference stores an empty frame.
    obs = observed[TREATED_COL]
    pred = predicted_counterfactual[TREATED_COL]
    roll = pt.rolling_suffix(rolling_window, date_cadence, w)
    backdating = estimates_type == "backdating"
    before, after = (
        (w["fit_window"], w["backdated"]) if backdating else (w["pre"], w["post"])
    )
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

    # Time weights get their own strip under the main panel, sharing its dates.
    fig = (
        _new_figure(
            size,
            rows=2,
            cols=1,
            shared_xaxes=True,
            row_heights=[0.84, 0.16],
            vertical_spacing=0.08,
        )
        if date_weights is not None
        else _new_figure(size)
    )
    main: dict[str, int] = {} if date_weights is None else {"row": 1, "col": 1}
    value = f",.{decimals}f"
    fig.add_trace(
        go.Scatter(
            x=obs.index,
            y=obs.rolling(window=rolling_window).mean(),
            mode="lines",
            name=treated_label,
            line={"color": t.treated, "width": 2.5},
            hovertemplate=f"<b>{treated_label}</b>: %{{y:{value}}}<extra></extra>",
        ),
        **main,
    )
    fig.add_trace(
        go.Scatter(
            x=pred.index,
            y=pred.rolling(window=rolling_window).mean(),
            mode="lines",
            name=w["counterfactual"],
            line={"color": t.synth, "width": 2.4, "dash": t.counterfactual_dash},
            hovertemplate=f"<b>{w['counterfactual']}</b>: %{{y:{value}}}<extra></extra>",
        ),
        **main,
    )
    has_means = _period_means(fig, obs, treatment_ds, size, decimals, w, main)
    _shade_post(
        fig,
        treatment_ds,
        obs.index.max(),
        before,
        after,
        size,
        # The strip's bars come after `_finish`, so the strip is still empty here.
        target=(
            None
            if date_weights is None
            else {"row": "all", "col": 1, "exclude_empty_subplots": False}
        ),
    )
    _treatment_label(fig, treatment_ds, treatment_date_label, size)
    _finish(
        fig,
        head,
        sub_lines,
        size,
        width,
        height,
        x_title=date_label if date_weights is None else None,
        y_title=f"{outcome_label}{roll}",
        date_tick=date_tick,
        tickformat=tickformat,
        x_span=obs.index,
        right=150 if has_means else 80,
    )
    if date_weights is not None:
        _time_weight_strip(fig, date_weights, size, w)
        fig.update_xaxes(title_text=date_label, row=2, col=1)
    _emit(
        fig,
        show_figure,
        save_figure,
        file_path,
        file_name or f"{slug}_{estimates_type}_{today()}.png",
    )

    figures = [fig]
    if not show_pointwise_effects:
        return figures

    gap = obs - pred
    fig2 = _new_figure(
        size,
        rows=2,
        cols=1,
        shared_xaxes=True,
        row_heights=[0.5, 0.5],
        vertical_spacing=0.08,
    )
    fig2.add_trace(
        go.Scatter(
            x=gap.index,
            y=gap.rolling(window=rolling_window).mean(),
            mode="lines",
            name=w["gap"],
            fill="tozeroy",
            fillcolor=t.gap,
            line={"color": t.treated, "width": 1.6},
            showlegend=False,
            hovertemplate=f"<b>{w['gap']}</b>: %{{y:+{value}}}<extra></extra>",
        ),
        1,
        1,
    )
    fig2.add_hline(y=0, line={"color": t.axis, "width": 1}, row=1, col=1)
    caption = _cumulative_row(
        fig2,
        gap,
        pred,
        treatment_ds,
        estimated_effects_cis if effects is not None else None,
        decimals,
        date_cadence,
        w,
    )
    _shade_post(
        fig2,
        treatment_ds,
        gap.index.max(),
        before,
        after,
        size,
        target={"row": "all", "col": 1},
    )
    _treatment_label(fig2, treatment_ds, treatment_date_label, size)
    _lower_panel_fill(fig2)
    head2 = head if title is not None else pt.head(prefix, short, w["gap_title"])
    _finish(
        fig2,
        head2,
        sub_lines,
        size,
        width,
        height,
        x_title=None,
        date_tick=date_tick,
        tickformat=tickformat,
        x_span=gap.index,
    )
    fig2.update_xaxes(title_text=date_label, row=2, col=1)
    if caption:
        fig2.add_annotation(
            x=0,
            y=0,
            xref="paper",
            yref="paper",
            xanchor="left",
            yanchor="top",
            yshift=-74,
            showarrow=False,
            text=caption,
            font={"family": t.font, "size": round(size * 0.92, 1), "color": t.fg_soft},
        )
        fig2.update_layout(margin={"b": 112})
    _panel_titles(
        fig2,
        {
            "y": f"{w['gap_axis']}<br>{w['in']} {outcome_label}{roll}",
            "y2": f"{w['cumulative_axis']}<br>{w['in']} {outcome_label}",
        },
        size,
    )
    fname = f"{slug}_{estimates_type}_pointwise_{today()}.png"
    _emit(fig2, show_figure, save_figure, file_path, fname)
    figures.append(fig2)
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
    file_path: str | None = None,
    width: int = 1000,
    height: int = 650,
    date_tick: str | None = None,
    tickformat: str | None = None,
    universal_font_size: int = 13,
    showlegend: bool = False,
    observed: pd.DataFrame | None = None,
    predicted_counterfactual: pd.DataFrame | None = None,
    labels: Mapping[str, str] | None = None,
    n_treated_units: int = 1,
    aggregation_method: str | None = None,
    decimals: int = 2,
) -> list[go.Figure]:
    """Each donor's gap with that donor treated in turn, hovers at `decimals`.
    Passing the treated `observed` and `predicted_counterfactual` adds the treated
    gap and a post/pre RMSPE ranking with the treated unit's rank."""
    import plotly.graph_objects as go

    t = current_theme()
    size = universal_font_size
    w = pt.words(labels)
    gaps = observed_placebo - predicted_placebo
    gaps.columns = _strip_prefix(gaps.columns)
    gaps = gaps.sort_index(axis=1)
    roll = pt.rolling_suffix(rolling_window, date_cadence, w)
    own = None
    ratio = pd.Series(dtype=float)
    name, slug = pt.treated_name(
        treated_label, labels, "geolift", n_treated_units, aggregation_method
    )
    value = f"+,.{decimals}f"
    if observed is not None and predicted_counterfactual is not None:
        own = (observed[TREATED_COL] - predicted_counterfactual[TREATED_COL]).rename(
            name
        )

    if own is None:
        fig = _new_figure(size)
        target: dict[str, int] = {}
    else:
        fig = _new_figure(
            size, rows=1, cols=2, column_widths=[0.64, 0.36], horizontal_spacing=0.14
        )
        target = {"row": 1, "col": 1}
    for i, col in enumerate(gaps.columns):
        fig.add_trace(
            go.Scatter(
                x=gaps.index,
                y=gaps[col].rolling(window=rolling_window).mean(),
                mode="lines",
                name=col if showlegend else w["donor_placebos"],
                legendgroup=None if showlegend else "p",
                showlegend=showlegend or (own is not None and i == 0),
                line={"color": t.donor, "width": 1},
                hovertemplate=f"<b>{col}</b>: %{{y:{value}}}<extra></extra>",
            ),
            **target,
        )
    short, detail = pt.split_method(method)
    head = pt.placebo_title(short, w, None)
    sub = [pt.placebo_subtitle(detail, w)]
    if own is not None:
        fig.add_trace(
            go.Scatter(
                x=own.index,
                y=own.rolling(window=rolling_window).mean(),
                mode="lines",
                name=name,
                line={"color": t.treated, "width": 2.5},
                hovertemplate=f"<b>{name}</b>: %{{y:{value}}}<extra></extra>",
            ),
            1,
            1,
        )
        both = pd.concat([gaps, own], axis=1)
        pre, post = both.index < treatment_ds, both.index >= treatment_ds
        ratio = (
            (np.sqrt((both[post] ** 2).mean()) / np.sqrt((both[pre] ** 2).mean()))
            .replace([np.inf, -np.inf], np.nan)
            .dropna()
            .sort_values()
        )
    if name in ratio.index:
        rank = int((ratio >= ratio[name]).sum())
        shown = (
            ratio.iloc[-40:]
            if name in ratio.iloc[-40:].index
            else pd.concat([ratio[[name]], ratio.iloc[-39:]]).sort_values()
        )
        fig.add_trace(
            go.Bar(
                x=shown.values,
                y=list(shown.index),
                orientation="h",
                showlegend=False,
                marker={
                    "color": [t.treated if u == name else t.donor for u in shown.index]
                },
                hovertemplate="<b>%{y}</b>: %{x:.2f}<extra></extra>",
            ),
            1,
            2,
        )
        fig.update_yaxes(
            tickfont={"size": round(size * 0.7, 1)}, showgrid=False, row=1, col=2
        )
        fig.update_xaxes(showgrid=True, title_text=w["rmspe_axis"], row=1, col=2)
        head = pt.placebo_title(short, w, name, f"{rank} {w['of']} {len(ratio)}")
        sub.append(
            pt.join(
                f"{w['ranked_by']} {w['prediction_error_ratio']}",
                f"{w['placebo_p_value']} {rank / len(ratio):.3f}",
            )
        )
        height = max(height, 14 * len(shown) + 220)
    _shade_post(fig, treatment_ds, gaps.index.max(), None, None, size, target=target)
    _treatment_label(fig, treatment_ds, treatment_date_label, size)
    _finish(
        fig,
        head,
        sub,
        size,
        width,
        height,
        x_title=None,
        date_tick=date_tick,
        tickformat=tickformat,
        x_span=gaps.index,
    )
    fig.update_layout(hovermode="closest")
    fig.update_yaxes(
        title_text=f"{w['gap_axis']} {w['in']} {outcome_label}{roll}", **target
    )
    fig.update_xaxes(title_text=date_label, **target)
    _emit(fig, show_figure, save_figure, file_path, f"{slug}_placebo_{today()}.png")
    return [fig]


def plot_placebo_estimated_effects(
    estimated_effects: pd.DataFrame,
    weights: pd.Series,
    effects_name: str,
    method: str,
    treated_label: str | None = None,
    show_figure: bool = True,
    save_figure: bool = False,
    file_path: str | None = None,
    decimals: int = 4,
    width: int = 1000,
    height: int = 650,
    universal_font_size: int = 13,
    labels: Mapping[str, str] | None = None,
    n_treated_units: int = 1,
    aggregation_method: str | None = None,
) -> list[go.Figure]:
    """Each donor's placebo effect, donors ordered by main-fit weight; the shaded band
    is the mean +/- 2 SD and donors outside it are labeled."""
    import plotly.graph_objects as go

    t = current_theme()
    size = universal_font_size
    w = pt.words(labels)
    _, slug = pt.treated_name(
        treated_label, labels, "geolift", n_treated_units, aggregation_method
    )
    wt = weights[~weights.index.astype(str).str.contains(INTERCEPT)].copy()
    wt.index = _strip_prefix(wt.index)
    wt = wt.sort_values(key=abs, ascending=False)
    effects = estimated_effects.copy()
    effects.columns = _strip_prefix(effects.columns)
    values = effects.loc[effects_name, list(wt.index)].astype(float)
    mean, sd = float(values.mean()), float(values.std())
    outliers = values[
        ~values.between(mean - 2 * sd, mean + 2 * sd, inclusive="neither")
    ]
    weighted = wt.abs() >= 10.0**-decimals

    fig = _new_figure(size)
    fig.add_vrect(
        x0=mean - 2 * sd,
        x1=mean + 2 * sd,
        fillcolor=t.post,
        line_width=0,
        layer="below",
    )
    fig.add_vline(x=mean, line={"color": t.muted, "width": 1, "dash": "dot"})
    fig.add_vline(x=0, line={"color": t.axis, "width": 1})
    fig.add_trace(
        go.Scatter(
            x=values.values,
            y=list(values.index),
            mode="markers",
            showlegend=False,
            marker={
                "size": 9,
                "color": [t.treated if weighted[u] else t.donor for u in values.index],
                "line": {"color": t.bg, "width": 1.5},
            },
            customdata=np.c_[wt.values],
            hovertemplate=(
                f"<b>%{{y}}</b>: %{{x:,.{decimals}f}} "
                f"({w['weight']} %{{customdata[0]:.3f}})<extra></extra>"
            ),
        )
    )
    for name, value in outliers.items():
        fig.add_annotation(
            x=value,
            y=name,
            text=str(name),
            showarrow=False,
            xanchor="left" if value >= mean else "right",
            xshift=8 if value >= mean else -8,
            font={"family": t.font, "size": round(size * 0.85, 1), "color": t.neg},
        )
    relative = effects_name == RELATIVE_EFFECT
    span = float(values.abs().max()) if len(values) else 1.0
    fig.update_xaxes(
        title_text=f"{w['placebo']} {pt.effects_name_text(effects_name, w, False)}",
        showgrid=True,
        tickformat=(".0%" if span >= 0.05 else ".1%") if relative else None,
    )
    fig.update_yaxes(
        type="category",
        categoryorder="array",
        categoryarray=list(values.index),
        autorange="reversed",
        showgrid=False,
        showticklabels=len(values) <= 60,
        tickfont={"size": round(size * 0.75, 1)},
    )
    short, detail = pt.split_method(method)
    head = pt.placebo_effects_title(short, effects_name, w)
    sub = [
        pt.placebo_effects_subtitle(
            int(weighted.sum()), len(wt), len(outliers), decimals, w
        ),
        detail,
    ]
    # Outliers right of the mean carry labels past their markers, into the margin.
    right = 80 + max(
        (
            int(len(str(n)) * _GLYPH_W_FRAC * size * 0.85) + 8
            for n, v in outliers.items()
            if v >= mean
        ),
        default=0,
    )
    _finish(
        fig, head, sub, size, width, max(height, 16 * len(values) + 220), right=right
    )
    fig.update_layout(hovermode="closest")
    fname = (f"{slug}_placebo_outliers_{effects_name}s_{today()}.png").lower()
    _emit(fig, show_figure, save_figure, file_path, fname)
    return [fig]


def plot_event_study_results(
    effects: pd.DataFrame,
    treatment_ds: pd.Timestamp | float,
    method: str,
    confidence_level: float | None = None,
    outcome_label: str = "Outcome",
    date_label: str = "Date",
    date_var: str | None = None,
    treatment_date_label: str | None = None,
    treated_label: str | None = None,
    show_figure: bool = True,
    save_figure: bool = False,
    file_path: str | None = None,
    width: int = 1000,
    height: int = 650,
    date_tick: str | None = None,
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
    """Per-period effects with intervals when the model reports them.
    `treated_label` names only the saved file."""
    import plotly.graph_objects as go

    t = current_theme()
    size = universal_font_size
    w = pt.words(labels)
    xdata = effects.index if date_var is None else effects[date_var]
    support = (
        effects[COL_NOBS]
        if COL_NOBS in effects
        else pd.Series([None] * len(effects), index=effects.index)
    )
    has_ci = bool(effects[COL_UPPER].notna().any())
    error = (
        {
            "type": "data",
            "symmetric": False,
            "array": effects[COL_UPPER] - effects[COL_POINT_EST],
            "arrayminus": effects[COL_POINT_EST] - effects[COL_LOWER],
            "color": t.treated,
            "thickness": 1.5,
            "width": 0,
        }
        if has_ci
        else None
    )

    fig = _new_figure(size)
    fig.add_trace(
        go.Scatter(
            x=xdata,
            y=effects[COL_POINT_EST],
            error_y=error,
            mode="markers" if has_ci else "lines+markers",
            line={"color": t.treated, "width": 2},
            marker={"size": 9, "color": t.treated, "line": {"color": t.bg, "width": 2}},
            showlegend=False,
            hoverinfo="text",
            hovertext=[
                pt.event_hover(y, lo, hi, nobs, decimals, w)
                for y, lo, hi, nobs in zip(
                    effects[COL_POINT_EST],
                    effects[COL_LOWER],
                    effects[COL_UPPER],
                    support,
                )
            ],
        )
    )
    fig.add_hline(y=0, line={"color": t.axis, "width": 1})
    numeric = isinstance(treatment_ds, (int, float, np.integer, np.floating))
    # Event time 0 is the first treated period, so the boundary sits half a period before it.
    boundary = float(treatment_ds) - 0.5 if numeric else treatment_ds
    end = (float(xdata.max()) + 0.5) if numeric else xdata.max()
    _shade_post(fig, boundary, end, w["pre"], w["post"], size)
    _treatment_label(fig, boundary, treatment_date_label, size)
    cl = confidence_level if has_ci else None
    short, detail = pt.split_method(method)
    head = title if title is not None else f"{short} {w['event_study']}".strip()
    sub = (
        [subtitle or ""]
        if title is not None
        else [pt.event_subtitle(detail, has_ci, w)]
    )
    _finish(
        fig,
        head,
        sub,
        size,
        width,
        height,
        x_title=date_label,
        y_title=yaxis_label or pt.event_y_title(outcome_label, cl, w),
        date_tick=date_tick,
        tickformat=tickformat,
        x_span=None if numeric else list(xdata),
    )
    fig.update_layout(hovermode="closest")
    _, slug = pt.treated_name(
        treated_label, labels, "geolift", n_treated_units, aggregation_method
    )
    fname = file_name or f"{slug}_event_study_{today()}.png"
    _emit(fig, show_figure, save_figure, file_path, fname)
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
    outcome_label: str | None,
    date_label: str | None,
    treatment_ds: pd.Timestamp,
    treatment_date_label: str | None = None,
    treated_label: str | None = None,
    n_treated_units: int = 1,
    method: str | None = None,
    show_figure: bool = True,
    save_figure: bool = False,
    file_path: str | None = None,
    width: int = 1000,
    height: int = 450,
    date_tick: str | None = None,
    tickformat: str | None = None,
    universal_font_size: int = 13,
    decimals: int = 3,
    labels: Mapping[str, str] | None = None,
    aggregation_method: str | None = None,
) -> list[go.Figure]:
    """Raw outcome paths of the top-weighted donors against the treated series, with
    the other donors faint in the background. `treated_label` defaults to
    `plot_text.treated_noun` of `n_treated_units` and `aggregation_method`."""
    import plotly.graph_objects as go

    t = current_theme()
    size = universal_font_size
    w = pt.words(labels)
    top = (
        dweights[(dweights[COL_UNIT] != INTERCEPT) & (dweights[COL_WEIGHT] > 1e-4)]
        .sort_values(COL_WEIGHT, ascending=False)
        .head(top_n_units)
    )
    wide = df_donor.pivot_table(index=date_var, columns=unit_id_var, values=outcome_var)
    top = top[top[COL_UNIT].isin(wide.columns)]
    treated_name, slug = pt.treated_name(
        treated_label, labels, "geolift", n_treated_units, aggregation_method
    )
    treated = dobserved.iloc[:, 0]

    fig = _new_figure(size)
    rest = wide[wide.columns.difference(top[COL_UNIT])]
    if rest.shape[1]:
        # One trace for all background donors, each path broken by a NaN row.
        gap = np.array([None], dtype=object)
        xs = np.tile(np.append(rest.index.to_numpy(dtype=object), gap), rest.shape[1])
        ys = np.vstack(
            [rest.to_numpy(dtype=float), np.full((1, rest.shape[1]), np.nan)]
        )
        fig.add_trace(
            go.Scatter(
                x=xs,
                y=ys.T.ravel(),
                mode="lines",
                showlegend=False,
                hoverinfo="skip",
                connectgaps=False,
                line={"color": "rgba(128, 128, 128, 0.35)", "width": 1},
            )
        )
    value = f",.{decimals}f"
    for i, (unit, weight) in enumerate(zip(top[COL_UNIT], top[COL_WEIGHT])):
        fig.add_trace(
            go.Scatter(
                x=wide.index,
                y=wide[unit],
                mode="lines",
                name=f"{unit} ({w['weight']} {weight:.{decimals}f})",
                line={"color": t.series[i % len(t.series)], "width": 1.6},
                hovertemplate=f"<b>{unit}</b>: %{{y:{value}}}<extra></extra>",
            )
        )
    fig.add_trace(
        go.Scatter(
            x=treated.index,
            y=treated.values,
            mode="lines",
            name=treated_name,
            line={"color": t.fg, "width": 2.5},
            hovertemplate=f"<b>{treated_name}</b>: %{{y:{value}}}<extra></extra>",
        )
    )
    highlighted = [treated.to_numpy(dtype=float)] + [
        wide[unit].to_numpy(dtype=float) for unit in top[COL_UNIT]
    ]
    if include_intercept and (INTERCEPT in dweights[COL_UNIT].values):
        if TREATED_COL in normalization_parameters.columns:
            mean_y = normalization_parameters[TREATED_COL].loc[NORM_MEAN]
            sd_y = normalization_parameters[TREATED_COL].loc[NORM_STD]
        else:
            y_cols = [c for c in normalization_parameters.columns if c.startswith("y_")]
            mean_y = (
                normalization_parameters[y_cols].loc[[NORM_MEAN]].mean(axis=1).iloc[0]
            )
            sd_y = normalization_parameters[y_cols].loc[[NORM_STD]].mean(axis=1).iloc[0]
        level = (
            mean_y
            + sd_y * dweights[dweights[COL_UNIT] == INTERCEPT][COL_WEIGHT].iloc[0]
        )
        fig.add_trace(
            go.Scatter(
                x=[wide.index.min(), wide.index.max()],
                y=[level, level],
                mode="lines",
                name=INTERCEPT,
                line={"color": t.muted, "width": 1.5, "dash": "dash"},
            )
        )
        highlighted.append(np.array([level], dtype=float))
    background = _fit_y_to_highlighted(fig, np.concatenate(highlighted), rest, w)
    _shade_post(
        fig,
        treatment_ds,
        max(wide.index.max(), treated.index.max()),
        w["pre"],
        w["post"],
        size,
    )
    _treatment_label(fig, treatment_ds, treatment_date_label, size)
    short, detail = pt.split_method(method)
    _finish(
        fig,
        pt.donor_trends_title(short, len(top), w),
        [background, detail],
        size,
        width,
        max(height, 520),
        x_title=date_label if date_label is not None else pt.column_label(date_var),
        y_title=(
            outcome_label if outcome_label is not None else pt.column_label(outcome_var)
        ),
        date_tick=date_tick,
        tickformat=tickformat,
        x_span=wide.index,
    )
    fname = f"{slug}_raw_trends_{today()}.png"
    _emit(fig, show_figure, save_figure, file_path, fname)
    return [fig]


# ---------------------------------------------------------------------------- power plots

# Slots in `Theme.series` reserved for the library's estimator names, so a model keeps
# its colour whichever candidates a figure shows; other labels take the other slots.
_MODEL_SLOTS: dict[str, int] = {
    "SC": 0,
    "SDID": 1,
    "ASC": 2,
    "GSDID": 3,
    "ASDID": 3,
    "RegSC": 4,
    "RegularizedSC": 4,
}


def _candidate_colors(labels: Sequence[str]) -> dict[str, str]:
    series = current_theme().series
    reserved = set(_MODEL_SLOTS.values())
    named = {
        label: _MODEL_SLOTS[label.removesuffix("Model")]
        for label in labels
        if label.removesuffix("Model") in _MODEL_SLOTS
    }
    taken: dict[str, int] = {}
    for label, slot in named.items():
        if slot not in taken.values():
            taken[label] = slot
    # Slot 5 is a second blue beside SC's, so other labels take it last.
    spare = [i for i in (6, 7, 5, *range(8, len(series))) if i < len(series)]
    spare += [i for i in sorted(reserved) if i not in taken.values()]
    others = [label for label in labels if label not in taken]
    taken.update({label: spare[i % len(spare)] for i, label in enumerate(others)})
    return {label: series[taken[label] % len(series)] for label in labels}


def _empty_figure(
    head: str, sub: list[str], text: str, size: float, width: int, height: int
) -> go.Figure:
    ppd.warn_empty()
    t = current_theme()
    fig = _new_figure(size)
    fig.add_annotation(
        x=0.5,
        y=0.5,
        xref="paper",
        yref="paper",
        showarrow=False,
        text=text,
        font={"family": t.font, "size": size, "color": t.muted},
    )
    fig.update_xaxes(visible=False)
    fig.update_yaxes(visible=False)
    _finish(fig, head, sub, size, width, height)
    return fig


def plot_power_curve(
    detectability: Detectability | Mapping[str, Detectability],
    effect_sizes: Sequence[float] | None = None,
    effect_scale: Literal["relative", "average"] = "relative",
    method: str | None = None,
    show_figure: bool = True,
    save_figure: bool = False,
    file_path: str | None = None,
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
    interval as a whisker through the MDE dot.

    `detectability` is one design's, or maps a legend label to each candidate's.
    `method` reads as in the other plots ("SDID on 3 Treated Units & 22 Donor Units"):
    its estimator prefixes the title and the rest leads the subtitle; without it, one
    candidate's `estimator` prefixes the title. One design is drawn in the treated
    colour; a mapping's candidates take their estimators' colours, and their labels
    always lead their legend entries. `effect_sizes` are magnitudes (default: 41 points up to 2.5x each
    MDE, or without an MDE the peak, or 10 mean SEs), drawn at their negatives for a `ci_tails="upper"` candidate. Candidates
    with different `target_power`, tests or window counts warn as needed, and each
    legend entry then names its own. A candidate with no power on `effect_scale` is
    left out and named in the subtitle with its reason. Wording comes from
    `plot_text.LABELS`, with `labels` overriding keys for this call.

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
    t = current_theme()
    size = universal_font_size
    fname = f"power_curve_{today()}.png"
    if not data.curves:
        fig = _empty_figure(
            data.head, data.sub_lines, data.empty_text, size, width, height
        )
        _emit(fig, show_figure, save_figure, file_path, fname)
        return [fig]

    colors = (
        _candidate_colors(data.labels)
        if isinstance(detectability, Mapping)
        else dict.fromkeys(data.labels, t.treated)
    )
    fig = _new_figure(size)
    for target, text in data.targets:
        ppd.draw_target(
            fig, data, target, text, {"color": t.muted, "width": 1, "dash": "dot"}
        )
        fig.add_annotation(
            x=1,
            xref="paper",
            xanchor="right",
            y=target,
            yanchor="bottom",
            showarrow=False,
            text=text,
            font={"family": t.font, "size": round(size * 0.85, 1), "color": t.muted},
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
                line={"color": color, "width": 2.4},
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
                        ppd.mde_whisker(curve, color, 1.5)
                        if len(data.curves) == 1
                        else None
                    ),
                    line={"color": color, "width": 1, "dash": "dot"},
                    marker={
                        "size": [0, 10],
                        "color": color,
                        "line": {"color": t.bg, "width": 2},
                    },
                    hovertemplate=(
                        f"{name}{curve.mde_text}<br>{curve.detail}<extra></extra>"
                    ),
                )
            )
    _finish(
        fig,
        data.head,
        data.sub_lines,
        size,
        width,
        height,
        x_title=data.x_title,
        y_title=data.y_title,
    )
    fig.update_xaxes(showgrid=True, tickformat=data.x_tickformat, hoverformat=data.fmt)
    fig.update_yaxes(tickformat=".0%", range=[0, 1.02])
    _emit(fig, show_figure, save_figure, file_path, fname)
    return [fig]


def plot_mde_by_test_length(
    mdes: pd.DataFrame | Mapping[str, pd.DataFrame],
    method: str | None = None,
    show_figure: bool = True,
    save_figure: bool = False,
    file_path: str | None = None,
    width: int = 1000,
    height: int = 500,
    universal_font_size: int = 13,
    decimals: int = 1,
    title: str | None = None,
    subtitle: str | None = None,
    labels: Mapping[str, str] | None = None,
) -> list[go.Figure]:
    """The relative MDE by test length from `DesignResult.mde_by_test_periods`, signed
    like the power curve (negative for a decrease test). A length whose `status` is
    not "estimated" is a gap in its line; lengths left out for the same reason share one
    subtitle note. A design with intervals draws each length's MDE interval as a
    whisker.

    `mdes` is one table, drawn in the treated colour, or maps a legend label to each
    candidate's, in their estimators' colours. `method` and
    `labels` read as in `plot_power_curve`; the `periods` key names the test length.

    Returns:
        The figure, in a list.
    """
    import plotly.graph_objects as go

    data = ppd.mde_by_length(mdes, method, decimals, title, subtitle, labels)
    t = current_theme()
    size = universal_font_size
    fname = f"mde_by_test_length_{today()}.png"
    if data.empty:
        fig = _empty_figure(
            data.head, data.sub_lines, data.empty_text, size, width, height
        )
        _emit(fig, show_figure, save_figure, file_path, fname)
        return [fig]

    keys = [line.color_key for line in data.lines]
    palette = (
        _candidate_colors(keys)
        if isinstance(mdes, Mapping)
        else dict.fromkeys(keys, t.treated)
    )
    fig = _new_figure(size)
    for line in data.lines:
        name = f"<b>{line.label}</b> · " if line.label else ""
        color = palette[line.color_key]
        fig.add_trace(
            go.Scatter(
                x=line.lengths,
                y=line.mdes,
                error_y=ppd.length_whiskers(line, color, 1.5),
                customdata=line.hover,
                name=line.label,
                showlegend=bool(line.label),
                mode="lines+markers",
                connectgaps=False,
                line={"color": color, "width": 2},
                marker={
                    "size": 9,
                    "color": color,
                    "line": {"color": t.bg, "width": 2},
                },
                hovertemplate=(
                    f"{name}%{{x}} {data.periods}: %{{y:{data.fmt}}}"
                    "<br>%{customdata}<extra></extra>"
                ),
            )
        )
    _finish(
        fig,
        data.head,
        data.sub_lines,
        size,
        width,
        height,
        x_title=data.x_title,
        y_title=data.y_title,
    )
    fig.update_xaxes(tickmode="array", tickvals=data.lengths, range=data.x_range)
    fig.update_yaxes(tickformat=data.y_tickformat, rangemode="tozero")
    fig.update_layout(hovermode="closest")
    _emit(fig, show_figure, save_figure, file_path, fname)
    return [fig]
