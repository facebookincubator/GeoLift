# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""The words of every model plot, shared by both plot styles.

Styles change the look, never the words: `utils/plots.py` (classic) and
`utils/plots_geolift.py` (GeoLift) build their text from `LABELS` and the helpers
here. `set_labels()` renames wording for the process; a plot call's `labels=`
mapping overrides keys of the same table for that call only. Text the caller passes
(titles, axis and series labels) is drawn as given and never passes through here.
"""

from __future__ import annotations

import re
from collections.abc import Mapping

import numpy as np
import pandas as pd

from .constants import AVERAGE_EFFECT, RELATIVE_EFFECT
from .main import format_ci_interval

# Lowercase after the first word in library Title Case and column-name defaults.
_SMALL_WORDS = frozenset("a an and as at by for in of on or per the to vs with".split())

MINUS = "−"

# Hand-typed Title Case; explanations are short labels joined with " · ", not
# sentences. The noun keys (`treated_unit`, `donor_unit`, `donor`, singular and
# plural) name the panel; GeoLift passes its geo nouns through `labels=`.
DEFAULT_LABELS: dict[str, str] = {
    "treated_unit": "Treated Unit",
    "treated_units": "Treated Units",
    "donor_unit": "Donor Unit",
    "donor_units": "Donor Units",
    "donor": "Donor",
    "donors": "Donors",
    "mean": "Mean",
    "sum": "Sum",
    "counterfactual": "Counterfactual",
    "observed": "Observed",
    "vs": "vs",
    "gap": "Gap",
    "gap_title": "Gap and Cumulative Effect",
    "gap_axis": "Gap (Observed − Counterfactual)",
    "cumulative": "Cumulative",
    "cumulative_axis": "Cumulative Gap",
    "donor_mean": "Donor Mean",
    "donor_placebos": "Donor Placebos",
    "placebos": "Placebos",
    "pre": "Pre-Treatment",
    "post": "Post-Treatment",
    "fit_window": "Fit Window",
    "backdated": "Backdated Window",
    "backdating": "Backdating",
    "treatment_date": "Treatment Date",
    "backdated_treatment_date": "Backdated Treatment Date",
    "adoption": "Adoption",
    "cohort": "Cohort",
    "time_weights": "Time Weights",
    "rolling_average": "Rolling Average",
    "no_covariates": "No Covariates",
    "with_covariates": "With Covariates",
    "normalized_data": "Normalized Data",
    "average_effect": "Average Effect",
    "relative_effect": "Relative Effect",
    "average_effects": "Average Effects",
    "relative_effects": "Relative Effects",
    "ci": "CI",
    "one_sided": "One-Sided",
    "total": "Total",
    "over": "Over",
    "average": "Average",
    "per": "per",
    "of": "of",
    "in": "in",
    "by": "by",
    "placebo": "Placebo",
    "placebo_check": "Placebo Check",
    "ranks": "Ranks",
    "each": "Each",
    "treated_in_turn": "Treated in Turn",
    "ranked_by": "Ranked by",
    "prediction_error_ratio": "Post/Pre Prediction Error Ratio",
    "rmspe_axis": "Post/Pre Prediction Error Ratio (RMSPE)",
    "placebo_p_value": "Placebo p-Value",
    "weight": "Weight",
    "weighted": "Weighted",
    "nonzero_weight": "Nonzero Weight",
    "above": "Above",
    "band": "Band",
    "band_width": "Mean ± 2 Standard Deviations",
    "outlier_labeled": "Outlier Labeled",
    "outliers_labeled": "Outliers Labeled",
    "event_study": "Event Study",
    "point_estimates_only": "Point Estimates Only",
    "negative_times": "Negative Times: Pre-Treatment Fit Gaps",
    "effect_on": "Effect on",
    "time_relative": "Time Relative to Treatment",
    "observations": "Observations",
    "effects_since_adoption": "Effects by Time Since Adoption",
    "dotted_line": "Dotted Line",
    "top": "Top",
    "other": "Other",
    "faded": "Faded",
    "beyond_axis": "Beyond the Axis",
    "period": "Period",
    "periods": "Periods",
    "power_title": "Power by Effect Size",
    "mde_title": "Minimum Detectable Effect (MDE) by Test Length",
    "analytic": "Analytic",
    "backtested": "Backtested",
    "assuming_no_effect": "Assuming No Effect",
    "historical_window": "Historical Window",
    "historical_windows": "Historical Windows",
    "window": "Window",
    "windows": "Windows",
    "two_sided": "Two-Sided",
    "one_sided_increase": "One-Sided, Increase",
    "one_sided_decrease": "One-Sided, Decrease",
    "not_totals": "Not Totals",
    "power_axis": "Power",
    "relative_effect_axis": "True Relative Effect",
    "average_effect_axis": "True Average Effect",
    "relative_mde_axis": "Relative MDE",
    "test_length": "Test Length",
    "target_power": "Target Power",
    "mde": "MDE",
    "at": "at",
    "left_out": "Left Out",
    "no_mde": "No MDE to Draw",
    "target_unreachable": "Target Power Unreachable",
    "peak": "Peak",
    "interval_band": "Interval Band",
    "interval_whiskers": "Interval Whiskers",
    "interval": "Interval",
    "degrees_of_freedom": "Degrees of Freedom",
}
LABELS: dict[str, str] = dict(DEFAULT_LABELS)

_EFFECT_KEYS = {RELATIVE_EFFECT: "relative_effect", AVERAGE_EFFECT: "average_effect"}


def _check_keys(labels: Mapping[str, str]) -> None:
    unknown = set(labels) - set(DEFAULT_LABELS)
    if unknown:
        raise KeyError(
            f"unknown label keys {sorted(unknown)}; valid keys: {sorted(DEFAULT_LABELS)}"
        )


def set_labels(reset: bool = False, **labels: str) -> dict[str, str]:
    """Rename library wording in both styles, e.g.
    `set_labels(counterfactual="Synthetic Control")`. `reset=True` restores the
    defaults first; unknown keys raise."""
    _check_keys(labels)
    if reset:
        LABELS.clear()
        LABELS.update(DEFAULT_LABELS)
    LABELS.update(labels)
    return dict(LABELS)


def words(labels: Mapping[str, str] | None = None) -> dict[str, str]:
    """`LABELS` with one call's `labels` on top; unknown keys raise."""
    if not labels:
        return dict(LABELS)
    _check_keys(labels)
    return {**LABELS, **labels}


def treated_noun(n_treated: int, aggregation: str | None, w: Mapping[str, str]) -> str:
    """`Treated Unit`, or `Treated Units (Mean)` / `(Sum)` for several units; a
    native multi-treated fit draws their mean."""
    if n_treated <= 1:
        return w["treated_unit"]
    return f"{w['treated_units']} ({w['sum' if aggregation == 'sum' else 'mean']})"


def file_slug(text: str) -> str:
    """Letters and digits of `text`, lowercased and joined by "_":
    `Holdout Geos (Mean)` -> `holdout_geos_mean`."""
    return "_".join(re.findall(r"[^\W_]+", text)).lower()


def treated_name(
    treated_label: str | None,
    labels: Mapping[str, str] | None,
    style: str,
    n_treated: int = 1,
    aggregation: str | None = None,
    several: str = "mean_of_treated_units",
) -> tuple[str, str]:
    """The treated series' text and the treated part of its saved-file names. A
    passed label draws as given and saves as its `file_slug`; the default is
    `treated_noun`, saved as `treated` in the GeoLift style and, in the classic
    style, under its long-standing name: `several` for units fit natively, else
    `treated_unit`."""
    if treated_label is not None:
        return treated_label, file_slug(treated_label)
    text = treated_noun(n_treated, aggregation, words(labels))
    if style == "geolift":
        return text, "treated"
    return text, several if n_treated > 1 and aggregation is None else "treated_unit"


def column_label(column: str) -> str:
    """A column-name default: underscores become spaces, each word's first letter is
    capitalized and small words stay lowercase after the first; nothing is lowered.
    `num_conversions` -> `Num Conversions`, `GMV_USD` -> `GMV USD`."""
    return " ".join(
        word if i and word in _SMALL_WORDS else word[:1].upper() + word[1:]
        for i, word in enumerate(column.replace("_", " ").split(" "))
    )


def title_case(text: str) -> str:
    """`"day"` -> `"Day"` for library tokens such as `date_cadence`; lowers first,
    so never for a caller's label."""
    return " ".join(
        w
        if i and w in _SMALL_WORDS
        else "-".join(p[:1].upper() + p[1:] for p in w.split("-"))
        for i, w in enumerate(text.lower().split(" "))
    )


def join(*parts: str) -> str:
    """The non-empty `parts` joined with " · "."""
    return " · ".join(p for p in parts if p)


def num(value: float, fmt: str) -> str:
    """`value` formatted with `fmt`, with a true minus sign."""
    return format(value, fmt).replace("-", MINUS)


def interval(lower: float, upper: float, fmt: str) -> str:
    """`[lo, hi]`, or `(−∞, hi]` / `[lo, +∞)` for a one-sided interval."""
    return format_ci_interval(lower, upper, fmt, open_ends=("-∞", "+∞")).replace(
        "-", MINUS
    )


def period(date_cadence: str, n: int = 1) -> str:
    """`Day` / `Days` (`Week`, `Month`, `Year`) from `date_cadence`."""
    name = title_case(date_cadence)
    return name if n == 1 else f"{name}s"


def rolling_suffix(rolling_window: int, date_cadence: str, w: Mapping[str, str]) -> str:
    """` (7-Day Rolling Average)` for a window over one period, else nothing."""
    if rolling_window <= 1:
        return ""
    return f" ({rolling_window}-{period(date_cadence)} {w['rolling_average']})"


def panel(n_treated: int, n_donors: int, w: Mapping[str, str]) -> str:
    """`2 Treated Units & 23 Donor Units`."""
    treated = w["treated_unit" if n_treated == 1 else "treated_units"]
    donors = w["donor_unit" if n_donors == 1 else "donor_units"]
    return f"{n_treated:,} {treated} & {n_donors:,} {donors}"


def counts(
    n_treated: int,
    n_donors: int,
    covariates: bool,
    normalized: bool,
    w: Mapping[str, str],
    aggregation: str | None = None,
) -> str:
    """`2 Treated Units & 23 Donor Units · No Covariates`; `aggregation` names how
    the treated units were collapsed: `2 Treated Units (Mean) & ...`."""
    treated = w["treated_unit" if n_treated == 1 else "treated_units"]
    if aggregation is not None:
        treated += f" ({w[aggregation]})"
    donors = w["donor_unit" if n_donors == 1 else "donor_units"]
    return join(
        f"{n_treated:,} {treated} & {n_donors:,} {donors}",
        w["with_covariates" if covariates else "no_covariates"],
        w["normalized_data"] if normalized else "",
    )


def split_method(method: str | None) -> tuple[str, str]:
    """`"GSDID on 2 Treated Units & 23 Donor Units · No Covariates"` ->
    `("GSDID", "2 Treated Units & 23 Donor Units · No Covariates")`. A method
    without an `" on "` part is both the estimator and the detail."""
    short, sep, detail = (method or "").partition(" on ")
    if sep and short.strip():
        return short.strip(), detail.strip()
    return (method or "").strip(), method or ""


def estimates_prefix(estimates_type: str, w: Mapping[str, str]) -> str:
    """`Backdating · ` for backdating figures; main figures carry no tag."""
    if estimates_type in ("", "main"):
        return ""
    if estimates_type == "backdating":
        return f"{w['backdating']} · "
    return f"{title_case(estimates_type)} · "


def head(prefix: str, short: str, text: str) -> str:
    """`Backdating · GSDID: text`, without the estimator when there is none."""
    return f"{prefix}{short}: {text}" if short else f"{prefix}{text}"


def ci_bounds(cis: pd.DataFrame, row: str) -> tuple[float, float]:
    series = cis.loc[row]
    lower = series.loc[lambda x: x.index.str.contains("Lower")].values[0]
    upper = series.loc[lambda x: x.index.str.contains("Upper")].values[0]
    return float(lower), float(upper)


def _ci_label(
    cis: pd.DataFrame, confidence_level: float | None, w: Mapping[str, str]
) -> str:
    # Sidedness is read from the column label, not `isinf`: a two-sided placebo
    # inversion also reports `+/-inf` when the rank test cannot reject at any `tau0`.
    one_sided = any("one-sided" in str(name) for name in cis.columns)
    label = f"{w['one_sided']} {w['ci']}" if one_sided else w["ci"]
    if confidence_level is None:
        return label
    return f"{confidence_level * 100:.4g}% {label}"


def _readout(
    effects: pd.DataFrame,
    cis: pd.DataFrame | None,
    row: str,
    fmt: str,
    unit: str,
    confidence_level: float | None,
    w: Mapping[str, str],
) -> str:
    text = f"{num(float(effects.loc[row].values[0]), fmt)}{unit}"
    if cis is None:
        return text
    bounds = ci_bounds(cis, row)
    if np.isnan(bounds).any():
        return text
    return join(text, f"{_ci_label(cis, confidence_level, w)} {interval(*bounds, fmt)}")


def effect_text(
    effects: pd.DataFrame,
    cis: pd.DataFrame | None,
    confidence_level: float | None,
    decimals: int,
    date_cadence: str,
    w: Mapping[str, str],
) -> tuple[str, str]:
    """The title's effect and the subtitle's effect line, never repeating a number.

    The title carries the relative effect (`−10.94% · 95% CI [−11.97%, −9.91%]`) and
    the line the average (`Average Effect: −91.47 per Day · 95% CI [...]`). When the
    relative effect is undefined (a non-positive counterfactual mean) the title
    carries the average and the line is empty."""
    if cis is not None and cis.empty:
        cis = None  # A fit without inference stores an empty frame.
    per = f" {w['per']} {period(date_cadence)}"
    average = _readout(
        effects, cis, AVERAGE_EFFECT, f"+,.{decimals}f", per, confidence_level, w
    )
    relative = [float(effects.loc[RELATIVE_EFFECT].values[0])]
    if cis is not None:
        relative += ci_bounds(cis, RELATIVE_EFFECT)
    if np.isnan(relative).any():
        return average, ""
    title = _readout(
        effects, cis, RELATIVE_EFFECT, f"+.{decimals}%", "", confidence_level, w
    )
    return title, f"{w['average_effect']}: {average}"


def gap_caption(
    gap: pd.Series,
    pred: pd.Series,
    treatment_ds: pd.Timestamp,
    decimals: int,
    date_cadence: str,
    w: Mapping[str, str],
) -> str:
    """`Total −1,280.58 Over 14 Days → Average −91.47 per Day → −10.94% of
    Counterfactual Mean 836.23`, how the post-period gap becomes the estimate."""
    post = gap.index >= treatment_ds
    if not post.any():
        return ""
    n = int(post.sum())
    total, average = float(gap[post].sum()), float(gap[post].mean())
    cf_mean = float(pred[post].mean())
    signed = f"+,.{decimals}f"
    caption = (
        f"{w['total']} {num(total, signed)} {w['over']} {n} {period(date_cadence, n)}"
        f" → {w['average']} {num(average, signed)} {w['per']} {period(date_cadence)}"
    )
    if cf_mean > 0:
        caption += (
            f" → {num(average / cf_mean, f'+.{decimals}%')} {w['of']} "
            f"{w['counterfactual']} {w['mean']} {num(cf_mean, f',.{decimals}f')}"
        )
    return caption


def effects_name_text(effects_name: str, w: Mapping[str, str], plural: bool) -> str:
    """`Relative Effect(s)` from the effects-table row name, through the table."""
    key = _EFFECT_KEYS.get(effects_name)
    if key is None:
        return f"{effects_name}s" if plural else effects_name
    return w[f"{key}s" if plural else key]


def weight_floor(decimals: int) -> str:
    """`≥ 0.0001` for `decimals=4`."""
    return f"≥ {10.0**-decimals:.{decimals}f}"


def placebo_title(
    short: str, w: Mapping[str, str], treated_label: str | None, rank: str = ""
) -> str:
    """`GSDID Placebo Check`, or `... : Treated Unit Ranks 3 of 23` when ranked."""
    base = f"{short} {w['placebo_check']}".strip()
    return f"{base}: {treated_label} {w['ranks']} {rank}" if rank else base


def placebo_subtitle(detail: str, w: Mapping[str, str]) -> str:
    """`Each Donor Treated in Turn · 1 Treated Unit & 22 Donor Units · No Covariates`."""
    return join(f"{w['each']} {w['donor']} {w['treated_in_turn']}", detail)


def placebo_effects_title(short: str, effects_name: str, w: Mapping[str, str]) -> str:
    """`GSDID Placebo Relative Effects by Donor`."""
    return (
        f"{short} {w['placebo']} {effects_name_text(effects_name, w, True)} "
        f"{w['by']} {w['donor']}"
    ).strip()


def placebo_effects_subtitle(
    n_weighted: int, n_donors: int, n_outliers: int, decimals: int, w: Mapping[str, str]
) -> str:
    """`Donors by Weight · 5 of 22 Weighted (≥ 0.0001) · Band: Mean ± 2 Standard
    Deviations · 1 Outlier Labeled`."""
    labeled = w["outlier_labeled" if n_outliers == 1 else "outliers_labeled"]
    return join(
        f"{w['donors']} {w['by']} {w['weight']}",
        f"{n_weighted} {w['of']} {n_donors} {w['weighted']} ({weight_floor(decimals)})",
        f"{w['band']}: {w['band_width']}",
        f"{n_outliers} {labeled}",
    )


def donor_trends_title(short: str, n_shown: int, w: Mapping[str, str]) -> str:
    """`GSDID: Top 5 Donors by Weight`."""
    return head(
        "", short, f"{w['top']} {n_shown} {w['donors']} {w['by']} {w['weight']}"
    )


def event_subtitle(detail: str, has_ci: bool, w: Mapping[str, str]) -> str:
    """The counts line, plus `· Point Estimates Only` without intervals."""
    return join(detail, "" if has_ci else w["point_estimates_only"])


def event_y_title(
    outcome_label: str, confidence_level: float | None, w: Mapping[str, str]
) -> str:
    """`Effect on Conversions (95% CI)`."""
    ci = f" ({confidence_level * 100:.4g}% {w['ci']})" if confidence_level else ""
    return f"{w['effect_on']} {outcome_label}{ci}"


def event_hover(
    y: float,
    lo: float,
    hi: float,
    nobs: float | None,
    decimals: int,
    w: Mapping[str, str],
) -> str:
    """`−0.12 [−0.30, 0.05]<br>Observations: 1,234`."""
    fmt = f",.{decimals}f"
    text = num(y, fmt)
    if pd.notna(lo) and pd.notna(hi):
        text += f" {interval(lo, hi, fmt)}"
    if nobs is not None and pd.notna(nobs):
        text += f"<br>{w['observations']}: {nobs:,.0f}"
    return text
