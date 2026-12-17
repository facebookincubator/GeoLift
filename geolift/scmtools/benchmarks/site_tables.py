# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Rebuild the Benchmarks page's results tables from ``results/``.

    site_tables RESULTS_DIR OUT_CSV

RESULTS_DIR is a ``results/`` folder: this package's, or a ``rescore`` output with the
same folders. Its ``no_library_designs/cells.csv(.gz)`` holds the GeoLift (``canonical``)
and Triple Whale (``tw_sim_v3_neutral``) simulations, and ``library_designs/geox/``
the GeoX simulations with GeoX's own designs (``geox_designed``); ``geox_neutral`` is not
on the page. OUT_CSV gets one row per tab, statistic and method, with every value the
table shows.

Tabs: one per study (``canonical``, ``tw``, ``geox``, the page's order) and ``all``. Statistics: the
``median`` or the ``mean`` over each study's cells.

Study tabs: each method's median (or mean) over the cells where it has a value of
coverage, interval score, CI width, RMSE and absolute bias (each cell's bias without its
sign), at every effect size; the false positive rate (``size``) over the no-effect cells
only. Values are in the cells files' units: fractions of lift, and the raw interval
score.

All: each study a third. Interval score, CI width, RMSE and absolute bias are each
method's study median (or mean) over GeoLift-Legacy's, both over the cells where both
have a value, combined across the studies by their geometric mean (Fleming & Wallace,
1986). Coverage and false positive rate are the average over the studies of each study's
value minus its nominal or target, in fractions: 0.90 and 0.10 on GeoX, 0.95 and 0.05
elsewhere. A value missing in any study leaves the All value empty.

Shown: each value as the table prints it, rounded half away from zero: on the study
tabs, coverage and false positive rate in percent to one decimal (coverage above 99% as
">99%"), interval score to two decimals (times 100 on GeoX), and CI width, RMSE and
absolute bias in percentage points to one decimal (two on GeoX); on All, ratios to two
decimals and points to one.

Better than Legacy: how many of the six columns where both have a value a method beats
GeoLift-Legacy in, comparing the rounded values the table shows (coverage above 99%
compares at one decimal): higher coverage, lower values in the other five; ties don't
count. On the study tabs each method's values cover only its own cells with a value,
GeoLift-Legacy's every cell.

Gray: a study value is gray when more than half of the method's cells with a value have
more than 5% of fits without an interval, and GeoX (TBR) is gray outside the GeoX
study, whose tests it didn't design; a method gray in any study is gray on All. Large:
the All ratios of 2 or more, before rounding, that are not gray (the table's dagger).

Rows run in the table's default order within each tab, statistic and group: Better than
Legacy, then RMSE, then coverage.
"""

from __future__ import annotations

import argparse
import csv
import gzip
import logging
import math
import os
import statistics
from collections.abc import Callable, Mapping
from decimal import Decimal, ROUND_HALF_UP

logger: logging.Logger = logging.getLogger(__name__)

# results/ folder -> the page's studies in it, suite -> tab
FOLDERS: dict[str, dict[str, str]] = {
    "no_library_designs": {"canonical": "canonical", "tw_sim_v3_neutral": "tw"},
    "library_designs/geox": {"geox_designed": "geox"},
}
TABS: tuple[str, ...] = ("canonical", "tw", "geox")
ALPHA: dict[str, float] = {"canonical": 0.05, "tw": 0.05, "geox": 0.10}
STATS: dict[str, Callable[[list[float]], float]] = {
    "median": statistics.median,
    "mean": statistics.mean,
}
LEGACY = "GeoLift-Legacy"
# results/ method -> the table's name and group, in the table's group order
METHODS: dict[str, tuple[str, str]] = {
    "CV_rolling": ("CV-Rolling", "GeoLift"),
    "CV_fission": ("CV-Fission", "GeoLift"),
    "SC": ("SC", "GeoLift"),
    "ASC": ("ASC", "GeoLift"),
    "SDID_noTW": ("SDID", "GeoLift"),
    "SDID": ("SDID-TW", "GeoLift"),
    "GSDID_noTW": ("GSDID", "GeoLift"),
    "GSDID": ("GSDID-TW", "GeoLift"),
    LEGACY: ("GeoLift-Legacy", "GeoLift-Legacy"),
    "MeridianGeoX": ("GeoX (TBR)", "Other tools"),
    "CausalPy": ("CausalPy", "Other tools"),
    "GoogleMM": ("Google Matched Markets", "Other tools"),
    "CausalImpact": ("CausalImpact", "Other tools"),
    "FectGsynth": ("fect (generalized SC)", "Other tools"),
    "DiffDiffSDID_placebo": ("diff-diff SDID (placebo)", "Other tools"),
    "DiffDiffSDID_bootstrap": ("diff-diff SDID (bootstrap)", "Other tools"),
    "AzcausalSDID_placebo": ("azcausal SDID (placebo)", "Other tools"),
    "AzcausalSDID_jackknife": ("azcausal SDID (jackknife)", "Other tools"),
    "AzcausalASDID_placebo": ("azcausal ASDID (placebo)", "Other tools"),
    "AzcausalASDID_jackknife": ("azcausal ASDID (jackknife)", "Other tools"),
}
GROUPS: tuple[str, ...] = ("GeoLift", "GeoLift-Legacy", "Other tools")
# methods gray in the studies whose tests they didn't design
OFF_DESIGN: dict[str, tuple[str, ...]] = {"MeridianGeoX": ("canonical", "tw")}
# the table's columns: name, cells column, and whether All shows a ratio to GeoLift-Legacy
COLUMNS: tuple[tuple[str, str, bool], ...] = (
    ("coverage", "coverage", False),
    ("interval_score", "interval_score", True),
    ("ci_width", "mean_width", True),
    ("rmse", "rmse", True),
    ("abs_bias", "bias", True),
    ("false_positive_rate", "size", False),
)
REQUIRED: tuple[str, ...] = (
    "suite",
    "method",
    "cell_id",
    "effect",
    "applicable",
    "failure_rate",
    *dict.fromkeys(key for _, key, _ in COLUMNS),
)
FAILURE_RATE = 0.05
LARGE = 2.0

Cells = dict[str, dict[str, str]]  # cell_id -> cells.csv row
Stat = Callable[[list[float]], float]


def number(value: str | None) -> float | None:
    """A finite float, or None for an empty or non-finite entry."""
    if value is None or value == "":
        return None
    x = float(value)
    return x if math.isfinite(x) else None


def cells_path(results_dir: str, folder: str) -> str:
    for name in ("cells.csv.gz", "cells.csv"):
        path = os.path.join(results_dir, folder, name)
        if os.path.exists(path):
            return path
    raise SystemExit(
        f"no cells.csv.gz or cells.csv in {os.path.join(results_dir, folder)}"
    )


def _rows(path: str) -> tuple[list[str], list[dict[str, str]]]:
    if path.endswith(".gz"):
        with gzip.open(path, "rt", encoding="utf-8", newline="") as f:
            reader = csv.DictReader(f)
            return list(reader.fieldnames or []), list(reader)
    with open(path, encoding="utf-8", newline="") as f:
        reader = csv.DictReader(f)
        return list(reader.fieldnames or []), list(reader)


def read(results_dir: str) -> dict[tuple[str, str], Cells]:
    """(tab, method) -> cell_id -> row, for the page's studies, from both folders."""
    cells: dict[tuple[str, str], Cells] = {}
    for folder, suites in FOLDERS.items():
        path = cells_path(results_dir, folder)
        fields, rows = _rows(path)
        missing = [c for c in REQUIRED if c not in fields]
        if missing:
            raise SystemExit(f"{path} lacks columns: {', '.join(missing)}")
        for row in rows:
            if row["applicable"] != "True" or row["suite"] not in suites:
                continue
            by_cell = cells.setdefault((suites[row["suite"]], row["method"]), {})
            if row["cell_id"] in by_cell:
                raise SystemExit(
                    f"{path}: {row['suite']} {row['method']} {row['cell_id']} twice"
                )
            by_cell[row["cell_id"]] = row
    return cells


def check(
    cells: Mapping[tuple[str, str], Cells], methods: Mapping[str, object]
) -> None:
    """Every study holds every method, each on GeoLift-Legacy's cells."""
    for tab in TABS:
        ref = cells.get((tab, LEGACY))
        if not ref:
            raise ValueError(f"no {LEGACY} cells in the {tab} study")
        for m in methods:
            mine = cells.get((tab, m))
            if not mine:
                raise ValueError(f"no {m} cells in the {tab} study")
            if set(mine) != set(ref):
                raise ValueError(
                    f"{m}'s cells in the {tab} study differ from {LEGACY}'s"
                )


def cell_value(row: Mapping[str, str], column: str, key: str) -> float | None:
    """One cell's value in a column, or None where the cell doesn't count."""
    if column == "false_positive_rate" and number(row["effect"]) != 0:
        return None
    x = number(row[key])
    return abs(x) if column == "abs_bias" and x is not None else x


def study_value(
    cells: Cells, column: str, key: str, stat: Stat
) -> tuple[float | None, int]:
    values = [
        v for v in (cell_value(r, column, key) for r in cells.values()) if v is not None
    ]
    return (stat(values) if values else None), len(values)


def log_ratio(
    mine: Cells, ref: Cells, column: str, key: str, stat: Stat, where: str
) -> float | None:
    """log of a method's study median (or mean) over GeoLift-Legacy's, both over the
    cells where both have a value."""
    pairs = [
        (cell_value(mine[c], column, key), cell_value(ref[c], column, key))
        for c in mine
    ]
    both = [(a, b) for a, b in pairs if a is not None and b is not None]
    if not both:
        return None
    a, b = stat([p[0] for p in both]), stat([p[1] for p in both])
    if a <= 0 or b <= 0:
        raise ValueError(f"{where}: a ratio needs positive values, got {a} over {b}")
    return math.log(a / b)


def is_gray(cells: Cells) -> bool:
    valued = [
        r
        for r in cells.values()
        if number(r["rmse"]) is not None or number(r["coverage"]) is not None
    ]
    failing = sum((number(r["failure_rate"]) or 0.0) > FAILURE_RATE for r in valued)
    return bool(valued) and failing > len(valued) / 2


def round_half_up(x: float, digits: int, scale: int = 1) -> float:
    """x * scale to ``digits`` decimals, half away from zero, after reading x to 12
    significant digits so float noise doesn't split a written tie."""
    d = Decimal(format(x, ".12g")) * scale
    return float(d.quantize(Decimal(1).scaleb(-digits), rounding=ROUND_HALF_UP))


def signed(x: float, digits: int, suffix: str) -> tuple[str, float]:
    text = f"{x:+.{digits}f}"
    if float(text) == 0:
        text = f"{0:.{digits}f}"
    return text.replace("-", "−") + suffix, float(text)


def shown(tab: str, column: str, value: float | None) -> tuple[str, float | None]:
    """The text the table shows, and the rounded number Better than Legacy compares."""
    if value is None:
        return "—", None
    if tab == "all":
        if column in ("coverage", "false_positive_rate"):
            return signed(round_half_up(value, 1, 100), 1, " pts")
        r = round_half_up(value, 2)
        return f"{r:.2f}×", r
    if column == "interval_score":
        r = round_half_up(value, 2, 100 if tab == "geox" else 1)
        return f"{r:.2f}", r
    if column in ("ci_width", "rmse", "abs_bias"):
        digits = 2 if tab == "geox" else 1
        r = round_half_up(value, digits, 100)
        return f"{r:.{digits}f} pp", r
    r = round_half_up(value, 1, 100)
    return (">99%" if column == "coverage" and value > 0.99 else f"{r:.1f}%"), r


def compared(column: str, rounded: float | None) -> float | None:
    """The rounded value as a score to make small: minus coverage, the others as shown."""
    if rounded is None:
        return None
    return -rounded if column == "coverage" else rounded


def tab_values(
    cells: Mapping[tuple[str, str], Cells],
    methods: Mapping[str, object],
    tab: str,
    stat: Stat,
) -> dict[str, dict[str, tuple[float | None, int | None]]]:
    """method -> column -> (value, cells behind it; None on All)."""
    out: dict[str, dict[str, tuple[float | None, int | None]]] = {}
    for m in methods:
        out[m] = {}
        for column, key, ratio in COLUMNS:
            if tab != "all":
                out[m][column] = study_value(cells[tab, m], column, key, stat)
                continue
            parts: list[float | None] = []
            for study in TABS:
                if ratio:
                    where = f"{study} {m} {column}"
                    parts.append(
                        log_ratio(
                            cells[study, m],
                            cells[study, LEGACY],
                            column,
                            key,
                            stat,
                            where,
                        )
                    )
                else:
                    v, _ = study_value(cells[study, m], column, key, stat)
                    target = 1 - ALPHA[study] if column == "coverage" else ALPHA[study]
                    parts.append(None if v is None else v - target)
            if any(p is None for p in parts):
                out[m][column] = (None, None)
                continue
            mean = sum(p for p in parts if p is not None) / len(parts)
            out[m][column] = (math.exp(mean) if ratio else mean, None)
    return out


Values = dict[
    str, dict[str, tuple[float | None, int | None]]
]  # method -> column -> (value, cells)
Texts = dict[
    str, dict[str, tuple[str, float | None]]
]  # method -> column -> (shown, rounded)


def method_row(
    tab: str,
    statistic: str,
    m: str,
    name_group: tuple[str, str],
    values: Values,
    texts: Texts,
    gray: bool,
) -> tuple[tuple[float, float, float], dict[str, object]]:
    """One method's row, and its place within its group: Better than Legacy, then
    RMSE, then coverage."""
    name, group = name_group
    scores = [
        (compared(c, texts[m][c][1]), compared(c, texts[LEGACY][c][1]))
        for c, _, _ in COLUMNS
    ]
    both = [(a, b) for a, b in scores if a is not None and b is not None]
    wins = sum(a < b - 1e-9 for a, b in both)
    row: dict[str, object] = {
        "tab": tab,
        "statistic": statistic,
        "group": group,
        "method": name,
    }
    for column, _, _ in COLUMNS:
        value, n = values[m][column]
        row[column] = value
        row[f"{column}_shown"] = texts[m][column][0]
        row[f"{column}_cells"] = n
    row["better_wins"] = None if m == LEGACY else wins
    row["better_compared"] = None if m == LEGACY else len(both)
    row["better_than_legacy"] = "ref" if m == LEGACY else f"{wins}/{len(both)}"
    row["gray"] = gray
    row["large"] = ",".join(
        c
        for c, _, ratio in COLUMNS
        if tab == "all" and ratio and not gray and (values[m][c][0] or 0.0) >= LARGE
    )
    rmse = compared("rmse", texts[m]["rmse"][1])
    cov = compared("coverage", texts[m]["coverage"][1])
    order = (
        -wins / len(both) if m != LEGACY and both else math.inf,
        math.inf if rmse is None else rmse,
        math.inf if cov is None else cov,
    )
    return order, row


def tables(
    cells: Mapping[tuple[str, str], Cells],
    methods: Mapping[str, tuple[str, str]] = METHODS,
) -> list[dict[str, object]]:
    """Every row of the page's tables, in the table's order."""
    check(cells, methods)
    gray = {
        (t, m): is_gray(cells[t, m]) or t in OFF_DESIGN.get(m, ())
        for t in TABS
        for m in methods
    }
    for m in methods:
        gray["all", m] = any(gray[t, m] for t in TABS)
    ranked: list[tuple[tuple[float, ...], dict[str, object]]] = []
    for t_i, tab in enumerate((*TABS, "all")):
        for s_i, (statistic, stat) in enumerate(STATS.items()):
            values = tab_values(cells, methods, tab, stat)
            texts = {
                m: {c: shown(tab, c, values[m][c][0]) for c, _, _ in COLUMNS}
                for m in methods
            }
            for m, name_group in methods.items():
                order, row = method_row(
                    tab, statistic, m, name_group, values, texts, gray[tab, m]
                )
                ranked.append(((t_i, s_i, GROUPS.index(name_group[1]), *order), row))
    ranked.sort(key=lambda kr: kr[0])
    return [row for _, row in ranked]


def write(rows: list[dict[str, object]], out: str) -> None:
    with open(out, "w", newline="", encoding="utf-8") as f:
        writer = csv.DictWriter(f, fieldnames=list(rows[0]))
        writer.writeheader()
        for row in rows:
            writer.writerow({k: "" if v is None else v for k, v in row.items()})


def main(argv: list[str] | None = None) -> None:
    p = argparse.ArgumentParser(
        description="Rebuild the Benchmarks page's results tables from a results/ folder"
    )
    p.add_argument(
        "results_dir",
        help="a results/ folder with "
        + " and ".join(f"{f}/cells.csv.gz" for f in FOLDERS),
    )
    p.add_argument(
        "out", help="the CSV to write, one row per tab, statistic and method"
    )
    args = p.parse_args(argv)
    logging.basicConfig(level=logging.INFO, format="%(message)s")
    rows = tables(read(args.results_dir))
    write(rows, args.out)
    logger.info("wrote %d rows to %s", len(rows), args.out)


if __name__ == "__main__":
    main()
