# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Reporting and presentation.

Turns the per-cell scorecard into the three main artifacts plus the supplement:
  1. Summary table   -- per method x scenario: worst-cell RMSE and interval score
                        (median +/- IQR), and the size-violation count.
  2. Size table      -- every shape cell at tau=0, with its false lifts and false
                        drops and the gate flag.
  3. Power curves    -- per (method, scenario, shape): tau vs. power and the
                        wrong-sign rate (long CSV for external plotting) plus the
                        interpolated MDE80 for lifts and for drops.
Supplement: the full per-cell scorecard CSV and the performance-profile ratios.

Plots are rendered externally from the CSVs (the suite stays plotting-dependency-free
so the core lifts out cleanly). Serialization goes through ``csv`` -- never
hand-built rows. Estimator-agnostic: numpy / stdlib only.
"""

from __future__ import annotations

import csv
import os
from dataclasses import asdict, fields
from typing import Any, get_args, get_type_hints

import numpy as np

from .scoring import (
    attach_size,
    CellScore,
    mde80,
    size_gate_critical_count,
    size_violation,
)


def _write_csv(path: str, cols: list[str], rows: list[list[object]]) -> None:
    with open(path, "w", newline="") as f:
        w = csv.writer(f)
        w.writerow(cols)
        w.writerows(rows)


def _fmt(v: object, nd: int = 3) -> str:
    return "-" if v is None else (f"{v:.{nd}f}" if isinstance(v, float) else str(v))


def _reject_count(s: CellScore) -> int | None:
    """This cell's null-rejection COUNT (``size`` is over the full ``n``); the size
    gate compares counts, not the float rate, to avoid a boundary rounding tie."""
    return None if s.size is None else round(s.size * s.n)


# --------------------------------------------------------------------------- #
# Supplement: full per-cell scorecard
# --------------------------------------------------------------------------- #
def scorecard_cols() -> list[str]:
    """Column order for the per-cell scorecard (the ``CellScore`` fields)."""
    return [f.name for f in fields(CellScore)]


def scorecard_row(s: CellScore) -> list[object]:
    """One scorecard row for ``s`` (matches ``scorecard_cols`` order). Used both by
    the final write and by the runner's per-cell incremental flush."""
    d = asdict(s)
    return [d[c] for c in scorecard_cols()]


def parse_scorecard_row(row: list[str]) -> CellScore:
    """Inverse of ``scorecard_row`` for a row read back from the CSV (blank = None).
    The runner uses it to rebuild the cells an earlier launch flushed on resume."""
    hints = get_type_hints(CellScore)
    return CellScore(
        **{c: _parse(v, hints[c]) for c, v in zip(scorecard_cols(), row, strict=True)}
    )


def _parse(text: str, hint: Any) -> Any:
    args = get_args(hint)  # `float | None` -> (float, NoneType)
    if args:
        if text == "":
            return None
        hint = args[0]
    return text == "True" if hint is bool else hint(text)


def write_scorecard(path: str, scores: list[CellScore]) -> None:
    """The per-cell scorecard -- the source of truth (one row per method x cell)."""
    _write_csv(path, scorecard_cols(), [scorecard_row(s) for s in scores])


# --------------------------------------------------------------------------- #
# Artifact 1: summary table (does it pass?)
# --------------------------------------------------------------------------- #
def summary_rows(
    scores: list[CellScore], critical_count: int | None
) -> list[list[object]]:
    """Per (method, scenario): worst-cell RMSE and interval score, their median and
    IQR across the scenario's cells, and the count of null-cell size violations."""
    groups: dict[tuple[str, str], list[CellScore]] = {}
    for s in scores:
        groups.setdefault((s.method, s.scenario), []).append(s)
    rows: list[list[object]] = []
    for (method, scenario), cs in sorted(groups.items()):
        rmses = [c.rmse for c in cs if c.rmse is not None]
        iss = [c.interval_score for c in cs if c.interval_score is not None]
        violations = sum(
            1
            for c in cs
            if c.effect == 0.0 and size_violation(_reject_count(c), critical_count)
        )
        rows.append(
            [
                method,
                scenario,
                max(rmses) if rmses else None,  # worst (highest) cell
                _median(rmses),
                _iqr(rmses),
                max(iss) if iss else None,
                _median(iss),
                _iqr(iss),
                violations,
            ]
        )
    return rows


_SUMMARY_COLS = [
    "method",
    "scenario",
    "worst_rmse",
    "median_rmse",
    "iqr_rmse",
    "worst_is",
    "median_is",
    "iqr_is",
    "size_violations",
]


def _median(xs: list[float]) -> float | None:
    return float(np.median(xs)) if xs else None


def _iqr(xs: list[float]) -> float | None:
    return float(np.percentile(xs, 75) - np.percentile(xs, 25)) if xs else None


# --------------------------------------------------------------------------- #
# Artifact 2: size table (guardrail)
# --------------------------------------------------------------------------- #
_SIZE_COLS = [
    "method",
    "scenario",
    "shape",
    "size",
    "mc_se",
    "false_lift_rate",
    "false_drop_rate",
    "bound",
    "violation",
]


def size_rows(
    scores: list[CellScore], critical_count: int | None, n_reps: int
) -> list[list[object]]:
    """Every shape cell at tau=0, with its size split into false lifts and false drops,
    flagged when its null-rejection COUNT reaches the exact-binomial gate. The ``bound`` column reports the equivalent rate threshold
    (k*/R) for readability against ``size``, but the flag is computed on counts."""
    bound = critical_count / n_reps if critical_count is not None and n_reps else None
    rows: list[list[object]] = []
    for s in scores:
        if s.effect != 0.0:
            continue
        rows.append(
            [
                s.method,
                s.scenario,
                s.shape_label,
                s.size,
                s.mc_se_size,
                s.false_lift_rate,
                s.false_drop_rate,
                round(bound, 4) if bound is not None else None,
                size_violation(_reject_count(s), critical_count),
            ]
        )
    return rows


# --------------------------------------------------------------------------- #
# Artifact 3: power curves + MDE80 (detection)
# --------------------------------------------------------------------------- #
_POWER_COLS = [
    "method",
    "scenario",
    "shape",
    "effect",
    "power",
    "mc_se",
    "wrong_sign_rate",
]
_MDE_COLS = ["method", "scenario", "shape", "mde80_lift", "mde80_drop"]


def power_rows(scores: list[CellScore]) -> list[list[object]]:
    """Long tau-vs-power rows for the power-curve panels (one per method/scenario/
    shape/effect; at tau=0 the power is the size), with the wrong-sign rate: the
    share of replications whose interval lies on the side of 0 opposite the effect
    (empty at tau=0)."""
    rows: list[list[object]] = []
    for s in sorted(
        scores, key=lambda c: (c.method, c.scenario, c.shape_label, c.effect)
    ):
        rows.append(
            [
                s.method,
                s.scenario,
                s.shape_label,
                s.effect,
                s.power,
                s.mc_se_power,
                s.wrong_sign_rate,
            ]
        )
    return rows


def mde_rows(scores: list[CellScore]) -> list[list[object]]:
    """Interpolated MDE80 per (method, scenario, shape), for lifts and for drops: the
    smallest lift, and the smallest drop as a negative effect, reaching 80% power, each
    from the no-effect cell and the cells on its side of 0. None when that side never
    reaches 80% or has no cells."""
    lifts: dict[tuple[str, str, str], list[tuple[float, float]]] = {}
    drops: dict[tuple[str, str, str], list[tuple[float, float]]] = {}
    for s in scores:
        if s.power is None:
            continue
        key = (s.method, s.scenario, s.shape_label)
        lifts.setdefault(key, [])
        drops.setdefault(key, [])
        if s.effect >= 0.0:
            lifts[key].append((s.effect, s.power))
        if s.effect <= 0.0:
            drops[key].append((-s.effect, s.power))
    rows: list[list[object]] = []
    for key in sorted(lifts):
        drop = mde80(drops[key]) if any(e > 0.0 for e, _ in drops[key]) else None
        lift = mde80(lifts[key]) if any(e > 0.0 for e, _ in lifts[key]) else None
        rows.append([*key, lift, None if drop is None else -drop])
    return rows


# --------------------------------------------------------------------------- #
# Supplement: performance-profile ratios (Dolan & More 2002)
# --------------------------------------------------------------------------- #
_PROFILE_COLS = ["method", "cell", "metric", "value", "best", "ratio"]


def profile_rows(scores: list[CellScore]) -> list[list[object]]:
    """Per-cell performance ratio (value / best-across-methods) for each primary --
    the raw input to a performance profile."""
    rows: list[list[object]] = []
    for metric in ("rmse", "interval_score"):
        by_cell: dict[tuple[str, str, float], list[tuple[str, float]]] = {}
        for s in scores:
            v = getattr(s, metric)
            if v is not None:
                by_cell.setdefault((s.scenario, s.shape_label, s.effect), []).append(
                    (s.method, v)
                )
        for (scenario, shape, effect), vals in by_cell.items():
            best = min(v for _, v in vals)
            cell = f"{scenario}/{shape}/tau{effect:g}"
            for method, v in vals:
                ratio = v / best if best > 0 else None
                rows.append([method, cell, metric, v, best, ratio])
    return rows


# --------------------------------------------------------------------------- #
# Orchestration
# --------------------------------------------------------------------------- #
def print_summary(rows: list[list[object]]) -> None:
    hdr = (
        f"{'method':<10} {'scen':<5} {'worstRMSE':>10} {'medRMSE':>8} {'iqrRMSE':>8} "
        f"{'worstIS':>9} {'medIS':>8} {'iqrIS':>8} {'sizeViol':>8}"
    )
    print(hdr)
    print("-" * len(hdr))
    for r in rows:
        print(
            f"{str(r[0]):<10} {str(r[1]):<5} {_fmt(r[2]):>10} {_fmt(r[3]):>8} "
            f"{_fmt(r[4]):>8} {_fmt(r[5]):>9} {_fmt(r[6]):>8} {_fmt(r[7]):>8} "
            f"{str(r[8]):>8}"
        )


def write_all(
    out_dir: str,
    scores: list[CellScore],
    *,
    alpha: float,
    n_reps: int,
    n_tests: int,
) -> dict[str, str]:
    """Write the scorecard + all artifacts to ``out_dir``; print the summary table.
    ``size`` is re-attached from the effect-0 cells first, so merged and resumed
    score sets carry it too. Returns the map of artifact name -> path."""
    os.makedirs(out_dir, exist_ok=True)
    scores = attach_size(scores)
    # No tau=0 cells (e.g. --effects without 0) -> no size gate; skip it rather than
    # error (size_gate_critical_count raises on n_tests<=0). size_violation is None-safe.
    crit = size_gate_critical_count(alpha, n_reps, n_tests) if n_tests > 0 else None
    paths = {
        "scorecard": os.path.join(out_dir, "scorecard.csv"),
        "summary": os.path.join(out_dir, "summary.csv"),
        "size": os.path.join(out_dir, "size_table.csv"),
        "power": os.path.join(out_dir, "power_curves.csv"),
        "mde": os.path.join(out_dir, "mde80.csv"),
        "profile": os.path.join(out_dir, "performance_profile.csv"),
    }
    write_scorecard(paths["scorecard"], scores)
    summary = summary_rows(scores, crit)
    _write_csv(paths["summary"], _SUMMARY_COLS, summary)
    _write_csv(paths["size"], _SIZE_COLS, size_rows(scores, crit, n_reps))
    _write_csv(paths["power"], _POWER_COLS, power_rows(scores))
    _write_csv(paths["mde"], _MDE_COLS, mde_rows(scores))
    _write_csv(paths["profile"], _PROFILE_COLS, profile_rows(scores))
    if crit is None:
        print("\nsize gate skipped: no tau=0 cells (C=0)\n")
    else:
        print(
            f"\nsize gate (alpha={alpha}, R={n_reps}, C={n_tests}): "
            f"k*={crit}, rate={crit / n_reps:.4f}\n"
        )
    print_summary(summary)
    return paths
