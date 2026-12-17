# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Design-only validation runner for Google-calibrated GeoX panels."""

from __future__ import annotations

import argparse
import csv
import hashlib
import json
import logging
import os
import sys
import time
from dataclasses import asdict, dataclass, fields

import numpy as np
import pandas as pd
from meridian_geox import api

from .. import progress, run_manifest
from ..parallel import parallel_reps
from .generators import build_panel_generator, FrozenPanelGenerator, GENERATOR_NAMES
from .google_example import load_google_single_cell_example
from .walkthrough import (
    notebook_design_inputs,
    run_walkthrough_analysis_data,
    run_walkthrough_design_data,
    SelectedWalkthroughDesign,
)

logger: logging.Logger = logging.getLogger(__name__)


@dataclass(frozen=True)
class DesignAttempt:
    scenario: str  # the panel generator's name
    rep: int
    seed: int
    design_success: bool
    design_error: str | None
    design_id: str | None
    assignment_hash: str | None
    n_treated: int | None
    n_control: int | None
    n_excluded_geos: int | None
    n_excluded_dates: int | None
    r2: float | None
    mde: float | None
    aa_p_value: float | None
    treatment_conversions_pct: float | None
    design_seconds: float
    analysis_success: bool
    analysis_error: str | None
    placebo_support: str
    interval_output: bool
    point_estimate: float | None
    lower_bound: float | None
    upper_bound: float | None
    p_value: float | None
    analysis_seconds: float


@dataclass(frozen=True)
class _AnalysisAttempt:
    success: bool
    error: str | None
    placebo_support: str
    interval_output: bool
    point_estimate: float | None
    lower_bound: float | None
    upper_bound: float | None
    p_value: float | None
    seconds: float


@dataclass(frozen=True)
class _DesignTask:
    generator: FrozenPanelGenerator
    rep: int
    seed: int


def assignment_hash(selected: SelectedWalkthroughDesign) -> str:
    cell = selected.artifact.designs[api.CELL_1]
    payload = {
        "control": sorted(selected.artifact.control_geos),
        "excluded_dates": sorted(
            str(pd.Timestamp(date)) for date in selected.artifact.excluded_dates
        ),
        "excluded_geos": sorted(selected.artifact.excluded_geos),
        "treatment": sorted(cell.treatment_geos),
    }
    return hashlib.sha256(
        json.dumps(payload, sort_keys=True, separators=(",", ":")).encode()
    ).hexdigest()


def _design_frame(panel: pd.DataFrame, n_pre: int = 91) -> pd.DataFrame:
    dates = np.sort(panel["date"].unique())
    if len(dates) < n_pre:
        raise ValueError(f"panel has {len(dates)} dates; expected at least {n_pre}")
    return panel.loc[panel["date"].isin(dates[:n_pre])].copy()


def _failure_attempt(
    scenario: str,
    rep: int,
    seed: int,
    error: Exception,
    design_seconds: float,
) -> DesignAttempt:
    return DesignAttempt(
        scenario=scenario,
        rep=rep,
        seed=seed,
        design_success=False,
        design_error=str(error),
        design_id=None,
        assignment_hash=None,
        n_treated=None,
        n_control=None,
        n_excluded_geos=None,
        n_excluded_dates=None,
        r2=None,
        mde=None,
        aa_p_value=None,
        treatment_conversions_pct=None,
        design_seconds=design_seconds,
        analysis_success=False,
        analysis_error=None,
        placebo_support="not_attempted",
        interval_output=False,
        point_estimate=None,
        lower_bound=None,
        upper_bound=None,
        p_value=None,
        analysis_seconds=0.0,
    )


def _analysis_fields(
    panel: pd.DataFrame,
    selected: SelectedWalkthroughDesign,
) -> _AnalysisAttempt:
    started = time.perf_counter()
    try:
        result = run_walkthrough_analysis_data(panel, selected.artifact)
    except (RuntimeError, ValueError) as error:
        support = (
            "fewer_than_10"
            if "Insufficient valid placebo candidates" in str(error)
            else "analysis_error"
        )
        return _AnalysisAttempt(
            False,
            str(error),
            support,
            False,
            None,
            None,
            None,
            None,
            time.perf_counter() - started,
        )
    estimate = result.results[api.CELL_1].percent_lift
    interval_output = bool(
        np.isfinite(estimate.lower_bound) and np.isfinite(estimate.upper_bound)
    )
    return _AnalysisAttempt(
        success=True,
        error=None,
        placebo_support=(
            "interval_returned" if interval_output else "interval_unavailable"
        ),
        interval_output=interval_output,
        point_estimate=float(estimate.point_estimate),
        lower_bound=float(estimate.lower_bound),
        upper_bound=float(estimate.upper_bound),
        p_value=float(estimate.p_value),
        seconds=time.perf_counter() - started,
    )


def run_design_attempt(
    generator: FrozenPanelGenerator,
    *,
    rep: int,
    seed: int,
) -> DesignAttempt:
    """Generate one null panel and run the unmodified notebook workflow."""
    panel = generator.sample(seed=seed)
    started = time.perf_counter()
    try:
        selected = run_walkthrough_design_data(_design_frame(panel))
    except (RuntimeError, ValueError) as error:
        return _failure_attempt(
            generator.name,
            rep,
            seed,
            error,
            time.perf_counter() - started,
        )
    design_seconds = time.perf_counter() - started
    metrics = selected.metrics.iloc[0]
    cell = selected.artifact.designs[api.CELL_1]
    analysis = _analysis_fields(panel, selected)
    return DesignAttempt(
        scenario=generator.name,
        rep=rep,
        seed=seed,
        design_success=True,
        design_error=None,
        design_id=selected.design_id,
        assignment_hash=assignment_hash(selected),
        n_treated=len(cell.treatment_geos),
        n_control=len(selected.artifact.control_geos),
        n_excluded_geos=len(selected.artifact.excluded_geos),
        n_excluded_dates=len(selected.artifact.excluded_dates),
        r2=float(metrics["r2"]),
        mde=float(metrics["mde"]),
        aa_p_value=float(metrics["p_value (AA)"]),
        treatment_conversions_pct=float(metrics["treatment_conversions_pct"]),
        design_seconds=design_seconds,
        analysis_success=analysis.success,
        analysis_error=analysis.error,
        placebo_support=analysis.placebo_support,
        interval_output=analysis.interval_output,
        point_estimate=analysis.point_estimate,
        lower_bound=analysis.lower_bound,
        upper_bound=analysis.upper_bound,
        p_value=analysis.p_value,
        analysis_seconds=analysis.seconds,
    )


def _run_task(task: _DesignTask) -> DesignAttempt:
    """Module-level worker for shared runner-level replication parallelism."""
    return run_design_attempt(
        task.generator,
        rep=task.rep,
        seed=task.seed,
    )


def run_design_validation(
    generator: FrozenPanelGenerator,
    *,
    reps: int,
    seed: int,
    workers: int = 1,
    completed: set[int] | None = None,
) -> pd.DataFrame:
    if reps <= 0:
        raise ValueError("reps must be positive")
    completed = set() if completed is None else completed
    tasks = [
        _DesignTask(generator, rep, seed + rep)
        for rep in range(reps)
        if rep not in completed
    ]
    attempts = parallel_reps(tasks, _run_task, workers)
    return pd.DataFrame(asdict(attempt) for attempt in attempts)


def _parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--generators", default=",".join(GENERATOR_NAMES))
    parser.add_argument("--reps", type=int, default=1)
    parser.add_argument("--seed", type=int, default=42)
    parser.add_argument("--workers", type=int, default=1)
    parser.add_argument("--out-dir", default="/tmp/geox_design_validation")
    return parser.parse_args()


def _init_csv(path: str) -> None:
    columns = [field.name for field in fields(DesignAttempt)]
    expected = ",".join(columns)
    if not os.path.exists(path) or os.path.getsize(path) == 0:
        with open(path, "w", newline="") as output:
            csv.writer(output).writerow(columns)
        return
    with open(path) as existing:
        header = existing.readline().strip()
    if header != expected:
        raise SystemExit(
            f"{path} has incompatible columns; found {header!r}, expected {expected!r}"
        )


def _completed(path: str) -> set[tuple[str, int]]:
    if not os.path.exists(path) or os.path.getsize(path) == 0:
        return set()
    with open(path, newline="") as source:
        return {(row["scenario"], int(row["rep"])) for row in csv.DictReader(source)}


def _append_attempts(path: str, attempts: pd.DataFrame) -> None:
    if attempts.empty:
        return
    attempts.to_csv(path, mode="a", header=False, index=False)


def _generator_names(text: str) -> list[str]:
    names = [name.strip() for name in text.split(",") if name.strip()]
    if not names:
        raise ValueError("at least one generator is required")
    if len(names) != len(set(names)):
        raise ValueError("generator names must be unique")
    unknown = sorted(set(names) - set(GENERATOR_NAMES))
    if unknown:
        raise ValueError(f"unknown generators {unknown}; expected {GENERATOR_NAMES}")
    return names


def _manifest_config(
    args: argparse.Namespace,
    generators: list[FrozenPanelGenerator],
    package_version: str,
) -> dict[str, object]:
    inputs = notebook_design_inputs()
    return {
        "generators": [generator.name for generator in generators],
        "generator_evidence": {
            generator.name: generator.evidence() for generator in generators
        },
        "reps": args.reps,
        "seed": args.seed,
        "workers": args.workers,
        "seed_formula": "seed + rep",
        "meridian_geox_version": package_version,
        "alpha": inputs.config.alpha,
        "power": inputs.config.power,
        "n_candidates": inputs.config.n_candidates,
        "n_ranked_candidates": inputs.config.n_ranked_candidates,
        "min_r2": inputs.config.min_r2,
        "num_strata": inputs.config.num_strata,
        "valid_placebo_count": "not exposed by meridian-geox 1.0.1 public API",
    }


def main() -> None:
    logging.basicConfig(level=logging.INFO, format="%(message)s", stream=sys.stderr)
    args = _parse_args()
    if args.reps <= 0:
        raise ValueError("reps must be positive")
    example = load_google_single_cell_example()
    names = _generator_names(args.generators)
    generators = [build_panel_generator(example.design_data, name) for name in names]
    run_manifest.write(
        args.out_dir,
        "geox_design_validation",
        _manifest_config(args, generators, example.package_version),
    )
    out = os.path.join(args.out_dir, "designs.csv")
    _init_csv(out)
    done = _completed(out)
    pending = sum(
        (generator.name, rep) not in done
        for generator in generators
        for rep in range(args.reps)
    )
    if pending == 0:
        logger.info("nothing to run; all requested attempts are already in %s", out)
        return
    prog = progress.Progress(float(pending))
    for generator in generators:
        completed = {rep for name, rep in done if name == generator.name}
        started = time.perf_counter()
        results = run_design_validation(
            generator,
            reps=args.reps,
            seed=args.seed,
            workers=args.workers,
            completed=completed,
        )
        _append_attempts(out, results)
        prog.advance(float(len(results)))
        logger.info(
            "flushed %s (%d attempts) in %s | %s",
            generator.name,
            len(results),
            progress.hms(time.perf_counter() - started),
            prog.line(),
        )
    logger.info("done -> %s", out)


if __name__ == "__main__":
    main()
