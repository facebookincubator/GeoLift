# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""All-method runner for the Google-calibrated GeoX benchmark."""

from __future__ import annotations

import argparse
import logging
import os
import sys
import time
import warnings
from collections.abc import Callable, Sequence
from dataclasses import asdict, dataclass, fields
from typing import Any, cast

import pandas as pd

from .. import run_manifest
from ..canonical import adapters
from ..canonical.contract import Estimate
from ..parallel import parallel_reps
from .design_validation import assignment_hash
from .generators import build_panel_generator, FrozenPanelGenerator, GENERATOR_NAMES
from .google_example import load_google_single_cell_example
from .neutral import (
    ALPHA as NEUTRAL_ALPHA,
    HOLDOUT_COLUMNS,
    NeutralFit,
    run_neutral_task,
)
from .realization import realize_geox_panel
from .scoring import MethodReplication, score_replications
from .walkthrough import run_walkthrough_design_data, SelectedWalkthroughDesign

logger: logging.Logger = logging.getLogger(__name__)

ALPHA: float = 0.10
DEFAULT_EFFECTS: tuple[float, ...] = (0.0, 0.01, 0.02, 0.05, 0.10)
DEFAULT_METHODS: tuple[str, ...] = (
    "SC",
    "ASC",
    "SDID",
    "SDID_noTW",
    "GSDID",
    "GSDID_noTW",
    "CV_rolling",
    "CV_fission",
    "GeoLift-Legacy",
    "CausalPy",
    "GoogleMM",
    "CausalImpact",
    "MeridianGeoX",
    "FectGsynth",
    "DiffDiffSDID_placebo",
    "DiffDiffSDID_bootstrap",
)


@dataclass(frozen=True)
class BenchmarkTask:
    generator: FrozenPanelGenerator
    rep: int
    seed: int
    effects: tuple[float, ...]
    methods: tuple[str, ...]
    inference: str | tuple[str, ...] | None = None


@dataclass
class RawFit:
    scenario: str  # the panel generator's name
    rep: int
    seed: int
    effect: float
    method: str
    design_success: bool
    design_error: str | None
    design_id: str | None
    assignment_hash: str | None
    r2: float | None
    mde: float | None
    aa_p_value: float | None
    n_excluded_geos: int | None
    n_excluded_dates: int | None
    n_treated: int | None
    n_control: int | None
    true_tau: float
    true_cf_mean: float | None
    tau_hat: float | None
    lo: float | None
    hi: float | None
    se: float | None
    engine: str | None
    ci_method: str | None
    df: float | None
    seconds: float | None
    pick: str | None
    point_status: str | None
    inference_status: str | None
    inference_error: str | None
    inference_warning: str | None
    error: str | None
    loo_scope: str | None = None
    # Set when the requested construction cannot run on this panel; such a row is
    # kept in raw.csv but never scored.
    not_applicable: str | None = None


def _read_prior_raw(
    path: str, row: type[RawFit] | type[NeutralFit] = RawFit
) -> pd.DataFrame:
    """The prior `raw.csv` to resume from, or an empty frame. Exits when its header is
    not `row`'s columns, such as a file written before the canonical renames."""
    if not os.path.exists(path) or os.path.getsize(path) == 0:
        return pd.DataFrame()
    expected = ",".join(field.name for field in fields(row))
    with open(path) as existing:
        header = existing.readline().strip()
    if header != expected:
        raise SystemExit(
            f"{path} has incompatible columns; found {header!r}, expected "
            f"{expected!r}. Use a fresh --out-dir."
        )
    return pd.read_csv(path)


def _design_data(panel: pd.DataFrame, n_pre: int = 91) -> pd.DataFrame:
    dates = sorted(panel["date"].unique())
    return panel.loc[panel["date"].isin(dates[:n_pre])].copy()


def _raw_fit(
    task: BenchmarkTask,
    effect: float,
    method: str,
    estimate: Estimate,
    selected: SelectedWalkthroughDesign,
    *,
    n_excluded_geos: int,
    n_excluded_dates: int,
    n_treated: int,
    n_control: int,
    true_cf_mean: float,
) -> RawFit:
    metrics = selected.metrics.iloc[0]
    return RawFit(
        scenario=task.generator.name,
        rep=task.rep,
        seed=task.seed,
        effect=effect,
        method=method,
        design_success=True,
        design_error=None,
        design_id=selected.design_id,
        assignment_hash=assignment_hash(selected),
        r2=float(metrics["r2"]),
        mde=float(metrics["mde"]),
        aa_p_value=float(metrics["p_value (AA)"]),
        n_excluded_geos=n_excluded_geos,
        n_excluded_dates=n_excluded_dates,
        n_treated=n_treated,
        n_control=n_control,
        true_tau=effect,
        true_cf_mean=true_cf_mean,
        tau_hat=estimate.tau_hat,
        lo=estimate.lo,
        hi=estimate.hi,
        se=estimate.se,
        engine=estimate.engine,
        ci_method=estimate.ci_method,
        df=estimate.degrees_of_freedom,
        seconds=estimate.seconds,
        pick=estimate.label,
        point_status=estimate.point_status,
        inference_status=estimate.inference_status,
        inference_error=estimate.inference_error,
        inference_warning=estimate.inference_warning,
        error=estimate.error,
        loo_scope=estimate.loo_scope,
        not_applicable=estimate.not_applicable,
    )


def run_task(task: BenchmarkTask) -> list[RawFit]:
    untreated = task.generator.sample(seed=task.seed)
    try:
        selected = run_walkthrough_design_data(_design_data(untreated))
    except (RuntimeError, ValueError) as error:
        return [
            RawFit(
                scenario=task.generator.name,
                rep=task.rep,
                seed=task.seed,
                effect=effect,
                method="DESIGN",
                design_success=False,
                design_error=str(error),
                design_id=None,
                assignment_hash=None,
                r2=None,
                mde=None,
                aa_p_value=None,
                n_excluded_geos=None,
                n_excluded_dates=None,
                n_treated=None,
                n_control=None,
                true_tau=effect,
                true_cf_mean=None,
                tau_hat=None,
                lo=None,
                hi=None,
                se=None,
                engine=None,
                ci_method=None,
                df=None,
                seconds=None,
                pick=None,
                point_status=None,
                inference_status=None,
                inference_error=None,
                inference_warning=None,
                error=None,
            )
            for effect in task.effects
        ]

    requested = tuple(name for name in task.methods if name != "MeridianGeoX")
    methods = adapters.build_methods(requested, ALPHA, task.inference, seed=task.seed)
    names = [adapter.name for adapter in methods]
    if "MeridianGeoX" in task.methods:
        names.append("MeridianGeoX")
    output: list[RawFit] = []
    for effect in task.effects:
        try:
            realized = realize_geox_panel(untreated, selected, effect=effect)
        except (RuntimeError, ValueError) as error:
            for method_name in names:
                failed = Estimate(error=f"{type(error).__name__}: {error}")
                output.append(
                    _raw_fit(
                        task,
                        effect,
                        method_name,
                        failed,
                        selected,
                        n_excluded_geos=len(selected.artifact.excluded_geos),
                        n_excluded_dates=len(selected.artifact.excluded_dates),
                        n_treated=0,
                        n_control=0,
                        true_cf_mean=0.0,
                    )
                )
            continue
        estimates: list[tuple[str, Estimate]] = []
        for adapter in methods:
            started = time.perf_counter()
            with warnings.catch_warnings(record=True) as caught:
                warnings.simplefilter("always")
                estimate = adapter.fit(realized.panel)
            estimate.seconds = time.perf_counter() - started
            if caught and estimate.inference_warning is None:
                estimate.inference_warning = "; ".join(
                    dict.fromkeys(str(warning.message) for warning in caught)
                )
            estimates.append((adapter.name, estimate))
        if "MeridianGeoX" in task.methods:
            estimates.append(("MeridianGeoX", realized.native_estimate))
        for method, estimate in estimates:
            output.append(
                _raw_fit(
                    task,
                    effect,
                    method,
                    estimate,
                    selected,
                    n_excluded_geos=len(realized.excluded_geos),
                    n_excluded_dates=len(realized.excluded_dates),
                    n_treated=realized.panel.n_treated,
                    n_control=realized.panel.n_control,
                    true_cf_mean=realized.panel.true_cf_mean,
                )
            )
    return output


def _parse_csv(text: str) -> tuple[str, ...]:
    return tuple(value.strip() for value in text.split(",") if value.strip())


def _parse_effects(text: str) -> tuple[float, ...]:
    effects = tuple(float(value) for value in _parse_csv(text))
    if 0.0 not in effects:
        raise ValueError("effects must include 0 for size")
    return effects


def _parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--generators", default=",".join(GENERATOR_NAMES))
    parser.add_argument("--methods", default=",".join(DEFAULT_METHODS))
    parser.add_argument("--effects", default=",".join(map(str, DEFAULT_EFFECTS)))
    parser.add_argument(
        "--inference",
        default=None,
        help="pin the SCMTools rows to inference constructions, with the canonical "
        "runner's --inference values ('all', 'strict', or a comma list of its labels). "
        "Each row becomes <method>[<label>]; a label the panel cannot run is written "
        "to raw.csv as not applicable and never scored. Default: each method's own "
        "routing.",
    )
    parser.add_argument(
        "--holdout",
        choices=("geox", "neutral"),
        default="geox",
        help="geox: the geos GeoX's walkthrough design treats, at alpha 0.10; neutral: "
        "random geos up to a random pretest share (neutral.py), at alpha 0.05, with "
        "MeridianGeoX fitted through its adapter.",
    )
    parser.add_argument("--reps", type=int, default=1)
    parser.add_argument("--workers", type=int, default=1)
    parser.add_argument("--seed", type=int, default=42)
    parser.add_argument("--out-dir", default="/tmp/geox_benchmark")
    parser.add_argument("--smoke", action="store_true")
    return parser


def _resolve_run(
    args: argparse.Namespace, design_data: pd.DataFrame
) -> tuple[
    tuple[str, ...],
    tuple[str, ...],
    tuple[float, ...],
    list[FrozenPanelGenerator],
]:
    generator_names = _parse_csv(args.generators)
    methods = ("SC", "SDID", "MeridianGeoX") if args.smoke else _parse_csv(args.methods)
    effects = (0.0, 0.10) if args.smoke else _parse_effects(args.effects)
    generators = [build_panel_generator(design_data, name) for name in generator_names]
    return generator_names, methods, effects, generators


def run_pending_tasks(
    args: argparse.Namespace,
    generators: list[FrozenPanelGenerator],
    effects: tuple[float, ...],
    methods: tuple[str, ...],
    prior: pd.DataFrame,
    raw_path: str,
    inference: str | tuple[str, ...] | None = None,
    worker: Callable[
        [BenchmarkTask], Sequence[RawFit] | Sequence[NeutralFit]
    ] = run_task,
) -> pd.DataFrame:
    completed = set(zip(prior["scenario"], prior["rep"])) if not prior.empty else set()
    tasks = [
        BenchmarkTask(generator, rep, args.seed + rep, effects, methods, inference)
        for generator in generators
        for rep in range(args.reps)
        if (generator.name, rep) not in completed
    ]
    batches: list[pd.DataFrame] = []
    batch_size = max(1, args.workers)
    for start in range(0, len(tasks), batch_size):
        task_results = parallel_reps(
            tasks[start : start + batch_size], worker, args.workers
        )
        batch = pd.DataFrame(
            asdict(fit) for task_fits in task_results for fit in task_fits
        )
        if batch.empty:
            continue
        batch.to_csv(
            raw_path,
            mode="a",
            header=not os.path.exists(raw_path) or os.path.getsize(raw_path) == 0,
            index=False,
        )
        batches.append(batch)
    return pd.concat(batches, ignore_index=True) if batches else pd.DataFrame()


def _method_replications(raw: pd.DataFrame) -> list[MethodReplication]:
    records = cast(list[dict[str, Any]], raw.to_dict(orient="records"))
    return [
        MethodReplication(
            str(row["scenario"]),
            float(row["effect"]),
            str(row["method"]),
            Estimate(
                tau_hat=None if pd.isna(row["tau_hat"]) else float(row["tau_hat"]),
                lo=None if pd.isna(row["lo"]) else float(row["lo"]),
                hi=None if pd.isna(row["hi"]) else float(row["hi"]),
                se=None if pd.isna(row["se"]) else float(row["se"]),
                error=None if pd.isna(row["error"]) else str(row["error"]),
            ),
            float(row["true_tau"]),
        )
        for row in records
        if bool(row["design_success"])
        and row["method"] != "DESIGN"
        and pd.isna(row["not_applicable"])
    ]


def _write_artifacts(
    args: argparse.Namespace,
    raw: pd.DataFrame,
    generator_names: tuple[str, ...],
) -> None:
    neutral = args.holdout == "neutral"
    raw.to_csv(os.path.join(args.out_dir, "raw.csv"), index=False)
    raw[
        HOLDOUT_COLUMNS
        if neutral
        else [
            "scenario",
            "rep",
            "seed",
            "design_success",
            "design_error",
            "design_id",
            "assignment_hash",
            "r2",
            "mde",
            "aa_p_value",
            "n_excluded_geos",
            "n_excluded_dates",
            "n_treated",
            "n_control",
        ]
    ].drop_duplicates(subset=["scenario", "rep"]).to_csv(
        os.path.join(args.out_dir, "designs.csv"), index=False
    )
    attempts = {name: args.reps for name in generator_names}
    score_replications(
        _method_replications(raw),
        design_attempts=attempts,
        alpha=NEUTRAL_ALPHA if neutral else ALPHA,
    ).to_csv(os.path.join(args.out_dir, "eval.csv"), index=False)


def main() -> None:
    logging.basicConfig(level=logging.INFO, format="%(message)s", stream=sys.stderr)
    args = _parser().parse_args()
    neutral = args.holdout == "neutral"
    example = load_google_single_cell_example()
    generator_names, methods, effects, generators = _resolve_run(
        args, example.design_data
    )
    inference = adapters.parse_inference(args.inference)
    run_manifest.write(
        args.out_dir,
        "geox_neutral" if neutral else "geox_benchmark",
        {
            "generators": list(generator_names),
            "generator_evidence": {
                generator.name: generator.evidence() for generator in generators
            },
            "methods": list(methods),
            "inference": inference,
            "effects": list(effects),
            "reps": args.reps,
            "workers": args.workers,
            "seed": args.seed,
            "alpha": NEUTRAL_ALPHA if neutral else ALPHA,
            "meridian_geox_version": example.package_version,
        },
    )
    os.makedirs(args.out_dir, exist_ok=True)
    raw_path = os.path.join(args.out_dir, "raw.csv")
    prior = _read_prior_raw(raw_path, NeutralFit if neutral else RawFit)
    current = run_pending_tasks(
        args,
        generators,
        effects,
        methods,
        prior,
        raw_path,
        inference,
        run_neutral_task if neutral else run_task,
    )
    raw = pd.concat([prior, current], ignore_index=True)
    _write_artifacts(args, raw, generator_names)
    logger.info("done -> %s", args.out_dir)


if __name__ == "__main__":
    main()
