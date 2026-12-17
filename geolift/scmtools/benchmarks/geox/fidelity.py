# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Generator-fidelity diagnostics for Google-calibrated GeoX panels."""

from __future__ import annotations

import argparse
import logging
import os
import sys
from dataclasses import asdict, dataclass

import numpy as np
import pandas as pd

from .. import run_manifest
from ..parallel import parallel_reps
from .fidelity_metrics import panel_components
from .generators import build_panel_generator, FrozenPanelGenerator, GENERATOR_NAMES
from .google_example import load_google_single_cell_example

logger: logging.Logger = logging.getLogger(__name__)
_QUANTILES: tuple[tuple[str, float], ...] = (
    ("p10", 0.10),
    ("median", 0.50),
    ("p90", 0.90),
)


@dataclass(frozen=True)
class FidelityRow:
    generator: str
    iteration: int
    metric: str
    statistic: str
    value: float


@dataclass(frozen=True)
class _Task:
    generator: FrozenPanelGenerator
    iteration: int
    seed: int


def _quantile_rows(
    generator: str,
    iteration: int,
    metric: str,
    values: np.ndarray,
) -> list[FidelityRow]:
    finite = values[np.isfinite(values)]
    if finite.size == 0:
        return []
    return [
        FidelityRow(generator, iteration, metric, label, float(np.quantile(finite, q)))
        for label, q in _QUANTILES
    ]


def summarize_panel(
    panel: pd.DataFrame,
    *,
    generator: str,
    iteration: int,
    n_pre: int = 91,
) -> list[FidelityRow]:
    """Summarize one panel without using design success or estimator outcomes."""
    components = panel_components(panel, n_pre)
    values = components.values
    rows = _quantile_rows(generator, iteration, "geo_mean", values.mean(axis=0))
    rows += _quantile_rows(generator, iteration, "geo_variance", values.var(axis=0))

    trend_slope = components.trend_slope
    weekday_effects = components.weekday_effects
    residuals = components.residuals
    rows.append(
        FidelityRow(generator, iteration, "common_trend", "slope", float(trend_slope))
    )
    rows.extend(
        FidelityRow(generator, iteration, "weekday_effect", str(day), float(value))
        for day, value in enumerate(weekday_effects)
    )

    for lag in (1, 7, 14):
        correlations = np.array(
            [
                np.corrcoef(residuals[:-lag, unit], residuals[lag:, unit])[0, 1]
                for unit in range(residuals.shape[1])
            ]
        )
        rows += _quantile_rows(
            generator, iteration, f"within_geo_acf_lag_{lag}", correlations
        )
    cross = np.corrcoef(residuals, rowvar=False)
    off_diagonal = cross[np.triu_indices_from(cross, k=1)]
    rows += _quantile_rows(generator, iteration, "cross_geo_correlation", off_diagonal)

    covariance = np.cov(residuals, rowvar=False)
    eigenvalues = np.linalg.eigvalsh(covariance)[::-1]
    total = float(eigenvalues.sum())
    for rank, value in enumerate(eigenvalues[:5], start=1):
        rows.append(
            FidelityRow(
                generator,
                iteration,
                "covariance_eigenvalue_share",
                str(rank),
                float(value / total) if total > 0.0 else 0.0,
            )
        )
    return rows


def _run_task(task: _Task) -> list[FidelityRow]:
    return summarize_panel(
        task.generator.sample(seed=task.seed),
        generator=task.generator.name,
        iteration=task.iteration,
    )


def _parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--generators", default=",".join(GENERATOR_NAMES))
    parser.add_argument("--reps", type=int, default=20)
    parser.add_argument("--workers", type=int, default=8)
    parser.add_argument("--seed", type=int, default=42)
    parser.add_argument("--out-dir", default="/tmp/geox_fidelity")
    return parser


def main() -> None:
    logging.basicConfig(level=logging.INFO, format="%(message)s", stream=sys.stderr)
    args = _parser().parse_args()
    example = load_google_single_cell_example()
    names = tuple(name.strip() for name in args.generators.split(",") if name.strip())
    generators = [build_panel_generator(example.design_data, name) for name in names]
    run_manifest.write(
        args.out_dir,
        "geox_fidelity",
        {
            "generators": list(names),
            "generator_evidence": {
                generator.name: generator.evidence() for generator in generators
            },
            "reps": args.reps,
            "workers": args.workers,
            "seed": args.seed,
        },
    )
    rows = summarize_panel(
        example.design_data,
        generator="google_source",
        iteration=-1,
    )
    tasks = [
        _Task(generator, iteration, args.seed + iteration)
        for generator in generators
        for iteration in range(args.reps)
    ]
    rows.extend(
        row
        for task_rows in parallel_reps(tasks, _run_task, args.workers)
        for row in task_rows
    )
    os.makedirs(args.out_dir, exist_ok=True)
    pd.DataFrame(asdict(row) for row in rows).to_csv(
        os.path.join(args.out_dir, "fidelity.csv"), index=False
    )
    logger.info("done -> %s", args.out_dir)


if __name__ == "__main__":
    main()
