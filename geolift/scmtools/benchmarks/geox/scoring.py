# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Thin GeoX scorecard adapter over the shared canonical metric implementation."""

from __future__ import annotations

from dataclasses import dataclass

import pandas as pd

from ..canonical.contract import Estimate
from ..canonical.scoring import CellScore, score_cell
from ..metrics_core import CANONICAL_METRICS, emit_metric_set, rep_metrics, RepMetrics

_IDENTITY_COLUMNS: list[str] = ["scenario", "effect", "method"]
_OUTPUT_COLUMNS: list[str] = [
    "n_design_attempts",
    "n_design_success",
    "n_point",
    "n_interval",
    "point_output_rate",
    "interval_output_rate",
    "coverage_returned",
    "coverage_over_designs",
]
_METRIC_COLUMNS: list[str] = [name for name, _ in CANONICAL_METRICS]
EVAL_COLUMNS: list[str] = _IDENTITY_COLUMNS + _METRIC_COLUMNS + _OUTPUT_COLUMNS


@dataclass(frozen=True)
class MethodReplication:
    scenario: str  # the panel generator's name
    effect: float
    method: str
    estimate: Estimate
    true_tau: float


def _cell_score(
    scenario: str,
    effect: float,
    method: str,
    replications: list[MethodReplication],
    alpha: float,
) -> tuple[CellScore, RepMetrics, float | None]:
    """The cell's counts (``CellScore``), its metrics (point metrics over every point
    estimate, coverage and rejection over every design-successful replication), and
    coverage over the returned intervals only."""
    score = score_cell(
        [replication.estimate for replication in replications],
        [replication.true_tau for replication in replications],
        alpha,
        method=method,
        scenario=scenario,
        shape_label="geox_selected",
        n_treated=0,
        n_control=0,
        effect=effect,
        family="counts",
        scale="relative",
    )
    points = [
        replication
        for replication in replications
        if replication.estimate.point_available
    ]
    point_atts: list[float] = []
    point_taus: list[float] = []
    for replication in points:
        assert replication.estimate.tau_hat is not None
        point_atts.append(replication.estimate.tau_hat)
        point_taus.append(replication.true_tau)
    point = rep_metrics(
        point_atts,
        point_atts,
        point_atts,
        [None] * len(point_atts),
        point_taus,
        alpha,
    )
    intervals = [
        replication
        for replication in replications
        if replication.estimate.interval_available
    ]
    atts: list[float] = []
    los: list[float] = []
    his: list[float] = []
    ses: list[float | None] = []
    taus: list[float] = []
    for replication in intervals:
        estimate = replication.estimate
        assert estimate.tau_hat is not None
        assert estimate.lo is not None and estimate.hi is not None
        atts.append(estimate.tau_hat)
        los.append(estimate.lo)
        his.append(estimate.hi)
        ses.append(estimate.se)
        taus.append(replication.true_tau)
    returned = rep_metrics(
        atts,
        los,
        his,
        ses,
        taus,
        alpha,
    )
    full = rep_metrics(
        atts,
        los,
        his,
        ses,
        taus,
        alpha,
        n=len(replications),
    )
    metrics = full._replace(
        bias=point.bias,
        variance=point.variance,
        rmse=point.rmse,
        mc_se_bias=point.mc_se_bias,
        mc_se_rmse=point.mc_se_rmse,
    )
    return score, metrics, returned.coverage


def score_replications(
    replications: list[MethodReplication],
    *,
    design_attempts: dict[str, int],
    alpha: float = 0.10,
) -> pd.DataFrame:
    """Score GeoX cells with canonical metrics and primary-column ordering."""
    grouped: dict[tuple[str, float, str], list[MethodReplication]] = {}
    for replication in replications:
        grouped.setdefault(
            (replication.scenario, replication.effect, replication.method), []
        ).append(replication)

    scored = {
        key: _cell_score(*key, cell_replications, alpha)
        for key, cell_replications in grouped.items()
    }
    rows: list[dict[str, object]] = []
    for (scenario, effect, method), (
        effect_score,
        effect_metrics,
        returned_coverage,
    ) in sorted(scored.items()):
        null_scored = scored.get((scenario, 0.0, method))
        null_metrics = (
            rep_metrics([], [], [], [], [], alpha, n=0)
            if null_scored is None
            else null_scored[1]
        )
        metric_values = emit_metric_set(CANONICAL_METRICS, null_metrics, effect_metrics)
        rows.append(
            {
                "scenario": scenario,
                "effect": effect,
                "method": method,
                **metric_values,
                "n_design_attempts": design_attempts.get(scenario, 0),
                "n_design_success": effect_score.n,
                "n_point": effect_score.n_point,
                "n_interval": effect_score.n_interval,
                "point_output_rate": effect_score.point_output_rate,
                "interval_output_rate": effect_score.interval_output_rate,
                "coverage_returned": returned_coverage,
                "coverage_over_designs": effect_metrics.coverage,
            }
        )
    return pd.DataFrame(rows, columns=EVAL_COLUMNS)
