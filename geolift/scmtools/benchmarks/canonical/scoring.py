# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Canonical suite scoring: adapt a cell's per-rep ``Estimate`` list into a ``CellScore``.

The metric MATH, the metric sets, and the size-gate / MDE80 helpers live once in
``benchmarks/metrics_core.py`` (shared with the ``FitRecord`` path in
``benchmarks/metrics.py``). This module is the canonical suite's thin ``Estimate``-based
adapter over that core, plus the Pareto ranking used to compare methods.

Conventions:
  - Point and interval availability are tracked separately. For Meridian GeoX,
    point metrics use every usable point estimate, and interval metrics are
    conditional on interval output, paired with an explicit output rate and
    applicability flag. Every other method scores point metrics on the reps with a
    usable interval and uses every attempted rep as the coverage/rejection
    denominator.
  - Reporting scale is the panel's own: relative (%) for counts/revenue, level for
    Gaussian. ``true_tau`` and every estimate are already on that scale.
"""

from __future__ import annotations

from collections import Counter
from dataclasses import dataclass, replace

from ..metrics_core import mde80, rep_metrics, size_gate_critical_count, size_violation
from .contract import Estimate

# `mde80` / `size_gate_critical_count` / `size_violation` live in `metrics_core`; they
# are re-exported here (via `__all__`) so `report.py` and the scoring tests pull the whole
# scoring + size-gate API from this one module.
__all__ = [
    "attach_size",
    "CellScore",
    "dominates",
    "mde80",
    "rep_metrics",
    "score_cell",
    "size_gate_critical_count",
    "size_violation",
]


@dataclass
class CellScore:
    """All metrics for one (method x cell), with Monte-Carlo SEs."""

    method: str
    scenario: str
    shape_label: str
    n_treated: int
    n_control: int
    effect: float
    family: str
    scale: str
    n: int  # replications attempted
    n_fail: int  # replications without a usable interval
    failure_rate: float
    cell_failed: bool  # failure_rate > 0.05
    n_point: int
    n_interval: int
    point_output_rate: float
    interval_output_rate: float
    interval_metric_scope: str
    inference_status_summary: str | None
    inference_warning_rate: float
    assignment_applicability: str | None
    point_equivalence_summary: str | None
    # Primary metrics (over successful reps).
    rmse: float | None
    mc_se_rmse: float | None
    interval_score: float | None
    mc_se_is: float | None
    # Secondary metrics.
    bias: float | None
    variance: float | None
    mc_se_bias: float | None
    coverage: float | None  # over all reps
    mc_se_coverage: float | None
    # Rejection of H0: tau == 0 over all reps. `size` is the rate in the method's
    # effect-0 cell of the same scenario, shape, family and scale (`attach_size`);
    # `power` is this cell's own rate, so it equals `size` at effect 0. `size` splits
    # into false lifts (interval above 0) and false drops (below 0), from the same
    # cell; `wrong_sign_rate` is this cell's rejections on the side opposite the
    # effect, None at effect 0.
    size: float | None
    mc_se_size: float | None
    false_lift_rate: float | None
    mc_se_false_lift: float | None
    false_drop_rate: float | None
    mc_se_false_drop: float | None
    power: float | None
    mc_se_power: float | None
    wrong_sign_rate: float | None
    mc_se_wrong_sign: float | None
    mean_width: float | None
    se_over_sd: float | None


def score_cell(
    estimates: list[Estimate],
    true_taus: list[float],
    alpha: float,
    *,
    method: str,
    scenario: str,
    shape_label: str,
    n_treated: int,
    n_control: int,
    effect: float,
    family: str,
    scale: str,
) -> CellScore:
    """Aggregate one cell's replications into a ``CellScore``.

    ``true_taus[i]`` is replication ``i``'s estimand on the reporting scale, aligned
    with ``estimates[i]`` (pooled lift can vary across replications at the
    same nominal ``effect`` under heterogeneity). Meridian GeoX point and interval metrics use their
    respective available outputs because its public inference API may reject a fixed
    external assignment while its TBR point estimate remains available. Other methods
    score point metrics on the interval-complete sample. The metric math is the
    shared ``metrics_core.rep_metrics``. ``size`` and its split into false lifts and
    false drops are set only at ``effect == 0``; ``attach_size`` fills them on the
    other effects from that cell."""
    if len(estimates) != len(true_taus):
        raise ValueError(
            f"estimates ({len(estimates)}) and true_taus ({len(true_taus)}) misaligned"
        )
    n = len(estimates)
    point_atts: list[float] = []
    point_taus: list[float] = []
    atts: list[float] = []
    los: list[float] = []
    his: list[float] = []
    ses: list[float | None] = []
    taus: list[float] = []
    for e, t in zip(estimates, true_taus):
        if not e.point_available:
            continue
        assert e.tau_hat is not None
        point_atts.append(e.tau_hat)
        point_taus.append(t)
        if not e.interval_available:
            continue
        assert e.lo is not None and e.hi is not None
        atts.append(e.tau_hat)
        los.append(e.lo)
        his.append(e.hi)
        ses.append(e.se)
        taus.append(t)
    n_point = len(point_atts)
    n_interval = len(atts)
    n_fail = n - n_interval
    failure_rate = n_fail / n if n else 0.0
    conditional_interval = method == "MeridianGeoX"
    point_metric_atts = point_atts if conditional_interval else atts
    point_metric_taus = point_taus if conditional_interval else taus
    point = rep_metrics(
        point_metric_atts,
        point_metric_atts,
        point_metric_atts,
        [None] * len(point_metric_atts),
        point_metric_taus,
        alpha,
    )
    interval = rep_metrics(
        atts,
        los,
        his,
        ses,
        taus,
        alpha,
        n=n_interval if conditional_interval else n,
    )
    m = interval._replace(
        bias=point.bias,
        variance=point.variance,
        rmse=point.rmse,
        mc_se_bias=point.mc_se_bias,
        mc_se_rmse=point.mc_se_rmse,
    )
    inference_status_summary = _status_summary([e.inference_status for e in estimates])
    point_equivalence_summary = _status_summary(
        [e.point_equivalence_status for e in estimates]
    )
    assignment_applicability = _single_value(
        [e.assignment_applicability for e in estimates]
    )
    null = effect == 0.0
    return CellScore(
        method=method,
        scenario=scenario,
        shape_label=shape_label,
        n_treated=n_treated,
        n_control=n_control,
        effect=effect,
        family=family,
        scale=scale,
        n=n,
        n_fail=n_fail,
        failure_rate=failure_rate,
        cell_failed=failure_rate > 0.05,
        n_point=n_point,
        n_interval=n_interval,
        point_output_rate=n_point / n if n else 0.0,
        interval_output_rate=n_interval / n if n else 0.0,
        interval_metric_scope=(
            "conditional_on_native_interval_output"
            if conditional_interval
            else "attempted_replications"
        ),
        inference_status_summary=inference_status_summary,
        inference_warning_rate=(
            sum(e.inference_warning is not None for e in estimates) / n if n else 0.0
        ),
        assignment_applicability=assignment_applicability,
        point_equivalence_summary=point_equivalence_summary,
        rmse=m.rmse,
        mc_se_rmse=m.mc_se_rmse,
        interval_score=m.interval_score,
        mc_se_is=m.mc_se_is,
        bias=m.bias,
        variance=m.variance,
        mc_se_bias=m.mc_se_bias,
        coverage=m.coverage,
        mc_se_coverage=m.mc_se_coverage,
        size=m.reject_rate if null else None,
        mc_se_size=m.mc_se_reject if null else None,
        false_lift_rate=m.lift_rate if null else None,
        mc_se_false_lift=m.mc_se_lift if null else None,
        false_drop_rate=m.drop_rate if null else None,
        mc_se_false_drop=m.mc_se_drop if null else None,
        power=m.reject_rate,
        mc_se_power=m.mc_se_reject,
        wrong_sign_rate=m.wrong_sign_rate,
        mc_se_wrong_sign=m.mc_se_wrong_sign,
        mean_width=m.mean_width,
        se_over_sd=m.se_over_sd,
    )


def _null_key(s: CellScore) -> tuple[str, str, str, str, str]:
    return (s.method, s.scenario, s.shape_label, s.family, s.scale)


def attach_size(
    scores: list[CellScore], nulls: list[CellScore] | None = None
) -> list[CellScore]:
    """``scores`` with ``size``, its split into false lifts and false drops, and their
    MC SEs copied from each method's effect-0 cell of the same scenario, shape, family
    and scale, looked up in ``nulls`` plus ``scores``; None where that cell is
    absent."""
    null_by_key = {_null_key(s): s for s in (nulls or []) + scores if s.effect == 0.0}
    out: list[CellScore] = []
    for s in scores:
        null = null_by_key.get(_null_key(s))
        out.append(
            replace(
                s,
                size=None if null is None else null.power,
                mc_se_size=None if null is None else null.mc_se_power,
                false_lift_rate=None if null is None else null.false_lift_rate,
                mc_se_false_lift=None if null is None else null.mc_se_false_lift,
                false_drop_rate=None if null is None else null.false_drop_rate,
                mc_se_false_drop=None if null is None else null.mc_se_false_drop,
            )
        )
    return out


def _status_summary(values: list[str | None]) -> str | None:
    counts = Counter(value for value in values if value)
    if not counts:
        return None
    return ";".join(f"{status}:{counts[status]}" for status in sorted(counts))


def _single_value(values: list[str | None]) -> str | None:
    present = sorted({value for value in values if value})
    if not present:
        return None
    return present[0] if len(present) == 1 else "mixed:" + ";".join(present)


# --------------------------------------------------------------------------- #
# Ranking: Pareto dominance over aligned cells
# --------------------------------------------------------------------------- #
def _cell_key(s: CellScore) -> tuple[str, str, float, str, str]:
    """Identity of the cell a score belongs to: (scenario, shape, effect, family,
    scale). Used to align two methods' score lists by cell rather than by position."""
    return (s.scenario, s.shape_label, s.effect, s.family, s.scale)


def dominates(a: list[CellScore], b: list[CellScore]) -> bool:
    """Whether method ``a`` Pareto-dominates ``b`` over their shared cells: no worse
    on both primaries (RMSE, interval score) in every shared cell, strictly better in
    at least one. Entries are matched by cell key (scenario, shape, effect, family,
    scale), NOT by list position, so the two inputs need not be in the same cell order.
    Cells present on only one side, or where either side is missing a primary, are
    skipped."""
    b_by_cell = {_cell_key(s): s for s in b}
    strictly_better = False
    compared = 0
    for sa in a:
        sb = b_by_cell.get(_cell_key(sa))
        if sb is None:
            continue
        if sa.rmse is None or sb.rmse is None:
            continue
        if sa.interval_score is None or sb.interval_score is None:
            continue
        compared += 1
        if sa.rmse > sb.rmse or sa.interval_score > sb.interval_score:
            return False
        if sa.rmse < sb.rmse or sa.interval_score < sb.interval_score:
            strictly_better = True
    return compared > 0 and strictly_better
