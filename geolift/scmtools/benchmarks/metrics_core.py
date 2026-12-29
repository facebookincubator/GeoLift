# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Benchmark metric definitions shared by every runner.

Holds the relative estimand (`pooled_lift`), the metric math, the per-cell result
bundle (`RepMetrics`), the canonical metric set (`CANONICAL_METRICS`) that runners
emit, and the size-gate and MDE80 helpers. It
depends only on numpy and the standard library (no SCMTools, no FitRecord), so every
runner can import it without a dependency cycle.

Conventions:
  - A failed replication (no valid interval) counts as non-covering AND non-rejecting;
    coverage/rejection denominators are the full attempted-rep count. RMSE and the
    interval score are over successful reps only.
  - A rejection has a direction: a lift when the interval lies above 0, a drop when it
    lies below. At no effect they are false lifts and false drops, whose rates add up
    to the size; with an effect, a rejection on the side opposite the truth is a
    wrong-sign rejection.
  - Everything is on the caller's reporting scale (relative-% for counts/revenue,
    level for Gaussian); `tau` is that rep's estimand on that scale.
"""

from __future__ import annotations

import math
from collections.abc import Callable
from statistics import NormalDist
from typing import NamedTuple, Protocol

import numpy as np


class _Ok(NamedTuple):
    """A successful replication with fields narrowed to concrete floats."""

    att: float
    lo: float
    hi: float
    se: float | None
    tau: float  # this replication's estimand on the reporting scale


def pooled_lift(effect: float, lifts: np.ndarray, cf_totals: np.ndarray) -> float:
    """Total incremental outcome over total counterfactual outcome for treated units
    with relative ``lifts`` and post-period counterfactual totals ``cf_totals``.
    Written as ``effect`` plus the counterfactual-weighted mean of ``lifts - effect``,
    so it is exactly ``effect`` when every lift equals it."""
    lifts = np.asarray(lifts, dtype=float)
    cf_totals = np.asarray(cf_totals, dtype=float)
    return float(effect + np.sum((lifts - effect) * cf_totals) / np.sum(cf_totals))


def _z(alpha: float) -> float:
    return NormalDist().inv_cdf(1.0 - alpha / 2.0)


def _interval_score(lo: float, hi: float, tau: float, alpha: float) -> float:
    """Gneiting-Raftery interval score: width plus a linear miscoverage penalty
    (lower is better)."""
    s = hi - lo
    if tau < lo:
        s += (2.0 / alpha) * (lo - tau)
    elif tau > hi:
        s += (2.0 / alpha) * (tau - hi)
    return s


class _PointMetrics(NamedTuple):
    bias: float | None
    variance: float | None
    rmse: float | None
    mc_se_bias: float | None
    mc_se_rmse: float | None


class _IntervalMetrics(NamedTuple):
    interval_score: float | None
    mc_se_is: float | None
    mean_width: float | None
    se_over_sd: float | None


class _RateMetrics(NamedTuple):
    coverage: float | None
    mc_se_coverage: float | None
    reject_rate: float | None
    mc_se_reject: float | None
    lift_rate: float | None
    mc_se_lift: float | None
    drop_rate: float | None
    mc_se_drop: float | None
    wrong_sign_rate: float | None
    mc_se_wrong_sign: float | None


def _point_metrics(ok: list[_Ok]) -> _PointMetrics:
    """Bias, variance, RMSE (+ MC-SEs). rmse^2 = bias^2 + variance exactly."""
    if not ok:
        return _PointMetrics(None, None, None, None, None)
    errs = np.array([o.att - o.tau for o in ok], dtype=float)
    bias = float(errs.mean())
    mse = float(np.mean(errs * errs))
    rmse = math.sqrt(mse)
    mc_se_bias = mc_se_rmse = None
    if len(ok) > 1:
        mc_se_bias = float(errs.std(ddof=1) / math.sqrt(len(ok)))
        mc_se_mse = float((errs * errs).std(ddof=1) / math.sqrt(len(ok)))
        mc_se_rmse = mc_se_mse / (2.0 * rmse) if rmse > 0.0 else None
    return _PointMetrics(bias, mse - bias * bias, rmse, mc_se_bias, mc_se_rmse)


def _se_over_sd(ok: list[_Ok], alpha: float) -> float | None:
    """Mean reported SE (or half-width/z for interval-only fits) over the sampling SD."""
    atts = np.array([o.att for o in ok], dtype=float)
    sd = float(atts.std(ddof=1))
    if sd <= 0.0:
        return None
    z = _z(alpha)
    proxies = np.array(
        [o.se if o.se is not None else (o.hi - o.lo) / (2.0 * z) for o in ok],
        dtype=float,
    )
    return float(proxies.mean() / sd)


def _interval_metrics(ok: list[_Ok], alpha: float) -> _IntervalMetrics:
    """Interval score (+ MC-SE), mean width, and the SE/SD ratio."""
    if not ok:
        return _IntervalMetrics(None, None, None, None)
    is_vals = np.array([_interval_score(o.lo, o.hi, o.tau, alpha) for o in ok])
    mean_width = float(np.mean([o.hi - o.lo for o in ok]))
    mc_se_is = se_over_sd = None
    if len(ok) > 1:
        mc_se_is = float(is_vals.std(ddof=1) / math.sqrt(len(ok)))
        se_over_sd = _se_over_sd(ok, alpha)
    return _IntervalMetrics(float(is_vals.mean()), mc_se_is, mean_width, se_over_sd)


def _binomial_se(rate: float, n: int) -> float:
    return math.sqrt(rate * (1.0 - rate) / n)


def _rate_metrics(ok: list[_Ok], n: int) -> _RateMetrics:
    """Coverage and rejection over the FULL denominator (failures count against them).
    Rejections split into lifts (interval above 0) and drops (below 0), which add up to
    the rejection rate when every interval has lo <= hi; the wrong-sign rate counts the
    ones opposite a nonzero truth, and is None when every truth is 0."""
    if not n:
        return _RateMetrics(*[None] * 10)
    coverage = sum(1 for o in ok if o.lo <= o.tau <= o.hi) / n
    reject_rate = sum(1 for o in ok if not (o.lo <= 0.0 <= o.hi)) / n
    lift_rate = sum(1 for o in ok if o.lo > 0.0) / n
    drop_rate = sum(1 for o in ok if o.hi < 0.0) / n
    wrong_sign_rate = wrong_sign_se = None
    if any(o.tau != 0.0 for o in ok):
        wrong = sum(1 for o in ok if (o.lo > 0.0 > o.tau) or (o.hi < 0.0 < o.tau))
        wrong_sign_rate = wrong / n
        wrong_sign_se = _binomial_se(wrong_sign_rate, n)
    return _RateMetrics(
        coverage,
        _binomial_se(coverage, n),
        reject_rate,
        _binomial_se(reject_rate, n),
        lift_rate,
        _binomial_se(lift_rate, n),
        drop_rate,
        _binomial_se(drop_rate, n),
        wrong_sign_rate,
        wrong_sign_se,
    )


class RepMetrics(NamedTuple):
    """The metric bundle for one cell, from aligned per-rep arrays. Handles per-rep
    truth (``taus[i]`` may vary) and constant truth alike; the single result of the
    metric math that both runner adapters embed into their rows."""

    n_ok: int
    bias: float | None
    variance: float | None
    rmse: float | None
    mc_se_bias: float | None
    mc_se_rmse: float | None
    interval_score: float | None
    mc_se_is: float | None
    mean_width: float | None
    se_over_sd: float | None
    coverage: float | None
    mc_se_coverage: float | None
    reject_rate: float | None  # size when taus are 0, power otherwise
    mc_se_reject: float | None
    lift_rate: float | None  # intervals above 0: the false lift rate when taus are 0
    mc_se_lift: float | None
    drop_rate: float | None  # intervals below 0: the false drop rate when taus are 0
    mc_se_drop: float | None
    wrong_sign_rate: float | None  # rejections opposite tau; None when taus are 0
    mc_se_wrong_sign: float | None


def rep_metrics(
    atts: list[float],
    los: list[float],
    his: list[float],
    ses: list[float | None],
    taus: list[float],
    alpha: float,
    n: int | None = None,
) -> RepMetrics:
    """Compute the metric set from aligned per-rep arrays: point estimate, CI bounds,
    reported SE (or None -> half-width/z proxy), and this rep's estimand ``tau``. ``n``
    is the coverage/rejection denominator (defaults to ``len(atts)``); pass the full
    attempted-rep count so failed reps count against coverage/power."""
    ok = [_Ok(a, lo, hi, se, t) for a, lo, hi, se, t in zip(atts, los, his, ses, taus)]
    denom = len(ok) if n is None else n
    pt = _point_metrics(ok)
    iv = _interval_metrics(ok, alpha)
    rt = _rate_metrics(ok, denom)
    return RepMetrics(
        n_ok=len(ok),
        bias=pt.bias,
        variance=pt.variance,
        rmse=pt.rmse,
        mc_se_bias=pt.mc_se_bias,
        mc_se_rmse=pt.mc_se_rmse,
        interval_score=iv.interval_score,
        mc_se_is=iv.mc_se_is,
        mean_width=iv.mean_width,
        se_over_sd=iv.se_over_sd,
        coverage=rt.coverage,
        mc_se_coverage=rt.mc_se_coverage,
        reject_rate=rt.reject_rate,
        mc_se_reject=rt.mc_se_reject,
        lift_rate=rt.lift_rate,
        mc_se_lift=rt.mc_se_lift,
        drop_rate=rt.drop_rate,
        mc_se_drop=rt.mc_se_drop,
        wrong_sign_rate=rt.wrong_sign_rate,
        mc_se_wrong_sign=rt.mc_se_wrong_sign,
    )


# --------------------------------------------------------------------------- #
# Canonical metric set. A runner emits these columns from a method's (null-variant,
# effect-variant) metric pair: size is the null-variant rejection, power the effect-
# variant rejection, and the accuracy/interval metrics come from the effect variant.
# --------------------------------------------------------------------------- #
class HasMetrics(Protocol):
    """Structural type for anything the specs read, such as ``RepMetrics`` (the bundle
    from ``rep_metrics``), so a spec applies without importing a concrete row type.
    Members are read-only properties so the immutable ``RepMetrics`` NamedTuple
    satisfies it."""

    @property
    def rmse(self) -> float | None: ...
    @property
    def interval_score(self) -> float | None: ...
    @property
    def coverage(self) -> float | None: ...
    @property
    def reject_rate(self) -> float | None: ...
    @property
    def lift_rate(self) -> float | None: ...
    @property
    def drop_rate(self) -> float | None: ...
    @property
    def wrong_sign_rate(self) -> float | None: ...
    @property
    def bias(self) -> float | None: ...
    @property
    def variance(self) -> float | None: ...
    @property
    def se_over_sd(self) -> float | None: ...
    @property
    def mean_width(self) -> float | None: ...


MetricSpec = list[tuple[str, Callable[[HasMetrics, HasMetrics], float | None]]]

# Canonical benchmark metric set. Order: the two primaries (RMSE, interval score),
# then size and its split into false lifts and false drops, then the secondaries.
# Size and its split are the null-variant rejections; every other metric comes from
# the effect variant. Power is at the study's single effect level and counts
# rejections either way; wrong_sign_rate is the part on the wrong side. MDE80 needs an
# effect grid and is not part of this set.
CANONICAL_METRICS: MetricSpec = [
    ("rmse", lambda null, eff: eff.rmse),
    ("interval_score", lambda null, eff: eff.interval_score),
    ("size", lambda null, eff: null.reject_rate),
    ("false_lift_rate", lambda null, eff: null.lift_rate),
    ("false_drop_rate", lambda null, eff: null.drop_rate),
    ("coverage", lambda null, eff: eff.coverage),
    ("power", lambda null, eff: eff.reject_rate),
    ("wrong_sign_rate", lambda null, eff: eff.wrong_sign_rate),
    ("bias", lambda null, eff: eff.bias),
    ("variance", lambda null, eff: eff.variance),
    ("se_over_sd", lambda null, eff: eff.se_over_sd),
]


def emit_metric_set(
    spec: MetricSpec, null: HasMetrics, effect: HasMetrics
) -> dict[str, float | None]:
    """Apply a metric-set spec to a method's null- and effect-variant metrics (a
    ``RepMetrics``), returning an ordered {column: value} dict."""
    return {col: fn(null, effect) for col, fn in spec}


# --------------------------------------------------------------------------- #
# Size gate (one-sided Bonferroni) and detection (MDE80). Pure; no result type.
# --------------------------------------------------------------------------- #
def size_gate_critical_count(alpha: float, n_reps: int, n_tests: int) -> int:
    """Exact one-sided Bonferroni size gate: the smallest null-rejection count k* in
    ``n_reps`` reps with ``P(Bin(n_reps, alpha) >= k*) <= alpha / n_tests``. At
    alpha=0.05, R=500, C=32 this is k*=41 (rate ~0.082)."""
    if n_tests <= 0 or n_reps <= 0:
        raise ValueError(
            f"size_gate_critical_count needs n_tests > 0 and n_reps > 0; got "
            f"n_tests={n_tests}, n_reps={n_reps}"
        )
    alpha_star = alpha / n_tests
    cum = 0.0
    for k in range(n_reps, -1, -1):  # accumulate the upper tail P(X >= k)
        cum += math.comb(n_reps, k) * alpha**k * (1.0 - alpha) ** (n_reps - k)
        if cum > alpha_star:
            return k + 1
    return 0


def size_violation(reject_count: int | None, critical_count: int | None) -> bool:
    """Whether a size cell's null-rejection COUNT reaches the exact-binomial gate.
    False when there is no gate (``critical_count`` is None)."""
    return (
        reject_count is not None
        and critical_count is not None
        and reject_count >= critical_count
    )


def mde80(points: list[tuple[float, float]]) -> float | None:
    """Smallest effect reaching 80% power, by linear interpolation over the power
    curve ``[(effect, power), ...]``. Returns ``None`` if 80% is never reached."""
    pts = sorted(points)
    if not pts:
        return None
    if pts[0][1] >= 0.80:
        return pts[0][0]
    for (e0, p0), (e1, p1) in zip(pts, pts[1:]):
        if p1 >= 0.80:
            if p1 <= p0:  # non-increasing crossing: report the reaching point
                return e1
            return e0 + (0.80 - p0) / (p1 - p0) * (e1 - e0)
    return None
