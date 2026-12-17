# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Vote-threshold CI merger (https://arxiv.org/pdf/2401.09379).

Given ``K`` 1-D CIs and ``tau`` in ``[1, K]``, the merged CI is the set of
points contained in at least ``K / tau`` inputs::

    {x : #{j : x in CI_j} >= K/tau}

Since vote counts are integers, this requires at least ``ceil(K / tau)`` votes.
``tau=1`` gives the full intersection, ``tau=2`` gives the usual (tie-inclusive)
majority rule, and ``tau=K`` gives the union. ``tau`` need not be an integer.
The result is generally a union of disjoint sub-intervals (not necessarily a
single contiguous interval), so we return both the full union and its convex
hull for callers that want a single ``(lower, upper)``.

**Coverage guarantee.** The bound holds *only if the inputs are genuine
``1-alpha`` CIs. If ``m = ceil(K / tau)``, the merged set (and its hull) has
coverage at least ``1 - K*alpha/(K-m+1)``. The default ``tau=2`` is the
majority-vote construction (including ties when ``K`` is even). Thus ``tau=1``
gives the Bonferroni bound ``1-K*alpha``, while ``tau=K`` preserves ``1-alpha``.
See :func:`merged_confidence_level` and the cited paper for details.

Two layers:
  * ``majority_vote_union`` / ``majority_vote_hull`` -- the raw interval core,
    operating on ``(lower, upper)`` tuples.
  * :func:`merge` -- the typed wrapper: takes ``InferenceResult`` inputs (so each
    interval carries its confidence level + engine name), checks the levels
    agree, validates the intervals, and returns a single ``InferenceResult`` with
    the adjusted finite-``K`` confidence guarantee.

``InferenceResult`` holds an interval, not a general confidence set, so this
merger accepts bounded intervals only: it rejects intentionally open one-sided
results and two-sided results that failed to localize to finite bounds.
"""

from __future__ import annotations

import math
from collections.abc import Sequence
from statistics import median

from .result import InferenceResult

Interval = tuple[float, float]

# Confidence levels within this absolute tolerance are treated as equal.
_LEVEL_TOL: float = 1e-9


def _resolve_tau(num_inputs: int, tau: float | None) -> float:
    """Validate ``tau`` and resolve the default majority setting."""
    resolved = min(2.0, float(num_inputs)) if tau is None else tau
    if not math.isfinite(resolved) or not 1.0 <= resolved <= num_inputs:
        raise ValueError(f"tau must be finite and in [1, {num_inputs}], got {resolved}")
    return resolved


def _minimum_votes(num_inputs: int, tau: float) -> int:
    """Resolve ``ceil(K / tau)`` without crossing a near-integer float boundary."""
    quotient = num_inputs / tau
    nearest_integer = round(quotient)
    if abs(quotient - nearest_integer) <= math.ulp(quotient):
        return nearest_integer
    return math.ceil(quotient)


def majority_vote_union(
    cis: Sequence[Interval], tau: float | None = None
) -> list[Interval]:
    """Returns the union of sub-intervals receiving at least `K / tau` votes.

    Since vote counts are integers, a region is kept when it is contained in at
    least `ceil(K / tau)` inputs. `tau=1` gives the full intersection and
    `tau=K` gives the union. Inputs are closed intervals, so qualifying
    singleton components are retained: if two votes are required, `[0, 1]` and
    `[1, 2]` merge to the singleton `{1}`, represented as `(1, 1)`.

    Args:
        cis: The `K` input confidence intervals as `(lower, upper)` pairs.
        tau: Vote threshold in `[1, K]`, not necessarily an integer; defaults to
            2 (tie-inclusive majority), or 1 for a single input.

    Returns:
        The merged region as a sorted list of disjoint `(lower, upper)`
        sub-intervals; empty if `cis` is empty or no point receives enough
        votes.

    Raises:
        ValueError: An interval is non-finite or inverted, or `tau` is outside
            `[1, K]`.
    """
    if not cis:
        return []
    for index, (lower, upper) in enumerate(cis):
        if not (math.isfinite(lower) and math.isfinite(upper)):
            raise ValueError(f"non-finite interval at index {index}: {(lower, upper)}")
        if lower > upper:
            raise ValueError(f"inverted interval at index {index}: {(lower, upper)}")
    k = len(cis)
    resolved_tau = _resolve_tau(k, tau)
    min_votes = _minimum_votes(k, resolved_tau)

    starts: dict[float, int] = {}
    ends: dict[float, int] = {}
    for lower, upper in cis:
        starts[lower] = starts.get(lower, 0) + 1
        ends[upper] = ends.get(upper, 0) + 1

    endpoints = sorted(starts.keys() | ends.keys())
    pieces: list[Interval] = []
    active_before = 0
    for index, endpoint in enumerate(endpoints):
        endpoint_votes = active_before + starts.get(endpoint, 0)
        if endpoint_votes >= min_votes:
            pieces.append((endpoint, endpoint))

        active_after = endpoint_votes - ends.get(endpoint, 0)
        if index < len(endpoints) - 1 and active_after >= min_votes:
            pieces.append((endpoint, endpoints[index + 1]))
        active_before = active_after

    keep: list[Interval] = []
    for lower, upper in pieces:
        if keep and lower <= keep[-1][1]:
            keep[-1] = (keep[-1][0], max(keep[-1][1], upper))
        else:
            keep.append((lower, upper))
    return keep


def majority_vote_hull(
    cis: Sequence[Interval], tau: float | None = None
) -> Interval | None:
    """Returns the convex hull of `majority_vote_union`.

    Args:
        cis: The input confidence intervals as `(lower, upper)` pairs.
        tau: Passed through to `majority_vote_union`.

    Returns:
        A single `(lower, upper)` spanning the merged region, or None if the
        vote-threshold union is empty.
    """
    parts = majority_vote_union(cis, tau=tau)
    if not parts:
        return None
    return (min(lo for lo, _ in parts), max(hi for _, hi in parts))


def merged_confidence_level(
    num_inputs: int, input_level: float, tau: float | None = None
) -> float:
    """Returns the guaranteed coverage of the merged set of `num_inputs` CIs.

    A point survives when at least `m = ceil(K / tau)` inputs contain it, so the
    true value is dropped only when at least `K - m + 1` inputs miss it. Since
    each input misses with probability at most `alpha`, Markov's inequality
    gives::

        merged_level >= 1 - K * alpha / (K - ceil(K / tau) + 1)

    `tau=1` gives the Bonferroni intersection bound `1 - K * alpha`; `tau=K`
    gives the union bound `1 - alpha`.

    Args:
        num_inputs: Number of input CIs, `K`.
        input_level: The shared confidence level of each input, `1 - alpha`.
        tau: Vote threshold in `[1, K]`, not necessarily an integer; it takes
            effect through `ceil(K / tau)`. Defaults to 2, or 1 for a single
            input.

    Returns:
        The guaranteed merged confidence level, in `[0, 1]`.

    Raises:
        ValueError: `num_inputs` is not positive, `input_level` is outside
            `[0, 1]`, or `tau` is outside `[1, K]`.
    """
    if num_inputs <= 0:
        raise ValueError(f"num_inputs must be positive, got {num_inputs}")
    if not 0.0 <= input_level <= 1.0:
        raise ValueError(f"input_level must be in [0, 1], got {input_level}")
    k = num_inputs
    resolved_tau = _resolve_tau(k, tau)
    min_votes = _minimum_votes(k, resolved_tau)
    misses_to_drop = k - min_votes + 1
    alpha = 1.0 - input_level
    merged_alpha = min(1.0, alpha * k / misses_to_drop)
    return 1.0 - merged_alpha


def merge(
    results: Sequence[InferenceResult], tau: float | None = None
) -> InferenceResult:
    """Merges per-engine CIs by vote threshold into one `InferenceResult`.

    The inputs are merged as like-for-like `1 - alpha` CIs, so they must share a
    confidence level. The result's `ci` is the convex hull of the vote-threshold
    union (the smallest interval containing the merged set), its `value` is the
    median of the input point estimates, and its `confidence_level` is the
    adjusted guarantee from `merged_confidence_level`.

    Args:
        results: The per-engine CIs to merge: non-empty, sharing a confidence
            level in `[0, 1]`, with finite, non-inverted bounds. Open one-sided
            intervals are not supported.
        tau: Vote threshold in `[1, K]`, not necessarily an integer; defaults to
            2, or 1 for a single input.

    Returns:
        The merged CI at the adjusted confidence level, with `ci_method` and
        `name` both "majority_vote". `extras` carries `union_parts` (the
        disjoint sub-intervals), `n_inputs`, `input_confidence_level`, `tau`,
        `min_votes` and the input engine `names`.

    Raises:
        ValueError: `results` is empty, a level is outside `[0, 1]`, the levels
            disagree, an interval is non-finite or inverted, `tau` is outside
            `[1, K]`, or no point receives enough votes.
    """
    if not results:
        raise ValueError("merge requires at least one InferenceResult")

    reference_level = results[0].confidence_level
    for r in results:
        if not 0.0 <= r.confidence_level <= 1.0:
            raise ValueError(
                f"confidence_level must be in [0, 1], got {r.confidence_level} "
                f"in input {r.name!r}"
            )
        if abs(r.confidence_level - reference_level) > _LEVEL_TOL:
            raise ValueError(
                "all inputs must share a confidence_level; got "
                f"{sorted({res.confidence_level for res in results})}"
            )
    # Use the weakest accepted level so tolerance can never overstate coverage.
    input_level = min(r.confidence_level for r in results)
    resolved_tau = _resolve_tau(len(results), tau)
    min_votes = _minimum_votes(len(results), resolved_tau)
    cis: list[Interval] = [r.ci for r in results]
    parts = majority_vote_union(cis, tau=resolved_tau)
    if not parts:
        raise ValueError(
            "vote-threshold merge is empty: no point receives at least "
            f"{min_votes} votes."
        )
    hull = (parts[0][0], parts[-1][1])
    out_level = merged_confidence_level(len(results), input_level, tau=resolved_tau)

    return InferenceResult(
        value=float(median(r.value for r in results)),
        lower_ci=hull[0],
        upper_ci=hull[1],
        confidence_level=out_level,
        ci_method="majority_vote",
        name="majority_vote",
        extras={
            "union_parts": parts,
            "n_inputs": len(results),
            "input_confidence_level": input_level,
            "tau": resolved_tau,
            "min_votes": min_votes,
            "names": [r.name for r in results],
        },
    )


__all__ = [
    "majority_vote_union",
    "majority_vote_hull",
    "merged_confidence_level",
    "merge",
]
