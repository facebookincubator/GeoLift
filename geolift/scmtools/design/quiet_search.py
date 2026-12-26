# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Quiet search: a treated arm chosen from daily outcomes alone, for a design
that withholds the treatment from a share of the outcome (a go-dark holdout).

An arm is quiet when its outcome is expected to move with the other units'
over the test, so a gap between the two during the test is the effect and not
ordinary drift. Nothing is fitted; with tens of units, such as the US states,
a search takes under a second.

1. From the days before the test, estimate how pairs of units drift against
   the total over a window of `days`. The estimate is a fixed mix of five parts
   (`_WEIGHTS`): noise by unit size, growth over the whole history, weekly
   movements of the last year, the latest window's own move, and a little for
   every unit alike.
2. The expected squared gap between any arm and the other units is then one
   quadratic form, so thousands of arms are scored at once.
3. Draw `_POOL` random arms whose outcome share is between the target and the
   target + `_OVER`, keep those with no more units than the median draw, take
   the `_STARTS` with the smallest expected gap and improve each by swapping,
   adding or dropping one unit at a time. The best one is the arm.
4. Guard: if that arm has a unit that is nearly always zero, search again with
   such units barred. A unit is nearly always zero when, at its rate over the
   last year, it would be positive on fewer than `_POSITIVE_DAYS` days of the
   test. Barred units stay with the other units. If too few units are left the
   bar is lowered step by step, and if no arm is found even then the first
   one is kept. A unit with no outcome in the last year is never chosen."""

from __future__ import annotations

from collections.abc import Hashable, Sequence

import numpy as np
import pandas as pd

from ..utils.main import warn_caller

# Mix of the five drift parts, fitted on past test windows of daily revenue by
# US state; "size noise" is the unit.
_WEIGHTS = {
    "alike": 0.00026,
    "size noise": 1.0,
    "growth": 0.0411,
    "weekly": 0.0557,
    "last window": 0.0121,
}
# Units with an outcome that must stay out of the arm, whatever is chosen.
_LEFT = 5
# With 3 positive days expected, a unit has about a 5% chance (exp(-3)) of
# being zero for the whole test.
_POSITIVE_DAYS = 3
_BASELINES = (28, 56, 91, 182, 365)
_POOL, _STARTS, _OVER = 4096, 24, 0.0125


def _drift_covariance(daily: np.ndarray, days: int) -> tuple[np.ndarray, np.ndarray]:
    """Each unit's outcome share and the drift covariance between units, in
    relative terms. `daily` is days by units and ends the day before the test."""
    year = daily[-365:]
    mean = year.mean(0)
    shares, active = mean / mean.sum(), mean > 1e-6 * mean.sum()

    def against_total(moves: np.ndarray) -> np.ndarray:
        return moves - (moves @ shares)[:, None]

    sums = np.vstack([np.zeros(daily.shape[1]), daily.cumsum(0)])
    ends = np.arange(len(daily), 91 + days, -7)
    starts = ends - days
    window = (sums[ends] - sums[starts]) / days
    growth = np.zeros_like(window)
    for baseline in _BASELINES:
        before = np.maximum(starts - baseline, 0)
        level = (sums[starts] - sums[before]) / (starts - before)[:, None]
        growth = growth + window / np.maximum(level, 1e-9) - 1
    growth = np.where(active, np.clip(growth / len(_BASELINES), -1, 3), 0)
    growth = against_total(growth)

    relative = np.where(active, year / np.where(active, mean, 1), 0)
    full_weeks = min(len(relative), 364) // 7
    weeks = relative[-7 * full_weeks :].reshape(full_weeks, 7, -1).mean(1)
    weeks = against_total(weeks - weeks.mean(0))

    day_noise = (against_total(np.diff(relative, axis=0)) ** 2).mean(0) / 2 / days
    size = np.log(np.where(active, shares, 1))
    trend = np.polyfit(size[active], np.log(np.maximum(day_noise[active], 1e-12)), 1)
    size_noise = np.where(active, np.exp(np.polyval(trend, size)), 0)

    w = _WEIGHTS
    diagonal = np.diag(w["alike"] * active + w["size noise"] * size_noise)
    covariance = diagonal + w["growth"] * growth.T @ growth / len(growth)
    covariance = (
        covariance
        + w["weekly"] * weeks.T @ weeks / len(weeks) / (days / 7)
        + w["last window"] * growth[:1].T @ growth[:1]
    )
    return shares, covariance


def _expected_gap(
    covariance: np.ndarray, arms: np.ndarray, shares: np.ndarray
) -> np.ndarray:
    """Expected squared gap of each arm (rows of `arms`) against the other
    units, each side weighted by outcome share."""
    arm_share = arms @ shares
    weights = (
        arms * shares / arm_share[:, None] - (~arms) * shares / (1 - arm_share)[:, None]
    )
    return ((weights @ covariance) * weights).sum(1)


def _random_arms(
    shares: np.ndarray,
    allowed: np.ndarray,
    target: float,
    min_count: int,
    rng: np.random.Generator,
    count: int,
    over: float,
) -> np.ndarray:
    """Up to `count` distinct arms: units in random order, skipping any that
    overshoots the band, until the target share and `min_count` are reached."""
    candidates = np.where(allowed)[0]
    found: dict[bytes, np.ndarray] = {}
    for _ in range(12):
        order = candidates[np.argsort(rng.random((2 * count, len(candidates))), axis=1)]
        arms = np.zeros((2 * count, len(shares)), bool)
        total, chosen = np.zeros(2 * count), np.zeros(2 * count, int)
        rows = np.arange(2 * count)
        for unit in order.T:
            reached = (total >= target) & (chosen >= min_count)
            take = ~reached & (total + shares[unit] <= target + over)
            arms[rows[take], unit[take]] = True
            total += np.where(take, shares[unit], 0)
            chosen += take
        for arm in arms[(total >= target) & (chosen >= min_count)]:
            found.setdefault(arm.tobytes(), arm)
            if len(found) == count:
                break
        if len(found) == count:
            break
    return np.array(list(found.values())).reshape(-1, len(shares))


def _improve(
    covariance: np.ndarray,
    arm: np.ndarray,
    shares: np.ndarray,
    allowed: np.ndarray,
    target: float,
    min_count: int,
    max_count: int,
    over: float,
    steps: int = 60,
) -> tuple[np.ndarray, float]:
    """Swap, add or drop one unit at a time while the expected gap falls."""
    best = _expected_gap(covariance, arm[None], shares)[0]
    for _ in range(steps):
        chosen, free = np.where(arm)[0], np.where(allowed & ~arm)[0]
        drop = np.r_[np.repeat(chosen, len(free)), chosen, np.full(len(free), -1)]
        add = np.r_[np.tile(free, len(chosen)), np.full(len(chosen), -1), free]
        share = (
            shares[arm].sum()
            - np.where(drop >= 0, shares[drop], 0)
            + np.where(add >= 0, shares[add], 0)
        )
        count = arm.sum() - (drop >= 0) + (add >= 0)
        fits = (
            (share >= target)
            & (share <= target + over)
            & (count >= min_count)
            & (count <= max_count)
        )
        drop, add = drop[fits], add[fits]
        if not len(drop):
            break
        moves, rows = np.repeat(arm[None], len(drop), 0), np.arange(len(drop))
        moves[rows[drop >= 0], drop[drop >= 0]] = False
        moves[rows[add >= 0], add[add >= 0]] = True
        gaps = _expected_gap(covariance, moves, shares)
        quietest = int(np.argmin(gaps))
        if gaps[quietest] >= best * (1 - 1e-9):
            break
        arm, best = moves[quietest], gaps[quietest]
    return arm, best


def _search(
    shares: np.ndarray,
    covariance: np.ndarray,
    allowed: np.ndarray,
    target: float,
    min_count: int,
    rng: np.random.Generator,
) -> np.ndarray | None:
    """The quietest arm made of the `allowed` units, or None when there is none."""
    for over in (_OVER, 0.025, 0.03):
        pool = _random_arms(shares, allowed, target, min_count, rng, _POOL, over)
        if len(pool):
            break
    else:
        return None
    max_count = max(int(np.median(pool.sum(1))), min_count)
    max_count = min(max_count, int((shares > 0).sum()) - _LEFT)
    pool = pool[pool.sum(1) <= max_count]
    if not len(pool):
        return None
    starts = np.argsort(_expected_gap(covariance, pool, shares))[:_STARTS]
    improved = (
        _improve(
            covariance, pool[start], shares, allowed, target, min_count, max_count, over
        )
        for start in starts
    )
    return min(improved, key=lambda result: result[1])[0]


def _no_arm(reason: str) -> list[Hashable]:
    warn_caller(f"quiet search found no treated arm: {reason}")
    return []


def select_quiet_cost_arm(
    outcomes: pd.DataFrame,
    cost_share: float,
    min_count: int,
    seed: int | Sequence[int] = 0,
    days: int = 28,
) -> list[Hashable]:
    """The treated units whose outcome is expected to move most like the other
    units' during the test, in the row order of `outcomes`.

    `outcomes` is unit by date: one row per unit, one column per day, oldest
    first, every day before the test and at least `92 + days` of them; a missing
    value counts as zero. A unit's cost is its outcome over the last 365 days.
    The arm holds between `cost_share` and `cost_share + 0.0125` of the total
    cost, in at least `min_count` units; the band widens, to `cost_share + 0.03`
    at most, only when no arm fits the narrow one. The same `outcomes` and
    `seed` always give the same arm.

    The rule was validated with `days=28` for tests of 14 to 35 days, so leave
    it at 28 whatever the test length.

    Returns an empty list, with a warning that says why, when no arm exists.
    """
    daily = np.nan_to_num(np.ascontiguousarray(outcomes.to_numpy(dtype=float).T))
    active = daily[-365:].sum(0) > 0
    if len(daily) < 92 + days:
        return _no_arm(f"only {len(daily)} days of history, needs {92 + days}")
    if active.sum() < min_count + _LEFT:
        return _no_arm(
            f"only {active.sum()} units have an outcome, needs {min_count + _LEFT}"
        )
    shares, covariance = _drift_covariance(daily, days)

    def search(allowed: np.ndarray) -> np.ndarray | None:
        rng = np.random.default_rng(seed)
        return _search(shares, covariance, allowed, cost_share, min_count, rng)

    positive_days = (daily[-365:] > 0).mean(0) * days
    arm = search(active)
    if arm is None:
        return _no_arm(
            f"no set of {min_count} or more units holds between "
            f"{cost_share:.0%} and {cost_share + 0.03:.0%} of the outcome"
        )
    if (positive_days[arm] < _POSITIVE_DAYS).any():
        for floor in (_POSITIVE_DAYS, _POSITIVE_DAYS / 2, _POSITIVE_DAYS / 4):
            guarded = search(active & (positive_days >= floor))
            if guarded is not None:
                arm = guarded
                break
    return [unit for unit, chosen in zip(outcomes.index, arm) if chosen]
