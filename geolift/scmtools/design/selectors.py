# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Factor-model and random selectors for experiment design.

The two factor rules score a treated arm by the relative prediction variance of its
counterfactual under a factor model with per-unit noise:
`(sum of treated noise + mu' I^-1 mu) / (treated level)^2`, where `mu` sums the
treated units' loadings and `I` is the factor information of the units that
predict it.

- Treated cost arm (`select_treated_cost_arm`): score each candidate alone,
  with `I` from every fitted unit, then add units to the treated arm in score
  order until the target cost and the minimum count are both reached.
- Donor cost arm (`select_donor_cost_arm`): grow the donor arm one unit at a
  time, each step taking the unit that most lowers the treated arm's score, with
  `I` from the current donors, until the target cost and the minimum count are
  both reached.

Units arrive in ascending order; ties keep the earliest. Non-finite scores
raise."""

from __future__ import annotations

from collections.abc import Hashable, Sequence
from dataclasses import dataclass, field

import numpy as np
import pandas as pd


_FACTOR_COUNT = 4
_NOISE_FLOOR = 1e-9
_RIDGE = 1e-6
_LEVEL_FLOOR = 1e-9


@dataclass(frozen=True)
class FactorFit:
    """Per-unit factor loadings, idiosyncratic noise and mean level, row-aligned
    with `unit_ids`."""

    unit_ids: tuple[Hashable, ...]
    loadings: np.ndarray
    noise: np.ndarray
    levels: np.ndarray
    _rows: dict[Hashable, int] = field(init=False, repr=False, compare=False)

    def __post_init__(self) -> None:
        object.__setattr__(
            self, "_rows", {unit: i for i, unit in enumerate(self.unit_ids)}
        )

    def row(self, unit: Hashable) -> int:
        return self._rows[unit]


def fit_factors(outcomes: pd.DataFrame) -> FactorFit:
    """SVD factor model of a double-demeaned unit-by-date matrix."""
    raw = outcomes.to_numpy(dtype=float)
    matrix = raw - raw.mean(0, keepdims=True) - raw.mean(1, keepdims=True) + raw.mean()
    # The double-demeaned matrix has rank at most min(n, T) - 1, so k must stay
    # below it to leave a residual to estimate the noise from.
    k = max(1, min(_FACTOR_COUNT, min(matrix.shape) - 2))
    u, s, vt = np.linalg.svd(matrix, full_matrices=False)
    loadings = u[:, :k] * s[:k]
    residual = matrix - loadings @ vt[:k]
    return FactorFit(
        unit_ids=tuple(outcomes.index),
        loadings=loadings,
        noise=residual.var(1) + _NOISE_FLOOR,
        levels=raw.sum(1) / max(raw.shape[1], 1),
    )


def _fisher_inv(loadings: np.ndarray, noise: np.ndarray) -> np.ndarray:
    k = loadings.shape[1]
    return np.linalg.inv((loadings / noise[:, None]).T @ loadings + _RIDGE * np.eye(k))


def select_treated_cost_arm(
    fit: FactorFit,
    costs: pd.Series,
    candidates: Sequence[Hashable],
    target: float,
    min_count: int = 0,
) -> list[Hashable] | None:
    """Treated units chosen from `candidates`, at least `min_count` of them, or
    `None` when the candidates cannot reach `target` cost and `min_count`."""
    info_inv = _fisher_inv(fit.loadings, fit.noise)
    score: dict[Hashable, float] = {}
    for unit in candidates:
        i = fit.row(unit)
        loading = fit.loadings[i]
        level = max(float(fit.levels[i]), _LEVEL_FLOOR)
        score[unit] = (fit.noise[i] + float(loading @ info_inv @ loading)) / level**2
    if not all(np.isfinite(value) for value in score.values()):
        raise FloatingPointError("non-finite treated-cost-arm selector score")
    chosen: list[Hashable] = []
    cumulative = 0.0
    for unit in sorted(candidates, key=score.__getitem__):
        if cumulative >= target and len(chosen) >= min_count:
            break
        chosen.append(unit)
        cumulative += float(costs.loc[unit])
    return chosen if cumulative >= target and len(chosen) >= min_count else None


def select_donor_cost_arm(
    fit: FactorFit,
    costs: pd.Series,
    candidates: Sequence[Hashable],
    target: float,
    forced_donors: Sequence[Hashable] = (),
    min_count: int = 0,
) -> list[Hashable] | None:
    """Treated units left once the donor arm reaches `target` cost and holds at
    least `min_count` units, or `None` when it cannot without emptying the
    treated arm. `costs` covers the whole universe; `candidates` are the
    eligible donor units, added to `forced_donors`."""
    loadings, noise, levels = fit.loadings, fit.noise, fit.levels
    donors = list(forced_donors)
    donor_set = set(donors)
    treated = [unit for unit in costs.index if unit not in donor_set]
    rows = [fit.row(unit) for unit in treated]
    mu_treated = loadings[rows].sum(axis=0)
    noise_treated = float(noise[rows].sum())
    level_treated = float(sum(float(levels[i]) for i in rows))
    held = [fit.row(unit) for unit in donors]
    info_inv = (
        _fisher_inv(loadings[held], noise[held])
        if held
        else np.eye(loadings.shape[1]) / _RIDGE
    )
    remaining = list(candidates)
    donor_cost = float(costs.loc[donors].sum())
    while (donor_cost < target or len(donors) < min_count) and remaining:
        best: tuple[float, Hashable, np.ndarray] | None = None
        for unit in remaining:
            i = fit.row(unit)
            loading = loadings[i]
            scale = 1.0 / noise[i]
            projected = info_inv @ loading
            # Sherman-Morrison; the denominator is at least 1 for positive noise.
            denom = 1.0 + scale * float(loading @ projected)
            updated_inv = info_inv - scale * np.outer(projected, projected) / denom
            updated_mu = mu_treated - loading
            updated_level = level_treated - float(levels[i])
            if updated_level <= 0:
                continue
            objective = (
                noise_treated
                - float(noise[i])
                + float(updated_mu @ updated_inv @ updated_mu)
            ) / updated_level**2
            if not np.isfinite(objective):
                raise FloatingPointError("non-finite donor-cost-arm selector objective")
            if best is None or objective < best[0]:
                best = (objective, unit, updated_inv)
        if best is None:
            return None
        _, unit, info_inv = best
        i = fit.row(unit)
        remaining.remove(unit)
        treated.remove(unit)
        donors.append(unit)
        donor_cost += float(costs.loc[unit])
        mu_treated = mu_treated - loadings[i]
        noise_treated -= float(noise[i])
        level_treated -= float(levels[i])
    reached = donor_cost >= target and len(donors) >= min_count
    return treated if reached and treated else None


def select_random_cost_arm(
    costs: pd.Series,
    candidates: Sequence[Hashable],
    target: float,
    rng: np.random.Generator,
    forced: Sequence[Hashable] = (),
    min_count: int = 0,
    *,
    budget_aware: bool = False,
) -> list[Hashable] | None:
    """Fill the cost arm in random order, retaining a unit in the other arm.

    If a random prefix can reach the target only by emptying the other arm,
    reserve the cheapest candidate instead. A feasible target is then reached
    without rejecting the draw or overriding forced assignments.

    With `budget_aware`, prefer units that fit the unfilled target, choosing
    uniformly among them. When none fits, take the smallest crossing unit.
    """
    if budget_aware:
        return _select_budget_aware_cost_arm(
            costs, candidates, target, rng, forced, min_count
        )
    chosen = list(forced)
    cumulative = float(costs.loc[chosen].sum())
    order = [candidates[int(i)] for i in rng.permutation(len(candidates))]
    if len(chosen) + len(order) == len(costs) and order:
        spare = min(order, key=lambda unit: float(costs.loc[unit]))
        prefix = 0.0
        for unit in order[:-1]:
            prefix += float(costs.loc[unit])
        if cumulative + prefix < target or len(chosen) + len(order) - 1 < min_count:
            order.remove(spare)
    for unit in order:
        if cumulative >= target and len(chosen) >= min_count:
            break
        chosen.append(unit)
        cumulative += float(costs.loc[unit])
    return (
        chosen
        if cumulative >= target and min_count <= len(chosen) < len(costs) and chosen
        else None
    )


def _select_budget_aware_cost_arm(
    costs: pd.Series,
    candidates: Sequence[Hashable],
    target: float,
    rng: np.random.Generator,
    forced: Sequence[Hashable],
    min_count: int,
) -> list[Hashable] | None:
    """Sample only extensions that can still reach the target with both arms
    nonempty. `spare_budget` is the largest unit the other arm can keep."""
    chosen = list(forced)
    cumulative = float(costs.loc[chosen].sum())
    remaining = list(candidates)
    needs_spare = len(chosen) + len(remaining) == len(costs)
    spare_budget = cumulative + float(costs.loc[remaining].sum()) - target
    while (cumulative < target or len(chosen) < min_count) and remaining:
        eligible = remaining
        if needs_spare:
            spares = [
                unit for unit in remaining if float(costs.loc[unit]) <= spare_budget
            ]
            if not spares:
                return None
            if len(spares) == 1:
                eligible = [unit for unit in remaining if unit != spares[0]]
        if not eligible:
            return None
        fitting = [
            unit for unit in eligible if float(costs.loc[unit]) <= target - cumulative
        ]
        unit = (
            fitting[int(rng.integers(len(fitting)))]
            if fitting
            else min(eligible, key=lambda unit: float(costs.loc[unit]))
        )
        chosen.append(unit)
        cumulative += float(costs.loc[unit])
        remaining.remove(unit)
    return (
        chosen
        if cumulative >= target
        and 0 < len(chosen) < len(costs)
        and len(chosen) >= min_count
        else None
    )
