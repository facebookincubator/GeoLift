# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

from dataclasses import dataclass
from functools import partial
from itertools import chain, combinations, product
from math import comb, prod
from typing import Any, ClassVar, Iterator, Sequence, TYPE_CHECKING

import numpy as np
import pandas as pd
import scipy.stats as stats

from ..exceptions import _boundary
from ..utils.constants import (
    AVERAGE_EFFECT,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    validate_int,
)
from ._dispatch import redraw_refits, refit_counts
from ._staggered import minimum_remaining_donors
from .placebo import _require_inexact_treated_pre_fit, _STUDENTIZED_RMSPE_FLOOR_FRAC

if TYPE_CHECKING:
    from ..methods.staggered_sdid_model import CellFitRecord, StaggeredSDIDModel


Assignment = tuple[tuple[str, ...], ...]
_ENUMERATION_LIMIT = 10_000
_MAX_ATTEMPT_MULTIPLIER = 100
_MIN_FEASIBLE_ASSIGNMENTS = 20


@_boundary
@dataclass(frozen=True)
class StaggeredPlacebo:
    """Joint cell-aware, RMSPE-studentized staggered placebo inference.

    Attributes:
        name: Engine name, "staggered_placebo".
        iterations: Placebo assignments to draw, an int of at least 2; a study
            with one treated unit enumerates every donor instead.
        seed: Seed for the assignment generator, a non-negative int.
    """

    name: ClassVar[str] = "staggered_placebo"
    iterations: int = 200
    seed: int = 0

    def __post_init__(self) -> None:
        object.__setattr__(
            self, "iterations", validate_int("iterations", self.iterations, minimum=2)
        )
        object.__setattr__(self, "seed", validate_int("seed", self.seed, minimum=0))

    @property
    def label(self) -> str:
        """The spec label, equal to `name`."""
        return self.name

    def run(self, estimator: "StaggeredSDIDModel") -> dict[str, Any]:
        """Runs the placebo inference on a fitted model.

        Args:
            estimator: The fitted `StaggeredSDIDModel`.

        Returns:
            The bounds dict from `StaggeredPlaceboInference.compute_bounds`.
        """
        return StaggeredPlaceboInference().compute_bounds(
            estimator,
            iterations=self.iterations,
            seed=self.seed,
            enumeration_limit=_ENUMERATION_LIMIT,
            max_attempts=self.iterations * _MAX_ATTEMPT_MULTIPLIER,
            min_feasible_assignments=_MIN_FEASIBLE_ASSIGNMENTS,
        )


@dataclass(frozen=True)
class _CellPlaceboFit:
    effect: float
    pre_rmspe: float


class StaggeredPlaceboInference:
    """Joint placebo assignment and studentized interval for staggered SDID."""

    @staticmethod
    def _p_value(value: float, se: float, *, dof: int) -> float:
        if not np.isfinite(value) or not np.isfinite(se):
            return float("nan")
        if se == 0:
            return float(value == 0)
        statistic = abs(value / se)
        return float(2.0 * stats.t.sf(statistic, dof))

    @staticmethod
    def _is_common_pool(records: Sequence["CellFitRecord"]) -> bool:
        pools = {frozenset(record.donor_units) for record in records}
        return len(pools) == 1

    @staticmethod
    def _assignment_is_feasible(
        estimator: "StaggeredSDIDModel",
        assignment: Assignment,
    ) -> bool:
        assigned = [unit for cell_units in assignment for unit in cell_units]
        if len(set(assigned)) != len(assigned):
            return False
        assigned_set = set(assigned)
        return all(
            len(set(record.donor_units) - assigned_set)
            >= minimum_remaining_donors(len(estimator.cell_fits))
            for record in estimator.cell_fits
        )

    @staticmethod
    def _common_pool_assignments(
        estimator: "StaggeredSDIDModel",
        *,
        iterations: int,
        rng: np.random.Generator,
    ) -> list[Assignment]:
        records = estimator.cell_fits
        pool = records[0].donor_units
        if len(records) == 1 and len(records[0].treated_units) == 1:
            if len(pool) < 2:
                return []
            return [((unit,),) for unit in pool]
        sizes = [len(record.treated_units) for record in records]
        total_slots = sum(sizes)
        if total_slots + minimum_remaining_donors(len(records)) > len(pool):
            return []
        assignments: list[Assignment] = []
        for _ in range(iterations):
            selected = [
                pool[index]
                for index in rng.choice(len(pool), size=total_slots, replace=False)
            ]
            offset = 0
            cells: list[tuple[str, ...]] = []
            for size in sizes:
                cells.append(tuple(selected[offset : offset + size]))
                offset += size
            assignments.append(tuple(cells))
        return assignments

    @staticmethod
    def _enumerated_assignments(
        estimator: "StaggeredSDIDModel",
    ) -> list[Assignment]:
        choices = [
            list(combinations(record.donor_units, len(record.treated_units)))
            for record in estimator.cell_fits
        ]
        return [
            assignment
            for assignment in product(*choices)
            if StaggeredPlaceboInference._assignment_is_feasible(estimator, assignment)
        ]

    @staticmethod
    def _distinct_pool_assignments(
        estimator: "StaggeredSDIDModel",
        *,
        iterations: int,
        rng: np.random.Generator,
        enumeration_limit: int,
        max_attempts: int,
    ) -> tuple[list[Assignment], int, str]:
        records = estimator.cell_fits
        possible_counts = [
            comb(len(record.donor_units), len(record.treated_units))
            if len(record.donor_units) >= len(record.treated_units)
            else 0
            for record in records
        ]
        if 0 in possible_counts:
            return [], 0, "distinct_pool_infeasible"
        if prod(possible_counts) <= enumeration_limit:
            feasible = StaggeredPlaceboInference._enumerated_assignments(estimator)
            if not feasible:
                return [], 0, "distinct_pool_enumeration"
            if len(feasible) > iterations:
                selected = rng.choice(len(feasible), size=iterations, replace=False)
                feasible = [feasible[index] for index in selected]
            return feasible, len(feasible), "distinct_pool_enumeration"

        assignments: list[Assignment] = []
        attempts = 0
        while len(assignments) < iterations and attempts < max_attempts:
            attempts += 1
            proposal = tuple(
                tuple(
                    record.donor_units[index]
                    for index in rng.choice(
                        len(record.donor_units),
                        size=len(record.treated_units),
                        replace=False,
                    )
                )
                for record in records
            )
            if StaggeredPlaceboInference._assignment_is_feasible(estimator, proposal):
                assignments.append(proposal)
        return assignments, attempts, "distinct_pool_rejection"

    @staticmethod
    def _draw_assignments(
        estimator: "StaggeredSDIDModel",
        *,
        iterations: int,
        rng: np.random.Generator,
        enumeration_limit: int,
        max_attempts: int,
    ) -> tuple[list[Assignment], int, str]:
        if StaggeredPlaceboInference._is_common_pool(estimator.cell_fits):
            assignments = StaggeredPlaceboInference._common_pool_assignments(
                estimator, iterations=iterations, rng=rng
            )
            single_exact = (
                len(estimator.cell_fits) == 1
                and len(estimator.cell_fits[0].treated_units) == 1
            )
            if single_exact:
                attempts = len(assignments)
                proposal = (
                    "single_cell_exact" if assignments else "single_cell_infeasible"
                )
            else:
                attempts = iterations if assignments else 0
                proposal = (
                    "common_pool_direct" if assignments else "common_pool_infeasible"
                )
            return assignments, attempts, proposal
        assignments, attempts, proposal = (
            StaggeredPlaceboInference._distinct_pool_assignments(
                estimator,
                iterations=iterations,
                rng=rng,
                enumeration_limit=enumeration_limit,
                max_attempts=max_attempts,
            )
        )
        return assignments, attempts, proposal

    @staticmethod
    def _spare_assignments(
        estimator: "StaggeredSDIDModel",
        used: Sequence[Assignment],
        proposal: str,
        *,
        rng: np.random.Generator,
        max_attempts: int,
        proposed: list[int],
    ) -> Iterator[Assignment]:
        """Replacements for assignments whose refit fails numerically, from the
        same generator: further direct or rejection-sampled draws, or the
        enumerated assignments not yet used. An exact enumeration has none.
        Adds the proposals each replacement took to `proposed[0]`."""
        if proposal == "common_pool_direct":
            while True:
                proposed[0] += 1
                yield from StaggeredPlaceboInference._common_pool_assignments(
                    estimator, iterations=1, rng=rng
                )
        elif proposal == "distinct_pool_rejection":
            while max_attempts > 0:
                more, taken, _ = StaggeredPlaceboInference._distinct_pool_assignments(
                    estimator,
                    iterations=1,
                    rng=rng,
                    enumeration_limit=0,
                    max_attempts=max_attempts,
                )
                max_attempts -= taken
                proposed[0] += taken
                yield from more
        elif proposal == "distinct_pool_enumeration":
            seen = set(used)
            rest = [
                assignment
                for assignment in StaggeredPlaceboInference._enumerated_assignments(
                    estimator
                )
                if assignment not in seen
            ]
            for index in rng.permutation(len(rest)):
                proposed[0] += 1
                yield rest[index]

    @staticmethod
    def _fit_assignment(
        estimator: "StaggeredSDIDModel",
        assignment: Assignment,
        *,
        label: str,
    ) -> tuple[_CellPlaceboFit, ...]:
        assigned = {unit for cell_units in assignment for unit in cell_units}
        fits: list[_CellPlaceboFit] = []
        for record, placebo_units in zip(estimator.cell_fits, assignment):
            source_by_unit = dict(zip(record.donor_units, record.donor_source_units))
            donor_units = [unit for unit in record.donor_units if unit not in assigned]
            results = record.child._refit_block(
                treated_source_units=[source_by_unit[unit] for unit in placebo_units],
                donor_source_units=[source_by_unit[unit] for unit in donor_units],
                unit_regularization_parameter=None,
                synthetic_unit_prefix=f"{record.cell_id}_{label}_",
            )
            effect = float(results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].iloc[0])
            observed = results[KEY_OBSERVED].iloc[:, 0]
            predicted = results[KEY_PREDICTED].iloc[:, 0]
            residual = (
                observed.loc[observed.index < record.adoption_ds]
                - predicted.loc[predicted.index < record.adoption_ds]
            )
            fits.append(
                _CellPlaceboFit(
                    effect=effect,
                    pre_rmspe=float(np.sqrt(np.mean(np.square(residual.to_numpy())))),
                )
            )
        return tuple(fits)

    @staticmethod
    def _studentized_effects(
        estimator: "StaggeredSDIDModel",
        fits: Sequence[tuple[_CellPlaceboFit, ...]],
        *,
        floor_frac: float,
    ) -> pd.Series:
        effects = np.array(
            [[cell.effect for cell in draw] for draw in fits], dtype=float
        )
        rmspe = np.array(
            [[cell.pre_rmspe for cell in draw] for draw in fits], dtype=float
        )
        floors = floor_frac * np.median(rmspe, axis=0)
        denominators = np.maximum(rmspe, floors)
        observed_rmspe = np.array(
            [record.pre_rmspe for record in estimator.cell_fits], dtype=float
        )
        masses = np.array(
            [record.treated_period_mass for record in estimator.cell_fits], dtype=float
        )
        weights = masses / float(masses.sum())
        standardized = effects * observed_rmspe / denominators
        return pd.Series(standardized @ weights, dtype=float)

    @staticmethod
    def _unavailable_bounds(
        estimator: "StaggeredSDIDModel",
        *,
        proposals: int,
        valid_assignments: int,
        proposal: str,
        reason: str = "no_feasible_joint_assignments",
        refits: int = 0,
        successful_refits: int = 0,
    ) -> dict[str, Any]:
        return {
            "value": estimator.result().att,
            "lower_ci": float("nan"),
            "upper_ci": float("nan"),
            "confidence_level": estimator.confidence_level,
            "method": "clt",
            "ci_tails": estimator.ci_tails,
            "status": "inference_unavailable",
            "status_reason": reason,
            "proposals": proposals,
            "valid_assignments": valid_assignments,
            "proposal": proposal,
            **refit_counts(refits, successful_refits),
            "se": float("nan"),
            "p_value": float("nan"),
            "relative_lower_ci": float("nan"),
            "relative_upper_ci": float("nan"),
            "relative_se": float("nan"),
            "relative_p_value": float("nan"),
        }

    def compute_bounds(
        self,
        estimator: "StaggeredSDIDModel",
        *,
        iterations: int,
        seed: int,
        enumeration_limit: int,
        max_attempts: int,
        min_feasible_assignments: int,
    ) -> dict[str, Any]:
        """Computes the placebo interval on the staggered ATT.

        Args:
            estimator: The fitted `StaggeredSDIDModel`.
            iterations: Placebo assignments to draw; ignored when a single cell with one
                treated unit enumerates every donor.
            seed: Seed for the assignment generator.
            enumeration_limit: With distinct donor pools, enumerate every
                feasible joint assignment (keeping a random `iterations` if more) when
                the product of per-cell choices is at most this; otherwise
                rejection-sample.
            max_attempts: Cap on rejection-sampling proposals, replacements
                included.
            min_feasible_assignments: Fewest feasible assignments accepted from
                enumeration; the samplers need all `iterations`.

        Returns:
            The bounds dict: `value`, `lower_ci`, `upper_ci`, `se`, `p_value`,
            their `relative_*` counterparts, `status`, `proposal` (how the
            assignments were drawn), and assignment diagnostics. An assignment
            whose refit fails numerically is replaced by a further draw from
            the same generator, up to `10 * iterations` refits, or left out of an exact
            enumeration; `attempts`, `rejected_draws` and `invalid_draw_rate` count
            those refits, and `proposals` counts every sampler proposal,
            replacements included. When too few
            feasible assignments or successful refits remain, `status` is
            "inference_unavailable", `status_reason` says why, and the bounds
            are NaN.

        Raises:
            ValueError: The model's `ci_tails` is not "two", or a cell's treated
                pre-period fit is exact, which leaves the studentized effects
                without a scale.
        """
        if estimator.ci_tails != "two":
            raise ValueError("StaggeredPlacebo supports two-sided intervals only.")
        rng = np.random.default_rng(seed)
        assignments, attempts, proposal = self._draw_assignments(
            estimator,
            iterations=iterations,
            rng=rng,
            enumeration_limit=enumeration_limit,
            max_attempts=max_attempts,
        )
        required = (
            len(assignments)
            if proposal == "single_cell_exact"
            else min_feasible_assignments
            if proposal == "distinct_pool_enumeration"
            else iterations
        )
        # The support check counts every feasible assignment, not the subsample.
        available = (
            len(self._enumerated_assignments(estimator))
            if proposal == "distinct_pool_enumeration"
            else len(assignments)
        )
        if available < required:
            reason = "no_feasible_joint_assignments"
            if proposal in (
                "single_cell_infeasible",
                "common_pool_infeasible",
                "distinct_pool_infeasible",
            ):
                reason = "structurally_infeasible"
            elif proposal == "distinct_pool_rejection":
                reason = "sampler_attempt_cap"
            elif assignments:
                reason = "too_few_feasible_assignments"
            return self._unavailable_bounds(
                estimator,
                proposals=attempts,
                valid_assignments=len(assignments),
                proposal=proposal,
                reason=reason,
            )
        for record in estimator.cell_fits:
            _require_inexact_treated_pre_fit(record.child, "staggered placebo")
        required = min(required, len(assignments))
        proposed = [0]
        spares = self._spare_assignments(
            estimator,
            assignments,
            proposal,
            rng=rng,
            max_attempts=max_attempts - attempts,
            proposed=proposed,
        )
        valid, _, refits = redraw_refits(
            estimator._new_child(),
            (
                (assignment, f"placebo{index}")
                for index, assignment in enumerate(chain(assignments, spares))
            ),
            len(assignments),
            partial(_placebo_candidate, estimator),
        )
        attempts += proposed[0]
        valid_assignments = [assignment for assignment, _ in valid]
        fits = [fit for _, fit in valid]
        if len(fits) < (2 if proposal == "single_cell_exact" else required):
            return self._unavailable_bounds(
                estimator,
                proposals=attempts,
                valid_assignments=len(fits),
                proposal=proposal,
                reason="cell_refit_failed",
                refits=refits,
                successful_refits=len(fits),
            )
        placebo_effects = self._studentized_effects(
            estimator, fits, floor_frac=_STUDENTIZED_RMSPE_FLOOR_FRAC
        )
        se = float(placebo_effects.std(ddof=0))
        # One treated unit's statistics are the donors that refit; otherwise the
        # assignments are resolution and the donor pool sets `df`.
        dof = (
            len(fits) - 1
            if proposal == "single_cell_exact"
            else len(estimator.cell_fits[0].donor_units) - 1
            if self._is_common_pool(estimator.cell_fits)
            else min(len(record.donor_units) for record in estimator.cell_fits) - 1
        )
        alpha = 1.0 - estimator.confidence_level
        critical = float(stats.t.ppf(1.0 - alpha / 2.0, dof))
        value = estimator.result().att
        p_value = self._p_value(value, se, dof=dof)
        counterfactual_mean = float(
            (
                estimator.cell_effects["weight"]
                * estimator.cell_effects["counterfactual_mean"]
            ).sum()
        )
        relative_value = estimator.result().relative_att
        relative_se = (
            se / counterfactual_mean if counterfactual_mean > 0 else float("nan")
        )
        relative_p_value = self._p_value(relative_value, relative_se, dof=dof)
        return {
            "value": value,
            "lower_ci": value - critical * se,
            "upper_ci": value + critical * se,
            "confidence_level": estimator.confidence_level,
            "method": "clt",
            "ci_tails": estimator.ci_tails,
            "metric": "studentized_residual",
            "status": "succeeded",
            "se": se,
            "p_value": p_value,
            "df": dof,
            "distribution": "t",
            "critical_value": critical,
            "relative_lower_ci": relative_value - critical * relative_se,
            "relative_upper_ci": relative_value + critical * relative_se,
            "relative_se": relative_se,
            "relative_p_value": relative_p_value,
            "n_replicates": len(fits),
            **refit_counts(refits, len(fits)),
            "proposals": attempts,
            "valid_assignments": len(valid_assignments),
            "proposal": proposal,
            "rmspe_floor_frac": _STUDENTIZED_RMSPE_FLOOR_FRAC,
            "assignments": valid_assignments,
            "placebo_effects": placebo_effects,
        }


__all__ = ["StaggeredPlacebo", "StaggeredPlaceboInference"]


def _placebo_candidate(
    estimator: "StaggeredSDIDModel", draw: tuple[Assignment, str]
) -> tuple[Assignment, tuple[_CellPlaceboFit, ...]]:
    assignment, label = draw
    return assignment, StaggeredPlaceboInference._fit_assignment(
        estimator, assignment, label=label
    )
