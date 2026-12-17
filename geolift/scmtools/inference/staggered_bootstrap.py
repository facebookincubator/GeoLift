# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

from collections import Counter
from dataclasses import dataclass
from functools import partial
from typing import Any, ClassVar, TYPE_CHECKING

import numpy as np
import pandas as pd
import scipy.stats as stats

from ..exceptions import _boundary, NumericalError
from ..utils.constants import (
    AVERAGE_EFFECT,
    KEY_ESTIMATED_EFFECTS,
    KEY_PREDICTED,
    validate_bool,
    validate_int,
)
from ._dispatch import _PackedDispatcher
from ._staggered import MAX_ATTEMPT_MULTIPLIER, minimum_remaining_donors

if TYPE_CHECKING:
    from ..methods.staggered_sdid_model import CellFitRecord, StaggeredSDIDModel


@_boundary
@dataclass(frozen=True)
class StaggeredBootstrap:
    """Joint whole-unit bootstrap for a fitted `StaggeredSDIDModel`.

    Attributes:
        name: Engine name, "staggered_bootstrap".
        iterations: Valid draws required, an int of at least 2; at most
            `10 * iterations` candidate draws are tried. At 100 draws the SDID
            bootstrap SE varied by roughly 7% to 10% across seeds (coefficient
            of variation); set it higher for a more stable SE.
        seed: Seed for the unit-resampling generator, a non-negative int.
        freeze_regularization: Reuse each cell's fitted unit penalty in every
            draw instead of re-tuning it.
    """

    name: ClassVar[str] = "staggered_bootstrap"
    iterations: int = 200
    seed: int = 0
    freeze_regularization: bool = True

    def __post_init__(self) -> None:
        object.__setattr__(
            self, "iterations", validate_int("iterations", self.iterations, minimum=2)
        )
        object.__setattr__(self, "seed", validate_int("seed", self.seed, minimum=0))
        object.__setattr__(
            self,
            "freeze_regularization",
            validate_bool("freeze_regularization", self.freeze_regularization),
        )

    @property
    def label(self) -> str:
        """The spec label: `name`, suffixed "[retuned]" when not frozen."""
        return self.name if self.freeze_regularization else f"{self.name}[retuned]"

    def run(self, estimator: "StaggeredSDIDModel") -> dict[str, Any]:
        """Runs the bootstrap on a fitted model.

        Args:
            estimator: The fitted `StaggeredSDIDModel`.

        Returns:
            The bounds dict from `StaggeredBootstrapInference.compute_bounds`.
        """
        return StaggeredBootstrapInference().compute_bounds(
            estimator,
            iterations=self.iterations,
            seed=self.seed,
            freeze_regularization=self.freeze_regularization,
            max_attempts=self.iterations * MAX_ATTEMPT_MULTIPLIER,
        )


@dataclass(frozen=True)
class _DrawEstimate:
    att: float
    counterfactual_mean: float

    @property
    def relative_att(self) -> float:
        if self.counterfactual_mean <= 0:
            return float("nan")
        return self.att / self.counterfactual_mean


class _InvalidDraw(Exception):
    def __init__(self, reason: str) -> None:
        super().__init__(reason)
        self.reason = reason


class StaggeredBootstrapInference:
    """Model-specific coordinator that couples one unit draw across all cells."""

    @staticmethod
    def _analysis_universe(estimator: "StaggeredSDIDModel") -> tuple[str, ...]:
        study = estimator.study
        if study is None:
            raise AttributeError("StaggeredSDIDModel must be fitted before inference.")
        donor_units = {
            unit for record in estimator.cell_fits for unit in record.donor_units
        }
        return tuple(study.treated_units) + tuple(sorted(donor_units, key=str))

    @staticmethod
    def _expanded_sources(
        units: tuple[str, ...],
        sources: tuple[str, ...],
        multiplicities: Counter[str],
    ) -> list[str]:
        source_by_unit = dict(zip(units, sources))
        return [
            source_by_unit[unit] for unit in units for _ in range(multiplicities[unit])
        ]

    @staticmethod
    def _cell_draw(
        record: "CellFitRecord",
        multiplicities: Counter[str],
        *,
        freeze_regularization: bool,
    ) -> tuple[int, _DrawEstimate] | None:
        treated_sources = StaggeredBootstrapInference._expanded_sources(
            record.treated_units,
            record.treated_source_units,
            multiplicities,
        )
        if not treated_sources:
            return None
        donor_sources = StaggeredBootstrapInference._expanded_sources(
            record.donor_units,
            record.donor_source_units,
            multiplicities,
        )
        try:
            results = record.child._refit_block(
                treated_source_units=treated_sources,
                donor_source_units=donor_sources,
                unit_regularization_parameter=(
                    record.unit_regularization_parameter
                    if freeze_regularization
                    else None
                ),
                synthetic_unit_prefix=f"{record.cell_id}_boot",
            )
        except NumericalError as error:
            raise _InvalidDraw("cell_refit_failed") from error
        att = float(results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].iloc[0])
        predicted = results[KEY_PREDICTED].iloc[:, 0]
        counterfactual_mean = float(
            predicted.loc[predicted.index >= record.adoption_ds].mean()
        )
        sampled_treated = len(treated_sources)
        return (
            sampled_treated * record.n_post_periods,
            _DrawEstimate(att=att, counterfactual_mean=counterfactual_mean),
        )

    @staticmethod
    def _aggregate_draw(
        estimator: "StaggeredSDIDModel",
        multiplicities: Counter[str],
        *,
        freeze_regularization: bool,
    ) -> _DrawEstimate:
        StaggeredBootstrapInference._validate_draw(estimator, multiplicities)
        represented: list[tuple[int, _DrawEstimate]] = []
        for record in estimator.cell_fits:
            cell_draw = StaggeredBootstrapInference._cell_draw(
                record,
                multiplicities,
                freeze_regularization=freeze_regularization,
            )
            if cell_draw is not None:
                represented.append(cell_draw)
        total_mass = sum(mass for mass, _ in represented)
        if total_mass == 0:
            raise _InvalidDraw("no_sampled_treated_units")
        return _DrawEstimate(
            att=sum(mass * estimate.att for mass, estimate in represented) / total_mass,
            counterfactual_mean=sum(
                mass * estimate.counterfactual_mean for mass, estimate in represented
            )
            / total_mass,
        )

    @staticmethod
    def _validate_draw(
        estimator: "StaggeredSDIDModel", multiplicities: Counter[str]
    ) -> None:
        minimum = minimum_remaining_donors(len(estimator.cell_fits))
        represented = False
        for record in estimator.cell_fits:
            if not any(multiplicities[unit] for unit in record.treated_units):
                continue
            represented = True
            if sum(multiplicities[unit] > 0 for unit in record.donor_units) < minimum:
                raise _InvalidDraw("insufficient_distinct_donors")
        if not represented:
            raise _InvalidDraw("no_sampled_treated_units")

    def _draw_estimates(
        self,
        estimator: "StaggeredSDIDModel",
        *,
        iterations: int,
        seed: int,
        freeze_regularization: bool,
        max_attempts: int,
    ) -> tuple[list[_DrawEstimate], int, Counter[str]]:
        universe = self._analysis_universe(estimator)
        rng = np.random.default_rng(seed)
        draws: list[_DrawEstimate] = []
        rejection_counts: Counter[str] = Counter()
        attempts = 0
        runner = partial(_bootstrap_candidate, estimator, freeze_regularization)
        with _PackedDispatcher(estimator._new_child(), runner) as dispatch:
            while len(draws) < iterations and attempts < max_attempts:
                batch_size = min(
                    max(iterations - len(draws), 1), max_attempts - attempts
                )
                candidates = [
                    Counter(
                        universe[index]
                        for index in rng.choice(
                            len(universe), size=len(universe), replace=True
                        )
                    )
                    for _ in range(batch_size)
                ]
                attempts += batch_size
                for result in dispatch.map(candidates):
                    if isinstance(result, _InvalidDraw):
                        rejection_counts[result.reason] += 1
                    else:
                        draws.append(result)
        return draws, attempts, rejection_counts

    @staticmethod
    def _unavailable_bounds(
        estimator: "StaggeredSDIDModel",
        *,
        attempts: int,
        rejection_counts: Counter[str],
        freeze_regularization: bool,
    ) -> dict[str, Any]:
        return {
            "value": estimator.result().att,
            "lower_ci": float("nan"),
            "upper_ci": float("nan"),
            "confidence_level": estimator.confidence_level,
            "method": "clt",
            "ci_tails": estimator.ci_tails,
            "se": float("nan"),
            "p_value": float("nan"),
            "relative_lower_ci": float("nan"),
            "relative_upper_ci": float("nan"),
            "relative_se": float("nan"),
            "relative_p_value": float("nan"),
            "status": "inference_unavailable",
            "status_reason": "insufficient_valid_draws",
            "valid_draws": 0,
            "attempts": attempts,
            "rejected_draws": sum(rejection_counts.values()),
            "invalid_draw_rate": (
                sum(rejection_counts.values()) / attempts if attempts else 0.0
            ),
            "rejection_counts": dict(rejection_counts),
            "freeze_regularization": freeze_regularization,
            "distribution": "t",
        }

    @staticmethod
    def _t_p_value(value: float, se: float, dof: int) -> float:
        if not np.isfinite(value) or not np.isfinite(se):
            return float("nan")
        if se == 0:
            return float(value == 0)
        return float(2.0 * stats.t.sf(abs(value / se), dof))

    def compute_bounds(
        self,
        estimator: "StaggeredSDIDModel",
        *,
        iterations: int,
        seed: int,
        freeze_regularization: bool,
        max_attempts: int,
    ) -> dict[str, Any]:
        """Computes the bootstrap interval on the staggered ATT.

        Args:
            estimator: The fitted `StaggeredSDIDModel`.
            iterations: Valid draws required.
            seed: Seed for the unit-resampling generator.
            freeze_regularization: Reuse each cell's fitted unit penalty instead
                of re-tuning it per draw.
            max_attempts: Cap on candidate draws, valid or rejected.

        Returns:
            The bounds dict: `value`, `lower_ci`, `upper_ci`, `se`, `p_value`,
            their `relative_*` counterparts, `status`, and draw diagnostics
            (`valid_draws`, `attempts`, `rejection_counts`, ...). With fewer
            than two treated units or fewer than `iterations` valid draws, `status` is
            "inference_unavailable", `status_reason` says why, and the bounds
            are NaN.

        Raises:
            ValueError: The model's `ci_tails` is not "two".
        """
        if estimator.ci_tails != "two":
            raise ValueError("StaggeredBootstrap supports two-sided intervals only.")
        if estimator.n_treated_units < 2:
            unavailable = self._unavailable_bounds(
                estimator,
                attempts=0,
                rejection_counts=Counter(),
                freeze_regularization=freeze_regularization,
            )
            unavailable["status_reason"] = "fewer_than_two_treated_units"
            return unavailable

        universe = self._analysis_universe(estimator)
        draws, attempts, rejection_counts = self._draw_estimates(
            estimator,
            iterations=iterations,
            seed=seed,
            freeze_regularization=freeze_regularization,
            max_attempts=max_attempts,
        )

        if len(draws) < iterations:
            unavailable = self._unavailable_bounds(
                estimator,
                attempts=attempts,
                rejection_counts=rejection_counts,
                freeze_regularization=freeze_regularization,
            )
            unavailable["valid_draws"] = len(draws)
            return unavailable

        att_draws = pd.Series([draw.att for draw in draws], dtype=float)
        relative_draws = pd.Series([draw.relative_att for draw in draws], dtype=float)
        scale = np.sqrt((iterations - 1) / iterations)
        se = float(att_draws.std(ddof=1) * scale)
        alpha = 1.0 - estimator.confidence_level
        dof = len(universe) - 1
        critical = float(stats.t.ppf(1.0 - alpha / 2.0, dof))
        value = estimator.result().att
        relative_value = estimator.result().relative_att
        p_value = self._t_p_value(value, se, dof)
        relative_values_are_valid = bool(
            np.isfinite(relative_value) and np.isfinite(relative_draws.to_numpy()).all()
        )
        relative_se = (
            float(relative_draws.std(ddof=1) * scale)
            if relative_values_are_valid
            else float("nan")
        )
        relative_p_value = self._t_p_value(relative_value, relative_se, dof)
        relative_lower_ci = (
            relative_value - critical * relative_se
            if relative_values_are_valid
            else float("nan")
        )
        relative_upper_ci = (
            relative_value + critical * relative_se
            if relative_values_are_valid
            else float("nan")
        )
        return {
            "value": value,
            "lower_ci": value - critical * se,
            "upper_ci": value + critical * se,
            "confidence_level": estimator.confidence_level,
            "method": "clt",
            "ci_tails": estimator.ci_tails,
            "se": se,
            "df": dof,
            "distribution": "t",
            "p_value": p_value,
            "relative_lower_ci": relative_lower_ci,
            "relative_upper_ci": relative_upper_ci,
            "relative_se": relative_se,
            "relative_p_value": relative_p_value,
            "status": "succeeded",
            "valid_draws": iterations,
            "attempts": attempts,
            "rejected_draws": sum(rejection_counts.values()),
            "invalid_draw_rate": sum(rejection_counts.values()) / attempts,
            "rejection_counts": dict(rejection_counts),
            "freeze_regularization": freeze_regularization,
            "n_analysis_units": len(universe),
            "n_replicates": iterations,
            "draws": att_draws,
            "relative_draws": relative_draws,
        }


__all__ = ["StaggeredBootstrap", "StaggeredBootstrapInference"]


def _bootstrap_candidate(
    estimator: "StaggeredSDIDModel", freeze: bool, multiplicities: Counter[str]
) -> _DrawEstimate | _InvalidDraw:
    try:
        return StaggeredBootstrapInference._aggregate_draw(
            estimator, multiplicities, freeze_regularization=freeze
        )
    except _InvalidDraw as error:
        return error
