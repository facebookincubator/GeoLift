# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""One registry for the prespecified Google-calibrated panel generators."""

from __future__ import annotations

from dataclasses import asdict, astuple, dataclass
from typing import Protocol

import numpy as np
import pandas as pd

from .empirical_resampler import EmpiricalResampleConfig, resample_google_panel
from .factor_generator import fit_google_factor_generator, GoogleFactorGenerator
from .fidelity_metrics import (
    fidelity_gate_failures,
    fidelity_loss,
    fidelity_signature,
    FidelitySignature,
)

GENERATOR_NAMES: tuple[str, ...] = (
    "empirical_selected",
    "factor",
    "empirical_14",
    "empirical_7",
)
_BLOCK_CANDIDATES: tuple[int, ...] = (14, 21, 28, 35, 42, 56, 70, 91)
_SELECTION_REPS = 20


class FrozenPanelGenerator(Protocol):
    @property
    def name(self) -> str: ...

    def sample(self, *, seed: int) -> pd.DataFrame: ...

    def evidence(self) -> dict[str, object]: ...


@dataclass(frozen=True)
class _FactorPanelGenerator:
    model: GoogleFactorGenerator
    name: str = "factor"

    def sample(self, *, seed: int) -> pd.DataFrame:
        return self.model.sample(seed=seed)

    def evidence(self) -> dict[str, object]:
        return {
            "selected_factor_count": self.model.selected_factor_count,
            "selected_ridge_penalty": self.model.selected_ridge_penalty,
            "validation_mse": self.model.validation_mse,
            "spectral_radius": self.model.spectral_radius,
            "residual_block_days": self.model.residual_block_days,
            "candidate_count": len(self.model.candidate_scores),
        }


@dataclass(frozen=True)
class _EmpiricalPanelGenerator:
    design_data: pd.DataFrame
    block_days: int
    name: str
    selection_evidence: dict[str, object] | None = None

    def sample(self, *, seed: int) -> pd.DataFrame:
        return resample_google_panel(
            self.design_data,
            seed=seed,
            config=EmpiricalResampleConfig(block_days=self.block_days),
        )

    def evidence(self) -> dict[str, object]:
        return {"block_days": self.block_days, **(self.selection_evidence or {})}


def _mean_signature(signatures: list[FidelitySignature]) -> FidelitySignature:
    return FidelitySignature(
        *np.mean([astuple(signature) for signature in signatures], axis=0)
    )


def _select_empirical_block_days(
    design_data: pd.DataFrame,
) -> tuple[int, dict[str, object]]:
    source = fidelity_signature(design_data)
    losses: dict[int, float] = {}
    failures: dict[int, list[str]] = {}
    candidate_signatures: dict[int, dict[str, float]] = {}
    passing: list[int] = []
    for block_days in _BLOCK_CANDIDATES:
        signatures = [
            fidelity_signature(
                resample_google_panel(
                    design_data,
                    seed=10_000 + rep,
                    config=EmpiricalResampleConfig(block_days=block_days),
                )
            )
            for rep in range(_SELECTION_REPS)
        ]
        candidate = _mean_signature(signatures)
        candidate_signatures[block_days] = asdict(candidate)
        losses[block_days] = fidelity_loss(source, candidate)
        failures[block_days] = fidelity_gate_failures(source, candidate)
        if not failures[block_days]:
            passing.append(block_days)
    if not passing:
        raise ValueError(
            f"no empirical block length passed: failures={failures}, "
            f"signatures={candidate_signatures}"
        )
    selected = min(passing, key=lambda block_days: (losses[block_days], block_days))
    return selected, {
        "block_candidates": list(_BLOCK_CANDIDATES),
        "selection_reps": _SELECTION_REPS,
        "fidelity_losses": losses,
        "fidelity_gate_failures": failures,
        "candidate_signatures": candidate_signatures,
        "passing_block_days": passing,
    }


def build_panel_generator(
    design_data: pd.DataFrame,
    name: str,
) -> FrozenPanelGenerator:
    """Fit and freeze one named generator before any benchmark outcomes exist."""
    if name == "factor":
        return _FactorPanelGenerator(fit_google_factor_generator(design_data))
    if name == "empirical_selected":
        block_days, evidence = _select_empirical_block_days(design_data)
        return _EmpiricalPanelGenerator(design_data, block_days, name, evidence)
    if name == "empirical_14":
        return _EmpiricalPanelGenerator(design_data, 14, name)
    if name == "empirical_7":
        return _EmpiricalPanelGenerator(design_data, 7, name)
    raise ValueError(f"unknown generator {name!r}; expected one of {GENERATOR_NAMES}")
