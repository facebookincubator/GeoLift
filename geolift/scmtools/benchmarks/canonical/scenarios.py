# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Scenarios, panel shapes, and the effect grid.

Each scenario is a set of overrides on the generator's default constants; the
overrides live here as the single source of truth. The shape grid and effect grid
combine with the scenarios to enumerate the cells a method is scored on: 4 core
scenarios x 8 shapes x 7 effects = 224 core cells, with the two optional scenarios
adding 112 more.

Overrides are plain ``field -> value`` maps against ``generator.GeneratorConfig``;
``generator`` applies them (this module stays free of the generator to avoid an
import cycle).
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Any


@dataclass(frozen=True)
class ScenarioSpec:
    """One scenario: its generator overrides and whether it is a core scenario.

    ``overrides`` are applied on top of the default ``GeneratorConfig`` via
    ``dataclasses.replace``; keys must be ``GeneratorConfig`` field names and values
    their field types (``Any`` since they span several types).
    """

    name: str
    core: bool
    isolates: str
    overrides: dict[str, Any] = field(default_factory=dict)


# Overrides relative to the defaults in ``generator.GeneratorConfig``. The four core
# scenarios come first (S1-S4), the two optional scenarios last (S5-S6).
_SCENARIO_LIST: tuple[ScenarioSpec, ...] = (
    ScenarioSpec("S1", core=True, isolates="baseline accuracy & size"),
    ScenarioSpec(
        "S2",
        core=True,
        isolates="interval calibration under serial & cross-unit dependence",
        overrides={"serial_phi": (0.6, 0.25, 0.1), "factor_strength": 0.30},
    ),
    ScenarioSpec(
        "S3",
        core=True,
        isolates="fit robustness + extrapolation (compound)",
        overrides={
            "size_log_sd": 1.3,
            "outliers_enabled": True,
            "treated_selection": "edge_of_hull",
            "n_pre": 30,
        },
    ),
    ScenarioSpec(
        "S4",
        core=True,
        isolates="interference (estimand = direct effect)",
        overrides={"spillover_enabled": True, "spillover_rho": 0.25},
    ),
    ScenarioSpec(
        "S5",
        core=False,
        isolates="estimand recovery under heterogeneity",
        overrides={"het_sd_frac": 0.5, "het_corr": 1.0},
    ),
    ScenarioSpec(
        "S6",
        core=False,
        isolates="confounding correction",
        overrides={
            "loading_shift_enabled": True,
            "treated_selection": "loadings",
            "loading_shift": 1.0,
        },
    ),
)

SCENARIOS: dict[str, ScenarioSpec] = {s.name: s for s in _SCENARIO_LIST}
CORE_SCENARIOS: tuple[str, ...] = tuple(s.name for s in _SCENARIO_LIST if s.core)
OPTIONAL_SCENARIOS: tuple[str, ...] = tuple(
    s.name for s in _SCENARIO_LIST if not s.core
)

# Effect grid (relative fractions): 0 gives size, the lifts and the drops that mirror
# them trace power both ways, so a method that detects only one direction shows it.
# The lifts come first: they are the grid `results/` was run on.
LIFTS: tuple[float, ...] = (0.05, 0.10, 0.15)
EFFECTS: tuple[float, ...] = (0.0, *LIFTS, *(-lift for lift in LIFTS))


@dataclass(frozen=True)
class Shape:
    """A panel shape: treated and control counts."""

    n_treated: int
    n_control: int

    @property
    def label(self) -> str:
        return f"nt{self.n_treated}_nc{self.n_control}"


def _shape_grid() -> tuple[Shape, ...]:
    """The 8 shapes: multi-treated {5,25} x R=n_control/n_treated in {1/2,2,3}, plus
    the two single-treated low-donor shapes."""
    shapes: list[Shape] = []
    for n_treated in (5, 25):
        for ratio in (0.5, 2.0, 3.0):
            shapes.append(Shape(n_treated, math.ceil(ratio * n_treated)))
    shapes.append(Shape(1, 10))
    shapes.append(Shape(1, 30))
    return tuple(shapes)


SHAPES: tuple[Shape, ...] = _shape_grid()

# The reference shape for the power-curve plot: the largest multi-treated grid
# shape at R=2 (n_treated=25, n_control=50). ``report.power_rows`` emits every
# shape; plot renderers outside this package draw the power-curve panel at this one.
CANONICAL_SHAPE: Shape = Shape(25, 50)


@dataclass(frozen=True)
class Cell:
    """One scored cell: (scenario, shape, effect)."""

    scenario: str
    shape: Shape
    effect: float


def iter_cells(
    *,
    include_optional: bool = False,
    scenarios: tuple[str, ...] | None = None,
    shapes: tuple[Shape, ...] | None = None,
    effects: tuple[float, ...] | None = None,
) -> list[Cell]:
    """Enumerate the cells to run. Defaults to the 224 core cells; ``include_optional``
    adds the two optional scenarios, S5/S6. Explicit ``scenarios`` / ``shapes`` /
    ``effects`` override the defaults (for pilots)."""
    if scenarios is None:
        scenarios = CORE_SCENARIOS + (OPTIONAL_SCENARIOS if include_optional else ())
    shapes = shapes if shapes is not None else SHAPES
    effects = effects if effects is not None else EFFECTS
    return [
        Cell(scenario, shape, effect)
        for scenario in scenarios
        for shape in shapes
        for effect in effects
    ]


def n_size_tests(include_optional: bool = False) -> int:
    """Number of size tests C for the Bonferroni correction: one per
    (scenario x shape) at tau=0 (32 core, 48 with the optional scenarios)."""
    n_scen = len(CORE_SCENARIOS) + (len(OPTIONAL_SCENARIOS) if include_optional else 0)
    return n_scen * len(SHAPES)


def eligible(cell: Cell, *, requires_controls_ge_treated: bool = False) -> bool:
    """Whether a method is eligible for ``cell``. Only the control-scarce constraint
    is encoded: a method that requires ``n_control >= n_treated`` (declared a priori)
    is ineligible for the R=1/2 shapes. SCMTools' estimators handle donor-scarce
    panels, so they pass ``requires_controls_ge_treated=False`` (the default)."""
    if requires_controls_ge_treated and cell.shape.n_control < cell.shape.n_treated:
        return False
    return True
