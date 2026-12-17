# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Typed form of the confidence-bounds dict every `BaseInference` engine returns.

`ci_method` is the CI construction (`clt`/`quantile`/`inversion`) -- the dict's
`"method"` key. `name` is the *engine* identity (e.g. `placebo[inversion]`),
which the dict does NOT carry: it is sourced from the spec via
`InferenceSpec.run_result`. Field names mirror `FitResult` / the
`inference_comparison` view; remaining engine keys pass through `extras`.

Stdlib-only, so the zero-dependency `ci_merge` (which merges CIs across engines)
can depend on it without pulling in the engine import graph.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from typing import Any, Mapping, Optional

from ..exceptions import _boundary

# Bounds-dict keys that map to fields (the dict spells the construction
# "method"; it maps to `ci_method`); every other key passes through `extras`.
_CORE_KEYS: tuple[str, ...] = (
    "value",
    "lower_ci",
    "upper_ci",
    "confidence_level",
    "method",
)


def _nan_if_none(bound: Any) -> float:
    """`None` -> `NaN`, anything else through `float`."""
    return float("nan") if bound is None else float(bound)


@_boundary
@dataclass(frozen=True)
class InferenceResult:
    """One inference engine's confidence interval.

    A bound can be non-finite for two unrelated reasons, and they must not be
    read as the same thing; use `open_sides`, not `math.isinf`, to tell them
    apart:

    * **Intentionally open.** A one-sided fit (`extras["ci_tails"]` is
      `"lower"` / `"upper"`) leaves the untested side at `-inf` / `+inf`. That
      is the interval's definition, not a failure.
    * **Not localized.** On a two-sided fit the placebo inversion returns
      `+/-inf` when the rank test cannot reject at any `tau0`, and `None`
      (coerced here to `NaN` rather than dropped, so the fields stay `float`)
      when the acceptance region is empty.

    Attributes:
        value: Point estimate reported by the engine.
        lower_ci: Lower bound.
        upper_ci: Upper bound.
        confidence_level: Nominal level of the interval.
        ci_method: The CI construction (e.g. "clt", "quantile", "inversion"),
            not the engine; the bounds dict's "method" key.
        name: The engine identity (`InferenceSpec.label`, e.g.
            "placebo[inversion]"); None when built from a bounds dict alone.
        extras: The remaining engine-specific keys (`se`, `df`, `p_value`, ...).
    """

    value: float
    lower_ci: float
    upper_ci: float
    confidence_level: float
    ci_method: str
    name: Optional[str] = None
    extras: Mapping[str, Any] = field(default_factory=dict)

    @property
    def ci(self) -> tuple[float, float]:
        """The interval as a `(lower, upper)` pair."""
        return (self.lower_ci, self.upper_ci)

    @property
    def ci_tails(self) -> str:
        """Recorded sidedness: "two", "lower" or "upper" ("two" if unrecorded)."""
        return str(self.extras.get("ci_tails", "two"))

    @property
    def open_sides(self) -> tuple[bool, bool]:
        """Which sides, as `(lower_open, upper_open)`, are open by design.

        Derived from `ci_tails`, never from `isinf`, because an infinite bound
        alone does not say which case it is (see the class docstring).
        `ci_tails` names the BOUNDED side, so "upper" is the one whose LOWER
        side is open.
        """
        return (self.ci_tails == "upper", self.ci_tails == "lower")

    @classmethod
    def from_bounds(
        cls, bounds: Mapping[str, Any], *, name: Optional[str] = None
    ) -> "InferenceResult":
        """Builds a result from an engine's bounds dict.

        A None `lower_ci` / `upper_ci` becomes NaN, matching the coercion the
        model's CI frame applies.

        Args:
            bounds: The bounds dict; its "method" key becomes `ci_method` and
                every non-core key goes to `extras`.
            name: The engine identity, which the dict does not carry.

        Returns:
            The typed result.

        Raises:
            KeyError: `bounds` lacks "value", "lower_ci", "upper_ci",
                "confidence_level" or "method".
        """
        missing = [key for key in _CORE_KEYS if key not in bounds]
        if missing:
            raise KeyError(
                f"bounds dict is missing required key(s) {missing}; "
                f"got keys {sorted(bounds)}."
            )
        extras = {key: val for key, val in bounds.items() if key not in _CORE_KEYS}
        return cls(
            value=float(bounds["value"]),
            lower_ci=_nan_if_none(bounds["lower_ci"]),
            upper_ci=_nan_if_none(bounds["upper_ci"]),
            confidence_level=float(bounds["confidence_level"]),
            ci_method=str(bounds["method"]),
            name=name,
            extras=extras,
        )


__all__ = ["InferenceResult"]
