# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""SCMTools inference layer.

Inference classes consume a fitted SCMTools estimator and read its post-fit
wide-format matrices and weights via read-only properties on `SCMBase`. They
MUST NOT mutate the estimator; they operate on copies of the matrices and
return a result `dict` in the unified confidence-bounds shape."""

from __future__ import annotations

import warnings
from abc import ABC, abstractmethod
from typing import Any, Optional, Tuple, TYPE_CHECKING

from ..exceptions import SCMToolsWarning

if TYPE_CHECKING:
    from ..methods.base import SCMBase


class BaseInference(ABC):
    """Strategy interface for SCMTools inference procedures.

    Subclasses implement `compute_bounds(estimator, **engine_kwargs)`, the
    parametrized entry point, reading post-fit state from a fitted `SCMBase`
    through its read-only properties (`df_all_periods`, `df_pre_period`,
    `df_all_periods_long`, `unit_weights`, `time_weights`, etc.). Each engine
    extends the signature with its own keyword-only, defaulted parameters.

    `run` is a concrete convenience wrapper that invokes `compute_bounds` with
    its defaults; the `InferenceSpec` layer calls `compute_bounds` directly so
    it can forward each engine's parameters."""

    @abstractmethod
    def compute_bounds(self, estimator: "SCMBase") -> dict[str, Any]:
        """Return the unified confidence-bounds dict (`value`, `lower_ci`,
        `upper_ci`, `method`, `confidence_level`, ...) from a fitted estimator.
        Subclasses add engine-specific keyword-only parameters (all defaulted)."""
        ...

    def run(self, fitted_estimator: "SCMBase") -> dict[str, Any]:
        """Convenience entry point: `compute_bounds` with its default parameters."""
        return self.compute_bounds(fitted_estimator)

    def _resolve_ci_method(
        self,
        estimator: "SCMBase",
        method: Optional[str],
        valid_methods: Tuple[str, ...],
    ) -> str:
        """Resolve a CI-construction `method` for one engine on one estimator.

        Uniform policy across all engines:
        - `method=None` -> the estimator's `preferred_ci_method`;
        - gated against `valid_methods`: the engine's supported constructions,
          already intersected by the caller with the estimator's
          `effective_supported_ci_methods` where that capability applies
          (placebo / permutation), which is `supported_ci_methods` less
          `"inversion"` on a one-sided fit; bootstrap / jackknife pass their
          intrinsic set;
        - an unsupported value falls back to `"clt"` (every estimator supports
          it). An *explicit* unsupported request warns; the `None`-default
          coercion is silent.

        Routing is by capability (`preferred_ci_method` / `valid_methods`),
        never `isinstance`."""
        explicit = method is not None
        requested = method if explicit else estimator.preferred_ci_method
        if requested in valid_methods:
            return requested
        if explicit:
            warnings.warn(
                f"{type(estimator).__name__} does not support method={requested!r} "
                f"for {type(self).__name__} (supported here: {list(valid_methods)}); "
                f"using 'clt'.",
                SCMToolsWarning,
                stacklevel=3,
            )
        return "clt"


__all__ = ["BaseInference"]
