# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Unified inference configuration.

`InferenceSpec` subclasses are the user-facing vocabulary for the
`inference=` argument on the `SCMBase` models (`SCModel`, `SDIDModel`): each
names one inference engine and carries its parameters. `spec.run(fitted_model)`
delegates to the engine's `compute_bounds`, which is also where per-engine
capability/shape validation happens (routing is by capability flag, never
`isinstance`), so the specs themselves are pure parameter holders.

`resolve_inference()` implements the precedence between an explicit
`inference=` list and the inference booleans
(`do_permutation_test`/`do_bootstrap`): an explicit
`inference=` wins; otherwise the booleans add engines to, or remove them from,
the model's shape default (`default_inference_specs`). `do_placebo_analysis`
is a sensitivity summary, not an inference selector, so it takes no part.
"""

from __future__ import annotations

from abc import ABC, abstractmethod
from collections.abc import Mapping
from dataclasses import asdict, dataclass
from typing import Any, ClassVar, Optional, Sequence, TYPE_CHECKING

from ..exceptions import _boundary
from ..utils.constants import validate_bool, validate_int
from .bootstrap import BootstrapInference
from .conformal import ConformalInference
from .jackknife import JackknifeInference
from .permutation import PermutationInference
from .placebo import _STUDENTIZED_RMSPE_FLOOR_FRAC, PlaceboInference
from .result import InferenceResult

if TYPE_CHECKING:
    from ..methods.base import SCMBase
    from . import BaseInference


@dataclass(frozen=True)
class InferenceSpec(ABC):
    """One requested inference engine and its parameters.

    Subclasses bind an inference engine and the keyword arguments for its
    `compute_bounds`.

    Attributes:
        name: Stable short engine name, set by each subclass. Models route on
            it, and `label` builds on it.
    """

    name: ClassVar[str]

    @property
    def label(self) -> str:
        """Comparison-view label: `name`, plus `[ci_method]` unless None or "clt"."""
        ci_method = getattr(self, "ci_method", None)
        if ci_method in (None, "clt"):
            return self.name
        return f"{self.name}[{ci_method}]"

    @abstractmethod
    def _engine(self) -> "BaseInference":
        """The inference engine instance this spec drives."""

    @abstractmethod
    def _compute_kwargs(self) -> dict[str, Any]:
        """Keyword arguments forwarded to the engine's `compute_bounds`."""

    def run(self, estimator: "SCMBase", **extra_kwargs: Any) -> dict[str, Any]:
        """Runs this spec's engine on a fitted estimator.

        Per-engine capability and shape validation happens inside the engine's
        `compute_bounds`.

        Args:
            estimator: The fitted model.
            **extra_kwargs: Forwarded to `compute_bounds` on top of the spec's own
                parameters. The driver passes a precomputed `per_iter` donor
                sweep and its refit `attempts` to a `Placebo` spec so the
                headline CI and the `do_placebo_analysis` sensitivity summary
                share one sweep.

        Returns:
            The engine's bounds dict: `value`, `lower_ci`, `upper_ci`, `method`,
            `confidence_level` and engine-specific keys.
        """
        return self._engine().compute_bounds(
            estimator, **self._compute_kwargs(), **extra_kwargs
        )

    def run_result(self, estimator: "SCMBase", **extra_kwargs: Any) -> InferenceResult:
        """Runs this spec and returns a typed result.

        Args:
            estimator: The fitted model.
            **extra_kwargs: Forwarded to `run`.

        Returns:
            The bounds as an `InferenceResult` whose `name` is `label`.
        """
        return InferenceResult.from_bounds(
            self.run(estimator, **extra_kwargs), name=self.label
        )


@_boundary
@dataclass(frozen=True)
class Placebo(InferenceSpec):
    """Donors-only placebo inference (`PlaceboInference`).

    Attributes:
        ci_method: "clt", "quantile" or "inversion"; None uses the estimator's
            preferred method. A construction the estimator does not support
            warns and falls back to "clt".
        metric: Test statistic for "inversion": "studentized_residual" or
            "mspe_ratio".
        grid_resolution: Unused; the placebo pool admits a closed form.
        seed: Base seed for the multi-treated pseudo-treated draws, a
            non-negative int; no effect with one treated unit.
        studentized_rmspe_floor_frac: Fraction of the median donor pre-period
            RMSPE at which each donor's RMSPE is floored before studentizing,
            guarding the clt SE and inversion radius against a near-perfect-fit
            donor's near-zero denominator. Studentized paths only; 0.0
            disables. See `PlaceboInference.compute_bounds`.

    References:
        Abadie, A., Diamond, A. and Hainmueller, J. (2010). Synthetic Control
        Methods for Comparative Case Studies: Estimating the Effect of
        California's Tobacco Control Program. Journal of the American
        Statistical Association, 105(490), 493-505.
        Arkhangelsky, D., Athey, S., Hirshberg, D. A., Imbens, G. W. and
        Wager, S. (2021). Synthetic Difference-in-Differences. American
        Economic Review, 111(12), 4088-4118. Algorithm 4.
        Ferman, B. and Pinto, C. (2021). Synthetic Controls with Imperfect
        Pretreatment Fit. Quantitative Economics, 12(4), 1197-1221.

    Examples:
        >>> from geolift.scmtools import Placebo, SCModel
        >>> spec = Placebo(ci_method="quantile")
        >>> spec.label
        'placebo[quantile]'
        >>> model = SCModel(inference=[spec], verbose=False)
    """

    name: ClassVar[str] = "placebo"
    ci_method: Optional[str] = None
    metric: str = "studentized_residual"
    grid_resolution: int = 200
    seed: int = 0
    studentized_rmspe_floor_frac: float = _STUDENTIZED_RMSPE_FLOOR_FRAC

    def __post_init__(self) -> None:
        object.__setattr__(self, "seed", validate_int("seed", self.seed, minimum=0))

    def _engine(self) -> "BaseInference":
        return PlaceboInference()

    def _compute_kwargs(self) -> dict[str, Any]:
        return {
            "method": self.ci_method,
            "metric": self.metric,
            "grid_resolution": self.grid_resolution,
            "seed": self.seed,
            "studentized_rmspe_floor_frac": self.studentized_rmspe_floor_frac,
        }


@_boundary
@dataclass(frozen=True)
class Permutation(InferenceSpec):
    """Donors-plus-treated permutation inference (`PermutationInference`).

    Defaults to `ci_method="inversion"`, the randomization-inference gold
    standard (Hahn & Shi 2017).
    SC and ASC evaluate the dynamic pool from one fit per donor.
    `ci_method="clt"` and `"quantile"` use a static pool.

    Attributes:
        ci_method: "inversion", "clt" or "quantile"; None uses the estimator's
            preferred method. A construction the estimator does not support
            warns and falls back to "clt".
        metric: Test statistic for "inversion": "studentized_residual" or
            "mspe_ratio".
        grid_resolution: Number of `tau0` grid points for "inversion".
        max_total_fits: Cap on the projected "inversion" grid refits; exceeding
            it raises. The extra `tau0 = 0` refits for the p-value are not
            counted.

    References:
        Hahn, J. and Shi, R. (2017). Synthetic Control and Inference.
        Econometrics, 5(4), 52.

    Examples:
        The cheap static-pool interval instead of the default inversion:

        >>> from geolift.scmtools import Permutation, SCModel
        >>> spec = Permutation(ci_method="clt")
        >>> spec.label
        'permutation'
        >>> model = SCModel(inference=[spec], verbose=False)
    """

    name: ClassVar[str] = "permutation"
    ci_method: Optional[str] = "inversion"
    metric: str = "studentized_residual"
    grid_resolution: int = 200
    max_total_fits: int = 10000

    def _engine(self) -> "BaseInference":
        return PermutationInference()

    def _compute_kwargs(self) -> dict[str, Any]:
        return {
            "method": self.ci_method,
            "metric": self.metric,
            "grid_resolution": self.grid_resolution,
            "max_total_fits": self.max_total_fits,
        }


@_boundary
@dataclass(frozen=True)
class Bootstrap(InferenceSpec):
    """Cluster bootstrap inference (`BootstrapInference`).

    Attributes:
        ci_method: "clt" (Wald from the bootstrap SD) or "quantile" (empirical
            percentiles).
        iterations: Number of bootstrap draws, an int of at least 2. At the
            default 100 the bootstrap SE varies by roughly 7% to 10% across
            seeds (coefficient of variation); set it higher for a more stable
            SE.
        seed: Seed for the resampling generator, a non-negative int.
        freeze_regularization: Reuse the main fit's CV-selected unit penalty in
            every draw instead of re-running the CV (SDID only): ~2x faster, CI
            preserved. See `BootstrapInference.compute_bounds`.

    References:
        Arkhangelsky, D., Athey, S., Hirshberg, D. A., Imbens, G. W. and
        Wager, S. (2021). Synthetic Difference-in-Differences. American
        Economic Review, 111(12), 4088-4118. Algorithm 2.

    Examples:
        The default for `SDIDModel` with several treated units, made explicit:

        >>> from geolift.scmtools import Bootstrap, SDIDModel
        >>> spec = Bootstrap(iterations=200, freeze_regularization=True)
        >>> spec.label
        'bootstrap'
        >>> model = SDIDModel(inference=[spec], verbose=False)
    """

    name: ClassVar[str] = "bootstrap"
    ci_method: str = "clt"
    iterations: int = 100
    seed: int = 0
    freeze_regularization: bool = False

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

    def _engine(self) -> "BaseInference":
        return BootstrapInference()

    def _compute_kwargs(self) -> dict[str, Any]:
        return {
            "method": self.ci_method,
            "iterations": self.iterations,
            "seed": self.seed,
            "freeze_regularization": self.freeze_regularization,
        }


@_boundary
@dataclass(frozen=True)
class Jackknife(InferenceSpec):
    """Leave-one-out jackknife inference (`JackknifeInference`).

    Attributes:
        ci_method: "clt", the only construction.

    References:
        Arkhangelsky, D., Athey, S., Hirshberg, D. A., Imbens, G. W. and
        Wager, S. (2021). Synthetic Difference-in-Differences. American
        Economic Review, 111(12), 4088-4118. Algorithm 3.

    Examples:
        >>> from geolift.scmtools import Jackknife, SDIDModel
        >>> model = SDIDModel(inference=[Jackknife()], verbose=False)
        >>> Jackknife().label
        'jackknife'
    """

    name: ClassVar[str] = "jackknife"
    ci_method: str = "clt"

    def _engine(self) -> "BaseInference":
        return JackknifeInference()

    def _compute_kwargs(self) -> dict[str, Any]:
        return {"method": self.ci_method}


@_boundary
@dataclass(frozen=True)
class Conformal(InferenceSpec):
    """Conformal (CWZ 2021) test-inversion inference (`ConformalInference`).

    Attributes:
        grid_resolution: Number of `tau0` candidates on the inversion grid, at
            least 2; the grid spacing sets the bound precision.
        df_adjustment: Inflate the pre-period residuals by a degrees-of-freedom
            factor before permuting; an optional non-CWZ heuristic.

    References:
        Chernozhukov, V., Wuthrich, K. and Zhu, Y. (2021). An Exact and Robust
        Conformal Inference Method for Counterfactual and Synthetic Controls.
        Journal of the American Statistical Association, 116(536), 1849-1864.

    Examples:
        SC family only; a coarser grid trades bound precision for speed:

        >>> from geolift.scmtools import Conformal, SCModel
        >>> model = SCModel(inference=[Conformal(grid_resolution=50)], verbose=False)
        >>> Conformal().label
        'conformal'
    """

    name: ClassVar[str] = "conformal"
    grid_resolution: int = 200
    df_adjustment: bool = False

    def __post_init__(self) -> None:
        object.__setattr__(
            self, "df_adjustment", validate_bool("df_adjustment", self.df_adjustment)
        )

    def _engine(self) -> "BaseInference":
        return ConformalInference()

    def _compute_kwargs(self) -> dict[str, Any]:
        return {
            "grid_resolution": self.grid_resolution,
            "df_adjustment": self.df_adjustment,
        }


# The specs `inference_to_dict` and `inference_from_dict` round-trip.
_SPEC_TYPES: dict[str, type[InferenceSpec]] = {
    "placebo": Placebo,
    "permutation": Permutation,
    "bootstrap": Bootstrap,
    "jackknife": Jackknife,
    "conformal": Conformal,
}


@_boundary
def inference_to_dict(spec: InferenceSpec) -> dict[str, Any]:
    """Converts an inference spec to a plain, JSON-ready dict.

    Args:
        spec: The inference spec.

    Returns:
        The engine name under "name", plus the spec's fields.
    """
    return {"name": spec.name, **asdict(spec)}


def inference_from_dict(data: Mapping[str, Any]) -> InferenceSpec:
    """Rebuilds an inference spec from `inference_to_dict` output.

    Args:
        data: The dict form, with the engine under "name".

    Returns:
        The inference spec.

    Raises:
        ValueError: The engine name is unknown.
    """
    params = dict(data)
    name = params.pop("name")
    if name not in _SPEC_TYPES:
        raise ValueError(f"unknown inference engine {name!r}.")
    return _SPEC_TYPES[name](**params)


def resolve_inference(
    inference: Optional[Sequence[InferenceSpec]],
    default: Sequence[InferenceSpec],
    *,
    do_permutation_test: Optional[bool] = None,
    do_bootstrap: Optional[bool] = None,
) -> list[InferenceSpec]:
    """Resolves the inference engines a model runs.

    An explicit `inference` list wins outright, `[]` included. Otherwise the
    result starts from `default`, adds the engine of each `True` flag not
    already present, then drops the engine of each `False` flag. Flags add to
    the default rather than replace it, so the shape-preferred engine stays in
    the set and remains the headline; pass `inference` for a different
    headline. `do_placebo_analysis` is intentionally not a parameter: it is the
    sensitivity axis, not an inference selector.

    Args:
        inference: Explicit specs, or None.
        default: The model's shape-default specs.
        do_permutation_test: `True` adds `Permutation`, `False` removes it, None
            leaves it unset.
        do_bootstrap: The same for `Bootstrap`.

    Returns:
        The resolved specs, in order.
    """
    if inference is not None:
        return list(inference)
    specs: list[InferenceSpec] = list(default)
    have: set[type[InferenceSpec]] = {type(spec) for spec in specs}
    for flag, cls in (
        (do_permutation_test, Permutation),
        (do_bootstrap, Bootstrap),
    ):
        if flag and cls not in have:
            specs.append(cls())
            have.add(cls)
    suppressed: tuple[type[InferenceSpec], ...] = tuple(
        cls
        for flag, cls in (
            (do_permutation_test, Permutation),
            (do_bootstrap, Bootstrap),
        )
        if flag is False
    )
    return [spec for spec in specs if not isinstance(spec, suppressed)]
