# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Prospective MDE and power for a candidate SCM-family study.

`analyze_power` fits a candidate study once and returns a `PowerAnalysis`.
`PowerAnalysis.mde` answers "how small an effect could this study resolve?";
`PowerAnalysis.power` answers "at this effect size, how likely am I to detect
it?". Both are arithmetic on the realized SEs, and they agree exactly because
the MDE is the numerical inversion of the power function `power` evaluates.

Describe the candidate as a `StudyConfig` over historical data: the treated
assignment is the candidate, and the held-out tail of the panel stands in for
the planned test window. `StudyConfig` requires `t_min < treatment_ds <= t_max`,
so set `treatment_ds` to the cut that leaves your planned test length at the
end of the panel. One `StudyConfig` evaluates one window; to check stability,
build several at different cuts and loop.

Inference comes from `model_factory`, so an MDE is a property of the candidate
and the inference construction together, e.g.
`lambda: SDIDModel(inference=[Placebo(ci_method="clt")], confidence_level=0.90)`.
`alpha` comes from the confidence level the realized headline bounds record.

Caller mistakes raise; data outcomes are reported through `status` (see
`MdeResult`). A low MDE does not make a candidate valid: the historical
window's effect is assumed zero, which holds only if no prior intervention,
outage or policy change touched it. After a study has run, report its estimate
and interval; an MDE from a realized post-period SE is not prospective.
"""

from __future__ import annotations

import math
from collections.abc import Callable, Sequence
from dataclasses import dataclass, field
from typing import Any, ClassVar, Literal, Mapping

from ..configs import AggregationState, StudyConfig
from ..exceptions import _boundary
from ..methods._model_base import routed
from ..methods.fit_result import FitResult
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..utils.constants import (
    CITails,
    usable_degrees_of_freedom,
    validate_confidence_level,
)
from .mde import _power_from_se, _validate_power, mde_from_se

# `ASCModel` / `RegularizedSCModel` subclass `SCModel` and `GSDIDModel`
# subclasses `SDIDModel`, so this union covers every supported model.
SupportedModel = SCModel | SDIDModel
ModelFactory = Callable[[], SupportedModel]

_EFFECT_SCALES: tuple[str, ...] = ("relative", "average")


def _validate_effect_sizes(
    effect_sizes: Sequence[float], ci_tails: str
) -> tuple[float, ...]:
    """Finite effects, at least one, non-negative only when two-sided.

    Two-sided power is symmetric in `|tau|`, so a signed grid there would
    silently collapse onto the same values and the magnitude-only rule stands.
    One-sided it does not: an effect in the untested direction has a rejection
    probability strictly below the configured null floor, which is a meaningful
    thing to ask for, so signed effects are accepted and read literally."""
    sizes = tuple(float(size) for size in effect_sizes)
    if not sizes:
        raise ValueError("effect_sizes must contain at least one effect size.")
    for size in sizes:
        if not math.isfinite(size):
            raise ValueError(f"effect_sizes must be finite; got {size!r}.")
        if ci_tails == "two" and size < 0.0:
            raise ValueError(
                f"effect_sizes must be non-negative magnitudes when "
                f"ci_tails='two' (two-sided power is symmetric in |tau|); got "
                f"{size!r}."
            )
    return sizes


def _validate_effect_scale(effect_scale: str) -> None:
    if effect_scale not in _EFFECT_SCALES:
        raise ValueError(
            f"effect_scale must be one of {_EFFECT_SCALES}; got {effect_scale!r}."
        )


def _validate_candidate(model: object, study: object) -> None:
    """Gate the caller's study and factory before spending a fit on them."""
    if not isinstance(study, StudyConfig):
        raise TypeError(
            f"study must be a StudyConfig (one shared treatment date); got "
            f"{type(study).__name__}. Staggered adoption has no single "
            f"treatment date, so a fixed pre/post window does not define a "
            f"study."
        )
    if not isinstance(model, (SCModel, SDIDModel)):
        raise TypeError(
            f"model_factory must return an SC-family or SDID-family model "
            f"(SCModel, ASCModel, RegularizedSCModel, SDIDModel, GSDIDModel); "
            f"got {type(model).__name__}. DIDModel and Mean2Model retain an SE "
            f"but no degrees of freedom, and StaggeredDIDModel has no fixed "
            f"pre/post window."
        )
    validate_confidence_level(model.confidence_level)
    if isinstance(model, SCModel) and study.state is AggregationState.NATIVE_MULTI:
        raise ValueError(
            f"SCModel hard-sets n_treated_units = 1, so it cannot evaluate a "
            f"natively multi-treated study ({len(study.treated_units)} treated "
            f"units). Set aggregation_method on the StudyConfig to collapse "
            f"them, or use SDIDModel / GSDIDModel, which are natively "
            f"multi-treated."
        )


# Extras surfaced as typed fields (`se`, `df`, `ci_tails`), plus `loo_effects` --
# a per-unit vector rather than scalar provenance, already reachable via
# `FitResult.loo_effects`.
_EXTRAS_EXCLUDED: frozenset[str] = frozenset({"se", "df", "ci_tails", "loo_effects"})


# What an analyzed candidate can report. `fitted` and the per-scale reasons are
# independent: a fit whose relative scale is undefined is still `fitted`, because
# the fit and the inference both succeeded.
PowerAnalysisStatus = Literal[
    "fitted", "fit_failed", "no_standard_error", "inference_unavailable"
]
# How summaries word each status other than "fitted"; any other status prints as is.
_STATUS_TEXT: dict[str, str] = {
    "fit_failed": "fit failed",
    "no_standard_error": "no standard error",
    "inference_unavailable": "inference failed",
}


def provenance_extras(extras: Mapping[str, Any]) -> dict[str, Any]:
    """Returns the engine extras worth reporting alongside an MDE.

    Only the *realized* headline engine's keys appear. Constructor arguments the
    engines do not write into their bounds dict (`seed`,
    `freeze_regularization`) are not among them, and neither is the reason an
    engine became the headline -- soft-fail notices go to a private buffer, not
    to the surviving engine's bounds.

    Args:
        extras: Whatever the realized headline engine emitted.

    Returns:
        `extras` less the keys already carried as typed fields (`se`, `df`,
        `ci_tails`) and the per-unit `loo_effects`.
    """
    return {key: val for key, val in extras.items() if key not in _EXTRAS_EXCLUDED}


def relative_scale(relative_se: float | None) -> tuple[float | None, str | None]:
    """Returns the usable relative-scale SE, or `None` plus the reason there is none.

    Args:
        relative_se: The fit's relative-effect standard error, if any.

    Returns:
        `(relative_se, None)` when it is finite and strictly positive, else
        `(None, reason)`; the relative row is undefined when the fitted
        counterfactual level is non-positive.
    """
    if relative_se is None or not math.isfinite(relative_se) or relative_se <= 0.0:
        return None, (
            f"no usable relative standard error (got {relative_se!r}); the "
            f"relative row is undefined when the fitted counterfactual level is "
            f'non-positive. Read `average_mde`, or pass effect_scale="average" to '
            "`power()`, for the absolute scale."
        )
    return relative_se, None


def _fmt(value: float | None) -> str:
    return "n/a" if value is None else f"{value:.4g}"


def _fmt_pct(value: float | None) -> str:
    return "n/a" if value is None else f"{value:.2%}"


def _format_engine_tag(
    estimator: str | None,
    inference_method: str | None,
    ci_method: str | None,
    ci_tails: str | None,
    degrees_of_freedom: int | None,
) -> str:
    """`estimator, engine/construction, ci_tails=…, df=nu`: the provenance two
    results must share before their numbers can be compared. Sidedness belongs
    here because a one-sided MDE is smaller than a two-sided one on the same
    fit."""
    return (
        f"{estimator or '?'}, {inference_method or 'no inference'}/"
        f"{ci_method or '?'}, ci_tails={ci_tails or '?'}, "
        f"df={degrees_of_freedom}"
    )


@dataclass(frozen=True)
class PowerPoint:
    """One `(effect, power)` reading off the power curve.

    Attributes:
        effect: The requested effect, on the result's `effect_scale`.
        power: Probability that the configured interval excludes zero at
            `effect`.
    """

    effect: float
    power: float


@dataclass(frozen=True)
class _Readout:
    """The provenance block `MdeResult` and `PowerResult` share.

    Every fit-derived field is optional: a `fit_failed` result has no ATT, SE,
    df, alpha or inference method to report. `status` discriminates, and
    describes the *fit or inference* outcome only -- a readout that is undefined
    on one scale leaves `status="fitted"` and sets that scale's reason instead."""

    status: PowerAnalysisStatus
    error: str | None = None
    att: float | None = None
    relative_att: float | None = None
    relative_se: float | None = None
    average_se: float | None = None
    degrees_of_freedom: int | None = None
    inference_method: str | None = None
    ci_method: str | None = None
    ci_tails: str | None = None
    estimator: str | None = None
    alpha: float | None = None
    inference_extras: Mapping[str, Any] = field(default_factory=dict)
    relative_unavailable_reason: str | None = None

    def _engine_tag(self) -> str:
        """See `_format_engine_tag`."""
        return _format_engine_tag(
            self.estimator,
            self.inference_method,
            self.ci_method,
            self.ci_tails,
            self.degrees_of_freedom,
        )

    def summary(self) -> str:
        """Overridden by both subclasses; never rendered from the base."""
        raise NotImplementedError

    def __str__(self) -> str:
        return self.summary()

    def __repr__(self) -> str:
        """Echo the one-line `summary()` instead of the dataclass field dump.

        Subclasses must be declared `@dataclass(..., repr=False)`: `@dataclass`
        regenerates `__repr__` unless the class's own body defines one."""
        return self.summary()


# `repr=False`: inherit `_Readout.__repr__` (the one-line summary) instead
# of regenerating the field dump over it. See that method's docstring.
@dataclass(frozen=True, repr=False)
class MdeResult(_Readout):
    """The smallest effect a candidate study could resolve, on both scales.

    `status` / `error` report a fit or engine that produced no SE rather than
    raising.

    The relative scale omits the randomness of its own denominator: conditional
    on the observed treated post-period mean, the delta-method SE is
    `(1 + relative_att)` times the reported one, so the reported figure is
    optimistic for a positive fitted effect and conservative for a negative one.
    The factor is 1 at the assumed-null `relative_att = 0`; apply it yourself
    when the window is not null. The relative scale is undefined when the fitted
    counterfactual level is non-positive; then `relative_mde` is `None` and
    `relative_unavailable_reason` says why.

    `att` and `relative_att` are the effect fitted on this window, which a power
    analysis assumes is null; a small MDE next to a large `relative_att` is
    mistracking, not precision.

    Two MDEs are comparable only if `inference_method`, `ci_method`, `ci_tails`
    and `degrees_of_freedom` all match and the studies share the analysis
    window, aggregation and the engine settings that move the SE without being
    recorded here (`seed`, `freeze_regularization`,
    `studentized_rmspe_floor_frac`).

    Attributes:
        status: "fitted", "fit_failed", "no_standard_error" or
            "inference_unavailable". Describes the fit or inference outcome
            only; the fit-derived fields are unset unless it is "fitted".
        error: Why `status` is not "fitted".
        att: Effect fitted on this window.
        relative_att: `att` as a fraction of the counterfactual.
        relative_se: Standard error on the relative scale; None when that
            scale is undefined.
        average_se: Standard error of `att`, from the headline engine.
        degrees_of_freedom: Degrees of freedom of the `t` cutoff.
        inference_method: Headline engine that produced the SE.
        ci_method: Interval construction of that engine.
        ci_tails: Sidedness of the test.
        estimator: Class name of the fitted model.
        alpha: One minus the confidence level the realized headline bounds
            record, not the level the model was asked for.
        inference_extras: The realized engine's extras; see
            `provenance_extras`.
        relative_unavailable_reason: Why the relative scale is undefined on an
            "fitted" fit. Only the relative scale carries one: an average-scale SE
            is a precondition of `status="fitted"`, so that scale is never the one
            missing.
        relative_mde: MDE as a fraction of the counterfactual; None when that
            scale is undefined.
        average_mde: MDE in the estimator's ATT units. `AVERAGE_EFFECT` is the
            average post-period effect, not a post-period total -- read it as
            "smallest average per-period effect, in outcome units". Converting
            to a business total is the domain caller's job: multiplying by the
            post-period count is valid for additive flow outcomes on regular
            periods and wrong for rates, stocks and averages.
        power: Target power the MDE is solved for.
    """

    engine: ClassVar[str] = "python"

    relative_mde: float | None = None
    average_mde: float | None = None
    power: float | None = None

    def summary(self) -> str:
        """Summarizes both scales, the target and the inference construction.

        `avg` is the average per-period effect in outcome units, not a total.

        Returns:
            One line; the status and error when the MDE is unavailable.
        """
        if self.status != "fitted":
            return f"MDE unavailable ({_STATUS_TEXT.get(self.status, self.status)}): {self.error or 'no detail'}"
        return (
            f"MDE = {_fmt_pct(self.relative_mde)} rel / "
            f"{_fmt(self.average_mde)} avg (not a total)  "
            f"at power {_fmt(self.power)}, alpha {_fmt(self.alpha)}  "
            f"({self._engine_tag()})"
        )


# `repr=False` for the same reason as `MdeResult` above.
@dataclass(frozen=True, repr=False)
class PowerResult(_Readout):
    """The power a candidate study has at each requested effect size, on one scale.

    What `PowerAnalysis.power` returns.

    Attributes:
        status: "fitted", "fit_failed", "no_standard_error" or
            "inference_unavailable". Describes the fit or inference outcome
            only; the fit-derived fields are unset unless it is "fitted".
        error: Why `status` is not "fitted".
        att: Effect fitted on this window, which a power analysis assumes
            is null.
        relative_att: `att` as a fraction of the counterfactual.
        relative_se: Standard error on the relative scale; None when that
            scale is undefined.
        average_se: Standard error of `att`, from the headline engine.
        degrees_of_freedom: Degrees of freedom of the `t` cutoff.
        inference_method: Headline engine that produced the SE.
        ci_method: Interval construction of that engine.
        ci_tails: Sidedness of the test.
        estimator: Class name of the fitted model.
        alpha: One minus the confidence level the realized headline bounds
            record, not the level the model was asked for.
        inference_extras: The realized engine's extras; see
            `provenance_extras`.
        relative_unavailable_reason: Why the relative scale is undefined on an
            "fitted" fit. Only the relative scale carries one: an average-scale SE
            is a precondition of `status="fitted"`, so that scale is never the one
            missing.
        power_at: One `PowerPoint` per requested effect, in input order. Empty
            when the requested scale is unavailable on an otherwise-fine fit;
            read `relative_unavailable_reason`, not `status`.
        effect_sizes: The validated effects requested.
        effect_scale: "relative" or "average". Under "average" the effects are
            AVERAGE per-period magnitudes in outcome units, on the same scale
            as `MdeResult.average_mde` and as the SE they are scored against --
            not post-period totals.
    """

    engine: ClassVar[str] = "python"

    power_at: tuple[PowerPoint, ...] = ()
    effect_sizes: tuple[float, ...] = ()
    effect_scale: Literal["relative", "average"] = "relative"

    def summary(self) -> str:
        """Summarizes the curve, the scale and the inference construction.

        Returns:
            One line; without a curve, the status and error, or the reason the
            requested scale is unavailable.
        """
        if self.status != "fitted":
            return f"Power unavailable ({_STATUS_TEXT.get(self.status, self.status)}): {self.error or 'no detail'}"
        if not self.power_at:
            return (
                f"No {self.effect_scale} power curve: "
                f"{self.relative_unavailable_reason or 'no detail'}  "
                f"({self._engine_tag()})"
            )
        curve = "  ".join(
            f"{point.effect:.4g}->{point.power:.2f}" for point in self.power_at
        )
        return f"Power ({self.effect_scale}): {curve}  ({self._engine_tag()})"


@dataclass(frozen=True)
class _FitSnapshot:
    """Everything a readout needs from a completed fit, held by value, so a
    later refit of the model cannot change a readout already taken. `ci_tails`
    lives on `PowerAnalysis` because it must survive a failed fit."""

    att: float
    relative_att: float
    average_se: float
    relative_se: float | None
    degrees_of_freedom: int
    alpha: float
    inference_method: str
    ci_method: str
    estimator: str
    inference_extras: Mapping[str, Any]
    relative_unavailable_reason: str | None


@_boundary
@dataclass(frozen=True)
class PowerAnalysis:
    """One fitted candidate study; every readout off it is free.

    What `analyze_power` returns. The fit happens once, inside that call;
    `mde()` and `power()` are arithmetic on its result, so any number of power
    targets, effect grids or scales cost one fit.

    `status` and `error` report a failed evaluation instead of raising, so a
    loop over candidate studies keeps one row per candidate. Caller errors
    still raise, from `analyze_power` itself.

    Attributes:
        status: "fitted", "fit_failed", "no_standard_error" or
            "inference_unavailable".
        ci_tails: The candidate's sidedness, read off the model; recorded even
            when the fit failed.
        error: Why `status` is not "fitted".
    """

    engine: ClassVar[str] = "python"

    status: PowerAnalysisStatus
    ci_tails: CITails
    error: str | None = None
    _snapshot: _FitSnapshot | None = None

    def __post_init__(self) -> None:
        """Enforces that `status == "fitted"` exactly when a snapshot is present."""
        has_snapshot = self._snapshot is not None
        if (self.status == "fitted") != has_snapshot:
            raise ValueError(
                f"a PowerAnalysis is 'fitted' exactly when it carries a fit "
                f"snapshot; got status={self.status!r} with a snapshot "
                f"{'present' if has_snapshot else 'absent'}."
            )

    def _shared_fields(self, snapshot: _FitSnapshot) -> dict[str, Any]:
        """The provenance block both result types carry.

        `inference_extras` is copied (top level only) so a caller mutating one
        result's extras cannot reach the others."""
        return {
            "att": snapshot.att,
            "relative_att": snapshot.relative_att,
            "average_se": snapshot.average_se,
            "relative_se": snapshot.relative_se,
            "degrees_of_freedom": snapshot.degrees_of_freedom,
            "inference_method": snapshot.inference_method,
            "ci_method": snapshot.ci_method,
            "ci_tails": self.ci_tails,
            "estimator": snapshot.estimator,
            "alpha": snapshot.alpha,
            "inference_extras": dict(snapshot.inference_extras),
            "relative_unavailable_reason": snapshot.relative_unavailable_reason,
        }

    def mde(self, *, power: float = 0.80) -> MdeResult:
        """Returns the smallest effect this study resolves at `power`, on both scales.

        No refit: the root is solved against the SEs this analysis already
        holds, so repeated targets cost nothing.

        Args:
            power: Target power, in (0, 1).

        Returns:
            The MDE; on a failed analysis, its status and error.

        Raises:
            ValueError: `power` is not a finite number in (0, 1). Raised even
                on a failed analysis.
        """
        _validate_power(power)
        snapshot = self._snapshot
        if snapshot is None:
            return MdeResult(status=self.status, error=self.error, power=power)
        # `pi` sees the effect only through `effect / se`, so the root in SE
        # units is scale-free: solve once and apply it to both scales, which
        # makes the conversion between them exact rather than approximate.
        delta = mde_from_se(
            1.0,
            alpha=snapshot.alpha,
            power=power,
            degrees_of_freedom=snapshot.degrees_of_freedom,
            ci_tails=self.ci_tails,
        )
        relative_se = snapshot.relative_se
        return MdeResult(
            status="fitted",
            power=power,
            average_mde=delta * snapshot.average_se,
            relative_mde=None if relative_se is None else delta * relative_se,
            **self._shared_fields(snapshot),
        )

    def power(
        self,
        *,
        effect_sizes: Sequence[float],
        effect_scale: Literal["relative", "average"] = "relative",
    ) -> PowerResult:
        """Returns the probability this study detects each of `effect_sizes`,
        counting only rejections in the effect's direction (see `power.mde`).

        No refit, so any number of grids and both scales come off the one fit.
        `power(effect_sizes=[mde().relative_mde])` reads back the MDE's target
        power; under `ci_tails="upper"` pass `[-relative_mde]`, since the MDE is
        a non-negative magnitude while these effects are read signed.

        Args:
            effect_sizes: Effects to score, read literally-signed; finite, at
                least one, and non-negative when two-sided.
            effect_scale: "relative" (fraction of the counterfactual) or
                "average" (per-period outcome units).

        Returns:
            The power curve; on a failed analysis, its status and error.

        Raises:
            ValueError: An argument is invalid. Both arguments are validated
                before `status` is consulted, so an invalid grid raises rather
                than being masked by a failed fit.
        """
        _validate_effect_scale(effect_scale)
        sizes = _validate_effect_sizes(effect_sizes, self.ci_tails)
        snapshot = self._snapshot
        if snapshot is None:
            return PowerResult(
                status=self.status,
                error=self.error,
                effect_sizes=sizes,
                effect_scale=effect_scale,
            )
        se = snapshot.relative_se if effect_scale == "relative" else snapshot.average_se
        points: tuple[PowerPoint, ...] = ()
        if se is not None:
            points = tuple(
                PowerPoint(
                    effect=size,
                    power=_power_from_se(
                        size,
                        se,
                        alpha=snapshot.alpha,
                        degrees_of_freedom=snapshot.degrees_of_freedom,
                        ci_tails=self.ci_tails,
                    ),
                )
                for size in sizes
            )
        return PowerResult(
            status="fitted",
            power_at=points,
            effect_sizes=sizes,
            effect_scale=effect_scale,
            **self._shared_fields(snapshot),
        )

    def summary(self) -> str:
        """Summarizes what was fitted, or why nothing was.

        Returns:
            One line: the estimator and inference construction, or the status
            and error.
        """
        snapshot = self._snapshot
        if snapshot is None:
            reason = self.error or "no detail"
            return f"Power analysis unavailable ({_STATUS_TEXT.get(self.status, self.status)}): {reason}"
        tag = _format_engine_tag(
            snapshot.estimator,
            snapshot.inference_method,
            snapshot.ci_method,
            self.ci_tails,
            snapshot.degrees_of_freedom,
        )
        return f"Power analysis fitted ({tag})"

    def __str__(self) -> str:
        return self.summary()

    def __repr__(self) -> str:
        """Echo the one-line `summary()` instead of the dataclass field dump."""
        return self.summary()


def _reduce_fit(
    model: SupportedModel, fit: FitResult
) -> tuple[PowerAnalysisStatus, str | None, _FitSnapshot | None]:
    """Reduce a completed fit to the snapshot both readouts read.

    Problems an engine can produce are reported as a `status` rather than
    raised, because the front door did the fitting itself and an engine that
    produced no SE is an outcome to report. The exception is an engine recording
    a level outside `(0, 1)`: that is a library invariant violation rather than a
    property of the candidate, so it raises."""
    result = fit.inference_result
    if result is None:
        return (
            "inference_unavailable",
            "no inference engine produced bounds for this fit (inference=[], or "
            "every selected engine soft-failed).",
            None,
        )
    se = result.extras.get("se")
    degrees_of_freedom = result.extras.get("df")
    if se is None or degrees_of_freedom is None:
        missing = "standard error" if se is None else "degrees of freedom"
        return (
            "no_standard_error",
            f"the headline engine {result.name!r} produced an interval but no "
            f"{missing}; test-inversion and conformal CIs are not built on a "
            f"Wald threshold, so no MDE follows from them.",
            None,
        )
    average_se = float(se)
    if not (math.isfinite(average_se) and average_se > 0.0):
        return (
            "no_standard_error",
            f"the headline engine {result.name!r} reports se={average_se!r}; "
            f"this calculation needs a finite, strictly positive standard error.",
            None,
        )
    usable_df = usable_degrees_of_freedom(degrees_of_freedom)
    if usable_df is None:
        # Reported rather than raised, deliberately: this is the one Wald input
        # that can go bad per fit, so a caller looping over candidate studies
        # drops that one instead of losing the loop.
        return (
            "no_standard_error",
            f"the headline engine {result.name!r} reports "
            f"df={degrees_of_freedom!r}; the `t` cutoff needs a whole unit "
            f"count of at least 1.",
            None,
        )
    alpha = 1.0 - float(result.confidence_level)
    if not (math.isfinite(alpha) and 0.0 < alpha < 1.0):
        # `_validate_candidate` already cleared the factory's model, so a bad level
        # here came from the engine's own bounds dict.
        raise ValueError(
            f"the headline engine {result.name!r} recorded "
            f"confidence_level={result.confidence_level!r}, giving alpha={alpha!r}; "
            f"expected a level strictly inside (0, 1)."
        )
    relative_se, relative_reason = relative_scale(fit.relative_se)
    return (
        "fitted",
        None,
        _FitSnapshot(
            att=fit.att,
            relative_att=fit.relative_att,
            average_se=average_se,
            relative_se=relative_se,
            degrees_of_freedom=usable_df,
            inference_method=result.name or fit.method,
            ci_method=result.ci_method,
            estimator=type(model).__name__,
            alpha=alpha,
            inference_extras=provenance_extras(result.extras),
            relative_unavailable_reason=relative_reason,
        ),
    )


@_boundary
def analyze_power(
    study: StudyConfig,
    *,
    model_factory: ModelFactory,
) -> PowerAnalysis:
    """Fits a candidate study ONCE; any number of readouts come off the result.

    ```
    analysis = analyze_power(study, model_factory=lambda: SDIDModel(...))
    analysis.mde(power=0.80)                          # MdeResult
    analysis.mde(power=0.90)                          # free
    analysis.power(effect_sizes=[0.02, 0.05, 0.10])   # PowerResult
    ```

    One complete model fit, routed inference and configured diagnostics
    included -- on the multi-treated bootstrap path that is `iterations` refits, not one
    solve. Everything after it is arithmetic on the realized SEs, so a second
    target or a second grid costs nothing.

    The returned analysis holds realized scalars, not the model, so it is
    stable under a later refit. To persist results, store the `MdeResult` /
    `PowerResult` fields rather than the analysis itself.

    Args:
        study: The candidate over historical data; its treated
            assignment is the candidate being evaluated.
        model_factory: Zero-argument callable returning the SC- or SDID-family
            model to fit; its inference supplies the SE and degrees of freedom.

    Returns:
        The analysis. A fit or an engine that did not produce what the
        calculation needs is reported through its `status`, which its readouts
        then carry forward.

    Raises:
        TypeError: The factory returns something outside the SC / SDID
            families, `study` is not a `StudyConfig`, or the model's
            `confidence_level` is not a number.
        ValueError: The model's `confidence_level` is out of range, or the
            study is natively multi-treated and the factory SC-family.

    References:
        Bloom, H. S. (1995). Minimum Detectable Effects: A Simple Way to
        Report the Statistical Power of Experimental Designs. Evaluation
        Review, 19(5), 547-556.

    Examples:
        California before Proposition 99, with a pseudo start in 1982, as the
        assumed-null window for a six-year study:

        >>> import pandas as pd
        >>> from geolift.scmtools import SDIDModel, StudyConfig, analyze_power
        >>> from geolift.scmtools.datasets import load_abadie_et_al_2010
        >>> df = load_abadie_et_al_2010()
        >>> df = df[df["year"] < 1988].copy()
        >>> df["year"] = pd.to_datetime(df["year"].astype(str), format="%Y")
        >>> df["treated"] = df["california"].astype(int)
        >>> study = StudyConfig(
        ...     panel=df,
        ...     outcome_var="cigsale",
        ...     unit_id_var="statename",
        ...     date_var="year",
        ...     treatment_var="treated",
        ...     treatment_ds="1982-01-01",
        ... )
        >>> analysis = analyze_power(
        ...     study,
        ...     model_factory=lambda: SDIDModel(do_backdating=False, verbose=False),
        ... )
        >>> analysis.status
        'fitted'
        >>> mde = analysis.mde(power=0.80)
        >>> round(mde.average_mde, 1), round(mde.relative_mde, 3)
        (3.9, 0.037)
        >>> [round(p.power, 2) for p in analysis.power(effect_sizes=[0.05, 0.20]).power_at]
        [0.97, 1.0]
    """
    if (rust := routed("analyze_power")) is not None:
        return rust(study, model_factory=model_factory)
    model = model_factory()
    _validate_candidate(model, study)
    # Read off the model, not the bounds dict, and before the fit, so a failed
    # candidate still reports the sidedness `power()` validates against.
    ci_tails = model.ci_tails
    try:
        model.fit(study=study)
    except Exception as exc:
        # Broad by intent: a candidate that will not fit is an outcome of a
        # planning call. Caller errors were raised above, before the fit.
        return PowerAnalysis(
            status="fit_failed",
            ci_tails=ci_tails,
            error=f"{type(exc).__name__}: {exc}",
        )
    status, error, snapshot = _reduce_fit(model, model.result())
    return PowerAnalysis(
        status=status, ci_tails=ci_tails, error=error, _snapshot=snapshot
    )


__all__ = ["PowerAnalysis", "analyze_power"]
