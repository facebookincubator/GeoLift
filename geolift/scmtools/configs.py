# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Configuration objects for SCMTools.

Data configs describe the panel and study design that `fit(study=...)`
consumes: `StudyConfig` with the `AggregationState` and `AggregationMethod` enums
(defined in `study_config`), and `StaggeredStudyConfig` (defined in
`staggered_config`); both are importable from here. Argument configs bundle
settings shared across models: `ModelConfig` holds the constructor arguments every model accepts and
`PlotConfig` the arguments every `plot()` accepts, so one config can be reused
when comparing models.

A config carries only the arguments you set. Precedence is explicit keyword
argument > config > the model's own default:

    cfg = ModelConfig(confidence_level=0.8, decimals=2)
    SCModel(config=cfg)                 # confidence_level=0.8, decimals=2
    SCModel(config=cfg, decimals=6)     # decimals=6 (explicit wins), conf=0.8
    SCModel()                           # all model defaults (config=None)

Model-specific arguments (`inference=`, `wins_threshold=`, `rolling_window=`,
...) pass straight through as keywords.
"""

from __future__ import annotations

from collections.abc import Callable, Mapping
from typing import Any, cast, get_args, Literal, Optional, TypeVar

from .exceptions import _boundary
from .staggered_config import StaggeredCellConfig, StaggeredCells, StaggeredStudyConfig
from .study_config import (  # noqa: F401
    _coerce_timestamp,
    AggregationMethod,
    AggregationState,
    BaseStudyConfig,
    StudyConfig,
)
from .utils.constants import (
    CITails,
    validate_bool,
    validate_ci_tails,
    validate_confidence_level,
    validate_int,
)


_T = TypeVar("_T")


class _Default:
    """A signature default that a config may override; prints as its value."""

    __slots__ = ("value",)

    def __init__(self, value: object) -> None:
        self.value = value

    def __repr__(self) -> str:
        return repr(self.value)

    def __bool__(self) -> bool:
        raise TypeError(f"unresolved signature default {self!r}")


class _Unset(_Default):
    """A config field left unset, so each model's own default applies."""

    __slots__ = ()

    def __repr__(self) -> str:
        return "<model default>"


_UNSET_FIELD: Any = _Unset(None)


def default(value: _T) -> _T:
    """Marks `value` as a signature default that `config=` may override."""
    return cast(_T, _Default(value))


def _only_set(items: dict[str, Any]) -> dict[str, Any]:
    """Drop entries left at a signature default."""
    return {k: v for k, v in items.items() if not isinstance(v, _Default)}


def _resolve(
    canonical: dict[str, Any], config_kwargs: dict[str, Any], explicit: dict[str, Any]
) -> dict[str, Any]:
    """explicit > config > signature default > canonical default."""
    resolved = {**canonical, **config_kwargs}
    for name, value in explicit.items():
        if not isinstance(value, _Default):
            resolved[name] = value
        elif name not in config_kwargs:
            resolved[name] = value.value
    return resolved


# Canonical defaults for the `SCMToolsModel` base constructor args, shared by
# every model except `StaggeredSDIDModel`, which turns backdating off.
_MODEL_BASE_DEFAULTS: dict[str, Any] = {
    "confidence_level": 0.95,
    "ci_tails": "two",
    "do_backdating": True,
    "backdating_test_split": 0.3,
    "decimals": 4,
    "verbose": True,
}

# Canonical defaults for the shared `plot()` args.
_PLOT_BASE_DEFAULTS: dict[str, Any] = {
    "date_cadence": "Day",
    "outcome_label": None,
    "date_label": None,
    "treatment_date_label": None,
    "treated_label": None,
    "show_figures": True,
    "save_figures": False,
    "file_path": None,
    "width": 1000,
    "height": 600,
    "date_tick": None,
    "date_tickformat": None,
    "universal_font_size": 13,
    "decimals": 2,
    "style": "classic",
    "labels": None,
}

# `plot(style=...)` values, each drawn by its own module under `utils/`.
PlotStyle = Literal["classic", "geolift"]
PLOT_STYLES: tuple[str, ...] = get_args(PlotStyle)

# Signature defaults for the config-covered arguments, built from the tables above.
_MODEL_DEFAULT: dict[str, Any] = {
    k: default(v) for k, v in _MODEL_BASE_DEFAULTS.items()
}
_PLOT_DEFAULT: dict[str, Any] = {k: default(v) for k, v in _PLOT_BASE_DEFAULTS.items()}

_MODEL_ARG_CHECKS: dict[str, Callable[[Any], Any]] = {
    "confidence_level": validate_confidence_level,
    "ci_tails": validate_ci_tails,
    "do_backdating": lambda value: validate_bool("do_backdating", value),
    "decimals": lambda value: validate_int("decimals", value, minimum=0),
    "verbose": lambda value: validate_bool("verbose", value),
}


def _checked_model_args(args: dict[str, Any]) -> dict[str, Any]:
    """`args` with each base argument in it checked and normalized."""
    return {
        name: _MODEL_ARG_CHECKS[name](value) if name in _MODEL_ARG_CHECKS else value
        for name, value in args.items()
    }


@_boundary
class ModelConfig:
    """Constructor arguments common to every SCMTools model.

    These are exactly the `SCMToolsModel` base arguments, accepted by `SCModel`,
    `ASCModel`, `RegularizedSCModel`, `SDIDModel`, `GSDIDModel`, `DIDModel`,
    `Mean2Model`, `StaggeredDIDModel`, `StaggeredSDIDModel` and
    `StaggeredGSDIDModel`. Pass one to any model via `config=`. Only the
    arguments you set are applied: explicit keyword arguments still win, and
    unset ones use the model's default. Model-specific arguments (`inference=`,
    `wins_threshold=`, `method=`, `clustered_std_errors=`, ...) are not here;
    pass them per model.

    Args:
        confidence_level: Confidence level of every interval and test.
        ci_tails: "two", or the finite bound of a one-sided interval ("lower"
            tests a positive effect).
        do_backdating: Whether to run the backdating check.
        backdating_test_split: Fraction of the pre-period, taken from its end,
            that the backdating check treats as post-period.
        decimals: Decimal places in printed output.
        verbose: Whether to print diagnostics; correctness notices print
            regardless.

    Raises:
        TypeError: A set argument has the wrong type, as in `SCMToolsModel`.
        ValueError: A set argument has a bad value, as in `SCMToolsModel`.
    """

    def __init__(
        self,
        *,
        confidence_level: float = _UNSET_FIELD,
        ci_tails: CITails = _UNSET_FIELD,
        do_backdating: bool = _UNSET_FIELD,
        backdating_test_split: float = _UNSET_FIELD,
        decimals: int = _UNSET_FIELD,
        verbose: bool = _UNSET_FIELD,
    ) -> None:
        self._set: dict[str, Any] = _checked_model_args(
            _only_set(
                {
                    "confidence_level": confidence_level,
                    "ci_tails": ci_tails,
                    "do_backdating": do_backdating,
                    "backdating_test_split": backdating_test_split,
                    "decimals": decimals,
                    "verbose": verbose,
                }
            )
        )

    def as_kwargs(self) -> dict[str, Any]:
        """Lists the arguments that were set.

        Returns:
            A new kwargs dict holding only the set arguments.
        """
        return dict(self._set)

    def __repr__(self) -> str:
        inner = ", ".join(f"{k}={v!r}" for k, v in self._set.items())
        return f"ModelConfig({inner})"


@_boundary
class PlotConfig:
    """Arguments common to every model `plot()` (SC / SDID / DID / Staggered).

    Pass one to any model's `plot()` via `config=`. Only the arguments you set
    are applied: explicit keyword arguments still win, and unset ones use that
    `plot()`'s own default, so e.g. `StaggeredDIDModel`'s `date_label` is
    preserved. Per-plot extras go straight through `plot()`'s keyword
    arguments: `print_effects` / `rolling_window` (SC / SDID only).
    `Mean2Model` has no `plot()`.

    Args:
        date_cadence: "Year", "Month", "Week" or "Day"; sets the default date
            ticks and the effect labels.
        outcome_label: Outcome label, shown as given; None uses `outcome_var`
            with underscores as spaces, each word capitalized.
        date_label: Date label, shown as given; None uses `date_var` the same way.
        treatment_date_label: Treatment-date label, shown as given; None uses
            the model's default under "classic" and draws none under "geolift".
        treated_label: Treated-series label, shown as given; None uses the
            model's default ("Treated Unit", or "Treated Units (Mean)" / "(Sum)"
            for several).
        show_figures: Whether to display the figures.
        save_figures: Whether to save the figures as PNG files.
        file_path: Directory for saved figures; None uses a dated default.
        width: Figure width in pixels.
        height: Figure height in pixels.
        date_tick: Plotly `dtick` for the date axis; None picks one from
            `date_cadence`.
        date_tickformat: Date tick label format, e.g. "%b-%Y"; None picks one
            from `date_cadence`.
        universal_font_size: Base font size.
        decimals: Plot display precision, default 2; distinct from the model's
            own `decimals`, which governs the printed results table.
        style: "classic" (the default) or "geolift", the GeoLift look.
        labels: Wording overrides, keyed like `utils.plot_text.LABELS` (e.g.
            `{"donor_units": "Donor Geos"}`); a call's own `labels` merge over
            them key by key. Unknown keys raise.
    """

    def __init__(
        self,
        *,
        date_cadence: str = _UNSET_FIELD,
        outcome_label: Optional[str] = _UNSET_FIELD,
        date_label: Optional[str] = _UNSET_FIELD,
        treatment_date_label: Optional[str] = _UNSET_FIELD,
        treated_label: Optional[str] = _UNSET_FIELD,
        show_figures: bool = _UNSET_FIELD,
        save_figures: bool = _UNSET_FIELD,
        file_path: Optional[str] = _UNSET_FIELD,
        width: int = _UNSET_FIELD,
        height: int = _UNSET_FIELD,
        date_tick: Optional[str] = _UNSET_FIELD,
        date_tickformat: Optional[str] = _UNSET_FIELD,
        universal_font_size: int = _UNSET_FIELD,
        decimals: int = _UNSET_FIELD,
        style: PlotStyle = _UNSET_FIELD,
        labels: Optional[Mapping[str, str]] = _UNSET_FIELD,
    ) -> None:
        self._set: dict[str, Any] = _only_set(
            {
                "date_cadence": date_cadence,
                "outcome_label": outcome_label,
                "date_label": date_label,
                "treatment_date_label": treatment_date_label,
                "treated_label": treated_label,
                "show_figures": show_figures,
                "save_figures": save_figures,
                "file_path": file_path,
                "width": width,
                "height": height,
                "date_tick": date_tick,
                "date_tickformat": date_tickformat,
                "universal_font_size": universal_font_size,
                "decimals": decimals,
                "style": style,
                "labels": labels,
            }
        )

    def as_kwargs(self) -> dict[str, Any]:
        """Lists the plot arguments that were set.

        Returns:
            A new kwargs dict holding only the set arguments.
        """
        return dict(self._set)

    def __repr__(self) -> str:
        inner = ", ".join(f"{k}={v!r}" for k, v in self._set.items())
        return f"PlotConfig({inner})"


def resolve_model_config(
    config: Optional[ModelConfig], **explicit: Any
) -> dict[str, Any]:
    """Resolves the base constructor arguments.

    Precedence is explicit > config > default.

    Args:
        config: The model's `config=` argument, or None.
        **explicit: The model `__init__`'s config-covered arguments as received;
            any still at a `default(...)` marker count as not passed and fall
            through to `config`, then the marker's value.

    Returns:
        Every base argument with its resolved, checked value.

    Raises:
        TypeError: `confidence_level`, `do_backdating`, `decimals` or `verbose`
            has the wrong type.
        ValueError: `confidence_level` is not strictly between 0 and 1,
            `decimals` is negative, or `ci_tails` is unknown.
    """
    return _checked_model_args(
        _resolve(_MODEL_BASE_DEFAULTS, config.as_kwargs() if config else {}, explicit)
    )


def resolve_plot_config(
    config: Optional[PlotConfig], **explicit: Any
) -> dict[str, Any]:
    """Resolves the shared `plot()` arguments.

    Precedence is explicit > config > default; `labels` from the config and the
    call merge key by key, the call's winning.

    Args:
        config: The `plot()` call's `config=` argument, or None.
        **explicit: The `plot()` arguments as received; any still at a
            `default(...)` marker fall through to `config`, then the marker's
            value.

    Returns:
        Every shared plot argument with its resolved value.

    Raises:
        ValueError: `style` is not one of `PLOT_STYLES`.
    """
    config_kwargs = config.as_kwargs() if config else {}
    resolved = _resolve(_PLOT_BASE_DEFAULTS, config_kwargs, explicit)
    call_labels = explicit.get("labels")
    if config_kwargs.get("labels") and not isinstance(call_labels, _Default):
        resolved["labels"] = {**config_kwargs["labels"], **(call_labels or {})}
    if resolved["style"] not in PLOT_STYLES:
        raise ValueError(
            f"`style` must be one of {PLOT_STYLES}; got {resolved['style']!r}."
        )
    return resolved


__all__ = [
    "AggregationState",
    "AggregationMethod",
    "StaggeredCellConfig",
    "StudyConfig",
    "StaggeredStudyConfig",
    "StaggeredCells",
    "ModelConfig",
    "PlotConfig",
]
