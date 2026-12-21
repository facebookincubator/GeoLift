# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Experiment design: propose treated and donor units from a historical panel,
then evaluate the assignment's MDE on a reserved historical block with
`power.analyze_power`.

The design reads exactly `training_periods` + `test_periods` periods of
`frequency` ending on `evaluation_end_ds` (default: the last period of any
non-excluded unit), skipping periods no non-excluded unit has, as the analysis
does. The training periods drive cost, eligibility and selection;
the final `test_periods` periods feed only the MDE fit. Other rows are
validated, never used. Design-stage estimator selection reads training periods
only.

A unit's cost is its `cost_var` (default: the outcome) summed over the training
periods, and must be nonnegative. One arm, `cost_arm`, is filled to at least
`cost_share` of the total cost. Assignment uses factor-model selection,
seeded random sampling, or best-of-n validation of candidate assignments. The
design itself needs at least two training periods and two units; `min_units`, `require_positive_cost`, the cost-arm unit floor and the
two relative-scale guards add a caller's own rules.
"""

from __future__ import annotations

import hashlib
import json
import math
import warnings
from collections.abc import Callable, Mapping, Sequence
from dataclasses import asdict, dataclass, field, replace
from statistics import fmean, NormalDist, variance
from typing import Any, cast, ClassVar, get_args, Literal, TYPE_CHECKING

import numpy as np
import pandas as pd
from pandas.tseries.frequencies import to_offset
from pandas.tseries.offsets import BaseOffset, Day, Tick

from ..configs import (
    _coerce_timestamp,
    _MODEL_BASE_DEFAULTS,
    AggregationState,
    BaseStudyConfig,
    PlotStyle,
    StudyConfig,
)
from ..exceptions import _boundary, SCMToolsWarning
from ..inference.config import (
    _SPEC_TYPES,
    inference_from_dict,
    inference_to_dict,
    InferenceSpec,
    Placebo,
)
from ..methods._model_base import plot_module, routed
from ..methods.base import SCMToolsModel
from ..power.analysis import (
    _validate_effect_scale,
    _validate_effect_sizes,
    analyze_power,
    MdeResult,
    SupportedModel,
)
from ..power.mde import _critical_value, _power_from_se
from ..selection.cv._common import aggregation_for, build_model, ModelName
from ..selection.cv.select import CVObjective
from ..utils import plot_text
from ..utils.constants import (
    CITails,
    DONOR_COL_PREFIX,
    validate_ci_tails,
    validate_confidence_level,
)
from ..utils.jsonable import jsonable
from ..utils.main import warn_caller
from ..utils.parallel import single_threaded_blas
from ..utils.stats import relative_effect_denom
from . import _estimator_selection, mde_interval, selectors
from ._candidate_types import (
    CandidateMethod,
    CandidateSource,
    DesignCandidate,
    DesignCandidatesResult,
    normalize_methods,
)
from ._estimator_selection import DesignSelection, ROLLING_SCORED_PERIODS

if TYPE_CHECKING:
    import plotly.graph_objects as go

UnitId = int | str
CostArm = Literal["treated", "donor"]
DesignMethod = Literal["factor", "random", "best_of_n"]
AssignmentStatus = Literal[
    "assigned", "infeasible", "search_failed", "insufficient_history"
]
DetectabilityStatus = Literal[
    "estimated",
    "fit_failed",
    "no_standard_error",
    "inference_unavailable",
    "inference_disabled",
    "not_evaluated",
    "unreachable",
]
RelativeStatus = Literal["available", "unavailable", "rejected"]

# Versions of `DesignResult.to_dict()` and of the saved `specification`. Bump
# one when a key is renamed, removed or changes meaning.
DESIGN_RESULT_SCHEMA_VERSION = 6
SPECIFICATION_SCHEMA_VERSION = 1
# The factor fit needs two training periods to see any variation.
_MIN_TRAINING_FLOOR = 2
# Both arms need a unit.
_MIN_UNITS_FLOOR = 2
_COST_ARMS: tuple[CostArm, ...] = get_args(CostArm)

_ESTIMATORS: tuple[ModelName, ...] = get_args(ModelName)
_PRUNE_MIN_MEAN_RATIO = 1.0 / 20.0
_PRUNE_MAX_ZERO_SHARE = 0.5
_TREATED = "__design_treated__"
_BEST_OF_N_SHORTLIST = 5
# Fewest treated series before the multi-window MDE warns.
_MIN_TREATED_SERIES = 6
# |1 - c^2 x v| below this counts as the boundary, where power only nears 50%.
_UNREACHABLE_TOL = 1e-9
# `DesignResult.plot` arguments `plot_mde_by_test_length` also takes.
_MDE_PLOT_ARGS = frozenset(
    {
        "method",
        "show_figure",
        "save_figure",
        "file_path",
        "width",
        "height",
        "universal_font_size",
        "decimals",
    }
)


def _finite_number(value: object) -> float | None:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        return None
    number = float(value)
    return number if math.isfinite(number) else None


def _check_fraction(
    name: str, value: object, *, allow_one: bool = False, minimum: float | None = None
) -> float:
    number = _finite_number(value)
    if number is None or not (
        (0.0 < number if minimum is None else minimum <= number)
        and (number <= 1.0 if allow_one else number < 1.0)
    ):
        low = "(0" if minimum is None else f"[{minimum:g}"
        high = "1]" if allow_one else "1)"
        raise ValueError(
            f"`{name}` must be a finite number in {low}, {high}; got {value!r}."
        )
    return number


def _canonical_id(value: object) -> UnitId:
    """Plain `int` or `str`; never cast one into the other."""
    if isinstance(value, (bool, np.bool_)):
        raise TypeError(f"unit IDs must be int or str, not bool; got {value!r}.")
    if isinstance(value, (int, np.integer)):
        return int(value)
    if isinstance(value, np.str_):
        return str(value)
    if isinstance(value, str):
        return value
    raise TypeError(
        f"unit IDs must be int or str; got {type(value).__name__} {value!r}."
    )


def _tagged(ids: Sequence[UnitId]) -> list[list[object]]:
    return [[type(unit).__name__, unit] for unit in ids]


def _id_order(unit: UnitId) -> tuple[str, UnitId]:
    return type(unit).__name__, unit


def _offset(frequency: object) -> BaseOffset:
    if not isinstance(frequency, str):
        raise TypeError(
            f"`frequency` must be a pandas offset alias; got {frequency!r}."
        )
    try:
        return to_offset(frequency)
    except ValueError:
        raise ValueError(
            f"`frequency` must be a pandas offset alias such as 'D' or 'W-MON'; "
            f"got {frequency!r}."
        ) from None


def _sub_daily(offset: BaseOffset) -> bool:
    return isinstance(offset, Tick) and offset.nanos < Day().nanos


def _on_grid(stamps: pd.DatetimeIndex, offset: BaseOffset) -> np.ndarray:
    """Whether each stamp is a period start of `offset`: midnight unless the
    frequency is shorter than a day, and on the offset's anchor. Multi-day
    frequencies such as "7D" have no anchor, so any midnight qualifies."""
    series = pd.Series(stamps)
    on = np.ones(len(series), dtype=bool)
    if not _sub_daily(offset):
        on &= (series == series.dt.normalize()).to_numpy()
        if isinstance(offset, Tick):
            return on
    if isinstance(offset, Tick):
        return on & (series == series.dt.floor(offset)).to_numpy()
    return on & np.array([offset.is_on_offset(stamp) for stamp in stamps], dtype=bool)


def _coerce_period(value: pd.Timestamp, name: str, offset: BaseOffset) -> pd.Timestamp:
    ts = _coerce_timestamp(value, field_name=name)
    if not _on_grid(pd.DatetimeIndex([ts]), offset)[0]:
        raise ValueError(
            f"`{name}` must be a period start of the frequency {offset.freqstr!r}; "
            f"got {ts}."
        )
    return ts


def _iso(stamp: pd.Timestamp, offset: BaseOffset) -> str:
    return stamp.isoformat() if _sub_daily(offset) else stamp.date().isoformat()


@_boundary
@dataclass(frozen=True, kw_only=True)
class DesignConfig:
    """Inputs to `design_study`.

    A unit's cost is its `cost_var` (default: the outcome) summed over the
    training periods; total cost covers the units left after exclusions (and,
    with `require_positive_cost`, after zero-cost units).

    Attributes:
        panel: One row per unit and period.
        outcome_var: Numeric outcome column.
        unit_id_var: Unit ID column; IDs must be all int or all str.
        date_var: Date column; every date is a period start of `frequency`.
        frequency: Pandas offset alias of the panel's periods, e.g. "D",
            "W-MON" or "MS".
        cost_var: Column that sizes the arms instead of the outcome, with a
            nonnegative training total per unit: a budget column splits budget,
            a column of ones splits unit counts.
        cost_arm: "treated" or "donor": the arm filled to `cost_share`.
        cost_share: Target fraction of total cost in `cost_arm`, in (0, 1).
            The search stops once the arm reaches it and holds at least
            `min_cost_arm_units`, so the realized share is at least the target.
        training_periods: Periods that drive cost, eligibility and selection,
            at least 2. Fewer than twice `test_periods` warns and is recorded
            in the result's `validity_warnings`.
        test_periods: Periods after training, which feed only the MDE fit.
        evaluation_end_ds: Last period of the window; defaults to the last
            period of any non-excluded unit.
        target_power: Power the MDE is solved for, in [0.5, 1).
        effect_sizes: Effects to report power at; needs `effect_scale`.
        effect_scale: "relative" (fraction of the counterfactual) or "average"
            (per-period outcome units).
        confidence_level: Confidence level of the test the MDE assumes.
        ci_tails: "two", or the finite bound of a one-sided test ("lower"
            tests a positive effect).
        estimator: Analysis estimator. When unset and `selection` is None,
            `default_estimators` applies. To choose it by cross-validation
            yourself, run `selection.cv.select.select_estimator_by_cv` on a
            study and pass its winner here.
        default_estimators: Estimators for an unset `estimator`: the first for
            one treated unit, the second for more. Defaults to SC and SDID.
        inference: Inference specs; None uses the estimator's default and `[]`
            disables inference, and so the MDE.
        aggregation_method: "mean" or "sum" to collapse the treated units;
            defaults to "mean" for SC/ASC with several treated units.
        excluded_units: Units kept out of both arms and the total cost, and
            reported in the result. To restrict the design to a subset of
            units, filter `panel` instead.
        forced_treated_units: Units put in the treated arm before the search.
        forced_donor_units: Units put in the donor arm before the search.
            Forced units of `cost_arm` count toward `cost_share`, and
            per-unit size constraints do not apply to them.
        zero_fill: Treat missing unit-periods as zero; a period missing for
            every unit is skipped, not filled.
        max_unit_share: Per-unit cap; a unit with at least this share of total
            cost cannot join `cost_arm`.
        min_unit_outcome: Per-unit floor; a unit whose training outcome total is
            below this cannot join `cost_arm`.
        max_unit_outcome: Per-unit ceiling; a unit whose training outcome total
            exceeds this cannot join `cost_arm`. Both outcome bounds are inclusive
            and independent of `cost_var`; ineligible units stay in the other arm.
        min_units: Fewest units left after exclusions, at least 2; fewer is
            infeasible. It does not size either arm.
        require_positive_cost: Leave units with zero training cost out of both
            arms and of `min_units`; otherwise they are assigned like any other.
        min_cost_arm_units: Fewest units in `cost_arm`, forced units included;
            the search keeps adding units past the cost target until the arm
            holds this many. None sets no floor.
        min_relative_se: Reject the relative MDE when the relative SE is below
            this floor; None sets no floor.
        max_abs_relative_effect: Reject the relative MDE when the reserved
            block's relative effect is at least this in magnitude; None sets no
            ceiling.
        mde_windows: Windows the MDE uses, newest first: window 1 tests on the
            reserved block, each earlier one ends where the next starts, and each
            keeps `training_periods` before it. 1 is the one-fit MDE; 2 or more
            solves power `Phi((d - c x SE(d)) / S) = target_power`, with c the
            test's cutoff, SE(d)^2 = SEbar^2 + v x d^2 and S = max(SEbar, RMS).
            SEbar is the mean of the windows' SEs, RMS the root mean square of
            their null estimates, and v = CV^2 / n the SE growth under an
            effect: CV is the population coefficient of variation of the treated
            units' mean training outcome over the n treated series the estimator
            sees, and v is 0 for one series or a placebo SE. When c^2 x v >= 1
            power peaks below 50% and the status is "unreachable". With v > 0
            and fewer than 6 treated series the MDE may be optimistic, and the
            design warns. A short history or a
            failed window uses the windows that fit and warns;
            `Detectability.mde_windows_used` records the count. Windows 2 and up
            reuse the periods the assignment was selected on, so a selected
            assignment can make the MDE optimistic.
            Best-of-n skips past test blocks overlapping its validation block,
            requesting older windows instead. The MDE carries a GPQ interval;
            coverage and caveats: see `design.mde_interval`.
        mde_test_periods: Test lengths to also report the MDE at, in
            `DesignResult.mde_by_test_periods`, each a positive int no larger
            than `test_periods`, none repeated. Each length keeps the assignment, estimator
            and inference and refits only the MDE on the window that length
            would read; all use the same number of MDE windows, the most every
            length can afford. None or empty reports none.
        design_method: "factor" (the default), "random" to fill the cost
            arm in a seeded random order, or "best_of_n" to validate several
            random assignments. All use the same eligibility rules.
        budget_aware: For random and best-of-n sampling, choose uniformly
            among eligible units fitting the remaining cost target. If none
            fits, take the smallest crossing unit. The target remains a
            minimum; whole units may overshoot it. Defaults to False.
        n_designs: Maximum assignment draws to point-fit for "best_of_n".
        n_shortlist: Maximum point fits to shortlist for "best_of_n", default 5.
            The smallest absolute validation estimates (or fewer when fewer
            fit) are shortlisted on the average scale when requested, otherwise
            the relative scale. Only the shortlist runs inference; its lowest
            usable validation MDE wins. Ties keep the first draw; failed
            inference does not promote another draw into the shortlist.
        validation_periods: Final training periods reserved for best-of-n
            validation; defaults to `test_periods`. At least two training
            periods must remain before this block (28 with rolling selection).
            The final test block is used only after picking an assignment.
        random_seed: Nonnegative integer seed for assignment sampling. Input
            row order does not affect a seeded assignment.
        selection: None, or "rolling_origin" or "full_fission" to choose the
            estimator by that cross-validation objective on the training
            periods; the winner is saved in `specification`. Needs `estimator`
            and `aggregation_method` unset, and rolling origin needs at least
            28 training periods. With None, no estimator is selected.
    """

    panel: pd.DataFrame = field(compare=False)
    outcome_var: str
    unit_id_var: str
    date_var: str
    frequency: str
    cost_var: str | None = None
    cost_arm: CostArm
    cost_share: float
    training_periods: int
    test_periods: int
    evaluation_end_ds: pd.Timestamp | None = None
    target_power: float = 0.80
    effect_sizes: Sequence[float] | None = None
    effect_scale: Literal["relative", "average"] | None = None
    confidence_level: float = _MODEL_BASE_DEFAULTS["confidence_level"]
    ci_tails: CITails = _MODEL_BASE_DEFAULTS["ci_tails"]
    estimator: ModelName | None = None
    default_estimators: tuple[ModelName, ModelName] = ("SC", "SDID")
    inference: Sequence[InferenceSpec] | None = None
    aggregation_method: Literal["mean", "sum"] | None = None
    excluded_units: Sequence[UnitId] = ()
    forced_treated_units: Sequence[UnitId] = ()
    forced_donor_units: Sequence[UnitId] = ()
    zero_fill: bool = False
    max_unit_share: float | None = None
    min_unit_outcome: float | None = None
    max_unit_outcome: float | None = None
    min_units: int = _MIN_UNITS_FLOOR
    require_positive_cost: bool = False
    min_cost_arm_units: int | None = None
    min_relative_se: float | None = None
    max_abs_relative_effect: float | None = None
    mde_windows: int = 4
    mde_test_periods: Sequence[int] | None = None
    design_method: DesignMethod = "factor"
    random_seed: int = 0
    budget_aware: bool = False
    n_designs: int = 20
    n_shortlist: int = _BEST_OF_N_SHORTLIST
    validation_periods: int | None = None
    selection: CVObjective | None = None

    def __post_init__(self) -> None:
        roles = (self.outcome_var, self.unit_id_var, self.date_var)
        if not all(isinstance(role, str) for role in roles) or len(set(roles)) != 3:
            raise ValueError(
                f"outcome_var, unit_id_var and date_var must be three distinct "
                f"column names; got {roles!r}."
            )
        if self.cost_var is not None and (
            not isinstance(self.cost_var, str)
            or self.cost_var in (self.unit_id_var, self.date_var)
        ):
            raise ValueError(
                f"`cost_var` must be a column name other than the unit and date "
                f"columns; got {self.cost_var!r}."
            )
        _offset(self.frequency)
        if self.cost_arm not in _COST_ARMS:
            raise ValueError(
                f"`cost_arm` must be 'treated' or 'donor'; got {self.cost_arm!r}."
            )
        share = _check_fraction("cost_share", self.cost_share)
        object.__setattr__(self, "cost_share", share)
        self._validate_window()
        power = _check_fraction("target_power", self.target_power, minimum=0.5)
        object.__setattr__(self, "target_power", power)
        self._validate_inference_settings()
        self._validate_constraints()
        self._validate_estimator_choice()
        self._validate_design_method()
        self._validate_assignment_validation()

    def _validate_design_method(self) -> None:
        if self.design_method not in get_args(DesignMethod):
            raise ValueError(
                f"`design_method` must be one of {get_args(DesignMethod)}; "
                f"got {self.design_method!r}."
            )
        if not isinstance(self.budget_aware, bool):
            raise TypeError(
                f"`budget_aware` must be a bool; got {self.budget_aware!r}."
            )
        if self.budget_aware and self.design_method == "factor":
            raise ValueError("`budget_aware` requires random or best-of-n sampling.")
        seed: object = self.random_seed
        if (
            isinstance(seed, bool)
            or not isinstance(seed, (int, np.integer))
            or seed < 0
        ):
            raise ValueError(f"`random_seed` must be a nonnegative int; got {seed!r}.")
        object.__setattr__(self, "random_seed", int(seed))

    def _validate_assignment_validation(self) -> None:
        for name in ("n_designs", "n_shortlist", "validation_periods"):
            value = getattr(self, name)
            if name == "validation_periods" and value is None:
                continue
            if (
                isinstance(value, bool)
                or not isinstance(value, (int, np.integer))
                or value < 1
            ):
                raise ValueError(f"`{name}` must be a positive int; got {value!r}.")
            object.__setattr__(self, name, int(value))
        if self.design_method != "best_of_n":
            if self.validation_periods is not None:
                raise ValueError(
                    "`validation_periods` requires design_method='best_of_n'."
                )
            return
        if self.inference == ():
            raise ValueError(
                "`best_of_n` requires inference to validate assignment MDEs."
            )
        periods = self.validation_periods or self.test_periods
        needed = (
            _MIN_TRAINING_FLOOR + ROLLING_SCORED_PERIODS + 1
            if self.selection == "rolling_origin"
            else _MIN_TRAINING_FLOOR
        )
        if self.training_periods - periods < needed:
            raise ValueError(
                f"`best_of_n` needs at least {needed} training periods before "
                f"its {periods}-period validation block."
            )
        object.__setattr__(self, "validation_periods", periods)

    def _validate_estimator_choice(self) -> None:
        defaults = tuple(self.default_estimators)
        if len(defaults) != 2 or not set(defaults) <= set(_ESTIMATORS):
            raise ValueError(
                f"`default_estimators` must be two of {_ESTIMATORS}, for one "
                f"treated unit and for more; got {self.default_estimators!r}."
            )
        object.__setattr__(self, "default_estimators", defaults)
        if self.selection is None:
            return
        if self.selection not in get_args(CVObjective):
            raise ValueError(
                "`selection` must be None, 'rolling_origin' or 'full_fission'; "
                f"got {self.selection!r}."
            )
        if self.estimator is not None or self.aggregation_method is not None:
            raise ValueError(
                "Design-stage selection chooses the estimator; leave `estimator` "
                "and `aggregation_method` unset."
            )
        needed = _MIN_TRAINING_FLOOR + ROLLING_SCORED_PERIODS + 1
        if self.selection == "rolling_origin" and self.training_periods < needed:
            raise ValueError(
                f"Rolling-origin selection needs at least {needed} training "
                f"periods ({_MIN_TRAINING_FLOOR} to fit on, "
                f"{ROLLING_SCORED_PERIODS} scored periods and the last period the "
                f"folds are anchored on); got {self.training_periods}."
            )

    def _validate_window(self) -> None:
        for name in ("training_periods", "test_periods", "mde_windows"):
            value = getattr(self, name)
            if (
                isinstance(value, bool)
                or not isinstance(value, (int, np.integer))
                or value < 1
            ):
                raise ValueError(f"`{name}` must be a positive int; got {value!r}.")
            object.__setattr__(self, name, int(value))
        self._validate_test_lengths()
        if self.training_periods < _MIN_TRAINING_FLOOR:
            raise ValueError(
                f"The design requires at least {_MIN_TRAINING_FLOOR} training "
                f"periods before the reserved test block; got "
                f"{self.training_periods}."
            )
        if self.evaluation_end_ds is not None:
            object.__setattr__(
                self,
                "evaluation_end_ds",
                _coerce_period(
                    self.evaluation_end_ds, "evaluation_end_ds", _offset(self.frequency)
                ),
            )

    def _validate_test_lengths(self) -> None:
        lengths = self.mde_test_periods
        if lengths is None:
            return
        if isinstance(lengths, (str, bytes)):
            raise TypeError("`mde_test_periods` must be a sequence of ints.")
        for length in lengths:
            if (
                isinstance(length, bool)
                or not isinstance(length, (int, np.integer))
                or length < 1
            ):
                raise ValueError(
                    f"`mde_test_periods` must hold positive ints; got {length!r}."
                )
            if length > self.test_periods:
                raise ValueError(
                    f"test length {length} exceeds `test_periods` "
                    f"({self.test_periods}); set `test_periods` to the longest length "
                    "wanted, so no period the assignment was selected on is a test "
                    "period."
                )
        lengths = tuple(map(int, lengths))
        if len(set(lengths)) != len(lengths):
            raise ValueError(f"`mde_test_periods` repeats a length; got {lengths}.")
        object.__setattr__(self, "mde_test_periods", lengths)

    def _validate_inference_settings(self) -> None:
        level = validate_confidence_level(self.confidence_level)
        object.__setattr__(self, "confidence_level", level)
        validate_ci_tails(self.ci_tails)
        if self.ci_tails != "two" and self.confidence_level <= 0.5:
            raise ValueError("A one-sided interval requires confidence_level > 0.5.")
        if (self.effect_sizes is None) != (self.effect_scale is None):
            raise ValueError(
                "A power grid needs both `effect_sizes` and `effect_scale`."
            )
        if self.effect_sizes is not None:
            _validate_effect_scale(cast(str, self.effect_scale))
            object.__setattr__(
                self,
                "effect_sizes",
                _validate_effect_sizes(self.effect_sizes, self.ci_tails),
            )
        if self.estimator is not None and self.estimator not in _ESTIMATORS:
            raise ValueError(
                f"`estimator` must be one of {_ESTIMATORS}; got {self.estimator!r}."
            )
        if self.inference is not None:
            specs = tuple(self.inference)
            if not all(isinstance(spec, InferenceSpec) for spec in specs):
                raise TypeError("`inference` must contain InferenceSpec instances.")
            unknown = [s.name for s in specs if s.name not in _SPEC_TYPES]
            if unknown:
                raise ValueError(f"unsupported inference engines: {unknown}.")
            object.__setattr__(self, "inference", specs)
        if self.aggregation_method not in (None, "mean", "sum"):
            raise ValueError(
                f"`aggregation_method` must be None, 'mean' or 'sum'; got "
                f"{self.aggregation_method!r}."
            )

    def _validate_constraints(self) -> None:
        for name in ("zero_fill", "require_positive_cost"):
            if not isinstance(getattr(self, name), bool):
                raise TypeError(
                    f"`{name}` must be a bool; got {getattr(self, name)!r}."
                )
        named: list[UnitId] = []
        for name in ("excluded_units", "forced_treated_units", "forced_donor_units"):
            value = getattr(self, name)
            if isinstance(value, (str, bytes)):
                raise TypeError(f"`{name}` must be a sequence of unit IDs.")
            # Canonical order, so the arms and the assignment hash ignore input order.
            ids = tuple(sorted(map(_canonical_id, value), key=_id_order))
            if len(set(ids)) != len(ids):
                raise ValueError(f"`{name}` contains duplicate IDs.")
            object.__setattr__(self, name, ids)
            named.extend(ids)
        if len(set(named)) != len(named):
            raise ValueError(
                "a unit can be in only one of `excluded_units`, "
                "`forced_treated_units` and `forced_donor_units`."
            )
        if self.max_unit_share is not None:
            cap = _check_fraction("max_unit_share", self.max_unit_share, allow_one=True)
            object.__setattr__(self, "max_unit_share", cap)
        self._validate_outcome_bounds()
        units: object = self.min_units
        if (
            isinstance(units, bool)
            or not isinstance(units, (int, np.integer))
            or units < _MIN_UNITS_FLOOR
        ):
            raise ValueError(
                f"`min_units` must be an int >= {_MIN_UNITS_FLOOR}; got {units!r}."
            )
        object.__setattr__(self, "min_units", int(units))
        self._validate_arm_floor()
        self._validate_guards()

    def _validate_outcome_bounds(self) -> None:
        for name in ("min_unit_outcome", "max_unit_outcome"):
            value = getattr(self, name)
            if value is None:
                continue
            number = _finite_number(value)
            if number is None or number < 0:
                raise ValueError(
                    f"`{name}` must be a finite number >= 0; got {value!r}."
                )
            object.__setattr__(self, name, number)
        if (
            self.min_unit_outcome is not None
            and self.max_unit_outcome is not None
            and self.min_unit_outcome > self.max_unit_outcome
        ):
            raise ValueError("`min_unit_outcome` must be <= `max_unit_outcome`.")

    def _validate_arm_floor(self) -> None:
        floor: object = self.min_cost_arm_units
        if floor is None:
            return
        if (
            isinstance(floor, bool)
            or not isinstance(floor, (int, np.integer))
            or floor < 1
        ):
            raise ValueError(
                f"`min_cost_arm_units` must be None or an int >= 1; got {floor!r}."
            )
        object.__setattr__(self, "min_cost_arm_units", int(floor))

    def _validate_guards(self) -> None:
        floor = self.min_relative_se
        if floor is not None:
            number = _finite_number(floor)
            if number is None or number < 0:
                raise ValueError(
                    f"`min_relative_se` must be a finite number >= 0; got {floor!r}."
                )
            object.__setattr__(self, "min_relative_se", number)
        ceiling = self.max_abs_relative_effect
        if ceiling is not None:
            number = _finite_number(ceiling)
            if number is None or number <= 0:
                raise ValueError(
                    f"`max_abs_relative_effect` must be a finite number > 0; got "
                    f"{ceiling!r}."
                )
            object.__setattr__(self, "max_abs_relative_effect", number)

    def _forced(self) -> tuple[Sequence[UnitId], Sequence[UnitId]]:
        """Forced units of `cost_arm`, then of the other arm."""
        treated, donors = self.forced_treated_units, self.forced_donor_units
        return (treated, donors) if self.cost_arm == "treated" else (donors, treated)


@_boundary
@dataclass(frozen=True)
class ExcludedUnit:
    """A unit left out of both arms or of `cost_arm`.

    Attributes:
        unit_id: The unit.
        reason: "caller_excluded", "zero_training_cost",
            "below_min_unit_outcome", "above_max_unit_outcome" or
            "at_or_above_max_unit_share".
    """

    unit_id: UnitId
    reason: str


@_boundary
@dataclass(frozen=True)
class HistoricalWindow:
    """The periods the design reads, as ISO dates, or ISO timestamps for a
    frequency shorter than a day.

    Attributes:
        training_periods: Requested training periods.
        test_periods: Requested test periods.
        available_periods: Window periods present in the panel.
        training_start: First training period.
        training_end: Last training period.
        evaluation_start: First test period.
        evaluation_end: Last test period.
    """

    training_periods: int
    test_periods: int
    available_periods: int
    training_start: str
    training_end: str
    evaluation_start: str
    evaluation_end: str


@_boundary
@dataclass(frozen=True)
class Detectability:
    """MDE and power of the proposed assignment on the test periods.

    The test periods are assumed to hold no effect. `status` covers fit and
    inference; `relative_status` covers the relative scale alone.

    Attributes:
        status: "estimated", "not_evaluated", "inference_disabled", "fit_failed",
            "no_standard_error", "inference_unavailable", or "unreachable" when
            a multi-window power never reaches `target_power`; an unreachable
            design keeps its power curve but has no MDE.
        reason: Why the status is not "estimated".
        target_power: Power the MDE is solved for.
        relative_mde: `mde.relative_mde` once the relative effect is finite and
            the `DesignConfig` relative-scale guards pass.
        relative_status: "available", "unavailable", or "rejected" for a non-finite
            relative effect or by a guard.
        relative_reason: Why the relative scale is not "available".
        ci_tails: Sidedness of the test.
        estimator: Estimator fitted.
        aggregation_method: How the treated units were collapsed, if at all.
        inference_default: The estimator's default inference for this panel.
        inference_notices: Engines dropped, fallen back from, or soft-failed.
        effect_scale: Scale of `power_curve`.
        power_curve: `(effect, power)` pairs for `effect_sizes`, on the MDE's
            error scale.
        power_curve_reason: Why `power_curve` is empty despite `effect_sizes`.
        mde: The fit's `MdeResult`: the unguarded MDE on both scales, the fitted
            effect and its SE, and the test's engine, df and alpha. None when no
            fit ran. With several windows, `average_mde` and `relative_mde` are
            the multi-window MDE, None when "unreachable"; the effect and SE stay
            window 1's.
        mde_windows_used: Windows the MDE used; None when no MDE was computed.
        mde_window_terms: `(scale, mean_se, rms, v, df)` per scale: the windows'
            mean SE, the root mean square of their null estimates (NaN for one
            window), the SE growth, and the SE-pivot degrees of freedom of the
            intervals. A multi-window power reads S = max(mean_se, rms) (see
            `DesignConfig.mde_windows`); see `design.mde_interval` for the
            intervals. Empty when no MDE was computed.
        mde_peak: `(scale, effect, power)` per scale of an "unreachable"
            design: the highest power and the effect magnitude where it occurs,
            infinite when power only approaches it; empty otherwise.
        average_mde_interval: `(lower, upper)` GPQ interval on `mde.average_mde`
            at the test's confidence level; None without an MDE or when
            "unreachable". Coverage and caveats: see `design.mde_interval`.
        relative_mde_interval: The same on `relative_mde`; None when the
            relative scale is not "available".
        power_curve_interval: `(effect, lower, upper)` GPQ power band for each
            `power_curve` effect.
        pre_period_rmse: Root mean squared gap between the observed and fitted
            counterfactual treated series over the training periods. None when
            no fit ran.
        pre_period_relative_rmse: `pre_period_rmse` over the counterfactual
            baseline the relative effect divides by, the fitted counterfactual's
            mean over the test periods, so it reads on the scale of
            `mde.relative_att`. None when no fit ran or that baseline is not
            positive.
        unit_weights: `(donor, weight)` pairs of the fit's donor weights, in
            ascending unit order; empty for estimators without unit weights.
    """

    status: DetectabilityStatus
    reason: str | None = None
    target_power: float | None = None
    relative_mde: float | None = None
    relative_status: RelativeStatus | None = None
    relative_reason: str | None = None
    ci_tails: str | None = None
    estimator: str | None = None
    aggregation_method: str | None = None
    inference_default: tuple[Mapping[str, Any], ...] = ()
    inference_notices: tuple[str, ...] = ()
    effect_scale: str | None = None
    power_curve: tuple[tuple[float, float], ...] = ()
    power_curve_reason: str | None = None
    mde: MdeResult | None = None
    pre_period_rmse: float | None = None
    pre_period_relative_rmse: float | None = None
    unit_weights: tuple[tuple[UnitId, float], ...] = ()
    mde_windows_used: int | None = None
    mde_window_terms: tuple[tuple[str, float, float, float, float], ...] = ()
    mde_peak: tuple[tuple[str, float, float], ...] = ()
    average_mde_interval: tuple[float, float] | None = None
    relative_mde_interval: tuple[float, float] | None = None
    power_curve_interval: tuple[tuple[float, float, float], ...] = ()

    def power(
        self,
        effect_sizes: Sequence[float],
        effect_scale: Literal["relative", "average"],
    ) -> tuple[tuple[float, float], ...]:
        """`(effect, power)` pairs for `effect_sizes` under the test the MDE
        solves, counting only rejections in the effect's direction as
        `power.mde` defines power. Effects are read signed, as in
        `PowerAnalysis.power`: under `ci_tails="upper"` pass `-mde`.

        Raises:
            ValueError: An argument is invalid, or there is no power on
                `effect_scale`: `status` is not "estimated" or "unreachable", or the
                relative scale is not "available".
        """
        _validate_effect_scale(effect_scale)
        mde = self.mde
        if self.status not in ("estimated", "unreachable") or mde is None:
            raise ValueError(f"the detectability is {self.status}: {self.reason}")
        if effect_scale == "relative" and self.relative_status != "available":
            raise ValueError(f"the relative scale is {self.relative_status}")
        tails = cast(CITails, self.ci_tails)
        sizes = _validate_effect_sizes(effect_sizes, tails)
        if (self.mde_windows_used or 1) > 1:
            _, mean_se, rms, v, _ = next(
                t for t in self.mde_window_terms if t[0] == effect_scale
            )
            spread = max(mean_se, rms)
            critical = _critical_value(
                cast(float, mde.alpha), mde.degrees_of_freedom, tails
            )
            curve = []
            for effect in sizes:
                signed = {"two": abs(effect), "lower": effect, "upper": -effect}
                threshold = critical * math.sqrt(mean_se**2 + v * effect**2)
                power = NormalDist().cdf((signed[tails] - threshold) / spread)
                curve.append((effect, power))
            return tuple(curve)
        se = mde.relative_se if effect_scale == "relative" else mde.average_se
        return tuple(
            (
                effect,
                _power_from_se(
                    effect,
                    cast(float, se),
                    alpha=cast(float, mde.alpha),
                    degrees_of_freedom=mde.degrees_of_freedom,
                    ci_tails=tails,
                ),
            )
            for effect in sizes
        )

    def power_interval(
        self,
        effect_sizes: Sequence[float],
        effect_scale: Literal["relative", "average"],
    ) -> tuple[tuple[float, float, float], ...]:
        """`(effect, lower, upper)` GPQ power band for `effect_sizes`, read as
        in `power`, at the test's confidence level.

        Raises:
            ValueError: As `power` does.
        """
        self.power([0.0], effect_scale)
        tails = cast(CITails, self.ci_tails)
        sizes = _validate_effect_sizes(effect_sizes, tails)
        signs: dict[str, Callable[[float], float]] = {
            "two": abs,
            "lower": float,
            "upper": lambda e: -e,
        }
        signed = signs[tails]
        draws, v, critical = self._interval_draws(effect_scale)
        band = mde_interval.power_bounds(
            draws,
            v,
            critical,
            [signed(effect) for effect in sizes],
            cast(float, cast(MdeResult, self.mde).alpha),
        )
        return tuple((effect, lo, hi) for effect, (lo, hi) in zip(sizes, band))

    def _interval_draws(
        self, effect_scale: str
    ) -> tuple[tuple[np.ndarray, np.ndarray], float, float]:
        """The GPQ draws on `effect_scale`, its SE growth v and the cutoff c."""
        mde = cast(MdeResult, self.mde)
        alpha = cast(float, mde.alpha)
        tails = cast(CITails, self.ci_tails)
        _, mean_se, rms, v, df = next(
            t for t in self.mde_window_terms if t[0] == effect_scale
        )
        draws = mde_interval.interval_draws(
            windows=cast(int, self.mde_windows_used),
            degrees_of_freedom=df,
            mean_se=mean_se,
            rms=rms,
        )
        return draws, v, _critical_value(alpha, mde.degrees_of_freedom, tails)

    def _mde_interval(self, effect_scale: str) -> tuple[float, float]:
        z_power = NormalDist().inv_cdf(cast(float, self.target_power))
        alpha = cast(float, cast(MdeResult, self.mde).alpha)
        draws, v, critical = self._interval_draws(effect_scale)
        return mde_interval.mde_bounds(draws, v, critical, z_power, alpha)


@_boundary
@dataclass(frozen=True)
class DesignResult:
    """The proposed assignment, its detectability, and how it was made.

    Unit IDs ascend. An unavailable MDE never withdraws an assignment.

    Attributes:
        assignment_status: "assigned"; "insufficient_history"; "infeasible", when no
            split meets the constraints; or "search_failed", a numerical
            failure or a search that stopped short of a feasible split.
        cost_arm: As requested.
        requested_cost_share: As requested.
        window: The periods read.
        specification: Settings the study declaration saves, under their own
            `schema_version`; see `model_from_specification`.
        provenance: Settings and hash behind the assignment, for audit.
        assignment_reason: Why the status is not "assigned".
        unmet_constraints: Constraints an infeasible request misses.
        treated_unit_ids: Units to mark treated in the analysis `StudyConfig`.
        donor_unit_ids: The other assigned units; the donors.
        excluded_units: Units in neither arm, with reasons.
        cost_arm_ineligible_units: Units that the per-unit size constraints
            kept out of `cost_arm`.
        total_cost: Training cost of the assignable units.
        excluded_cost: Training cost of the caller-excluded units.
        zero_filled_cells: Unit-periods that `zero_fill` set to zero.
        realized_cost: Training cost of `cost_arm`.
        realized_cost_share: `realized_cost` over `total_cost`.
        detectability: MDE and power of the assignment.
        selection: Every candidate's score and the winner when
            `DesignConfig.selection` is set, else None.
        assignment_trials: Best-of-n draws, with treated IDs, signed validation
            `validation_att` and `validation_relative_att`, absolute `point_score`,
            shortlist membership, validation MDE `score`, estimator, status and
            failure reasons; empty for other methods. Both scores use the average
            scale when requested, otherwise the relative scale. MDE scores apply
            the relative guards; unshortlisted draws have no MDE score.
        validity_warnings: The text of each warning the design emitted about
            its validity, such as training shorter than twice the test window
            or MDE windows left out; empty when none fired.
        mde_by_test_periods: One row per `DesignConfig.mde_test_periods`
            length, in the order given, with `test_periods`; `relative_mde`,
            guarded as `Detectability.relative_mde`, NaN when unavailable, and
            its GPQ interval `relative_mde_lower` and `relative_mde_upper`;
            `mde_windows_used`, the same at every length unless a window fit
            failed; `status`, "estimated", the
            `assignment_status` when it is not "assigned", a `Detectability.status`
            or the relative scale's "unavailable" or "rejected"; `reason`; and
            the shared `target_power`, `ci_tails` and `confidence_level`. None
            when no lengths were requested.
    """

    engine: ClassVar[str] = "python"

    assignment_status: AssignmentStatus
    cost_arm: CostArm
    requested_cost_share: float
    window: HistoricalWindow
    specification: Mapping[str, Any]
    provenance: Mapping[str, Any]
    assignment_reason: str | None = None
    unmet_constraints: tuple[str, ...] = ()
    treated_unit_ids: tuple[UnitId, ...] = ()
    donor_unit_ids: tuple[UnitId, ...] = ()
    excluded_units: tuple[ExcludedUnit, ...] = ()
    cost_arm_ineligible_units: tuple[ExcludedUnit, ...] = ()
    total_cost: float | None = None
    excluded_cost: float | None = None
    zero_filled_cells: int = 0
    realized_cost: float | None = None
    realized_cost_share: float | None = None
    detectability: Detectability = field(
        default_factory=lambda: Detectability(status="not_evaluated")
    )
    selection: DesignSelection | None = None
    assignment_trials: tuple[Mapping[str, Any], ...] = ()
    validity_warnings: tuple[str, ...] = ()
    mde_by_test_periods: pd.DataFrame | None = field(default=None, compare=False)

    def to_dict(self) -> dict[str, Any]:
        """Plain JSON-ready values under a top-level `schema_version`.

        Follows the `utils.jsonable` convention: an unavailable number is
        `None` (a `*reason` field says why where one applies) and an unbounded
        one is `"Infinity"` / `"-Infinity"`. Version 3: the MDE and power curve
        can come from several windows; see `detectability.mde_windows_used`.
        Version 4: `detectability.mde_window_terms` is `(scale, mean_se, rms, v, df)`,
        the SE can grow with the effect, and an "unreachable" status carries
        `detectability.mde_peak`. Version 5: a failed holdout search reads
        "search_failed". Version 6: statuses read "assigned", "estimated",
        "available", "fitted" and "selected" where version 5 used "ok".
        """
        return {
            "schema_version": DESIGN_RESULT_SCHEMA_VERSION,
            **cast(dict[str, Any], jsonable(asdict(self))),
        }

    def to_json(self) -> str:
        return json.dumps(self.to_dict(), allow_nan=False, sort_keys=True)

    def plot(
        self,
        style: PlotStyle | None = None,
        labels: Mapping[str, str] | None = None,
        effect_scale: Literal["relative", "average"] | None = None,
        **kwargs: Any,
    ) -> None:
        """Shows the figures `figures` draws, with the same arguments, and
        returns nothing, so a call ending a notebook cell prints nothing after
        them."""
        for figure in self.figures(style, labels, effect_scale, **kwargs):
            figure.show()

    def figures(
        self,
        style: PlotStyle | None = None,
        labels: Mapping[str, str] | None = None,
        effect_scale: Literal["relative", "average"] | None = None,
        **kwargs: Any,
    ) -> list[go.Figure]:
        """Draws every design figure the result holds without showing them,
        titled with the estimator and subtitled with the arms' unit counts:
        the power curve with its MDE marked, then the relative MDE by test
        length when `mde_by_test_periods` was computed. A design with intervals
        shades its power interval as a band, draws the MDE interval as a
        whisker through the MDE dot, and draws each length's MDE interval as a
        whisker. `plot` shows them.

        Args:
            style: "classic" or "geolift", picking the module as a model's `plot()`
                does; None is `"classic"`.
            effect_scale: The power curve's scale; None is the design's own
                `effect_scale`, else "relative".
            labels: Wording overrides for this call (`plot_text.LABELS` keys), e.g.
                `{"treated_units": "Holdout Geos"}`; unknown keys raise.
            **kwargs: Passed to `plot_power_curve`, e.g. `title`; `method` and
                the size and file arguments also reach
                `plot_mde_by_test_length`.

        Returns:
            The figures, power curve first.

        Raises:
            TypeError: `show_figure` is passed; `plot` shows the figures.
        """
        if "show_figure" in kwargs:
            raise TypeError(
                "`show_figure` is not an argument: `plot()` shows the figures and "
                "`figures()` returns them without showing them."
            )
        module = plot_module(style)
        found = self.detectability
        if found.status == "not_evaluated" and found.reason is None:
            found = replace(found, reason=self.assignment_reason)
        if found.estimator is not None:
            panel = plot_text.panel(
                len(self.treated_unit_ids),
                len(self.donor_unit_ids),
                plot_text.words(labels),
            )
            kwargs.setdefault("method", f"{found.estimator} on {panel}")
        kwargs["show_figure"] = False
        scale = effect_scale or found.effect_scale or "relative"
        drawn = module.plot_power_curve(
            found, effect_scale=scale, labels=labels, **kwargs
        )
        if self.mde_by_test_periods is not None:
            shared = {k: v for k, v in kwargs.items() if k in _MDE_PLOT_ARGS}
            drawn += module.plot_mde_by_test_length(
                self.mde_by_test_periods, labels=labels, **shared
            )
        return drawn


@_boundary
def model_from_specification(specification: Mapping[str, Any]) -> SCMToolsModel:
    """Builds the analysis model for a saved specification.

    Diagnostics stay at their defaults. Pass
    `specification["aggregation_method"]` to the `StudyConfig`. A
    specification without `schema_version` reads as version 1. Its
    `estimator_default` is True when the estimator came from
    `default_estimators`. The flags
    `inference_default` and `aggregation_default` mark resolved defaults
    that analysis can recompute for a different estimator. A specification
    saved without them keeps its inference as chosen and its aggregation as
    a default.

    Args:
        specification: A `DesignResult.specification`.

    Returns:
        The unfitted analysis model.

    Raises:
        ValueError: The specification has a `schema_version` other than the one
            this release reads, or names no usable estimator.
        TypeError, ValueError: Its `confidence_level` or `ci_tails` fails the
            model's checks.
    """
    version = specification.get("schema_version", 1)
    if version != SPECIFICATION_SCHEMA_VERSION:
        raise ValueError(
            f"specification schema version {version!r} is not readable here; "
            f"this release reads version {SPECIFICATION_SCHEMA_VERSION}."
        )
    estimator = specification.get("estimator")
    if estimator not in _ESTIMATORS:
        raise ValueError(f"specification has no usable estimator: {estimator!r}.")
    saved = specification.get("inference")
    return build_model(
        estimator,
        inference=None if saved is None else [inference_from_dict(s) for s in saved],
        confidence_level=specification["confidence_level"],
        ci_tails=cast(CITails, specification["ci_tails"]),
    )


# --- panel and window -------------------------------------------------------


def _validated_frame(config: DesignConfig) -> pd.DataFrame:
    """The panel's roles as `unit` / `date` / `y` / `cost`, with canonical IDs
    and dates. `cost` copies `y` unless `cost_var` is set."""
    panel = config.panel
    if not isinstance(panel, pd.DataFrame):
        raise TypeError(f"`panel` must be a DataFrame; got {type(panel).__name__}.")
    cost_var = config.outcome_var if config.cost_var is None else config.cost_var
    # The study's own checks: a non-empty panel with every role column present
    # and non-null. `_skipped_period_warnings` names the periods a gap skips.
    with warnings.catch_warnings():
        warnings.filterwarnings("ignore", ".*unevenly spaced", SCMToolsWarning)
        BaseStudyConfig(
            panel=panel,
            outcome_var=config.outcome_var,
            unit_id_var=config.unit_id_var,
            date_var=config.date_var,
            covariates=[cost_var] if cost_var != config.outcome_var else [],
        )
    for kind, column in (("outcome", config.outcome_var), ("cost", cost_var)):
        values = panel[column]
        if not pd.api.types.is_numeric_dtype(values) or pd.api.types.is_bool_dtype(
            values
        ):
            raise TypeError(f"{kind} column {column!r} must be numeric.")
    ids = {raw: _canonical_id(raw) for raw in panel[config.unit_id_var].unique()}
    if len({type(unit) for unit in ids.values()}) > 1:
        raise TypeError("unit IDs must all be int or all be str, not a mix.")
    dates = pd.to_datetime(panel[config.date_var])
    offset = _offset(config.frequency)
    if not _on_grid(pd.DatetimeIndex(dates.unique()), offset).all():
        raise ValueError(
            f"dates must be period starts of the frequency {offset.freqstr!r}."
        )
    frame = pd.DataFrame(
        {
            "unit": pd.Series(
                [ids[raw] for raw in panel[config.unit_id_var]], dtype=object
            ),
            "date": dates.to_numpy(),
            "y": panel[config.outcome_var].to_numpy(dtype=float),
            "cost": panel[cost_var].to_numpy(dtype=float),
        }
    )
    duplicated = frame.duplicated(["unit", "date"])
    if duplicated.any():
        examples = frame.loc[duplicated, ["unit", "date"]].head(5).to_dict("records")
        raise ValueError(f"panel has duplicate unit-date rows, e.g. {examples}.")
    return frame


def _window_rows(
    config: DesignConfig, frame: pd.DataFrame, window: pd.DatetimeIndex
) -> tuple[pd.DataFrame, int]:
    """Validated rows inside the window, in canonical order, and the number of
    zero-filled cells. Every panel unit except caller-excluded ones must cover
    every window period unless `zero_fill`."""
    excluded = set(config.excluded_units)
    named = {*excluded, *config.forced_treated_units, *config.forced_donor_units}
    unknown = sorted(named - set(frame["unit"]), key=str)
    if unknown:
        raise ValueError(f"units named in the config are not in the panel: {unknown}.")
    units = sorted(set(frame["unit"]) - excluded)
    rows = frame[frame["date"].isin(window)]
    is_excluded = rows["unit"].isin(excluded)
    design, dropped = rows[~is_excluded], rows[is_excluded]
    filled = 0
    if config.zero_fill:
        grid = pd.DataFrame(
            {
                "unit": pd.Series(
                    [unit for unit in units for _ in window], dtype=object
                ),
                "date": pd.Series(np.tile(window.to_numpy(), len(units))).astype(
                    rows["date"].dtype
                ),
            }
        )
        design = grid.merge(design, on=["unit", "date"], how="left")
        filled = int(design["y"].isna().sum())
        design[["y", "cost"]] = design[["y", "cost"]].fillna(0.0)
    counts = design.groupby("unit", sort=True).size().reindex(units, fill_value=0)
    incomplete = counts[counts < len(window)]
    if len(incomplete):
        raise ValueError(
            f"{len(incomplete)} units have missing unit-date cells in the design "
            f"window, e.g. {dict(incomplete.head(5))} of {len(window)} periods; "
            f"missing cells are rejected rather than filled."
        )
    if not np.isfinite(design["y"].to_numpy()).all():
        raise ValueError("outcomes in the design window must be finite.")
    if not np.isfinite(design["cost"].to_numpy()).all():
        raise ValueError("costs in the design window must be finite.")
    # An empty frame in pd.concat builds a unitless NaT, which numpy 2.5 deprecates.
    rows = pd.concat(
        [part for part in (design, dropped) if len(part)] or [design], ignore_index=True
    )
    rows = rows.sort_values(["unit", "date"], kind="mergesort").reset_index(drop=True)
    return rows, filled


def _panel_dates(config: DesignConfig, frame: pd.DataFrame) -> pd.DatetimeIndex:
    # Periods only an excluded unit has are not available to the design.
    kept = frame.loc[~frame["unit"].isin(config.excluded_units), "date"]
    dates = kept if len(kept) else frame["date"]
    return pd.DatetimeIndex(dates.unique()).sort_values()


def _absent_periods(config: DesignConfig, frame: pd.DataFrame) -> pd.DatetimeIndex:
    """Periods inside the panel's range that no non-excluded unit has."""
    dates = _panel_dates(config, frame)
    offset = _offset(config.frequency)
    return pd.date_range(dates[0], dates[-1], freq=offset).difference(dates)


def _skipped_period_warnings(
    config: DesignConfig, frame: pd.DataFrame
) -> tuple[str, ...]:
    """Warns about the periods inside the panel's range that no non-excluded
    unit has, which the design skips, and returns the message."""
    absent = _absent_periods(config, frame)
    if not len(absent):
        return ()
    offset = _offset(config.frequency)
    n = len(absent)
    message = (
        f"{n} {'period is' if n == 1 else 'periods are'} absent for every unit "
        f"and skipped, e.g. {[_iso(period, offset) for period in absent[:5]]}; "
        "a window that crosses one spans more calendar time than its period count."
    )
    warn_caller(message, SCMToolsWarning)
    return (message,)


def _periods_ending(
    config: DesignConfig, frame: pd.DataFrame, end: pd.Timestamp, count: int
) -> pd.DatetimeIndex:
    """The `count` periods of `frequency` ending on `end`, skipping absent ones;
    periods past either end of the panel are kept and count as missing."""
    absent = _absent_periods(config, frame)
    offset = _offset(config.frequency)
    span = pd.date_range(end=end, periods=count + len(absent), freq=offset)
    return span.difference(absent)[-count:]


def _requested_window(
    config: DesignConfig, frame: pd.DataFrame, end: pd.Timestamp
) -> pd.DatetimeIndex:
    return _periods_ending(
        config, frame, end, config.training_periods + config.test_periods
    )


def _historical_window(
    config: DesignConfig, window: pd.DatetimeIndex, available: int
) -> HistoricalWindow:
    p = config.training_periods
    offset = _offset(config.frequency)
    return HistoricalWindow(
        training_periods=p,
        test_periods=config.test_periods,
        available_periods=available,
        training_start=_iso(window[0], offset),
        training_end=_iso(window[p - 1], offset),
        evaluation_start=_iso(window[p], offset),
        evaluation_end=_iso(window[-1], offset),
    )


# --- assignment ---------------------------------------------------------------


@dataclass(frozen=True)
class _Costs:
    universe: pd.Series
    outcomes: pd.Series
    excluded: tuple[ExcludedUnit, ...]
    excluded_cost: float


def _training_costs(config: DesignConfig, train: pd.DataFrame) -> _Costs:
    """Training cost of the assignable units (the universe) and of the excluded
    ones; zero-cost units leave the universe under `require_positive_cost`."""
    excluded = set(config.excluded_units)
    totals = train.groupby("unit", sort=True)[["y", "cost"]].sum()
    cost = totals["cost"]
    cost = cost.reindex(sorted(set(cost.index) | excluded), fill_value=0.0)
    is_excluded = [unit in excluded for unit in cost.index]
    kept = cost[[not flag for flag in is_excluded]]
    negative = cost[cost < 0]
    if len(negative):
        raise ValueError(
            f"units with negative training cost {dict(negative.head(5))}: the "
            f"design needs a nonnegative cost measure; pass a nonnegative "
            f"`cost_var` for a signed outcome."
        )
    idle = config.require_positive_cost
    dropped = tuple(
        ExcludedUnit(
            cast(UnitId, unit), "caller_excluded" if flag else "zero_training_cost"
        )
        for (unit, total), flag in zip(cost.items(), is_excluded)
        if flag or (idle and total == 0)
    )
    return _Costs(
        universe=kept[kept > 0] if idle else kept,
        outcomes=totals["y"],
        excluded=dropped,
        excluded_cost=float(cost[is_excluded].sum()),
    )


def _cost_arm_candidates(
    config: DesignConfig, costs: _Costs, denominator: float
) -> tuple[list[UnitId], tuple[ExcludedUnit, ...]]:
    """`cost_arm` candidates in canonical order, excluding forced units."""
    forced = {*config.forced_treated_units, *config.forced_donor_units}
    candidates: list[UnitId] = []
    ineligible: list[ExcludedUnit] = []
    for key in costs.universe.index:
        unit = cast(UnitId, key)
        if unit in forced:
            continue
        reason = _guard(config, costs, unit, denominator)
        if reason:
            ineligible.append(ExcludedUnit(unit, reason))
        else:
            candidates.append(unit)
    return candidates, tuple(ineligible)


def _guard(
    config: DesignConfig, costs: _Costs, unit: UnitId, denominator: float
) -> str | None:
    """Why the inclusive training-outcome bounds or strict cost-share cap
    keep a unit out of `cost_arm`."""
    if config.min_unit_outcome is not None and (
        costs.outcomes[unit] < config.min_unit_outcome
    ):
        return "below_min_unit_outcome"
    if config.max_unit_outcome is not None and (
        costs.outcomes[unit] > config.max_unit_outcome
    ):
        return "above_max_unit_outcome"
    if (
        config.max_unit_share is not None
        and denominator > 0
        and costs.universe[unit] / denominator >= config.max_unit_share
    ):
        return "at_or_above_max_unit_share"
    return None


def _warn_overridden_guards(
    config: DesignConfig, costs: _Costs, denominator: float
) -> None:
    overridden = {
        unit: reason
        for unit in config._forced()[0]
        if (reason := _guard(config, costs, unit, denominator))
    }
    if overridden:
        warn_caller(
            f"forced units {overridden} join the {config.cost_arm} arm despite "
            "`max_unit_share` / `min_unit_outcome` / `max_unit_outcome`; these still apply to every "
            "unit the search selects.",
            SCMToolsWarning,
        )


def _unmet_constraint(
    config: DesignConfig,
    universe: pd.Series,
    candidates: Sequence[UnitId],
    target: float,
    denominator: float,
) -> str | None:
    """The first constraint no split can meet, if any."""
    if len(universe) < config.min_units:
        kind = "positive-cost units" if config.require_positive_cost else "units"
        return (
            f"at least {config.min_units} {kind} after exclusions "
            f"(found {len(universe)})"
        )
    if denominator == 0:
        return "the assignable units have no training cost"
    in_arm, other = config._forced()
    idle = [unit for unit in (*in_arm, *other) if unit not in universe.index]
    if idle:
        return f"forced units {idle} have no positive training cost"
    held = list(in_arm)
    if len(held) == len(universe):
        return f"the forced {config.cost_arm} units leave the other arm empty"
    reachable = float(universe.loc[[*held, *candidates]].sum())
    if reachable < target:
        return (
            f"eligible {config.cost_arm}-arm cost {reachable:.6g} is below the "
            f"target {target:.6g} ({config.cost_share:.4g} of {denominator:.6g})"
        )
    # Whole units: when every unit could join the cost arm, the best feasible
    # split keeps the smallest candidate in the other arm.
    if len(held) + len(candidates) == len(universe):
        spare = reachable - float(universe.loc[candidates].min())
        if spare < target:
            return (
                f"the target {target:.6g} exceeds the {spare:.6g} left after "
                "keeping the smallest unit in the other arm"
            )
    floor = config.min_cost_arm_units or 0
    eligible = len(held) + len(candidates)
    if floor > eligible:
        return (
            f"`min_cost_arm_units` ({floor}) exceeds the {eligible} eligible "
            f"{config.cost_arm}-arm units"
        )
    if floor >= len(universe):
        return (
            f"`min_cost_arm_units` ({floor}) leaves the other arm empty "
            f"({len(universe)} units)"
        )
    return None


def _select_treated(
    config: DesignConfig,
    train: pd.DataFrame,
    universe: pd.Series,
    candidates: Sequence[UnitId],
    target: float,
    fit_zero_cost_units: bool,
) -> list[UnitId] | None:
    """The treated arm in canonical order. Random sampling uses only costs;
    factor selection fits the assignment universe, plus zero-cost units if
    asked. Raises `LinAlgError` / `FloatingPointError` on a numerical failure."""
    if config.design_method == "random":
        return _random_treated(
            config,
            universe,
            candidates,
            target,
            np.random.default_rng(config.random_seed),
        )
    units = train["unit"]
    rows = (
        ~units.isin(config.excluded_units)
        if fit_zero_cost_units
        else units.isin(universe.index)
    )
    outcomes = train[rows].pivot(index="unit", columns="date", values="y").sort_index()
    fit = selectors.fit_factors(outcomes)
    forced = list(config._forced()[0])
    floor = config.min_cost_arm_units or 0
    if config.cost_arm == "treated":
        remaining = target - float(universe.loc[forced].sum())
        need = floor - len(forced)
        picked = (
            selectors.select_treated_cost_arm(
                fit, universe, candidates, remaining, need
            )
            if remaining > 0 or need > 0
            else []
        )
        chosen = None if picked is None else [*forced, *picked]
    else:
        chosen = selectors.select_donor_cost_arm(
            fit, universe, candidates, target, forced, floor
        )
    if chosen is None:
        return None
    chosen_set = set(chosen)
    return [cast(UnitId, unit) for unit in universe.index if unit in chosen_set]


def _random_treated(
    config: DesignConfig,
    universe: pd.Series,
    candidates: Sequence[UnitId],
    target: float,
    rng: np.random.Generator,
) -> list[UnitId] | None:
    forced = list(config._forced()[0])
    chosen = selectors.select_random_cost_arm(
        universe,
        candidates,
        target,
        rng,
        forced,
        min_count=config.min_cost_arm_units or 0,
        budget_aware=config.budget_aware,
    )
    if chosen is None:
        return None
    chosen_set = set(chosen)
    return [
        cast(UnitId, unit)
        for unit in universe.index
        if (unit in chosen_set) == (config.cost_arm == "treated")
    ]


def _assignment_fit_settings(
    config: DesignConfig,
    train: pd.DataFrame,
    window: pd.DatetimeIndex,
    treated: Sequence[UnitId],
    comparison: Sequence[UnitId],
    prune: bool,
) -> tuple[tuple[UnitId, ...], DesignSelection | None]:
    """Donors and estimator selection shared by point fitting and inference."""
    cutoff = window[config.training_periods]
    fit_rows = train[train["date"] < cutoff]
    donors = _fit_donors(fit_rows, treated, comparison, prune)
    selection = (
        _design_selection(config, config.selection, fit_rows, window, treated, donors)
        if config.selection
        else None
    )
    return donors, selection


def _assignment_validation(
    config: DesignConfig,
    train: pd.DataFrame,
    window: pd.DatetimeIndex,
    treated: Sequence[UnitId],
    comparison: Sequence[UnitId],
    prune: bool,
    *,
    prepared: tuple[tuple[UnitId, ...], DesignSelection | None] | None = None,
) -> Detectability:
    donors, selection = (
        _assignment_fit_settings(config, train, window, treated, comparison, prune)
        if prepared is None
        else prepared
    )
    detectability, _ = _detectability(
        config, train, window, treated, donors, selection, train
    )
    return detectability


def _assignment_point_fit(
    config: DesignConfig,
    train: pd.DataFrame,
    window: pd.DatetimeIndex,
    treated: Sequence[UnitId],
    comparison: Sequence[UnitId],
    prune: bool,
) -> tuple[dict[str, Any], tuple[tuple[UnitId, ...], DesignSelection | None] | None]:
    prepared = _assignment_fit_settings(
        config, train, window, treated, comparison, prune
    )
    donors, selection = prepared
    if selection is not None and selection.winner is None:
        return {
            "reason": f"design-stage selection chose no estimator: {selection.reason}"
        }, None
    estimator, aggregation = _resolve_estimator(
        config, len(treated), selection.winner if selection else None
    )
    fields: dict[str, Any] = {"estimator": estimator, "aggregation_method": aggregation}
    if not donors:
        fields.update(
            status="fit_failed", reason="donor pruning removed every comparison unit."
        )
        return fields, None
    try:
        study = _study(
            config, train, treated, donors, window[config.training_periods], aggregation
        )
        model = cast(
            SupportedModel,
            build_model(
                estimator,
                prediction_only=True,
                confidence_level=config.confidence_level,
                ci_tails=config.ci_tails,
            ),
        )
        model.fit(study=study)
        result = model.result()
    # ValueError also catches np.linalg.LinAlgError, its subclass.
    except (ArithmeticError, RuntimeError, ValueError) as exc:
        fields.update(status="fit_failed", reason=f"{type(exc).__name__}: {exc}")
        return fields, None
    att, relative = _finite_number(result.att), _finite_number(result.relative_att)
    estimate = att if config.effect_scale == "average" else relative
    fields.update(
        validation_att=att,
        validation_relative_att=relative,
        point_score=None if estimate is None else abs(estimate),
        reason="no finite validation estimate on the requested scale"
        if estimate is None
        else "not shortlisted by absolute validation estimate",
    )
    return fields, prepared


def _assignment_point_trial(
    config: DesignConfig,
    train: pd.DataFrame,
    window: pd.DatetimeIndex,
    universe: pd.Series,
    treated: Sequence[UnitId],
    prune: bool,
) -> tuple[dict[str, Any], tuple[tuple[UnitId, ...], DesignSelection | None] | None]:
    """Point-fit one draw without inference, retaining its validation settings."""
    trial: dict[str, Any] = {
        "treated_unit_ids": tuple(treated),
        "validation_att": None,
        "validation_relative_att": None,
        "point_score": None,
        "shortlisted": False,
        "score": None,
        "status": "not_evaluated",
        "reason": "no feasible random split",
        "estimator": None,
        "aggregation_method": None,
        "inference_method": None,
        "ci_method": None,
        "degrees_of_freedom": None,
    }
    treated_set = set(treated)
    comparison = [unit for unit in universe.index if unit not in treated_set]
    if not treated or not comparison:
        return trial, None
    try:
        fields, prepared = _assignment_point_fit(
            config, train, window, treated, comparison, prune
        )
        trial.update(fields)
        return trial, prepared
    # ValueError also catches np.linalg.LinAlgError, its subclass.
    except (ArithmeticError, RuntimeError, ValueError) as exc:
        trial.update(status="fit_failed", reason=f"{type(exc).__name__}: {exc}")
        return trial, None


def _validation_score(config: DesignConfig, validation: Detectability) -> float | None:
    if validation.status != "estimated" or validation.mde is None:
        return None
    score = (
        validation.mde.average_mde
        if config.effect_scale == "average"
        else validation.relative_mde
    )
    return score if score is not None and math.isfinite(score) and score >= 0 else None


def _validated_assignment(
    config: DesignConfig,
    train: pd.DataFrame,
    window: pd.DatetimeIndex,
    treated: Sequence[UnitId],
    comparison: Sequence[UnitId],
    prune: bool,
    *,
    prepared: tuple[tuple[UnitId, ...], DesignSelection | None] | None = None,
) -> Detectability:
    try:
        return _assignment_validation(
            config, train, window, treated, comparison, prune, prepared=prepared
        )
    # ValueError also catches np.linalg.LinAlgError, its subclass.
    except (ArithmeticError, RuntimeError, ValueError) as exc:
        return Detectability(status="fit_failed", reason=f"{type(exc).__name__}: {exc}")


def _best_of_n_treated(
    prepared: _PreparedDesign,
    prune: bool,
) -> tuple[list[UnitId] | None, tuple[Mapping[str, Any], ...]]:
    config = prepared.config
    methods = normalize_methods(("random",), config.budget_aware)
    validation = _candidate_validation_config(
        config, cast(int, config.validation_periods)
    )
    result = _candidate_search(
        prepared,
        methods,
        config.n_designs,
        config.n_designs,
        validation,
        prune=prune,
        shortlist=True,
    )
    best = result.best
    return (list(best.design.treated_unit_ids) if best else None), result.trials


def _assignment_hash(
    config: DesignConfig,
    window: HistoricalWindow,
    treated: Sequence[UnitId],
    donors: Sequence[UnitId],
) -> str:
    cost_var = None if config.cost_var == config.outcome_var else config.cost_var
    payload = {
        "cost_arm": config.cost_arm,
        "cost_var": cost_var,
        "frequency": _offset(config.frequency).freqstr,
        "forced": [
            _tagged(config.forced_treated_units),
            _tagged(config.forced_donor_units),
        ],
        "treated": _tagged(treated),
        "donors": _tagged(donors),
        "window": [window.training_start, window.evaluation_end],
        "periods": [config.training_periods, config.test_periods],
        "cost_share": config.cost_share,
        "excluded_units": _tagged(config.excluded_units),
        "max_unit_share": config.max_unit_share,
        "min_unit_outcome": config.min_unit_outcome,
        "min_units": config.min_units,
        "require_positive_cost": config.require_positive_cost,
        "zero_fill": config.zero_fill,
    }
    # Left out when unset, so hashes from before the floor existed still match.
    if config.min_cost_arm_units is not None:
        payload["min_cost_arm_units"] = config.min_cost_arm_units
    if config.max_unit_outcome is not None:
        payload["max_unit_outcome"] = config.max_unit_outcome
    encoded = json.dumps(payload, sort_keys=True, separators=(",", ":"))
    return hashlib.sha256(encoded.encode("utf-8")).hexdigest()


# --- detectability -------------------------------------------------------------


def _resolve_estimator(
    config: DesignConfig, n_treated: int, selected: str | None
) -> tuple[ModelName, str | None]:
    single, several = config.default_estimators
    default = single if n_treated == 1 else several
    estimator = cast(ModelName, selected or config.estimator or default)
    if config.aggregation_method is not None or n_treated == 1:
        return estimator, config.aggregation_method
    return estimator, aggregation_for(estimator)


def _pruned_comparison(
    train: pd.DataFrame, treated: Sequence[UnitId], comparison: Sequence[UnitId]
) -> tuple[UnitId, ...]:
    """Comparison units whose training mean is below 1/20 of the mean
    treated-unit mean, that are constant, or that are zero on more than half the
    training periods."""
    treated_mean = train[train["unit"].isin(treated)].groupby("unit")["y"].mean().mean()
    if not np.isfinite(treated_mean) or treated_mean <= 0:
        return ()
    stats = (
        train[train["unit"].isin(comparison)]
        .groupby("unit", sort=True)["y"]
        .agg(mean="mean", var="var", zero_frac=lambda s: float((s == 0).mean()))
    )
    drop = (
        (stats["mean"] < treated_mean * _PRUNE_MIN_MEAN_RATIO)
        | (stats["var"].fillna(0) == 0)
        | (stats["zero_frac"] > _PRUNE_MAX_ZERO_SHARE)
    )
    return tuple(cast(UnitId, unit) for unit in stats.index[drop])


def _relative_readout(
    config: DesignConfig, mde: MdeResult
) -> tuple[float | None, RelativeStatus, str | None]:
    """Apply the relative-scale guards to the relative scale only."""
    relative_mde, relative_att, relative_se = (
        mde.relative_mde,
        mde.relative_att,
        mde.relative_se,
    )
    if relative_mde is None or relative_se is None or relative_att is None:
        return None, "unavailable", mde.relative_unavailable_reason
    if not math.isfinite(relative_att):
        return None, "rejected", f"non-finite relative effect {relative_att:.4g}"
    floor, ceiling = config.min_relative_se, config.max_abs_relative_effect
    if floor is not None and relative_se < floor:
        reason = f"relative SE {relative_se:.4g} is below the floor {floor:.4g}"
        return None, "rejected", reason
    if ceiling is not None and abs(relative_att) >= ceiling:
        reason = (
            f"absolute relative effect {abs(relative_att):.4g} on the reserved "
            f"block is at or above the ceiling {ceiling:.4g}"
        )
        return None, "rejected", reason
    return relative_mde, "available", None


def _study(
    config: DesignConfig,
    rows: pd.DataFrame,
    treated: Sequence[UnitId],
    donors: Sequence[UnitId],
    treatment_ds: pd.Timestamp,
    aggregation: str | None,
) -> StudyConfig:
    """A historical pseudo-study over `rows`, treated from `treatment_ds`."""
    subset = rows[rows["unit"].isin([*treated, *donors])]
    panel = pd.DataFrame(
        {
            config.unit_id_var: subset["unit"].to_numpy(),
            config.date_var: subset["date"].to_numpy(),
            config.outcome_var: subset["y"].to_numpy(dtype=float),
            _TREATED: subset["unit"].isin(treated).astype(int).to_numpy(),
        }
    )
    with warnings.catch_warnings():
        # `_skipped_period_warnings` names the periods a gap skips.
        warnings.filterwarnings("ignore", ".*unevenly spaced", SCMToolsWarning)
        return StudyConfig(
            panel=panel,
            outcome_var=config.outcome_var,
            unit_id_var=config.unit_id_var,
            date_var=config.date_var,
            treatment_var=_TREATED,
            treatment_ds=treatment_ds,
            aggregation_method=aggregation,
        )


def _power_curve(
    config: DesignConfig, detectability: Detectability
) -> tuple[tuple[tuple[float, float], ...], str | None]:
    if config.effect_sizes is None:
        return (), None
    scale = cast(Literal["relative", "average"], config.effect_scale)
    try:
        return detectability.power(config.effect_sizes, scale), None
    except ValueError as exc:
        return (), str(exc)


def _fit_donors(
    train: pd.DataFrame,
    treated: Sequence[UnitId],
    comparison: Sequence[UnitId],
    prune: bool,
) -> tuple[UnitId, ...]:
    """Comparison units the fits use."""
    pruned = set(_pruned_comparison(train, treated, comparison)) if prune else set()
    return tuple(unit for unit in comparison if unit not in pruned)


def _design_selection(
    config: DesignConfig,
    objective: CVObjective,
    train: pd.DataFrame,
    window: pd.DatetimeIndex,
    treated: Sequence[UnitId],
    donors: Sequence[UnitId],
) -> DesignSelection:
    rows = train[train["unit"].isin([*treated, *donors])]
    anchor = window[config.training_periods - 1]
    try:
        study = _study(config, rows, treated, donors, anchor, None)
        return _estimator_selection.select_estimator(objective, study, len(treated))
    except Exception as exc:  # reported like a failed fold; the assignment stands
        return DesignSelection(
            objective=objective,
            status="unavailable",
            winner=None,
            candidates=(),
            scored_periods=0,
            score_windows=(),
            reason=f"{type(exc).__name__}: {exc}",
        )


def _fit_diagnostics(model: SupportedModel, donors: Sequence[UnitId]) -> dict[str, Any]:
    """Donor weights and training-period fit of a fitted MDE model."""
    result = model.result()
    weights = result.weights
    by_label = {str(unit): unit for unit in donors}
    unit_weights = sorted(
        (
            (by_label[label], float(weight))
            for axis, key, weight in weights.itertuples(index=False)
            if axis == "unit"
            and (label := str(key).removeprefix(DONOR_COL_PREFIX)) in by_label
        ),
        key=lambda pair: _id_order(pair[0]),
    )
    path = result.effect_path
    post = path["post"].astype(bool)
    pre = path[~post].dropna(subset=["observed", "predicted"])
    rmse = relative_rmse = None
    if len(pre):
        rmse = math.sqrt(float(((pre["observed"] - pre["predicted"]) ** 2).mean()))
        with warnings.catch_warnings():
            # A non-positive baseline is reported as None, not warned about.
            warnings.simplefilter("ignore", RuntimeWarning)
            baseline = float(relative_effect_denom(path[post]["predicted"].mean()))
        relative_rmse = rmse / baseline if math.isfinite(baseline) else None
    return {
        "pre_period_rmse": rmse,
        "pre_period_relative_rmse": relative_rmse,
        "unit_weights": tuple(unit_weights),
    }


def _detectability(  # noqa: C901
    config: DesignConfig,
    rows: pd.DataFrame,
    window: pd.DatetimeIndex,
    treated: Sequence[UnitId],
    donors: tuple[UnitId, ...],
    selection: DesignSelection | None,
    frame: pd.DataFrame,
    *,
    test_end_before: pd.Timestamp | None = None,
    quiet: bool = False,
) -> tuple[Detectability, tuple[str, ...]]:
    """Fit the proposed assignment and read off MDE and power, with the text
    of each warning it emitted (or, `quiet`, would have). A design-stage
    selection without a winner leaves the MDE unevaluated rather than falling
    back to the default estimator. `frame` holds the history the earlier MDE
    windows read. `test_end_before` excludes validation data from their test
    blocks."""
    if selection is not None and selection.winner is None:
        unevaluated = Detectability(
            status="not_evaluated",
            reason=f"design-stage selection chose no estimator: {selection.reason}",
            target_power=config.target_power,
            ci_tails=config.ci_tails,
        )
        return unevaluated, ()
    selected = selection.winner if selection else None
    estimator, aggregation = _resolve_estimator(config, len(treated), selected)
    base = Detectability(
        status="not_evaluated",
        target_power=config.target_power,
        ci_tails=config.ci_tails,
        estimator=estimator,
        aggregation_method=aggregation,
    )
    if config.inference == ():
        reason = "inference=[] was requested, so there is no SE for an MDE."
        return replace(base, status="inference_disabled", reason=reason), ()
    if not donors:
        reason = "donor pruning removed every comparison unit."
        return replace(base, status="fit_failed", reason=reason), ()
    study = _study(
        config, rows, treated, donors, window[config.training_periods], aggregation
    )
    n_series = len(treated) if study.state is AggregationState.NATIVE_MULTI else 1
    shape_default = cast(
        SupportedModel, build_model(estimator)
    ).default_inference_specs(n_series, len(donors))
    fitted: list[SupportedModel] = []

    def factory() -> SupportedModel:
        model = cast(
            SupportedModel,
            build_model(
                estimator,
                inference=config.inference,
                confidence_level=config.confidence_level,
                ci_tails=config.ci_tails,
                diagnostics=False,
            ),
        )
        fitted.append(model)
        return model

    analysis = analyze_power(study, model_factory=factory)
    base = replace(
        base,
        inference_default=tuple(inference_to_dict(spec) for spec in shape_default),
        inference_notices=fitted[-1].inference_notices,
    )
    if analysis.status != "fit_failed":
        base = replace(base, **_fit_diagnostics(fitted[-1], donors))
    mde = analysis.mde(power=config.target_power)
    if mde.status != "fitted":
        return replace(base, status=mde.status, reason=mde.error, mde=mde), ()
    treatment_ds = window[config.training_periods]

    def fit(window_rows: pd.DataFrame, start: pd.Timestamp) -> MdeResult:
        window_study = _study(config, window_rows, treated, donors, start, aggregation)
        power = analyze_power(window_study, model_factory=factory)
        return power.mde(power=config.target_power)

    units = [*treated, *donors]
    past, message = _past_window_mdes(
        config, frame, window[-1], units, mde, fit, test_end_before=test_end_before
    )
    messages: tuple[str, ...] = () if message is None else (message,)
    peak: tuple[tuple[str, float, float], ...] = ()
    readout = mde
    v = 0.0
    if past:
        # A placebo SE never reads the treated outcome, so an effect cannot grow it.
        placebo = (mde.inference_method or "").split("[")[0] == Placebo.name
        v = 0.0 if placebo else _se_growth(rows, treatment_ds, treated, n_series)
        if v > 0 and n_series < _MIN_TREATED_SERIES:
            messages += (
                f"only {n_series} treated units: with fewer than "
                f"{_MIN_TREATED_SERIES}, the multi-window MDE or its power curve "
                "may be optimistic.",
            )
    terms = _window_terms([mde, *past], v)
    if past:
        mde, peak = _multi_window_mde(config, [mde, *past], terms)
        # The relative guards still apply to the curve when there is no MDE.
        readout = replace(mde, relative_mde=0.0) if peak else mde
    for text in () if quiet else messages:
        warn_caller(text, SCMToolsWarning)
    relative_mde, relative_status, relative_reason = _relative_readout(config, readout)
    if peak:
        relative_mde = None
    detectability = replace(
        base,
        status="unreachable" if peak else "estimated",
        reason=_unreachable_reason(config, peak) if peak else None,
        mde_peak=peak,
        relative_mde=relative_mde,
        relative_status=relative_status,
        relative_reason=relative_reason,
        effect_scale=config.effect_scale,
        mde=mde,
        mde_windows_used=1 + len(past),
        mde_window_terms=terms,
    )
    detectability = replace(
        detectability,
        average_mde_interval=None if peak else detectability._mde_interval("average"),
        relative_mde_interval=(
            detectability._mde_interval("relative")
            if relative_status == "available" and not peak
            else None
        ),
    )
    curve, curve_reason = _power_curve(config, detectability)
    band = (
        detectability.power_interval([e for e, _ in curve], config.effect_scale)
        if curve and config.effect_scale is not None
        else ()
    )
    return (
        replace(
            detectability,
            power_curve=curve,
            power_curve_reason=curve_reason,
            power_curve_interval=band,
        ),
        messages,
    )


def _window_terms(
    windows: Sequence[MdeResult], v: float
) -> tuple[tuple[str, float, float, float, float], ...]:
    """`(scale, mean_se, rms, v, df)` per scale, read by the multi-window MDE,
    its power and the intervals; `rms` is NaN for one window, which uses the
    SE pivot alone."""
    engine_df = cast(int, windows[0].degrees_of_freedom)
    columns = {"average": ("average_se", "att")}
    if _has_relative_scale(windows[0]):
        columns["relative"] = ("relative_se", "relative_att")
    terms = []
    for scale, (se_name, att_name) in columns.items():
        ses = [cast(float, getattr(w, se_name)) for w in windows]
        atts = [cast(float, getattr(w, att_name)) for w in windows]
        rms = math.sqrt(fmean(a**2 for a in atts)) if len(windows) > 1 else math.nan
        terms.append((scale, fmean(ses), rms, v, _window_df(ses, engine_df)))
    return tuple(terms)


def _window_df(ses: Sequence[float], engine_df: float) -> float:
    """SE-pivot degrees of freedom by moments of the windows' SE^2,
    `2 x mean(SE^2)^2 / var(SE^2)`, in [1, engine df]; the engine df for one
    window or SEs that do not vary, whose dispersion says nothing."""
    squares = [se * se for se in ses]
    spread = variance(squares) if len(squares) > 1 else 0.0
    if spread == 0:
        return engine_df
    return max(1.0, min(2 * fmean(squares) ** 2 / spread, engine_df))


def _past_window_rows(
    frame: pd.DataFrame,
    units: Sequence[UnitId],
    span: pd.DatetimeIndex,
    zero_fill: bool,
) -> pd.DataFrame:
    """The rows of `units` over `span`, zero-filled when the design zero-fills."""
    rows = frame.loc[
        frame["unit"].isin(units) & frame["date"].isin(span), ["unit", "date", "y"]
    ]
    if not zero_fill:
        return rows
    grid = pd.MultiIndex.from_product(
        [sorted(units, key=_id_order), span], names=["unit", "date"]
    ).to_frame(index=False)
    return grid.merge(rows, on=["unit", "date"], how="left").fillna({"y": 0.0})


def _has_relative_scale(mde: MdeResult) -> bool:
    return mde.relative_se is not None and _finite_number(mde.relative_att) is not None


def _window_budget(
    config: DesignConfig,
    frame: pd.DataFrame,
    end: pd.Timestamp,
    units: Sequence[UnitId],
    test_end_before: pd.Timestamp | None,
) -> tuple[int, int, int, int, pd.DatetimeIndex]:
    """`(fits, skipped, needed, available, span)`: the MDE windows the history
    covers (at least 1, at most `config.mde_windows`), the test blocks skipped
    for overlapping validation, the periods all windows need, those the history
    holds, and their span."""
    training, test = config.training_periods, config.test_periods
    skipped = 0
    if test_end_before is not None:
        evaluation_start = _requested_window(config, frame, end)[training]
        between = pd.date_range(
            start=test_end_before, end=evaluation_start, freq=_offset(config.frequency)
        )
        gap = len(between.difference(_absent_periods(config, frame))) - 1
        skipped = max((gap + test - 1) // test, 0)
    needed = training + (config.mde_windows + skipped) * test
    span = _periods_ending(config, frame, end, needed)
    if config.zero_fill:
        complete = set(frame.loc[~frame["unit"].isin(config.excluded_units), "date"])
    else:
        counts = frame[frame["unit"].isin(units)].groupby("date")["unit"].nunique()
        complete = set(counts.index[counts == len(units)])
    available = next(
        (i for i, day in enumerate(span[::-1]) if day not in complete), needed
    )
    fits = max((available - training) // test - skipped, 1)
    return fits, skipped, needed, available, span


def _past_window_mdes(
    config: DesignConfig,
    frame: pd.DataFrame,
    end: pd.Timestamp,
    units: Sequence[UnitId],
    first: MdeResult,
    fit: Callable[[pd.DataFrame, pd.Timestamp], MdeResult],
    *,
    test_end_before: pd.Timestamp | None = None,
) -> tuple[list[MdeResult], str | None]:
    """The MDE fits of windows 2 to `config.mde_windows`, newest first, up to the
    first window the history does not cover or whose fit fails or is non-finite,
    with the warning text naming it. Past test blocks must end strictly before
    `test_end_before` when supplied; skipped blocks do not count as windows."""
    if config.mde_windows == 1:
        return [], None
    training, test = config.training_periods, config.test_periods
    requested = config.mde_windows
    fits, skipped, needed, available, span = _window_budget(
        config, frame, end, units, test_end_before
    )
    checked = ["att", "average_se"]
    if _has_relative_scale(first):
        checked += ["relative_att", "relative_se"]
    windows: list[MdeResult] = []
    for number in range(2, requested + 1):
        if number > fits:
            cause = (
                f"the history holds {fits} of the {requested} MDE windows ({needed} "
                f"periods needed, {available} available)"
            )
            break
        start = needed - training - (number + skipped) * test
        window = span[start : start + training + test]
        rows = _past_window_rows(frame, units, window, config.zero_fill)
        mde = fit(rows, window[training])
        if mde.status != "fitted":
            cause = f"MDE window {number} failed ({mde.status}: {mde.error})"
            break
        bad = [name for name in checked if _finite_number(getattr(mde, name)) is None]
        if bad:
            cause = f"MDE window {number} failed (non-finite {', '.join(bad)})"
            break
        windows.append(mde)
    else:
        return windows, None
    if windows:
        return windows, f"{cause}; the MDE uses {1 + len(windows)}."
    return windows, f"{cause}; the MDE falls back to the one-fit MDE."


def _se_growth(
    rows: pd.DataFrame,
    treatment_ds: pd.Timestamp,
    treated: Sequence[UnitId],
    n_series: int,
) -> float:
    """v = CV^2 / n: the squared population coefficient of variation of the
    treated units' mean training outcome over the treated series the estimator
    sees; 0 for one series or a mean training level that is not positive."""
    if n_series < 2:
        return 0.0
    training = rows[rows["unit"].isin(treated) & (rows["date"] < treatment_ds)]
    levels = training.groupby("unit")["y"].mean().to_numpy(dtype=float)
    mean = levels.mean()
    if not (mean > 0):
        return 0.0
    return float((levels.std(ddof=0) / mean) ** 2 / n_series)


def _mde_or_peak(
    mean_se: float, v: float, spread: float, critical: float, z_power: float
) -> tuple[float | None, tuple[float, float] | None]:
    """The smallest effect with power `Phi(z_power)`, or `(effect, power)` at
    the peak when power never gets there: when c^2 x v >= 1, power is below
    50% everywhere."""
    a = 1.0 - critical**2 * v
    if a > _UNREACHABLE_TOL:
        root = math.sqrt(v * (z_power * spread) ** 2 + a * mean_se**2)
        return (z_power * spread + critical * root) / a, None
    if a > -_UNREACHABLE_TOL:
        return None, (math.inf, 0.5)
    effect = mean_se / math.sqrt(v * (critical**2 * v - 1.0))
    return None, (effect, NormalDist().cdf(a * effect / spread))


def _multi_window_mde(
    config: DesignConfig,
    windows: Sequence[MdeResult],
    terms: Sequence[tuple[str, float, float, float, float]],
) -> tuple[MdeResult, tuple[tuple[str, float, float], ...]]:
    """Window 1's `MdeResult` with the multi-window MDE on both scales from
    `terms`, and the `(scale, effect, power)` peak per scale when the target is
    unreachable."""
    first = windows[0]
    critical = _critical_value(
        cast(float, first.alpha), first.degrees_of_freedom, config.ci_tails
    )
    z_power = NormalDist().inv_cdf(config.target_power)
    mdes, peaks = {}, []
    for scale, mean_se, rms, v, _ in terms:
        mde, peak = _mde_or_peak(mean_se, v, max(mean_se, rms), critical, z_power)
        mdes[scale] = mde
        if peak is not None:
            peaks.append((scale, *peak))
    reason = first.relative_unavailable_reason
    if "relative" not in mdes and reason is None:
        reason = "window 1 has no finite relative effect."
    combined = replace(
        first,
        average_mde=mdes["average"],
        relative_mde=mdes.get("relative"),
        relative_unavailable_reason=reason,
    )
    return combined, tuple(peaks)


def _unreachable_reason(
    config: DesignConfig, peak: Sequence[tuple[str, float, float]]
) -> str:
    _, effect, power = peak[0]
    where = "as the effect grows" if math.isinf(effect) else "and then falls"
    return (
        f"the SE grows with the effect fast enough that power peaks at "
        f"{power:.0%} {where}, below the {config.target_power:.0%} target."
    )


# --- front door ------------------------------------------------------------------


def _provenance(config: DesignConfig, assignment_hash: str | None) -> dict[str, Any]:
    return {
        "assignment_hash": assignment_hash,
        "design_method": config.design_method,
        "random_seed": config.random_seed,
        "budget_aware": config.budget_aware,
        "n_designs": config.n_designs,
        "n_shortlist": config.n_shortlist,
        "validation_periods": config.validation_periods,
        "cost_var": config.cost_var,
        "frequency": _offset(config.frequency).freqstr,
        "zero_fill": config.zero_fill,
        "max_unit_share": config.max_unit_share,
        "min_unit_outcome": config.min_unit_outcome,
        "max_unit_outcome": config.max_unit_outcome,
        "min_units": config.min_units,
        "require_positive_cost": config.require_positive_cost,
        "min_cost_arm_units": config.min_cost_arm_units,
        "min_relative_se": config.min_relative_se,
        "max_abs_relative_effect": config.max_abs_relative_effect,
        "mde_windows": config.mde_windows,
        "forced_treated_units": config.forced_treated_units,
        "forced_donor_units": config.forced_donor_units,
        "estimator_requested": config.estimator,
        "aggregation_requested": config.aggregation_method,
    }


def _specification(
    config: DesignConfig,
    estimator: str | None,
    aggregation: str | None,
    objective: CVObjective | None,
    inference_default: Sequence[Mapping[str, Any]] = (),
) -> dict[str, Any]:
    """Settings the declaration saves. Inference left to the default is saved
    as the default the MDE used, so analysis keeps it if a later release
    changes the default."""
    requested = config.inference
    if requested is not None:
        inference: list[dict[str, Any]] | None = [
            inference_to_dict(s) for s in requested
        ]
    else:
        inference = [dict(m) for m in inference_default] or None
    return {
        "schema_version": SPECIFICATION_SCHEMA_VERSION,
        "estimator": estimator,
        "estimator_default": config.estimator is None and objective is None,
        "aggregation_method": aggregation,
        "aggregation_default": config.aggregation_method is None,
        "confidence_level": config.confidence_level,
        "ci_tails": config.ci_tails,
        "inference": inference,
        "inference_default": requested is None,
        "selection": "design_stage" if objective else None,
        "selection_objective": objective,
    }


def _short_training_warnings(config: DesignConfig) -> tuple[str, ...]:
    """Warns when training is shorter than twice the test window, and returns
    the message."""
    test = config.test_periods
    if config.training_periods >= 2 * test:
        return ()
    message = (
        f"{config.training_periods} training periods are short for the "
        f"{test}-period test window; at least twice the test length "
        f"({2 * test} periods) is recommended."
    )
    warn_caller(message, SCMToolsWarning)
    return (message,)


@_boundary
def design_study(config: DesignConfig) -> DesignResult:
    """Proposes treated and donor units and evaluates the MDE.

    Args:
        config: The design request.

    Returns:
        The assignment. Insufficient history, infeasible constraints and
        selection failures are reported in `assignment_status`, not raised.
        Fit and inference failures land on `detectability` and keep the
        assignment.

    Raises:
        TypeError: The panel or a setting has the wrong type.
        ValueError: The panel or a setting is malformed.

    Examples:
        Put at least 20% of revenue in the treated arm of 20 markets with 44
        days of history; the realized share comes back alongside it:

        >>> import numpy as np
        >>> import pandas as pd
        >>> from geolift.scmtools import DesignConfig, design_study
        >>> rng = np.random.default_rng(0)
        >>> panel = pd.MultiIndex.from_product(
        ...     [[f"m{i:02d}" for i in range(20)], pd.date_range("2024-01-01", periods=44)],
        ...     names=["market", "ds"],
        ... ).to_frame(index=False)
        >>> panel["revenue"] = rng.lognormal(4, 0.5, 20).repeat(44) + rng.normal(0, 2, len(panel))
        >>> result = design_study(
        ...     DesignConfig(
        ...         panel=panel,
        ...         outcome_var="revenue",
        ...         unit_id_var="market",
        ...         date_var="ds",
        ...         frequency="D",
        ...         cost_arm="treated",
        ...         cost_share=0.20,
        ...         training_periods=30,
        ...         test_periods=14,
        ...         mde_windows=1,
        ...     )
        ... )
        >>> result.assignment_status
        'assigned'
        >>> len(result.treated_unit_ids) + len(result.donor_unit_ids)
        20
        >>> round(result.realized_cost_share, 2)
        0.26
    """
    if (rust := routed("design_study")) is not None:
        return rust(config)
    with single_threaded_blas():
        return _design_study(config)


def _design_window(
    config: DesignConfig,
) -> tuple[pd.DataFrame, pd.DatetimeIndex, int]:
    """The validated frame, the requested window, and how many of the
    window's periods the panel holds."""
    frame = _validated_frame(config)
    dates = _panel_dates(config, frame)
    end = dates[-1] if config.evaluation_end_ds is None else config.evaluation_end_ds
    if end in _absent_periods(config, frame):
        raise ValueError(
            f"`evaluation_end_ds` {end.isoformat()} is absent for every unit."
        )
    window = _requested_window(config, frame, end)
    return frame, window, len(window.intersection(dates))


@dataclass(frozen=True)
class _PreparedDesign:
    config: DesignConfig
    result: DesignResult
    window: pd.DatetimeIndex
    frame: pd.DataFrame = field(default_factory=pd.DataFrame)
    rows: pd.DataFrame = field(default_factory=pd.DataFrame)
    train: pd.DataFrame = field(default_factory=pd.DataFrame)
    universe: pd.Series = field(default_factory=lambda: pd.Series(dtype=float))
    candidates: tuple[UnitId, ...] = ()
    target: float = 0.0
    ready: bool = False


def _prepare_design(config: DesignConfig) -> _PreparedDesign:
    """Validate and freeze the window, costs and eligibility for assignment."""
    frame, window, available = _design_window(config)
    historical = _historical_window(config, window, available)
    result = DesignResult(
        assignment_status="insufficient_history",
        cost_arm=config.cost_arm,
        requested_cost_share=config.cost_share,
        window=historical,
        specification=_specification(
            config, config.estimator, config.aggregation_method, None
        ),
        provenance=_provenance(config, None),
        validity_warnings=(
            *_short_training_warnings(config),
            *_skipped_period_warnings(config, frame),
        ),
    )
    if available < len(window):
        return _PreparedDesign(
            config,
            replace(
                result,
                assignment_reason=(
                    f"the panel holds {available} of the {len(window)} required "
                    f"periods ({config.training_periods} training + "
                    f"{config.test_periods} test) ending {historical.evaluation_end}; "
                    f"no shorter window is substituted."
                ),
            ),
            window,
        )
    return _prepare_costs(_PreparedDesign(config, result, window, frame=frame), frame)


def _prepare_costs(prepared: _PreparedDesign, frame: pd.DataFrame) -> _PreparedDesign:
    config, result, window = prepared.config, prepared.result, prepared.window
    rows, filled = _window_rows(config, frame, window)
    train = rows[rows["date"] < window[config.training_periods]]
    costs = _training_costs(config, train)
    universe = costs.universe
    denominator = float(universe.sum())
    target = config.cost_share * denominator
    candidates, ineligible = _cost_arm_candidates(config, costs, denominator)
    result = replace(
        result,
        assignment_status="infeasible",
        excluded_units=costs.excluded,
        excluded_cost=costs.excluded_cost,
        zero_filled_cells=filled,
        total_cost=denominator,
        cost_arm_ineligible_units=ineligible,
    )
    unmet = _unmet_constraint(config, universe, candidates, target, denominator)
    prepared = replace(
        prepared,
        result=result,
        frame=frame,
        rows=rows,
        train=train,
        universe=universe,
        candidates=tuple(candidates),
        target=target,
        ready=unmet is None,
    )
    if unmet:
        return replace(
            prepared,
            result=replace(result, assignment_reason=unmet, unmet_constraints=(unmet,)),
        )
    _warn_overridden_guards(config, costs, denominator)
    return prepared


def _assigned_design(
    prepared: _PreparedDesign,
    treated: Sequence[UnitId] | None,
    *,
    config: DesignConfig | None = None,
    reason: str | None = None,
    trials: tuple[Mapping[str, Any], ...] = (),
) -> DesignResult:
    config = config or prepared.config
    result = replace(prepared.result, assignment_trials=trials)
    treated_set = set(treated or ())
    comparison = tuple(
        cast(UnitId, unit)
        for unit in prepared.universe.index
        if unit not in treated_set
    )
    if not treated or not comparison:
        return replace(
            result,
            assignment_status="search_failed",
            assignment_reason=reason
            or (
                "search exhausted: a split meeting the cost target with both "
                "arms nonempty exists, but the selector stopped without one"
            ),
            provenance=_provenance(config, None),
        )
    in_arm = treated if config.cost_arm == "treated" else comparison
    realized = float(prepared.universe.loc[list(in_arm)].sum())
    return replace(
        result,
        assignment_status="assigned",
        treated_unit_ids=tuple(treated),
        donor_unit_ids=comparison,
        realized_cost=realized,
        realized_cost_share=realized / float(prepared.universe.sum()),
        provenance=_provenance(
            config, _assignment_hash(config, result.window, treated, comparison)
        ),
    )


def _evaluate_design(
    prepared: _PreparedDesign,
    result: DesignResult,
    *,
    config: DesignConfig | None = None,
    prune: bool = False,
) -> DesignResult:
    if result.assignment_status != "assigned":
        return result
    config = config or prepared.config
    treated = result.treated_unit_ids
    donors = _fit_donors(prepared.train, treated, result.donor_unit_ids, prune)
    objective = config.selection
    selection = (
        _design_selection(
            config, objective, prepared.train, prepared.window, treated, donors
        )
        if objective
        else None
    )
    test_end_before = (
        prepared.window[config.training_periods - cast(int, config.validation_periods)]
        if config.design_method == "best_of_n"
        else None
    )
    detectability, window_warnings = _detectability(
        config,
        prepared.rows,
        prepared.window,
        treated,
        donors,
        selection,
        prepared.frame,
        test_end_before=test_end_before,
    )
    return replace(
        result,
        validity_warnings=result.validity_warnings + window_warnings,
        detectability=detectability,
        selection=selection,
        specification=_specification(
            config,
            detectability.estimator,
            detectability.aggregation_method,
            objective if selection and selection.winner else None,
            detectability.inference_default,
        ),
    )


def _design_study(
    config: DesignConfig,
    *,
    fit_zero_cost_units: bool = False,
    prune_comparison_units: bool = False,
) -> DesignResult:
    """`design_study` with two private switches for parity tests."""
    prepared = _prepare_design(config)
    result = _designed(prepared, fit_zero_cost_units, prune_comparison_units)
    return _with_test_lengths(prepared, result) if config.mde_test_periods else result


def _designed(
    prepared: _PreparedDesign, fit_zero_cost_units: bool, prune_comparison_units: bool
) -> DesignResult:
    """The assignment and its evaluation, before any other test lengths."""
    config = prepared.config
    if not prepared.ready:
        return prepared.result
    trials: tuple[Mapping[str, Any], ...] = ()
    try:
        if config.design_method == "best_of_n":
            treated, trials = _best_of_n_treated(prepared, prune_comparison_units)
        else:
            treated = _select_treated(
                config,
                prepared.train,
                prepared.universe,
                prepared.candidates,
                prepared.target,
                fit_zero_cost_units,
            )
    except (np.linalg.LinAlgError, FloatingPointError) as exc:
        return replace(
            prepared.result,
            assignment_status="search_failed",
            assignment_reason=f"{type(exc).__name__}: {exc}",
        )
    reason = (
        "best-of-n found no assignment with a usable validation MDE"
        if config.design_method == "best_of_n"
        else None
    )
    result = _assigned_design(prepared, treated, reason=reason, trials=trials)
    return _evaluate_design(prepared, result, prune=prune_comparison_units)


def _with_test_lengths(
    prepared: _PreparedDesign,
    result: DesignResult,
    *,
    config: DesignConfig | None = None,
) -> DesignResult:
    """`result` with `mde_by_test_periods`: its assignment refit at each
    `mde_test_periods` length, all with the most MDE windows every length can
    afford, and one warning for whatever the lengths warned about. `config`
    replaces `prepared.config`, as in `_evaluate_design`."""
    config = config or prepared.config
    lengths = cast(tuple[int, ...], config.mde_test_periods)
    rows: list[tuple[Any, ...]] = []
    messages: list[str] = []
    if result.assignment_status != "assigned":
        rows = [
            (
                length,
                None,
                None,
                None,
                None,
                result.assignment_status,
                result.assignment_reason,
            )
            for length in lengths
        ]
    else:
        rows, messages = _length_rows(prepared, config, result, lengths)
    if messages:
        text = "MDE by test length: " + "; ".join(messages)
        warn_caller(text, SCMToolsWarning)
        result = replace(result, validity_warnings=(*result.validity_warnings, text))
    columns = [
        "test_periods",
        "relative_mde",
        "relative_mde_lower",
        "relative_mde_upper",
        "mde_windows_used",
        "status",
        "reason",
    ]
    table = (
        pd.DataFrame(rows, columns=columns)
        .astype(
            {
                "relative_mde": float,
                "relative_mde_lower": float,
                "relative_mde_upper": float,
                "mde_windows_used": "Int64",
            }
        )
        .assign(
            target_power=config.target_power,
            ci_tails=config.ci_tails,
            confidence_level=config.confidence_level,
        )
    )
    return replace(result, mde_by_test_periods=table)


def _length_rows(
    prepared: _PreparedDesign,
    config: DesignConfig,
    result: DesignResult,
    lengths: Sequence[int],
) -> tuple[list[tuple[Any, ...]], list[str]]:
    """One table row per length, and the warning text to consolidate."""
    end = prepared.window[-1]
    treated, donors = result.treated_unit_ids, result.donor_unit_ids
    # Keep the original selection block fixed when the test length changes.
    test_end_before = (
        prepared.window[config.training_periods - cast(int, config.validation_periods)]
        if config.design_method == "best_of_n"
        else None
    )
    variants = {
        length: replace(config, test_periods=length, mde_test_periods=None)
        for length in lengths
    }
    common = min(
        _window_budget(
            variant, prepared.frame, end, [*treated, *donors], test_end_before
        )[0]
        for variant in variants.values()
    )
    messages: list[str] = []
    if common == 1 < config.mde_windows:
        messages.append(
            f"the longest length's history holds one MDE window, so every length "
            f"uses one instead of {config.mde_windows}"
        )
    rows = []
    for length, variant in variants.items():
        found = result.detectability
        used = found.mde_windows_used
        if length != config.test_periods or (used is not None and used > common):
            variant = replace(variant, mde_windows=common)
            window = _requested_window(variant, prepared.frame, end)
            window_rows, _ = _window_rows(variant, prepared.frame, window)
            found, notes = _detectability(
                variant,
                window_rows,
                window,
                treated,
                donors,
                result.selection,
                prepared.frame,
                test_end_before=test_end_before,
                quiet=True,
            )
            messages += [
                f"{length} periods: {note}"
                for note in notes
                if note not in result.validity_warnings
            ]
        rows.append(_length_row(length, found))
    return rows, messages


def _length_row(length: int, found: Detectability) -> tuple[Any, ...]:
    used = found.mde_windows_used
    if found.status != "estimated":
        return length, None, None, None, used, found.status, found.reason
    if found.relative_status != "available":
        reason = found.relative_reason
        return length, None, None, None, used, found.relative_status, reason
    lower, upper = cast(tuple[float, float], found.relative_mde_interval)
    return length, found.relative_mde, lower, upper, used, "estimated", None


def _method_config(config: DesignConfig, method: CandidateMethod) -> DesignConfig:
    return replace(
        config,
        design_method=method.name,
        budget_aware=method.budget_aware,
        validation_periods=None,
    )


def _candidate_validation_config(config: DesignConfig, periods: int) -> DesignConfig:
    return replace(
        config,
        design_method="random",
        validation_periods=None,
        training_periods=config.training_periods - periods,
        test_periods=periods,
        mde_windows=1,
        mde_test_periods=None,
    )


def _sample_assignment(
    prepared: _PreparedDesign,
    method: CandidateMethod,
    rng: np.random.Generator,
) -> DesignResult:
    config = _method_config(prepared.config, method)
    try:
        treated = (
            _random_treated(
                config, prepared.universe, prepared.candidates, prepared.target, rng
            )
            if method.name == "random"
            else _select_treated(
                config,
                prepared.train,
                prepared.universe,
                prepared.candidates,
                prepared.target,
                False,
            )
        )
        return _assigned_design(prepared, treated, config=config)
    except (np.linalg.LinAlgError, FloatingPointError) as exc:
        return _assigned_design(
            prepared, None, config=config, reason=f"{type(exc).__name__}: {exc}"
        )


def _candidate_trial(
    design: DesignResult,
    source: CandidateSource,
    candidate: DesignCandidate | None,
    draw: int,
    duplicate: bool,
) -> dict[str, Any]:
    validation = candidate.validation if candidate else None
    score = candidate.score if candidate else None
    mde = validation.mde if validation else None
    return {
        "draw": draw,
        "method": source.method.name,
        "budget_aware": source.method.budget_aware,
        "seed": source.seed,
        "method_draw": source.draw,
        "candidate_id": candidate.candidate_id if candidate else None,
        "duplicate_of": candidate.candidate_id if duplicate and candidate else None,
        "treated_unit_ids": design.treated_unit_ids,
        "score": score,
        "status": validation.status if validation else design.assignment_status,
        "reason": (
            None
            if score is not None
            else validation.reason or validation.relative_reason
        )
        if validation
        else design.assignment_reason,
        "estimator": validation.estimator if validation else None,
        "aggregation_method": validation.aggregation_method if validation else None,
        "inference_method": mde.inference_method if mde else None,
        "ci_method": mde.ci_method if mde else None,
        "degrees_of_freedom": mde.degrees_of_freedom if mde else None,
    }


def _collect_candidate(
    prepared: _PreparedDesign,
    validation_config: DesignConfig,
    design: DesignResult,
    source: CandidateSource,
    candidates: list[DesignCandidate],
    by_id: dict[str, int],
    prune: bool,
    *,
    validate: bool = True,
) -> tuple[DesignCandidate | None, bool]:
    if design.assignment_status != "assigned":
        return None, False
    key = cast(str, design.provenance["assignment_hash"])
    if key in by_id:
        i = by_id[key]
        candidate = replace(candidates[i], sources=(*candidates[i].sources, source))
        candidates[i] = candidate
        return candidate, True
    validation = (
        _validated_assignment(
            validation_config,
            prepared.train,
            prepared.window[: prepared.config.training_periods],
            design.treated_unit_ids,
            design.donor_unit_ids,
            prune,
        )
        if validate
        else Detectability(status="not_evaluated")
    )
    candidate = DesignCandidate(
        key,
        design,
        validation,
        _validation_score(validation_config, validation),
        (source,),
    )
    by_id[key] = len(candidates)
    candidates.append(candidate)
    return candidate, False


def _candidate_search(
    prepared: _PreparedDesign,
    methods: tuple[CandidateMethod, ...],
    n_candidates: int,
    max_draws: int,
    validation: DesignConfig,
    *,
    prune: bool = False,
    shortlist: bool = False,
) -> DesignCandidatesResult:
    status = prepared.result.assignment_status
    base = DesignCandidatesResult(
        status="complete" if status == "assigned" else status,
        termination=prepared.result.assignment_status,
        methods=methods,
        requested_candidates=n_candidates,
        validation_periods=validation.test_periods,
        reason=prepared.result.assignment_reason,
        _prepared=prepared,
    )
    if not prepared.ready:
        return base
    cutoff = prepared.window[validation.training_periods]
    sampling = replace(prepared, train=prepared.train[prepared.train["date"] < cutoff])
    active = list(range(len(methods)))
    streams = [np.random.default_rng(prepared.config.random_seed) for _ in methods]
    method_draws = [0 for _ in methods]
    candidates: list[DesignCandidate] = []
    by_id: dict[str, int] = {}
    trials: list[dict[str, Any]] = []
    duplicates = 0
    while active and len(trials) < max_draws and len(candidates) < n_candidates:
        i = active.pop(0)
        method = methods[i]
        source = CandidateSource(
            method,
            prepared.config.random_seed if method.stochastic else None,
            method_draws[i],
        )
        design = _sample_assignment(sampling, method, streams[i])
        candidate, duplicate = _collect_candidate(
            prepared,
            validation,
            design,
            source,
            candidates,
            by_id,
            prune,
            validate=not shortlist,
        )
        trials.append(
            _candidate_trial(design, source, candidate, len(trials), duplicate)
        )
        duplicates += int(duplicate)
        method_draws[i] += 1
        if method.stochastic:
            active.append(i)
    if shortlist:
        _shortlist_candidates(prepared, validation, candidates, trials, by_id, prune)
    return _finish_candidate_search(base, candidates, trials, duplicates, bool(active))


def _validation_trial_fields(
    validation: Detectability, score: float | None
) -> dict[str, Any]:
    mde = validation.mde
    return {
        "score": score,
        "status": validation.status,
        "reason": None
        if score is not None
        else validation.reason or validation.relative_reason,
        "estimator": validation.estimator,
        "aggregation_method": validation.aggregation_method,
        "inference_method": mde.inference_method if mde else None,
        "ci_method": mde.ci_method if mde else None,
        "degrees_of_freedom": mde.degrees_of_freedom if mde else None,
    }


def _shortlist_candidates(
    prepared: _PreparedDesign,
    config: DesignConfig,
    candidates: list[DesignCandidate],
    trials: list[dict[str, Any]],
    by_id: dict[str, int],
    prune: bool,
) -> None:
    window = prepared.window[: prepared.config.training_periods]
    points: list[dict[str, Any]] = []
    settings: list[tuple[tuple[UnitId, ...], DesignSelection | None] | None] = []
    for candidate in candidates:
        point, setting = _assignment_point_trial(
            config,
            prepared.train,
            window,
            prepared.universe,
            candidate.design.treated_unit_ids,
            prune,
        )
        points.append(point)
        settings.append(setting)
    ranked = sorted(
        (i for i, point in enumerate(points) if point["point_score"] is not None),
        key=lambda i: points[i]["point_score"],
    )
    # Unique candidates remain in first-draw order for both tie breakers.
    for i in sorted(ranked[: config.n_shortlist]):
        candidate = candidates[i]
        validation = _validated_assignment(
            config,
            prepared.train,
            window,
            candidate.design.treated_unit_ids,
            candidate.design.donor_unit_ids,
            prune,
            prepared=settings[i],
        )
        score = _validation_score(config, validation)
        candidates[i] = replace(candidate, validation=validation, score=score)
        points[i].update(_validation_trial_fields(validation, score), shortlisted=True)
    for trial in trials:
        key = trial["candidate_id"]
        if key is not None:
            trial.update(points[by_id[key]])
        else:
            trial.update(
                validation_att=None,
                validation_relative_att=None,
                point_score=None,
                shortlisted=False,
            )


def _finish_candidate_search(
    base: DesignCandidatesResult,
    candidates: Sequence[DesignCandidate],
    trials: Sequence[Mapping[str, Any]],
    duplicates: int,
    active: bool,
) -> DesignCandidatesResult:
    n_candidates = base.requested_candidates
    reached = len(candidates) == n_candidates
    termination = (
        "target_reached" if reached else "max_draws" if active else "methods_exhausted"
    )
    reason = (
        None
        if reached
        else f"generated {len(candidates)} of {n_candidates} unique candidates after {len(trials)} draws ({termination})"
    )
    return replace(
        base,
        status="complete" if reached else "partial" if candidates else "search_failed",
        termination=termination,
        reason=reason,
        candidates=tuple(candidates),
        draws=len(trials),
        duplicates=duplicates,
        trials=tuple(trials),
    )
