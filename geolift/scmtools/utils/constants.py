# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""
Global string constants for SCMTools: DataFrame column names, index values
and result-dict keys, plus the checks for arguments many entry points share.
"""

import numbers
from typing import Any, Literal

import numpy as np

# ---------------------------------------------------------------------------
# Numerical safety
# ---------------------------------------------------------------------------
EPSILON = 1e-8

# ---------------------------------------------------------------------------
# DataFrame index values (effect rows)
# ---------------------------------------------------------------------------
AVERAGE_EFFECT = "Average Effect"
RELATIVE_EFFECT = "Relative Effect"

# ---------------------------------------------------------------------------
# DataFrame column names – estimated effects tables
# ---------------------------------------------------------------------------
COL_ESTIMATE = "Estimate"
COL_SE = "SE"
COL_P_VALUE = "p-value"
COL_EFFECT = "Effect"

# ---------------------------------------------------------------------------
# Collation column names
# ---------------------------------------------------------------------------
COL_NO_TREATED = "No of Treated Units"
COL_NO_DONORS = "No of Donors"
COL_TREATED_UNITS = "Treated Units"
COL_TREATED_UNIT = "Treated Unit"

# ---------------------------------------------------------------------------
# Result-dict keys (shared across model classes)
# ---------------------------------------------------------------------------
KEY_ESTIMATED_EFFECTS = "estimated_effects"
KEY_OBSERVED = "observed"
KEY_PREDICTED = "predicted_counterfactual"
KEY_PSEUDO_TREATMENT_DS = "pseudo_treatment_ds"
KEY_UNIT_WEIGHTS = "unit_weights"
KEY_TIME_WEIGHTS = "time_weights"
KEY_SUMMARY = "summary"
KEY_CIS_MAIN = "CIs_for_main_effects"
KEY_QUANTILE_CIS = "Quantile_CIs_for_main_effects"
KEY_FISHERS_P = "fishers_exact_p_value"
KEY_MSPE_RATIOS = "mspe_ratios"
KEY_EFFECTS_DIFF = "estimated_effects_diff"
KEY_UNIT_REG_PARAM = "unit_regularization_parameter"
KEY_BOOTSTRAP_SEED = "bootstrap_seed"
KEY_TIME_REG_PARAM = "time_regularization_parameter"
KEY_PERM_STATS = "permutation_distribution"
KEY_P_VALUE = "p_value"
KEY_SE_SCALAR = "se_scalar"
KEY_TEST_INVERSION_CIS = "test_inversion_CIs"

# ---------------------------------------------------------------------------
# Normalization parameter row indices
# ---------------------------------------------------------------------------
NORM_MEAN = "mean"
NORM_STD = "std"

# ---------------------------------------------------------------------------
# Regression / panel column names
# ---------------------------------------------------------------------------
COL_TREATED = "treated"
COL_POST_TREATMENT = "post_treatment"
COL_POST_TREAT = "post_treat"
COL_POINT_EST = "point_est"
COL_SE_RAW = "se"
COL_LOWER = "lower"
COL_UPPER = "upper"

# ---------------------------------------------------------------------------
# Staggered DiD column names
# ---------------------------------------------------------------------------
COL_RELATIVE_DATE = "relative_date"
COL_RELATIVE_EFFECT = "relative_effect"
COL_NOBS = "nobs"
COL_VARIABLE = "variable"

# ---------------------------------------------------------------------------
# Mean2Model internal column names
# ---------------------------------------------------------------------------
COL_PRE_OUTCOME = "pre_outcome"
COL_POST_OUTCOME = "post_outcome"
COL_PRE_VAR_C = "pre_var_c"
COL_I_PRE_VAR_C = "i_pre_var_c"

# ---------------------------------------------------------------------------
# Weight display column names
# ---------------------------------------------------------------------------
INTERCEPT = "Intercept"
COL_UNIT = "unit"
COL_WEIGHT = "weight"

# ---------------------------------------------------------------------------
# MSPE result column names
# ---------------------------------------------------------------------------
POST_PERIOD_MSPE = "post_period_mspe"
PRE_PERIOD_MSPE = "pre_period_mspe"
MSPE_RATIO = "mspe_ratio"

# ---------------------------------------------------------------------------
# Inference-distribution summary column names
#
# These are column headers for the per-inference-method summary DataFrame
# (`KEY_SUMMARY`) and describe properties of the inference distribution
# (the spread of placebo / permutation / bootstrap / jackknife estimates).
# Generic names because all four inference modes produce the same statistics.
# ---------------------------------------------------------------------------
COL_MEAN = "Mean"
COL_MEDIAN = "Median"

# ---------------------------------------------------------------------------
# Plot helper column names
# ---------------------------------------------------------------------------
COL_LABEL = "label"
COL_LINE_TYPE = "line_type"

# ---------------------------------------------------------------------------
# Treated / donor column prefixes in wide-format panels
# ---------------------------------------------------------------------------
TREATED_COL = "y"
DONOR_COL_PREFIX = "x_"


# ---------------------------------------------------------------------------
# Interval sidedness
# ---------------------------------------------------------------------------
CITails = Literal["two", "lower", "upper"]
VALID_CI_TAILS: tuple[CITails, ...] = ("two", "lower", "upper")


def validate_ci_tails(ci_tails: str) -> CITails:
    """Gate `ci_tails` at a runtime boundary and narrow it for the type checker."""
    if ci_tails not in VALID_CI_TAILS:
        raise ValueError(
            f"`ci_tails` must be one of {list(VALID_CI_TAILS)}; got {ci_tails!r}."
        )
    return ci_tails


# ---------------------------------------------------------------------------
# Argument checks: `TypeError` for the wrong type, `ValueError` for a bad value.
# Numpy scalars pass; a bool never passes as a number.
# ---------------------------------------------------------------------------
def _got(value: object) -> str:
    return f"got {type(value).__name__} {value!r}"


def validate_confidence_level(confidence_level: object) -> float:
    """Gate a confidence level: a real number strictly between 0 and 1.

    Raises:
        TypeError: It is not a real number, or is a bool.
        ValueError: It is not strictly between 0 and 1.
    """
    if isinstance(confidence_level, (bool, np.bool_)) or not isinstance(
        confidence_level, numbers.Real
    ):
        raise TypeError(
            "`confidence_level` must be a number strictly between 0 and 1; "
            f"{_got(confidence_level)}."
        )
    level = float(confidence_level)
    if not 0.0 < level < 1.0:
        raise ValueError(
            "`confidence_level` must be strictly between 0 and 1; got "
            f"{confidence_level!r}."
        )
    return level


def validate_int(name: str, value: object, *, minimum: int | None = None) -> int:
    """Gate an integer argument, at least `minimum` when given.

    Raises:
        TypeError: It is not an integer, or is a bool.
        ValueError: It is below `minimum`.
    """
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, numbers.Integral):
        raise TypeError(f"`{name}` must be an int; {_got(value)}.")
    if minimum is not None and value < minimum:
        raise ValueError(f"`{name}` must be at least {minimum}; got {value!r}.")
    return int(value)


def validate_bool(name: str, value: object) -> bool:
    """Gate a flag: a bool or numpy bool, returned as a bool.

    Raises:
        TypeError: It is not a bool.
    """
    if not isinstance(value, (bool, np.bool_)):
        raise TypeError(f"`{name}` must be a bool; {_got(value)}.")
    return bool(value)


# ---------------------------------------------------------------------------
# CI column-label formatter
# ---------------------------------------------------------------------------
def ci_col(confidence_level: float, bound: str, tails: CITails = "two") -> str:
    """Return the display label for a CI bound at a given confidence level.

    Used as a pandas column name on the inference-result frames
    (``KEY_CIS_MAIN`` / ``KEY_QUANTILE_CIS`` / ``KEY_SUMMARY``) and as a
    print label in the summary tables, e.g. ``0.95`` gives ``"95% CI (Lower)"``.

    ``tails`` marks a one-sided interval in the label so a persisted frame is
    self-describing.

    A one-sided label names which side is BOUNDED, not which side this column
    holds: ``ci_tails="upper"`` gives an interval bounded above, whose
    ``(Lower)`` column is ``-inf``. So both one-sided columns read
    ``"90% one-sided CI bounded above (…)"`` and the direction is legible from
    the header alone rather than only from which cell is infinite.

    Callers find bound columns by substring match on ``"(Lower)"`` /
    ``"(Upper)"``, so the side word is ``"above"`` / ``"below"``, which cannot
    collide with them even case-insensitively.

    Parameters:
        confidence_level: e.g. 0.95.
        bound: ``"Lower"`` or ``"Upper"``.
        tails: ``"two"``, ``"lower"`` or ``"upper"``.
    """
    if tails == "two":
        return f"{confidence_level:.0%} CI ({bound})"
    side = "above" if tails == "upper" else "below"
    return f"{confidence_level:.0%} one-sided CI bounded {side} ({bound})"


def usable_degrees_of_freedom(recorded: Any) -> int | None:
    """The engine-recorded `df` as an `int`, or `None` when it cannot be one.

    Engines write unit counts -- `n_treated + n_donors - 1`, `n_donors - 1`,
    `n_units - 1` -- so a non-integral or sub-1 value means the bounds dict is
    not carrying what a `t` cutoff needs. A bare `int()` would truncate `9.5` to
    `9` and quietly shift the MDE instead."""
    try:
        as_float = float(recorded)
    except (TypeError, ValueError):
        return None
    if not as_float.is_integer() or as_float < 1.0:
        return None
    return int(as_float)
