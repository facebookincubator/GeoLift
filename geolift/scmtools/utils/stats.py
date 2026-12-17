# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Critical values, Wald limits, p-values and the relative-effect denominator."""

from __future__ import annotations

import warnings
from typing import Optional, Union

import numpy as np
import pandas as pd
from scipy.stats import norm, t

from .constants import CITails, validate_ci_tails


_RELATIVE_EFFECT_UNDEFINED_MSG: str = (
    "relative effect undefined for non-positive counterfactual baseline; returning NaN"
)


def relative_effect_denom(
    x: Union[float, int, np.ndarray, pd.Series, pd.api.extensions.ExtensionArray],
) -> Union[float, np.ndarray, pd.Series]:
    """Return ``x`` where positive, ``NaN`` (with RuntimeWarning) where ``<= 0``.

    The denominator of every estimator's relative effect: a percent change is
    undefined when the counterfactual baseline is non-positive. Arrays,
    including pandas extension arrays, come back as float ndarrays.
    """
    if isinstance(x, pd.Series):
        if bool((x <= 0).any()):
            warnings.warn(_RELATIVE_EFFECT_UNDEFINED_MSG, RuntimeWarning, stacklevel=2)
        return x.where(x > 0, other=np.nan)
    if isinstance(x, (np.ndarray, pd.api.extensions.ExtensionArray)):
        arr = np.asarray(x, dtype=float)
        if bool((arr <= 0).any()):
            warnings.warn(_RELATIVE_EFFECT_UNDEFINED_MSG, RuntimeWarning, stacklevel=2)
        return np.where(arr > 0, arr, np.nan)
    if x <= 0:
        warnings.warn(_RELATIVE_EFFECT_UNDEFINED_MSG, RuntimeWarning, stacklevel=2)
        return float("nan")
    return x


def p_value_test_type(ci_tails: CITails) -> str:
    """The `get_p_value` test type dual to a `ci_tails` interval.

    The mapping inverts the way most readers expect, so it lives in one place.
    An UPPER-bounded interval `(-inf, att + t*se]` excludes zero only when
    `att + t*se < 0`, i.e. when the t-statistic sits in the LOWER tail, so it
    tests `H1: effect < 0` and pairs with ``"one-sided less"``. `"lower"`
    mirrors it."""
    return {
        "two": "two-sided",
        "upper": "one-sided less",
        "lower": "one-sided greater",
    }[ci_tails]


def ci_critical_value(
    confidence_level: float,
    ci_tails: CITails = "two",
    degrees_of_freedom: Optional[int] = None,
) -> float:
    """Wald critical value at `confidence_level` for a `ci_tails` interval.

    Student-t at `degrees_of_freedom`, or normal when it is `None`. Raises
    `ValueError` on an unrecognized `ci_tails`, which would otherwise take the
    one-sided tail here while `wald_limits` returned two-sided bounds, and on a
    non-finite critical value."""
    ci_tails = validate_ci_tails(ci_tails)
    tail = (1 + confidence_level) / 2 if ci_tails == "two" else float(confidence_level)
    critical = (
        float(norm.ppf(tail))
        if degrees_of_freedom is None
        else float(t.ppf(tail, degrees_of_freedom))
    )
    if not np.isfinite(critical):
        raise ValueError(
            f"the critical value for confidence_level={confidence_level!r}, "
            f"ci_tails={ci_tails!r}, degrees_of_freedom={degrees_of_freedom!r} is "
            f"not finite."
        )
    return critical


def wald_limits(
    point: float,
    se: float,
    confidence_level: float,
    ci_tails: CITails = "two",
    degrees_of_freedom: Optional[int] = None,
) -> tuple[float, float]:
    """`(lower, upper)` Wald limits, with the untested side left open.

    A one-sided interval is unbounded on the side it does not test, and that
    bound is `-inf` / `+inf` rather than `NaN` on purpose: infinity is the
    correct limit, and it keeps "the interval excludes zero" evaluating
    correctly downstream, which `NaN` would not.

    `ci_tails` is validated by the `ci_critical_value` call below, which must
    stay AHEAD of the branches: they treat any unrecognized value as two-sided,
    so reordering would resurrect the hybrid rule that validation exists to
    prevent."""
    critical = ci_critical_value(confidence_level, ci_tails, degrees_of_freedom)
    margin = critical * se
    if ci_tails == "lower":
        return point - margin, float("inf")
    if ci_tails == "upper":
        return float("-inf"), point + margin
    return point - margin, point + margin


def get_p_value(
    t_stat: float, degrees_of_freedom: int = 10_000, test_type: str = "two-sided"
) -> float:
    valid_tests = ["two-sided", "one-sided greater", "one-sided less"]
    if test_type not in valid_tests:
        raise ValueError(
            f"test_type '{test_type}' is not a valid test type. Must be one of [{', '.join(valid_tests)}]"
        )

    if test_type == "two-sided":
        pvalue = 2 * (1 - t.cdf(abs(t_stat), degrees_of_freedom))
    elif test_type == "one-sided greater":
        pvalue = 1 - t.cdf(t_stat, degrees_of_freedom)
    elif test_type == "one-sided less":
        pvalue = t.cdf(t_stat, degrees_of_freedom)
    else:
        pvalue = np.nan

    return pvalue
