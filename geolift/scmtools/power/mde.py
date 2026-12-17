# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""The power model behind SCMTools' Wald interval, and its inversion to an MDE.

`_power_from_se` scores power and `mde_from_se` inverts it, so a power curve
and an MDE read off the same fit agree.

The model treats the fitted standard error as fixed at its realized value and
the estimator as `N(tau, SE^2)`. Power counts only rejections in the effect's
direction, the interval excluding zero on the effect's side; a two-sided test's
far tail, a rejection with the wrong sign, is not power. This is R's
`power.t.test` default (`strict = FALSE`). With `d = tau/se`:

    two    pi(d) = Phi(|d| - c),  c = t_{1-alpha/2,nu}
    lower  pi(d) = Phi(d - c),    c = t_{1-alpha,nu}
    upper  pi(d) = Phi(-c - d),   c = t_{1-alpha,nu}

and the MDE is the smallest magnitude in the configured direction with
`pi >= power`, the closed form `max(0, c + z_power) * se`.

At zero two-sided power is `Phi(-c)`: `alpha / 2` with
`degrees_of_freedom=None` and below it under a finite-df `t` cutoff. The model
adds no distribution for the SE (no noncentral `t`, since `nu` counts units
rather than residual degrees of freedom) and inherits whatever calibration the
SE has.

Depends only on the standard library and `scipy`, so `mde_from_se` is usable by
anyone holding an SE and a matching critical threshold.
"""

from __future__ import annotations

import math
from typing import Literal

import scipy.stats as stats

from ..exceptions import _boundary

try:
    # The optional engine switch (standard library only), absent from the external
    # package.
    # pyrefly: ignore[missing-import]
    from ..internal.engine import routed as _routed  # @manual
except ModuleNotFoundError as error:
    _internal = f"{__name__.rsplit('.', 2)[0]}.internal"
    if error.name not in (_internal, f"{_internal}.engine"):
        raise

    def _routed(name: str) -> None:
        return None


# Duplicates `utils.constants.CITails` (as `_validate_ci_tails` duplicates
# `validate_ci_tails`) so this module needs no first-party import.
_CiTails = Literal["two", "lower", "upper"]


def _validate_alpha(alpha: float) -> None:
    if not (math.isfinite(alpha) and 0.0 < alpha < 1.0):
        raise ValueError(f"alpha must be finite and in (0, 1); got {alpha!r}.")


def _validate_power(power: float) -> None:
    if not (math.isfinite(power) and 0.0 < power < 1.0):
        raise ValueError(f"power must be finite and in (0, 1); got {power!r}.")


def _validate_se(se: float) -> None:
    """`se > 0` and finite -- not `>= 0`, and not merely `> 0`.

    A zero SE returns a zero MDE, which reads as "resolves any effect" when it
    actually means the inference collapsed (a degenerate jackknife is the known
    real case); `+inf` is not a usable scale either."""
    if not (math.isfinite(se) and se > 0.0):
        raise ValueError(f"se must be finite and strictly positive; got {se!r}.")


def _validate_degrees_of_freedom(degrees_of_freedom: int | None) -> None:
    """`None` selects the normal size term. Any supplied value below 1 raises --
    `nu = 0` is a mistake, not a request for the normal."""
    if degrees_of_freedom is not None and degrees_of_freedom < 1:
        raise ValueError(
            f"degrees_of_freedom must be >= 1, or None for the normal size "
            f"term; got {degrees_of_freedom!r}."
        )


def _validate_ci_tails(ci_tails: str) -> None:
    """Rejects an unknown `ci_tails`. The `Literal` does not stop a dynamic
    caller, and an unknown value would take the one-sided cutoff in
    `_critical_value` but the two-sided expression in `_power_at`."""
    if ci_tails not in ("two", "lower", "upper"):
        raise ValueError(
            f"ci_tails must be one of ['two', 'lower', 'upper']; got {ci_tails!r}."
        )


def _critical_value(
    alpha: float, degrees_of_freedom: int | None, ci_tails: _CiTails = "two"
) -> float:
    """The Wald cutoff the configured rule uses: `t_{1-alpha/2,nu}` two-sided,
    `t_{1-alpha,nu}` one-sided, or the `z` equivalent when
    `degrees_of_freedom is None`.

    Guarded, because a formally valid but tiny `alpha` overflows: the tail
    rounds to exactly `1.0` in float64 once `alpha` is small enough, and
    `ppf(1.0)` is `inf`."""
    tail = 1.0 - alpha / 2.0 if ci_tails == "two" else 1.0 - alpha
    if degrees_of_freedom is None:
        critical = float(stats.norm.ppf(tail))
    else:
        critical = float(stats.t.ppf(tail, degrees_of_freedom))
    if not math.isfinite(critical):
        raise ValueError(
            f"the critical value for alpha={alpha!r}, ci_tails={ci_tails!r}, "
            f"degrees_of_freedom={degrees_of_freedom!r} is not finite: alpha is "
            f"too small to distinguish the tail from 1.0 in float64."
        )
    return critical


def _power_at(standardized: float, critical: float, ci_tails: _CiTails) -> float:
    """The power model itself, on an already-standardized effect and an
    already-resolved cutoff.

    Power counts only rejections in the effect's direction (see the module
    docstring):

        two    Phi(|d| - c)
        lower  Phi(d - c)     tests H1: effect > 0
        upper  Phi(-c - d)    tests H1: effect < 0"""
    if ci_tails == "lower":
        return float(stats.norm.cdf(standardized - critical))
    if ci_tails == "upper":
        return float(stats.norm.cdf(-critical - standardized))
    return float(stats.norm.cdf(abs(standardized) - critical))


def _power_from_se(
    effect: float,
    se: float,
    *,
    alpha: float,
    degrees_of_freedom: int | None = None,
    ci_tails: _CiTails = "two",
) -> float:
    """Power at `effect` for the configured rule, with `d = effect / se`. See
    `_power_at` for the three forms.

    The single source of truth for this package -- `mde_from_se` inverts exactly
    this function and `PowerAnalysis.power` evaluates it.

    `effect` is SIGNED and interpreted literally. Two-sided power is symmetric
    in `|effect|`; the directional forms are not, and an effect in the untested
    direction scores below the power at zero. The tested direction comes from
    `ci_tails` alone and is never inferred from the sign of `effect`.

    At `effect = 0` this returns `Phi(-c)`, the floor no MDE can go below:
    `alpha / 2` two-sided and `alpha` one-sided under the normal cutoff."""
    if not math.isfinite(effect):
        raise ValueError(f"effect must be finite; got {effect!r}.")
    _validate_se(se)
    _validate_alpha(alpha)
    _validate_degrees_of_freedom(degrees_of_freedom)
    _validate_ci_tails(ci_tails)
    return _power_at(
        effect / se, _critical_value(alpha, degrees_of_freedom, ci_tails), ci_tails
    )


@_boundary
def mde_from_se(
    se: float,
    *,
    alpha: float,
    power: float,
    degrees_of_freedom: int | None = None,
    ci_tails: _CiTails = "two",
) -> float:
    """Returns the smallest detectable effect MAGNITUDE in the configured direction.

    Always non-negative: `ci_tails` carries the direction, so an `"upper"` MDE
    is the magnitude of the smallest detectable negative effect. It inverts
    `_power_from_se` exactly: `max(0, c + z_power) * se`, which is `0.0` when
    `power` is at or below the power at zero, `Phi(-c)`.

    Args:
        se: Standard error, finite and strictly positive.
        alpha: Significance level, in (0, 1).
        power: Target power, in (0, 1).
        degrees_of_freedom: Degrees of freedom of the `t` cutoff, at least 1;
            None selects the normal cutoff.
        ci_tails: "two", or the finite bound of a one-sided interval ("lower"
            tests a positive effect).

    Returns:
        The MDE at `power`, in the units of `se`.

    Raises:
        ValueError: `se <= 0` or non-finite, `alpha` or `power` outside
            `(0, 1)`, `degrees_of_freedom` below 1, an unknown `ci_tails`, an
            `alpha` so small the critical value overflows, or an `se` so large
            the MDE overflows float64.

    References:
        Bloom, H. S. (1995). Minimum Detectable Effects: A Simple Way to
        Report the Statistical Power of Experimental Designs. Evaluation
        Review, 19(5), 547-556.

    Examples:
        About 2.8 standard errors at 5% two-sided and 80% power, a little more
        under a `t` cutoff:

        >>> from geolift.scmtools import mde_from_se
        >>> round(mde_from_se(1.0, alpha=0.05, power=0.80), 3)
        2.802
        >>> round(mde_from_se(1.0, alpha=0.05, power=0.80, degrees_of_freedom=20), 3)
        2.928
        >>> round(mde_from_se(1.0, alpha=0.05, power=0.80, ci_tails="lower"), 3)
        2.486
    """
    if (rust := _routed("mde_from_se")) is not None:
        return rust(
            se,
            alpha=alpha,
            power=power,
            degrees_of_freedom=degrees_of_freedom,
            ci_tails=ci_tails,
        )
    _validate_se(se)
    _validate_alpha(alpha)
    _validate_power(power)
    _validate_degrees_of_freedom(degrees_of_freedom)
    _validate_ci_tails(ci_tails)
    critical = _critical_value(alpha, degrees_of_freedom, ci_tails)
    mde = max(0.0, critical + float(stats.norm.ppf(power))) * se
    if not math.isfinite(mde):
        raise ValueError(
            f"the MDE for se={se!r} overflows float64; the standard error is too "
            f"large to report an effect against."
        )
    return mde


__all__ = ["mde_from_se"]
