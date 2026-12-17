# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Test-inversion primitives for confidence interval construction.

Stateless helpers for inverting a test (typically a permutation test) to
recover the smallest hypothesized effect for which the test fails to reject.
`PlaceboInference` and `PermutationInference` use the closed-form rank helpers.

The classic recipe:

1. Pick a candidate effect `tau0` and shift the treated outcome by `tau0`.
2. Refit the estimator on the shifted panel.
3. Compute the p-value from the shifted fit's reference distribution.
4. The CI is the set of `tau0` for which `p_value(tau0) >= alpha`. Locate
   its boundary via root search on `fn(tau0) = p_value(tau0) - alpha`.
   Rejection is STRICT (`p < alpha`) throughout SCMTools, so the acceptance
   region is closed and an exactly-attainable `p == alpha` accepts."""

from __future__ import annotations

import logging
import math
from typing import Callable, Literal, Optional

import numpy as np
import pandas as pd
from scipy.optimize import brentq

logger: logging.Logger = logging.getLogger(__name__)

# Floating-point guard for the closed-form rank-inversion threshold: keeps an
# exact-integer ``alpha * (n + 1) - 1`` from being bumped to the next integer
# by representation error before ``math.ceil``.
_RANK_EPS: float = 1e-9


def _rank_test_cannot_reject(n: int, alpha: float) -> bool:
    """Whether ``1 / (n + 1) >= alpha``: with ``n`` donor statistics even the
    most extreme rank cannot reject. Compared as ``alpha * (n + 1) <= 1`` within
    ``_RANK_EPS``, so ``alpha = 1 - 0.95`` (0.050000000000000044 in float64)
    leaves 19 donors unbounded, as the rule says."""
    return alpha * (n + 1) <= 1.0 + _RANK_EPS


def _validate_positive_float(value: object, name: str) -> None:
    """Raise ``TypeError`` if ``value`` is not a float, ``ValueError`` if
    ``value <= 0.0``."""
    if not isinstance(value, float):
        raise TypeError(f"`{name}` must be a float")
    if value <= 0.0:
        raise ValueError(f"`{name}` must be greater than 0.0")


def validate_params(
    alpha: float,
    max_iter: int,
    tol: float,
    step_sz: Optional[float],
    step_sz_div: float,
    step_sz_std_mult: float = 2.5,
) -> None:
    """Validate common parameters for CI construction.

    Raises:
        TypeError: If any parameter has an incorrect type.
        ValueError: If any parameter is out of valid range.
    """
    if not isinstance(alpha, float):
        raise TypeError("`alpha` must be a float")
    if not 0.0 < alpha < 1.0:
        raise ValueError("`alpha` must be in the open interval (0, 1)")
    if not isinstance(max_iter, int):
        raise TypeError("`max_iter` must be an integer")
    if max_iter < 1:
        raise ValueError("`max_iter` must be at least 1")
    _validate_positive_float(tol, "tol")
    if step_sz is not None:
        _validate_positive_float(step_sz, "step_sz")
        if step_sz <= tol:
            raise ValueError("`step_sz` must be greater than `tol`")
    _validate_positive_float(step_sz_div, "step_sz_div")
    _validate_positive_float(step_sz_std_mult, "step_sz_std_mult")


def root_search(
    fn: Callable[[float], float],
    x0: float,
    direction: Literal[1, -1],
    tol: float,
    step_sz: float,
    max_iter: int,
    grow: float = 2.0,
    max_bisect_iter: int = 100,
) -> float:
    """Bracket-then-bisect root search for a CI bound.

    ``x0`` must lie inside the acceptance region (``fn(x0) > 0``). The
    search first *brackets* the boundary by stepping outward in
    ``direction`` with a geometrically growing step (``grow`` per step)
    until ``fn`` flips sign, then *bisects* the bracket to ``tol``. The
    returned value is the last point still inside the acceptance region
    (``fn > 0``): the conservative inside edge of the interval.

    This is robust to step-function ``fn`` (e.g. rank-based p-values that
    are piecewise constant with plateaus between donor magnitudes): once
    bracketed, bisection always converges to the plateau boundary rather
    than stalling at an interior point. ``find_ci_bound`` relies on the
    ``RuntimeError`` below to trigger its grid-search fallback when the
    boundary cannot be bracketed within ``max_iter``.

    **Cost model.** Each ``fn`` call is a full panel refit. Bracketing costs up
    to ``max_iter + 1`` calls and bisection up to ``max_bisect_iter`` more;
    that ceiling also stops a ``tol`` below the float spacing at the bracket
    magnitude from looping forever. The default (100) is far above what a
    converging bisection needs, so it does not alter converged results.

    Raises:
        RuntimeError: If ``x0`` already rejects (``fn(x0) <= 0``), or the
            boundary cannot be bracketed within ``max_iter`` steps.
    """
    if fn(x0) <= 0.0:
        raise RuntimeError("Failed to find root: starting point already rejects.")
    lo, step = x0, step_sz
    hi = x0 + direction * step
    for _ in range(max_iter):
        if fn(hi) <= 0.0:
            break
        lo, step = hi, step * grow
        hi = x0 + direction * step
    else:
        raise RuntimeError(
            f"Failed to find root of function within {max_iter} iterations."
        )
    for _ in range(max_bisect_iter):
        if abs(hi - lo) <= tol:
            break
        mid = 0.5 * (lo + hi)
        if fn(mid) > 0.0:
            lo = mid
        else:
            hi = mid
    return lo


def grid_search(
    fn: Callable[[float], float],
    x0: float,
    step_sz: float,
    direction: Literal[1, -1],
    n_std: float = 6.0,
    n_points: int = 100,
) -> float:
    """Fallback when ``root_search`` raises: evaluate ``fn`` on a grid
    spanning ``n_std * step_sz`` from ``x0`` in ``direction``, locate
    the first sign change, refine via ``scipy.optimize.brentq``. If no
    sign change exists, return the grid point with smallest ``|fn|``."""
    search_range = n_std * step_sz

    if direction > 0:
        grid_values = np.linspace(x0, x0 + search_range, n_points)
    else:
        grid_values = np.linspace(x0 - search_range, x0, n_points)

    fn_values = np.array([fn(val) for val in grid_values])

    sign_changes = np.where(np.diff(np.sign(fn_values)))[0]
    if len(sign_changes) > 0:
        ix = sign_changes[0] if direction > 0 else sign_changes[-1]
        x_left, x_right = grid_values[ix], grid_values[ix + 1]
        try:
            return float(brentq(fn, x_left, x_right))
        except ValueError:
            pass

    return float(grid_values[np.argmin(np.abs(fn_values))])


def find_ci_bound(
    p_value_fn: Callable[[float], float],
    alpha: float,
    x0: float,
    direction: Literal[1, -1],
    tol: float,
    step_sz: float,
    max_iter: int,
    fallback_std: Optional[float] = None,
    verbose: bool = True,
) -> float:
    """Locate a single CI bound by inverting ``p_value_fn(tau0)``.

    Runs ``root_search`` on ``fn(tau0) = p_value_fn(tau0) - alpha``. On
    failure, falls back to ``grid_search`` if ``fallback_std``
    is supplied; otherwise re-raises.

    **Monotonicity precondition.** ``root_search`` assumes ``p_value_fn`` is
    approximately monotonic in ``direction``: it brackets the first sign flip
    of ``fn`` outward from ``x0`` and bisects. Smooth p-value functions satisfy
    this, and step-function p-values such as the rank-based
    `(#donors with |effect| >= |shifted|) / (n_donors + 1)` bisect cleanly to
    the plateau boundary. Callers whose ``p_value_fn`` is genuinely
    non-monotonic (multiple sign flips) may bracket the nearest boundary only;
    supply ``fallback_std`` so a failed bracket degrades to a full grid sweep."""

    def fn(x: float) -> float:
        return p_value_fn(x) - alpha

    try:
        return root_search(
            fn=fn,
            x0=x0,
            direction=direction,
            tol=tol,
            step_sz=step_sz,
            max_iter=max_iter,
        )
    except RuntimeError:
        if fallback_std is not None:
            if verbose:
                logger.warning(
                    "Failed to find root of function, falling back to grid search."
                )
            return grid_search(
                fn=fn,
                x0=x0,
                step_sz=fallback_std,
                direction=direction,
            )
        raise


def compute_step_size_from_gaps(
    gaps_post: pd.Series,
    tol: float,
    step_sz_div: float = 20.0,
    step_sz_std_mult: float = 2.5,
    single_period_factor: Optional[float] = None,
) -> float:
    """Derive a default step size from the spread of post-period gaps.

    With ``len(gaps_post) > 1``, scales by ``std(gaps_post)``. With a
    single post period, uses ``single_period_factor`` if given, else
    ``|gap| / 2``. Floors the result at ``1.1 * tol``.

    Raises ``ValueError`` if ``step_sz_div <= 0``. This helper is exported and
    may be called directly (bypassing ``validate_params``), so it guards its own
    divisor rather than relying on the caller to have validated it."""
    if step_sz_div <= 0.0:
        raise ValueError("`step_sz_div` must be greater than 0.0")
    if len(gaps_post) > 1:
        factor = float(np.std(gaps_post))
    elif single_period_factor is not None:
        factor = single_period_factor
    else:
        factor = float(abs(gaps_post.item())) / 2.0

    step_sz = step_sz_std_mult * factor / step_sz_div
    if step_sz <= tol:
        step_sz = 1.1 * tol

    return step_sz


def rank_inversion_radius(
    magnitudes: np.ndarray,
    alpha: float,
) -> float:
    """Closed-form CI radius for a two-sided ABSOLUTE-rank test, inverted
    exactly, conditional on the supplied fixed donor-statistic vector.

    For a candidate ``tau0`` the shifted treated effect is exactly
    ``att - tau0`` (for SC: a treated-post-only shift leaves the
    pre-period-fit weights unchanged). The two-sided p-value is the closed form

        ``p(tau0) = (#{|donor_effect| >= |att - tau0|} + 1) / (n + 1)``

    a non-increasing step function of ``|att - tau0|`` over the fixed donor
    magnitudes. The acceptance region ``{tau0 : p(tau0) >= alpha}`` is the
    symmetric interval ``[att - r, att + r]``; this returns the radius ``r``.

    ``r`` is the ``k``-th largest donor magnitude, where ``k`` is the smallest
    count with ``(k + 1) / (n + 1) >= alpha``. When even the most extreme rank
    cannot reach ``alpha`` (``1 / (n + 1) >= alpha``: too few donors to reject
    at this level, the classic Abadie placebo limitation; e.g. fewer than 20
    donors at ``alpha = 0.05``), no finite bound exists and ``+inf`` is
    returned.

    Args:
        magnitudes: 1-D array of donor ``|effect|`` values (length ``n >= 1``).
        alpha: Significance level in the open interval (0, 1).

    Returns:
        The CI radius ``r`` (``+inf`` when the test cannot reject at ``alpha``).

    Raises:
        ValueError: If ``alpha`` is out of range or ``magnitudes`` is empty.
    """
    if not 0.0 < alpha < 1.0:
        raise ValueError("`alpha` must be in the open interval (0, 1)")
    mags = np.asarray(magnitudes, dtype=float)
    if mags.size == 0:
        raise ValueError("`magnitudes` must be non-empty")
    n = mags.size
    # Minimum achievable p-value (treated strictly most extreme) is 1/(n+1).
    # If that already clears alpha, the rank test can never reject: unbounded.
    if _rank_test_cannot_reject(n, alpha):
        return float("inf")
    # Smallest integer count k with (k + 1) / (n + 1) >= alpha, i.e.
    # k >= alpha * (n + 1) - 1. The epsilon keeps an exact-integer threshold
    # from rounding up. k lands in [1, n] for alpha in (1/(n+1), 1).
    k = max(1, math.ceil(alpha * (n + 1) - 1.0 - _RANK_EPS))
    sorted_desc = np.sort(mags)[::-1]
    return float(sorted_desc[k - 1])


def rank_bound(
    donor_stats: np.ndarray,
    att: float,
    alpha: float,
    tails: Literal["lower", "upper"],
) -> tuple[float, float]:
    """``(lower, upper)`` from a DIRECTIONAL fixed-pool rank-test inversion.

    The one-sided counterpart of ``rank_inversion_radius``, on the same
    convention: for ``"lower"`` (testing ``H1: effect > 0``) the p-value is
    ``p(tau0) = (#{donor >= att - tau0} + 1) / (n + 1)``, acceptance is
    ``{tau0 : p(tau0) >= alpha}``, and rejection is unattainable when
    ``1 / (n + 1) >= alpha``. ``"upper"`` mirrors it on ``<=``.

    Returns bounds rather than a cutoff because the unbounded sentinel is
    direction-dependent: ``"lower"`` needs ``att - cutoff`` to be ``-inf`` and
    ``"upper"`` needs it to be ``+inf``.

    Exact duality by construction: the returned interval excludes zero exactly
    when the directional rank p-value at ``tau0 = 0`` satisfies ``p < alpha``.

    Args:
        donor_stats: 1-D array of SIGNED donor effects (length ``n >= 1``). The
            treated unit must NOT be among them; its rank contribution is the
            ``+ 1`` in the numerator and denominator.
        att: The observed treated effect.
        alpha: Significance level in the open interval (0, 1).
        tails: ``"lower"`` or ``"upper"``, naming the FINITE bound.

    Returns:
        ``(lower, upper)``, with the untested side ``-inf`` / ``+inf``, and
        ``(-inf, +inf)`` when the test cannot reject at ``alpha``.

    Raises:
        ValueError: If ``alpha`` is out of range, ``donor_stats`` is empty, or
            ``tails`` is not ``"lower"`` / ``"upper"``.
    """
    if not 0.0 < alpha < 1.0:
        raise ValueError("`alpha` must be in the open interval (0, 1)")
    if tails not in ("lower", "upper"):
        raise ValueError(f"`tails` must be 'lower' or 'upper'; got {tails!r}")
    donors = np.asarray(donor_stats, dtype=float)
    if donors.size == 0:
        raise ValueError("`donor_stats` must be non-empty")
    n = donors.size
    if _rank_test_cannot_reject(n, alpha):
        return (float("-inf"), float("inf"))
    # Same k as the two-sided helper, including the epsilon that keeps an
    # exact-integer `alpha * (n + 1) - 1` from rounding up.
    k = max(1, math.ceil(alpha * (n + 1) - 1.0 - _RANK_EPS))
    ordered = np.sort(donors)
    if tails == "lower":
        return (att - float(ordered[-k]), float("inf"))
    return (float("-inf"), att - float(ordered[k - 1]))


# Below this many donor statistics an empirical tail rests on one or two
# observations. Advisory only; it does NOT decide a bound (see
# `rank_quantile_notes`).
_RANK_QUANTILE_MIN_STABLE: int = 40


def rank_quantile_notes(
    n_donor_stats: int,
    alpha: float,
    confidence_level: float,
) -> Optional[str]:
    """Advisory note for a fixed-pool rank quantile interval, or ``None``.

    TWO conditions on two DIFFERENT counts, deliberately not merged:

    * **Feasibility** turns on ``n + 1``, the rank DENOMINATOR: the treated
      assignment supplies the add-one contribution. When
      ``1 / (n + 1) >= alpha`` no ``tau0`` is rejected and the tested side is
      unbounded. That is a property of the test and it decides the bound.
    * **Stability** turns on ``n`` alone, the observations the order statistic
      actually rests on. It decides nothing; it is a calibration caveat.

    Collapsing them would lose the second: at 25 donors and ``alpha = 0.05``
    rejection is attainable while the tail is still sparse.
    """
    notes: list[str] = []
    min_attainable_p = 1.0 / (n_donor_stats + 1)
    if _rank_test_cannot_reject(n_donor_stats, alpha):
        notes.append(
            f"{n_donor_stats} donor statistics put the smallest attainable rank "
            f"p-value at {min_attainable_p:.4g} >= alpha={alpha:.4g}, so this "
            f"test cannot reject at any tau0; the tested side is unbounded. Use "
            f"a larger donor pool or replicate count, or method='clt'."
        )
    if confidence_level >= 0.95 and n_donor_stats < _RANK_QUANTILE_MIN_STABLE:
        notes.append(
            f"Only {n_donor_stats} donor statistics (< {_RANK_QUANTILE_MIN_STABLE}); the "
            f"empirical {confidence_level * 100:.4g}% quantile tail rests on "
            f"one or two of them and is unstable."
        )
    return " ".join(notes) if notes else None


__all__ = [
    "validate_params",
    "root_search",
    "grid_search",
    "find_ci_bound",
    "compute_step_size_from_gaps",
    "rank_inversion_radius",
    "rank_bound",
    "rank_quantile_notes",
]
