# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Conformal inference: CWZ test-inversion CIs via parallel grid inversion.

Implements the conformal inference method of Chernozhukov, Wuthrich & Zhu
(2021), "An Exact and Robust Conformal Inference Method for Counterfactual and
Synthetic Control".

Entry point: ``compute_bounds(estimator) -> {value, lower_ci, upper_ci, ...}``,
matching the other four engines. ``method="conformal"`` (there is a single
construction).

**Construction (ATT, constant-effect inversion).** For a candidate average
effect ``tau0``: impose the null by subtracting ``tau0`` from the treated
post-period outcomes, refit the estimator under the null, form the DID-adjusted
residual series, and compare a post-block statistic to its moving-block
time-permutation reference distribution. The CI is the set of ``tau0`` with
conformal p-value ``>= alpha``.

**Grid inversion.** The acceptance region is read off a fixed grid of ``tau0``
centered at ``att``. Estimators whose refit-under-the-null residual is affine
in ``tau0`` evaluate the grid analytically; others refit once per grid point
in a worker pool, serially on the ``trust-constr`` path (its workers cannot
spawn children under spawn-mode multiprocessing). The reported bounds are the
contiguous accepted run around ``att``; a side that runs to the grid edge is
``None`` (boundary not localized).

**Native N_treated >= 1, one code path.** Conformal permutes over TIME, not
units; the unit dimension collapses by COMPRESSION. The ATT-consistent score is
absolute-of-signed-mean, ``S_t = |(1/N) sum_i e_it|``: signed cross-unit
average first, then absolute value. Because the synthetic counterfactual is
shared across treated units, that signed average is exactly the aggregate DID
gap the estimators already expose (``KEY_OBSERVED - KEY_PREDICTED``;
``SDIDModel`` mean-aggregates the treated into a single ``KEY_OBSERVED``). So no
per-unit ``N x T`` residual matrix is materialized, and the same code runs for
``N_treated == 1`` and ``> 1`` (at ``N == 1``, ``|mean| == |e_t|``). The
mean-of-absolute score is deliberately NOT used: it tests a sharp "did anyone
move?" null rather than ATT = tau0.

The moving-block p-value lies in ``[1/T, 1]`` (``T`` = total periods), so a
BOUNDED CI at level ``alpha`` requires ``T > 1/alpha`` (e.g. ``T > 20`` at
95%); shorter panels cannot reject and yield ``None`` bounds (the conformal
analogue of Abadie's few-donors limitation).

Routing is by the ``supports_conformal`` capability flag (NOT ``isinstance``).
SCModel opts in and SDIDModel does not; the refit-under-the-null runs through
the estimator's ``_impose_null`` / ``_refit_main`` hooks."""

from __future__ import annotations

from functools import partial
from typing import Any, Tuple, TYPE_CHECKING

import numpy as np

from ..utils.constants import (
    AVERAGE_EFFECT,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    TREATED_COL,
)
from ..utils.parallel import create_pool
from . import BaseInference
from ._dispatch import max_workers
from ._test_inversion import _RANK_EPS, _rank_test_cannot_reject

if TYPE_CHECKING:
    from ..methods.base import SCMBase


# Grid spans ``att +/- _GRID_SPAN_STD * scale`` where ``scale`` is the SD of the
# main-fit residual series: generous enough to contain a typical CI; bound
# precision is ``span / grid_resolution`` (mirrors permutation's grid).
_GRID_SPAN_STD = 4.0


# ----------------------------------------------------------------------
# Module-level helpers: defined at module scope so they are picklable for the
# per-grid-point worker pool (mirrors permutation.py's dynamic-inversion workers).
# ----------------------------------------------------------------------


def _residual_array(results: dict[str, Any]) -> np.ndarray:
    """Date-sorted aggregate DID gap (``observed - predicted``) as a 1-D array.

    For multi-treated SDID, ``KEY_OBSERVED`` is already the cross-unit mean, so
    this gap is the signed cross-unit average residual: the ATT-consistent
    compression. Subtracting the single-column frames first keeps it robust to
    the treated column label."""
    gap = (results[KEY_OBSERVED] - results[KEY_PREDICTED]).iloc[:, 0].sort_index()
    return gap.to_numpy(dtype=float)


def _moving_block_p_value(u: np.ndarray, n_post: int) -> float:
    """CWZ moving-block conformal p-value. ``u`` is the date-ordered residual
    vector (pre then post). The statistic is the absolute mean of the post
    block; the reference distribution cyclically rolls ``u`` over all ``T``
    shifts and recomputes the post-block absolute mean. Returns the fraction of
    shifts at least as extreme as the observed (in ``[1/T, 1]``)."""
    T = u.shape[0]
    observed = abs(float(np.mean(u[-n_post:])))
    count = 0
    for s in range(T):
        if abs(float(np.mean(np.roll(u, s)[-n_post:]))) >= observed:
            count += 1
    return count / T


def _grid_point_pvalue(
    est: "SCMBase",
    n_pre: int,
    n_post: int,
    df_scale: float,
    packed: Tuple[int, float],
) -> Tuple[int, float]:
    """Picklable per-grid-point task: refit the estimator under the shifted null
    (subtract ``tau0`` from the treated post-period via
    ``_impose_null``) and return ``(grid_index, conformal_p_value)``."""
    grid_index, tau0 = packed
    with est._impose_null(tau0):
        refit = est._refit_main()
    u = _residual_array(refit)
    if df_scale != 1.0:
        u = u.copy()
        u[:n_pre] = u[:n_pre] * df_scale
    return grid_index, _moving_block_p_value(u, n_post)


class ConformalInference(BaseInference):
    """Conformal (CWZ 2021) parallel-grid test inversion; see the module docstring."""

    def compute_bounds(
        self,
        estimator: "SCMBase",
        *,
        grid_resolution: int = 200,
        df_adjustment: bool = False,
    ) -> dict[str, Any]:
        """Computes conformal confidence bounds on the ATT by grid inversion.

        Args:
            estimator: A fitted estimator with `supports_conformal` (the SC
                family). Grid points refit under the null through
                `_impose_null` / `_refit_main`, or analytically when the
                estimator sets `_conformal_refit_tau0_affine`.
            grid_resolution: Number of `tau0` candidates on the inversion grid,
                at least 2. Bound precision is the grid spacing.
            df_adjustment: Scale the pre-period residuals by
                `sqrt(n_pre / (n_pre - p - offset))` before the permutation,
                where `p` is the donor count and `offset` is the estimator's
                `_conformal_pre_period_df_offset`, the parameters fit beyond the
                `p` weights; for SC that is
                `int(fit_intercept) - int(sum_to_one_weights)`. An optional
                non-CWZ variance-match heuristic for the linear post-block
                statistic; the exact test needs no adjustment.

        Returns:
            A dict with `value` (the gap-based ATT the test inverts), `lower_ci`
            and `upper_ci` (None on a side that runs off the grid or cannot
            reject), `method` ("conformal"), `metric` ("moving_block"),
            `confidence_level`, `p_value` (at `tau0 = 0`), `model_att` (the
            estimator's reported ATT, equal to `value` for SC), `n_pre`,
            `n_post`, `n_treated_units`, `df_adjustment`, `grid_resolution` and
            `notes`.

        Raises:
            ValueError: The estimator does not support conformal inference,
                `grid_resolution` is below 2, the fit is one-sided, the panel
                lacks pre- or post-treatment periods, or `df_adjustment` leaves
                no pre-period degrees of freedom.
        """
        if not getattr(estimator, "supports_conformal", False):
            raise ValueError(
                f"{type(estimator).__name__} does not support conformal inference "
                f"(needs `_impose_null` / `_refit_main` and "
                f"`supports_conformal = True`)."
            )
        if grid_resolution < 2:
            raise ValueError(f"grid_resolution must be >= 2 (got {grid_resolution}).")
        if estimator.ci_tails != "two":
            # The moving-block statistic is `|mean(post block)|`, so inverting
            # it one-sided needs a signed re-derivation, not a different cutoff.
            # Routed by `supports_conformal` rather than `supported_ci_methods`,
            # so this engine needs its own guard; model-driven selection drops a
            # `Conformal` spec earlier via `_spec_valid_for_shape`, and this
            # catches a direct engine call.
            raise ValueError(
                f"ConformalInference does not support one-sided intervals "
                f"(ci_tails={estimator.ci_tails!r}); its moving-block statistic "
                f"is an absolute value. Refit with ci_tails='two', or use a "
                f"CLT-style engine."
            )

        confidence_level = estimator.confidence_level
        alpha = 1.0 - confidence_level
        treatment_ds = estimator.treatment_ds
        gaps = (
            (
                estimator.main_results[KEY_OBSERVED]
                - estimator.main_results[KEY_PREDICTED]
            )
            .iloc[:, 0]
            .sort_index()
        )
        pre_mask = gaps.index < treatment_ds
        n_pre = int(pre_mask.sum())
        n_post = int(gaps.shape[0] - n_pre)
        if n_pre == 0 or n_post == 0:
            raise ValueError(
                f"Conformal inference needs both pre- and post-treatment periods; "
                f"got n_pre={n_pre}, n_post={n_post}."
            )
        post_gaps = gaps[~pre_mask]
        # The gap-based ATT is the quantity conformal inverts: shifting the
        # treated post outcomes by this value zeroes the post-block residual
        # mean, so it is always inside the acceptance region (the grid anchor).
        att = float(post_gaps.mean())
        model_att = float(
            estimator.main_results[KEY_ESTIMATED_EFFECTS].loc[
                AVERAGE_EFFECT, TREATED_COL
            ]
        )
        df_scale = self._pre_period_df_scale(estimator, n_pre) if df_adjustment else 1.0

        u_base = gaps.to_numpy(dtype=float)
        scale = float(np.std(u_base))
        grid = self._build_grid(att, scale, grid_resolution)
        # Fast path: for a post-only null with pre-period-fit weights the refit
        # counterfactual is tau0-invariant, so the residual is `u_base` with the
        # post block shifted by -tau0 (see `_conformal_refit_tau0_affine`). The
        # whole grid is then analytic: no per-grid-point refit. Estimators
        # without that property fall back to the exact per-point refit path.
        if getattr(estimator, "_conformal_refit_tau0_affine", False):
            pvalues = self._analytic_grid_pvalues(u_base, grid, n_pre, n_post, df_scale)
        else:
            pvalues = self._grid_pvalues(estimator, grid, n_pre, n_post, df_scale)
        total_periods = n_pre + n_post
        # `p >= alpha` within `_RANK_EPS` on the count scale, as the rank tests decide it.
        accepted = alpha * total_periods <= pvalues * total_periods + _RANK_EPS
        lower_ci, upper_ci, notes = self._acceptance_interval(grid, accepted, att)

        # The moving-block p-value floor is 1/T; if that already clears alpha the
        # test can never reject, so the CI is unbounded by construction (not a
        # too-narrow grid). Make that explicit.
        min_p = 1.0 / total_periods
        if _rank_test_cannot_reject(total_periods - 1, alpha):
            unbounded = (
                f"Conformal CI is unbounded at this level: with T={total_periods} "
                f"periods the smallest achievable p-value is 1/T={min_p:.3f} >= "
                f"alpha={alpha:.3f}, so the moving-block test cannot reject "
                f"(needs T > 1/alpha)."
            )
            notes = f"{notes} {unbounded}" if notes else unbounded

        # Conformal significance p-value at the null tau0=0 (parity with the
        # placebo / permutation rank p-values, which also report their tau0=0 p).
        # Imposing tau0=0 is a no-op refit, so the moving-block reference is the
        # main-fit residual series directly: no extra fit. `df_adjustment` scales
        # the pre-period block exactly as the per-grid-point path does.
        u_main = u_base
        if df_scale != 1.0:
            u_main = u_base.copy()
            u_main[:n_pre] = u_main[:n_pre] * df_scale
        p_value = _moving_block_p_value(u_main, n_post)

        return {
            "value": att,
            "lower_ci": lower_ci,
            "upper_ci": upper_ci,
            "method": "conformal",
            "metric": "moving_block",
            "confidence_level": confidence_level,
            "p_value": p_value,
            "model_att": model_att,
            "n_pre": n_pre,
            "n_post": n_post,
            "n_treated_units": estimator.n_treated_units,
            "df_adjustment": df_adjustment,
            "grid_resolution": grid_resolution,
            "notes": notes,
        }

    # ------------------------------------------------------------------
    # Grid construction / parallel evaluation / acceptance
    # ------------------------------------------------------------------

    @staticmethod
    def _build_grid(att: float, scale: float, grid_resolution: int) -> np.ndarray:
        """Grid of ``g`` candidates centered at ``att``, spanning
        ``_GRID_SPAN_STD * scale``, with ``att`` forced to be a grid point (so
        the always-accepted anchor is evaluated exactly). Falls back to a
        ``|att|``-based span when the residual SD is degenerate."""
        if scale <= 0:
            scale = abs(att) if att != 0 else 1.0
        span = _GRID_SPAN_STD * scale
        offsets = np.linspace(-span, span, grid_resolution)
        # `np.unique` sorts ascending and dedups the inserted `att`.
        return np.unique(np.concatenate([att + offsets, [att]]))

    def _grid_pvalues(
        self,
        est: "SCMBase",
        grid: np.ndarray,
        n_pre: int,
        n_post: int,
        df_scale: float,
    ) -> np.ndarray:
        """Conformal p-value at each grid ``g``. Parallelized across the grid
        with a single ``create_pool`` (one refit-under-the-null per point). Falls
        back to serial on the ``trust-constr`` path, whose workers cannot spawn
        children under spawn-mode multiprocessing (mirrors
        ``PermutationInference._grid_pvalues`` / ``_dispatch.run_iterations``)."""
        scipy_solver = getattr(est, "scipy_solver", None)
        method_attr = getattr(est, "method", None)
        use_serial = scipy_solver == "trust-constr" and (
            method_attr is None or method_attr == "mspe"
        )

        pvalues = np.empty(len(grid), dtype=float)
        items: list[Tuple[int, float]] = [(i, float(t)) for i, t in enumerate(grid)]
        if use_serial:
            for item in items:
                grid_index, p_value = _grid_point_pvalue(
                    est, n_pre, n_post, df_scale, item
                )
                pvalues[grid_index] = p_value
        else:
            runner = partial(_grid_point_pvalue, est, n_pre, n_post, df_scale)
            with create_pool(len(items), max_workers=max_workers(est)) as pool:
                for grid_index, p_value in pool.imap(runner, items):
                    pvalues[grid_index] = p_value
        return pvalues

    @staticmethod
    def _analytic_grid_pvalues(
        u_base: np.ndarray,
        grid: np.ndarray,
        n_pre: int,
        n_post: int,
        df_scale: float,
    ) -> np.ndarray:
        """Grid p-values WITHOUT refitting, for estimators whose refit-under-the-
        null residual is affine in ``tau0`` (``_conformal_refit_tau0_affine``):
        the post block of ``u_base`` shifts by ``-tau0`` while the pre block is
        unchanged (optionally df-scaled): exactly what ``_grid_point_pvalue``
        produces from a refit, since the pre-period-fit counterfactual is
        ``tau0``-invariant. ``u_base`` is the main-fit DID residual (date-sorted,
        pre then post). Collapses the whole grid to arithmetic on one solve;
        matches the per-refit path to solver determinism."""
        pvalues = np.empty(len(grid), dtype=float)
        for i, tau0 in enumerate(grid):
            u = u_base.copy()
            u[n_pre:] = u[n_pre:] - float(tau0)
            if df_scale != 1.0:
                u[:n_pre] = u[:n_pre] * df_scale
            pvalues[i] = _moving_block_p_value(u, n_post)
        return pvalues

    @staticmethod
    def _acceptance_interval(
        grid: np.ndarray, accepted: np.ndarray, att: float
    ) -> Tuple[float | None, float | None, str | None]:
        """Boundaries of the accepted ``tau0`` region, taking the CONTIGUOUS run
        containing the grid point nearest ``att`` (the moving-block p-value can
        be non-monotone, so the raw accept set may be disjoint; reporting
        ``[first, last]`` would overstate coverage across rejected interior
        points). A side that runs to the grid edge -> ``None`` (boundary not
        localized). An empty region (or ``att`` itself rejected) -> ``(None,
        None)``."""
        if not accepted.any():
            return (
                None,
                None,
                (
                    "Empty acceptance region: effect significant at every grid "
                    "point (no tau0 fails to reject)."
                ),
            )
        att_idx = int(np.argmin(np.abs(grid - att)))
        if not accepted[att_idx]:
            return (
                None,
                None,
                (
                    "The neighborhood of the point estimate was rejected; any "
                    "accepted tau0 are disjoint from att. Treat as significant / "
                    "widen the grid."
                ),
            )
        lo_i = att_idx
        while lo_i > 0 and accepted[lo_i - 1]:
            lo_i -= 1
        hi_i = att_idx
        while hi_i < len(grid) - 1 and accepted[hi_i + 1]:
            hi_i += 1

        notes: str | None = None
        if (hi_i - lo_i + 1) < int(accepted.sum()):
            notes = (
                "Disjoint accepted regions detected; reporting the contiguous "
                "interval containing att."
            )
        lower = None if lo_i == 0 else float(grid[lo_i])
        upper = None if hi_i == len(grid) - 1 else float(grid[hi_i])
        if lower is None or upper is None:
            edge = (
                "Acceptance runs to the grid edge; widen the span (raise "
                "grid_resolution) to localize the bound."
            )
            notes = f"{notes} {edge}" if notes else edge
        return lower, upper, notes

    @staticmethod
    def _pre_period_df_scale(estimator: "SCMBase", n_pre: int) -> float:
        """Optional variance-match scale ``sqrt(n_pre / (n_pre - p - offset))``
        for the pre-period residuals, where ``p`` is the donor count and
        ``offset`` is ``_conformal_pre_period_df_offset``, the parameters the
        pre-period fit estimates beyond the ``p`` donor weights (for SC,
        ``int(fit_intercept) - int(sum_to_one_weights)``). Not part of CWZ
        (2021), whose test is exact with no adjustment; it lifts the deflated
        in-sample residuals to the out-of-sample scale. The statistic is linear
        in the residuals, so the scale is the square root of the
        degrees-of-freedom ratio; the linear ratio would over-inflate. Raises if
        the denominator is non-positive (more donors than usable pre-period
        degrees of freedom)."""
        p = len(estimator.donor_columns)
        offset = getattr(estimator, "_conformal_pre_period_df_offset", 0)
        denom = n_pre - p - offset
        if denom <= 0:
            raise ValueError(
                f"df_adjustment requires n_pre - p - offset > 0; got "
                f"n_pre={n_pre}, p={p}, offset={offset} (denominator {denom}). "
                f"Disable df_adjustment or widen the pre-period."
            )
        return (n_pre / denom) ** 0.5


__all__ = ["ConformalInference"]
