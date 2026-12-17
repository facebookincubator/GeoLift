# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Permutation inference: pooled randomization engine.

Unlike ``PlaceboInference`` (donors only), the true treated unit stays IN the
pool: under the sharp null treatment assignment is exchangeable across all
``N = N_co + 1`` units, so each donor takes its turn as the pseudo-treated
*with the true treated still available as a candidate donor*
(``include_treated_as_donor=True``), and the treated unit contributes its own
effect to the reference distribution.

Entry point: ``compute_bounds(estimator, method, metric, grid_resolution=200,
max_total_fits=10000)``.

* ``method="clt"``: Wald interval from the SD of the pooled effects at
  ``df = N - 1``. Flagged ``approximation=True``: when the treated unit is an
  outlier the pooled distribution is skewed and a symmetric interval is
  structurally mismatched.
* ``method="quantile"``: EXACT inversion of the static rank test on the raw
  pooled effects, so the interval and the rank p-value reported with it agree
  by construction. The donor statistics are the pooled effects less the treated
  one, whose rank contribution is the add-one in the p-value; the pooled tails
  still capture the treated unit's distortion of the convex hull, because it
  remains a candidate donor in the refits. Static: the true permutation
  reference distribution moves with ``tau0``, which is what ``inversion``
  handles. Uses raw effects and does NOT correct for the constraint-induced
  heteroskedasticity that ``inversion`` handles via ``metric``.
* ``method="inversion"``: the randomization-inference gold standard
  (Hahn & Shi 2017). The pool is DYNAMIC: because the treated unit is a
  candidate donor, shifting it by a hypothesized ``tau0`` changes every
  donor's synthetic. SC and ASC reuse the pre-period weights across the
  grid. The projected grid size (``~grid_resolution * N_co``) is capped by
  ``max_total_fits``. It is the ``Permutation`` spec's default
  (``ci_method="inversion"``), so a bare ``Permutation()`` and the deprecated
  ``do_permutation_test=True`` select it; the estimator's
  ``preferred_ci_method`` governs only an explicit ``method=None``. Pass
  ``method="quantile"`` / ``"clt"`` for the cheap static-pool paths. On a
  one-sided fit ``inversion`` is unavailable and warns and coerces to ``clt``.
  The treated unit's own statistic is closed-form in ``tau0`` (``att - tau0``),
  so only the donor pool refits. A donor whose refit fails numerically at any
  ``tau0`` is left out at every ``tau0``, so each p-value ranks against the
  same pool.

**Parallelism (inversion).** The grid is parallelized across ``tau0`` with a
SINGLE ``create_pool`` (the donor loop runs serially *inside* each worker).
This is deliberate: under spawn-mode multiprocessing, pool workers are daemonic
and cannot spawn children, so nesting an outer grid pool around
``run_iterations`` (which itself pools over donors) would crash. One
main-process pool composes safely with the rest of the library; the
``trust-constr`` serial fallback (which does not compose with spawn) is honored.

Permutation is single-treated and SC-only: the pooled path requires
``_refit_with_pseudo_treated(include_treated_as_donor=True)``, which SDIDModel
raises on. Routing still consults ``effective_supported_ci_methods`` for
consistency."""

from __future__ import annotations

import warnings
from functools import partial
from typing import Any, cast, List, Literal, Optional, Tuple, TYPE_CHECKING

import numpy as np
import pandas as pd

from ..exceptions import InferenceWarning
from ..utils.constants import (
    AVERAGE_EFFECT,
    EPSILON,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_UNIT_WEIGHTS,
    MSPE_RATIO,
    POST_PERIOD_MSPE,
    PRE_PERIOD_MSPE,
    TREATED_COL,
)
from ..utils.parallel import create_pool
from ..utils.sc_objectives import compute_mspe_ratio
from ..utils.stats import wald_limits
from . import BaseInference
from ._dispatch import (
    _force_serial,
    _guarded,
    _split,
    _stack,
    FailedRefit,
    max_workers,
    refit_counts,
    run_iterations,
)
from ._test_inversion import (
    _RANK_EPS,
    _rank_test_cannot_reject,
    rank_bound,
    rank_inversion_radius,
    rank_quantile_notes,
)
from .placebo import (
    _floor_rmspe,
    _require_inexact_donor_floor,
    _require_inexact_treated_pre_fit,
    _STUDENTIZED_RMSPE_FLOOR_FRAC,
)

if TYPE_CHECKING:
    from ..methods.base import SCMBase


CIMethod = Literal["clt", "quantile", "inversion"]
Metric = Literal["mspe_ratio", "studentized_residual"]
_VALID_METHODS: Tuple[CIMethod, ...] = ("clt", "quantile", "inversion")
_VALID_METRICS: Tuple[Metric, ...] = ("mspe_ratio", "studentized_residual")

# Grid for the dynamic inversion spans `att +/- _GRID_SPAN_STD * scale`, where
# `scale` is a closed-form dispersion proxy off the main fit (the RMS of the
# treated unit's post-period gaps, `sqrt(post_mspe_treated)`); see
# `_inversion_bounds`.
_GRID_SPAN_STD = 4.0


# ----------------------------------------------------------------------
# Module-level helpers for the dynamic inversion. Defined at module scope so
# they are picklable for the per-tau0 worker pool.
# ----------------------------------------------------------------------


def _shifted_stats(
    est: "SCMBase", pairs: List[Tuple[List[str], str]], metric: Metric, tau0: float
) -> Tuple[pd.Series, List[FailedRefit]]:
    """Each donor's statistic, labelled by donor, after re-optimizing the pool
    with the treated unit shifted by ``tau0`` (so it is a candidate donor), and
    the donors whose refit failed numerically. Serial donor loop: called either
    directly (serial path) or inside a worker (parallel path); either way it
    must NOT open its own pool (no nested multiprocessing)."""
    runner = partial(est._iteration_run_packed, include_treated_as_donor=True)
    with est._impose_null(tau0):
        valid, failed = _split([_guarded(runner, pair) for pair in pairs])
    if not valid:
        return pd.Series(dtype=float), failed
    shifted = _stack(valid)
    donor_mspe = compute_mspe_ratio(
        observed=shifted[KEY_OBSERVED],
        predicted=shifted[KEY_PREDICTED],
        treatment_ds=est.treatment_ds,
    )
    if metric == "mspe_ratio":
        return donor_mspe.loc[MSPE_RATIO], failed
    donor_eff = shifted[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT]
    # Floored as in the studentized placebo, so a lucky-fit donor cannot dominate.
    _require_inexact_donor_floor(
        shifted[KEY_OBSERVED],
        shifted[KEY_PREDICTED],
        est.treatment_ds,
        _STUDENTIZED_RMSPE_FLOOR_FRAC,
    )
    donor_pre_rmspe = _floor_rmspe(
        np.sqrt(donor_mspe.loc[PRE_PERIOD_MSPE]), _STUDENTIZED_RMSPE_FLOOR_FRAC
    )
    # Series division aligns by label before taking magnitudes.
    return (donor_eff / donor_pre_rmspe).abs(), failed


def _linear_grid_stats(
    est: "SCMBase",
    pairs: list[Tuple[list[str], str]],
    points: np.ndarray,
    metric: Metric,
) -> Tuple[pd.DataFrame, List[FailedRefit]]:
    """Fit each pseudo-treated unit once. Shifting the original treated
    unit by -tau changes donor i's post gaps by +tau * w[i, treated].
    The fit and the pre-period errors are independent of this shift.
    Both the shift and the prediction use the treated normalization.
    """
    runner = partial(est._iteration_run_packed, include_treated_as_donor=True)
    valid, failed = _split([_guarded(runner, pair) for pair in pairs])
    if not valid:
        return pd.DataFrame(index=range(len(points))), failed
    frames = _stack(valid)
    observed, predicted = frames[KEY_OBSERVED], frames[KEY_PREDICTED]
    mspe = compute_mspe_ratio(observed, predicted, est.treatment_ds)
    pre = mspe.loc[PRE_PERIOD_MSPE]
    weights = np.array([r[KEY_UNIT_WEIGHTS][TREATED_COL] for r in valid])
    shift = points[:, None] * weights
    effects = frames[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].to_numpy()
    if metric == "mspe_ratio":
        post = mspe.loc[POST_PERIOD_MSPE].to_numpy()
        values = (post + shift * (2 * effects + shift)) / (pre.to_numpy() + EPSILON)
    else:
        _require_inexact_donor_floor(
            observed, predicted, est.treatment_ds, _STUDENTIZED_RMSPE_FLOOR_FRAC
        )
        rmspe = _floor_rmspe(np.sqrt(pre), _STUDENTIZED_RMSPE_FLOOR_FRAC)
        values = np.abs((effects + shift) / rmspe.to_numpy())
    return pd.DataFrame(values, columns=observed.columns), failed


def _treated_stat(
    tau0: float,
    att: float,
    metric: Metric,
    pre_mspe_treated: float,
    post_mspe_treated: float,
) -> float:
    """The treated unit's statistic at ``tau0``, closed-form because its
    synthetic is donor-only and the shift is post-only."""
    if metric == "studentized_residual":
        return abs(att - tau0) / float(np.sqrt(pre_mspe_treated))
    # treated post-MSPE under a tau0 shift: mean((gap - tau0)^2) =
    # E[gap^2] - 2*tau0*att + tau0^2, with E[gap^2] = post_mspe.
    treated_post = post_mspe_treated - 2.0 * tau0 * att + tau0**2
    return treated_post / (pre_mspe_treated + EPSILON)


class PermutationInference(BaseInference):
    """Pooled permutation inference; see the module docstring for the matrix."""

    def compute_bounds(
        self,
        estimator: "SCMBase",
        *,
        method: Optional[CIMethod] = None,
        metric: Metric = "studentized_residual",
        grid_resolution: int = 200,
        max_total_fits: int = 10000,
    ) -> dict[str, Any]:
        """Computes confidence bounds on the ATT by pooled permutation.

        Args:
            estimator: A fitted single-treated `SCModel`. The ATT is read off
                `main_results`; replicates refit through
                `_refit_with_pseudo_treated(include_treated_as_donor=True)`.
            method: "clt", "quantile" or "inversion"; None uses the estimator's
                `preferred_ci_method` gated to `effective_supported_ci_methods`.
                The `Permutation` spec defaults `ci_method` to "inversion", so
                None is reached only by asking for it; a bare `Permutation()`
                uses the dynamic pool. An explicit unsupported method
                warns and coerces to "clt"; the None resolution is silent.
            metric: "studentized_residual" or "mspe_ratio"; read by "inversion"
                only ("clt" and "quantile" use the raw pooled effects).
            grid_resolution: Number of `tau0` grid points for "inversion".
            max_total_fits: Cap on the projected refits of the "inversion" grid
                (`~grid_resolution * N_co`); exceeding it raises. The extra
                shifted re-optimization at `tau0 = 0` for the rank p-value
                (`N_co` refits) is not counted.

        Returns:
            A dict with `value` (the ATT), `lower_ci`, `upper_ci`, `method`,
            `metric`, `confidence_level`, `method_coerced` (whether the resolved
            method differs from the requested one) and method-specific fields.
            Every method counts the donors: `attempts`, `rejected_draws` (a
            refit failed numerically, at any `tau0` under "inversion", so the
            donor was left out) and `invalid_draw_rate`.
            "inversion" bounds are None on a side whose acceptance region runs
            off the grid, or when the region is empty (effect significant
            throughout).

        Raises:
            ValueError: `method` or `metric` is invalid, "inversion" uses
                "mspe_ratio" under `fit_intercept=True` or "studentized_residual"
                on an exact treated pre-period fit, the inversion grid
                would exceed `max_total_fits`, or "clt" has fewer than two
                pooled effects.
            NotImplementedError: The estimator is not single-treated.
        """
        if method is not None and method not in _VALID_METHODS:
            raise ValueError(
                f"Invalid method: {method!r}. Valid options: {list(_VALID_METHODS)}."
            )
        if metric not in _VALID_METRICS:
            raise ValueError(
                f"Invalid metric: {metric!r}. Valid options: {list(_VALID_METRICS)}."
            )
        requested = method if method is not None else estimator.preferred_ci_method
        method = self._resolve_method(estimator, method)
        # The `None`-default coercion does not warn; `method_coerced` makes it
        # observable.
        method_coerced = method != requested

        att = float(
            estimator.main_results[KEY_ESTIMATED_EFFECTS].loc[
                AVERAGE_EFFECT, TREATED_COL
            ]
        )
        pairs = self._generate_subsets(estimator)

        if method == "inversion":
            result = self._inversion_bounds(
                estimator, pairs, att, metric, grid_resolution, max_total_fits
            )
        else:
            per_iter = run_iterations(estimator, pairs, include_treated_as_donor=True)
            donor_effects = per_iter[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT]
            # Permutation's defining feature: the treated unit is part of the
            # comparison set. Append its effect to the donor-iteration effects.
            # `pd.concat` of two Series is a Series, but pandas-stubs widens the
            # return to `DataFrame | Series`; narrow for the typed helpers below.
            pooled = cast(
                pd.Series,
                pd.concat([donor_effects, pd.Series([att], index=[TREATED_COL])]),
            )
            result = (
                self._clt_bounds(estimator, pooled, att)
                if method == "clt"
                else self._quantile_bounds(estimator, pooled, att)
            )
            result.update(refit_counts(len(pairs), int(donor_effects.shape[0])))
            if method == "quantile":
                # Fisher rank p-value at tau0=0 (CLT keeps its Wald p-value).
                # `pooled` ALREADY includes the treated unit, so the denominator
                # is `len` rather than the placebo engine's `n + 1`: the two
                # conventions differ for that reason and must stay distinct.
                # Ties count in both.
                values = pooled.values
                if estimator.ci_tails == "lower":  # H1: effect > 0
                    count = float(np.sum(values >= att))
                elif estimator.ci_tails == "upper":  # H1: effect < 0
                    count = float(np.sum(values <= att))
                else:
                    count = float(np.sum(np.abs(values) >= abs(att)))
                result["p_value"] = float(count / values.shape[0])
        result["method_coerced"] = method_coerced
        return result

    # ------------------------------------------------------------------
    # Routing + generation
    # ------------------------------------------------------------------

    def _resolve_method(self, est: "SCMBase", method: Optional[CIMethod]) -> CIMethod:
        """Resolve ``method`` via the shared `BaseInference._resolve_ci_method`
        (routes on ``preferred_ci_method`` + ``effective_supported_ci_methods``,
        not ``isinstance``). Permutation's constructions are the model's CI
        matrix, so the valid set is ``_VALID_METHODS`` intersected with the
        EFFECTIVE capability: the class-level tuple less ``inversion`` on a
        one-sided fit. ``None`` resolves to the estimator's preferred method
        (silent), an explicit unsupported request warns, fallback ``"clt"``."""
        valid = tuple(
            m for m in _VALID_METHODS if m in est.effective_supported_ci_methods
        )
        return cast(CIMethod, self._resolve_ci_method(est, method, valid))

    def _generate_subsets(self, est: "SCMBase") -> list[Tuple[list[str], str]]:
        """One iteration per donor column. Single-treated only."""
        if est.n_treated_units != 1:
            raise NotImplementedError(
                f"PermutationInference requires a single-treated estimator "
                f"(n_treated_units == 1); got {est.n_treated_units}. "
                f"Multi-treated permutation is not supported."
            )
        return [([d], d) for d in est.donor_columns]

    # ------------------------------------------------------------------
    # clt / quantile (static pooled distribution)
    # ------------------------------------------------------------------

    def _clt_bounds(
        self, est: "SCMBase", pooled: pd.Series, att: float
    ) -> dict[str, Any]:
        """Wald interval from the SD of the pooled effects (raw, no
        studentization). Flagged as an approximation."""
        confidence_level = est.confidence_level
        n_pooled = int(pooled.shape[0])
        dof = n_pooled - 1
        if dof < 1:
            raise ValueError(
                f"clt requires a pooled distribution of at least 2 units "
                f"(got {n_pooled}); `stats.t.ppf(q, 0)` returns NaN."
            )
        se = float(np.std(pooled.values, ddof=1))
        lower_ci, upper_ci = wald_limits(att, se, confidence_level, est.ci_tails, dof)
        return {
            "value": att,
            "lower_ci": lower_ci,
            "upper_ci": upper_ci,
            "method": "clt",
            "ci_tails": est.ci_tails,
            "metric": None,
            "confidence_level": confidence_level,
            "se": se,
            "df": dof,
            "distribution": "t",
            "n_pooled": n_pooled,
            "approximation": True,
            "notes": (
                "Symmetric Wald interval over a pooled permutation "
                "distribution; treated-unit skew can make it mismatched. "
                "Prefer method='inversion'."
            ),
        }

    def _quantile_bounds(
        self, est: "SCMBase", pooled: pd.Series, att: float
    ) -> dict[str, Any]:
        """Exact inversion of the STATIC rank test on the raw pooled effects, so
        the interval and the rank p-value reported with it agree by
        construction: the interval excludes zero exactly when ``p < alpha``.

        The ranking vector is ``pooled`` minus the treated effect, so the rank
        functional ``(1 + #{donor >= att}) / (n + 1)`` matches the placebo
        engine's. Two-sided is the symmetric absolute-rank interval
        ``att +/- r``; one-sided takes the directional order statistic. Both
        bounds are infinite when ``1 / (n + 1) >= alpha``, where no ``tau0`` is
        rejectable.

        Static is an approximation: the true permutation reference distribution
        moves with ``tau0``, which ``method="inversion"`` handles."""
        confidence_level = est.confidence_level
        alpha = 1 - confidence_level
        n_pooled = int(pooled.shape[0])
        # Drop the treated element from the RANKING vector only. It sits at the
        # observed `att`, so removing one occurrence of that value is exactly
        # the donor-only vector the add-one formula expects. By VALUE, not by
        # the `TREATED_COL` label the production caller happens to append under:
        # this helper is also driven directly with a bare donor-effect Series,
        # so it must not require a particular index.
        values = np.asarray(pooled.values, dtype=float)
        treated_at = int(np.argmin(np.abs(values - att)))
        donor_stats = np.delete(values, treated_at)
        tails = est.ci_tails
        if tails == "two":
            radius = rank_inversion_radius(np.abs(donor_stats), alpha)
            lower_ci, upper_ci = att - radius, att + radius
        else:
            lower_ci, upper_ci = rank_bound(donor_stats, att, alpha, tails)

        # `donor_stats.size`, not `n_pooled`: feasibility uses the rank
        # denominator `n + 1` (supplied inside the helper) while stability uses
        # the donor count the order statistic actually rests on.
        notes = rank_quantile_notes(donor_stats.size, alpha, confidence_level)
        if notes is not None:
            warnings.warn(notes, InferenceWarning, stacklevel=3)

        return {
            "value": att,
            "lower_ci": lower_ci,
            "upper_ci": upper_ci,
            "method": "quantile",
            "ci_tails": est.ci_tails,
            "metric": None,
            "confidence_level": confidence_level,
            "n_pooled": n_pooled,
            "notes": notes,
        }

    # ------------------------------------------------------------------
    # inversion (dynamic pool)
    # ------------------------------------------------------------------

    def _inversion_bounds(
        self,
        est: "SCMBase",
        pairs: list[Tuple[list[str], str]],
        att: float,
        metric: Metric,
        grid_resolution: int,
        max_total_fits: int,
    ) -> dict[str, Any]:
        """Dynamic-pool rank test inversion. For each ``tau0`` the treated unit
        is shifted (so it enters every donor's synthetic). The treated
        statistic is closed-form (``att - tau0``).
        The acceptance region ``{tau0 : p(tau0) >= alpha}`` is read off the
        grid (taking the contiguous run around ``att``)."""
        if metric == "mspe_ratio" and getattr(est, "fit_intercept", False):
            raise ValueError(
                "metric='mspe_ratio' is invalid for inversion under "
                "fit_intercept=True (constraint-induced heteroskedasticity "
                "breaks size control); use metric='studentized_residual' "
                "(Ferman & Pinto 2021)."
            )
        _require_inexact_treated_pre_fit(
            est,
            "permutation MSPE ratio"
            if metric == "mspe_ratio"
            else "studentized permutation",
        )
        n_donors = len(pairs)
        alpha = 1.0 - est.confidence_level

        # Treated-unit statistics are closed-form in tau0 (its own synthetic is
        # built from donors only and the shift is post-only). Precompute the
        # main-fit treated MSPE table once.
        treated_mspe = compute_mspe_ratio(
            observed=est.main_results[KEY_OBSERVED],
            predicted=est.main_results[KEY_PREDICTED],
            treatment_ds=est.treatment_ds,
        )
        pre_mspe_treated = float(treated_mspe.loc[PRE_PERIOD_MSPE].iloc[0])
        post_mspe_treated = float(treated_mspe.loc[POST_PERIOD_MSPE].iloc[0])

        # Grid scale: the RMS of the treated unit's post-period gaps. It captures
        # both the effect magnitude (~|att|) and the gap dispersion, and is
        # always >= |att|, so the grid spans at least the point estimate.
        scale = float(np.sqrt(post_mspe_treated))
        # When 1 / (n + 1) >= alpha no tau0 is rejected: skip the grid and fit
        # only the null, for its p-value.
        cannot_reject = _rank_test_cannot_reject(n_donors, alpha)
        grid = (
            np.array([], dtype=float)
            if cannot_reject
            else self._build_grid(att, scale, grid_resolution)
        )

        # Keep the projected refit budget and total_fits comparable across
        # implementations, even when the linear path reuses the weights. `_build_grid` dedupes `att` into the grid via `np.unique`, so
        # for odd `grid_resolution` (att lands on the midpoint) the grid has
        # `grid_resolution` points, not `grid_resolution + 1`. Use the actual
        # `len(grid)` so an exact-budget `max_total_fits = grid_resolution *
        # n_donors` is not spuriously rejected. Guard BEFORE the (expensive)
        # `_grid_stats` fitting pass.
        total_fits = len(grid) * n_donors
        if total_fits > max_total_fits:
            raise ValueError(
                f"Dynamic permutation inversion would require {total_fits} "
                f"grid evaluations (grid points={len(grid)}, N_co={n_donors}), "
                f"exceeding max_total_fits={max_total_fits}. Lower grid_resolution, "
                f"shrink the donor pool, or raise max_total_fits."
            )

        # The extra last point is `tau0 = 0`, for the rank p-value of the null:
        # the grid is centered on `att`, not 0.
        points = np.append(grid, 0.0)
        stats, failed = self._grid_stats(est, pairs, points, metric)
        stats = stats.drop(columns=[f.label for f in failed], errors="ignore")
        n_kept = stats.shape[1]
        if n_kept == 0:
            raise RuntimeError(
                f"all {n_donors} permutation donors failed numerically "
                f"(first: {failed[0]})."
            )
        if failed:
            est._emit_inference_notice(
                f"{n_donors - n_kept} of {n_donors} permutation donors failed "
                f"numerically at some tau0 and were left out at every tau0 "
                f"(first: {failed[0]})."
            )
        treated = np.array(
            [
                _treated_stat(tau0, att, metric, pre_mspe_treated, post_mspe_treated)
                for tau0 in points
            ]
        )
        # Two-sided rank (Fisher) p-value at each point:
        # `(1 + #{donor stat >= treated stat}) / (n + 1)`.
        counts = 1 + (stats.to_numpy() >= treated[:, None]).sum(axis=1)
        pvalues = counts / (n_kept + 1)
        lower_ci: float | None
        upper_ci: float | None
        if cannot_reject:
            lower_ci, upper_ci = float("-inf"), float("inf")
            notes = rank_quantile_notes(n_donors, alpha, est.confidence_level)
            if notes is not None:
                warnings.warn(notes, InferenceWarning, stacklevel=3)
        else:
            # `p >= alpha` within `_RANK_EPS`, as `_rank_test_cannot_reject` decides.
            accepted = alpha * (n_kept + 1) <= counts[:-1] + _RANK_EPS
            lower_ci, upper_ci, notes = self._acceptance_interval(grid, accepted, att)
        return {
            "value": att,
            "lower_ci": lower_ci,
            "upper_ci": upper_ci,
            "method": "inversion",
            "metric": metric,
            "confidence_level": est.confidence_level,
            "n_pooled": n_kept + 1,
            "grid_resolution": grid_resolution,
            "total_fits": total_fits,
            "p_value": float(pvalues[-1]),
            "notes": notes,
            **refit_counts(n_donors, n_kept),
        }

    @staticmethod
    def _build_grid(
        att: float,
        scale: float,
        grid_resolution: int,
    ) -> np.ndarray:
        """Grid of ``tau0`` candidates centered at ``att``, spanning
        ``_GRID_SPAN_STD * scale``, with ``att`` forced to be a grid point (so
        the treated's own statistic is evaluated exactly at zero, which is
        always accepted). ``scale`` is a dispersion proxy from the main fit
        (see ``_inversion_bounds``)."""
        if scale <= 0:
            scale = abs(att) if att != 0 else 1.0
        span = _GRID_SPAN_STD * scale
        offsets = np.linspace(-span, span, grid_resolution)
        # `np.unique` sorts ascending and dedups the inserted `att`.
        return np.unique(np.concatenate([att + offsets, [att]]))

    def _grid_stats(
        self,
        est: "SCMBase",
        pairs: list[Tuple[list[str], str]],
        points: np.ndarray,
        metric: Metric,
    ) -> Tuple[pd.DataFrame, List[FailedRefit]]:
        """Donor statistics at each ``tau0`` (one row per point, one column per
        donor; NaN where that donor's refit failed) and every failed refit.
        Parallelized across the points with a single ``create_pool`` (donors
        serial inside each worker; no nested pools). Falls back to serial on
        the ``trust-constr`` path, which does not compose with spawn."""
        from ..methods.asc_model import ASCModel
        from ..methods.sc_model import SCModel

        # Subclasses can change the prediction rule. Keep their refit path.
        if type(est) in (SCModel, ASCModel):
            return _linear_grid_stats(est, pairs, points, metric)
        runner = partial(_shifted_stats, est, pairs, metric)
        if _force_serial(est):
            results = [runner(tau0) for tau0 in points.tolist()]
        else:
            with create_pool(len(points), max_workers=max_workers(est)) as pool:
                results = list(pool.imap(runner, points.tolist()))
        stats = pd.DataFrame([row for row, _ in results]).reset_index(drop=True)
        return stats, [refit for _, bad in results for refit in bad]

    @staticmethod
    def _acceptance_interval(
        grid: np.ndarray, accepted: np.ndarray, att: float
    ) -> Tuple[float | None, float | None, str | None]:
        """Boundaries of the accepted ``tau0`` region, taking the CONTIGUOUS run
        containing the grid point nearest ``att`` (the dynamic p-value can be
        non-monotone, so the raw accept set may be disjoint; reporting
        ``[first, last]`` would overstate coverage across rejected interior
        points). A side that runs to the grid edge → ``None`` (boundary not
        localized). An empty region (or ``att`` itself rejected) → ``(None,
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


__all__ = ["PermutationInference"]
