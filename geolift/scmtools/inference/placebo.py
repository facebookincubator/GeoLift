# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Placebo inference: donors-only falsification engine.

The true treated unit is banished from the replication pool: each donor takes
its turn as the pseudo-treated, the synthetic is built from the *other* donors
(treated excluded), and the resulting spread of donor "effects" is the
reference against which the true treated effect is judged.

Entry point: ``compute_bounds(estimator, method, metric, grid_resolution=200)``.

``method`` selects the CI construction; ``metric`` selects the test statistic
used by ``clt`` / ``inversion``:

* ``method="clt"``: Wald interval ``att +/- t * SE`` at ``df = N_co - 1``,
  or one less than the donors that refit with a single treated unit.
  For SC and SDID (both set ``clt_studentizes=True``) the donor effects are
  studentized by their own pre-period RMSPE and the SE is rescaled to outcome
  units by the treated unit's pre-period RMSPE (Ferman & Pinto 2021), stripping
  constraint-induced heteroskedasticity; an estimator that leaves
  ``clt_studentizes`` False uses the raw placebo-effect SD. An exact treated
  pre-period fit leaves no scale to rescale by, so every studentized
  construction raises on it and the fit drops the engine.
* ``method="quantile"``: exact inversion of the rank test on the raw donor
  effects, so the interval agrees with the rank p-value reported beside it by
  construction. Two-sided is the symmetric absolute-rank interval ``att +/- r``
  (``r`` the ``k``-th largest ``|donor effect|``); one-sided takes the
  directional order statistic. Both bounds are infinite when
  ``1 / (n + 1) >= alpha``: no ``tau0`` is rejectable at that donor count.
  Warns on that infeasibility and, separately, on a sparse tail.
* ``method="inversion"``: invert the rank test. Because the donor pool
  excludes the treated unit it is invariant to the hypothesized effect
  ``tau0`` (the "static pool" advantage): only the treated unit's statistic
  moves with ``tau0``. The acceptance region is therefore a closed-form
  interval, no grid refits required. ``metric="mspe_ratio"`` is rejected
  under ``fit_intercept=True`` (use ``studentized_residual``).

Routing is by the estimator's ``effective_supported_ci_methods`` capability
flag, not ``isinstance``: an estimator that only supports ``clt`` (e.g.
SDIDModel) gets ``quantile`` / ``inversion`` requests warned-and-coerced to
``clt``, and so does any estimator on a one-sided fit asking for ``inversion``.

A refit that fails numerically is left out of the single-treated enumeration
and, with several treated units, replaced by the next seeded draw (up to
``10 * placebo_iterations``)."""

from __future__ import annotations

import warnings
from functools import partial
from itertools import islice
from typing import Any, cast, Iterator, Literal, Optional, Tuple, TYPE_CHECKING

import numpy as np
import pandas as pd
from numpy.random.bit_generator import SeedSequence

from ..components._solvers import _is_exact_fit
from ..exceptions import InferenceWarning, SCMToolsWarning
from ..utils.constants import (
    AVERAGE_EFFECT,
    EPSILON,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    MSPE_RATIO,
    POST_PERIOD_MSPE,
    PRE_PERIOD_MSPE,
    TREATED_COL,
)
from ..utils.sc_objectives import compute_mspe_ratio
from ..utils.stats import wald_limits
from . import BaseInference
from ._dispatch import refit_counts, run_iterations, run_redrawn_iterations
from ._test_inversion import rank_bound, rank_inversion_radius, rank_quantile_notes

if TYPE_CHECKING:
    from ..methods.base import SCMBase


CIMethod = Literal["clt", "quantile", "inversion"]
Metric = Literal["mspe_ratio", "studentized_residual"]
_VALID_METHODS: Tuple[CIMethod, ...] = ("clt", "quantile", "inversion")
_VALID_METRICS: Tuple[Metric, ...] = ("mspe_ratio", "studentized_residual")

# Floor each placebo donor's pre-period RMSPE at this fraction of the median
# donor pre-period RMSPE before it studentizes. A donor whose synthetic tracks
# its pre-period almost exactly has a near-zero RMSPE, and dividing by it sends
# its studentized statistic to extremes, inflating the CLT SE and the
# rank-inversion radius. The treated unit's own RMSPE is never floored: a
# near-perfect treated pre-fit is the synthetic-control ideal, and an exact one
# drops the studentized constructions (`_require_inexact_treated_pre_fit`). A
# value <= 0.0 disables the floor. In Monte Carlo panels of 8 to 24 pre-periods
# and 15 to 60 donors, 0.25 gave the best coverage; larger fractions erode it on
# short panels.
_STUDENTIZED_RMSPE_FLOOR_FRAC = 0.25


def _floor_rmspe(
    rmspe: pd.Series, frac: float = _STUDENTIZED_RMSPE_FLOOR_FRAC
) -> pd.Series:
    """Floor each per-donor pre-period RMSPE at ``frac * median(rmspe)`` (label
    alignment preserved). No-op for an empty series or ``frac <= 0.0``. The
    median is taken over the donor pool; the near-zero lucky-fit denominators sit
    below it and so do not pull the anchor down."""
    if frac <= 0.0 or rmspe.size == 0:
        return rmspe
    floor = frac * float(np.median(rmspe.values))
    return rmspe.clip(lower=floor)


def _require_inexact_treated_pre_fit(est: "SCMBase", engine: str) -> None:
    """Raise when the treated unit's pre-period fit is exact (`_is_exact_fit`):
    its pre-period MSPE is then round-off, so a statistic divided by it (the
    studentized effect, the post/pre MSPE ratio) has no scale and gives no
    interval or p-value. `engine` names that statistic in the message."""
    observed = est.main_results[KEY_OBSERVED].iloc[:, 0]
    predicted = est.main_results[KEY_PREDICTED].iloc[:, 0]
    pre = observed.index < est.treatment_ds
    y = observed[pre].to_numpy(dtype=float)
    if _is_exact_fit(y, y - predicted[pre].to_numpy(dtype=float)):
        raise ValueError(
            f"the treated pre-period fit is exact, so the {engine} has no scale "
            "and gives no interval or p-value; use another engine."
        )


def _require_inexact_donor_floor(
    observed: pd.DataFrame,
    predicted: pd.DataFrame,
    treatment_ds: pd.Timestamp,
    frac: float,
) -> None:
    """Raise when the donor RMSPE floor would be round-off, so studentizing by it
    divides by about zero: any exact donor fit (`_is_exact_fit`) with the floor
    off (`frac <= 0`), else more than half of them, as the floor scales the
    median."""
    pre = observed.index < treatment_ds
    exact = [
        _is_exact_fit(
            observed.loc[pre, c].to_numpy(dtype=float),
            (observed.loc[pre, c] - predicted.loc[pre, c]).to_numpy(dtype=float),
        )
        for c in observed.columns
    ]
    if any(exact) if frac <= 0.0 else sum(exact) > len(exact) / 2:
        raise ValueError(
            "the donors' pre-period fits are exact, so the studentized donor "
            "scale is round-off and gives no interval or p-value; use another "
            "engine."
        )


class PlaceboInference(BaseInference):
    """Donors-only placebo inference; see the module docstring for the matrix."""

    def compute_bounds(
        self,
        estimator: "SCMBase",
        *,
        method: Optional[CIMethod] = None,
        metric: Metric = "studentized_residual",
        grid_resolution: int = 200,
        seed: int = 0,
        studentized_rmspe_floor_frac: float = _STUDENTIZED_RMSPE_FLOOR_FRAC,
        per_iter: Optional[dict[str, pd.DataFrame]] = None,
        attempts: Optional[int] = None,
    ) -> dict[str, Any]:
        """Computes confidence bounds on the ATT by donors-only placebo.

        Args:
            estimator: A fitted `SCModel` (full matrix) or `SDIDModel` (coerced
                to "clt"). The ATT is read off `main_results`; placebo
                replicates refit through `_refit_with_pseudo_treated`.
            method: "clt", "quantile" or "inversion"; None uses the estimator's
                `preferred_ci_method`. An explicit method not in
                `effective_supported_ci_methods` warns and coerces to "clt";
                None coerces silently.
            metric: "studentized_residual" or "mspe_ratio". Read by "inversion"
                and its rank p-value. "clt" ignores it, studentizing whenever
                the estimator sets `clt_studentizes`; "quantile" ignores it.
                Under `fit_intercept=True` the raw-effect quantile is the one
                construction that does not correct for constraint-induced
                heteroskedasticity.
            grid_resolution: Unused; placebo's static pool admits a closed form.
            seed: Base seed for the multi-treated sub-sampling draws; replicate
                `i` uses the `i`-th child of `SeedSequence(seed)`, so different
                seeds give independent draws. No effect on single-treated
                placebo, which enumerates the full donor pool.
            studentized_rmspe_floor_frac: Fraction of the median donor
                pre-period RMSPE at which each donor's pre-period RMSPE is
                floored before it studentizes, so a near-perfect-fit placebo
                donor cannot explode its statistic; defaults to 0.25. Applies
                only to the studentized paths ("clt" when the estimator
                studentizes, "inversion" with "studentized_residual", and the
                matching rank p-value); the treated unit's own RMSPE is never
                floored. 0.0 disables it.
            per_iter: Precomputed donor sweep (the frames from `sweep`) used
                instead of running one, so the headline CI and the
                `do_placebo_analysis` summary share a sweep. The caller must
                match this engine's subsets (single-treated enumeration or
                seeded multi-treated draws).
            attempts: The refits behind `per_iter` (from `sweep`); None counts
                no failures.

        Returns:
            A dict with `value` (the ATT), `lower_ci`, `upper_ci`, `method`,
            `metric`, `confidence_level` and method-specific fields: `se` and
            `df` for "clt", a rank `p_value` for "quantile" and "inversion",
            and `n_donors`, `n_replicates` and `notes` where relevant. Every
            dict counts the refits: `attempts`, `rejected_draws` (failed
            numerically) and `invalid_draw_rate`.
            "inversion" bounds are `+/-inf` when the rank test cannot reject
            (too few donors) and None when the acceptance region is empty
            (effect significant at every `tau0`).

        Raises:
            ValueError: `method` or `metric` is invalid, a multi-treated
                estimator lacks `placebo_iterations` or has fewer donors than
                treated units, "clt" has fewer than two donors or replicates,
                "inversion" uses "mspe_ratio" under `fit_intercept=True`, or
                a studentized construction ("clt" when the estimator
                studentizes, "inversion" with "studentized_residual") meets an
                exact treated pre-period fit.
        """
        if method is not None and method not in _VALID_METHODS:
            raise ValueError(
                f"Invalid method: {method!r}. Valid options: {list(_VALID_METHODS)}."
            )
        if metric not in _VALID_METRICS:
            raise ValueError(
                f"Invalid metric: {metric!r}. Valid options: {list(_VALID_METRICS)}."
            )
        method = self._resolve_method(estimator, method)
        if method == "clt" and metric == "mspe_ratio" and estimator.clt_studentizes:
            warnings.warn(
                "method='clt' ignores metric='mspe_ratio' and studentizes the "
                "placebo effects; pass method='inversion' to use mspe_ratio.",
                SCMToolsWarning,
                stacklevel=2,
            )
        if method == "inversion" or (method == "clt" and estimator.clt_studentizes):
            _require_inexact_treated_pre_fit(
                estimator,
                "placebo MSPE ratio"
                if method == "inversion" and metric == "mspe_ratio"
                else "studentized placebo",
            )

        if per_iter is None:
            per_iter, attempts = self.sweep(estimator, seed)
        donor_effects = per_iter[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT]
        n_refits = int(donor_effects.shape[0])
        counts = refit_counts(n_refits if attempts is None else attempts, n_refits)
        att = float(
            estimator.main_results[KEY_ESTIMATED_EFFECTS].loc[
                AVERAGE_EFFECT, TREATED_COL
            ]
        )

        if method == "clt":
            # No rank p-value for CLT; its Wald p-value follows from `se` and `df`.
            bounds = self._clt_bounds(
                estimator, per_iter, donor_effects, att, studentized_rmspe_floor_frac
            )
            return {**bounds, **counts}
        if method == "quantile":
            result = self._quantile_bounds(estimator, donor_effects, att)
            statistic = "raw"  # quantile inverts the raw-effect distribution
        else:
            result = self._inversion_bounds(
                estimator,
                per_iter,
                donor_effects,
                att,
                metric,
                studentized_rmspe_floor_frac,
            )
            statistic = metric
        # Distribution-free rank (randomization) p-value at the null tau0=0: the
        # significance dual of the rank test the CI inverts (no SE required).
        result["p_value"] = self._rank_p_value(
            estimator,
            per_iter,
            donor_effects,
            att,
            statistic=statistic,
            floor_frac=studentized_rmspe_floor_frac,
        )
        return {**result, **counts}

    # ------------------------------------------------------------------
    # Routing
    # ------------------------------------------------------------------

    def _resolve_method(self, est: "SCMBase", method: Optional[CIMethod]) -> CIMethod:
        """Resolve ``method`` via the shared `BaseInference._resolve_ci_method`
        (routes on the estimator's ``preferred_ci_method`` +
        ``effective_supported_ci_methods``, not ``isinstance``). Placebo's
        constructions ARE the model's CI matrix, so the valid set is
        ``_VALID_METHODS`` intersected with the EFFECTIVE capability: the
        class-level tuple less ``inversion`` on a one-sided fit. ``None``
        resolves to the estimator's preferred method (coercing silently), an
        explicit unsupported request warns, and the fallback is ``"clt"``."""
        valid = tuple(
            m for m in _VALID_METHODS if m in est.effective_supported_ci_methods
        )
        return cast(CIMethod, self._resolve_ci_method(est, method, valid))

    # ------------------------------------------------------------------
    # Generation (reuses the shared per-iteration machinery)
    # ------------------------------------------------------------------

    def sweep(
        self, est: "SCMBase", seed: int = 0
    ) -> Tuple[dict[str, pd.DataFrame], int]:
        """The donor sweep's stacked frames and the refits it took.

        Single-treated enumerates the donors and leaves out a donor whose refit
        fails numerically. Multi-treated replaces a failed cluster with the next
        draw of `_cluster_stream`, keeping ``placebo_iterations`` replicates."""
        if est.n_treated_units == 1:
            pairs = self._generate_subsets(est, seed)
            return self._dispatch(est, pairs), len(pairs)
        return run_redrawn_iterations(
            est,
            self._cluster_stream(est, seed),
            self._placebo_iterations(est),
            partial(est._iteration_run_packed, include_treated_as_donor=False),
        )

    def _generate_subsets(
        self, est: "SCMBase", seed: int = 0
    ) -> list[Tuple[list[str], str]]:
        """Per-iteration ``(donor_subset, label)`` pairs.

        Single-treated enumerates the donor pool one unit at a time (sample
        size ``N_co``); ``seed`` has no effect. Multi-treated takes the first
        ``placebo_iterations`` draws of `_cluster_stream`."""
        if est.n_treated_units == 1:
            return [([d], d) for d in est.donor_columns]
        return list(
            islice(self._cluster_stream(est, seed), self._placebo_iterations(est))
        )

    def _cluster_stream(
        self, est: "SCMBase", seed: int
    ) -> Iterator[Tuple[list[str], str]]:
        """Endless random clusters of ``n_treated_units`` distinct donors; draw
        ``i`` uses the ``i``-th child of ``SeedSequence(seed)``, so different
        seeds give independent draws."""
        parent = SeedSequence(seed)
        i = 0
        while True:
            rng = np.random.default_rng(parent.spawn(1)[0])
            sampled = rng.choice(
                est.donor_columns, size=est.n_treated_units, replace=False
            )
            yield sampled.tolist(), f"sample_{i}"
            i += 1

    def _placebo_iterations(self, est: "SCMBase") -> int:
        """The multi-treated replicate count, ``placebo_iterations``, once the draws
        are possible."""
        n_treated = est.n_treated_units
        iterations = getattr(est, "placebo_iterations", None)
        if iterations is None:
            raise ValueError(
                f"Multi-treated placebo (n_treated_units={n_treated}) requires "
                f"the estimator to expose `placebo_iterations`; "
                f"{type(est).__name__} does not."
            )
        if n_treated > len(est.donor_columns):
            raise ValueError(
                f"Multi-treated placebo needs at least n_treated_units="
                f"{n_treated} donors to draw {n_treated} distinct pseudo-treated "
                f"units per replicate, but only {len(est.donor_columns)} donor(s) "
                f"are available. Select a different inference engine (e.g. "
                f"Jackknife or Bootstrap) or add donors."
            )
        return iterations

    def _dispatch(
        self, est: "SCMBase", pairs: list[Tuple[list[str], str]]
    ) -> dict[str, pd.DataFrame]:
        """Donors-only: ``include_treated_as_donor=False``."""
        return run_iterations(est, pairs, include_treated_as_donor=False)

    # ------------------------------------------------------------------
    # Pre-period RMSPE helpers (studentization denominators)
    # ------------------------------------------------------------------

    def _treated_mspe(self, est: "SCMBase") -> pd.DataFrame:
        """Treated unit's post / pre MSPE table from the main fit."""
        return compute_mspe_ratio(
            observed=est.main_results[KEY_OBSERVED],
            predicted=est.main_results[KEY_PREDICTED],
            treatment_ds=est.treatment_ds,
        )

    def _rank_p_value(
        self,
        est: "SCMBase",
        per_iter: dict[str, pd.DataFrame],
        donor_effects: pd.Series,
        att: float,
        *,
        statistic: str,
        floor_frac: float = _STUDENTIZED_RMSPE_FLOOR_FRAC,
    ) -> float:
        """Rank (randomization) p-value at the null ``tau0 = 0``:
        ``(1 + #{donor stat >= treated stat}) / (N_donor + 1)`` (Abadie et al.
        2010). The donor placebo pool is ``tau0``-invariant (treated excluded),
        so the treated statistic is its observed value. This is the same rank
        test ``inversion`` inverts to build the interval, read off at
        ``tau0 = 0``; ``statistic`` selects the comparison scale to match the
        CI method:

        Two-sided unless ``statistic="raw"`` on a one-sided fit, which takes the
        SIGNED directional form below. The other two statistics are
        absolute-valued and have no one-sided form, but they pair with
        ``inversion``, which `effective_supported_ci_methods` already drops when
        ``ci_tails != "two"`` -- so they are unreachable one-sided rather than
        silently two-sided.

        * ``"raw"``: effect magnitude ``|att|`` vs ``|donor effect|`` (pairs
          with the ``quantile`` interval, which uses raw effects).
        * ``"studentized_residual"``: each effect over its pre-period RMSPE
          (pairs with studentized ``inversion``).
        * ``"mspe_ratio"``: the post/pre MSPE ratio, Abadie's fit-normalized
          statistic (pairs with ``mspe_ratio`` inversion)."""
        if statistic == "mspe_ratio":
            donor_stat = self._donor_mspe_ratios(est, per_iter).values
            treated_mspe = self._treated_mspe(est)
            treated_stat = float(treated_mspe.loc[POST_PERIOD_MSPE].iloc[0]) / (
                float(treated_mspe.loc[PRE_PERIOD_MSPE].iloc[0]) + EPSILON
            )
        elif statistic == "studentized_residual":
            # Denominator is floored in `_donor_pre_rmspe_for` (lucky-fit guard),
            # so the same floored studentization feeds the p-value and the
            # inverted CI in `_inversion_bounds`.
            donor_pre_rmspe = self._donor_pre_rmspe_for(est, per_iter, floor_frac)
            # Series division aligns by donor label before taking magnitudes.
            donor_stat = (donor_effects / donor_pre_rmspe).abs().values
            treated_pre_rmspe = float(
                np.sqrt(self._treated_mspe(est).loc[PRE_PERIOD_MSPE].iloc[0])
            )
            treated_stat = abs(att) / treated_pre_rmspe
        else:  # "raw"
            if est.ci_tails != "two":
                # SIGNED one-sided rank p-value, in the configured direction.
                # `"lower"` tests `H1: effect > 0`, so evidence is donors that
                # reach at least as HIGH as the treated effect; `"upper"`
                # mirrors it. Ties count (`>=` / `<=`), matching the two-sided
                # form below, and the denominator stays `n + 1` -- the treated
                # unit is NOT in the donor pool.
                donor_raw = donor_effects.values
                count = int(
                    np.sum(donor_raw >= att)
                    if est.ci_tails == "lower"
                    else np.sum(donor_raw <= att)
                )
                return (1 + count) / (donor_raw.shape[0] + 1)
            donor_stat = donor_effects.abs().values
            treated_stat = abs(att)
        count = int(np.sum(donor_stat >= treated_stat))
        return (1 + count) / (donor_stat.shape[0] + 1)

    # ------------------------------------------------------------------
    # Method implementations
    # ------------------------------------------------------------------

    def _clt_bounds(
        self,
        est: "SCMBase",
        per_iter: dict[str, pd.DataFrame],
        donor_effects: pd.Series,
        att: float,
        floor_frac: float = _STUDENTIZED_RMSPE_FLOOR_FRAC,
    ) -> dict[str, Any]:
        """Wald interval from the placebo SD. SC and SDID studentize + rescale
        (single-treated: per-donor RMSPE; multi-treated: per-replicate aggregate
        RMSPE); estimators that don't set `clt_studentizes` use the raw SD.

        Variance convention by study shape: the single-treated case enumerates
        the donors (a fixed, exhaustive comparison set, less any whose refit
        failed), so the SE uses the sample variance ``ddof=1``. The multi-treated
        case draws ``placebo_iterations`` random donor sub-samples, and the
        variance of that simulated distribution is taken as
        ``V_hat = (1/iterations) * sum_b (tau_b - tau_bar)^2`` (``ddof=0``): the
        placebo-replicate variance adjustment, dividing by ``iterations`` rather
        than ``iterations - 1``.

        Degrees of freedom: single-treated, the statistics are the donors that
        refit, so ``df`` is one less than their count; multi-treated keeps
        ``N_co - 1``, as ``iterations`` is resolution, not information."""
        confidence_level = est.confidence_level
        sample_size = int(donor_effects.shape[0])
        n_donors = est.n_donors
        dof = (sample_size if est.n_treated_units == 1 else n_donors) - 1
        if dof < 1 or sample_size < 2:
            raise ValueError(
                f"clt needs >= 2 donors (got {n_donors}) and >= 2 replicates "
                f"(got {sample_size}); below either, the t cutoff or the "
                f"placebo SD is degenerate."
            )
        # ddof=0 (divide by iterations) for the multi-treated sub-sampling
        # distribution, and whenever the estimator declares the placebo a
        # population variance: SDID sets `_placebo_population_variance` per
        # Arkhangelsky et al. (2021) Algorithm 4 (V̂_placebo = (1/iterations)
        # Σ (τ̂_b - τ̄)², i.e. divide by iterations at any N_treated). ddof=1
        # (sample variance over the N_co enumerated donors) otherwise (SC
        # single-treated).
        ddof = (
            0
            if est.n_treated_units > 1
            or getattr(est, "_placebo_population_variance", False)
            else 1
        )

        # Studentize each placebo replicate's effect by that replicate's own
        # pre-period RMSPE, then rescale the SE by the treated unit(s)' pre-period
        # RMSPE. Single-treated enumerates donors (per-donor RMSPE); multi-treated
        # draws donor clusters, so each replicate carries an AGGREGATE (per-cluster)
        # RMSPE aligned to its aggregate effect by label. Both read
        # `KEY_PREDICTED` -- the donor-only DiD counterfactual, built the same way
        # on the closed-form and `PanelOLS` routes -- so the denominator does not
        # depend on which route built each iteration's fit.
        if est.clt_studentizes:
            # Denominator is floored in `_donor_pre_rmspe_for` so a near-perfect-
            # fit replicate's near-zero RMSPE can't explode the placebo SD.
            donor_pre_rmspe = self._donor_pre_rmspe_for(est, per_iter, floor_frac)
            # Series division aligns by label (donor for single-treated, replicate
            # cluster for multi-treated); `.values` only after alignment so a
            # column-order skew can't silently mispair effects with denominators.
            studentized = (donor_effects / donor_pre_rmspe).values
            se_unit = float(np.std(studentized, ddof=ddof))
            treated_pre_rmspe = float(
                np.sqrt(self._treated_mspe(est).loc[PRE_PERIOD_MSPE].iloc[0])
            )
            se = se_unit * treated_pre_rmspe
            metric_used: Optional[str] = "studentized_residual"
        else:
            se = float(np.std(donor_effects.values, ddof=ddof))
            metric_used = None

        lower_ci, upper_ci = wald_limits(att, se, confidence_level, est.ci_tails, dof)
        return {
            "value": att,
            "lower_ci": lower_ci,
            "upper_ci": upper_ci,
            "method": "clt",
            "ci_tails": est.ci_tails,
            "metric": metric_used,
            "confidence_level": confidence_level,
            "se": se,
            "df": dof,
            "distribution": "t",
            "n_donors": n_donors,
            "n_replicates": sample_size,
        }

    def _donor_pre_rmspe_for(
        self,
        est: "SCMBase",
        per_iter: dict[str, pd.DataFrame],
        floor_frac: float = _STUDENTIZED_RMSPE_FLOOR_FRAC,
    ) -> pd.Series:
        """Per-donor pre-period RMSPE, computed at the estimator's treatment
        date (placebo frames share the estimator index), floored at
        ``floor_frac * median(rmspe)`` to neutralize a lucky-fit donor's
        near-zero studentization denominator (see ``_floor_rmspe`` / module
        note). ``floor_frac <= 0.0`` returns the raw RMSPE. Raises when that
        scale is round-off (`_require_inexact_donor_floor`)."""
        _require_inexact_donor_floor(
            per_iter[KEY_OBSERVED],
            per_iter[KEY_PREDICTED],
            est.treatment_ds,
            floor_frac,
        )
        mspe = compute_mspe_ratio(
            observed=per_iter[KEY_OBSERVED],
            predicted=per_iter[KEY_PREDICTED],
            treatment_ds=est.treatment_ds,
        )
        return _floor_rmspe(np.sqrt(mspe.loc[PRE_PERIOD_MSPE]), floor_frac)

    def _quantile_bounds(
        self, est: "SCMBase", donor_effects: pd.Series, att: float
    ) -> dict[str, Any]:
        """Exact inversion of the fixed-pool rank test on the raw donor effects
        (``metric`` is irrelevant here).

        The donor placebo pool is ``tau0``-invariant (the treated unit is
        excluded), so the interval excludes zero exactly when the rank p-value
        reported beside it is ``< alpha``. Two-sided is the symmetric
        absolute-rank interval ``att +/- r``; one-sided takes the directional
        order statistic. Both bounds are infinite when ``1 / (n + 1) >= alpha``:
        no ``tau0`` is rejectable, and ``notes`` says so.
        """
        confidence_level = est.confidence_level
        n_donors = est.n_donors
        n_replicates = int(donor_effects.shape[0])
        alpha = 1 - confidence_level
        values = np.asarray(donor_effects.values, dtype=float)
        tails = est.ci_tails
        if tails == "two":
            radius = rank_inversion_radius(np.abs(values), alpha)
            lower_ci, upper_ci = att - radius, att + radius
        else:
            lower_ci, upper_ci = rank_bound(values, att, alpha, tails)

        # Keyed on the REPLICATE count -- the donor statistics the order
        # statistic rests on. For a multi-treated placebo that is the number of
        # sampled draws, not the donor-pool size.
        notes = rank_quantile_notes(n_replicates, alpha, confidence_level)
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
            "n_donors": n_donors,
            "n_replicates": n_replicates,
            "notes": notes,
        }

    def _inversion_bounds(
        self,
        est: "SCMBase",
        per_iter: dict[str, pd.DataFrame],
        donor_effects: pd.Series,
        att: float,
        metric: Metric,
        floor_frac: float = _STUDENTIZED_RMSPE_FLOOR_FRAC,
    ) -> dict[str, Any]:
        """Closed-form rank test-inversion CI. The donor pool is ``tau0``-
        invariant (treated excluded), so only the treated statistic moves with
        ``tau0`` and the acceptance region is a symmetric interval.

        - ``studentized_residual``: the treated statistic ``|att - tau0| /
          rmspe_pre(treated)`` is V-shaped in ``tau0``; the radius is the
          ``k``-th largest ``|donor studentized|`` times the treated RMSPE.
        - ``mspe_ratio``: the treated post/pre MSPE ratio is an upward
          parabola in ``tau0``; solving ``ratio(tau0) <= k``-th largest donor
          ratio gives ``radius = sqrt(threshold * pre_mspe - var_post)``.
          Rejected under ``fit_intercept=True`` (Ferman & Pinto 2021)."""
        alpha = 1.0 - est.confidence_level
        treated_mspe = self._treated_mspe(est)
        pre_mspe_treated = float(treated_mspe.loc[PRE_PERIOD_MSPE].iloc[0])
        notes: Optional[str] = None

        if metric == "studentized_residual":
            # Denominator is floored in `_donor_pre_rmspe_for` so a near-perfect-
            # fit donor can't inflate the rank-inversion radius.
            donor_pre_rmspe = self._donor_pre_rmspe_for(est, per_iter, floor_frac)
            # Series division aligns by label before taking magnitudes.
            donor_stat = (donor_effects / donor_pre_rmspe).abs().values
            radius_unit = rank_inversion_radius(donor_stat, alpha)
            treated_rmspe = float(np.sqrt(pre_mspe_treated))
            radius = radius_unit * treated_rmspe
        else:  # mspe_ratio
            if getattr(est, "fit_intercept", False):
                raise ValueError(
                    "metric='mspe_ratio' is invalid for inversion under "
                    "fit_intercept=True (constraint-induced heteroskedasticity "
                    "breaks size control); use metric='studentized_residual' "
                    "(Ferman & Pinto 2021)."
                )
            donor_ratios = self._donor_mspe_ratios(est, per_iter).values
            threshold = rank_inversion_radius(donor_ratios, alpha)
            if np.isinf(threshold):
                radius = float("inf")
            else:
                post_mspe_treated = float(treated_mspe.loc[POST_PERIOD_MSPE].iloc[0])
                # var_post is the post-period gap variance E[gap^2] - E[gap]^2,
                # non-negative by construction (att = E[gap], post_mspe =
                # E[gap^2] over the SAME post periods). Clamp at 0 to absorb
                # floating-point noise when the gaps are near-constant: a
                # spuriously negative var_post would make the discriminant
                # unconditionally positive and silently bypass the
                # empty-acceptance-region branch below. A value negative beyond
                # rounding error means att and post_mspe were derived from
                # inconsistent period sets: surface that rather than mask it.
                raw_var_post = post_mspe_treated - att**2
                neg_tol = 1e-9 * (abs(post_mspe_treated) + att**2 + EPSILON)
                if raw_var_post < -neg_tol:
                    warnings.warn(
                        f"placebo inversion: post-period gap variance is "
                        f"{raw_var_post:.3g} (negative beyond rounding): the ATT "
                        f"({att:.3g}) and post-period MSPE ({post_mspe_treated:.3g}) "
                        f"appear to be computed over inconsistent periods; clamping "
                        f"to 0.",
                        SCMToolsWarning,
                        stacklevel=2,
                    )
                var_post = max(raw_var_post, 0.0)
                discriminant = threshold * (pre_mspe_treated + EPSILON) - var_post
                if discriminant > 0:
                    radius = float(np.sqrt(discriminant))
                else:
                    # The treated MSPE ratio exceeds the rank threshold even at
                    # its minimum (tau0 = att): the acceptance region is empty,
                    # i.e. the effect is significant at every tau0. Return None
                    # bounds (NOT a zero-width interval, which would read as
                    # "infinitely precise", the opposite meaning).
                    return {
                        "value": att,
                        "lower_ci": None,
                        "upper_ci": None,
                        "method": "inversion",
                        "metric": metric,
                        "confidence_level": est.confidence_level,
                        "n_donors": est.n_donors,
                        "n_replicates": int(donor_effects.shape[0]),
                        "notes": (
                            "Empty acceptance region: the treated MSPE ratio "
                            "exceeds the rank threshold at every tau0 (effect "
                            "significant throughout)."
                        ),
                    }

        return {
            "value": att,
            "lower_ci": att - radius,
            "upper_ci": att + radius,
            "method": "inversion",
            "metric": metric,
            "confidence_level": est.confidence_level,
            "n_donors": est.n_donors,
            "n_replicates": int(donor_effects.shape[0]),
            "notes": notes,
        }

    def _donor_mspe_ratios(
        self, est: "SCMBase", per_iter: dict[str, pd.DataFrame]
    ) -> pd.Series:
        """Per-donor post/pre MSPE ratio."""
        mspe = compute_mspe_ratio(
            observed=per_iter[KEY_OBSERVED],
            predicted=per_iter[KEY_PREDICTED],
            treatment_ds=est.treatment_ds,
        )
        return mspe.loc[MSPE_RATIO]


__all__ = ["PlaceboInference"]
