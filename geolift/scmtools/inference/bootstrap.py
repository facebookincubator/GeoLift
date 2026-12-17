# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Bootstrap inference: SDID cluster bootstrap (Algorithm 2).

Implements Algorithm 2 (Bootstrap Variance Estimation) of Arkhangelsky, Athey,
Hirshberg, Imbens and Wager (2021), "Synthetic Difference-in-Differences",
American Economic Review: resample ``N`` whole units (rows of the paired
``(Y, W)`` panel) WITH REPLACEMENT, discard draws with no treated or no control
units, fully re-fit SDID on each resampled panel, and read off the bootstrap
distribution of the treated effect. A draw whose refit fails numerically is replaced by the next
draw from the same stream, up to `10 * iterations` draws.

Entry point: ``compute_bounds(estimator, method="clt", iterations=100)``.

Guardrail: ``N_treated == 1`` raises; the cluster bootstrap is invalid with a
single treated unit (no treatment-side sampling variation). Use
``PlaceboInference`` instead. So this engine is SDID / multi-treated only;
SCModel (always single-treated) never reaches the refit.

* ``method="clt"``: `SE = std(tau_b, ddof=1) * sqrt((iterations - 1) /
  iterations)` (the paper's ``V̂ = (1/iterations) Σ (tau_b - tau_bar)²`` written
  via the sample SD), Wald ``att ± t · SE`` at ``df = N - 1`` (panel units, not
  ``iterations``).
* ``method="quantile"``: the empirical ``alpha/2`` / ``1 - alpha/2``
  percentiles of the bootstrap distribution (``alpha = 1 - confidence_level``)."""

from __future__ import annotations

from itertools import islice
from typing import Any, cast, Iterator, Literal, TYPE_CHECKING

import numpy as np
import pandas as pd

from ..utils.constants import AVERAGE_EFFECT, KEY_ESTIMATED_EFFECTS, TREATED_COL
from ..utils.stats import wald_limits
from . import BaseInference
from ._dispatch import refit_counts, run_redrawn_iterations
from ._sdid_bootstrap import frozen_penalty_effects

if TYPE_CHECKING:
    from ..methods.base import SCMBase


CIMethod = Literal["clt", "quantile"]
_VALID_METHODS: tuple[CIMethod, ...] = ("clt", "quantile")


class BootstrapInference(BaseInference):
    """SDID cluster bootstrap, Algorithm 2 of Arkhangelsky et al. (2021); see
    the module docstring."""

    def compute_bounds(
        self,
        estimator: "SCMBase",
        *,
        method: CIMethod | None = None,
        iterations: int = 100,
        seed: int = 0,
        freeze_regularization: bool = False,
        resample_cache: dict[tuple[int, int, bool], tuple[pd.Series, int]]
        | None = None,
    ) -> dict[str, Any]:
        """Computes confidence bounds on the ATT by the SDID cluster bootstrap.

        Args:
            estimator: A fitted multi-treated `SDIDModel`. The ATT is read off
                `main_results`. Eligible frozen-penalty draws use the wide
                panel directly. Other draws use full model refits.
            method: "clt" (Wald from the bootstrap SD) or "quantile" (empirical
                percentiles); None resolves to the estimator's
                `preferred_ci_method` gated to this engine's set ("clt" on SDID).
            iterations: Bootstrap replications, at least 2.
            seed: Seed for the resampling generator; vary it across calls for
                independent replications (e.g. averaging CIs over runs or
                checking Monte-Carlo variance).
            freeze_regularization: Reuse the main fit's CV-selected unit penalty
                for every draw (`SDIDModel` only) instead of re-running the
                per-draw 20-candidate CV: the conditional-on-λ bootstrap,
                coherent with the CV-selected point estimate and ~2x faster per
                fit. The penalty barely moves under Algorithm 2's
                label-preserving resample, so the interval matches per-draw CV
                to solver tolerance. False keeps the literal Algorithm 2
                per-draw re-estimate.
            resample_cache: Fit-scoped `{(iterations, seed, freeze_regularization):
                (tau_b, attempts)}` store supplied by the inference driver. The
                draws depend only on the fitted estimator and those three, so
                specs that differ only in `method` reuse one resample pass.
                None recomputes.

        Returns:
            The bounds dict `{value, lower_ci, upper_ci, method, ci_tails,
            confidence_level, n_replicates, attempts, rejected_draws,
            invalid_draw_rate}`, plus `se`, `df` and `distribution` for "clt".
            `attempts` counts the draws refit, `rejected_draws` those that
            failed numerically and were redrawn.

        Raises:
            ValueError: `method` is invalid, `iterations` is below 2, or the
                estimator has a single treated unit.
            RuntimeError: Fewer than `iterations` refits succeed within
                `10 * iterations` draws.
        """
        if method is not None and method not in _VALID_METHODS:
            raise ValueError(
                f"Invalid method: {method!r}. Valid options: {list(_VALID_METHODS)}."
            )
        method = cast(
            CIMethod, self._resolve_ci_method(estimator, method, _VALID_METHODS)
        )
        if iterations < 2:
            raise ValueError(
                f"iterations must be >= 2 (got {iterations}); the bootstrap SD is "
                "undefined."
            )
        if estimator.n_treated_units == 1:
            raise ValueError(
                "The SDID bootstrap is invalid when N_treated = 1 because there "
                "is no treatment-side sampling variation. Please use "
                "PlaceboInference instead."
            )

        att = float(
            estimator.main_results[KEY_ESTIMATED_EFFECTS].loc[
                AVERAGE_EFFECT, TREATED_COL
            ]
        )
        cache_key = (iterations, seed, freeze_regularization)
        if resample_cache is not None and cache_key in resample_cache:
            tau_b, attempts = resample_cache[cache_key]
        else:
            with estimator._bootstrap_regularization(freeze_regularization):
                tau_b, attempts = self._bootstrap_effects(estimator, iterations, seed)
            if resample_cache is not None:
                resample_cache[cache_key] = (tau_b, attempts)

        if method == "clt":
            bounds = self._clt_bounds(estimator, tau_b, att, iterations)
        else:
            bounds = self._quantile_bounds(estimator, tau_b, att, iterations)
        return {**bounds, **refit_counts(attempts, iterations)}

    def _bootstrap_effects(
        self, est: "SCMBase", iterations: int, seed: int
    ) -> tuple[pd.Series, int]:
        """``iterations`` bootstrap ATTs, labelled by draw, and the draws refit. A
        draw whose refit fails numerically is replaced by the next draw from the
        same stream, so with no failures the ATTs come from the first
        ``iterations`` draws."""
        effects = frozen_penalty_effects(
            est, islice(self._resample_stream(est, seed), iterations)
        )
        if effects is not None:
            return effects, iterations
        frames, attempts = run_redrawn_iterations(
            est,
            self._resample_stream(est, seed),
            iterations,
            est._bootstrap_iteration_run_packed,
        )
        return frames[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT], attempts

    def _resample_stream(
        self, est: "SCMBase", seed: int
    ) -> Iterator[tuple[list[str], str]]:
        """Valid ``(resampled_unit_ids, label)`` draws (Algorithm 2, steps A-B).
        Each draw samples ``N = N_co + N_treated`` units WITH REPLACEMENT; draws
        with 0 treated or 0 control are discarded and redrawn (structural
        verification via the W mask). Draws are pulled from a SINGLE generator
        seeded by ``seed``, so the accepted sequence is fully reproducible and
        independent of how many draws were rejected along the way (the ``j``-th
        accepted draw is the ``j``-th non-degenerate sample from the stream).
        Vary ``seed`` for independent replications."""
        treated_set = set(est.treated_columns)
        all_units = list(est.treated_columns) + list(est.donor_columns)
        n = len(all_units)
        rng = np.random.default_rng(seed)
        accepted = 0
        while True:
            sampled = rng.choice(all_units, size=n, replace=True).tolist()
            n_treated = sum(1 for u in sampled if u in treated_set)
            if n_treated == 0 or n_treated == n:  # no treated OR no control
                continue
            yield sampled, f"sample_{accepted}"
            accepted += 1

    def _generate_resamples(
        self, est: "SCMBase", iterations: int, seed: int = 0
    ) -> list[tuple[list[str], str]]:
        """The first ``iterations`` draws of `_resample_stream`."""
        return list(islice(self._resample_stream(est, seed), iterations))

    def _clt_bounds(
        self, est: "SCMBase", tau_b: pd.Series, att: float, iterations: int
    ) -> dict[str, Any]:
        """Wald interval. ``SE = std(tau_b, ddof=1) * sqrt((iterations - 1) /
        iterations)``: the sample SD scaled to the paper's ``1/iterations``
        variance; ``df = N - 1`` on the panel's units, not ``iterations``."""
        confidence_level = est.confidence_level
        raw_sd = float(np.std(tau_b.values, ddof=1))
        se = raw_sd * float(np.sqrt((iterations - 1) / iterations))
        dof = est.n_treated_units + est.n_donors - 1
        lower_ci, upper_ci = wald_limits(att, se, confidence_level, est.ci_tails, dof)
        return {
            "value": att,
            "lower_ci": lower_ci,
            "upper_ci": upper_ci,
            "method": "clt",
            "ci_tails": est.ci_tails,
            "confidence_level": confidence_level,
            "se": se,
            "df": dof,
            "distribution": "t",
            "n_replicates": iterations,
        }

    def _quantile_bounds(
        self, est: "SCMBase", tau_b: pd.Series, att: float, iterations: int
    ) -> dict[str, Any]:
        """Empirical percentile interval: the ``alpha/2`` / ``1 - alpha/2``
        quantiles of the bootstrap distribution directly (the ``tau_b`` are
        full effect estimates, already centered near ``att``)."""
        confidence_level = est.confidence_level
        alpha = 1 - confidence_level
        half_alpha = alpha / 2
        # The `tau_b` are full effect estimates, so the percentile is taken
        # directly -- no reflection, and no shift off `att`.
        if est.ci_tails == "upper":
            lower_ci, upper_ci = (
                float("-inf"),
                float(np.quantile(tau_b.values, 1 - alpha)),
            )
        elif est.ci_tails == "lower":
            lower_ci, upper_ci = float(np.quantile(tau_b.values, alpha)), float("inf")
        else:
            lower_ci = float(np.quantile(tau_b.values, half_alpha))
            upper_ci = float(np.quantile(tau_b.values, 1 - half_alpha))
        return {
            "value": att,
            "lower_ci": lower_ci,
            "upper_ci": upper_ci,
            "method": "quantile",
            "ci_tails": est.ci_tails,
            "confidence_level": confidence_level,
            "n_replicates": iterations,
        }


__all__ = ["BootstrapInference"]
