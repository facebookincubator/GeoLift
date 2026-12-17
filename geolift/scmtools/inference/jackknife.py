# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Jackknife inference: leave-one-out variance for the ATT.

Two leave-one-out regimes, routed by study shape:

* **Multi-treated (``N_treated >= 2``, SDID): Algorithm 3** of Arkhangelsky et
  al. (2021). Drop each of the ``N = N_co + N_treated`` units in turn, refit
  with the main-fit unit/time weights FROZEN (only τ/α/β re-optimize), and form
  ``V̂ = (N-1)/N · Σ_i (τ̂_(-i) - τ̂)²`` centered at the full-sample ``τ̂``;
  ``df = N - 1``.

* **Single-treated (``N_treated == 1``, SC): Efron-Tukey / augsynth-style,
  controls-only.** The sole treated unit can't be dropped (τ would be
  unidentified), so LOO runs over the ``N_co`` donors: drop each donor, FULLY
  re-fit the treated synthetic over the rest, and form the textbook delete-1
  variance ``V̂ = (N_co-1)/N_co · Σ_j (τ̂_(-j) - τ̄)²`` centered at the LOO
  mean ``τ̄``; ``df = N_co - 1``. Only estimators that set
  ``supports_controls_only_jackknife`` (SCModel, SDIDModel) take this path; an
  estimator that doesn't raises, directing callers to placebo / bootstrap.

Entry point: ``compute_bounds(estimator, method="clt")``, a Wald interval
``att ± t · SE`` with Student-t quantiles, as in the other engines. The shape
matches ``PlaceboInference`` / ``PermutationInference`` (``{value, lower_ci,
upper_ci, ...}``); jackknife is a parametric variance estimator, so ``"clt"``
is the only method."""

from __future__ import annotations

from typing import Any, cast, Literal, Optional, Tuple, TYPE_CHECKING

import numpy as np
import pandas as pd

from ..utils.constants import AVERAGE_EFFECT, KEY_ESTIMATED_EFFECTS, TREATED_COL
from ..utils.stats import wald_limits
from . import BaseInference
from ._dispatch import refit_counts, run_jackknife_iterations

if TYPE_CHECKING:
    from ..methods.base import SCMBase


CIMethod = Literal["clt"]
_VALID_METHODS: Tuple[CIMethod, ...] = ("clt",)


class JackknifeInference(BaseInference):
    """Leave-one-out jackknife inference; see the module docstring."""

    def compute_bounds(
        self,
        estimator: "SCMBase",
        *,
        method: Optional[CIMethod] = None,
    ) -> dict[str, Any]:
        """Computes Wald confidence bounds on the ATT from the jackknife SE.

        Routes by study shape: multi-treated fits run SDID Algorithm 3
        (frozen-weight all-unit LOO); single-treated fits run the controls-only
        Efron-Tukey LOO over the donors, available only for estimators with
        `supports_controls_only_jackknife`.

        Args:
            estimator: A fitted estimator. Per-drop refits go through
                `_refit_with_jackknife_loo`.
            method: "clt", the only option, as jackknife is a parametric
                variance estimator; None resolves to "clt".

        Returns:
            The bounds dict `{value, lower_ci, upper_ci, method, ci_tails,
            confidence_level, se, df, distribution, n_units, loo_scope,
            loo_effects, attempts, rejected_draws, invalid_draw_rate}`;
            `loo_scope` is "all_units" or "controls_only", and `rejected_draws`
            counts the drops whose refit failed numerically and were left out.

        Raises:
            ValueError: `method` is invalid, a single-treated estimator does not
                support the controls-only variant, or fewer than two units can
                be dropped.
        """
        if method is not None and method not in _VALID_METHODS:
            raise ValueError(
                f"Invalid method: {method!r}. Valid options: {list(_VALID_METHODS)}."
            )
        method = cast(
            CIMethod, self._resolve_ci_method(estimator, method, _VALID_METHODS)
        )
        if estimator.n_treated_units == 1:
            if not estimator.supports_controls_only_jackknife:
                raise ValueError(
                    f"Jackknife with a single treated unit is only supported via "
                    f"the controls-only (Efron-Tukey) variant, which "
                    f"{type(estimator).__name__} does not implement. Please use "
                    f"PlaceboInference or BootstrapInference instead."
                )
            pairs = self._generate_controls_loo_pairs(estimator)
            per_iter = run_jackknife_iterations(estimator, pairs)
            bounds = self._aggregate_controls_only(per_iter, estimator)
        else:
            pairs = self._generate_loo_pairs(estimator)
            per_iter = run_jackknife_iterations(estimator, pairs)
            bounds = self._aggregate(per_iter, estimator)
        n_refits = per_iter[KEY_ESTIMATED_EFFECTS].shape[1]
        return {**bounds, **refit_counts(len(pairs), n_refits)}

    def _generate_loo_pairs(self, est: "SCMBase") -> list[Tuple[str, str]]:
        """Per-iteration ``(unit_to_drop, label)`` pairs: one leave-one-out
        drop per unit across ``treated_columns + donor_columns`` (Algorithm 3,
        all units)."""
        all_columns = list(est.treated_columns) + list(est.donor_columns)
        return [(unit, f"minus_{unit}") for unit in all_columns]

    def _generate_controls_loo_pairs(self, est: "SCMBase") -> list[Tuple[str, str]]:
        """Per-iteration ``(donor_to_drop, label)`` pairs: controls-only LOO
        over the donor pool (the sole treated unit is never dropped). Sample
        size ``N_co``."""
        return [(donor, f"minus_{donor}") for donor in est.donor_columns]

    def _aggregate(
        self, per_iter: dict[str, pd.DataFrame], est: "SCMBase"
    ) -> dict[str, Any]:
        """Algorithm 3 Wald interval. ``V̂ = (N-1)/N · Σ_i (τ̂_(-i) - τ̂)²``
        centered at the full-sample ``τ̂``; ``df = N - 1``."""
        confidence_level = est.confidence_level
        estimated_effects = est.main_results[KEY_ESTIMATED_EFFECTS]
        att = float(estimated_effects.loc[AVERAGE_EFFECT, TREATED_COL])

        # Paper Algorithm 3 uses the raw leave-one-out SDID estimates τ̂_(-i) (the
        # SDID ATT on each reduced panel), centered at the full-sample τ̂: no
        # relative-effect rescaling. Read the raw AVERAGE_EFFECT row directly.
        # `loo_effects` keeps the per-drop series (index = dropped unit) so the
        # vector survives in the result dict for LOO robustness diagnostics.
        loo_effects = per_iter[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT]
        tau_loo = loo_effects.values

        n_total = int(tau_loo.shape[0])
        dof = n_total - 1
        if dof < 1:
            raise ValueError(
                "Jackknife requires at least 2 units total "
                f"(got {n_total}); `stats.t.ppf(q, 0)` returns NaN."
            )
        # CENTERING: on the full-sample τ̂, NOT the LOO mean τ̄. This is the
        # paper's Algorithm 3, and the choice is deliberate: since the sum of
        # squared deviations is minimized at the mean,
        #   Σ(τ̂_(-i) - τ̂)² = Σ(τ̂_(-i) - τ̄)² + N·(τ̄ - τ̂)²  ≥  Σ(τ̂_(-i) - τ̄)²,
        # so τ̂-centering adds a non-negative (N-1)·(τ̄ - τ̂)² over the textbook
        # delete-1 variance; it is strictly MORE CONSERVATIVE (wider CIs), which
        # is exactly the "conservative confidence intervals" Theorem 2 proves.
        # synthdid-R / azcausal / diff_diff center at τ̄ (np.var); we follow the
        # paper. (N-1)/N · Σ(τ̂_(-i) - τ̂)² is written as mean(...) · (N-1).
        se = float(np.sqrt(np.mean((tau_loo - att) ** 2) * (n_total - 1)))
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
            "n_units": n_total,
            "loo_scope": "all_units",
            "loo_effects": loo_effects,
        }

    def _aggregate_controls_only(
        self, per_iter: dict[str, pd.DataFrame], est: "SCMBase"
    ) -> dict[str, Any]:
        """Efron-Tukey (augsynth-style) controls-only Wald interval. Each
        donor's LOO refit returns the treated unit's ``AVERAGE_EFFECT``
        directly (no RELATIVE_EFFECT rescaling; that is an SDID convention),
        so ``τ̂_(-j)`` is read off straight. The textbook delete-1 variance
        ``V̂ = (N_co-1)/N_co · Σ_j (τ̂_(-j) - τ̄)²`` is centered at the LOO
        mean ``τ̄``; ``df = N_co - 1``. The point estimate is the full-sample
        ``att``."""
        confidence_level = est.confidence_level
        att = float(
            est.main_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT, TREATED_COL]
        )
        loo_effects = per_iter[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT]
        tau_loo = loo_effects.values

        n_co = int(tau_loo.shape[0])
        dof = n_co - 1
        if dof < 1:
            raise ValueError(
                "Controls-only jackknife requires at least 2 donors "
                f"(got {n_co}); `stats.t.ppf(q, 0)` returns NaN."
            )
        # CENTERING: on the LOO mean τ̄ here (textbook Efron-Tukey delete-1),
        # DELIBERATELY unlike the SDID `_aggregate` above (which centers on the
        # full-sample τ̂ per Algorithm 3). The single-treated controls-only
        # jackknife is the classical augsynth/Efron-Tukey estimator, whose
        # standard form centers at τ̄; the SDID Algorithm-3 conservativeness
        # argument is specific to the frozen-weight all-unit LOO and does not
        # carry over to this controls-only variant. (N_co-1)/N_co · Σ(τ̂_(-j) - τ̄)².
        se = float(np.sqrt((n_co - 1) / n_co * np.sum((tau_loo - tau_loo.mean()) ** 2)))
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
            "n_units": n_co,
            "loo_scope": "controls_only",
            "loo_effects": loo_effects,
        }


__all__ = ["JackknifeInference"]
