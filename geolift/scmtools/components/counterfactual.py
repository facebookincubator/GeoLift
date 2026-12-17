# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Counterfactual construction + effects estimation for SC-family models.

`CounterfactualBuilder` builds the per-period counterfactual in two modes:

* `build(...)`: the Synthetic Control linear-combination counterfactual
  `predicted = X @ unit_weights` (intercept handling + optional reverse
  normalization), via `compute_sc_counterfactual`. Used by SC / ASC /
  RegularizedSC for the treated unit's ω-only synthetic trajectory.
* `build_sdid(...)`: the SDID counterfactual in DiD form, via
  `compute_sdid_counterfactual`. Like the SC mode it is a donor-only construction,
  so both families' counterfactuals serve prediction, plots and placebo
  studentization alike.

`WeightedTWFEEstimator.estimate` returns the SDID scalar τ̂ (Arkhangelsky et
al. 2021) as a `(2, 1)` effects DataFrame. On an eligible (balanced,
covariate-free, single-adoption, two-way) panel it uses the closed-form ω/λ
double difference; otherwise it runs the equivalent weighted `PanelOLS` (entity +
time fixed effects) on the long-format panel. The two agree to machine precision.
It produces the effect scalar only: building the counterfactual is
`CounterfactualBuilder`'s job."""

from typing import Optional

import numpy as np
import pandas as pd

from ..exceptions import NumericalError
from ..utils.constants import (
    AVERAGE_EFFECT,
    COL_POST_TREAT,
    COL_POST_TREATMENT,
    COL_TREATED,
    INTERCEPT,
    KEY_TIME_WEIGHTS,
    KEY_UNIT_WEIGHTS,
    RELATIVE_EFFECT,
    TREATED_COL,
)
from ..utils.stats import relative_effect_denom


def compute_sc_counterfactual(
    X: pd.DataFrame,
    W: pd.Series,
    observed: Optional[pd.DataFrame] = None,
    fit_intercept: bool = False,
    normalization_mean: float = 0.00,
    normalization_sd: float = 1.00,
) -> pd.DataFrame:
    """
    Computes the Synthetic Control (SC) counterfactual by applying the SC weights to the feature matrix.

    Args:
        X (pd.DataFrame): The feature matrix.
        W (pd.Series): The SC weights.
        observed (pd.DataFrame): The observed data.
        normalization_mean (float, optional): The mean used for normalization. Defaults to 0.00.
        normalization_sd (float, optional): The standard deviation used for normalization. Defaults to 1.00.

    Returns:
        pd.DataFrame: The SC counterfactual.
    """

    predicted_counterfactual = pd.DataFrame(
        (W.iloc[0] + X.values.dot(W.iloc[1:]) if fit_intercept else X.values.dot(W))
    )
    predicted_counterfactual = (
        predicted_counterfactual * normalization_sd
    ) + normalization_mean
    predicted_counterfactual.columns = (
        observed.columns if observed is not None else [TREATED_COL]
    )
    predicted_counterfactual.index = X.index

    return predicted_counterfactual


def _drop_intercept(weights: pd.Series) -> pd.Series:
    """Drop the intercept slot from ``weights`` if present, else return unchanged.

    Assumes intercept appears at most once in the index; collides if a donor
    unit is literally named ``INTERCEPT``."""
    if INTERCEPT in weights.index:
        return weights.drop(INTERCEPT)
    return weights


def _build_regression_panel(
    *,
    df_all_periods_long: pd.DataFrame,
    unit_weights_mapped: pd.Series,
    time_weights_mapped: pd.Series,
    treatment_ds: pd.Timestamp,
    n_treated_units: int,
    t_treatment_periods: int,
    outcome_var: str,
    unit_id_var: str,
    date_var: str,
) -> pd.DataFrame:
    """Return the `(unit_id_var, date_var)`-indexed panel for `PanelOLS`.

    `fillna` on the mapped weight series fills treated rows (absent from
    the donor-only `unit_weights_mapped`) with `1 / n_treated_units`; the
    call site's length / index checks guarantee any post-`map` NaN is a
    treated row, not a donor-index mismatch."""
    df_regression_panel = df_all_periods_long[
        [date_var, unit_id_var, outcome_var, COL_TREATED]
    ].copy()
    df_regression_panel[COL_POST_TREATMENT] = (
        df_regression_panel[date_var] >= treatment_ds
    ).astype(int)
    df_regression_panel[KEY_UNIT_WEIGHTS] = (
        df_regression_panel[unit_id_var]
        .map(unit_weights_mapped)
        .fillna(1 / n_treated_units)
    )
    df_regression_panel[KEY_TIME_WEIGHTS] = (
        df_regression_panel[date_var]
        .map(time_weights_mapped)
        .fillna(1 / t_treatment_periods)
    )
    df_regression_panel["weights"] = (
        df_regression_panel[KEY_UNIT_WEIGHTS] * df_regression_panel[KEY_TIME_WEIGHTS]
    )

    dt = df_regression_panel[df_regression_panel["weights"] > 0].copy()
    dt[COL_POST_TREAT] = dt[COL_TREATED] * dt[COL_POST_TREATMENT]
    return dt.set_index([unit_id_var, date_var])


def _fast_path_eligible(
    *,
    df_all_periods_long: pd.DataFrame,
    treatment_ds: pd.Timestamp,
    unit_id_var: str,
    date_var: str,
    has_covariates: bool,
    has_extra_fixed_effects: bool,
) -> bool:
    """Whether the closed-form double difference reproduces the weighted-TWFE
    τ̂ exactly, so the caller can skip `PanelOLS`.

    True for a balanced (one row per unit × period), single-common-adoption panel
    with no covariates and no fixed effects beyond entity + time: the conditions
    under which the SDID estimator's weighted-TWFE regression has the closed-form
    ω/λ double difference as its exact solution (Arkhangelsky et al. 2021). Off
    this block the caller must fall back to `PanelOLS`."""
    if has_covariates or has_extra_fixed_effects:
        return False
    n_units = df_all_periods_long[unit_id_var].nunique()
    n_periods = df_all_periods_long[date_var].nunique()
    # Balanced rectangular panel: exactly one row per (unit, period). The
    # duplicate guard rules out the degenerate case where duplicate rows and
    # missing cells happen to sum to the same row count.
    if len(df_all_periods_long) != n_units * n_periods:
        return False
    if df_all_periods_long.duplicated([unit_id_var, date_var]).any():
        return False
    has_pre = bool((df_all_periods_long[date_var] < treatment_ds).any())
    has_post = bool((df_all_periods_long[date_var] >= treatment_ds).any())
    return has_pre and has_post


def _closed_form_sdid_tau(
    *,
    df_all_periods_long: pd.DataFrame,
    unit_weights_mapped: pd.Series,
    time_weights_mapped: pd.Series,
    treatment_ds: pd.Timestamp,
    outcome_var: str,
    unit_id_var: str,
    date_var: str,
) -> float:
    """Closed-form SDID τ̂ as the ω/λ-weighted double difference (Arkhangelsky
    et al. 2021, Algorithm 1's analytic solution):

        τ̂ = (Ȳ_tr,post − λ·Ȳ_tr,pre) − Σ_j ω_j (Ȳ_j,post − λ·Ȳ_j,pre)

    Algebraically identical to the `post_treat` coefficient of the weighted TWFE
    regression on a balanced, covariate-free, single-adoption panel, but skips
    the design build and the entity/time fixed-effect solve. `unit_weights_mapped`
    / `time_weights_mapped` are the intercept-dropped, length-validated donor and
    pre-period weight series.

    ω and λ are renormalized to sum to one first. The weighted TWFE is invariant
    to a common rescale of the donor-weight block, but the raw double difference
    is not, and the jackknife (Algorithm 3) drops a unit's frozen weight without
    renormalizing, so a donor-drop refit has Σω < 1.

    Returns NaN if the weight index fails to align with the panel or a weight
    block sums to zero (the caller treats a non-finite result as a fast-path
    miss and falls back to PanelOLS)."""
    wide = df_all_periods_long.pivot(
        index=date_var, columns=unit_id_var, values=outcome_var
    )
    treated_ids = df_all_periods_long.loc[
        df_all_periods_long[COL_TREATED] == 1, unit_id_var
    ].unique()
    donor_ids = list(unit_weights_mapped.index)
    pre = wide.index[wide.index < treatment_ds]
    post = wide.index[wide.index >= treatment_ds]
    lam = time_weights_mapped.reindex(pre).to_numpy()
    omega = unit_weights_mapped.reindex(donor_ids).to_numpy()
    lam = lam / lam.sum()
    omega = omega / omega.sum()

    treated = wide[treated_ids].mean(axis=1)
    did_treated = (
        treated.reindex(post).to_numpy().mean() - lam @ treated.reindex(pre).to_numpy()
    )
    ctrl_pre = wide.reindex(index=pre)[donor_ids].to_numpy()
    ctrl_post = wide.reindex(index=post)[donor_ids].to_numpy()
    did_control = omega @ (ctrl_post.mean(axis=0) - lam @ ctrl_pre)
    return float(did_treated - did_control)


def _normalized(weights: np.ndarray, label: str) -> np.ndarray:
    """Rescale ``weights`` to sum to one, rejecting a zero-sum block."""
    total = weights.sum()
    if not np.isfinite(total) or total == 0.0:
        raise NumericalError(
            f"SDID {label} weights sum to {total}; there is no contrast to build a "
            "counterfactual from."
        )
    return weights / total


def compute_sdid_counterfactual(
    *,
    observed: pd.DataFrame,
    donor_wide: pd.DataFrame,
    treated_pre_profile: np.ndarray,
    unit_weights: pd.Series,
    time_weights: pd.Series,
    treatment_ds: pd.Timestamp,
) -> pd.DataFrame:
    """The SDID counterfactual for the treated unit(s): the ω/λ double difference
    that solves the weighted two-way regression of Arkhangelsky et al. (2021)
    Algorithm 1, read per period instead of collapsed to a scalar:

        Y_hat_t(0) = lambda'a + omega'(Y_co,t - B'lambda)

    for treated mean pre-profile `a` and donor pre-period matrix `B`. Its
    λ-weighted pre-period residual is exactly zero, and its post-period mean gap
    reproduces τ̂ on every panel shape -- including the `PanelOLS` route, where τ̂
    is not computed from this expression.

    Built from donors alone, so it never absorbs the outcomes it predicts and the
    placebo studentizer can divide by its pre-period RMSPE.

    ω / λ are renormalized, as in `_closed_form_sdid_tau`, so the frozen-weight
    jackknife (whose kept subset no longer sums to one) still matches τ̂. A
    zero-sum weight block raises `NumericalError`, since there is no fallback
    route here."""
    # Aligned to the donor columns by LABEL: the weights are applied positionally
    # below, so an index in a different order would silently pair omega with the
    # wrong donors. A missing label reindexes to NaN, which `_normalized` rejects.
    omega = _normalized(
        _drop_intercept(unit_weights).reindex(donor_wide.columns).to_numpy(float),
        "unit",
    )
    pre_index = donor_wide.index[donor_wide.index < treatment_ds]
    lam = _normalized(
        _drop_intercept(time_weights).reindex(pre_index).to_numpy(dtype=float), "time"
    )

    donor_pre = donor_wide.loc[pre_index].to_numpy(dtype=float)
    anchor = float(lam @ treated_pre_profile) - float(lam @ donor_pre @ omega)
    counterfactual = pd.DataFrame(
        donor_wide.to_numpy(dtype=float) @ omega + anchor, index=donor_wide.index
    )
    counterfactual.columns = list(observed.columns)
    return counterfactual.reindex(observed.index)


class CounterfactualBuilder:
    """Canonical per-period counterfactual builder for the SCM family.

    `build(...)` returns the Synthetic Control synthetic `predicted = X @
    unit_weights[1:] + unit_weights[0]` (when `fit_intercept=True`, else
    `predicted = X @ unit_weights`), used by SC / ASC / RegularizedSC.
    `build_sdid(...)` returns the SDID DiD-form counterfactual.

    Both return a per-period `pd.DataFrame` indexed by the observed/period index
    and columned by `observed.columns` (or `[TREATED_COL]`)."""

    def build(
        self,
        *,
        X: pd.DataFrame,
        unit_weights: pd.Series,
        observed: pd.DataFrame | None = None,
        fit_intercept: bool = True,
        normalization_mean: float = 0.0,
        normalization_sd: float = 1.0,
    ) -> pd.DataFrame:
        return compute_sc_counterfactual(
            X=X,
            W=unit_weights,
            observed=observed,
            fit_intercept=fit_intercept,
            normalization_mean=normalization_mean,
            normalization_sd=normalization_sd,
        )

    def build_sdid(
        self,
        *,
        observed: pd.DataFrame,
        donor_wide: pd.DataFrame,
        treated_pre_profile: np.ndarray,
        unit_weights: pd.Series,
        time_weights: pd.Series,
        treatment_ds: pd.Timestamp,
    ) -> pd.DataFrame:
        """The SDID family's counterfactual: see `compute_sdid_counterfactual`."""
        return compute_sdid_counterfactual(
            observed=observed,
            donor_wide=donor_wide,
            treated_pre_profile=treated_pre_profile,
            unit_weights=unit_weights,
            time_weights=time_weights,
            treatment_ds=treatment_ds,
        )


class WeightedTWFEEstimator:
    """Weighted TWFE effect on the treatment dummy: the `post_treat`
    coefficient of `PanelOLS(post_treat ~ EntityEffects + TimeEffects,
    weights=unit_weight * time_weight)`.

    `.estimate(...)` returns a `(2, 1)` effects DataFrame indexed
    `[AVERAGE_EFFECT, RELATIVE_EFFECT]`. On an eligible panel (see
    `_fast_path_eligible`) the coefficient is the closed-form ω/λ double
    difference (`_closed_form_sdid_tau`); otherwise it is the weighted `PanelOLS`
    coefficient. The two agree to machine precision. With SDID-derived weights
    this is the SDID τ̂ (Arkhangelsky et al. 2021, Algorithm 1); the per-period
    trajectory belongs to `CounterfactualBuilder`."""

    def estimate(
        self,
        *,
        df_all_periods_long: pd.DataFrame,
        unit_weights: pd.Series,
        time_weights: pd.Series,
        observed: pd.DataFrame,
        treatment_ds: pd.Timestamp,
        n_treated_units: int,
        t_treatment_periods: int,
        outcome_var: str,
        unit_id_var: str,
        date_var: str,
        has_covariates: bool = False,
        has_extra_fixed_effects: bool = False,
    ) -> pd.DataFrame:
        """Return the `(2, 1)` effects frame.

        `unit_weights` / `time_weights` may carry an intercept slot at any
        index position (dropped if present). After drop, lengths must equal
        the expected donor / pre-treatment-period counts; mismatch raises
        rather than silently filling unmapped rows.

        On a balanced, covariate-free, single-adoption panel (see
        `_fast_path_eligible`) τ̂ is the closed-form ω/λ double difference, which
        equals the weighted `PanelOLS` coefficient at a fraction of the cost.
        `has_covariates` / `has_extra_fixed_effects` force the `PanelOLS` path
        when the design carries structure the closed form cannot express. A
        non-finite closed-form result also falls back to `PanelOLS`."""
        if not isinstance(n_treated_units, (int, np.integer)) or n_treated_units < 1:
            raise ValueError(
                f"`n_treated_units` must be a positive integer; got {n_treated_units!r}."
            )
        if (
            not isinstance(t_treatment_periods, (int, np.integer))
            or t_treatment_periods < 1
        ):
            raise ValueError(
                f"`t_treatment_periods` must be a positive integer; got "
                f"{t_treatment_periods!r}; check that `treatment_ds` is within the panel "
                "date range."
            )
        n_donors_expected = df_all_periods_long.loc[
            df_all_periods_long[COL_TREATED] == 0, unit_id_var
        ].nunique()
        n_pre_periods_expected = df_all_periods_long.loc[
            df_all_periods_long[date_var] < treatment_ds, date_var
        ].nunique()
        unit_weights_mapped = _drop_intercept(unit_weights)
        time_weights_mapped = _drop_intercept(time_weights)
        if len(unit_weights_mapped) != n_donors_expected:
            raise ValueError(
                f"WeightedTWFEEstimator.estimate() expected `unit_weights` "
                f"(after dropping any intercept slot) to have one entry per "
                f"donor unit ({n_donors_expected}); got "
                f"{len(unit_weights_mapped)}."
            )
        if len(time_weights_mapped) != n_pre_periods_expected:
            raise ValueError(
                f"WeightedTWFEEstimator.estimate() expected `time_weights` "
                f"(after dropping any intercept slot) to have one entry per "
                f"pre-treatment period ({n_pre_periods_expected}); got "
                f"{len(time_weights_mapped)}."
            )
        average_effect: float | None = None
        if _fast_path_eligible(
            df_all_periods_long=df_all_periods_long,
            treatment_ds=treatment_ds,
            unit_id_var=unit_id_var,
            date_var=date_var,
            has_covariates=has_covariates,
            has_extra_fixed_effects=has_extra_fixed_effects,
        ):
            tau_fast = _closed_form_sdid_tau(
                df_all_periods_long=df_all_periods_long,
                unit_weights_mapped=unit_weights_mapped,
                time_weights_mapped=time_weights_mapped,
                treatment_ds=treatment_ds,
                outcome_var=outcome_var,
                unit_id_var=unit_id_var,
                date_var=date_var,
            )
            if np.isfinite(tau_fast):
                average_effect = tau_fast

        if average_effect is None:
            dt = _build_regression_panel(
                df_all_periods_long=df_all_periods_long,
                unit_weights_mapped=unit_weights_mapped,
                time_weights_mapped=time_weights_mapped,
                treatment_ds=treatment_ds,
                n_treated_units=n_treated_units,
                t_treatment_periods=t_treatment_periods,
                outcome_var=outcome_var,
                unit_id_var=unit_id_var,
                date_var=date_var,
            )
            # linearmodels loads only on this fallback, off the closed-form path.
            from linearmodels.panel import PanelOLS

            formula = f"{outcome_var} ~ {COL_POST_TREAT} + EntityEffects + TimeEffects"
            regression = PanelOLS.from_formula(formula, data=dt, weights=dt["weights"])
            res = regression.fit()
            average_effect = res.params[COL_POST_TREAT]

        estimated_effects = pd.DataFrame(
            {TREATED_COL: [average_effect]},
            index=pd.Index([AVERAGE_EFFECT]),
        )
        avg_observed_post = observed[observed.index >= treatment_ds].mean(axis=0).values
        avg_counterfactual = avg_observed_post - average_effect
        estimated_effects.loc[RELATIVE_EFFECT] = estimated_effects.loc[
            AVERAGE_EFFECT
        ] / relative_effect_denom(avg_counterfactual)

        return estimated_effects
