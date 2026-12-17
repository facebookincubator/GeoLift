# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Generic benchmark DGPs (diff_diff-backed).

Wraps diff_diff's Monte-Carlo data generators so the SAME simulated panel can be
fed to both SCMTools and diff-diff (common random numbers). Each scenario is
generated twice per replication by the runner: once with the true effect (for
bias / RMSE / coverage / power) and once with effect 0 (for type-I error).

Integer ``period`` is kept (diff_diff estimators consume it directly) and a real
``date`` Timestamp column is added (SCMTools' ``StudyConfig.treatment_ds`` must be
a Timestamp strictly inside the panel date range). Column semantics, verified
against ``diff_diff/prep_dgp.py``:
  - generate_did_data:     ``treated`` is UNIT-level, ``post`` is the time split.
  - generate_factor_data:  ``treated`` is OBS-level, ``treat`` is UNIT-level.
  - generate_staggered_data: ``first_treat`` (0=never), ``treated`` OBS-level,
                             ``treat`` UNIT-level.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field, replace
from typing import cast

import diff_diff as dd
import numpy as np
import pandas as pd

from .timeseries import ar_process

_BASE = pd.Timestamp("2018-01-01")


def _period_to_date(period: int) -> pd.Timestamp:
    # `Timestamp + DateOffset(months=int)` is always a Timestamp; the stub widens
    # it to `NaTType | Timestamp`, so cast away the spurious NaT.
    return cast(pd.Timestamp, _BASE + pd.DateOffset(months=period))


@dataclass(frozen=True)
class Panel:
    """A generated panel plus everything both adapters need to fit it."""

    family: str  # "DiD" | "SC" | "SDID" | "Staggered"
    df: pd.DataFrame
    true_att: float
    # SCMTools StudyConfig plumbing
    outcome_var: str
    unit_id_var: str
    date_var: str
    treatment_var: str  # UNIT-level {0,1} column
    treatment_ds: pd.Timestamp
    # staggered only
    treatment_ds_var: str | None = None
    # diff_diff plumbing
    dd_treatment: str = "treated"
    dd_time: str = "period"
    post_periods: list[int] = field(default_factory=list)
    first_treat_col: str | None = None
    # True counterfactual mean and true level ATT over treated post-period cells, for
    # the true-denominator ATT% protocol.
    true_cf_mean: float | None = None
    true_att_level: float | None = None


def _add_date(df: pd.DataFrame) -> pd.DataFrame:
    df = df.copy()
    df["date"] = df["period"].map(_period_to_date)
    return df


def make_did(
    effect: float, *, n_units: int, n_periods: int, k: int, seed: int
) -> Panel:
    df = _add_date(
        dd.generate_did_data(
            n_units=n_units,
            n_periods=n_periods,
            treatment_effect=effect,
            treatment_period=k,
            seed=seed,
        )
    )
    return Panel(
        family="DiD",
        df=df,
        true_att=effect,
        outcome_var="outcome",
        unit_id_var="unit",
        date_var="date",
        treatment_var="treated",  # unit-level in generate_did_data
        treatment_ds=_period_to_date(k),
        dd_treatment="treated",
        dd_time="post",
    )


def _make_factor(
    family: str,
    effect: float,
    *,
    n_units: int,
    n_pre: int,
    n_post: int,
    n_treated: int,
    seed: int,
) -> Panel:
    df = _add_date(
        dd.generate_factor_data(
            n_units=n_units,
            n_pre=n_pre,
            n_post=n_post,
            n_treated=n_treated,
            treatment_effect=effect,
            seed=seed,
        )
    )
    post = list(range(n_pre, n_pre + n_post))
    return Panel(
        family=family,
        df=df,
        true_att=effect,
        outcome_var="outcome",
        unit_id_var="unit",
        date_var="date",
        treatment_var="treat",  # UNIT-level in generate_factor_data
        treatment_ds=_period_to_date(n_pre),
        dd_treatment="treated",  # OBS-level for diff_diff SC/SDID
        dd_time="period",
        post_periods=post,
    )


def make_sc(
    effect: float, *, n_units: int, n_pre: int, n_post: int, seed: int
) -> Panel:
    # Synthetic control requires a single treated unit.
    return _make_factor(
        "SC",
        effect,
        n_units=n_units,
        n_pre=n_pre,
        n_post=n_post,
        n_treated=1,
        seed=seed,
    )


def make_sdid(
    effect: float, *, n_units: int, n_pre: int, n_post: int, n_treated: int, seed: int
) -> Panel:
    return _make_factor(
        "SDID",
        effect,
        n_units=n_units,
        n_pre=n_pre,
        n_post=n_post,
        n_treated=n_treated,
        seed=seed,
    )


def _make_factor_ar(
    family: str,
    effect: float,
    *,
    n_units: int,
    n_pre: int,
    n_post: int,
    n_treated: int,
    rho: float | tuple[float, ...] = 0.6,
    seed: int,
) -> Panel:
    """Two-way-FE panel with AR(1) serially-correlated idiosyncratic errors,
    shared by the SC (single-treated) and SDID (multi-treated) AR robustness
    variants.

    ``Y_it = base + unit_fe_i + time_fe_t + e_it + effect * (treated_i & post_t)``,
    with ``e_it = rho * e_{i,t-1} + innovation`` and a stationary start. The serial
    correlation is the realism upgrade over the iid factor DGP: it stresses the
    placebo / jackknife / bootstrap variance estimators, which assume weak time
    dependence. First ``n_treated`` units are treated; treatment starts at period
    ``n_pre``.
    """
    rng = np.random.default_rng(seed)
    n_per = n_pre + n_post
    unit_fe = rng.normal(0.0, 2.0, n_units)
    time_fe = rng.normal(0.0, 0.5, n_per)
    innov_sd = 0.5
    e = ar_process(rng, n_units, n_per, rho, innov_sd)

    rows = []
    for i in range(n_units):
        treated_unit = i < n_treated
        for t in range(n_per):
            is_post = t >= n_pre
            eff = effect if (treated_unit and is_post) else 0.0
            y = 10.0 + unit_fe[i] + time_fe[t] + e[i, t] + eff
            rows.append(
                {
                    "unit": i,
                    "period": t,
                    "outcome": y,
                    "treat": int(treated_unit),
                    "treated": int(treated_unit and is_post),
                    "true_effect": eff,
                }
            )
    df = _add_date(pd.DataFrame(rows))
    return Panel(
        family=family,
        df=df,
        true_att=effect,
        outcome_var="outcome",
        unit_id_var="unit",
        date_var="date",
        treatment_var="treat",
        treatment_ds=_period_to_date(n_pre),
        dd_treatment="treated",
        dd_time="period",
        post_periods=list(range(n_pre, n_per)),
    )


def make_sdid_ar(
    effect: float,
    *,
    n_units: int,
    n_pre: int,
    n_post: int,
    n_treated: int,
    rho: float | tuple[float, ...] = 0.6,
    seed: int,
) -> Panel:
    """SDID AR(1) robustness panel (multi-treated)."""
    return _make_factor_ar(
        "SDID",
        effect,
        n_units=n_units,
        n_pre=n_pre,
        n_post=n_post,
        n_treated=n_treated,
        rho=rho,
        seed=seed,
    )


def make_sc_ar(
    effect: float,
    *,
    n_units: int,
    n_pre: int,
    n_post: int,
    rho: float | tuple[float, ...] = 0.6,
    seed: int,
) -> Panel:
    """Synthetic-control AR(1) robustness panel (single treated unit)."""
    return _make_factor_ar(
        "SC",
        effect,
        n_units=n_units,
        n_pre=n_pre,
        n_post=n_post,
        n_treated=1,
        rho=rho,
        seed=seed,
    )


def make_staggered(
    effect: float, *, n_units: int, n_periods: int, cohorts: list[int], seed: int
) -> Panel:
    # dynamic_effects=False -> constant per-period effect -> well-defined true ATT.
    df = _add_date(
        dd.generate_staggered_data(
            n_units=n_units,
            n_periods=n_periods,
            cohort_periods=cohorts,
            treatment_effect=effect,
            dynamic_effects=False,
            seed=seed,
        )
    )
    # Per-unit treatment-start date column for SCMTools StaggeredStudyConfig
    # (NaT for never-treated, i.e. first_treat == 0).
    unit_first = df.groupby("unit")["first_treat"].first()
    treat_date = {
        u: (_period_to_date(int(ft)) if int(ft) > 0 else pd.NaT)
        for u, ft in unit_first.items()
    }
    df["treat_date"] = df["unit"].map(treat_date)
    return Panel(
        family="Staggered",
        df=df,
        true_att=effect,
        outcome_var="outcome",
        unit_id_var="unit",
        date_var="date",
        treatment_var="treat",  # unit-level ever-treated
        treatment_ds=_period_to_date(min(cohorts)),
        treatment_ds_var="treat_date",
        dd_time="period",
        first_treat_col="first_treat",
    )


# -- Heterogeneous per-unit effects ------------------------------------------
#
# The base benchmarks add a single scalar `effect` to every treated post cell, so
# the equal-weight ATT equals that scalar and every estimator is effect-equivariant
# (one effect-free fit per cell recovers the whole power curve by CI-shifting). To
# study HETEROGENEOUS effects, the two helpers below build a per-treated-unit effect
# vector and add it to a panel that was generated at effect 0. They operate on a
# finished `Panel`, so they work with any generator above.


def make_effect_vector(
    rng: np.random.Generator,
    *,
    n_treated: int,
    mu: float,
    het_sd: float,
    effect_model: str = "additive",
    het_corr: float = 0.0,
    sizes: np.ndarray | None = None,
) -> np.ndarray:
    """Per-treated-unit treatment effects ``tau_i`` for one replication.

    ``additive``       ``tau_i = mu + delta_i`` with ``delta_i`` demeaned
                       (``sum delta_i == 0``), so the equal-weight ATT over treated
                       units is exactly ``mu``, the dispersion is ABSOLUTE and
                       ``mu``-independent, and the effect stays equivariant in
                       ``mu`` (one fit per cell recovers the full power curve).
    ``multiplicative`` ``tau_i = mu * (1 + delta_i)`` with ``delta_i`` demeaned, so
                       the equal-weight ATT is still ``mu`` but the dispersion
                       SCALES with ``mu`` (breaks the single-fit shortcut for
                       treated-resampling inference).

    ``het_sd`` is the SD of ``delta_i`` (additive: absolute outcome units;
    multiplicative: relative). ``het_corr`` in ``[0, 1]`` tilts ``delta_i`` toward
    the standardized ``sizes`` signal (size-correlated heterogeneity) vs i.i.d.
    Gaussian noise; ``het_corr == 0`` is i.i.d., ``het_corr == 1`` is fully
    size-driven. ``sizes`` must be indexed by treated unit in the SAME order the
    caller will map the returned vector onto treated units (ascending unit id, the
    order `apply_heterogeneous_effect` uses). Returns a length-``n_treated`` array.
    """
    if n_treated < 1:
        raise ValueError(f"n_treated must be >= 1, got {n_treated}")
    if het_sd < 0.0:
        raise ValueError(f"het_sd must be >= 0, got {het_sd}")
    if not 0.0 <= het_corr <= 1.0:
        raise ValueError(f"het_corr must be in [0, 1], got {het_corr}")
    if effect_model not in ("additive", "multiplicative"):
        raise ValueError(f"unknown effect_model {effect_model!r}")

    if n_treated == 1 or het_sd == 0.0:
        delta = np.zeros(n_treated)
    else:
        noise = rng.standard_normal(n_treated)
        if het_corr > 0.0 and sizes is not None:
            s = np.asarray(sizes, dtype=float)[:n_treated]
            s_sd = s.std()
            size_z = (s - s.mean()) / s_sd if s_sd > 0.0 else np.zeros(n_treated)
            # Blend the size signal with i.i.d. noise; the sqrt(1-corr^2) weight
            # keeps the raw component variance ~1 before re-standardizing below.
            comp = het_corr * size_z + math.sqrt(1.0 - het_corr * het_corr) * noise
        else:
            comp = noise
        comp = comp - comp.mean()
        c_sd = comp.std()
        if c_sd > 0.0:
            comp = comp / c_sd
        delta = het_sd * comp
        delta = delta - delta.mean()  # exact demean so the equal-weight ATT is mu

    if effect_model == "additive":
        return mu + delta
    return mu * (1.0 + delta)


def apply_heterogeneous_effect(panel: Panel, effect_vec: np.ndarray) -> Panel:
    """Return a copy of ``panel`` with per-treated-unit effects added to treated
    post-treatment outcomes; donors and all pre-period values are unchanged.

    ``effect_vec[k]`` is the (time-constant) effect for the k-th treated unit, with
    treated units ordered by ascending unit id. Treated unit IDs must be
    integer-valued: they are cast to int and sorted to align with ``effect_vec``,
    so a string-keyed panel raises ``ValueError``. ``true_att`` is set to the
    equal-weight mean of ``effect_vec`` over treated unit-periods (each unit is
    constant across the post window, so the unit-period mean is just the mean of
    ``effect_vec``). Intended for a panel generated at effect 0.
    """
    df = panel.df.copy()
    uid, ycol, tcol = panel.unit_id_var, panel.outcome_var, panel.treatment_var
    treated_ids = df.loc[df[tcol] == 1, uid].unique()
    try:
        treated_units = sorted(int(u) for u in treated_ids)
    except (TypeError, ValueError) as e:
        raise ValueError(
            f"apply_heterogeneous_effect requires integer treated unit IDs (column "
            f"'{uid}'), which are sorted numerically to align with effect_vec; got "
            f"non-integer IDs like {list(treated_ids[:3])!r}. String-keyed panels "
            f"are not supported (the benchmark DGPs emit integer unit IDs)."
        ) from e
    if len(treated_units) != len(effect_vec):
        raise ValueError(
            f"effect_vec length {len(effect_vec)} != n_treated {len(treated_units)}"
        )
    if not panel.post_periods:
        raise ValueError("panel has no post_periods to apply the effect to")
    eff_by_unit = {u: float(e) for u, e in zip(treated_units, effect_vec)}
    post = set(panel.post_periods)
    mask = df[uid].isin(eff_by_unit) & df[panel.dd_time].isin(post)
    df.loc[mask, ycol] = (
        df.loc[mask, ycol].to_numpy() + df.loc[mask, uid].map(eff_by_unit).to_numpy()
    )
    return replace(panel, df=df, true_att=float(np.mean(effect_vec)))


def make_geo_calibrated(
    effect: float,
    *,
    n_units: int,
    n_pre: int,
    n_post: int,
    n_treated: int,
    seed: int,
    base_level: float = 15.0,
    size_cv: float = 3.0,
    overdispersion: float = 3.0,
    weekly_log_sd: float = 0.18,
    factor_log_sd: float = 0.15,
    n_factors: int = 2,
    treated_loading_shift: float = 0.6,
) -> Panel:
    """Geo-lift count DGP parameterized to a daily-conversion scale.

    Multiplicative log-mean with overdispersed counts:
      ``log mean_it = log(base) + log(size_i) + factor_term_it + season_t``,
      ``y_it ~ NegBin(mean_it, r)`` drawn as a gamma-Poisson mixture
      (``var = mean + mean^2 / r``).

    Parameterized pieces:
      - ``size_i`` log-normal with cross-market CV ``size_cv`` (~3: a few dominant
        markets, long tail of tiny ones).
      - interactive-FE latent confounder (``n_factors`` factors); treated units'
        loadings are shifted by ``treated_loading_shift`` so treated/donor
        pre-trends diverge (parallel trends violated -> SC/SDID favored).
      - ``overdispersion`` r set so the within-market temporal CV lands ~0.6-0.9
        (count noise is larger for smaller markets).
      - ``weekly_log_sd`` a shared 7-day seasonal multiplier (~8% of daily
        variance). No AR term is added: the factor draws are iid across
        periods, so time structure enters only through this season.

    First ``n_treated`` units are treated; treatment starts at period ``n_pre``.
    ``effect`` is added additively to treated post-period means (0 for the base
    panel the runner injects heterogeneous effects onto).
    """
    rng = np.random.default_rng(seed)
    n_per = n_pre + n_post

    # Log-normal market sizes, normalized to mean ~1 (CV == size_cv).
    sigma = math.sqrt(math.log1p(size_cv * size_cv))
    size = np.exp(rng.normal(-0.5 * sigma * sigma, sigma, n_units))

    # Latent interactive-FE confounder on the log scale; treated loadings shifted.
    factors = rng.standard_normal((n_factors, n_per))
    loadings = rng.standard_normal((n_units, n_factors))
    loadings[:n_treated] += treated_loading_shift
    log_factor = factor_log_sd * (loadings @ factors)

    # Shared 7-day seasonal multiplier (demeaned, scaled to weekly_log_sd).
    season = rng.standard_normal(7)
    season -= season.mean()
    if season.std() > 0.0:
        season = weekly_log_sd * season / season.std()
    log_season = season[np.arange(n_per) % 7]

    mean = np.exp(
        math.log(base_level) + np.log(size)[:, None] + log_factor + log_season[None, :]
    )
    is_treated = (np.arange(n_units)[:, None] < n_treated) & (
        np.arange(n_per)[None, :] >= n_pre
    )
    mean = np.clip(mean + effect * is_treated, 1e-6, None)

    # Overdispersed counts via gamma-Poisson (NegBin) so r need not be integer.
    r = float(overdispersion)
    y = np.asarray(rng.poisson(rng.gamma(shape=r, scale=mean / r)), dtype=float)

    rows = []
    for i in range(n_units):
        treated_unit = i < n_treated
        for t in range(n_per):
            rows.append(
                {
                    "unit": i,
                    "period": t,
                    "outcome": y[i, t],
                    "treat": int(treated_unit),
                    "treated": int(treated_unit and t >= n_pre),
                }
            )
    df = _add_date(pd.DataFrame(rows))
    return Panel(
        family="GeoCalib",
        df=df,
        true_att=effect,
        outcome_var="outcome",
        unit_id_var="unit",
        date_var="date",
        treatment_var="treat",
        treatment_ds=_period_to_date(n_pre),
        dd_treatment="treated",
        dd_time="period",
        post_periods=list(range(n_pre, n_per)),
    )
