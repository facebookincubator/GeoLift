# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""The generative model.

One model instantiates every scenario: a shared latent predictor drives a strictly
positive mean ``mu``, and the observation family (counts / revenue / Gaussian)
changes only the noise around it,

    eta_it = log b_i + g_t + c_F * sum_k lambda_ik F_kt + s_t + u_it,   mu_it = exp(eta_it).

``GeneratorConfig`` holds the complete default constants; ``apply_scenario`` layers
a scenario's overrides on top. ``generate`` returns a ``PanelData``
carrying the observed panel plus the exact ground truth (true counterfactual mean and
the pooled lift or level ATT).

This module is estimator-agnostic: numpy / pandas only, no SCMTools import.
"""

from __future__ import annotations

import dataclasses
import math
from dataclasses import dataclass
from typing import cast

import numpy as np
import pandas as pd

from ..metrics_core import pooled_lift
from ..timeseries import ar_process
from .contract import PanelData, scale_for
from .scenarios import SCENARIOS

_BASE_DATE = pd.Timestamp("2018-01-01")


@dataclass(frozen=True)
class GeneratorConfig:
    """Complete default constants. Scenario overrides are applied by
    ``apply_scenario``; the shape (``n_treated``/``n_control``), ``effect`` and
    ``family`` are per-cell arguments to ``generate``."""

    # Horizon: 3-month pre, 1-month test (daily periods).
    n_pre: int = 90
    n_post: int = 30
    # Outcome-family dispersion.
    r_negbin: float = 4.0
    tweedie_p: float = 1.5
    tweedie_phi: float = 1.0
    gaussian_cv: float = 0.5
    # Log-normal sizes: b_i ~ LogNormal(log(size_base), size_log_sd) -> P90/P10 ~ 8x.
    size_base: float = 2000.0
    size_log_sd: float = 0.8
    # Linear trend: +trend over the horizon.
    trend: float = 0.08
    # Persistent AR(1) common factors (stationary var 1) and their strength.
    n_factors: int = 2
    factor_phi: float = 0.9
    factor_strength: float = 0.10
    # Fixed weekly seasonality, +/- season_amp on the log scale.
    season_amp: float = 0.12
    # Idiosyncratic AR(p) serial term.
    serial_phi: tuple[float, ...] = (0.3,)
    serial_sd: float = 0.08
    # Outliers (S3): a size-tail fraction of units, filling both treated & control
    # roles, whose log-size is pushed into the heavy tail.
    outliers_enabled: bool = False
    outlier_frac: float = 0.10
    outlier_log_shift: float = 2.0
    # Spillover / interference (S4): exposed controls' post mean x (1 + rho * taubar).
    spillover_enabled: bool = False
    spillover_rho: float = 0.25
    spillover_neighbor_frac: float = 0.10
    # Treated-unit selection: "random" (default), "edge_of_hull" (S3), "loadings" (S6).
    treated_selection: str = "random"
    # Loading shift (S6): treated units' factor loadings shifted by +loading_shift.
    loading_shift_enabled: bool = False
    loading_shift: float = 1.0
    # Effect heterogeneity (S5): sd(tau_i) = het_sd_frac * |taubar|, size-correlated by
    # het_corr in [0, 1], so larger units get larger lifts or larger drops. Defaults to
    # homogeneous.
    het_sd_frac: float = 0.0
    het_corr: float = 0.0


def apply_scenario(cfg: GeneratorConfig, scenario: str) -> GeneratorConfig:
    """Return ``cfg`` with the scenario's overrides applied."""
    overrides = SCENARIOS[scenario].overrides
    return dataclasses.replace(cfg, **overrides) if overrides else cfg


# --------------------------------------------------------------------------- #
# Structural terms
# --------------------------------------------------------------------------- #
def _ar1_factors(
    rng: np.random.Generator, n_factors: int, n_per: int, phi: float
) -> np.ndarray:
    """``n_factors`` persistent AR(1) factors, shape ``(n_factors, n_per)``, with a
    stationary unit variance (innovation SD ``sqrt(1 - phi^2)``, stationary start)."""
    f = np.empty((n_factors, n_per))
    f[:, 0] = rng.standard_normal(n_factors)
    innov_sd = math.sqrt(1.0 - phi * phi)
    for t in range(1, n_per):
        f[:, t] = phi * f[:, t - 1] + rng.normal(0.0, innov_sd, n_factors)
    return f


def _weekly_season(rng: np.random.Generator, n_per: int, amp: float) -> np.ndarray:
    """A fixed 7-day log-multiplier pattern, demeaned and scaled to +/- ``amp``,
    repeated over the horizon."""
    pattern = rng.standard_normal(7)
    pattern -= pattern.mean()
    peak = float(np.max(np.abs(pattern)))
    if peak > 0.0:
        pattern = amp * pattern / peak
    return pattern[np.arange(n_per) % 7]


# --------------------------------------------------------------------------- #
# Treatment assignment and effect
# --------------------------------------------------------------------------- #
def _select_treated(
    rng: np.random.Generator, loadings: np.ndarray, n_treated: int, mode: str
) -> np.ndarray:
    """Ascending-sorted treated unit indices. ``random`` picks uniformly; ``edge_of_hull``
    and ``loadings`` pick the units with the largest loading norm (the edge of the
    control loading hull -> extrapolation / divergent pre-trends)."""
    n_units = loadings.shape[0]
    if mode == "random":
        idx = rng.choice(n_units, size=n_treated, replace=False)
    elif mode in ("edge_of_hull", "loadings"):
        norms = np.sqrt(np.sum(loadings * loadings, axis=1))
        idx = np.argsort(norms)[-n_treated:]
    else:
        raise ValueError(f"unknown treated_selection {mode!r}")
    return np.sort(idx)


def _per_unit_tau(
    rng: np.random.Generator,
    n_treated: int,
    effect: float,
    het_sd_frac: float,
    het_corr: float,
    sizes: np.ndarray,
) -> np.ndarray:
    """Per-treated-unit relative effects with equal-weight mean exactly ``effect``.
    Homogeneous unless ``het_sd_frac > 0``, when sd(tau_i) = het_sd_frac * |effect| and
    the dispersion tilts toward the standardized ``sizes`` signal by ``het_corr``, in
    the effect's direction: larger units get larger lifts, or larger drops."""
    if n_treated == 1 or het_sd_frac == 0.0 or effect == 0.0:
        return np.full(n_treated, effect)
    noise = rng.standard_normal(n_treated)
    s_sd = sizes.std()
    if het_corr > 0.0 and s_sd > 0.0:
        size_z = (sizes - sizes.mean()) / s_sd
        comp = het_corr * size_z + math.sqrt(1.0 - het_corr * het_corr) * noise
    else:
        comp = noise
    comp = comp - comp.mean()
    c_sd = comp.std()
    if c_sd > 0.0:
        comp = comp / c_sd
    delta = het_sd_frac * effect * comp
    delta = delta - delta.mean()  # exact demean so the lifts average exactly `effect`
    return effect + delta


def _exposed_controls(
    loadings: np.ndarray, treated_idx: np.ndarray, n_control: int, frac: float
) -> np.ndarray:
    """Control indices nearest the treated set in loading (Euclidean) space -- the
    ``ceil(frac * n_control)`` controls that leak the effect under spillover."""
    n_units = loadings.shape[0]
    is_treated = np.zeros(n_units, dtype=bool)
    is_treated[treated_idx] = True
    control_idx = np.flatnonzero(~is_treated)
    treated_load = loadings[treated_idx]
    # Distance of each control to its nearest treated unit.
    dists = np.array(
        [
            np.min(np.sqrt(np.sum((treated_load - loadings[c]) ** 2, axis=1)))
            for c in control_idx
        ]
    )
    n_exposed = max(1, math.ceil(frac * n_control))
    return control_idx[np.argsort(dists)[:n_exposed]]


# --------------------------------------------------------------------------- #
# Outcome families (same mu; only the noise changes)
# --------------------------------------------------------------------------- #
def _draw_family(
    rng: np.random.Generator, mu: np.ndarray, family: str, cfg: GeneratorConfig
) -> np.ndarray:
    """Draw observed outcomes around ``mu`` for the chosen family."""
    if family == "counts":
        # NegBin(mu, r) as a gamma-Poisson mixture: var = mu + mu^2 / r.
        r = cfg.r_negbin
        return np.asarray(rng.poisson(rng.gamma(shape=r, scale=mu / r)), dtype=float)
    if family == "revenue":
        return _draw_tweedie(rng, mu, cfg.tweedie_p, cfg.tweedie_phi)
    if family == "gaussian":
        return rng.normal(mu, cfg.gaussian_cv * mu)
    raise ValueError(f"unknown outcome family {family!r}")


def _draw_tweedie(
    rng: np.random.Generator, mu: np.ndarray, p: float, phi: float
) -> np.ndarray:
    """Tweedie(mu, phi, p), 1 < p < 2: a compound Poisson-gamma (non-negative, skewed,
    with exact zeros where the Poisson count is 0). Mean is exactly ``mu``."""
    lam = mu ** (2.0 - p) / (phi * (2.0 - p))
    gamma_shape = (2.0 - p) / (p - 1.0)
    gamma_scale = phi * (p - 1.0) * mu ** (p - 1.0)
    n_events = rng.poisson(lam)
    y = np.zeros_like(mu, dtype=float)
    hit = n_events > 0
    y[hit] = rng.gamma(shape=n_events[hit] * gamma_shape, scale=gamma_scale[hit])
    return y


# --------------------------------------------------------------------------- #
# Assembly
# --------------------------------------------------------------------------- #
def _log_sizes(
    rng: np.random.Generator, cfg: GeneratorConfig, n_units: int
) -> np.ndarray:
    log_size = rng.normal(math.log(cfg.size_base), cfg.size_log_sd, n_units)
    if cfg.outliers_enabled:
        n_out = max(2, math.ceil(cfg.outlier_frac * n_units))
        out_idx = rng.choice(n_units, size=n_out, replace=False)
        log_size[out_idx] += cfg.outlier_log_shift
    return log_size


def _mean_matrix(
    rng: np.random.Generator, cfg: GeneratorConfig, loadings: np.ndarray, n_per: int
) -> np.ndarray:
    """The untreated mean ``mu0`` (shape ``(n_units, n_per)``) from the structural
    terms; loadings are passed in so treated-selection / shift happen upstream."""
    n_units = loadings.shape[0]
    log_size = _log_sizes(rng, cfg, n_units)
    trend = cfg.trend * np.arange(n_per) / (n_per - 1)
    factors = _ar1_factors(rng, cfg.n_factors, n_per, cfg.factor_phi)
    factor_term = cfg.factor_strength * (loadings @ factors)
    season = _weekly_season(rng, n_per, cfg.season_amp)
    serial = ar_process(rng, n_units, n_per, cfg.serial_phi, cfg.serial_sd)
    eta = log_size[:, None] + trend[None, :] + factor_term + season[None, :] + serial
    return np.exp(eta)


def _build_frame(y: np.ndarray, treated_idx: np.ndarray, n_pre: int) -> pd.DataFrame:
    n_units, n_per = y.shape
    is_treated = np.zeros(n_units, dtype=int)
    is_treated[treated_idx] = 1
    units = np.repeat(np.arange(n_units), n_per)
    periods = np.tile(np.arange(n_per), n_units)
    treat = np.repeat(is_treated, n_per)
    post = (periods >= n_pre).astype(int)
    return pd.DataFrame(
        {
            "unit": units,
            "period": periods,
            "date": _BASE_DATE + pd.to_timedelta(periods, unit="D"),
            "outcome": y.reshape(-1),
            "treat": treat,
            "treated": treat * post,
        }
    )


def generate(
    cfg: GeneratorConfig,
    *,
    scenario: str,
    n_treated: int,
    n_control: int,
    effect: float,
    family: str,
    seed: int,
) -> PanelData:
    """Generate one panel for a (scenario, shape, effect, family) cell.

    ``cfg`` is the base config; the scenario overrides are applied here. ``effect`` is
    the relative treatment effect (a fraction). Returns the observed panel plus exact
    ground truth (true counterfactual mean; pooled lift or level ATT).
    """
    cfg = apply_scenario(cfg, scenario)
    rng = np.random.default_rng(seed)
    n_units = n_treated + n_control
    n_per = cfg.n_pre + cfg.n_post

    loadings = rng.standard_normal((n_units, cfg.n_factors))
    treated_idx = _select_treated(rng, loadings, n_treated, cfg.treated_selection)
    if cfg.loading_shift_enabled:
        loadings[treated_idx] += cfg.loading_shift

    mu0 = _mean_matrix(rng, cfg, loadings, n_per)

    tau_vec = _per_unit_tau(
        rng,
        n_treated,
        effect,
        cfg.het_sd_frac,
        cfg.het_corr,
        sizes=np.log(mu0[treated_idx, : cfg.n_pre].mean(axis=1)),
    )
    taubar = float(np.mean(tau_vec))

    post_cols = np.arange(n_per) >= cfg.n_pre
    tau_full = np.zeros(n_units)
    tau_full[treated_idx] = tau_vec
    eff_mult = 1.0 + tau_full[:, None] * post_cols[None, :]

    spill = np.zeros(n_units)
    if cfg.spillover_enabled and effect != 0.0:
        exposed = _exposed_controls(
            loadings, treated_idx, n_control, cfg.spillover_neighbor_frac
        )
        spill[exposed] = cfg.spillover_rho * taubar
    spill_mult = 1.0 + spill[:, None] * post_cols[None, :]

    mu_eff = mu0 * eff_mult * spill_mult
    y = _draw_family(rng, mu_eff, family, cfg)

    # Ground truth from the noise-free means over the treated post-period cells.
    cf_treated = mu0[treated_idx][:, cfg.n_pre :]
    true_cf_mean = float(cf_treated.mean())
    cf_per_treated = cf_treated.mean(axis=1)
    true_att_level = float(np.mean(tau_vec * cf_per_treated))

    scale = scale_for(family)
    true_tau = (
        pooled_lift(effect, tau_vec, cf_treated.sum(axis=1))
        if scale == "relative"
        else true_att_level
    )

    return PanelData(
        df=_build_frame(y, treated_idx, cfg.n_pre),
        outcome_var="outcome",
        unit_id_var="unit",
        date_var="date",
        treatment_var="treat",
        treatment_ds=cast(pd.Timestamp, _BASE_DATE + pd.Timedelta(days=cfg.n_pre)),
        post_periods=list(range(cfg.n_pre, n_per)),
        family=family,
        scale=scale,
        true_tau=true_tau,
        true_cf_mean=true_cf_mean,
        n_treated=n_treated,
        n_control=n_control,
    )
