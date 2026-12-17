# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
#
# Cross-package adapter boundary: both SCMTools and diff_diff result objects are
# dynamically typed, so this module is intentionally pyre-unsafe. Every estimator
# call is wrapped so one failing cell records an error string instead of aborting
# the whole Monte-Carlo run.

from __future__ import annotations

import time
from dataclasses import dataclass
from typing import Any

import diff_diff as dd
import pandas as pd

from ..configs import StaggeredStudyConfig, StudyConfig
from ..inference.config import Bootstrap, Conformal, Jackknife, Permutation, Placebo
from ..methods.asc_model import ASCModel
from ..methods.base import SCMBase
from ..methods.did_model import DIDModel
from ..methods.regularized import RegularizedSCModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..methods.staggered_did_model import StaggeredDIDModel
from .dgps import Panel


@dataclass
class BenchConfig:
    # Benchmarks score TWO-SIDED intervals: the adapters never set `ci_tails`, and
    # `_interval_score` / `mean_width` go infinite on an open bound. A
    # `method="quantile"` interval is also `(-inf, +inf)` whenever
    # `1 / (n_donors + 1) >= alpha` (under 20 donors at alpha=0.05), and neither
    # `metrics.py` nor `canonical/scoring.py` guards a non-finite width; mark such
    # cells unscorable before scoring quantile intervals on small donor pools.
    alpha: float = 0.05
    grid_resolution: int = 200
    bootstrap_iterations: int = 200
    sdid_n_treated: int = 5
    # SC family subset (cut cost on big runs by limiting to e.g. ("SCModel",)).
    sc_classes: tuple[str, ...] = ("SCModel", "RegularizedSCModel", "ASCModel")
    # Optional SC inference-method subset (the `name` keys in `_sc_specs`); None
    # runs all six. Use to skip the expensive permutation[inversion] dynamic-pool
    # path when only the placebo / conformal rows are of interest.
    sc_inference: tuple[str, ...] | None = None
    # When True the runner fits only the SCMTools adapter, skipping the diff_diff
    # adapter. diff_diff's SyntheticControl is 8-50 s/fit and returns no interval,
    # so skipping it makes an SCMTools-interval-only sweep ~closed-form fast.
    scm_only: bool = False
    # Optional override for the SC placebo studentized RMSPE-floor fraction; None
    # uses the Placebo spec default. Set to sweep the lucky-fit denominator guard.
    sc_rmspe_floor: float | None = None
    # AR coefficient(s) for the SC/SDID factor DGPs: a float gives AR(1) (0 = iid
    # factor DGP; >0 = AR errors), a tuple gives AR(p), e.g. (0.6, 0.25, 0.1) for
    # the AR(3) robustness regime. dgps._make_factor_ar accepts either form.
    ar_rho: float | tuple[float, ...] = 0.0
    # Optional panel-size overrides (per family); None = the runner default.
    sc_units: int | None = None
    sdid_units: int | None = None
    # Panel length for the SC / SDID factor DGPs. Default to T = n_pre + n_post =
    # 24 (> 1/alpha = 20 at 95%) so the conformal moving-block p-value can reject
    # and returns a bounded CI; shorter panels leave conformal unbounded
    # (`inference/conformal.py`). DiD / Staggered set their own period counts.
    n_pre: int = 16
    n_post: int = 8


@dataclass
class FitRecord:
    package: str
    family: str
    estimator: str
    inference: str
    variant: str  # "effect" | "null"
    true_att: float
    att: float | None = None
    se: float | None = None
    ci_lo: float | None = None
    ci_hi: float | None = None
    p_value: float | None = None
    reject: bool | None = None
    seconds: float = 0.0
    error: str | None = None
    # Grid coordinates for the n_treated x n_donors x regime sweep. Stamped by the
    # runner after the adapter returns; None outside the grid sweep.
    regime: str | None = None
    n_treated: int | None = None
    n_donors: int | None = None


def _reject(
    p_value: float | None, ci_lo: float | None, ci_hi: float | None, alpha: float
) -> bool | None:
    if p_value is not None and p_value == p_value:  # not NaN
        return p_value < alpha
    if ci_lo is not None and ci_hi is not None and ci_lo == ci_lo and ci_hi == ci_hi:
        return not (ci_lo <= 0.0 <= ci_hi)
    return None


def _cl(alpha: float) -> float:
    return 1.0 - alpha


def _rec(panel: Panel, variant: str, pkg: str, est: str, inf: str) -> FitRecord:
    return FitRecord(
        package=pkg,
        family=panel.family,
        estimator=est,
        inference=inf,
        variant=variant,
        true_att=panel.true_att,
    )


# --------------------------------------------------------------------------- #
# SCMTools extraction helpers
# --------------------------------------------------------------------------- #
def _scm_from_comparison(
    model: SCMBase, label: str, cl: float
) -> tuple[float | None, float | None, float | None, float | None, float | None]:
    """Pull (att, lo, hi, se, p) for one engine label from inference_comparison."""
    comp = model.inference_comparison
    avg = comp[comp["effect"] == "Average Effect"]
    row = avg[avg["method"] == label]
    if row.empty:
        raise KeyError(f"label {label!r} not in {sorted(avg['method'].unique())}")
    r = row.iloc[0]

    def g(col: str) -> float | None:
        v = r[col]
        return None if v != v else float(v)

    return g("estimate"), g("ci_lower"), g("ci_upper"), g("se"), g("p_value")


def _scm_from_effects(
    model: DIDModel | StaggeredDIDModel, cl: float
) -> tuple[float | None, float | None, float | None, float | None, float | None]:
    """DID / Staggered: read the effects frame (no cis_for_main_effects).

    CI columns are named via ``ci_col(confidence_level, ...)`` whose exact
    formatting varies, so the "(Lower)"/"(Upper)" columns are matched by
    substring rather than by reconstructing the full label. When more than one
    column matches a token (e.g. a frame carrying CIs at several confidence
    levels) the match is disambiguated by ``cl``: the configured level's
    percentage must appear in exactly one of them; otherwise we raise rather
    than silently pick the first (which would feed the wrong bounds to coverage).
    """
    eff = model.result().effects.loc["Average Effect"]
    cl_pct = str(round(cl * 100.0))

    def g(col: str) -> float | None:
        if col not in eff.index:
            return None
        v = eff[col]
        return None if v is None or v != v else float(v)

    def g_sub(token: str) -> float | None:
        matches = [c for c in eff.index if token in str(c)]
        if not matches:
            return None
        if len(matches) > 1:
            cl_matches = [c for c in matches if cl_pct in str(c)]
            if len(cl_matches) != 1:
                raise ValueError(
                    f"ambiguous CI column for {token!r} at cl={cl}: {matches}"
                )
            matches = cl_matches
        v = eff[matches[0]]
        return None if v is None or v != v else float(v)

    return (
        g("Estimate"),
        g_sub("(Lower)"),
        g_sub("(Upper)"),
        g("SE"),
        g("p-value"),
    )


# --------------------------------------------------------------------------- #
# SCMTools adapters
# --------------------------------------------------------------------------- #
_SC_CLASSES = {
    "SCModel": SCModel,
    "RegularizedSCModel": RegularizedSCModel,
    "ASCModel": ASCModel,
}


def _sc_specs(
    cfg: BenchConfig,
) -> list[tuple[str, Placebo | Permutation | Conformal | Jackknife, str]]:
    g = cfg.grid_resolution
    floor = cfg.sc_rmspe_floor

    def _pl(ci_method: str) -> Placebo:
        # Pass the floor-frac override only when set (else use the spec default);
        # only the studentized placebo paths consume it.
        if floor is None:
            return Placebo(ci_method=ci_method, grid_resolution=g)
        return Placebo(
            ci_method=ci_method, grid_resolution=g, studentized_rmspe_floor_frac=floor
        )

    specs: list[tuple[str, Placebo | Permutation | Conformal | Jackknife, str]] = [
        ("placebo_clt", _pl("clt"), "placebo"),
        ("placebo_quantile", _pl("quantile"), "placebo[quantile]"),
        ("placebo_inversion", _pl("inversion"), "placebo[inversion]"),
        ("permutation", Permutation(grid_resolution=g), "permutation[inversion]"),
        ("conformal", Conformal(grid_resolution=g), "conformal"),
        ("jackknife", Jackknife(), "jackknife"),
    ]
    if cfg.sc_inference is not None:
        specs = [s for s in specs if s[0] in cfg.sc_inference]
    return specs


def _study(panel: Panel) -> StudyConfig:
    return StudyConfig(
        panel=panel.df,
        outcome_var=panel.outcome_var,
        unit_id_var=panel.unit_id_var,
        date_var=panel.date_var,
        treatment_var=panel.treatment_var,
        treatment_ds=panel.treatment_ds,
        zero_fill=True,
    )


def scm_sc_family(panel: Panel, variant: str, cfg: BenchConfig) -> list[FitRecord]:
    cl = _cl(cfg.alpha)
    out: list[FitRecord] = []
    for cls_name, cls in _SC_CLASSES.items():
        if cls_name not in cfg.sc_classes:
            continue
        for name, spec, label in _sc_specs(cfg):
            rec = _rec(panel, variant, "SCMTools", cls_name, name)
            t0 = time.perf_counter()
            try:
                kw = {
                    "inference": [spec],
                    "do_backdating": False,
                    "do_placebo_analysis": False,
                    "verbose": False,
                }
                if cls is not ASCModel:
                    kw["remove_outliers"] = False
                model = cls(**kw)
                model.fit(study=_study(panel))
                att, lo, hi, se, p = _scm_from_comparison(model, label, cl)
                rec.att, rec.ci_lo, rec.ci_hi, rec.se, rec.p_value = att, lo, hi, se, p
                rec.reject = _reject(p, lo, hi, cfg.alpha)
            except Exception as e:  # noqa: BLE001  (benchmark: capture, keep going)
                rec.error = f"{type(e).__name__}: {e}"
            rec.seconds = time.perf_counter() - t0
            out.append(rec)
    return out


def scm_sdid(panel: Panel, variant: str, cfg: BenchConfig) -> list[FitRecord]:
    cl = _cl(cfg.alpha)
    specs = [
        ("placebo", Placebo(), "placebo"),
        ("jackknife", Jackknife(), "jackknife"),
        ("bootstrap", Bootstrap(iterations=cfg.bootstrap_iterations), "bootstrap"),
    ]
    out: list[FitRecord] = []
    for name, spec, label in specs:
        rec = _rec(panel, variant, "SCMTools", "SDIDModel", name)
        t0 = time.perf_counter()
        try:
            model = SDIDModel(
                inference=[spec],
                do_backdating=False,
                do_placebo_analysis=False,
                verbose=False,
            )
            model.fit(study=_study(panel))
            att, lo, hi, se, p = _scm_from_comparison(model, label, cl)
            rec.att, rec.ci_lo, rec.ci_hi, rec.se, rec.p_value = att, lo, hi, se, p
            rec.reject = _reject(p, lo, hi, cfg.alpha)
        except Exception as e:  # noqa: BLE001
            rec.error = f"{type(e).__name__}: {e}"
        rec.seconds = time.perf_counter() - t0
        out.append(rec)
    return out


def scm_did(panel: Panel, variant: str, cfg: BenchConfig) -> list[FitRecord]:
    cl = _cl(cfg.alpha)
    rec = _rec(panel, variant, "SCMTools", "DIDModel", "clustered")
    t0 = time.perf_counter()
    try:
        model = DIDModel(clustered_std_errors=True, do_backdating=False, verbose=False)
        model.fit(study=_study(panel))
        att, lo, hi, se, p = _scm_from_effects(model, cl)
        rec.att, rec.ci_lo, rec.ci_hi, rec.se, rec.p_value = att, lo, hi, se, p
        rec.reject = _reject(p, lo, hi, cfg.alpha)
    except Exception as e:  # noqa: BLE001
        rec.error = f"{type(e).__name__}: {e}"
    rec.seconds = time.perf_counter() - t0
    return [rec]


def scm_staggered(panel: Panel, variant: str, cfg: BenchConfig) -> list[FitRecord]:
    cl = _cl(cfg.alpha)
    rec = _rec(panel, variant, "SCMTools", "StaggeredDIDModel", "unit_bootstrap")
    t0 = time.perf_counter()
    try:
        model = StaggeredDIDModel(
            bootstrap_iterations=cfg.bootstrap_iterations,
            verbose=False,
        )
        treatment_ds_var = panel.treatment_ds_var
        assert treatment_ds_var is not None  # set for staggered panels
        study = StaggeredStudyConfig(
            panel=panel.df,
            outcome_var=panel.outcome_var,
            unit_id_var=panel.unit_id_var,
            date_var=panel.date_var,
            treatment_ds_var=treatment_ds_var,
        )
        model.fit(study=study)
        att, lo, hi, se, p = _scm_from_effects(model, cl)
        rec.att, rec.ci_lo, rec.ci_hi, rec.se, rec.p_value = att, lo, hi, se, p
        rec.reject = _reject(p, lo, hi, cfg.alpha)
    except Exception as e:  # noqa: BLE001
        rec.error = f"{type(e).__name__}: {e}"
    rec.seconds = time.perf_counter() - t0
    return [rec]


# --------------------------------------------------------------------------- #
# diff_diff extraction + adapters
# --------------------------------------------------------------------------- #
def _dd_scalar(
    res: Any,
) -> tuple[float | None, float | None, float | None, float | None, float | None]:
    """(att, se, lo, hi, p) from a diff_diff result; conf_int is a 2-tuple."""

    def f(v: Any) -> float | None:
        try:
            v = float(v)
        except (TypeError, ValueError):
            return None
        return None if v != v else v

    ci = getattr(res, "conf_int", None)
    lo = hi = None
    if ci is not None:
        try:
            lo, hi = f(ci[0]), f(ci[1])
        except (TypeError, IndexError):
            lo = hi = None
    return (
        f(getattr(res, "att", None)),
        f(getattr(res, "se", None)),
        lo,
        hi,
        f(getattr(res, "p_value", None)),
    )


def dd_did(panel: Panel, variant: str, cfg: BenchConfig) -> list[FitRecord]:
    # (display name, vcov_type, cluster, inference)
    specs = [
        ("analytical_classical", "classical", None, "analytical"),
        ("analytical_hc1", "hc1", None, "analytical"),
        ("analytical_hc2", "hc2", None, "analytical"),
        ("analytical_hc2_bm", "hc2_bm", None, "analytical"),
        ("cluster_CR1", "hc1", panel.unit_id_var, "analytical"),
        ("cluster_CR2_bm", "hc2_bm", panel.unit_id_var, "analytical"),
        ("wild_bootstrap", "hc1", panel.unit_id_var, "wild_bootstrap"),
    ]
    # diff_diff's DifferenceInDifferences requires a binary post indicator, but the
    # factor / geo panels carry a continuous period index; derive a binary post
    # from the panel's declared post_periods when needed (SCMTools' DIDModel takes
    # the continuous index directly, so this only rebinds the diff_diff time arg).
    df = panel.df
    time_var = panel.dd_time
    if df[time_var].nunique() > 2:
        df = df.assign(_dd_post=df[time_var].isin(panel.post_periods).astype(int))
        time_var = "_dd_post"
    out: list[FitRecord] = []
    for name, vcov, cluster, inference in specs:
        rec = _rec(panel, variant, "diff_diff_fb", "DifferenceInDifferences", name)
        t0 = time.perf_counter()
        try:
            est = dd.DifferenceInDifferences(
                vcov_type=vcov,
                cluster=cluster,
                inference=inference,
                alpha=cfg.alpha,
                n_bootstrap=cfg.bootstrap_iterations,
                seed=0,
            )
            res = est.fit(
                df,
                outcome=panel.outcome_var,
                # unit-level block indicator (not the per-obs treated x post one),
                # so diff_diff forms the DiD interaction with `time` itself; the
                # per-obs treatment + binary post is rank-deficient (att = NaN).
                treatment=panel.treatment_var,
                time=time_var,
                unit=panel.unit_id_var,
            )
            att, se, lo, hi, p = _dd_scalar(res)
            rec.att, rec.se, rec.ci_lo, rec.ci_hi, rec.p_value = att, se, lo, hi, p
            rec.reject = _reject(p, lo, hi, cfg.alpha)
        except Exception as e:  # noqa: BLE001
            rec.error = f"{type(e).__name__}: {e}"
        rec.seconds = time.perf_counter() - t0
        out.append(rec)
    return out


def dd_sc(panel: Panel, variant: str, cfg: BenchConfig) -> list[FitRecord]:
    # diff_diff SyntheticControl: no analytical CI; inference via placebo permutation.
    rec = _rec(panel, variant, "diff_diff_fb", "SyntheticControl", "in_space_placebo")
    t0 = time.perf_counter()
    try:
        est = dd.SyntheticControl(alpha=cfg.alpha, seed=0)
        res = est.fit(
            panel.df,
            outcome=panel.outcome_var,
            treatment=panel.dd_treatment,
            unit=panel.unit_id_var,
            time=panel.dd_time,
            post_periods=panel.post_periods,
        )
        rec.att = float(res.att) if res.att == res.att else None
        res.in_space_placebo()
        p = getattr(res, "placebo_p_value", None)
        rec.p_value = float(p) if p is not None and p == p else None
        rec.reject = _reject(rec.p_value, None, None, cfg.alpha)
    except Exception as e:  # noqa: BLE001
        rec.error = f"{type(e).__name__}: {e}"
    rec.seconds = time.perf_counter() - t0
    return [rec]


def fit_dd_sdid(
    df: pd.DataFrame,
    *,
    outcome: str,
    treatment: str,
    unit: str,
    time: str,
    post_periods: list[int],
    alpha: float,
    variance_method: str = "placebo",
    n_bootstrap: int = 200,
    seed: int | None = None,
) -> tuple[float | None, float | None, float | None, float | None, float | None]:
    """(att, se, lo, hi, p) from diff-diff `SyntheticDiD`. `treatment` must be the
    unit-level (block) indicator, not the per-observation one."""
    est = dd.SyntheticDiD(
        variance_method=variance_method,
        alpha=alpha,
        n_bootstrap=n_bootstrap,
        seed=seed,
    )
    res = est.fit(
        df,
        outcome=outcome,
        treatment=treatment,
        unit=unit,
        time=time,
        post_periods=post_periods,
    )
    return _dd_scalar(res)


def dd_sdid(panel: Panel, variant: str, cfg: BenchConfig) -> list[FitRecord]:
    out: list[FitRecord] = []
    for vm in ("placebo", "bootstrap", "jackknife"):
        rec = _rec(panel, variant, "diff_diff_fb", "SyntheticDiD", vm)
        t0 = time.perf_counter()
        try:
            att, se, lo, hi, p = fit_dd_sdid(
                panel.df,
                outcome=panel.outcome_var,
                treatment=panel.treatment_var,
                unit=panel.unit_id_var,
                time=panel.dd_time,
                post_periods=panel.post_periods,
                alpha=cfg.alpha,
                variance_method=vm,
                n_bootstrap=cfg.bootstrap_iterations,
                seed=0,
            )
            rec.att, rec.se, rec.ci_lo, rec.ci_hi, rec.p_value = att, se, lo, hi, p
            rec.reject = _reject(p, lo, hi, cfg.alpha)
        except Exception as e:  # noqa: BLE001
            rec.error = f"{type(e).__name__}: {e}"
        rec.seconds = time.perf_counter() - t0
        out.append(rec)
    return out


def dd_staggered(panel: Panel, variant: str, cfg: BenchConfig) -> list[FitRecord]:
    specs = [
        ("analytical_classical", "classical", 0),
        ("analytical_hc1", "hc1", 0),
        ("analytical_hc2", "hc2", 0),
        ("analytical_hc2_bm", "hc2_bm", 0),
        ("bootstrap", "hc1", cfg.bootstrap_iterations),
    ]
    out: list[FitRecord] = []
    for name, vcov, nboot in specs:
        rec = _rec(panel, variant, "diff_diff_fb", "SunAbraham", name)
        t0 = time.perf_counter()
        try:
            est = dd.SunAbraham(
                vcov_type=vcov, n_bootstrap=nboot, alpha=cfg.alpha, seed=0
            )
            first_treat = panel.first_treat_col
            assert first_treat is not None  # set for staggered panels
            res = est.fit(
                panel.df,
                outcome=panel.outcome_var,
                unit=panel.unit_id_var,
                time=panel.dd_time,
                first_treat=first_treat,
            )
            att, se, lo, hi, p = _dd_scalar(res)
            rec.att, rec.se, rec.ci_lo, rec.ci_hi, rec.p_value = att, se, lo, hi, p
            rec.reject = _reject(p, lo, hi, cfg.alpha)
        except Exception as e:  # noqa: BLE001
            rec.error = f"{type(e).__name__}: {e}"
        rec.seconds = time.perf_counter() - t0
        out.append(rec)
    return out


# family -> (scmtools adapter, diff_diff adapter)
FAMILY_ADAPTERS = {
    "DiD": (scm_did, dd_did),
    "SC": (scm_sc_family, dd_sc),
    "SDID": (scm_sdid, dd_sdid),
    "Staggered": (scm_staggered, dd_staggered),
}
