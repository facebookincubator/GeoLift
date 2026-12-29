# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Score per-replication benchmark fits into ``cells.csv`` and ``metric_summaries.csv``.

    rescore RAW_DIR OUT_DIR

RAW_DIR holds one folder per suite of ``*.csv.gz`` files with one row per fit. OUT_DIR
gets the ``results/`` folder of each suite found (``FOLDERS``), each with its own two
files: ``no_library_designs`` for the suites on holdouts no library chose and
``library_designs/geox`` for ``geox_designed``, on the holdouts GeoX's walkthrough
design chose. Every suite and method is scored by one rule at its suite's alpha, 0.05,
or 0.10 for ``geox_designed``, which GeoX's design reads at 90%: a fit has an interval
when its estimate is present and both bounds are finite with the lower below the upper,
so a zero-width interval is none. ``size`` splits into ``false_lift_rate`` and
``false_drop_rate`` (intervals above and below 0 at no effect), and
``wrong_sign_rate`` counts the rejections on the side opposite the planted effect.
Every metric uses the fits with an interval;
``failure_rate`` is the share without one, and ``cell_failed`` flags a rate above 0.05.
MC SEs cluster by shop in Triple Whale and by replication elsewhere. Each fit is read at
its method's default interval only, one row per method and cell. Cells are keyed by the
planted effect, never by ``true_tau``, which varies by replication under heterogeneous
effects.
"""

from __future__ import annotations

import argparse
import glob
import gzip
import io
import logging
import math
import os
from collections.abc import Callable, Iterable

import numpy as np
import pandas as pd

from .method_vocab import ASC, ASC_NOINT, CV_METHODS, SC, SC_NOINT, SCMTOOLS_METHODS
from .metrics_core import rep_metrics

logger: logging.Logger = logging.getLogger(__name__)

ALPHA: float = 0.05
NOMINAL: float = 1 - ALPHA
# Suites read at another alpha: GeoX's walkthrough design reads its tests at 90%.
SUITE_ALPHA: dict[str, float] = {"geox_designed": 0.10}
# Adjusts a raw file's fits as read, before scoring (`score_file`'s `prepare`).
Prepare = Callable[[pd.DataFrame], pd.DataFrame]
# suite -> (cell keys besides effect and method, MC SE cluster)
SUITES: dict[str, tuple[list[str], str]] = {
    "canonical": (["scenario", "n_treated", "n_control"], "rep"),
    "geox_neutral": (["scenario"], "rep"),
    "tw_sim_v3_neutral": (["scenario"], "shop"),
    "geox_designed": (["scenario"], "rep"),
}
# results/ folder -> its suites, by who chose the holdout
FOLDERS: dict[str, tuple[str, ...]] = {
    "no_library_designs": (
        "canonical",
        "geox_neutral",
        "tw_sim_v3_neutral",
    ),
    "library_designs/geox": ("geox_designed",),
}
GROUP: dict[str, str] = {
    "S1": "S1_baseline",
    "S2": "S2_dependence",
    "S3": "S3_robustness",
    "S4": "S4_interference",
    "S5": "S5_heterogeneity",
    "S6": "S6_confounding",
}
USE: list[str] = [
    "scenario",
    "n_treated",
    "n_control",
    "effect",
    "method",
    "variant",
    "rep",
    "shop",
    "tau_hat",
    "lo",
    "hi",
    "se",
    "true_tau",
    "not_applicable",
    "engine",
    "ci_method",
]
# Columns a raw file must have.
REQUIRED: list[str] = ["method", "tau_hat", "lo", "hi", "se", "true_tau", "n_treated"]
Q: list[float] = [0.05, 0.25, 0.5, 0.75, 0.95]
CELL_COLUMNS: list[str] = [
    "suite",
    "group",
    "n_treated",
    "n_control",
    "effect",
    "method",
    "estimator",
    "inference",
    "family",
    "applicable",
    "na_reason",
    "cell_id",
    "n_reps",
    "n_fail",
    "failure_rate",
    "cell_failed",
    "point_output_rate",
    "interval_output_rate",
    "rmse",
    "mc_se_rmse",
    "interval_score",
    "mc_se_interval_score",
    "bias",
    "mc_se_bias",
    "variance",
    "coverage",
    "mc_se_coverage",
    "size",
    "power",
    "mc_se_reject",
    "false_lift_rate",
    "mc_se_false_lift",
    "false_drop_rate",
    "mc_se_false_drop",
    "wrong_sign_rate",
    "mc_se_wrong_sign",
    "mean_width",
    "se_over_sd",
    "mae",
] + [f"{m}_p{int(q * 100):02d}" for m in ("err", "width", "is") for q in Q]
METRICS: list[str] = [
    "rmse",
    "interval_score",
    "size",
    "false_lift_rate",
    "false_drop_rate",
    "coverage",
    "power",
    "wrong_sign_rate",
    "bias",
    "variance",
    "se_over_sd",
    "mean_width",
    "mae",
    "failure_rate",
]
GROUPINGS: dict[str, list[str]] = {
    "overall": [],
    "group": ["group"],
    "regime": ["regime"],
    "group_regime": ["group", "regime"],
    "shape": ["shape"],
    "effect": ["effect"],
}
ID: list[str] = ["suite", "family", "estimator", "method"]
SUMMARY_COLUMNS: list[str] = ID + [
    "grouping",
    "level",
    "metric",
    "failed_cells",
    "n_cells",
    "n_failed_cells",
    "n_reps",
    "mean",
    "min",
    "p10",
    "p25",
    "median",
    "p75",
    "p90",
    "max",
    "iqr",
    "worst",
    "worst_cell_id",
    "na_reason",
]


def suite_alpha(suite: str) -> float:
    return SUITE_ALPHA.get(suite, ALPHA)


def has_interval(t: pd.DataFrame) -> pd.Series:
    """Whether each fit has an interval: estimate present, both bounds finite and
    lower below upper."""
    ok = (
        t.tau_hat.notna()
        & t.lo.notna()
        & t.hi.notna()
        & np.isfinite(t.lo)
        & np.isfinite(t.hi)
    )
    return ok & (t.lo < t.hi)


def clustered_se(x: np.ndarray, cluster: np.ndarray) -> float | None:
    """MC SE of ``mean(x)`` with ``x`` summed within clusters; None below 2 fits."""
    n = len(x)
    if n < 2:
        return None
    m = x.mean()
    s = pd.Series(x - m).groupby(cluster).sum().to_numpy()
    return float(math.sqrt((s**2).sum()) / n)


def score_cell(t: pd.DataFrame, alpha: float, cluster: str) -> dict[str, object]:
    """One cell's metrics from its attempted fits (``tau_hat``, ``lo``, ``hi``, ``se``,
    ``true_tau`` and the ``cluster`` column), over the fits with an interval."""
    iv = t[has_interval(t)]
    n, k = len(t), len(iv)
    out: dict[str, object] = {
        "n": n,
        "n_point": int(t.tau_hat.notna().sum()),
        "n_interval": k,
        "point_output_rate": t.tau_hat.notna().mean() if n else np.nan,
        "interval_output_rate": k / n if n else np.nan,
        "failure_rate": 1 - k / n if n else np.nan,
    }
    if not k:
        return out
    tau, lo, hi, truth = (
        iv[c].to_numpy(float) for c in ("tau_hat", "lo", "hi", "true_tau")
    )
    cl = iv[cluster].to_numpy()
    rm = rep_metrics(
        tau.tolist(),
        lo.tolist(),
        hi.tolist(),
        [None if pd.isna(s) else float(s) for s in iv.se],
        truth.tolist(),
        alpha,
        n=k,
    )
    err = tau - truth
    mse = float((err**2).mean())
    isc = (hi - lo) + (2 / alpha) * (
        np.clip(lo - truth, 0, None) + np.clip(truth - hi, 0, None)
    )
    cover = ((lo <= truth) & (truth <= hi)).astype(float)
    reject = (~((lo <= 0) & (0 <= hi))).astype(float)
    lift, drop = lo > 0, hi < 0
    wrong = ((lift & (truth < 0)) | (drop & (truth > 0))).astype(float)
    se_mse = clustered_se(err**2, cl)
    out.update(
        rmse=math.sqrt(mse),
        mc_se_rmse=se_mse / (2 * math.sqrt(mse)) if se_mse and mse > 0 else None,
        bias=float(err.mean()),
        mc_se_bias=clustered_se(err, cl),
        variance=mse - float(err.mean()) ** 2,
        interval_score=float(isc.mean()),
        mc_se_interval_score=clustered_se(isc, cl),
        mean_width=rm.mean_width,
        se_over_sd=rm.se_over_sd,
        coverage=float(cover.mean()),
        mc_se_coverage=clustered_se(cover, cl),
        reject_rate=float(reject.mean()),
        mc_se_reject=clustered_se(reject, cl),
        lift_rate=float(lift.mean()),
        mc_se_lift=clustered_se(lift.astype(float), cl),
        drop_rate=float(drop.mean()),
        mc_se_drop=clustered_se(drop.astype(float), cl),
        wrong_sign_rate=float(wrong.mean()),
        mc_se_wrong_sign=clustered_se(wrong, cl),
    )
    return out


# `score_cell`'s directional rates -> the cells column, and whether it is kept at
# effect 0 (False: at every other effect)
_DIRECTIONAL: tuple[tuple[str, str, bool], ...] = (
    ("lift_rate", "false_lift_rate", True),
    ("mc_se_lift", "mc_se_false_lift", True),
    ("drop_rate", "false_drop_rate", True),
    ("mc_se_drop", "mc_se_false_drop", True),
    ("wrong_sign_rate", "wrong_sign_rate", False),
    ("mc_se_wrong_sign", "mc_se_wrong_sign", False),
)


def scorecard(
    raw: pd.DataFrame, keys: list[str], alpha: float, cluster: str
) -> pd.DataFrame:
    """One row per ``keys`` group (``keys`` include ``effect``): ``size`` is the
    rejection rate at effect 0, split into ``false_lift_rate`` and
    ``false_drop_rate``; ``power`` is the rejection rate at every other effect, and
    ``wrong_sign_rate`` the part of it on the side opposite the effect."""
    rows = []
    for k, t in raw.groupby(keys, sort=True, dropna=False):
        r = dict(zip(keys, k if isinstance(k, tuple) else (k,)))
        r.update(score_cell(t, alpha, cluster))
        null = r["effect"] == 0
        rate = r.pop("reject_rate", np.nan)
        r["size"], r["power"] = (rate, np.nan) if null else (np.nan, rate)
        for scored, column, at_null in _DIRECTIONAL:
            value = r.pop(scored, np.nan)
            r[column] = value if at_null == null else np.nan
        rows.append(r)
    return pd.DataFrame(rows)


def score_file(
    path: str,
    keys: list[str],
    cluster: str,
    alpha: float = ALPHA,
    prepare: Prepare | None = None,
) -> tuple[pd.DataFrame, pd.DataFrame]:
    """A raw file's scored cells at ``alpha`` with error, width and interval-score
    quantiles, and the cells whose every fit is not applicable, with the modal reason.
    ``prepare``, when given, adjusts the fits as read, before scoring."""
    where = f"{os.path.basename(os.path.dirname(path))} {path}"
    r = _read_raw(path, where)
    r = r[r.method != "DESIGN"].copy()  # failed holdout draws, not fits
    if r.empty:
        raise ValueError(f"{where}: only DESIGN rows, no fits")
    if prepare is not None:
        r = prepare(r)
    r["effect"] = r.effect.round(6)
    r = _default_fits(r, where)
    if r.empty:
        raise ValueError(f"{where}: no fit at its method's default interval")
    keys = keys + ["effect", "method"]
    if "not_applicable" not in r:
        r["not_applicable"] = np.nan
    na = r.not_applicable.notna()
    if na.all():
        raise ValueError(f"{where}: every fit is not applicable")
    sc = scorecard(r[~na], keys, alpha, cluster)
    iv = r[~na & has_interval(r)]
    err, width = iv.tau_hat - iv.true_tau, iv.hi - iv.lo
    isc = width + (2 / alpha) * (
        (iv.lo - iv.true_tau).clip(lower=0) + (iv.true_tau - iv.hi).clip(lower=0)
    )
    st = pd.DataFrame(
        {
            **{k: iv[k] for k in keys},
            "abs_err": err.abs(),
            "err": err,
            "width": width,
            "is": isc,
        }
    )
    g = st.groupby(keys, dropna=False)
    stats = g.abs_err.mean().rename("mae").to_frame()
    for col in ("err", "width", "is"):
        qs = g[col].quantile(np.array(Q)).unstack()
        qs.columns = [f"{col}_p{int(round(q * 100)):02d}" for q in qs.columns]
        stats = stats.join(qs)
    sc = sc.merge(stats.reset_index(), on=keys, how="left")
    if "n_treated" not in keys:  # neutral holdouts vary in size across fits
        shp = (
            r[~na]
            .groupby(keys, dropna=False)[["n_treated", "n_control"]]
            .agg(lambda x: x.iat[0] if x.nunique() == 1 else np.nan)
        )
        sc = sc.merge(shp.reset_index(), on=keys, how="left")
    nas = (
        r[na]
        .groupby(keys, dropna=False)
        .not_applicable.agg(lambda s: s.mode().iat[0])
        .rename("na_reason")
        .reset_index()
    )
    nas = nas.merge(sc[keys].assign(_s=1), on=keys, how="left")
    used = (
        r.groupby(keys, dropna=False)
        .inference.agg(lambda x: x.iat[0] if x.nunique() == 1 else "mixed")
        .reset_index()
    )
    sc = sc.merge(used, on=keys, how="left")
    nas = nas.merge(used, on=keys, how="left")
    return sc, nas[nas._s.isna()].drop(columns="_s")


def _read_raw(path: str, where: str) -> pd.DataFrame:
    """A raw file's ``USE`` columns; fails, naming ``where``, on a file that is not
    whole gzip, is empty, ends in a cut-off row or lacks a ``REQUIRED`` column."""
    try:
        with gzip.open(path, "rb") as f:
            data = f.read()
    except (OSError, EOFError) as error:  # gzip.BadGzipFile is an OSError
        raise ValueError(f"{where}: not a whole gzip file ({error})") from error
    if not data.strip():
        raise ValueError(f"{where}: empty file")
    if not data.endswith(b"\n"):
        raise ValueError(f"{where}: the last row is cut off")
    r = pd.read_csv(io.BytesIO(data), usecols=lambda c: c in USE, low_memory=False)
    missing = [c for c in REQUIRED if c not in r]
    if missing:
        raise ValueError(f"{where}: missing columns {missing}")
    if r.empty:
        raise ValueError(f"{where}: a header and no rows")
    return r


def _default_fits(r: pd.DataFrame, where: str = "") -> pd.DataFrame:
    """Each fit at its method's default interval, relabelled by estimator, with the
    interval it used in ``inference`` (empty for CV rows and outside tools). A fixed
    row run at its method's own routing has no label, so it gets that routing's."""
    est = r.method.str.split("[", regex=False).str[0]
    label = r.method.str.extract(r"\[(.*)\]", expand=False).fillna("")
    inf = pd.Series(
        [
            i or (_default_route(e, n) if e in SCMTOOLS_METHODS else "")
            for e, i, n in zip(est, label, r.n_treated)
        ],
        index=r.index,
    )
    keep = [
        e not in (SC_NOINT, ASC_NOINT) and (i == "" or i == _default_route(e, n))
        for e, i, n in zip(est, inf, r.n_treated)
    ]
    out = r[keep].assign(method=est[keep], inference=inf[keep])
    _check_routes(out, where)
    _check_one_label(out, label[keep], where)
    return out


def _check_routes(r: pd.DataFrame, where: str) -> None:
    """Fail when a fit's default interval, named in ``inference``, is not the engine
    it ran: the name must match the raw ``engine`` and ``ci_method`` wherever the fit
    has them. The raw records no frozen flag; the SDID family's multi-treated default
    is the frozen bootstrap by ``methods/_sdid_inference.py``
    ``default_inference_specs``."""
    if "engine" not in r or "ci_method" not in r:
        return
    named = r.inference != ""
    engine = r.inference.str.split("_").str[0]
    ci = r.inference.str.rsplit("_", n=1).str[-1]
    ran = named & r.engine.notna() & r.ci_method.notna()
    bad = ran & ((r.engine != engine) | (r.ci_method != ci))
    if bad.any():
        pairs = r.method + "[" + r.inference + "]: " + r.engine + "/" + r.ci_method
        raise ValueError(
            f"{where}: default intervals disagree with the raw engine and ci_method: "
            f"{pairs[bad].value_counts().to_dict()}"
        )


def _check_one_label(r: pd.DataFrame, label: pd.Series, where: str) -> None:
    """Fail when one method's fits in a cell and replication appear both labelled
    and unlabelled, which would count the fit twice."""
    labelled = label != ""
    both = set(r.method[labelled]) & set(r.method[~labelled])
    if not both:
        return
    ids = (
        [
            c
            for c in ("scenario", "n_treated", "n_control", "variant", "effect", "rep")
            if c in r
        ]
        + (["shop"] if "shop" in r else [])
        + ["method"]
    )
    t = r[r.method.isin(both)]
    lab = pd.MultiIndex.from_frame(t.loc[labelled, ids])
    unlab = pd.MultiIndex.from_frame(t.loc[~labelled, ids])
    if lab.isin(unlab).any():
        raise ValueError(
            f"{where}: {sorted(both)} fits appear both labelled and unlabelled"
        )


def _default_route(estimator: str, n_treated: object) -> str:
    return (
        "placebo_clt"
        if estimator in (SC, ASC) or n_treated == 1
        else "bootstrap_frozen_clt"
    )


def score_cells(
    raw_dir: str,
    suites: Iterable[str] | None = None,
    *,
    suite_keys: dict[str, tuple[list[str], str]] | None = None,
    group: dict[str, str] | None = None,
    prepare: dict[str, Prepare] | None = None,
) -> pd.DataFrame:
    """The cells of ``suites`` (default every suite), one row per suite, method and
    cell, each scored at its suite's alpha with each fit at its method's default
    interval: ``inference`` names the one its fits used, "mixed" for
    several, empty for CV rows and outside tools. A neutral-holdout cell pools
    holdouts of every size and carries ``n_treated`` and ``n_control`` only when all
    its fits share them. ``suite_keys``, ``group`` and ``prepare`` (a function per
    suite) default to ``SUITES``, ``GROUP`` and none."""
    suite_keys = SUITES if suite_keys is None else suite_keys
    group = GROUP if group is None else group
    prepare = prepare or {}
    parts = []
    wanted = suite_keys if suites is None else set(suites)
    for suite, (keys, cluster) in suite_keys.items():
        if suite not in wanted:
            continue
        pattern = os.path.join(glob.escape(raw_dir), glob.escape(suite), "*.csv.gz")
        for p in sorted(glob.glob(pattern)):
            sc, nas = score_file(
                p, keys, cluster, suite_alpha(suite), prepare.get(suite)
            )
            sc["applicable"], sc["na_reason"] = True, ""
            nas["applicable"] = False
            parts.append(pd.concat([sc, nas], ignore_index=True).assign(suite=suite))
    if not parts:
        raise SystemExit(f"no <suite>/*.csv.gz files under {raw_dir}")
    c = pd.concat(parts, ignore_index=True)
    c["group"] = c.scenario.map(group).fillna(c.scenario)
    c = c.rename(columns={"n": "n_reps"})
    c["n_fail"] = c.n_reps - c.n_interval
    c["cell_failed"] = c.failure_rate > 0.05
    c["estimator"] = c.method
    c["family"] = np.where(
        c.estimator.isin(SCMTOOLS_METHODS + CV_METHODS), "GeoLift", "external"
    )
    assert not c.duplicated(
        ["suite", "group", "n_treated", "n_control", "effect", "method"]
    ).any(), "more than one default row per cell"
    shape = (
        "/nt"
        + c.n_treated.astype("Int64").astype(str)
        + "_nc"
        + c.n_control.astype("Int64").astype(str)
    ).where(c.n_treated.notna(), "")
    c["cell_id"] = (
        c.suite
        + "/"
        + c.group.astype(str)
        + shape
        + "/eff"
        + c.effect.round(4).astype(str)
    )
    return c.reindex(columns=CELL_COLUMNS)


def _badness(metric: str, v: pd.Series) -> pd.Series:
    """Larger is worse; picks each group's worst cell."""
    if metric == "size":
        return v - (1 - NOMINAL)
    if metric in ("coverage", "power"):
        return -v
    if metric == "se_over_sd":
        return (v - 1).abs()
    if metric == "bias":
        return v.abs()
    return v


def _summarize(g: pd.DataFrame, metric: str) -> pd.Series:
    v = g[metric]
    q = v.quantile([0.1, 0.25, 0.5, 0.75, 0.9])
    w = g["bad"].idxmax()
    return pd.Series(
        {
            "n_cells": len(v),
            "n_reps": g["n_reps"].sum(),
            "mean": v.mean(),
            "min": v.min(),
            "p10": q[0.1],
            "p25": q[0.25],
            "median": q[0.5],
            "p75": q[0.75],
            "p90": q[0.9],
            "max": v.max(),
            "iqr": q[0.75] - q[0.25],
            "worst": v[w],
            "worst_cell_id": g.at[w, "cell_id"],
        }
    )


# Metrics summarized for each effect size apart in every grouping
_PER_EFFECT: tuple[str, ...] = ("power", "wrong_sign_rate")


def metric_summaries(d: pd.DataFrame) -> pd.DataFrame:
    """Across-cell statistics of each metric in ``cells.csv`` as read back from disk,
    by suite, method and grouping, with failed cells excluded and included."""
    d["cell_failed"] = d["cell_failed"].fillna(False).astype(bool)
    d["regime"] = (d["n_treated"] == 1).map({True: "single", False: "multi"})
    d["shape"] = (
        "nt"
        + d["n_treated"].astype("Int64").astype(str)
        + "_nc"
        + d["n_control"].astype("Int64").astype(str)
    ).where(d["n_treated"].notna())
    ok = d[d["applicable"]]
    rows = []
    for metric in METRICS:
        for policy in ("excluded", "included"):
            if metric == "failure_rate" and policy == "excluded":
                continue
            m = ok[ok[metric].notna() & ~(ok["cell_failed"] & (policy == "excluded"))]
            m = m.assign(bad=_badness(metric, m[metric]))
            for gname, keys in GROUPINGS.items():
                keys = keys + (
                    ["effect"] if metric in _PER_EFFECT and "effect" not in keys else []
                )
                sub = m.dropna(subset=keys)
                if sub.empty:
                    continue
                s = (
                    sub.groupby(ID + keys)
                    .apply(_summarize, metric=metric)
                    .reset_index()
                )
                s["level"] = (
                    s[keys].astype(str).agg("|".join, axis=1) if keys else "all"
                )
                s["grouping"], s["metric"], s["failed_cells"] = gname, metric, policy
                n_failed = (
                    ok[ok[metric].notna() & ok["cell_failed"]]
                    .dropna(subset=keys)
                    .groupby(ID + keys)
                    .size()
                    .rename("n_failed_cells")
                    .reset_index()
                )
                s = s.merge(n_failed, on=ID + keys, how="left").fillna(
                    {"n_failed_cells": 0}
                )
                rows.append(s.drop(columns=keys))
    res = pd.concat(rows, ignore_index=True)
    na = d[~d["applicable"]].groupby(ID)["na_reason"].agg(lambda r: r.mode().iat[0])
    na = na[~na.index.isin(ok.set_index(ID).index.unique())].reset_index()
    na = na.assign(
        grouping="overall", level="all", metric="all", failed_cells="n/a", n_cells=0
    )
    res = pd.concat([res, na], ignore_index=True).reindex(columns=SUMMARY_COLUMNS)
    res["n_cells"] = res["n_cells"].astype(int)
    return res


def write_folder(
    raw_dir: str,
    out_dir: str,
    suites: Iterable[str],
    *,
    suite_keys: dict[str, tuple[list[str], str]] | None = None,
    group: dict[str, str] | None = None,
    prepare: dict[str, Prepare] | None = None,
) -> None:
    """Write ``cells.csv`` and ``metric_summaries.csv`` for ``suites`` to ``out_dir``;
    the keyword arguments are ``score_cells``'s."""
    os.makedirs(out_dir, exist_ok=True)
    cells_path = os.path.join(out_dir, "cells.csv")
    score_cells(
        raw_dir, suites, suite_keys=suite_keys, group=group, prepare=prepare
    ).to_csv(cells_path, index=False)
    summaries = metric_summaries(pd.read_csv(cells_path))
    summaries.to_csv(os.path.join(out_dir, "metric_summaries.csv"), index=False)


def main() -> None:
    p = argparse.ArgumentParser(
        description="Score raw benchmark fits into cells, one results/ folder per "
        "holdout designer: "
        + "; ".join(f"{f}/ ({', '.join(s)})" for f, s in FOLDERS.items())
    )
    p.add_argument(
        "raw_dir",
        help="one folder of *.csv.gz fits per suite: " + ", ".join(SUITES),
    )
    p.add_argument(
        "out_dir",
        help="gets each folder with suites in raw_dir, with its cells.csv and "
        "metric_summaries.csv",
    )
    args = p.parse_args()
    unplaced = set(SUITES) - {s for suites in FOLDERS.values() for s in suites}
    if unplaced:
        raise SystemExit(f"suites in no results/ folder: {sorted(unplaced)}")
    unknown = sorted(
        d
        for d in os.listdir(args.raw_dir)
        if os.path.isdir(os.path.join(args.raw_dir, d)) and d not in SUITES
    )
    if unknown:
        logger.warning("ignoring folders that name no suite: %s", ", ".join(unknown))
    raw = glob.escape(args.raw_dir)
    found = [
        (folder, suites)
        for folder, suites in FOLDERS.items()
        if any(glob.glob(os.path.join(raw, glob.escape(s), "*.csv.gz")) for s in suites)
    ]
    if not found:
        raise SystemExit(f"no <suite>/*.csv.gz files under {args.raw_dir}")
    for folder, suites in found:
        write_folder(args.raw_dir, os.path.join(args.out_dir, folder), suites)


if __name__ == "__main__":
    main()
