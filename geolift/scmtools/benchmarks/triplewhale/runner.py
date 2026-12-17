# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Triple Whale benchmark: every method reads every shop's neutral holdout on GeoBench (version 3).

Each holdout is read on three 21-day test windows, each after 365 pre-period days, with the holdout's
test-window revenue multiplied by 1 - drop for every drop of `DROPS`. Writes `holdouts.csv`, one fits
file per shop (a later run fits only the methods it lacks), `raw/tw_sim_v3_neutral/neutral_holdouts.csv.gz`
(one row per shop, window, drop and method) and its `cells.csv`, scored by `rescore`, to `--out-dir`;
`--shard` runs write only the fits files, and one unsharded run then writes the rest:

    python -m geolift.scmtools.benchmarks.triplewhale.runner --out-dir OUT [--data shops.parquet]
"""

from __future__ import annotations

import argparse
import contextlib
import hashlib
import importlib.resources
import io
import logging
import math
import os
import subprocess
import tempfile
import time
import warnings
from collections.abc import Generator, Sequence
from typing import Any, cast

import numpy as np
import pandas as pd

from ...configs import StudyConfig
from ...methods.asc_model import ASCModel
from ...methods.gsdid_model import GSDIDModel
from ...methods.sc_model import SCModel
from ...methods.sdid_model import SDIDModel
from ...selection.cv.select import CVObjective, select_estimator_by_cv
from ...utils.parallel import single_threaded_blas
from .. import rescore
from ..dgps import Panel
from ..external.external_adapters import (
    _find_rscript,
    _r_env,
    causalpy_fit,
    EXTERNAL_FITTERS,
)
from ..parallel import parallel_reps
from . import geobench
from .geobench import DUR, PRE, TEST_OFFSETS

logger: logging.Logger = logging.getLogger(__name__)

SUITE = "tw_sim_v3_neutral"
SCENARIO = "neutral_holdouts"
CONFIDENCE = 0.95
N_STATES = 51
DROPS = (0.0, 0.01, 0.02, 0.03, 0.05, 0.075, 0.10, 0.15, 0.20, 0.30)
ESTIMATORS = ("SC", "ASC", "SDID", "SDID_noTW", "GSDID", "GSDID_noTW")
CV: dict[str, CVObjective] = {
    "CV_rolling": "rolling_origin",
    "CV_fission": "full_fission",
}
GEOLIFT_LEGACY = "GeoLift-Legacy"
# Raw rows come in a fixed order, because the cell scores' last bits depend on it: these
# method groups in turn, within each the shops by run order modulo `SHOP_GROUPS` and then
# by name, and each shop's methods in group order with their windows and drops in order.
ROW_GROUPS = (
    (*ESTIMATORS, GEOLIFT_LEGACY),
    tuple(CV),
    (
        "GoogleMM",
        "AzcausalASDID_jackknife",
        "AzcausalASDID_placebo",
        "AzcausalSDID_jackknife",
        "DiffDiffSDID_bootstrap",
        "DiffDiffSDID_placebo",
        "CausalImpact",
        "FectGsynth",
    ),
    ("AzcausalSDID_placebo", "CausalPy"),
    ("MeridianGeoX",),
)
SHOP_GROUPS = 5
METHODS = tuple(m for group in ROW_GROUPS for m in group)
EXTERNAL = {m for group in ROW_GROUPS[2:] for m in group}
# These report the treated group's summed effect, not the per-state mean.
SUMMING = {"GoogleMM", "CausalImpact", "MeridianGeoX"}
# Fitted at drop 0; the other drops shift its estimate and interval exactly.
LINEAR = {"ASC"}
SC_FAMILY = {"SC", "ASC", "SC_noInt", "ASC_noInt"}
CV_CANDIDATES = (
    "SC",
    "SC_noInt",
    "ASC",
    "ASC_noInt",
    "SDID",
    "SDID_noTW",
    "GSDID",
    "GSDID_noTW",
)
INFERENCE = {"placebo/clt": "placebo_clt", "bootstrap/clt": "bootstrap_frozen_clt"}
RAW_COLUMNS = [
    "scenario",
    "rep",
    "shop",
    "cutoff",
    "window",
    "effect",
    "method",
    "design_success",
    "assignment_hash",
    "n_treated",
    "n_control",
    "true_tau",
    "true_cf_mean",
    "tau_hat",
    "lo",
    "hi",
    "se",
    "engine",
    "ci_method",
    "df",
    "seconds",
    "pick",
    "extrapolated",
    "error",
    "not_applicable",
]
NO_REVENUE = "holdout has no pre-period or test-window revenue in this window"


def _model(name: str) -> SCModel | ASCModel | SDIDModel | GSDIDModel:
    kw = {
        "confidence_level": CONFIDENCE,
        "verbose": False,
        "print_weights": False,
        "do_backdating": False,
        "do_placebo_analysis": False,
    }
    cls = {"SC": SCModel, "ASC": ASCModel, "SDID": SDIDModel, "GSDID": GSDIDModel}[
        name.split("_")[0]
    ]
    if name.endswith("_noInt"):
        kw["fit_intercept"] = False
    if name.endswith("_noTW"):
        kw["use_time_weights"] = False
    return cls(**kw)


def _estimator_fit(
    wide: pd.DataFrame,
    treated: list[str],
    test_start: pd.Timestamp,
    method: str,
    seed: int,
) -> dict:
    stacked = cast(pd.Series, wide.rename_axis(index="ds", columns="geo").stack())
    long = stacked.rename("y").reset_index()
    long["treated"] = long["geo"].isin(treated).astype(int)

    def study(model: str) -> StudyConfig:
        return StudyConfig(
            panel=long,
            outcome_var="y",
            unit_id_var="geo",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=test_start,
            aggregation_method=(
                "mean" if model in SC_FAMILY and len(treated) > 1 else None
            ),
        )

    model, pick = method, ""
    if method in CV:
        candidates = CV_CANDIDATES if len(treated) == 1 else CV_CANDIDATES[4:]
        sel = select_estimator_by_cv(
            study("GSDID"),
            candidates=list(candidates),
            objective=CV[method],
            seed=seed,
            inference=[],
        )
        if sel.estimator is None:
            raise RuntimeError(f"CV produced no estimator: {sel.error}")
        model = pick = sel.estimator
    r = _model(model).fit(study=study(model)).result()
    lo, hi = r.ci
    return {
        "att": r.att,
        "lo": lo,
        "hi": hi,
        "se_raw": r.se,
        "df": r.degrees_of_freedom,
        "pick": pick,
        "engine": f"{r.method}/{r.ci_method}",
        "scale": float(len(treated) * DUR),
    }


def _external_fit(
    wide: pd.DataFrame,
    treated: list[str],
    test_start: pd.Timestamp,
    method: str,
    seed: int,
) -> dict:
    cols = list(wide.columns)
    n_t, n_u = len(wide.index), len(cols)
    pre = int((wide.index < test_start).sum())
    units, periods = np.repeat(np.arange(n_u), n_t), np.tile(np.arange(n_t), n_u)
    is_t = np.isin(units, [cols.index(c) for c in treated])
    df = pd.DataFrame(
        {
            "unit": units,
            "period": periods,
            "outcome": wide.to_numpy().T.reshape(-1),
            "treat": is_t.astype(int),
            "treated": (is_t & (periods >= pre)).astype(int),
            "date": np.tile(wide.index.to_numpy(), n_u),
        }
    )
    panel = Panel(
        family="TWsim",
        df=df,
        true_att=0.0,
        outcome_var="outcome",
        unit_id_var="unit",
        date_var="date",
        treatment_var="treat",
        treatment_ds=test_start,
        dd_treatment="treated",
        dd_time="period",
        post_periods=list(range(pre, n_t)),
    )
    alpha, seed = 1.0 - CONFIDENCE, seed % (2**31)
    if method == "CausalPy":
        res = causalpy_fit(panel, alpha, seed=seed, cores=1)
    else:
        res = EXTERNAL_FITTERS[method](panel, alpha, seed=seed)
    if res.error or res.att_level is None:
        raise RuntimeError(res.error or "no level effect")
    s = float(DUR if method in SUMMING else len(treated) * DUR)

    def mul(v: float | None) -> float | None:
        return None if v is None or not math.isfinite(v) else v * s

    return {
        "att": res.att_level * s,
        "lo": mul(res.ci_lower_level),
        "hi": mul(res.ci_upper_level),
        "se_raw": mul(res.se_level),
        "df": None,
        "pick": "",
        "engine": f"ext/{res.inference_status or ''}",
        "scale": 1.0,
    }


@contextlib.contextmanager
def _quiet() -> Generator[None, None, None]:
    previous = logging.root.manager.disable
    logging.disable(logging.WARNING)
    try:
        with warnings.catch_warnings(), contextlib.redirect_stdout(io.StringIO()):
            warnings.simplefilter("ignore")
            yield
    finally:
        logging.disable(previous)


def _window(
    wide: pd.DataFrame, key: str
) -> tuple[pd.DataFrame, list[str], np.ndarray, float]:
    """The window's states with pre-period revenue, the holdout states among them, the test-day
    mask and the holdout's undropped test-window total."""
    wide = wide.loc[:, wide.iloc[:PRE].sum() > 0]
    treated = [s for s in key.split(", ") if s in wide.columns]
    post = wide.index >= wide.index[PRE]
    y = float(wide.loc[post, treated].to_numpy().sum()) if treated else 0.0
    return wide, treated, post, y


def _fit(wide: pd.DataFrame, key: str, method: str, drop: float, seed: int) -> dict:
    """One readout of one window at one drop, as holdout totals over the test window."""
    wide, treated, post, y = _window(wide, key)
    t0 = time.time()
    try:
        if not treated or not y > 0:
            raise ValueError(NO_REVENUE)
        if drop:
            wide.loc[post, treated] = wide.loc[post, treated].to_numpy() * (1.0 - drop)
        fit = _external_fit if method in EXTERNAL else _estimator_fit
        with _quiet():
            r = fit(wide, treated, wide.index[PRE], method, seed)
        nan, scale = float("nan"), r["scale"]
        return {
            "att": r["att"] * scale,
            "lo": nan if r["lo"] is None else r["lo"] * scale,
            "hi": nan if r["hi"] is None else r["hi"] * scale,
            "se_raw": None if r["se_raw"] is None else r["se_raw"] * scale,
            "df": r["df"],
            "y": y,
            "pick": r["pick"],
            "engine": r["engine"],
            "error": None,
            "seconds": round(time.time() - t0, 3),
        }
    except Exception as e:  # noqa: BLE001  (a failed fit is a result: recorded with its error)
        return {
            "att": None,
            "lo": None,
            "hi": None,
            "se_raw": None,
            "df": None,
            "y": y,
            "pick": "",
            "engine": None,
            "error": f"{type(e).__name__}: {e}"[:300],
            "seconds": round(time.time() - t0, 3),
        }


def _geolift_legacy(windows: dict[int, pd.DataFrame], key: str) -> list[dict]:
    """GeoLift-Legacy on every window and drop of one holdout, in one R process. Its
    intervals come from unseeded permutations, so they vary from run to run."""
    specs = [(off, d) for off in TEST_OFFSETS for d in DROPS]
    frames, meta = [], []
    for i, (off, drop) in enumerate(specs):
        wide, treated, post, y = _window(windows[off].copy(), key)
        meta.append({"index": off, "drop": drop, "y": y})
        if not treated or not y > 0:
            continue
        if drop:
            wide.loc[post, treated] = wide.loc[post, treated].to_numpy() * (1.0 - drop)
        stacked = cast(
            pd.Series, wide.rename_axis(index="date", columns="location").stack()
        )
        f = stacked.rename("Y").reset_index()
        f["date"] = f["date"].dt.strftime("%Y-%m-%d")
        frames.append(f.assign(window=i))
    out: dict[int, dict[str, Any]] = {}
    failure = "RuntimeError: geolift_legacy.R wrote no row for this window"
    if frames:
        try:
            out = _geolift_legacy_r(frames, key)
        except (OSError, RuntimeError, ValueError) as e:
            failure = f"{type(e).__name__}: {e}"[:300]
    fitted = {int(f["window"].iat[0]) for f in frames}
    rows = []
    for i, m in enumerate(meta):
        r = out.get(i)
        att = lo = hi = None
        seconds = 0.0
        if r is None:
            err = failure if i in fitted else f"ValueError: {NO_REVENUE}"
        else:
            err = r["error"] if isinstance(r["error"], str) else None
            seconds = round(float(r["seconds"]), 3)
            finite = all(np.isfinite(r[k]) for k in ("incremental", "lower", "upper"))
            if err is None and finite:
                att, lo, hi = r["incremental"], r["lower"], r["upper"]
            elif err is None:
                err = "ValueError: GeoLift-Legacy returned no estimate or interval"
        rows.append(
            {
                **m,
                "att": att,
                "lo": lo,
                "hi": hi,
                "se_raw": None,
                "df": None,
                "pick": "",
                "engine": None if att is None else "geolift_r",
                "error": err,
                "seconds": seconds,
            }
        )
    return rows


def _geolift_legacy_r(
    frames: list[pd.DataFrame], key: str
) -> dict[int, dict[str, Any]]:
    """`geolift_legacy.R`'s row for each window in `frames`; raises when R cannot run."""
    rscript, reason = _find_rscript(("GeoLift",))
    if rscript is None:
        raise RuntimeError(reason)
    package = __package__
    assert package is not None
    script = importlib.resources.files(package).joinpath("geolift_legacy.R").read_text()
    with tempfile.TemporaryDirectory() as tmp:
        with open(f"{tmp}/geolift_legacy.R", "w") as fh:
            fh.write(script)
        pd.concat(frames, ignore_index=True)[
            ["window", "location", "date", "Y"]
        ].to_csv(f"{tmp}/w.csv", index=False)
        p = subprocess.run(
            [
                rscript,
                f"{tmp}/geolift_legacy.R",
                key.replace(", ", ","),
                f"{tmp}/w.csv",
                f"{tmp}/r.csv",
                str(1.0 - CONFIDENCE),
            ],
            capture_output=True,
            text=True,
            env=_r_env(),
        )
        if p.returncode:
            raise RuntimeError(f"geolift_legacy.R failed: {p.stderr[-500:]}")
        return {
            int(r["window"]): r for r in pd.read_csv(f"{tmp}/r.csv").to_dict("records")
        }


def _job(job: tuple) -> list[dict]:
    """One job's fit rows: a window and drop, an ASC window with its shifted drops, or every
    GeoLift-Legacy window of a holdout."""
    shop, key, method, off, drop, wide = job
    seed = int(hashlib.sha256(f"{shop}|{key}".encode()).hexdigest()[:8], 16)
    with single_threaded_blas():
        if method == GEOLIFT_LEGACY:
            rows = _geolift_legacy(wide, key)
        elif method in LINEAR:
            base = {"index": off, "drop": 0.0, **_fit(wide, key, method, 0.0, seed)}
            shifted = [
                dict(base, drop=d, extrapolated=True, seconds=0.0) for d in DROPS if d
            ]
            for row in shifted if base["error"] is None else ():
                for k in ("att", "lo", "hi"):
                    row[k] = base[k] - row["drop"] * base["y"]
            rows = [base, *shifted]
        else:
            rows = [{"index": off, "drop": drop, **_fit(wide, key, method, drop, seed)}]
    return [{"shop": shop, "method": method, "extrapolated": False, **r} for r in rows]


def jobs(
    panel: pd.DataFrame, holdout: dict[str, Any], methods: Sequence[str]
) -> list[tuple]:
    """Every fit job of one shop's holdout, each with the window data it reads."""
    cut = int(panel.index.get_loc(pd.Timestamp(holdout["cutoff"])))
    cols = [c for c in panel.columns if c not in (geobench.OUTAGE, "unknown")]
    windows = {
        off: panel.iloc[cut + off - PRE : cut + off + DUR][cols].astype(float)
        for off in TEST_OFFSETS
    }
    out: list[tuple] = []
    for m in methods:
        if m == GEOLIFT_LEGACY:
            out.append((holdout["shop"], holdout["states"], m, None, None, windows))
            continue
        for off in TEST_OFFSETS:
            for d in (0.0,) if m in LINEAR else DROPS:
                out.append(
                    (holdout["shop"], holdout["states"], m, off, d, windows[off].copy())
                )
    return out


def _label(method: str, engine: object, n_treated: int) -> str:
    if method not in ESTIMATORS:
        return method
    if not isinstance(engine, str):  # a failed fit takes its method's default inference
        engine = (
            "placebo/clt"
            if method in ("SC", "ASC") or n_treated == 1
            else "bootstrap/clt"
        )
    return f"{method}[{INFERENCE[engine]}]"


def raw_rows(fits: pd.DataFrame, holdout: dict[str, Any]) -> pd.DataFrame:
    """One shop's fit rows in the raw schema: estimates relative to the holdout's undropped
    test-window total `y`, effects as signed drops."""
    f = fits.copy()
    for c in ("att", "lo", "hi", "se_raw", "y", "df", "drop", "seconds"):
        f[c] = pd.to_numeric(f[c], errors="coerce")
    f = f[f.y > 0]
    nt = int(holdout["n_treated"])
    win = f["index"].astype(int)
    sym = f.engine.isin(INFERENCE)
    raw = pd.DataFrame(
        {
            "scenario": SCENARIO,
            "rep": f.shop.str.removeprefix("sim_").astype(int) * 3
            + win.map(TEST_OFFSETS.index),
            "shop": f.shop,
            "cutoff": holdout["cutoff"],
            "window": win,
            "effect": 0.0 - f["drop"].round(4),
            "method": [_label(m, e, nt) for m, e in zip(f.method, f.engine)],
            "design_success": True,
            "assignment_hash": holdout["assignment_hash"],
            "n_treated": nt,
            "n_control": N_STATES - nt,
            "true_tau": 0.0 - f["drop"],
            "true_cf_mean": f.y / (nt * DUR),
            "tau_hat": f.att / f.y,
            "lo": f.lo / f.y,
            "hi": f.hi / f.y,
            "se": (f.se_raw / f.y).where(sym),
            "engine": f.engine.str.split("/").str[0],
            "ci_method": f.engine.str.split("/").str[1],
            "df": f["df"],
            "seconds": f.seconds,
            "pick": f["pick"]
            .where(f.method.str.startswith("CV_"))
            .map(lambda v: f"CV[{v}]" if isinstance(v, str) and v else None),
            "extrapolated": f.extrapolated.astype(bool),
            "error": f.error,
            "not_applicable": None,
        },
        columns=RAW_COLUMNS,
    )
    return raw.reset_index(drop=True)


def _estimator(labels: pd.Series) -> pd.Series:
    return labels.str.split("[", regex=False).str[0]


def _missing(path: str, methods: Sequence[str]) -> list[str]:
    """The `methods` a shop's fits file does not hold yet."""
    if not os.path.exists(path):
        return list(methods)
    have = set(_estimator(pd.read_parquet(path, columns=["method"]).method))
    return [m for m in methods if m not in have]


def _save(rows: pd.DataFrame, path: str) -> None:
    """Adds a shop's new rows to its fits file, in `METHODS` order."""
    if os.path.exists(path):
        rows = pd.concat([pd.read_parquet(path), rows], ignore_index=True)
    rank = _estimator(rows.method).map(METHODS.index)
    rows.iloc[np.argsort(rank.to_numpy(), kind="stable")].to_parquet(
        f"{path}.tmp", index=False
    )
    os.replace(f"{path}.tmp", path)


def _ordered(raw: pd.DataFrame, order: dict[str, int]) -> pd.DataFrame:
    """`raw` in the order `ROW_GROUPS` describes; `order` maps each shop to its run order.
    Rows of one shop and method group keep their order."""
    group = {m: g for g, methods in enumerate(ROW_GROUPS) for m in methods}
    g = _estimator(raw.method).map(group).to_numpy()
    shop_rank, names = pd.factorize(raw.shop, sort=True)
    residue = raw.shop.map(order).to_numpy() % SHOP_GROUPS
    key = (g * SHOP_GROUPS + residue) * len(names) + shop_rank
    return raw.iloc[np.argsort(key, kind="stable")].reset_index(drop=True)


def run(
    out_dir: str,
    data: str | None,
    methods: Sequence[str],
    limit: int,
    shard: str,
    workers: int,
    batch: int,
) -> pd.DataFrame:
    """Read the selected shops (run order, `limit` first, then shard `i/n` by position)
    and return their raw rows. Each shop is fitted only with the `methods` its file in
    `out_dir/shops/` does not hold yet. An unsharded run also writes the raw file and
    `cells.csv`, so after shards run, one unsharded run gathers them without fitting."""
    panels = geobench.load_panels(geobench.fetch("shops.parquet", data))
    slot_rows = geobench.slots(panels)
    hold = geobench.holdouts(panels, slot_rows)
    os.makedirs(f"{out_dir}/shops", exist_ok=True)
    hold.to_csv(f"{out_dir}/holdouts.csv.{os.getpid()}", index=False)
    os.replace(f"{out_dir}/holdouts.csv.{os.getpid()}", f"{out_dir}/holdouts.csv")
    i, n = map(int, shard.split("/"))
    selected = (hold.head(limit) if limit else hold).iloc[i::n]
    todo = []
    for h in selected.to_dict("records"):
        missing = _missing(f"{out_dir}/shops/{h['shop']}.parquet", methods)
        if missing:
            todo.append((h, missing))
    for start in range(0, len(todo), batch):
        part = todo[start : start + batch]
        work = [j for h, missing in part for j in jobs(panels[h["shop"]], h, missing)]
        # By window and drop, so each chunk of the pool mixes cheap and costly methods.
        work.sort(key=lambda j: (j[3] or 0, j[4] or 0))
        done = parallel_reps(work, _job, workers)
        for h, _ in part:
            fits = pd.DataFrame(
                [r for rows, j in zip(done, work) if j[0] == h["shop"] for r in rows]
            )
            _save(raw_rows(fits, h), f"{out_dir}/shops/{h['shop']}.parquet")
        logger.info("%d of %d shops done", start + len(part), len(todo))
    raw = pd.concat(
        [pd.read_parquet(f"{out_dir}/shops/{s}.parquet") for s in selected.shop],
        ignore_index=True,
    )
    raw = _ordered(
        raw[_estimator(raw.method).isin(methods)],
        dict(zip(slot_rows.shop, slot_rows.order)),
    )
    if n == 1:
        os.makedirs(f"{out_dir}/raw/{SUITE}", exist_ok=True)
        raw.to_csv(f"{out_dir}/raw/{SUITE}/{SCENARIO}.csv.gz", index=False)
        cells = rescore.score_cells(f"{out_dir}/raw")
        cells.to_csv(f"{out_dir}/cells.csv", index=False)
    return raw


def main(argv: Sequence[str] | None = None) -> None:
    ap = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    ap.add_argument("--out-dir", required=True)
    ap.add_argument(
        "--data",
        default=None,
        help="a local shops.parquet instead of the release download",
    )
    ap.add_argument("--methods", default=",".join(METHODS))
    ap.add_argument(
        "--limit", type=int, default=0, help="the first K shops in run order only"
    )
    ap.add_argument(
        "--shard", default="0/1", help="I/N: every Nth selected shop from the Ith"
    )
    ap.add_argument("--workers", type=int, default=os.cpu_count() or 1)
    ap.add_argument(
        "--batch", type=int, default=8, help="shops whose jobs share one pool"
    )
    a = ap.parse_args(argv)
    methods = a.methods.split(",")
    unknown = set(methods) - set(METHODS)
    if unknown:
        ap.error(f"unknown methods {sorted(unknown)}; choose from {', '.join(METHODS)}")
    logging.basicConfig(level=logging.INFO, format="%(asctime)s %(message)s")
    raw = run(a.out_dir, a.data, methods, a.limit, a.shard, a.workers, a.batch)
    logger.info("%d raw rows from %s", len(raw), a.out_dir)


if __name__ == "__main__":
    main()
