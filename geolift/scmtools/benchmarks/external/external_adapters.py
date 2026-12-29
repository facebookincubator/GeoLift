# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
#
# Adapters that run outside geo-experiment libraries on a benchmark `Panel` and
# return each library's estimate in one shape, `ExtResult`. Every adapter gives the
# effect and its interval in outcome units; the runners divide those by the
# panel's true counterfactual mean (`true_cf_mean`) and score the result against
# the pooled lift (`true_tau`). A library's own percent lift, taken over its own
# counterfactual, is kept beside them for reference and never scored.
# GeoLift-Legacy, CausalImpact and fect run as our R scripts under `r/`; the other
# libraries run in this process.

from __future__ import annotations

import datetime
import functools
import importlib.resources
import importlib.util
import json
import logging
import os
import re
import shutil
import statistics
import subprocess
import tempfile
import time
import types
import warnings
from collections.abc import Collection
from dataclasses import dataclass, replace
from typing import Any, cast, Protocol, TYPE_CHECKING

import numpy as np
import pandas as pd

if TYPE_CHECKING:
    import arviz as az_mod
    import xarray as xr
    from causalpy import SyntheticControl
    from causalpy.pymc_models import WeightedSumFitter
    from matched_markets.methodology.tbr import TBR

    from ..dgps import Panel

    class _CausalPy09Fit(Protocol):
        @property
        def model(self) -> WeightedSumFitter: ...

        @property
        def post_design(self) -> xr.Dataset: ...


_R_SUBPROC_TIMEOUT = 600  # per-fit ceiling (s); a hung R fit records an error
_PACKAGE = __name__.rpartition(".")[0]  # this module's package (`__package__`)

AZCAUSAL_ASDID_ENV = "AZCAUSAL_ASDID_PATH"
_azcausal_asdid: types.ModuleType | None = None


def _load_azcausal_asdid() -> types.ModuleType:
    """Load the user's azcausal `standalone/asdid.py` by file path, once per process."""
    global _azcausal_asdid
    path = os.environ.get(AZCAUSAL_ASDID_ENV)
    if not path:
        raise FileNotFoundError(
            f"set {AZCAUSAL_ASDID_ENV} to a downloaded azcausal standalone/asdid.py"
        )
    if _azcausal_asdid is not None and _azcausal_asdid.__file__ == path:
        return _azcausal_asdid
    spec = importlib.util.spec_from_file_location("_azcausal_asdid_snapshot", path)
    if spec is None or spec.loader is None:
        raise ImportError(f"cannot load {path}")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    _azcausal_asdid = module
    return module


# Packages each of our R wrappers loads.
_R_PACKAGES: dict[str, tuple[str, ...]] = {
    "run_geolift.R": ("GeoLift", "jsonlite"),
    "run_causalimpact.R": ("CausalImpact", "zoo", "jsonlite"),
    "run_fect.R": ("fect", "jsonlite"),
}

logger: logging.Logger = logging.getLogger(__name__)


@dataclass
class ExtResult:
    """What one outside library returned for one panel.

    The `*_level` fields are in outcome units, as the library reports them. For the
    libraries that pool the treated geos by summing them (CausalImpact, GoogleMM,
    MeridianGeoX) they are totals over the treated geos, and the runners divide by
    the treated count. `att_pct`, `ci_lo` and `ci_hi` are the library's own lift
    over its own counterfactual, for reference only. A failed fit sets `error`.
    The `inference_*`, `warning_valid_placebo_count`, `assignment_applicability`
    and `point_equivalence_status` fields are filled by `meridian_geox_fit` only.
    `seconds` is the fit's wall time.
    """

    att_pct: float | None = None
    ci_lo: float | None = None
    ci_hi: float | None = None
    att_level: float | None = None
    ci_lower_level: float | None = None
    ci_upper_level: float | None = None
    se_level: float | None = None
    error: str | None = None
    inference_status: str | None = None
    inference_error: str | None = None
    inference_warning: str | None = None
    warning_valid_placebo_count: int | None = None
    assignment_applicability: str | None = None
    point_equivalence_status: str | None = None
    seconds: float = 0.0


def _treated_ids(panel: Panel) -> list[int]:
    """The ids of the units marked treated, as sorted integers."""
    frame = panel.df
    is_treated = frame[panel.treatment_var] == 1
    return sorted(map(int, frame.loc[is_treated, panel.unit_id_var].unique()))


def _timing(panel: Panel) -> tuple[int, int]:
    """The first and last post-period days, counted from 1.

    A `Panel` counts periods from 0, while our R scripts and the day indexes built
    in this module count days from 1.
    """
    post = panel.post_periods
    if not post:
        raise ValueError("panel has no post_periods")
    first, last = min(post), max(post)
    return first + 1, last + 1


# --------------------------------------------------------------------------- #
# R libraries (GeoLift-Legacy, CausalImpact, fect), each run by one of our R scripts
# --------------------------------------------------------------------------- #
def _wrapper_exists(name: str) -> bool:
    """Whether the R wrapper ships with this copy of the package."""
    return importlib.resources.files(_PACKAGE).joinpath("r", name).is_file()


def _wrapper_text(name: str) -> str:
    """Read one of our R wrappers (packaged as a resource under r/)."""
    return importlib.resources.files(_PACKAGE).joinpath("r", name).read_text()


def _r_env() -> dict[str, str]:
    """The environment for an R subprocess: this process's, with R's BLAS and
    OpenMP held to one thread, since the runners already spread replications
    over the cores."""
    return {**os.environ, "OMP_NUM_THREADS": "1", "OPENBLAS_NUM_THREADS": "1"}


@functools.cache
def _find_rscript(packages: tuple[str, ...]) -> tuple[str | None, str]:
    """The first `Rscript` that loads `packages`, or None and the reason.

    Tries `GEOLIFT_RSCRIPT` alone when set, else every `Rscript` on PATH in order
    (found with `shutil.which`, so Windows' `Rscript.exe` counts too),
    so a host whose first R lacks the packages falls through to one that has
    them. Packages resolve through R's own library paths. Cached per process,
    so a run probes once rather than before every fit."""
    if override := os.environ.get("GEOLIFT_RSCRIPT"):
        candidates = [override]
    else:
        found = (shutil.which("Rscript", path=d) for d in os.get_exec_path())
        candidates = list(dict.fromkeys(p for p in found if p is not None))
    names = ", ".join(f'"{p}"' for p in packages)
    loads = f"sapply(c({names}), requireNamespace, quietly = TRUE)"
    check = f"quit(status = as.integer(!all({loads})))"
    for rscript in candidates:
        try:
            probe = subprocess.run(
                [rscript, "-e", check], capture_output=True, env=_r_env(), timeout=120
            )
        except (OSError, subprocess.TimeoutExpired):
            continue
        if probe.returncode == 0:
            return rscript, ""
    tried = ", ".join(candidates) or "no Rscript on PATH"
    reason = (
        f"no R loads {', '.join(packages)} (tried: {tried}); install them in R "
        '(GeoLift via remotes::install_github("facebookincubator/GeoLift-Legacy"), the '
        "rest from CRAN) or point GEOLIFT_RSCRIPT at an R that has them, then "
        "restart Python (the lookup runs once per process)"
    )
    logger.warning(reason)
    return None, reason


def _run_r_tool(
    wrapper_name: str, panel_csv: pd.DataFrame, extra_args: list[str]
) -> ExtResult:
    """Run one of our R scripts on a panel and read back the JSON it writes.

    `panel_csv` already has the columns the script reads. The panel, a copy of the
    script and its result live in a fresh temporary directory, removed afterwards.
    A script that exits nonzero, writes no result, or reports an outcome other than
    "fitted" gives an `ExtResult` with only `error` and `seconds` set, as does a
    run longer than `_R_SUBPROC_TIMEOUT` seconds. A result that is not JSON raises
    `json.JSONDecodeError`.
    """
    rscript, reason = _find_rscript(_R_PACKAGES[wrapper_name])
    if rscript is None:
        return ExtResult(error=reason)
    if not _wrapper_exists(wrapper_name):
        return ExtResult(error=f"{wrapper_name} is not distributed with this package")
    start = time.perf_counter()
    workdir = tempfile.mkdtemp(prefix="geolift_r_")
    data_path = os.path.join(workdir, "panel.csv")
    result_path = os.path.join(workdir, "result.json")
    script_path = os.path.join(workdir, wrapper_name)
    try:
        panel_csv.to_csv(data_path, index=False)
        with open(script_path, "w") as script:
            script.write(_wrapper_text(wrapper_name))
        command = [rscript, script_path, "--panel", data_path]
        command += ["--result", result_path, *extra_args]
        proc = subprocess.run(
            command,
            capture_output=True,
            text=True,
            env=_r_env(),
            timeout=_R_SUBPROC_TIMEOUT,
        )
        elapsed = time.perf_counter() - start
        if proc.returncode != 0 or not os.path.exists(result_path):
            output = (proc.stderr or proc.stdout or "").strip()
            return ExtResult(
                error=f"Rscript rc={proc.returncode}: {output[-300:]}", seconds=elapsed
            )
        with open(result_path) as result:
            payload = json.load(result)
        return _r_payload_result(payload, elapsed)
    except subprocess.TimeoutExpired:
        return ExtResult(
            error="R subprocess timeout", seconds=time.perf_counter() - start
        )
    finally:
        _remove_r_workdir(workdir, (data_path, result_path, script_path))


def _r_payload_result(payload: dict[str, Any], seconds: float) -> ExtResult:
    """An `ExtResult` from the JSON one of our R scripts wrote."""
    if payload.get("outcome") != "fitted":
        return ExtResult(error=payload.get("failure") or "R error", seconds=seconds)

    def number(key: str) -> float | None:
        return _f(payload.get(key))

    return ExtResult(
        att_pct=number("lift"),
        ci_lo=number("lift_lower"),
        ci_hi=number("lift_upper"),
        att_level=number("effect"),
        ci_lower_level=number("effect_lower"),
        ci_upper_level=number("effect_upper"),
        se_level=number("effect_se"),
        seconds=seconds,
    )


def _remove_r_workdir(workdir: str, files: tuple[str, ...]) -> None:
    """Delete the files `_run_r_tool` put in `workdir`, then the directory."""
    for path in files:
        if os.path.exists(path):
            os.unlink(path)
    if os.path.isdir(workdir):
        os.rmdir(workdir)


def _f(v: float | int | str | None) -> float | None:
    if v is None:
        return None
    try:
        f = float(v)
    except (TypeError, ValueError):
        return None
    return None if f != f else f  # drop NaN


def _long_panel(panel: Panel, names: tuple[str, str, str]) -> pd.DataFrame:
    """A copy of the panel's unit, date and outcome columns, renamed to `names`."""
    frame = panel.df[[panel.unit_id_var, panel.date_var, panel.outcome_var]].copy()
    frame.columns = list(names)
    return frame


def _r_common_args(panel: Panel, alpha: float) -> list[str]:
    """The flags our GeoLift-Legacy and CausalImpact scripts share: the treated
    locations, the treatment window in 1-based days, and alpha."""
    first, last = _timing(panel)
    locations = ",".join(map(str, _treated_ids(panel)))
    return [
        "--treated",
        locations,
        "--first-day",
        str(first),
        "--last-day",
        str(last),
        "--alpha",
        str(alpha),
    ]


def geolift_legacy_fit(
    panel: Panel, alpha: float, *, seed: int | None = None
) -> ExtResult:
    """GeoLift-Legacy, the R package `GeoLift`, run by `r/run_geolift.R`.

    `GeoLift()` keeps its documented defaults (`model = "none"`, so no outcome
    model augments the synthetic control; `fixed_effects = TRUE`; conformal
    inference with `conformal_type = "iid"`; `stat_test = "Total"`), except that
    `alpha` is the run's and confidence intervals are requested. GeoLift pools the
    treated locations into one test group itself, so any treated count runs
    unchanged. R receives the panel as `location`, `date` (yyyy-mm-dd) and `Y`.
    `seed` is unused; it keeps the signature every adapter shares.
    """
    frame = _long_panel(panel, ("location", "date", "Y"))
    frame["date"] = pd.to_datetime(frame["date"]).dt.strftime("%Y-%m-%d")
    return _run_r_tool("run_geolift.R", frame, _r_common_args(panel, alpha))


def causalimpact_fit(
    panel: Panel, alpha: float, *, niter: int = 1000, seed: int | None = None
) -> ExtResult:
    """CausalImpact, the R package's Bayesian structural time-series model, run by
    `r/run_causalimpact.R`.

    CausalImpact models one response series, so the script sums the treated geos
    into the response and passes every other geo as a covariate, which the model
    selects among with its spike-and-slab prior. It runs `niter` MCMC draws (1000,
    the package default) with `nseasons = 1` (no seasonal component, the default)
    at the run's `alpha`. R receives the panel as `geo`, a 1-based day number
    `date`, and `Y`. `seed`, when given, sets R's random seed just before sampling,
    so a fit repeats exactly.
    """
    frame = _long_panel(panel, ("geo", "date", "Y"))
    frame["date"] = pd.to_datetime(frame["date"]).rank(method="dense").astype(int)
    args = _r_common_args(panel, alpha)
    args += ["--seasons", "1", "--mcmc-draws", str(niter)]
    if seed is not None:
        args += ["--seed", str(seed)]
    return _run_r_tool("run_causalimpact.R", frame, args)


def fect_fit(
    panel: Panel, alpha: float, *, nboots: int = 200, seed: int | None = None
) -> ExtResult:
    """fect as generalized SC, R subprocess: `method="gsynth"`, unit fixed effects,
    the factor count chosen by 5-fold CV over 0..5, and parametric-bootstrap
    inference (`nboots` draws) at `alpha`. Fits each treated unit natively, so the
    ATT is the per-unit mean at any treated count. `seed` seeds the bootstrap."""
    df = panel.df
    fe = df[[panel.unit_id_var, panel.outcome_var]].copy()
    fe.columns = ["id", "Y"]
    # Integer day index (1-based), the same convention as `_timing`.
    fe["time"] = pd.to_datetime(df[panel.date_var]).rank(method="dense").astype(int)
    t_start, _ = _timing(panel)
    treated = df[panel.treatment_var].to_numpy() == 1
    fe["D"] = (treated & (fe["time"].to_numpy() >= t_start)).astype(int)
    args = ["--alpha", str(alpha), "--nboots", str(nboots)]
    if seed is not None:
        args += ["--seed", str(seed)]
    return _run_r_tool("run_fect.R", fe[["id", "time", "Y", "D"]], args)


# --------------------------------------------------------------------------- #
# Python tools (diff-diff SDID, CausalPy, Google MM, Meridian GeoX), in-process
# --------------------------------------------------------------------------- #
def diff_diff_sdid_fit(
    panel: Panel,
    alpha: float,
    *,
    variance_method: str = "placebo",
    seed: int | None = None,
) -> ExtResult:
    """diff-diff `SyntheticDiD` through the shared `adapters.fit_dd_sdid`, the only
    diff-diff estimator the benchmarks compare: its SC is far too slow and its DiD
    and SunAbraham are not synthetic-control rows. Every setting stays at the
    package default except `variance_method` (`placebo`, diff-diff's default, or
    `bootstrap`, the paper's pairs bootstrap and R `synthdid`'s default). Native
    multi-treated; `att` is the per-unit mean. `seed` seeds the variance draws."""
    # diff-diff is optional, so the module imports without it.
    from ..adapters import fit_dd_sdid  # noqa: PLC0415

    t0 = time.perf_counter()
    df = panel.df
    data = df[[panel.unit_id_var, panel.outcome_var, panel.treatment_var]].copy()
    # 0-indexed period over the sorted dates, the index `post_periods` uses.
    data["_period"] = df[panel.date_var].rank(method="dense").astype(int) - 1
    try:
        att, se, lo, hi, _ = fit_dd_sdid(
            data,
            outcome=panel.outcome_var,
            treatment=panel.treatment_var,
            unit=panel.unit_id_var,
            time="_period",
            post_periods=list(panel.post_periods),
            alpha=alpha,
            variance_method=variance_method,
            seed=seed,
        )
    except Exception as e:  # noqa: BLE001  (benchmark: record + continue)
        return ExtResult(
            error=f"diff_diff_sdid: {type(e).__name__}: {e}",
            seconds=time.perf_counter() - t0,
        )
    if att is None:
        return ExtResult(
            error="diff_diff_sdid: no point estimate", seconds=time.perf_counter() - t0
        )
    post = data["_period"].isin(panel.post_periods) & (data[panel.treatment_var] == 1)
    cf = float(data.loc[post, panel.outcome_var].mean()) - att

    def rel(v: float | None) -> float | None:
        return None if v is None or not np.isfinite(cf) or cf == 0 else v / cf

    return ExtResult(
        att_pct=rel(att),
        ci_lo=rel(lo),
        ci_hi=rel(hi),
        att_level=att,
        ci_lower_level=lo,
        ci_upper_level=hi,
        se_level=se,
        seconds=time.perf_counter() - t0,
    )


def _azcausal_asdid_estimate(
    asdid: types.ModuleType,
    y: np.ndarray,
    n_pre: int,
    treat: np.ndarray,
    *,
    variance: str,
    alpha: float,
    n_placebo: int,
    seed: int,
) -> tuple[float, float]:
    """(att, se) from one `asdid` fit and the snapshot's own SE for `variance`."""
    att, lambd, omega, donors = asdid.asdid(y, n_pre, treat)
    if variance == "jackknife":
        se = asdid.se_jackknife(y[None], n_pre, treat, lambd, omega, donors)[0]
    else:
        se = asdid.se_placebo(
            asdid.asdid,
            y,
            n_pre,
            treat,
            n_placebo=n_placebo,
            conf=100 * (1 - alpha),
            seed=seed,
        )
    return float(att[0]), float(se)


def azcausal_asdid_fit(
    panel: Panel,
    alpha: float,
    *,
    variance: str = "placebo",
    n_placebo: int = 200,
    seed: int | None = None,
) -> ExtResult:
    """azcausal's ASDID from an unreleased GitHub snapshot (`azcausal/standalone/asdid.py`
    on main, not in any PyPI release). Its code is never vendored: users download the
    snapshot themselves and point `AZCAUSAL_ASDID_PATH` at that file, which is loaded
    by path so it cannot clash with the vendored azcausal; unset or unloadable, the row
    reports unavailable. Results reproduce only with the same snapshot. Point: `asdid`
    at its defaults. Interval: att ± z·SE at the run's alpha, where SE is the snapshot's
    `se_placebo` (`n_placebo` placebo assignments seeded by `seed`; this equals att ±
    the 1-alpha quantile of the placebo |ATT|s) or `se_jackknife` (leave-one-unit-out
    on the same fit's weights; the snapshot warns it under-covers at one treated unit,
    and it still runs there). Native multi-treated; `att` is the per-unit mean."""
    t0 = time.perf_counter()
    try:
        asdid = _load_azcausal_asdid()
    except Exception as e:  # noqa: BLE001  (user-supplied file: any failure = unavailable)
        return ExtResult(
            error=f"AzcausalASDID unavailable; {e}", seconds=time.perf_counter() - t0
        )
    df = panel.df
    wide = df.pivot(
        index=panel.date_var, columns=panel.unit_id_var, values=panel.outcome_var
    ).sort_index()
    treated = set(_treated_ids(panel))
    treat = np.array([int(u) in treated for u in wide.columns])
    post = sorted(panel.post_periods)
    n_pre = post[0]
    if post != list(range(n_pre, len(wide))):
        return ExtResult(
            error="AzcausalASDID: post periods must be the panel's final periods",
            seconds=time.perf_counter() - t0,
        )
    y = wide.to_numpy(dtype=float)
    try:
        att, se = _azcausal_asdid_estimate(
            asdid,
            y,
            n_pre,
            treat,
            variance=variance,
            alpha=alpha,
            n_placebo=n_placebo,
            seed=0 if seed is None else seed,
        )
    except Exception as e:  # noqa: BLE001  (benchmark: record + continue)
        return ExtResult(
            error=f"AzcausalASDID: {type(e).__name__}: {e}",
            seconds=time.perf_counter() - t0,
        )
    if not (np.isfinite(att) and np.isfinite(se)):
        return ExtResult(
            error="AzcausalASDID: non-finite estimate", seconds=time.perf_counter() - t0
        )
    half = statistics.NormalDist().inv_cdf(1 - alpha / 2) * se
    cf = float(y[n_pre:, treat].mean()) - att

    def rel(v: float) -> float | None:
        return None if not np.isfinite(cf) or cf == 0 else v / cf

    return ExtResult(
        att_pct=rel(att),
        ci_lo=rel(att - half),
        ci_hi=rel(att + half),
        att_level=att,
        ci_lower_level=att - half,
        ci_upper_level=att + half,
        se_level=se,
        seconds=time.perf_counter() - t0,
    )


def azcausal_sdid_fit(
    panel: Panel,
    alpha: float,
    *,
    variance: str = "placebo",
    seed: int | None = None,
) -> ExtResult:
    """azcausal's released SDID (the vendored PyPI package): `SDID().fit` on the panel,
    then `error(result, Placebo())` or `error(result, JackKnife())` at azcausal's
    defaults (100 placebo draws seeded from 0, so `seed` is unused). The interval is
    azcausal's own normal CI, att ± z·se at the run's alpha. A shape azcausal rejects
    (Placebo needs more controls than treated units) records an error. Native
    multi-treated; `att` is the per-unit mean."""
    t0 = time.perf_counter()
    try:
        from azcausal.core.error import JackKnife, Placebo  # noqa: PLC0415
        from azcausal.core.panel import CausalPanel, Panel as AzPanel  # noqa: PLC0415
        from azcausal.estimators.panel.sdid import SDID  # noqa: PLC0415
        from azcausal.util import to_panels  # noqa: PLC0415
    except ImportError as e:
        return ExtResult(
            error=f"AzcausalSDID unavailable; {e}", seconds=time.perf_counter() - t0
        )
    df = panel.df
    long = df[[panel.date_var, panel.unit_id_var, panel.outcome_var]].copy()
    period = df[panel.date_var].rank(method="dense").astype(int) - 1
    long["_intervention"] = (
        (df[panel.treatment_var] == 1) & period.isin(panel.post_periods)
    ).astype(int)
    try:
        data = to_panels(
            long,
            panel.date_var,
            panel.unit_id_var,
            [panel.outcome_var, "_intervention"],
        )
        cpanel = CausalPanel(data).setup(
            outcome=panel.outcome_var, intervention="_intervention"
        )
        est = SDID()
        # `SDID.fit` is annotated with azcausal's `Panel`, an empty `CausalPanel`
        # subclass; its own SDID example passes a `CausalPanel`.
        result = est.fit(cast(AzPanel, cpanel))
        est.error(result, JackKnife() if variance == "jackknife" else Placebo())
        effect = result.effect
        att = float(effect.value)
        if not np.isfinite(att):
            raise ValueError("non-finite estimate")
        # azcausal leaves `Effect.se` at NaN, not None, when error() yields no SE.
        if effect.se is None or not np.isfinite(effect.se):
            raise ValueError("no standard error")
        lo, hi = (float(v) for v in effect.ci(conf=(1.0 - alpha) * 100.0))
        se = float(effect.se)
    except Exception as e:  # noqa: BLE001  (benchmark: record + continue)
        return ExtResult(
            error=f"AzcausalSDID: {type(e).__name__}: {e}",
            seconds=time.perf_counter() - t0,
        )
    post = period.isin(panel.post_periods) & (df[panel.treatment_var] == 1)
    cf = float(df.loc[post, panel.outcome_var].mean()) - att

    def rel(v: float) -> float | None:
        return None if not np.isfinite(cf) or cf == 0 else v / cf

    return ExtResult(
        att_pct=rel(att),
        ci_lo=rel(lo),
        ci_hi=rel(hi),
        att_level=att,
        ci_lower_level=lo,
        ci_upper_level=hi,
        se_level=se,
        seconds=time.perf_counter() - t0,
    )


def causalpy_fit(
    panel: Panel,
    alpha: float,
    *,
    chains: int = 4,
    draws: int = 1000,
    tune: int = 1000,
    target_accept: float = 0.8,
    seed: int | None = None,
    cores: int | None = None,
) -> ExtResult:
    """CausalPy's Bayesian synthetic control: `causalpy.SyntheticControl` with the
    `causalpy.pymc_models.WeightedSumFitter` model, fit on a day-by-unit table.

    Each unit's series is first centered and scaled by its own mean and standard
    deviation over the days up to and including the first test day (`_standardize`).
    pymc's NUTS sampler runs `chains` chains of `tune` warmup and `draws` kept draws
    at `target_accept`, seeded by `seed`; `cores` caps how many chains sample at once
    (pass 1 under a replication pool; None leaves it to pymc). A fit that fails the
    convergence rule is refit up to twice, each time with twice the draws, and at a
    `target_accept` of 0.99 once a fit's largest R-hat reaches 1.05
    (`_fit_synthetic_control`). The effect and its interval come from the posterior
    predictive draws for the test days (`_posterior_effect`): the level effect is
    the mean over treated units and test days, in outcome units.
    Its sampler settings (4 chains, 1,000 warmup and 1,000 draws) follow Recast's
    GeoLift simulation study, https://research.getrecast.com/geolift-sim-study.
    """
    start = time.perf_counter()
    try:
        # Optional dependencies, imported only when CausalPy runs.
        import arviz as az  # noqa: PLC0415
        import causalpy as cp  # noqa: PLC0415
    except ImportError as e:
        return ExtResult(
            error=f"causalpy import failed: {e}", seconds=time.perf_counter() - start
        )
    hdi_prob = 1.0 - alpha
    treated = [str(u) for u in _treated_ids(panel)]
    first_day, _ = _timing(panel)
    table = _day_by_unit(panel)
    controls = [unit for unit in table.columns if unit not in treated]
    scaled, scales = _standardize(table, first_day)
    settings = _NutsSettings(chains, draws, tune, target_accept, seed, cores)
    try:
        fit = _fit_synthetic_control(
            cp, az, scaled, first_day, treated, controls, settings
        )
        pct, pct_lo, pct_hi, level, level_lo, level_hi = _posterior_effect(
            fit, table, treated, scales, first_day, az, hdi_prob
        )
    except Exception as e:  # noqa: BLE001  (a failed fit is recorded, not raised)
        return ExtResult(
            error=f"causalpy: {type(e).__name__}: {e}",
            seconds=time.perf_counter() - start,
        )
    return ExtResult(
        att_pct=pct,
        ci_lo=pct_lo,
        ci_hi=pct_hi,
        att_level=level,
        ci_lower_level=level_lo,
        ci_upper_level=level_hi,
        seconds=time.perf_counter() - start,
    )


def _day_by_unit(panel: Panel) -> pd.DataFrame:
    """The outcome with one row per day, numbered from 1 as `_timing` numbers them,
    and one column per unit, labelled by its id as a string (CausalPy names units
    by column label)."""
    table = panel.df.pivot(
        index=panel.date_var, columns=panel.unit_id_var, values=panel.outcome_var
    ).sort_index()
    table.columns = table.columns.astype(str)
    table.index = np.arange(1, len(table) + 1)
    return table


def _standardize(table: pd.DataFrame, last_day: int) -> tuple[pd.DataFrame, pd.Series]:
    """`table` with each column centered and scaled by its mean and standard
    deviation over days 1 to `last_day` (a deviation of 0 counts as 1), and the
    deviations used."""
    window = table.loc[table.index <= last_day]
    scales = window.std().replace(0, 1)
    return (table - window.mean()) / scales, scales


@dataclass(frozen=True)
class _NutsSettings:
    """The pymc NUTS settings for one CausalPy fit."""

    chains: int
    draws: int
    tune: int
    target_accept: float
    seed: int | None
    cores: int | None

    def sample_kwargs(self) -> dict[str, object]:
        """Keyword arguments for `pymc.sample`, as `WeightedSumFitter` passes them."""
        kwargs: dict[str, object] = {
            "draws": self.draws,
            "tune": self.tune,
            "chains": self.chains,
            "target_accept": self.target_accept,
            "progressbar": False,
        }
        if self.seed is not None:
            kwargs["random_seed"] = self.seed
        if self.cores is not None:
            kwargs["cores"] = self.cores
        return kwargs


# The convergence rule for a CausalPy fit, and what a refit changes.
_MAX_RHAT: float = 1.01
_MIN_BULK_ESS: float = 400.0
_MIN_TAIL_ESS: float = 200.0
_REFITS: int = 2
_STICKY_RHAT: float = 1.05
_STICKY_TARGET_ACCEPT: float = 0.99


def _nuts_diagnostics(
    az: types.ModuleType, idata: az_mod.InferenceData
) -> tuple[float, float, float] | None:
    """The largest R-hat and the smallest bulk and tail effective sample sizes over
    the posterior, or None when arviz cannot compute them."""
    try:
        rhat = float(np.nanmax(az.rhat(idata).to_array().values))
        bulk = float(np.nanmin(az.ess(idata, method="bulk").to_array().values))
        tail = float(np.nanmin(az.ess(idata, method="tail").to_array().values))
    except Exception:  # noqa: BLE001  (no diagnostics: the fit is kept)
        return None
    return rhat, bulk, tail


def _fit_synthetic_control(
    cp: types.ModuleType,
    az: types.ModuleType,
    scaled: pd.DataFrame,
    first_day: int,
    treated: list[str],
    controls: list[str],
    settings: _NutsSettings,
) -> SyntheticControl:
    """Fit `causalpy.SyntheticControl` on `scaled`, refitting up to `_REFITS` times.

    A fit converges when its largest R-hat is under `_MAX_RHAT` and its smallest bulk
    and tail effective sample sizes reach `_MIN_BULK_ESS` and `_MIN_TAIL_ESS`, or when
    arviz cannot compute them. Each refit doubles `draws`, and after a fit whose
    largest R-hat reaches `_STICKY_RHAT`, every later refit samples at a
    `target_accept` of `_STICKY_TARGET_ACCEPT`. Returns the first converged fit, or
    the last one.
    """
    for refit in range(_REFITS + 1):
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            fit = cp.SyntheticControl(
                data=scaled,
                treatment_time=first_day,
                treated_units=treated,
                control_units=controls,
                model=cp.pymc_models.WeightedSumFitter(
                    sample_kwargs=settings.sample_kwargs()
                ),
            )
        diagnostics = _nuts_diagnostics(az, fit.idata)
        if refit == _REFITS or diagnostics is None:
            return fit
        rhat, bulk, tail = diagnostics
        if rhat < _MAX_RHAT and bulk >= _MIN_BULK_ESS and tail >= _MIN_TAIL_ESS:
            return fit
        if rhat >= _STICKY_RHAT:
            settings = replace(settings, target_accept=_STICKY_TARGET_ACCEPT)
        settings = replace(settings, draws=settings.draws * 2)
    raise AssertionError("unreachable: the last refit always returns")


def _posterior_effect(
    fit: SyntheticControl,
    table: pd.DataFrame,
    treated: list[str],
    scales: pd.Series,
    first_day: int,
    az: types.ModuleType,
    hdi_prob: float,
) -> tuple[float, float, float, float, float, float]:
    """The effect from the posterior predictive draws of `y_hat` for the test days,
    which carry both parameter and noise uncertainty.

    In each draw, the gap between the observed and predicted scaled values of every
    treated unit and test day is multiplied by that unit's scale and averaged, giving
    the level effect in outcome units; the percent effect divides it by the observed
    treated mean after `first_day` minus that level. Returns the posterior means and
    `az.hdi` intervals at `hdi_prob`, as (percent, its lower and upper bounds, level,
    its lower and upper bounds).
    """
    unit_scale = np.array([float(scales[unit]) for unit in treated])
    observed_mean = float(table.loc[table.index > first_day, treated].values.mean())
    # y_hat is (chain, draw, test day, treated unit); datapost_treated is (test day,
    # treated unit). From CausalPy 0.9, `post_pred` holds only the draws of `mu`, so
    # the posterior predictive comes from the model.
    try:
        draws = fit.post_pred["posterior_predictive"]
    except KeyError:
        fit_09 = cast("_CausalPy09Fit", fit)
        draws = fit_09.model.predict(X=fit_09.post_design["control"])[
            "posterior_predictive"
        ]
    predicted = draws["y_hat"].values
    gaps = (fit.datapost_treated.values - predicted) * unit_scale
    level = gaps.reshape(-1, gaps.shape[2] * gaps.shape[3]).mean(axis=1)
    pct = level / (observed_mean - level)
    pct_lo, pct_hi = az.hdi(pct, hdi_prob=hdi_prob)
    level_lo, level_hi = az.hdi(level, hdi_prob=hdi_prob)
    return (
        float(np.mean(pct)),
        float(pct_lo),
        float(pct_hi),
        float(np.mean(level)),
        float(level_lo),
        float(level_hi),
    )


def _import_tbr() -> type[TBR]:
    """matched_markets' `TBR` class.

    TBR calls `scipy.sqrt`, which current SciPy no longer exports, so before the
    import `sqrt`, `exp`, `log` and `pi` are each set on `scipy` from NumPy when
    missing.
    """
    import scipy  # noqa: PLC0415

    for name in ("sqrt", "exp", "log", "pi"):
        if not hasattr(scipy, name):
            setattr(scipy, name, getattr(np, name))
    from matched_markets.methodology.tbr import TBR  # noqa: PLC0415

    return TBR


def _tbr_frame(panel: Panel) -> pd.DataFrame:
    """The panel in the layout `TBR.fit` reads: `geo`, `date`, `response`,
    `period` (0 before the first post day, 1 from it on), `group` (2 for treated
    geos, 1 for the rest) and a zero `cost`."""
    treated = set(_treated_ids(panel))
    first_test_day, _ = _timing(panel)
    frame = _long_panel(panel, ("geo", "date", "response"))
    day = panel.df[panel.date_var].rank(method="dense").astype(int).to_numpy()
    frame["period"] = (day >= first_test_day).astype(int)
    frame["group"] = np.where(panel.df[panel.unit_id_var].isin(treated), 2, 1)
    frame["cost"] = 0.0
    return frame


def google_mm_fit(panel: Panel, alpha: float, *, seed: int | None = None) -> ExtResult:
    """Google's matched_markets time-based regression (TBR).

    TBR adds up each group's geos day by day, regresses the treatment group's
    daily total on the control group's over the pre-period by least squares, and
    predicts the test period from that fit. Every treated geo is in the treatment
    group and every other geo in the control group; the test period starts on the
    first post day. The model is `TBR()` at its defaults. The summary is not: it is
    `summary(level=1 - alpha, tails=2)`, a two-sided interval at the run's alpha
    like every other method's, where matched_markets' own default is a one-sided
    interval at level 0.9. The effect is the treatment group's total, summed over
    its geos, per test day (the runners divide it by the treated count). `seed` is
    unused, since the fit has no randomness; it keeps the signature every adapter
    shares.
    """
    start = time.perf_counter()
    try:
        tbr_cls = _import_tbr()
    except ImportError as e:
        return ExtResult(
            error=f"matched_markets import failed: {e}",
            seconds=time.perf_counter() - start,
        )
    frame = _tbr_frame(panel)
    try:
        return _google_mm_run(tbr_cls, frame, 1.0 - alpha, start)
    except Exception as e:  # noqa: BLE001  (a failed fit is recorded, not raised)
        return ExtResult(
            error=f"google_mm: {type(e).__name__}: {e}",
            seconds=time.perf_counter() - start,
        )


def _google_mm_run(
    tbr_cls: type[TBR], mm: pd.DataFrame, level: float, t0: float
) -> ExtResult:
    """Fit `tbr_cls` on `mm` and express its cumulative effect per test day.

    TBR's summary with `report="last"` gives the effect summed over the whole test
    period, with its interval at confidence `level`; dividing by the number of test
    days gives the treatment group's average daily effect in outcome units. The
    relative figures divide that by the average daily counterfactual: the treatment
    group's observed test-period total, less the cumulative effect, over the same
    days.
    """
    model = tbr_cls()
    model.fit(
        mm,
        target="response",
        key_response="response",
        key_cost="cost",
        key_geo="geo",
        key_period="period",
        key_group="group",
        key_date="date",
        group_control=1,
        group_treatment=2,
        period_pre=0,
        period_test=1,
    )
    summary = model.summary(level=level, threshold=0.0, tails=2, report="last")
    total, total_lo, total_hi = (
        float(summary[column].iloc[0]) for column in ("estimate", "lower", "upper")
    )
    treatment = model.analysis_data.loc[2]
    in_test = treatment["period"] == 1
    n_days = int(in_test.sum())
    counterfactual = float(treatment.loc[in_test, "response"].sum()) - total
    daily_cf = counterfactual / n_days if n_days else float("nan")
    if not daily_cf:
        return ExtResult(
            error="google_mm: zero counterfactual", seconds=time.perf_counter() - t0
        )
    daily, daily_lo, daily_hi = (v / n_days for v in (total, total_lo, total_hi))
    return ExtResult(
        att_pct=daily / daily_cf,
        ci_lo=daily_lo / daily_cf,
        ci_hi=daily_hi / daily_cf,
        att_level=daily,
        ci_lower_level=daily_lo,
        ci_upper_level=daily_hi,
        seconds=time.perf_counter() - t0,
    )


def _meridian_geox_frame(panel: Panel) -> pd.DataFrame:
    frame = panel.df[[panel.unit_id_var, panel.date_var, panel.outcome_var]].copy()
    frame.columns = ["location", "date", "conversions"]
    frame["location"] = frame["location"].astype(str)
    frame["date"] = pd.to_datetime(frame["date"])
    frame["conversions"] = frame["conversions"].astype(float)
    return frame


def _meridian_geox_analysis_design(
    frame: pd.DataFrame,
    treated: set[str],
    analysis_start_date: pd.Timestamp,
    experiment_days: int,
    alpha: float,
    seed: int,
) -> Any:
    """Package the benchmark's fixed assignment for GeoX placebo inference."""
    import jax  # noqa: PLC0415
    from meridian_geox import api, design, generate_candidates  # noqa: PLC0415

    design_config = api.DesignConfig(
        experiment_duration=datetime.timedelta(days=experiment_days),
        experiment_types=api.ExperimentType.HOLDBACK,
        methodology=api.Methodology.TBR,
        geo_assignment_rule=api.GeoAssignmentRule.STRATIFIED_SAMPLING,
        alpha=alpha,
        test_type=api.TestType.TWO_SIDED,
        seed=seed,
    )
    constraints = api.Constraints()
    design_data = frame[frame["date"] < analysis_start_date].copy()
    processed = design.prepare_data(
        design_data, design_config.experiment_duration, constraints
    )
    candidates_key, _ = jax.random.split(jax.random.PRNGKey(seed))
    cluster_key, _ = jax.random.split(candidates_key)
    strata = generate_candidates.cluster_geos(
        processed, design_config, cluster_key
    ).labels
    all_geos = set(frame["location"].unique())
    return api.Design(
        designs={
            api.CELL_1: api.PerCellDesign(
                treatment_geos=treated,
                minimum_detectable_effect=float("nan"),
                design_implied_cpic=float("nan"),
                p_value=float("nan"),
                budget=float("nan"),
            )
        },
        control_geos=all_geos - treated,
        excluded_geos=set(),
        design_config=design_config,
        constraints=constraints,
        geo_stratum_labels=strata,
        data=design_data,
    )


def _validate_meridian_geox_panel(
    panel: Panel, frame: pd.DataFrame, treated: set[str]
) -> int:
    n_control = frame["location"].nunique() - len(treated)
    if n_control < 4:
        raise ValueError(
            "requires at least 4 donor geos to form placebo treatment/control groups"
        )
    n_post = len(panel.post_periods)
    if n_post == 0:
        raise ValueError("panel has no post_periods")
    n_pre = frame.loc[frame["date"] < panel.treatment_ds, "date"].nunique()
    if n_pre < 3 * n_post:
        raise ValueError(
            f"requires at least 3 pre-periods per post-period; found {n_pre} "
            f"pre and {n_post} post"
        )
    return n_post


def _meridian_geox_analysis_config(
    panel: Panel,
    frame: pd.DataFrame,
    design_obj: Any,
    alpha: float,
    n_placebo_candidates: int,
    n_top_placebos: int,
    min_placebo_r2: float,
    min_placebo_count_error: int,
    min_placebo_count_warning: int,
) -> Any:
    from meridian_geox import api  # noqa: PLC0415

    return api.AnalysisConfig(
        design=design_obj,
        analysis_start_date=panel.treatment_ds,
        analysis_end_date=frame["date"].max(),
        alpha=alpha,
        test_type=api.TestType.TWO_SIDED,
        n_placebo_candidates=n_placebo_candidates,
        n_top_placebos=n_top_placebos,
        min_placebo_r2=min_placebo_r2,
        min_placebo_count_error=min_placebo_count_error,
        min_placebo_count_warning=min_placebo_count_warning,
    )


class _WarningCapture(logging.Handler):
    def __init__(self) -> None:
        super().__init__(level=logging.WARNING)
        self.messages: list[str] = []

    def emit(self, record: logging.LogRecord) -> None:
        self.messages.append(record.getMessage())


def _meridian_geox_analyze(frame: pd.DataFrame, config: Any) -> tuple[Any, list[str]]:
    """Run GeoX's analysis with its default quality check; return the full
    `AnalysisResult` (it records the dates and geos GeoX dropped) and warnings."""
    from meridian_geox import analysis, api  # noqa: PLC0415

    capture = _WarningCapture()
    root_logger = logging.getLogger()
    root_logger.addHandler(capture)
    try:
        result = analysis.analyze(frame, config, api.QualityCheckConfig())
    finally:
        root_logger.removeHandler(capture)
    return result, capture.messages


def _meridian_geox_quality_excluded_dates(
    frame: pd.DataFrame, config: Any
) -> set[pd.Timestamp]:
    """Dates GeoX's default quality check drops before analysis, for the point-only
    fallback, which runs when `analysis.analyze` fails after that check."""
    from meridian_geox import api  # noqa: PLC0415
    from meridian_geox.data_quality import data_quality  # noqa: PLC0415

    quality = api.QualityCheckConfig()
    if not quality.exclude_outlier_dates:
        return set()
    data = frame.loc[
        ~frame["location"].isin(set(config.design.excluded_geos))
        & ~frame["date"].isin(set(config.excluded_dates))
    ]
    checked = data_quality.check_analysis_data_quality(data, config, quality)
    return set(checked.outlier_dates)


def _valid_placebo_count_from_warning(warnings: list[str]) -> int | None:
    for warning in warnings:
        match = re.search(
            r"Low number of valid placebo candidates \(found (\d+)", warning
        )
        if match:
            return int(match.group(1))
    return None


def _mean_by_date(frame: pd.DataFrame, geos: set[str]) -> pd.Series:
    return (
        frame.loc[frame["location"].isin(geos)]
        .groupby("date", sort=True)["conversions"]
        .mean()
    )


def _meridian_geox_point_series(
    frame: pd.DataFrame,
    config: Any,
    dropped_dates: Collection[pd.Timestamp] = (),
    dropped_geos: Collection[str] = (),
) -> tuple[pd.Series, pd.Series, pd.Series, pd.Series, int]:
    from meridian_geox import api  # noqa: PLC0415

    design_obj = config.design
    treated = set(design_obj.designs[api.CELL_1].treatment_geos) - set(dropped_geos)
    controls = set(design_obj.control_geos) - set(dropped_geos)
    excluded_dates = (
        set(design_obj.excluded_dates) | set(config.excluded_dates) | set(dropped_dates)
    )
    data = frame.loc[
        frame["location"].isin(treated | controls)
        & ~frame["date"].isin(excluded_dates)
        & (frame["date"] <= config.analysis_end_date)
    ]
    if config.pretest_end_date is None:
        pre = data.loc[data["date"] < config.analysis_start_date]
    else:
        pre = data.loc[data["date"] <= config.pretest_end_date]
    test = data.loc[
        (data["date"] >= config.analysis_start_date)
        & (data["date"] <= config.analysis_end_date)
    ]

    y_pre_series, x_pre_series = (
        _mean_by_date(pre, treated),
        _mean_by_date(pre, controls),
    )
    y_test_series, x_test_series = (
        _mean_by_date(test, treated),
        _mean_by_date(test, controls),
    )
    if not (
        y_pre_series.index.equals(x_pre_series.index)
        and y_test_series.index.equals(x_test_series.index)
        and len(y_pre_series) > 0
        and len(y_test_series) > 0
    ):
        raise ValueError("GeoX TBR point data are empty or misaligned")
    return (
        y_pre_series,
        x_pre_series,
        y_test_series,
        x_test_series,
        len(treated),
    )


def _meridian_geox_point_estimate(
    frame: pd.DataFrame,
    config: Any,
    dropped_dates: Collection[pd.Timestamp] = (),
    dropped_geos: Collection[str] = (),
) -> float:
    """Reproduce GeoX 1.0.1's public TBR point estimand without placebo inference,
    on the data left after `dropped_dates` and `dropped_geos` (what GeoX's quality
    check removed).

    The end-to-end adapter test checks this calculation against ``analysis.analyze``
    whenever public inference succeeds, so a package update cannot silently change
    the fallback's point behavior.
    """
    import jax.numpy as jnp  # noqa: PLC0415

    y_pre_series, x_pre_series, y_test_series, x_test_series, n_treated = (
        _meridian_geox_point_series(frame, config, dropped_dates, dropped_geos)
    )

    y_pre = jnp.asarray(y_pre_series.to_numpy())
    x_pre = jnp.asarray(x_pre_series.to_numpy())
    x_mean, y_mean = jnp.mean(x_pre), jnp.mean(y_pre)
    ss_xx = jnp.sum((x_pre - x_mean) ** 2)
    ss_xy = jnp.sum((x_pre - x_mean) * (y_pre - y_mean))
    slope = jnp.maximum(0.0, jnp.where(ss_xx > 1e-10, ss_xy / ss_xx, 0.0))
    intercept = y_mean - slope * x_mean

    y_test = jnp.asarray(y_test_series.to_numpy())
    x_test = jnp.asarray(x_test_series.to_numpy())
    predicted = intercept + slope * x_test
    cumulative_effect = jnp.cumsum(y_test) - jnp.cumsum(predicted)
    return float(n_treated * cumulative_effect[-1]) / len(y_test)


def meridian_geox_fit(
    panel: Panel,
    alpha: float,
    *,
    seed: int | None = None,
    n_placebo_candidates: int = 100_000,
    n_top_placebos: int = 500,
    min_placebo_r2: float = 0.6,
    min_placebo_count_error: int = 10,
    min_placebo_count_warning: int = 100,
) -> ExtResult:
    """Meridian GeoX 1.0.1 TBR with stratified placebo inference, at GeoX's defaults.

    The benchmark's assigned treatment geos are preserved. GeoX's default quality
    check runs, so it may drop outlier pre-period dates; the point-only fallback and
    the point-equivalence check use the dates and geos GeoX kept. GeoX's cumulative
    summed-group lift is divided by the post-period count here; the runners divide
    by n_treated to obtain their per-unit-period ATT. Callers can lower
    `min_placebo_r2` explicitly for a sensitivity run.
    """
    t0 = time.perf_counter()
    try:
        from meridian_geox import api  # noqa: PLC0415

        frame = _meridian_geox_frame(panel)
        treated = {str(unit) for unit in _treated_ids(panel)}
        n_post = _validate_meridian_geox_panel(panel, frame, treated)
        design_obj = _meridian_geox_analysis_design(
            frame,
            treated,
            panel.treatment_ds,
            n_post,
            alpha,
            seed if seed is not None else 42,
        )
        config = _meridian_geox_analysis_config(
            panel,
            frame,
            design_obj,
            alpha,
            n_placebo_candidates,
            n_top_placebos,
            min_placebo_r2,
            min_placebo_count_error,
            min_placebo_count_warning,
        )
        try:
            analysis_result, inference_warnings = _meridian_geox_analyze(frame, config)
        except ValueError as e:
            message = f"meridian_geox: {type(e).__name__}: {e}"
            if "Insufficient valid placebo candidates" not in str(e):
                raise
            point_level = _meridian_geox_point_estimate(
                frame, config, _meridian_geox_quality_excluded_dates(frame, config)
            )
            if not np.isfinite(point_level):
                raise ValueError(
                    f"non-finite point estimate after inference failure: {point_level}"
                ) from e
            return ExtResult(
                att_level=point_level,
                inference_status="unavailable_insufficient_placebos",
                inference_error=message,
                assignment_applicability="unverified_external_assignment",
                point_equivalence_status="not_checkable_native_inference_unavailable",
                seconds=time.perf_counter() - t0,
            )
        result = analysis_result.results[api.CELL_1]
        scale = float(n_post)
        point_level = _meridian_geox_point_estimate(
            frame,
            config,
            analysis_result.excluded_dates,
            analysis_result.excluded_geos,
        )
        public_level = result.lift.point_estimate / scale
        # Both paths run jax float32 on the data GeoX kept; 1e-3 absorbs rounding.
        if not np.isclose(point_level, public_level, rtol=1e-3, atol=1e-8):
            return ExtResult(
                error=(
                    "meridian_geox point equivalence failed: "
                    f"point-only={point_level}, public={public_level}"
                ),
                assignment_applicability="unverified_external_assignment",
                point_equivalence_status="mismatch",
                seconds=time.perf_counter() - t0,
            )
        lo_level = result.lift.lower_bound / scale
        hi_level = result.lift.upper_bound / scale
        warning_valid_placebo_count = _valid_placebo_count_from_warning(
            inference_warnings
        )
        inference_warning = "; ".join(inference_warnings) or None
        if not (
            np.isfinite(public_level)
            and np.isfinite(lo_level)
            and np.isfinite(hi_level)
            and lo_level <= hi_level
        ):
            return ExtResult(
                att_level=public_level if np.isfinite(public_level) else None,
                inference_status="invalid_native_interval",
                inference_error=(
                    "meridian_geox returned a non-finite or reversed native interval: "
                    f"point={public_level}, lower={lo_level}, upper={hi_level}"
                ),
                assignment_applicability="unverified_external_assignment",
                point_equivalence_status="matched",
                inference_warning=inference_warning,
                warning_valid_placebo_count=warning_valid_placebo_count,
                seconds=time.perf_counter() - t0,
            )
        return ExtResult(
            att_pct=result.percent_lift.point_estimate,
            ci_lo=result.percent_lift.lower_bound,
            ci_hi=result.percent_lift.upper_bound,
            att_level=public_level,
            ci_lower_level=lo_level,
            ci_upper_level=hi_level,
            inference_status=(
                "ok_low_placebo_count"
                if warning_valid_placebo_count is not None
                else "ok"
            ),
            inference_warning=inference_warning,
            warning_valid_placebo_count=warning_valid_placebo_count,
            assignment_applicability="unverified_external_assignment",
            point_equivalence_status="matched",
            seconds=time.perf_counter() - t0,
        )
    except ImportError as e:
        return ExtResult(
            error=f"meridian_geox import failed: {e}",
            inference_status="not_run_point_error",
            assignment_applicability="unverified_external_assignment",
            point_equivalence_status="not_run",
            seconds=time.perf_counter() - t0,
        )
    except Exception as e:  # noqa: BLE001  (benchmark: record + continue)
        return ExtResult(
            error=f"meridian_geox: {type(e).__name__}: {e}",
            inference_status="not_run_point_error",
            assignment_applicability="unverified_external_assignment",
            point_equivalence_status="not_run",
            seconds=time.perf_counter() - t0,
        )


# Method name -> adapter, for the runner's dispatch table.
EXTERNAL_FITTERS = {
    "GeoLift-Legacy": geolift_legacy_fit,
    "CausalImpact": causalimpact_fit,
    "FectGsynth": fect_fit,
    "DiffDiffSDID_placebo": functools.partial(
        diff_diff_sdid_fit, variance_method="placebo"
    ),
    "DiffDiffSDID_bootstrap": functools.partial(
        diff_diff_sdid_fit, variance_method="bootstrap"
    ),
    "AzcausalASDID_placebo": functools.partial(azcausal_asdid_fit, variance="placebo"),
    "AzcausalASDID_jackknife": functools.partial(
        azcausal_asdid_fit, variance="jackknife"
    ),
    "AzcausalSDID_placebo": functools.partial(azcausal_sdid_fit, variance="placebo"),
    "AzcausalSDID_jackknife": functools.partial(
        azcausal_sdid_fit, variance="jackknife"
    ),
    "CausalPy": causalpy_fit,
    "GoogleMM": google_mm_fit,
    "MeridianGeoX": meridian_geox_fit,
}
