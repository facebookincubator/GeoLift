# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Neutral holdouts for the GeoX benchmark: treated geos that no design library chose.

Each replication draws a target share uniformly from `SHARE_RANGE`, then adds geos in
random order, skipping any that would push the pretest conversion share above the
target plus `SHARE_TOL`, until the share reaches the target minus `SHARE_TOL`. Every
geo stays in the panel, and every method, MeridianGeoX included, fits it at `ALPHA`.
"""

from __future__ import annotations

import hashlib
import time
import warnings
from dataclasses import dataclass
from typing import cast, TYPE_CHECKING

import numpy as np
import pandas as pd

from ..canonical import adapters
from ..canonical.contract import PanelData
from .realization import _canonical_frame, _inject_effect

if TYPE_CHECKING:
    from .runner import BenchmarkTask

ALPHA: float = 0.05
SHARE_RANGE: tuple[float, float] = (0.10, 0.45)
SHARE_TOL: float = 0.025
_ASSIGNMENT_STREAM = 20261214
# The runner's designs.csv columns for a neutral run: one row per replication.
HOLDOUT_COLUMNS: list[str] = [
    "scenario",
    "rep",
    "seed",
    "target_share",
    "share",
    "n_treated",
    "n_control",
    "assignment_hash",
]


@dataclass
class NeutralFit:
    """One `raw.csv` row of a neutral-holdout run."""

    scenario: str  # the panel generator's name
    rep: int
    seed: int
    effect: float
    method: str
    design_success: bool
    design_error: str | None
    target_share: float | None = None
    share: float | None = None
    assignment_hash: str | None = None
    n_treated: int | None = None
    n_control: int | None = None
    true_tau: float | None = None
    true_cf_mean: float | None = None
    tau_hat: float | None = None
    lo: float | None = None
    hi: float | None = None
    se: float | None = None
    engine: str | None = None
    ci_method: str | None = None
    df: float | None = None
    seconds: float | None = None
    pick: str | None = None
    point_status: str | None = None
    inference_status: str | None = None
    inference_error: str | None = None
    inference_warning: str | None = None
    error: str | None = None
    loo_scope: str | None = None
    not_applicable: str | None = None


def _typed(untreated: pd.DataFrame) -> pd.DataFrame:
    return untreated.assign(
        location=untreated["location"].astype(str),
        date=pd.to_datetime(untreated["date"]),
    )


def _holdout_hash(geos: set[str]) -> str:
    return hashlib.sha256(", ".join(sorted(geos)).encode()).hexdigest()


def draw_neutral_holdout(
    untreated: pd.DataFrame, seed: int, n_pre: int = 91
) -> tuple[set[str], float, float]:
    """The treated geos, target share and realized pretest share for one replication's
    seed; raises ValueError when no random order reaches the target band."""
    frame = _typed(untreated)
    pre_dates = sorted(frame["date"].unique())[:n_pre]
    pre = frame[frame["date"].isin(pre_dates)].groupby("location")["conversions"].sum()
    share = pre[pre > 0] / pre.sum()
    rng = np.random.default_rng([seed, _ASSIGNMENT_STREAM])
    target = float(rng.uniform(*SHARE_RANGE))
    geos: list[str] = []
    total = 0.0
    for geo in rng.permutation(share.index.to_numpy()):
        if total + share[geo] <= target + SHARE_TOL:
            geos.append(str(geo))
            total += float(share[geo])
        if total >= target - SHARE_TOL:
            return set(geos), target, total
    raise ValueError(f"no random holdout reaches share {target:.3f} +/- {SHARE_TOL}")


def neutral_panel(
    untreated: pd.DataFrame, treated: set[str], effect: float, n_pre: int = 91
) -> PanelData:
    """Every geo's panel, with `effect` applied to the treated geos after the pretest."""
    frame = _typed(untreated)
    treatment_ds = cast(
        pd.Timestamp, pd.Timestamp(sorted(frame["date"].unique())[n_pre])
    )
    observed = _inject_effect(frame, treated, treatment_ds, effect)
    common, post_periods = _canonical_frame(observed, treated, treatment_ds)
    cf = frame.loc[
        frame["location"].isin(treated) & (frame["date"] >= treatment_ds),
        "conversions",
    ]
    return PanelData(
        df=common,
        outcome_var="conversions",
        unit_id_var="unit",
        date_var="date",
        treatment_var="treat",
        treatment_ds=treatment_ds,
        post_periods=post_periods,
        family="counts",
        scale="relative",
        true_tau=effect,
        true_cf_mean=float(cf.mean()),
        n_treated=len(treated),
        n_control=int(common.loc[common["treat"] == 0, "unit"].nunique()),
    )


def run_neutral_task(task: BenchmarkTask) -> list[NeutralFit]:
    """Draw one replication's neutral holdout and fit every method on each effect."""
    name, rep, seed = task.generator.name, task.rep, task.seed
    untreated = task.generator.sample(seed=seed)
    try:
        treated, target, share = draw_neutral_holdout(untreated, seed)
    except ValueError as error:
        return [
            NeutralFit(name, rep, seed, effect, "DESIGN", False, str(error))
            for effect in task.effects
        ]
    holdout_hash = _holdout_hash(treated)
    methods = adapters.build_methods(task.methods, ALPHA, task.inference, seed=seed)
    fits: list[NeutralFit] = []
    for effect in task.effects:
        panel = neutral_panel(untreated, treated, effect)
        for method in methods:
            started = time.perf_counter()
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                est = method.fit(panel)
            fits.append(
                NeutralFit(
                    name,
                    rep,
                    seed,
                    effect,
                    method.name,
                    True,
                    None,
                    target_share=target,
                    share=share,
                    assignment_hash=holdout_hash,
                    n_treated=panel.n_treated,
                    n_control=panel.n_control,
                    true_tau=effect,
                    true_cf_mean=panel.true_cf_mean,
                    tau_hat=est.tau_hat,
                    lo=est.lo,
                    hi=est.hi,
                    se=est.se,
                    engine=est.engine,
                    ci_method=est.ci_method,
                    df=est.degrees_of_freedom,
                    seconds=time.perf_counter() - started,
                    pick=est.label,
                    point_status=est.point_status,
                    inference_status=est.inference_status,
                    inference_error=est.inference_error,
                    inference_warning=est.inference_warning,
                    error=est.error,
                    loo_scope=est.loo_scope,
                    not_applicable=est.not_applicable,
                )
            )
    return fits
