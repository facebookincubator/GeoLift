# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Effect injection and common-panel realization for GeoX-designed experiments."""

from __future__ import annotations

from dataclasses import dataclass
from typing import cast

import numpy as np
import pandas as pd
from meridian_geox import api

from ..canonical.contract import Estimate, PanelData
from .walkthrough import run_walkthrough_analysis_data, SelectedWalkthroughDesign


@dataclass(frozen=True)
class GeoXRealization:
    panel: PanelData
    native_estimate: Estimate
    analysis_result: api.AnalysisResult
    excluded_geos: tuple[str, ...]
    excluded_dates: tuple[pd.Timestamp, ...]


def _inject_effect(
    untreated: pd.DataFrame,
    treated_geos: set[str],
    treatment_ds: pd.Timestamp,
    effect: float,
) -> pd.DataFrame:
    observed = untreated.copy()
    observed["location"] = observed["location"].astype(str)
    observed["date"] = pd.to_datetime(observed["date"])
    treated_post = observed["location"].isin(treated_geos) & (
        observed["date"] >= treatment_ds
    )
    observed.loc[treated_post, "conversions"] *= 1.0 + effect
    return observed


def _effective_frame(
    frame: pd.DataFrame,
    result: api.AnalysisResult,
    eligible_geos: set[str],
) -> pd.DataFrame:
    return frame.loc[
        frame["location"].isin(eligible_geos)
        & ~frame["location"].isin(result.excluded_geos)
        & ~frame["date"].isin(result.excluded_dates)
    ].copy()


def _canonical_frame(
    observed: pd.DataFrame,
    treated_geos: set[str],
    treatment_ds: pd.Timestamp,
) -> tuple[pd.DataFrame, list[int]]:
    dates = pd.Index(sorted(observed["date"].unique()))
    date_to_period = {date: period for period, date in enumerate(dates)}
    locations = sorted(str(location) for location in observed["location"].unique())
    location_to_unit = {location: unit for unit, location in enumerate(locations)}
    frame = observed.copy()
    frame["location"] = frame["location"].astype(str)
    frame["unit"] = frame["location"].map(location_to_unit).astype(int)
    frame["period"] = frame["date"].map(date_to_period).astype(int)
    frame["treat"] = frame["location"].isin(treated_geos).astype(int)
    frame["treated"] = frame["treat"] * (frame["date"] >= treatment_ds).astype(int)
    post_periods = sorted(
        int(period)
        for period in frame.loc[frame["date"] >= treatment_ds, "period"].unique()
    )
    return frame, post_periods


def _native_estimate(
    result: api.AnalysisResult,
    *,
    n_treated: int,
    n_post: int,
    true_cf_mean: float,
) -> Estimate:
    metric = result.results[api.CELL_1].lift
    denominator = n_treated * n_post * true_cf_mean
    if denominator <= 0.0:
        return Estimate(error="no positive treated-post counterfactual")
    values = np.array(
        [metric.point_estimate, metric.lower_bound, metric.upper_bound], dtype=float
    )
    if not np.isfinite(values).all():
        return Estimate(error="GeoX returned a non-finite estimate or interval")
    return Estimate(
        tau_hat=float(metric.point_estimate / denominator),
        lo=float(metric.lower_bound / denominator),
        hi=float(metric.upper_bound / denominator),
        se=float(metric.standard_deviation / denominator),
        engine="native_placebo",
        point_status="ok",
        inference_status="ok",
        assignment_applicability="native_geox_design",
    )


def realize_geox_panel(
    untreated_panel: pd.DataFrame,
    selected: SelectedWalkthroughDesign,
    *,
    effect: float,
    n_pre: int = 91,
) -> GeoXRealization:
    """Inject one effect, run native GeoX once, and build the common PanelData."""
    untreated = untreated_panel.copy()
    untreated["location"] = untreated["location"].astype(str)
    untreated["date"] = pd.to_datetime(untreated["date"])
    dates = pd.Index(sorted(untreated["date"].unique()))
    if len(dates) <= n_pre:
        raise ValueError(f"panel needs post dates beyond n_pre={n_pre}")
    treatment_ds = cast(pd.Timestamp, pd.Timestamp(dates[n_pre]))
    treated_geos = {
        str(geo) for geo in selected.artifact.designs[api.CELL_1].treatment_geos
    }
    control_geos = {str(geo) for geo in selected.artifact.control_geos}
    eligible_geos = treated_geos | control_geos
    observed = _inject_effect(untreated, treated_geos, treatment_ds, effect)
    analysis_result = run_walkthrough_analysis_data(observed, selected.artifact)
    effective_observed = _effective_frame(observed, analysis_result, eligible_geos)
    effective_untreated = _effective_frame(untreated, analysis_result, eligible_geos)
    common_frame, post_periods = _canonical_frame(
        effective_observed,
        treated_geos,
        treatment_ds,
    )
    surviving_treated = treated_geos - set(analysis_result.excluded_geos)
    treated_post_cf = effective_untreated.loc[
        effective_untreated["location"].isin(surviving_treated)
        & (effective_untreated["date"] >= treatment_ds),
        "conversions",
    ]
    if treated_post_cf.empty:
        raise ValueError("effective panel has no treated-post counterfactual cells")
    true_cf_mean = float(treated_post_cf.mean())
    n_control = int(common_frame.loc[common_frame["treat"] == 0, "unit"].nunique())
    panel = PanelData(
        df=common_frame,
        outcome_var="conversions",
        unit_id_var="unit",
        date_var="date",
        treatment_var="treat",
        treatment_ds=treatment_ds,
        post_periods=post_periods,
        family="counts",
        scale="relative",
        true_tau=effect,
        true_cf_mean=true_cf_mean,
        n_treated=len(surviving_treated),
        n_control=n_control,
    )
    return GeoXRealization(
        panel=panel,
        native_estimate=_native_estimate(
            analysis_result,
            n_treated=panel.n_treated,
            n_post=len(post_periods),
            true_cf_mean=true_cf_mean,
        ),
        analysis_result=analysis_result,
        excluded_geos=tuple(sorted(analysis_result.excluded_geos)),
        excluded_dates=tuple(sorted(analysis_result.excluded_dates)),
    )
