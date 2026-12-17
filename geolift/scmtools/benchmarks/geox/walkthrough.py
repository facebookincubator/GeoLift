# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Exact executable contract of Google's single-cell GeoX walkthrough."""

from __future__ import annotations

import datetime
from dataclasses import dataclass
from typing import cast

import pandas as pd
from meridian_geox import analysis, api, design

from .google_example import GoogleSingleCellExample


@dataclass(frozen=True)
class WalkthroughDesignInputs:
    config: api.DesignConfig
    constraints: api.Constraints
    quality: api.QualityCheckConfig


@dataclass(frozen=True)
class SelectedWalkthroughDesign:
    design_id: str
    artifact: api.Design
    metrics: pd.DataFrame


def notebook_design_inputs() -> WalkthroughDesignInputs:
    """Return the design inputs set explicitly by Google's notebook."""
    return WalkthroughDesignInputs(
        config=api.DesignConfig(
            experiment_duration=datetime.timedelta(days=30),
            experiment_types=api.ExperimentType.HOLDBACK,
            methodology=api.Methodology.TBR,
            geo_assignment_rule=api.GeoAssignmentRule.STRATIFIED_SAMPLING,
            cost_per_incremental_conversion=1.0,
            cell_count=1,
            design_output_count=5,
        ),
        constraints=api.Constraints(
            excluded_geos={"105"},
            budget_constraint=api.Budget(budget=500_000.0),
            max_conversions_percent=0.30,
        ),
        quality=api.QualityCheckConfig(
            exclude_geos_no_response=True,
            exclude_outlier_dates=True,
        ),
    )


def run_walkthrough_design(
    example: GoogleSingleCellExample,
) -> SelectedWalkthroughDesign:
    """Run design and select the notebook's first MDE-ranked design."""
    return run_walkthrough_design_data(example.design_data)


def run_walkthrough_design_data(
    design_data: pd.DataFrame,
) -> SelectedWalkthroughDesign:
    """Run the notebook's design procedure on one compatible design panel."""
    inputs = notebook_design_inputs()
    result = design.run_design(
        design_data,
        inputs.config,
        inputs.constraints,
        inputs.quality,
    )
    if result.design_metrics.empty:
        raise ValueError("GeoX walkthrough returned no design metrics")
    design_id = str(result.design_metrics["design_id"].iloc[0])
    return SelectedWalkthroughDesign(
        design_id=design_id,
        artifact=result.designs[design_id],
        metrics=result.design_metrics,
    )


def notebook_analysis_config(design_artifact: api.Design) -> api.AnalysisConfig:
    """Return the AnalysisConfig set explicitly by Google's notebook."""
    return api.AnalysisConfig(
        design=design_artifact,
        analysis_start_date=cast(pd.Timestamp, pd.Timestamp("2020-04-01")),
        analysis_end_date=cast(pd.Timestamp, pd.Timestamp("2020-04-30")),
    )


def notebook_analysis_quality() -> api.QualityCheckConfig:
    return api.QualityCheckConfig(exclude_outlier_dates=True)


def run_walkthrough_analysis(
    example: GoogleSingleCellExample,
    design_artifact: api.Design,
) -> api.AnalysisResult:
    """Analyze once with notebook-default QC; this result is GeoX's answer."""
    return run_walkthrough_analysis_data(example.analysis_data, design_artifact)


def run_walkthrough_analysis_data(
    analysis_data: pd.DataFrame,
    design_artifact: api.Design,
) -> api.AnalysisResult:
    """Run the notebook's analysis procedure on one compatible full panel."""
    return analysis.analyze(
        analysis_data,
        notebook_analysis_config(design_artifact),
        notebook_analysis_quality(),
    )


def effective_analysis_data(
    example: GoogleSingleCellExample,
    result: api.AnalysisResult,
) -> pd.DataFrame:
    """Apply GeoX's effective exclusions for use by every comparison method."""
    return example.analysis_data.loc[
        ~example.analysis_data["location"].isin(result.excluded_geos)
        & ~example.analysis_data["date"].isin(result.excluded_dates)
    ].copy()
