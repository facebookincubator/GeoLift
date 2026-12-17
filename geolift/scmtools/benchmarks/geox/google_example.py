# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Google Meridian GeoX single-cell walkthrough data, read from `meridian-geox`."""

from __future__ import annotations

import importlib.metadata
import importlib.resources
import io
from dataclasses import dataclass

import pandas as pd
from meridian_geox import api

_PACKAGE = "meridian-geox"
_DATA_PACKAGE = "meridian_geox"
_DESIGN_CSV = "example_design_data_single_cell.csv"
_ANALYSIS_CSV = "example_analysis_data_single_cell_holdback.csv"
_DESIGN_JSON = "example_design_stratified_sampling_holdback.json"


@dataclass(frozen=True)
class GoogleSingleCellExample:
    package_version: str
    design_data: pd.DataFrame
    analysis_data: pd.DataFrame
    saved_design: api.Design


def _resource_bytes(name: str) -> bytes:
    resource = importlib.resources.files(_DATA_PACKAGE).joinpath("data", name)
    return resource.read_bytes()


def _read_csv(name: str) -> pd.DataFrame:
    frame = pd.read_csv(io.BytesIO(_resource_bytes(name)))
    frame["date"] = pd.to_datetime(frame["date"])
    frame["location"] = frame["location"].astype(str)
    return frame


def load_google_single_cell_example() -> GoogleSingleCellExample:
    """Load the example data and saved design shipped in `meridian-geox`."""
    design_json = _resource_bytes(_DESIGN_JSON).decode()
    return GoogleSingleCellExample(
        package_version=importlib.metadata.version(_PACKAGE),
        design_data=_read_csv(_DESIGN_CSV),
        analysis_data=_read_csv(_ANALYSIS_CSV),
        saved_design=api.Design.load_from_json(design_json),
    )
