# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Synchronized daily-block resampling of Google's GeoX example conversions."""

from __future__ import annotations

from dataclasses import dataclass
from typing import cast

import numpy as np
import pandas as pd

from .resampling import sample_circular_blocks


@dataclass(frozen=True)
class EmpiricalResampleConfig:
    n_pre: int = 91
    n_post: int = 30
    block_days: int = 14


@dataclass(frozen=True)
class _LogPanelModel:
    locations: tuple[str, ...]
    start_date: pd.Timestamp
    geo_intercepts: np.ndarray
    weekday_effects: np.ndarray
    trend_intercept: float
    trend_slope: float
    residuals: np.ndarray


def _fit_log_panel(
    data: pd.DataFrame,
    value: str,
    config: EmpiricalResampleConfig,
) -> _LogPanelModel:
    pivot = data.pivot(index="date", columns="location", values=value).sort_index()
    if pivot.shape[0] != config.n_pre:
        raise ValueError(
            f"expected {config.n_pre} design dates for {value}; found {pivot.shape[0]}"
        )
    values = pivot.to_numpy(dtype=float)
    if np.isnan(values).any() or (values <= 0.0).any():
        raise ValueError(f"{value} must be complete and strictly positive")

    log_values = np.log(values)
    geo_intercepts = log_values.mean(axis=0)
    centered = log_values - geo_intercepts[None, :]
    market = centered.mean(axis=1)
    t = np.arange(config.n_pre, dtype=float)
    trend_slope, trend_intercept = np.polyfit(t, market, 1)
    detrended = centered - (trend_intercept + trend_slope * t)[:, None]
    weekdays = np.array([pd.Timestamp(date).dayofweek for date in pivot.index])
    weekday_effects = np.array([detrended[weekdays == day].mean() for day in range(7)])
    weekday_effects -= weekday_effects.mean()
    residuals = detrended - weekday_effects[weekdays, None]
    return _LogPanelModel(
        locations=tuple(str(location) for location in pivot.columns),
        start_date=cast(pd.Timestamp, pivot.index.min()),
        geo_intercepts=geo_intercepts,
        weekday_effects=weekday_effects,
        trend_intercept=float(trend_intercept),
        trend_slope=float(trend_slope),
        residuals=residuals,
    )


def _sample_log_panel(
    model: _LogPanelModel,
    rng: np.random.Generator,
    config: EmpiricalResampleConfig,
) -> np.ndarray:
    n_dates = config.n_pre + config.n_post
    residuals = sample_circular_blocks(
        model.residuals,
        n_output=n_dates,
        block_days=config.block_days,
        rng=rng,
    )
    t = np.arange(n_dates, dtype=float)
    dates = pd.date_range(model.start_date, periods=n_dates, freq="D")
    weekdays = np.array([date.dayofweek for date in dates])
    log_values = (
        model.geo_intercepts[None, :]
        + model.trend_intercept
        + model.trend_slope * t[:, None]
        + model.weekday_effects[weekdays, None]
        + residuals
    )
    return np.exp(log_values)


def resample_google_panel(
    design_data: pd.DataFrame,
    *,
    seed: int,
    config: EmpiricalResampleConfig | None = None,
) -> pd.DataFrame:
    """Generate one untreated conversion panel using circular daily blocks."""
    config = EmpiricalResampleConfig() if config is None else config
    if config.n_pre <= 0:
        raise ValueError("n_pre must be positive")
    if config.n_post < 0:
        raise ValueError("n_post must be non-negative")
    if config.block_days <= 0:
        raise ValueError("block_days must be positive")
    conversions = _fit_log_panel(design_data, "conversions", config)

    rng = np.random.default_rng(seed)
    n_dates = config.n_pre + config.n_post
    conversion_values = _sample_log_panel(conversions, rng, config)
    dates = pd.date_range(conversions.start_date, periods=n_dates, freq="D")
    return pd.DataFrame(
        {
            "date": np.repeat(dates.to_numpy(), len(conversions.locations)),
            "location": np.tile(np.array(conversions.locations), n_dates),
            "conversions": conversion_values.reshape(-1),
        }
    )
