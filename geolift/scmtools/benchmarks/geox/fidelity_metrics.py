# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Pretest-only fidelity statistics used by diagnostics and generator selection."""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np
import pandas as pd

_SCALE_RATIO_MIN = 0.80
_MEAN_RATIO_MAX = 1.25
_VARIANCE_RATIO_MAX = 1.30
_ACF_1_TOLERANCE = 0.10
_ACF_7_TOLERANCE = 0.15
_EIGEN_SHARE_TOLERANCE = 0.10
_CROSS_CORRELATION_TOLERANCE = 0.05


@dataclass(frozen=True)
class PanelComponents:
    values: np.ndarray
    trend_slope: float
    weekday_effects: np.ndarray
    residuals: np.ndarray


@dataclass(frozen=True)
class FidelitySignature:
    geo_mean: float
    geo_variance: float
    trend_slope: float
    acf_1: float
    acf_7: float
    acf_14: float
    cross_correlation: float
    first_eigen_share: float


def panel_components(panel: pd.DataFrame, n_pre: int = 91) -> PanelComponents:
    pivot = panel.pivot(
        index="date", columns="location", values="conversions"
    ).sort_index()
    values = pivot.iloc[:n_pre].to_numpy(dtype=float)
    if values.shape[0] != n_pre or np.isnan(values).any() or (values <= 0).any():
        raise ValueError("fidelity panel must contain complete positive pretest data")
    log_values = np.log(values)
    centered = log_values - log_values.mean(axis=0, keepdims=True)
    time = np.arange(n_pre, dtype=float)
    trend_slope, trend_intercept = np.polyfit(time, centered.mean(axis=1), 1)
    detrended = centered - (trend_intercept + trend_slope * time)[:, None]
    weekdays = pd.Series(pd.DatetimeIndex(pivot.index[:n_pre])).dt.dayofweek.to_numpy()
    weekday_effects = np.array([detrended[weekdays == day].mean() for day in range(7)])
    return PanelComponents(
        values,
        float(trend_slope),
        weekday_effects,
        detrended - weekday_effects[weekdays, None],
    )


def _median_acf(residuals: np.ndarray, lag: int) -> float:
    correlations = [
        np.corrcoef(residuals[:-lag, unit], residuals[lag:, unit])[0, 1]
        for unit in range(residuals.shape[1])
    ]
    return float(np.nanmedian(correlations))


def fidelity_signature(panel: pd.DataFrame, n_pre: int = 91) -> FidelitySignature:
    components = panel_components(panel, n_pre)
    residuals = components.residuals
    cross = np.corrcoef(residuals, rowvar=False)
    eigenvalues = np.linalg.eigvalsh(np.cov(residuals, rowvar=False))
    return FidelitySignature(
        geo_mean=float(np.median(components.values.mean(axis=0))),
        geo_variance=float(np.median(components.values.var(axis=0))),
        trend_slope=components.trend_slope,
        acf_1=_median_acf(residuals, 1),
        acf_7=_median_acf(residuals, 7),
        acf_14=_median_acf(residuals, 14),
        cross_correlation=float(np.nanmedian(cross[np.triu_indices_from(cross, k=1)])),
        first_eigen_share=float(eigenvalues[-1] / eigenvalues.sum()),
    )


def fidelity_loss(source: FidelitySignature, candidate: FidelitySignature) -> float:
    return float(
        abs(np.log(candidate.geo_mean / source.geo_mean))
        + abs(np.log(candidate.geo_variance / source.geo_variance))
        + abs(candidate.trend_slope - source.trend_slope) / 0.001
        + 2.0 * abs(candidate.acf_1 - source.acf_1)
        + 3.0 * abs(candidate.acf_7 - source.acf_7)
        + 2.0 * abs(candidate.acf_14 - source.acf_14)
        + abs(candidate.cross_correlation - source.cross_correlation)
        + abs(candidate.first_eigen_share - source.first_eigen_share)
    )


def passes_fidelity_gates(
    source: FidelitySignature, candidate: FidelitySignature
) -> bool:
    return not fidelity_gate_failures(source, candidate)


def fidelity_gate_failures(
    source: FidelitySignature, candidate: FidelitySignature
) -> list[str]:
    """Return prespecified material departures from the Google pretest panel."""
    checks = {
        "geo_mean": _SCALE_RATIO_MIN
        <= candidate.geo_mean / source.geo_mean
        <= _MEAN_RATIO_MAX,
        "geo_variance": _SCALE_RATIO_MIN
        <= candidate.geo_variance / source.geo_variance
        <= _VARIANCE_RATIO_MAX,
        "acf_1": abs(candidate.acf_1 - source.acf_1) <= _ACF_1_TOLERANCE,
        "acf_7": abs(candidate.acf_7 - source.acf_7) <= _ACF_7_TOLERANCE,
        "first_eigen_share": abs(candidate.first_eigen_share - source.first_eigen_share)
        <= _EIGEN_SHARE_TOLERANCE,
        "cross_correlation": abs(candidate.cross_correlation - source.cross_correlation)
        <= _CROSS_CORRELATION_TOLERANCE,
    }
    return [name for name, passed in checks.items() if not passed]
