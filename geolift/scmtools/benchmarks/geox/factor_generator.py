# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Daily low-rank factor generator calibrated to Google's GeoX example."""

from __future__ import annotations

from dataclasses import dataclass
from typing import cast

import numpy as np
import pandas as pd

from .resampling import sample_circular_blocks


@dataclass(frozen=True)
class FactorGeneratorConfig:
    n_pre: int = 91
    n_post: int = 30
    selection_train_days: int = 61
    factor_counts: tuple[int, ...] = (1, 2, 3, 4, 5)
    ridge_penalties: tuple[float, ...] = (0.0001, 0.001, 0.01, 0.1, 1.0)
    residual_acf_threshold: float = 0.10
    min_residual_block_days: int = 3
    max_residual_block_days: int = 14


@dataclass(frozen=True)
class FactorCandidateScore:
    factor_count: int
    ridge_penalty: float
    validation_mse: float
    spectral_radius: float


@dataclass(frozen=True)
class _FactorDecomposition:
    geo_intercepts: np.ndarray
    weekday_effects: np.ndarray
    factors: np.ndarray
    loadings: np.ndarray
    residuals: np.ndarray


@dataclass(frozen=True)
class _VarFit:
    intercept: np.ndarray
    coefficients: np.ndarray
    innovations: np.ndarray
    spectral_radius: float


@dataclass(frozen=True)
class GoogleFactorGenerator:
    config: FactorGeneratorConfig
    locations: tuple[str, ...]
    start_date: pd.Timestamp
    selected_factor_count: int
    selected_ridge_penalty: float
    validation_mse: float
    spectral_radius: float
    residual_block_days: int
    candidate_scores: tuple[FactorCandidateScore, ...]
    geo_intercepts: np.ndarray
    weekday_effects: np.ndarray
    factors: np.ndarray
    loadings: np.ndarray
    var_intercept: np.ndarray
    var_coefficients: np.ndarray
    centered_var_innovations: np.ndarray
    residuals: np.ndarray

    def sample(self, *, seed: int) -> pd.DataFrame:
        """Draw one deterministic-by-seed untreated conversion panel."""
        n_dates = self.config.n_pre + self.config.n_post
        seed_rng = np.random.default_rng(seed)
        factor_seed, residual_seed = seed_rng.integers(
            0,
            np.iinfo(np.int64).max,
            size=2,
        )
        factor_rng = np.random.default_rng(factor_seed)
        residual_rng = np.random.default_rng(residual_seed)
        factor_path = self._sample_factor_path(n_dates, factor_rng)
        residual_path = sample_circular_blocks(
            self.residuals,
            n_output=n_dates,
            block_days=self.residual_block_days,
            rng=residual_rng,
        )
        dates = pd.date_range(self.start_date, periods=n_dates, freq="D")
        weekdays = np.array([date.dayofweek for date in dates])
        log_values = (
            self.geo_intercepts[None, :]
            + self.weekday_effects[weekdays, None]
            + factor_path @ self.loadings.T
            + residual_path
        )
        return pd.DataFrame(
            {
                "date": np.repeat(dates.to_numpy(), len(self.locations)),
                "location": np.tile(np.array(self.locations), n_dates),
                "conversions": np.exp(log_values).reshape(-1),
            }
        )

    def _sample_factor_path(
        self,
        n_dates: int,
        rng: np.random.Generator,
    ) -> np.ndarray:
        initial_index = int(rng.integers(0, self.factors.shape[0]))
        path = np.empty((n_dates, self.selected_factor_count), dtype=float)
        path[0] = self.factors[initial_index]
        innovation_indices = rng.integers(
            0,
            self.centered_var_innovations.shape[0],
            size=max(0, n_dates - 1),
        )
        for t, innovation_index in enumerate(innovation_indices, start=1):
            path[t] = (
                self.var_intercept
                + path[t - 1] @ self.var_coefficients
                + self.centered_var_innovations[innovation_index]
            )
        return path


def _validate_config(config: FactorGeneratorConfig) -> None:
    if config.n_pre <= 1 or config.n_post < 0:
        raise ValueError("n_pre must exceed one and n_post must be non-negative")
    if not 7 <= config.selection_train_days < config.n_pre:
        raise ValueError("selection_train_days must be in [7, n_pre)")
    if not config.factor_counts or min(config.factor_counts) <= 0:
        raise ValueError("factor_counts must contain positive integers")
    if max(config.factor_counts) >= config.selection_train_days:
        raise ValueError("factor_counts must be smaller than selection_train_days")
    if not config.ridge_penalties or min(config.ridge_penalties) <= 0.0:
        raise ValueError("ridge_penalties must be positive")
    if not 0.0 <= config.residual_acf_threshold <= 1.0:
        raise ValueError("residual_acf_threshold must be in [0, 1]")
    if not 1 <= config.min_residual_block_days <= config.max_residual_block_days:
        raise ValueError("residual block bounds must be positive and ordered")


def _read_log_panel(
    data: pd.DataFrame,
    n_pre: int,
) -> tuple[pd.DataFrame, np.ndarray]:
    pivot = data.pivot(
        index="date", columns="location", values="conversions"
    ).sort_index()
    if pivot.shape[0] != n_pre:
        raise ValueError(f"expected {n_pre} design dates; found {pivot.shape[0]}")
    values = pivot.to_numpy(dtype=float)
    if np.isnan(values).any() or (values <= 0.0).any():
        raise ValueError("conversions must be complete and strictly positive")
    return pivot, np.log(values)


def _fit_decomposition(
    log_values: np.ndarray,
    weekdays: np.ndarray,
    factor_count: int,
) -> _FactorDecomposition:
    geo_intercepts = log_values.mean(axis=0)
    centered = log_values - geo_intercepts[None, :]
    weekday_effects = np.array([centered[weekdays == day].mean() for day in range(7)])
    deseasonalized = centered - weekday_effects[weekdays, None]
    left, singular_values, right_t = np.linalg.svd(deseasonalized, full_matrices=False)
    raw_factors = left[:, :factor_count] * singular_values[:factor_count]
    factor_scales = raw_factors.std(axis=0)
    if (factor_scales <= np.finfo(float).eps).any():
        raise ValueError("factor decomposition contains a zero-variance factor")
    factors = raw_factors / factor_scales[None, :]
    loadings = right_t[:factor_count].T * factor_scales[None, :]
    residuals = deseasonalized - factors @ loadings.T
    return _FactorDecomposition(
        geo_intercepts=geo_intercepts,
        weekday_effects=weekday_effects,
        factors=factors,
        loadings=loadings,
        residuals=residuals,
    )


def _fit_var(factors: np.ndarray, ridge_penalty: float) -> _VarFit:
    predictors = factors[:-1]
    responses = factors[1:]
    predictor_mean = predictors.mean(axis=0)
    response_mean = responses.mean(axis=0)
    centered_predictors = predictors - predictor_mean[None, :]
    centered_responses = responses - response_mean[None, :]
    gram = centered_predictors.T @ centered_predictors
    gram += ridge_penalty * np.eye(factors.shape[1])
    coefficients = np.linalg.solve(
        gram,
        centered_predictors.T @ centered_responses,
    )
    intercept = response_mean - predictor_mean @ coefficients
    innovations = responses - (intercept[None, :] + predictors @ coefficients)
    innovations -= innovations.mean(axis=0, keepdims=True)
    spectral_radius = float(np.max(np.abs(np.linalg.eigvals(coefficients))))
    return _VarFit(intercept, coefficients, innovations, spectral_radius)


def _forecast_factors(
    initial: np.ndarray,
    var_fit: _VarFit,
    horizon: int,
) -> np.ndarray:
    forecast = np.empty((horizon, initial.shape[0]), dtype=float)
    previous = initial
    for t in range(horizon):
        previous = var_fit.intercept + previous @ var_fit.coefficients
        forecast[t] = previous
    return forecast


def _candidate_score(
    train_values: np.ndarray,
    validation_values: np.ndarray,
    train_weekdays: np.ndarray,
    validation_weekdays: np.ndarray,
    factor_count: int,
    ridge_penalty: float,
) -> FactorCandidateScore:
    decomposition = _fit_decomposition(train_values, train_weekdays, factor_count)
    var_fit = _fit_var(decomposition.factors, ridge_penalty)
    forecast = _forecast_factors(
        decomposition.factors[-1],
        var_fit,
        validation_values.shape[0],
    )
    predictions = (
        decomposition.geo_intercepts[None, :]
        + decomposition.weekday_effects[validation_weekdays, None]
        + forecast @ decomposition.loadings.T
    )
    validation_mse = float(np.mean((validation_values - predictions) ** 2))
    return FactorCandidateScore(
        factor_count=factor_count,
        ridge_penalty=ridge_penalty,
        validation_mse=validation_mse,
        spectral_radius=var_fit.spectral_radius,
    )


def _select_residual_block_days(
    residuals: np.ndarray,
    config: FactorGeneratorConfig,
) -> int:
    selected = config.max_residual_block_days
    for lag in range(1, residuals.shape[0]):
        current = residuals[lag:]
        previous = residuals[:-lag]
        denominator = np.linalg.norm(current) * np.linalg.norm(previous)
        correlation = (
            0.0
            if denominator <= np.finfo(float).eps
            else float(np.sum(current * previous) / denominator)
        )
        if abs(correlation) <= config.residual_acf_threshold:
            selected = lag
            break
    return min(
        config.max_residual_block_days,
        max(config.min_residual_block_days, selected),
    )


def _score_candidates(
    log_values: np.ndarray,
    weekdays: np.ndarray,
    config: FactorGeneratorConfig,
) -> tuple[FactorCandidateScore, ...]:
    split = config.selection_train_days
    scores = tuple(
        _candidate_score(
            log_values[:split],
            log_values[split:],
            weekdays[:split],
            weekdays[split:],
            factor_count,
            ridge_penalty,
        )
        for factor_count in config.factor_counts
        for ridge_penalty in config.ridge_penalties
    )
    if any(
        not np.isfinite(score.validation_mse) or not np.isfinite(score.spectral_radius)
        for score in scores
    ):
        raise ValueError("candidate grid produced a non-finite score")
    return scores


def fit_google_factor_generator(
    design_data: pd.DataFrame,
    *,
    config: FactorGeneratorConfig | None = None,
) -> GoogleFactorGenerator:
    """Fit and freeze the prespecified daily factor generator."""
    config = FactorGeneratorConfig() if config is None else config
    _validate_config(config)
    pivot, log_values = _read_log_panel(design_data, config.n_pre)
    if max(config.factor_counts) > min(log_values.shape):
        raise ValueError("factor_counts exceed the panel rank")
    weekdays = np.array([pd.Timestamp(date).dayofweek for date in pivot.index])
    candidate_scores = _score_candidates(log_values, weekdays, config)
    selected = min(
        candidate_scores,
        key=lambda score: (
            score.validation_mse,
            score.factor_count,
            -score.ridge_penalty,
        ),
    )
    if selected.spectral_radius >= 1.0:
        raise ValueError("selected holdout VAR is unstable")

    decomposition = _fit_decomposition(
        log_values,
        weekdays,
        selected.factor_count,
    )
    var_fit = _fit_var(decomposition.factors, selected.ridge_penalty)
    if var_fit.spectral_radius >= 1.0:
        raise ValueError("refitted full-history VAR is unstable")
    residual_block_days = _select_residual_block_days(decomposition.residuals, config)
    return GoogleFactorGenerator(
        config=config,
        locations=tuple(str(location) for location in pivot.columns),
        start_date=cast(pd.Timestamp, pivot.index.min()),
        selected_factor_count=selected.factor_count,
        selected_ridge_penalty=selected.ridge_penalty,
        validation_mse=selected.validation_mse,
        spectral_radius=var_fit.spectral_radius,
        residual_block_days=residual_block_days,
        candidate_scores=candidate_scores,
        geo_intercepts=decomposition.geo_intercepts,
        weekday_effects=decomposition.weekday_effects,
        factors=decomposition.factors,
        loadings=decomposition.loadings,
        var_intercept=var_fit.intercept,
        var_coefficients=var_fit.coefficients,
        centered_var_innovations=var_fit.innovations,
        residuals=decomposition.residuals,
    )
