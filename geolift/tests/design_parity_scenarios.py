# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Design requests in geo terms for the design parity test. Each scenario is
keyword arguments for `GeoDesignConfig`."""

from __future__ import annotations

from collections.abc import Callable
from typing import Any, cast

import numpy as np
import pandas as pd

from ..scmtools import Bootstrap, Placebo

_START = pd.Timestamp("2025-01-01")
_N_DAYS = 50
_END = _START + pd.Timedelta(days=36)
_LONG_END = _START + pd.Timedelta(days=62)


def _panel(
    n_units: int = 12,
    seed: int = 0,
    ids: list[Any] | None = None,
    n_days: int = _N_DAYS,
) -> pd.DataFrame:
    rng = np.random.default_rng(seed)
    days = np.arange(n_days)
    cycle = 0.2 * np.sin(2 * np.pi * days / 7) + 0.002 * days
    frames = []
    for g in range(n_units):
        mean = rng.uniform(40, 120) * (1 + rng.uniform(0.6, 1.4) * cycle)
        frames.append(
            pd.DataFrame(
                {
                    "unit": (ids or list(range(n_units)))[g],
                    "ds": pd.date_range(_START, periods=n_days, freq="D"),
                    "conversions": rng.poisson(mean).astype(float),
                }
            )
        )
    return pd.concat(frames, ignore_index=True)


def _geo_panel() -> pd.DataFrame:
    rng = np.random.default_rng(0)
    days = pd.date_range("2026-01-01", periods=30, freq="D")
    rows = [
        {"geo": f"com-{500 + i}", "ds": day, "y": 100.0 * (i + 1) + rng.normal()}
        for i in range(8)
        for day in days
    ]
    return pd.DataFrame(rows)


def _training_volume(panel: pd.DataFrame) -> pd.Series:
    train = panel[
        (panel["ds"] >= _START) & (panel["ds"] < _START + pd.Timedelta(days=30))
    ]
    return train.groupby("unit")["conversions"].sum()


def _config(panel: pd.DataFrame, **overrides: Any) -> dict[str, Any]:
    kwargs: dict[str, Any] = {
        "panel": panel,
        "outcome_var": "conversions",
        "geo_var": "unit",
        "date_var": "ds",
        "intervention": "GO_DARK",
        "holdout_share": 0.2,
        "training_periods": 30,
        "test_periods": 7,
        "evaluation_end_ds": _END,
        "inference": [],
        "mde_windows": 1,
    }
    kwargs.update(overrides)
    return kwargs


def _geo_config(intervention: str, **overrides: Any) -> dict[str, Any]:
    kwargs: dict[str, Any] = {
        "panel": _geo_panel(),
        "outcome_var": "y",
        "geo_var": "geo",
        "date_var": "ds",
        "intervention": intervention,
        "holdout_share": 0.25,
        "training_periods": 24,
        "test_periods": 6,
        "inference": [],
        "mde_windows": 1,
    }
    kwargs.update(overrides)
    return kwargs


def _history() -> dict[str, dict[str, Any]]:
    panel = _panel()
    later = (panel["ds"] > _END) & (panel["unit"] != 0)
    late = panel.tail(1).assign(unit=99, ds=_END + pd.Timedelta(days=3))
    late_20 = panel.tail(1).assign(unit=99, ds=_END + pd.Timedelta(days=20))
    sparse = pd.concat([panel.drop(index=5), late], ignore_index=True)
    return {
        "two_training_periods": _config(panel, training_periods=2),
        "excluded_unit_adds_no_days": _config(
            panel[~later],
            excluded_geos=[0],
            zero_fill=True,
            evaluation_end_ds=_END + pd.Timedelta(days=1),
        ),
        "excluded_units_need_not_cover": _config(
            pd.concat([panel.drop(index=5), late], ignore_index=True),
            excluded_geos=[0, 99],
        ),
        "zero_fill_counts_cells": _config(sparse, zero_fill=True),
        "history_past_panel_end": _config(
            panel, evaluation_end_ds=_START + pd.Timedelta(days=_N_DAYS + 2)
        ),
        "history_too_short": _config(
            panel, evaluation_end_ds=_START + pd.Timedelta(days=30)
        ),
        "window_ends_on_last_day": _config(panel, evaluation_end_ds=None),
        "default_end_ignores_excluded": _config(
            pd.concat([panel, late_20], ignore_index=True),
            evaluation_end_ds=None,
            excluded_geos=[99],
        ),
        "longer_window_insufficient": _config(panel, training_periods=40),
        "longer_window_later_end": _config(
            panel,
            training_periods=40,
            evaluation_end_ds=_START + pd.Timedelta(days=46),
        ),
    }


def _hash_and_volume() -> dict[str, dict[str, Any]]:
    panel = _panel()
    ones = panel.assign(ones=1.0)
    outcome = _training_volume(ones)
    signed = ones.assign(
        conversions=np.where(ones["unit"] == 3, -1.0, ones["conversions"])
    )
    return {
        "hash_excluded": _config(panel, excluded_geos=[1, 3]),
        "hash_excluded_reordered": _config(panel, excluded_geos=[3, 1]),
        "hash_volume_var_is_outcome": _config(
            panel, excluded_geos=[1, 3], volume_var="conversions"
        ),
        "hash_zero_fill": _config(panel, excluded_geos=[1, 3], zero_fill=True),
        "hash_forced": _config(panel, excluded_geos=[1, 3], forced_holdout_geos=[5, 4]),
        "volume_var_ones_with_floor": _config(
            ones, volume_var="ones", min_geo_outcome=float(outcome.quantile(0.25))
        ),
        "volume_var_with_signed_outcome": _config(signed, volume_var="ones"),
    }


def _assignment() -> dict[str, dict[str, Any]]:
    panel = _panel()
    volume = _training_volume(panel)
    share = volume / volume.sum()
    thirteen = _panel(n_units=13)
    thirteen.loc[thirteen["unit"] == 12, "conversions"] = 0.0
    scenarios: dict[str, dict[str, Any]] = {
        "exclusions_and_zero_volume": _config(thirteen, excluded_geos=[4]),
        "four_units": _config(_panel(n_units=4)),
        "five_units": _config(_panel(n_units=5)),
        "caps_and_minimums": _config(
            panel,
            max_geo_share=float(share.median()),
            min_geo_outcome=float(volume.quantile(0.25)),
            holdout_share=0.1,
        ),
        "unreachable_cap": _config(panel, max_geo_share=0.02),
        "target_leaves_no_exposed": _config(panel, holdout_share=0.99),
        "string_ids": _config(_panel(ids=[f"dma_{i:02d}" for i in range(12)])),
    }
    for intervention in ("LAUNCH", "GO_DARK"):
        scenarios[f"arms_{intervention}"] = _config(panel, intervention=intervention)
        scenarios[f"zero_volume_{intervention}"] = _config(
            thirteen, intervention=intervention
        )
        scenarios[f"without_zero_volume_{intervention}"] = _config(
            thirteen[thirteen["unit"] != 12], intervention=intervention
        )
    return scenarios


def _forced() -> dict[str, dict[str, Any]]:
    panel = _panel()
    volume = _training_volume(panel)
    ranked = volume.sort_values(ascending=False)
    meets_target = list(
        ranked.index[: int((ranked.cumsum() < 0.2 * ranked.sum()).sum()) + 1]
    )
    big = cast(int, volume.idxmax())
    thirteen = _panel(n_units=13)
    thirteen.loc[thirteen["unit"] == 12, "conversions"] = 0.0
    scenarios: dict[str, dict[str, Any]] = {
        "forced_overrides_cap": _config(
            panel,
            max_geo_share=float(volume.max() / volume.sum()),
            forced_holdout_geos=[big],
        ),
        "forced_big_without_cap": _config(panel, forced_holdout_geos=[big]),
        "forced_holdout_empties_exposed": _config(
            thirteen, forced_holdout_geos=list(range(12))
        ),
        "forced_exposed_without_volume": _config(thirteen, forced_exposed_geos=[12]),
        "forced_exposed_below_target": _config(
            thirteen, forced_exposed_geos=list(range(1, 12))
        ),
    }
    for intervention in ("LAUNCH", "GO_DARK"):
        scenarios[f"forced_arms_{intervention}"] = _config(
            panel,
            intervention=intervention,
            forced_holdout_geos=[0],
            forced_exposed_geos=[1],
        )
        scenarios[f"forced_meets_target_{intervention}"] = _config(
            panel, intervention=intervention, forced_holdout_geos=meets_target
        )
    return scenarios


def _determinism() -> dict[str, dict[str, Any]]:
    panel = _panel()
    shuffled = panel.sample(frac=1.0, random_state=3).reset_index(drop=True)
    reserved = (panel["ds"] > _END - pd.Timedelta(days=7)) & (panel["ds"] <= _END)
    post = panel["ds"] > _END
    fitted: dict[str, Any] = {
        "intervention": "LAUNCH",
        "estimator": "ASC",
        "inference": [Placebo(ci_method="clt")],
    }
    scenarios: dict[str, dict[str, Any]] = {
        "asc_placebo": _config(panel, **fitted),
        "asc_placebo_reserved_altered": _config(
            panel.assign(
                conversions=np.where(
                    reserved, panel["conversions"] * 3 + 7, panel["conversions"]
                )
            ),
            **fitted,
        ),
        "asc_placebo_post_altered": _config(
            panel.assign(
                conversions=np.where(
                    post, panel["conversions"] * 5, panel["conversions"]
                )
            ),
            **fitted,
        ),
    }
    for intervention in ("LAUNCH", "GO_DARK"):
        scenarios[f"shuffled_{intervention}"] = _config(
            shuffled, intervention=intervention
        )
    return scenarios


def _detectability() -> dict[str, dict[str, Any]]:
    panel = _panel()
    return {
        "one_treated_asc_default": _config(panel, holdout_share=0.05, inference=None),
        "launch_asdid_default": _config(panel, intervention="LAUNCH", inference=None),
        "explicit_overrides": _config(
            panel,
            intervention="LAUNCH",
            estimator="SDID_noTW",
            confidence_level=0.90,
            ci_tails="lower",
            target_power=0.9,
            inference=[Bootstrap(iterations=20, seed=7)],
            effect_sizes=[1.0, 5.0],
            effect_scale="average",
        ),
        "sc_mean_aggregation": _config(
            panel, intervention="LAUNCH", estimator="SC", inference=None
        ),
        "asc_sum_aggregation": _config(
            panel, intervention="LAUNCH", estimator="ASC", aggregation_method="sum"
        ),
        "go_dark_upper_tail": _config(
            panel,
            ci_tails="upper",
            inference=None,
            effect_sizes=[-5.0, 0.0],
            effect_scale="average",
        ),
        "relative_power_curve": _config(
            panel,
            holdout_share=0.05,
            inference=None,
            effect_sizes=[0.05, 0.2],
            effect_scale="relative",
        ),
        "declaration_round_trip": _config(
            panel,
            intervention="LAUNCH",
            confidence_level=0.9,
            inference=[Placebo(ci_method="clt", seed=3)],
            estimator="SDID",
        ),
        "rolling_window_design": _config(
            _panel(n_days=70),
            intervention="LAUNCH",
            training_periods=56,
            evaluation_end_ds=_LONG_END,
        ),
    }


def _geo() -> dict[str, dict[str, Any]]:
    return {
        "geo_codes_LAUNCH": _geo_config("LAUNCH"),
        "geo_codes_GO_DARK": _geo_config("GO_DARK"),
        "geo_codes_insufficient": _geo_config(
            "LAUNCH", training_periods=60, inference=None
        ),
    }


SCENARIOS: tuple[Callable[[], dict[str, dict[str, Any]]], ...] = (
    _history,
    _hash_and_volume,
    _assignment,
    _forced,
    _determinism,
    _detectability,
    _geo,
)


def scenarios() -> dict[str, dict[str, Any]]:
    """Every scenario by name."""
    out: dict[str, dict[str, Any]] = {}
    for group in SCENARIOS:
        out.update(group())
    return out


def projection(record: Any) -> Any:
    """`record` with every float rounded to 9 significant digits, for a
    comparison that BLAS differences across CPUs cannot break."""
    if isinstance(record, float):
        return float(f"{record:.9g}")
    if isinstance(record, dict):
        return {key: projection(value) for key, value in record.items()}
    if isinstance(record, list):
        return [projection(value) for value in record]
    return record
