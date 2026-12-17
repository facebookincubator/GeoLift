# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""A simulated geo panel for documentation, demos and tests.

`simulated_example_panel` is simulated data, not real outcomes: a daily panel of
25 geos with Comscore-style codes, `com-2001` to `com-2025`, from Jul 3 to Dec
29, 2030, with log-normal geo sizes, a shared persistent factor that each geo
loads on differently, and Poisson counts. Design on history through Nov 16, 2030
and run the study Dec 16-29, 2030; seed 0 is the documented example.
`simulate_lift` gives the outcomes a study with a known effect would observe.

Examples:
    >>> from geolift.datasets import simulated_example_panel, simulate_lift
    >>> panel = simulated_example_panel()
    >>> panel.shape
    (4500, 3)
    >>> panel.columns.tolist()
    ['geo', 'date', 'conversions']
    >>> observed = simulate_lift(panel, ["com-2001"], "2030-12-16")
    >>> hit = (panel["geo"] == "com-2001") & (panel["date"] >= "2030-12-16")
    >>> bool((observed["conversions"][hit] == 0.9 * panel["conversions"][hit]).all())
    True
"""

from __future__ import annotations

from collections.abc import Collection

import numpy as np
import pandas as pd

__all__ = ["simulate_lift", "simulated_example_panel"]


def simulated_example_panel(seed: int = 0) -> pd.DataFrame:
    """The simulated example panel, one row per geo and day.

    The draws are simulated: log-normal geo sizes, a shared persistent factor
    that each geo loads on differently, and Poisson counts around them.

    Args:
        seed: Seed of the random draws; 0 is the documented example.

    Returns:
        Columns `geo` (str), `date` (daily, Jul 3 to Dec 29, 2030) and
        `conversions` (float counts).
    """
    rng = np.random.default_rng(seed)
    days = pd.date_range("2030-08-19", "2030-12-29")
    geos = [f"com-{2001 + i}" for i in range(25)]
    size = rng.lognormal(np.log(1000), 0.5, len(geos))
    factor = np.cumsum(rng.normal(0, 0.01, len(days)))
    loading = rng.normal(0, 1, len(geos))
    counts = rng.poisson(size[:, None] * np.exp(np.outer(loading, factor)))
    # Earlier history has its own stream, so the days from Aug 19 never change;
    # its factor walks backwards from Aug 19.
    history = np.random.default_rng([seed, 1])
    early = pd.date_range(end="2030-08-18", periods=47)
    back = factor[0] - np.cumsum(history.normal(0, 0.01, len(early)))[::-1]
    early_counts = history.poisson(size[:, None] * np.exp(np.outer(loading, back)))
    all_days = early.append(days)
    return pd.DataFrame(
        {
            "geo": np.repeat(geos, len(all_days)),
            "date": np.tile(all_days, len(geos)),
            "conversions": np.hstack([early_counts, counts]).ravel().astype(float),
        }
    )


def simulate_lift(
    panel: pd.DataFrame,
    holdout_geos: Collection[str],
    start: pd.Timestamp | str,
    lift: float = -0.10,
    *,
    geo_var: str = "geo",
    date_var: str = "date",
    outcome_var: str = "conversions",
) -> pd.DataFrame:
    """A copy of `panel` whose holdout geos' outcomes are multiplied by
    `1 + lift` from `start` on; `panel` is unchanged.

    Args:
        panel: One row per geo and day.
        holdout_geos: Geos whose outcome changes.
        start: First day of the effect.
        lift: Relative change, e.g. -0.10 for 10% fewer conversions, as a
            GO_DARK holdout loses when ads help.
        geo_var: Geo ID column.
        date_var: Day column.
        outcome_var: Outcome column.

    Returns:
        The changed copy.
    """
    out = panel.copy()
    hit = out[geo_var].isin(holdout_geos) & (
        pd.to_datetime(out[date_var]) >= pd.Timestamp(start)
    )
    out[outcome_var] = out[outcome_var].where(~hit, out[outcome_var] * (1 + lift))
    return out
