# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Generalized pivotal quantity (GPQ) intervals on the design's analytical MDE
and power.

The MDE reads K windows: each window's SE and its no-effect estimate. With
SEbar their mean SE, RMS the root mean square of the estimates, v the SE growth
under an effect and c the test's cutoff, power at effect d is
`Phi((d - c x SE(d)) / S)` with `SE(d)^2 = SEbar^2 + v x d^2` and
`S = max(SEbar, RMS)`; one window is `S = SE` and v = 0. Each draw replaces
SEbar and RMS by pivots:

    noise   sigma* = RMS x sqrt(K / Q1),        Q1 ~ chi2(K)
    SE      tau*   = SEbar x sqrt(K d / Q2),    Q2 ~ chi2(K d)

with d estimated from the windows' own SEs by moments, `2 x mean(SE^2)^2 /
var(SE^2)`, bounded to [1, engine df]: window-to-window dispersion only adds
to the engine's SE uncertainty. One window, or SEs that do not vary, keep the
engine df. The SE pivot is exact for the quadratic mean of the SEs, so using it for their mean
is an approximation. One window uses the SE pivot alone. The interval is the
draws' `alpha/2` and `1 - alpha/2` order statistics, and the power band takes
the same order statistics at each effect.

With 2 or more windows the MDE interval covered about 87-94% at nominal 95% on
stationary synthetic panels (ASC and GSDID, 2 and 4 windows), lowest with 2
windows; the one-window interval's coverage was not validated. The intervals
assume independent windows from one stationary process with normal estimates.
They do not cover drift between windows, dependence between adjacent windows,
the reuse of the periods the assignment was selected on, bias in the SE, or
uncertainty in v, which is held fixed.
"""

from __future__ import annotations

import math
from collections.abc import Sequence

import numpy as np
from scipy import stats

DRAWS = 2_000
SEED = 0


def interval_draws(
    *,
    windows: int,
    degrees_of_freedom: float,
    mean_se: float,
    rms: float,
) -> tuple[np.ndarray, np.ndarray]:
    """Per-draw `(tau, spread)`, the pivoted SEbar and S. Seeded, so every call
    returns the same draws."""
    rng = np.random.default_rng(SEED)
    noise = rng.chisquare(windows, DRAWS)
    dof = windows * degrees_of_freedom
    tau = mean_se * np.sqrt(dof / rng.chisquare(dof, DRAWS))
    spread = tau if windows == 1 else np.maximum(tau, rms * np.sqrt(windows / noise))
    return tau, spread


def bounds(values: np.ndarray, alpha: float) -> tuple[float, float]:
    """The `alpha/2` and `1 - alpha/2` order statistics of `values`."""
    ordered = np.sort(values)
    # Rounding first keeps 1 - 0.95 from picking the next order statistic.
    low = max(math.ceil(round(len(ordered) * alpha / 2, 9)) - 1, 0)
    # The upper end is the k-th largest: the band crosses target exactly at both ends.
    return float(ordered[low]), float(ordered[-1 - low])


def mde_bounds(
    draws: tuple[np.ndarray, np.ndarray],
    v: float,
    critical: float,
    z_power: float,
    alpha: float,
) -> tuple[float, float]:
    """Interval on the MDE, each draw solving `d - z x S = c x SE(d)`; needs
    `c^2 x v < 1`, as the point MDE does."""
    tau, spread = draws
    a = 1.0 - critical**2 * v
    zs = z_power * spread
    return bounds((zs + critical * np.sqrt(v * zs**2 + a * tau**2)) / a, alpha)


def power_bounds(
    draws: tuple[np.ndarray, np.ndarray],
    v: float,
    critical: float,
    signed_effects: Sequence[float],
    alpha: float,
) -> list[tuple[float, float]]:
    """Power band at each effect, signed toward the tested direction."""
    tau, spread = draws
    return [
        bounds(
            stats.norm.cdf(
                (effect - critical * np.sqrt(tau**2 + v * effect**2)) / spread
            ),
            alpha,
        )
        for effect in signed_effects
    ]
