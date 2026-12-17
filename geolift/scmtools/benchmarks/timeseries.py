# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Shared time-series helpers for the benchmark DGPs (numpy-only, no SCMTools).

Holds the stationary AR(p) generator used by both the generic DGPs (``dgps.py``) and
the canonical suite (``canonical/generator.py``).
"""

from __future__ import annotations

import math

import numpy as np


def ar_process(
    rng: np.random.Generator,
    n_units: int,
    n_per: int,
    coeffs: float | tuple[float, ...],
    sd: float,
) -> np.ndarray:
    """Stationary AR(p) series of shape ``(n_units, n_per)`` with innovation SD ``sd``.

    ``coeffs`` is a scalar AR(1) coefficient or a ``(phi_1, ..., phi_p)`` tuple. AR(1)
    starts from the closed-form steady state; AR(p>1) burns in from zero over 200
    steps. Raises ``ValueError`` if the process is non-stationary (a companion-matrix
    root on/outside the unit circle).
    """
    phi = (
        (float(coeffs),)
        if isinstance(coeffs, (int, float))
        else tuple(float(c) for c in coeffs)
    )
    if len(phi) == 1:
        rho = phi[0]
        if not abs(rho) < 1.0:
            raise ValueError(f"AR(1) coefficient {rho} is non-stationary (|phi| >= 1)")
        e = np.empty((n_units, n_per))
        e[:, 0] = rng.normal(0.0, sd / math.sqrt(1.0 - rho * rho), n_units)
        for t in range(1, n_per):
            e[:, t] = rho * e[:, t - 1] + rng.normal(0.0, sd, n_units)
        return e

    p = len(phi)
    companion = np.zeros((p, p))
    companion[0, :] = phi
    for i in range(1, p):
        companion[i, i - 1] = 1.0
    if float(np.max(np.abs(np.linalg.eigvals(companion)))) >= 1.0:
        raise ValueError(f"AR({p}) coefficients {phi} are non-stationary")
    burn = 200
    buf = np.zeros((n_units, n_per + burn))
    for t in range(n_per + burn):
        ar: np.ndarray = np.zeros(n_units)
        for k in range(p):
            if t - 1 - k >= 0:
                ar = ar + phi[k] * buf[:, t - 1 - k]
        buf[:, t] = ar + rng.normal(0.0, sd, n_units)
    return buf[:, burn:]
