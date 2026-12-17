# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Progress + ETA helpers for the long benchmark runs (stdlib only).

A runner constructs a ``Progress`` over the total work (optionally cost-weighted),
calls ``advance(weight)`` after each completed unit (cell / scenario), and logs
``line()`` -- a live "% done | elapsed | ~time left" string. The ETA is a
completed-fraction projection refined after every unit; when units have very different
costs (e.g. multi-treated cells scale with ``n_treated``), pass a per-unit ``weight``
so the projection tracks remaining COST rather than remaining count. Kept dependency-
free so every runner can import it.
"""

from __future__ import annotations

import time
from collections.abc import Callable


def hms(seconds: float) -> str:
    """Compact duration string: ``9s`` / ``4m12s`` / ``1h04m`` (seconds dropped once
    hours are shown). Negative inputs clamp to 0."""
    s = round(seconds)
    if s < 0:
        s = 0
    h, rem = divmod(s, 3600)
    m, sec = divmod(rem, 60)
    if h:
        return f"{h}h{m:02d}m"
    if m:
        return f"{m}m{sec:02d}s"
    return f"{sec}s"


def eta_seconds(
    done_weight: float, total_weight: float, elapsed_s: float
) -> float | None:
    """Projected seconds remaining from the completed-weight fraction. ``None`` before
    any progress or once complete. Assumes remaining cost is proportional to remaining
    weight, so it refines as each unit completes."""
    if done_weight <= 0.0 or total_weight <= 0.0 or done_weight >= total_weight:
        return None
    return elapsed_s * (total_weight - done_weight) / done_weight


class Progress:
    """Tracks completed work and projects the time left. Cost-weighted: each unit
    carries a ``weight`` (default 1.0), so a grid of unequal-cost cells (e.g.
    ``n_treated`` 1 / 5 / 10) projects by remaining cost, not remaining count. The
    clock is injectable for testing."""

    def __init__(
        self, total_weight: float, *, clock: Callable[[], float] = time.perf_counter
    ) -> None:
        self._total = float(total_weight)
        self._done = 0.0
        self._clock = clock
        self._t0 = clock()

    def advance(self, weight: float = 1.0) -> None:
        self._done += float(weight)

    def line(self, label: str = "") -> str:
        """A one-line progress string: ``<label> | NN% | <elapsed> elapsed |
        ~<remaining> left`` (the ETA clause is omitted before any progress / at 100%)."""
        elapsed = self._clock() - self._t0
        pct = (self._done / self._total * 100.0) if self._total > 0.0 else 0.0
        head = f"{label} | " if label else ""
        eta = eta_seconds(self._done, self._total, elapsed)
        if eta is None:
            return f"{head}{pct:.0f}% | {hms(elapsed)} elapsed"
        return f"{head}{pct:.0f}% | {hms(elapsed)} elapsed | ~{hms(eta)} left"
