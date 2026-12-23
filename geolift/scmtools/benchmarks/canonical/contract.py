# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""The benchmark contract: what a method consumes and returns.

This module is the estimator-agnostic core of the canonical suite and imports
nothing from SCMTools (only ``pandas`` for the panel frame). A method consumes a
``PanelData`` (a panel with unit / period / outcome / treated-and-post columns)
and returns an ``Estimate``: a point estimate and an interval at level ``1 - alpha``
on the panel's reporting scale (relative percent for the
positive-mean count/revenue families; level for the symmetric Gaussian family).

Keeping this file dependency-light is deliberate: the generator, scenarios,
scoring and reporting all build on it, so the whole core lifts out and runs against
any estimator, with or without SCMTools (the SCMTools bindings live in
``adapters.py`` / ``runner.py``).
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Protocol

import pandas as pd

# Outcome family -> reporting scale. Percent scale applies to the positive-mean
# families; the symmetric-continuous family is reported on the level scale.
FAMILY_SCALE: dict[str, str] = {
    "counts": "relative",
    "revenue": "relative",
    "gaussian": "level",
}


def scale_for(family: str) -> str:
    try:
        return FAMILY_SCALE[family]
    except KeyError:
        raise ValueError(
            f"unknown outcome family {family!r}; expected one of {sorted(FAMILY_SCALE)}"
        )


@dataclass(frozen=True)
class PanelData:
    """A generated panel plus the ground truth needed to score a fit.

    ``df`` is long-format with one row per (unit, period). ``treatment_var`` is the
    UNIT-level {0,1} column (1 for treated units, every period); ``post_periods`` are
    the integer post-treatment periods. ``true_tau`` is the estimand target already
    on ``scale``: total incremental outcome divided by total counterfactual outcome
    across treated post-period cells for ``relative``, or mean incremental outcome
    per treated post-period cell for ``level``.
    """

    df: pd.DataFrame
    outcome_var: str
    unit_id_var: str
    date_var: str
    treatment_var: str
    treatment_ds: pd.Timestamp
    post_periods: list[int]
    family: str
    scale: str
    true_tau: float
    true_cf_mean: float
    n_treated: int
    n_control: int


@dataclass
class Estimate:
    """A method's answer for one panel, on the panel's reporting scale.

    ``tau_hat`` is the point estimate and ``[lo, hi]`` the interval at ``1 - alpha``.
    ``se`` is optional (interval-only methods leave it ``None``). A fit that failed
    to converge / produced no valid interval sets ``error`` and leaves the numbers
    ``None``; ``failed`` then reports it so scoring can count it as non-covering and
    non-rejecting rather than dropping it.
    """

    tau_hat: float | None = None
    lo: float | None = None
    hi: float | None = None
    se: float | None = None
    error: str | None = None
    # CV-selected methods only: the estimator CV picked, e.g. `"CV[GSDID]"`. None for
    # fixed methods. Reporting-only -- it does not affect scoring.
    label: str | None = None
    # How the interval was built and what it cost; None where the method carries no
    # selectable engine (DID/Mean2, the external tools). Reporting-only, but they have
    # to travel WITH the estimate: SDID-family routing is per-cell, and rebuilding
    # bounds from `se` under a different cutoff needs the df that produced them.
    engine: str | None = None
    ci_method: str | None = None
    degrees_of_freedom: float | None = None
    # Jackknife only: which units the leave-one-out drops ("all_units" or
    # "controls_only"); the engine label alone does not say.
    loo_scope: str | None = None
    # Why the requested construction cannot run on this panel's shape. Such a fit is
    # left out of scoring rather than counted as a failure, and nothing else is set.
    not_applicable: str | None = None
    seconds: float | None = None
    point_status: str | None = None
    inference_status: str | None = None
    inference_error: str | None = None
    inference_warning: str | None = None
    warning_valid_placebo_count: int | None = None
    assignment_applicability: str | None = None
    point_equivalence_status: str | None = None

    @property
    def point_available(self) -> bool:
        return self.error is None and self.tau_hat is not None

    @property
    def interval_available(self) -> bool:
        return self.point_available and self.lo is not None and self.hi is not None

    @property
    def failed(self) -> bool:
        return not self.interval_available


class Method(Protocol):
    """A panel-data estimator under test. ``name`` labels it in the scorecard."""

    name: str

    def fit(self, panel: PanelData) -> Estimate: ...
