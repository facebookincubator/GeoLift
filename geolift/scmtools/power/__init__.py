# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Prospective power and MDE for a candidate SCM-family study.

Describe the study you are considering as a `StudyConfig` over historical data,
hand it to `analyze_power`, and read off how small an effect it could resolve
(`PowerAnalysis.mde`) or how likely it is to detect a given one
(`PowerAnalysis.power`). The fit happens once; both readouts are arithmetic on
the realized SEs. The calculation needs only units, periods, an outcome and a
fitted SE.

`mde_from_se` and the power model it inverts live in `mde`, which depends only
on the standard library and `scipy`.
"""

from .analysis import (
    analyze_power,
    MdeResult,
    PowerAnalysis,
    PowerAnalysisStatus,
    PowerPoint,
    PowerResult,
)
from .mde import mde_from_se

__all__ = [
    "PowerAnalysis",
    "PowerAnalysisStatus",
    "MdeResult",
    "PowerPoint",
    "PowerResult",
    "analyze_power",
    "mde_from_se",
]
