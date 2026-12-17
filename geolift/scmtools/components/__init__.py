# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""SCMTools model components: building blocks composed by SC-family estimators.

The classes here are weight estimators (`BaseWeightsEstimator` and its
subclasses), the linear `CounterfactualBuilder`, and `WeightedTWFEEstimator`
for the SDID scalar τ̂ (or any weighted-TWFE effect of pre-fit unit and time
weights). `SCModel`, `SDIDModel`, `RegularizedSCModel`, `ASCModel`, etc.
compose them.

The weight estimators are axis-blind: they take generic `(y, X)` and produce
weights. The model knows which axis it wants (unit vs time) and does the
slice/transpose before calling `.fit()`. Any concrete weight estimator can
be used for either axis without modification."""

from .counterfactual import CounterfactualBuilder, WeightedTWFEEstimator
from .weights import (
    AugSCWeightEstimator,
    BaseWeightsEstimator,
    MSPEWeightEstimator,
    RegularizedSCWeightEstimator,
)

__all__ = [
    "AugSCWeightEstimator",
    "BaseWeightsEstimator",
    "CounterfactualBuilder",
    "MSPEWeightEstimator",
    "RegularizedSCWeightEstimator",
    "WeightedTWFEEstimator",
]
