# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Estimators that a benchmark runs without the package shipping them.

Pass `Plugin`s to `main(plugins=...)` of the Triple Whale or canonical runner to
make them selectable by name with `--methods` (or `--category Plugin` in the
canonical runner). They are off by default. A plug-in builds a model with the
`fit(study=...)` and `result()` interface of the package's models and names the
interval that model reports. The runners send plug-ins to worker processes, so a
plug-in's functions must be defined at module level.
"""

from __future__ import annotations

from collections.abc import Callable, Collection, Sequence
from dataclasses import dataclass
from typing import Any, Protocol

from ..configs import StudyConfig
from ..methods.fit_result import FitResult


class PluginModel(Protocol):
    def fit(self, *, study: StudyConfig) -> Any: ...

    def result(self) -> FitResult: ...


@dataclass(frozen=True)
class PluginFit:
    """One plug-in fit, in the outcome's units."""

    att: float
    lower: float
    upper: float
    se: float | None
    degrees_of_freedom: float | None


@dataclass(frozen=True)
class Plugin:
    """An estimator a runner can fit by name.

    `build(confidence_level)` returns an unfitted model. `interval` is the
    `(engine, ci_method)` behind its interval, and `degrees_of_freedom` reads a
    fitted model's Student-t degrees of freedom, or None for a normal interval.
    """

    name: str
    build: Callable[[float], PluginModel]
    interval: tuple[str, str]
    degrees_of_freedom: Callable[[Any], float | None]

    def fit(self, study: StudyConfig, confidence_level: float) -> PluginFit:
        model = self.build(confidence_level)
        model.fit(study=study)
        result = model.result()
        lower, upper = result.ci
        return PluginFit(
            att=result.att,
            lower=lower,
            upper=upper,
            se=result.se,
            degrees_of_freedom=self.degrees_of_freedom(model),
        )


def by_name(plugins: Sequence[Plugin], taken: Collection[str]) -> dict[str, Plugin]:
    """Index `plugins` by name. A name the runner already uses, or two plug-ins with
    one name, raises."""
    named: dict[str, Plugin] = {}
    for plugin in plugins:
        if plugin.name in taken or plugin.name in named:
            raise ValueError(f"plug-in method name {plugin.name!r} is already in use")
        named[plugin.name] = plugin
    return named
