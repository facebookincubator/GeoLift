# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Synthetic control, synthetic DiD and DiD estimators, with inference, power
analysis and experiment design.

Names load on first access, so importing the package does not import the
estimators, solvers or plotting until one is used. Requires Python 3.11 or
later; the package ships `py.typed` for type checkers.

Output:
    A model with `verbose=True`, the default, reports its fit on stdout through
    the `report` child of the package logger (`geolift.scmtools.report`),
    which does not propagate. Raise that logger's level to silence it. A handler
    you add receives the lines too, but does not stop the stdout copy. Other
    modules log to their own `__name__` loggers.

Stability and deprecation policy:
    The public API is every name in `__all__` here and in a subpackage's
    `__all__`, plus the `Warning` and `Error` base classes (qualified only, so
    a star import does not shadow the built-in `Warning`), with their
    documented arguments and attributes. Underscored names
    and modules are private and can change in any release.

    Experimental names are public but outside this policy: they can change or
    be removed in any release, and their docstrings say so. Today they are
    `StaggeredDIDModel`, `StaggeredSDIDModel` and `StaggeredGSDIDModel`, none
    validated for production inference.

    Before the first public release, a public name or argument can be renamed
    or removed without an alias; the old spelling then fails, an old keyword
    with `TypeError`.

    From the first public release on, a public name or argument is removed only
    after a deprecation cycle. For at least one minor release it keeps working
    and warns `FutureWarning`, naming its replacement and saying it will be
    removed in a future release, and its docstring says the same. It is removed
    no earlier than the next minor release after the first one that warns.
    Deprecation warnings already present in the first public release follow the
    same cycle.
"""

from __future__ import annotations

import importlib
from typing import TYPE_CHECKING

# The last release, or on `main` the next patch's dev version; the
# distribution's `pyproject.toml` reads it. Only a maintainer changes it.
__version__ = "1.0.2.dev0"

# Public name -> the submodule that defines it.
_EXPORTS: dict[str, str] = {
    "AggregationMethod": "configs",
    "ModelConfig": "configs",
    "PlotConfig": "configs",
    "StaggeredCellConfig": "configs",
    "StaggeredCells": "configs",
    "StaggeredStudyConfig": "configs",
    "StudyConfig": "configs",
    "CandidateMethod": "design",
    "CandidateSource": "design",
    "DesignCandidate": "design",
    "DesignCandidatesResult": "design",
    "design_candidates": "design",
    "evaluate_design_candidate": "design",
    "DesignConfig": "design",
    "DesignResult": "design",
    "Detectability": "design",
    "ExcludedUnit": "design",
    "HistoricalWindow": "design",
    "design_study": "design",
    "model_from_specification": "design",
    "InferenceWarning": "exceptions",
    "NumericalError": "exceptions",
    "Bootstrap": "inference.config",
    "Conformal": "inference.config",
    "Jackknife": "inference.config",
    "Permutation": "inference.config",
    "Placebo": "inference.config",
    "inference_to_dict": "inference.config",
    "InferenceResult": "inference.result",
    "StaggeredBootstrap": "inference.staggered_bootstrap",
    "StaggeredPlacebo": "inference.staggered_placebo",
    "ASCModel": "methods.asc_model",
    "GSDIDModel": "methods.gsdid_model",
    "DIDModel": "methods.did_model",
    "FitResult": "methods.fit_result",
    "Mean2Model": "methods.mean2_model",
    "RegularizedSCModel": "methods.regularized",
    "SCModel": "methods.sc_model",
    "SDIDModel": "methods.sdid_model",
    "StaggeredDIDModel": "methods.staggered_did_model",
    "StaggeredGSDIDModel": "methods.staggered_sdid_model",
    "StaggeredSDIDModel": "methods.staggered_sdid_model",
    "PowerAnalysis": "power",
    "analyze_power": "power",
    "mde_from_se": "power",
    "CVSelection": "selection.cv.select",
    "select_estimator_by_cv": "selection.cv.select",
}

# Public but kept out of `__all__`, so a star import does not shadow the
# built-in `Warning`; the `SCMTools*` names are aliases kept for existing code.
_QUALIFIED: dict[str, str] = {
    "Error": "exceptions",
    "Warning": "exceptions",
    "SCMToolsError": "exceptions",
    "SCMToolsWarning": "exceptions",
    "_call_boundary": "exceptions",
    "_untagged": "exceptions",
}

# Public submodules, loaded on first access.
_SUBMODULES: tuple[str, ...] = ("datasets",)

__all__ = ["__version__", *_SUBMODULES, *sorted(_EXPORTS)]


def __getattr__(name: str) -> object:
    if name in _SUBMODULES:
        return importlib.import_module(f".{name}", __name__)
    module = _EXPORTS.get(name) or _QUALIFIED.get(name)
    if module is None:
        raise AttributeError(f"module {__name__!r} has no attribute {name!r}")
    value = getattr(importlib.import_module(f".{module}", __name__), name)
    if name.endswith("Model"):
        # `_model_base` guards the optional engine switch in `internal/`.
        from .methods._model_base import model_class

        value = model_class(value)
    return value


def __dir__() -> list[str]:
    return __all__


if TYPE_CHECKING:
    # Static checkers see the names here; at runtime `__getattr__` loads them.
    from . import datasets  # noqa: F401
    from .configs import (  # noqa: F401
        AggregationMethod,
        ModelConfig,
        PlotConfig,
        StaggeredCellConfig,
        StaggeredCells,
        StaggeredStudyConfig,
        StudyConfig,
    )
    from .design import (  # noqa: F401
        CandidateMethod,
        CandidateSource,
        design_candidates,
        design_study,
        DesignCandidate,
        DesignCandidatesResult,
        DesignConfig,
        DesignResult,
        Detectability,
        evaluate_design_candidate,
        ExcludedUnit,
        HistoricalWindow,
        model_from_specification,
    )
    from .exceptions import (  # noqa: F401
        _call_boundary,
        _untagged,
        Error,
        InferenceWarning,
        NumericalError,
        SCMToolsError,
        SCMToolsWarning,
        Warning,
    )
    from .inference.config import (  # noqa: F401
        Bootstrap,
        Conformal,
        inference_to_dict,
        Jackknife,
        Permutation,
        Placebo,
    )
    from .inference.result import InferenceResult  # noqa: F401
    from .inference.staggered_bootstrap import StaggeredBootstrap  # noqa: F401
    from .inference.staggered_placebo import StaggeredPlacebo  # noqa: F401
    from .methods.asc_model import ASCModel  # noqa: F401
    from .methods.did_model import DIDModel  # noqa: F401
    from .methods.fit_result import FitResult  # noqa: F401
    from .methods.gsdid_model import GSDIDModel  # noqa: F401
    from .methods.mean2_model import Mean2Model  # noqa: F401
    from .methods.regularized import RegularizedSCModel  # noqa: F401
    from .methods.sc_model import SCModel  # noqa: F401
    from .methods.sdid_model import SDIDModel  # noqa: F401
    from .methods.staggered_did_model import StaggeredDIDModel  # noqa: F401
    from .methods.staggered_sdid_model import (  # noqa: F401
        StaggeredGSDIDModel,
        StaggeredSDIDModel,
    )
    from .power import analyze_power, mde_from_se, PowerAnalysis  # noqa: F401
    from .selection.cv.select import CVSelection, select_estimator_by_cv  # noqa: F401
