# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Geo experiment design and analysis on top of SCMTools.

GeoLift speaks geo and Study Declaration terms and reaches SCMTools only through
its top-level public names, so the statistics library stays free of geo terms.
Names load on first access, as in SCMTools.

Examples:
    A GO_DARK study end to end on a synthetic panel of 24 geos: design it
    on history, save the settings before it starts, declare it from them, then
    analyze it once it ends. The holdout share and the training history have
    no defaults; choose them for the study.

    >>> from datetime import datetime
    >>> from zoneinfo import ZoneInfo
    >>> import numpy as np
    >>> import pandas as pd
    >>> from geolift.scmtools import Placebo
    >>> from geolift import (
    ...     ALL_OTHER_GEOS,
    ...     analyze_geo_study,
    ...     design_geo_study,
    ...     GeoDesignConfig,
    ...     Intervention,
    ...     SavedSettings,
    ... )
    >>> rng = np.random.default_rng(0)
    >>> days = pd.date_range("2026-01-01", "2026-03-05")
    >>> cycle = 5 * np.sin(2 * np.pi * np.arange(len(days)) / 7)
    >>> panel = pd.concat(
    ...     [
    ...         pd.DataFrame(
    ...             {
    ...                 "geo": f"geo_{i:02d}",
    ...                 "ds": days,
    ...                 "y": 100 + 15 * i + cycle + rng.normal(0, 0.5, len(days)),
    ...             }
    ...         )
    ...         for i in range(24)
    ...     ],
    ...     ignore_index=True,
    ... )

    Design on the 50 days before the study: 40 to fit, the last 10 for a
    one-fit MDE.

    >>> design = design_geo_study(
    ...     GeoDesignConfig(
    ...         panel=panel[panel["ds"] < "2026-02-20"],
    ...         outcome_var="y",
    ...         geo_var="geo",
    ...         date_var="ds",
    ...         intervention=Intervention.GO_DARK,
    ...         holdout_share=0.25,
    ...         training_periods=40,
    ...         test_periods=10,
    ...         mde_windows=1,
    ...         inference=[Placebo(ci_method="clt")],
    ...     )
    ... )
    >>> design.assignment_status
    'assigned'

    Save the settings as JSON for a study from midnight Pacific on February 20
    to noon Pacific on March 5, then declare it with the holdout as
    `exclusion_geo`.

    >>> settings = SavedSettings.from_design(
    ...     design,
    ...     start_time=datetime(2026, 2, 20, tzinfo=ZoneInfo("America/Los_Angeles")),
    ...     end_time=datetime(2026, 3, 5, 12, tzinfo=ZoneInfo("America/Los_Angeles")),
    ... )
    >>> saved = settings.to_json()
    >>> declaration = settings.to_declaration(
    ...     name="Spring go-dark", cell_name="holdout", adaccounts=["1"]
    ... )
    >>> declaration.cell.exclusion_geo == settings.holdout_geos
    True

    Going dark costs the holdout geos 10 a day once the study starts.

    >>> dark = panel["geo"].isin(design.holdout_geos) & (panel["ds"] >= "2026-02-20")
    >>> panel.loc[dark, "y"] -= 10

    Analyze with every other panel geo as the exposed arm; `verbose=False`
    hides the fit's progress report.

    >>> analysis = analyze_geo_study(
    ...     panel,
    ...     SavedSettings.from_json(saved),
    ...     exposed=ALL_OTHER_GEOS,
    ...     outcome_var="y",
    ...     geo_var="geo",
    ...     date_var="ds",
    ...     verbose=False,
    ... )
    >>> analysis.status
    'succeeded'
    >>> analysis.treatment_ds.date().isoformat(), analysis.post_end_ds.date().isoformat()
    ('2026-02-20', '2026-03-05')
    >>> round(analysis.result.att), analysis.result.is_significant
    (-10, True)
    >>> analysis.settings.exposed_geos == analysis.exposed_geos
    True
"""

from __future__ import annotations

import importlib
from typing import TYPE_CHECKING

from .scmtools import __version__

# Public name -> the submodule that defines it.
_EXPORTS: dict[str, str] = {
    "ALL_OTHER_GEOS": "analysis",
    "DEFAULT_TIMEZONE": "analysis",
    "GeoAnalysis": "analysis",
    "SelectionRecord": "analysis",
    "analyze_geo_study": "analysis",
    "SavedSettings": "declaration",
    "StudyCell": "declaration",
    "StudyDeclaration": "declaration",
    "CandidateMethod": "scmtools",
    "GeoDesignCandidate": "candidates",
    "GeoDesignCandidatesResult": "candidates",
    "design_geo_candidates": "candidates",
    "evaluate_geo_design_candidate": "candidates",
    "Columns": "design",
    "ExcludedGeo": "design",
    "GeoDesignConfig": "design",
    "GeoDesignResult": "design",
    "Intervention": "design",
    "design_geo_study": "design",
    "COMSCORE_MARKET": "geo",
    "GeoCodeSplit": "geo",
    "GeoLevel": "geo",
    "KNOWN_GEO_LEVELS": "geo",
    "US_STATE": "geo",
    "US_ZIP_CODE": "geo",
    "check_daily_calendar": "geo",
    "check_holdout_codes": "geo",
    "geo_level": "geo",
    "geo_study_config": "geo",
    "known_levels": "geo",
    "split_geo_codes": "geo",
    "treated_and_donor_geos": "geo",
    "Connection": "submission",
    "GeoStudy": "submission",
    "StudyDeclarationAPIError": "submission",
    "SubmitArgs": "submission",
    "read_geo_study": "submission",
    "reconcile_settings": "submission",
    "stop_geo_study": "submission",
    "submit_geo_study": "submission",
    "update_geo_study": "submission",
}

# The base warning and error classes: public but kept out of `__all__`, so a
# star import does not shadow the built-in `Warning`.
_QUALIFIED: dict[str, str] = {"Error": "scmtools", "Warning": "scmtools"}

# Public submodules, loaded on first access.
_SUBMODULES: tuple[str, ...] = ("datasets",)

__all__: list[str] = ["__version__", *_SUBMODULES, *sorted(_EXPORTS)]


def __getattr__(name: str) -> object:
    if name in _SUBMODULES:
        return importlib.import_module(f".{name}", __name__)
    module = _EXPORTS.get(name) or _QUALIFIED.get(name)
    if module is None:
        raise AttributeError(f"module {__name__!r} has no attribute {name!r}")
    return getattr(importlib.import_module(f".{module}", __name__), name)


def __dir__() -> list[str]:
    return __all__


if TYPE_CHECKING:
    from . import datasets  # noqa: F401
    from .analysis import (  # noqa: F401
        ALL_OTHER_GEOS,
        analyze_geo_study,
        DEFAULT_TIMEZONE,
        GeoAnalysis,
        SelectionRecord,
    )
    from .candidates import (  # noqa: F401
        design_geo_candidates,
        evaluate_geo_design_candidate,
        GeoDesignCandidate,
        GeoDesignCandidatesResult,
    )
    from .declaration import SavedSettings, StudyCell, StudyDeclaration  # noqa: F401
    from .design import (  # noqa: F401
        Columns,
        design_geo_study,
        ExcludedGeo,
        GeoDesignConfig,
        GeoDesignResult,
        Intervention,
    )
    from .geo import (  # noqa: F401
        check_daily_calendar,
        check_holdout_codes,
        COMSCORE_MARKET,
        geo_level,
        geo_study_config,
        GeoCodeSplit,
        GeoLevel,
        KNOWN_GEO_LEVELS,
        known_levels,
        split_geo_codes,
        treated_and_donor_geos,
        US_STATE,
        US_ZIP_CODE,
    )
    from .scmtools import CandidateMethod  # noqa: F401
    from .submission import (  # noqa: F401
        Connection,
        GeoStudy,
        read_geo_study,
        reconcile_settings,
        stop_geo_study,
        StudyDeclarationAPIError,
        submit_geo_study,
        SubmitArgs,
        update_geo_study,
    )
