# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
#
# One method-name vocabulary shared across every SCMTools benchmark runner, so a
# `--methods` string works with every command. Runners map these names onto their own
# model dispatch. The module holds plain strings with no dependencies, so any runner
# can import it.

from __future__ import annotations

from collections.abc import Sequence

# The method categories a run can select via `--category`. `PLUGIN` holds the
# estimators a runner was given as plug-ins (`plugins.py`).
SCMTOOLS: str = "SCMTools"
EXTERNAL: str = "External"
PLUGIN: str = "Plugin"
CATEGORIES: tuple[str, ...] = (SCMTOOLS, EXTERNAL, PLUGIN)

# Shared SCMTools estimator names. The SC and ASC variants aggregate treated units when
# n_treated>1; the SDID and GSDID variants are native multi-treated. As with
# `SDID_noTW` / `GSDID_noTW` (`use_time_weights=False`), the bare name keeps the unit
# intercept (`fit_intercept=True`) and `_noInt` drops it: `SC` and `ASC` are the
# library defaults.
SC: str = "SC"
SC_NOINT: str = "SC_noInt"
ASC: str = "ASC"
ASC_NOINT: str = "ASC_noInt"
SDID: str = "SDID"
SDID_NOTW: str = "SDID_noTW"
GSDID: str = "GSDID"
GSDID_NOTW: str = "GSDID_noTW"
SCMTOOLS_METHODS: tuple[str, ...] = (
    SC,
    SC_NOINT,
    ASC_NOINT,
    ASC,
    SDID,
    SDID_NOTW,
    GSDID,
    GSDID_NOTW,
)

# CV-selected methods: one row per held-out CV data-split objective. Each picks an
# estimator per panel on held-out cross-validation error and reports it in the
# estimate's label as `CV[<estimator>]`.
CV_ROLLING: str = "CV_rolling"
CV_FISSION: str = "CV_fission"
CV_METHODS: tuple[str, ...] = (CV_ROLLING, CV_FISSION)

# Shared external geo-experiment tool names. Not every runner
# wires every tool; each runner declares the subset it actually supports.
GEOLIFT_LEGACY: str = "GeoLift-Legacy"
CAUSALPY: str = "CausalPy"
GOOGLEMM: str = "GoogleMM"
CAUSALIMPACT: str = "CausalImpact"
MERIDIAN_GEOX: str = "MeridianGeoX"
FECT_GSYNTH: str = "FectGsynth"
DIFF_DIFF_SDID_PLACEBO: str = "DiffDiffSDID_placebo"
DIFF_DIFF_SDID_BOOTSTRAP: str = "DiffDiffSDID_bootstrap"
AZCAUSAL_ASDID_PLACEBO: str = "AzcausalASDID_placebo"
AZCAUSAL_ASDID_JACKKNIFE: str = "AzcausalASDID_jackknife"
AZCAUSAL_SDID_PLACEBO: str = "AzcausalSDID_placebo"
AZCAUSAL_SDID_JACKKNIFE: str = "AzcausalSDID_jackknife"
EXTERNAL_METHODS: tuple[str, ...] = (
    GEOLIFT_LEGACY,
    CAUSALPY,
    GOOGLEMM,
    CAUSALIMPACT,
    MERIDIAN_GEOX,
    FECT_GSYNTH,
    DIFF_DIFF_SDID_PLACEBO,
    DIFF_DIFF_SDID_BOOTSTRAP,
    AZCAUSAL_ASDID_PLACEBO,
    AZCAUSAL_ASDID_JACKKNIFE,
    AZCAUSAL_SDID_PLACEBO,
    AZCAUSAL_SDID_JACKKNIFE,
)


# Class-name aliases: shared bare name -> the SCMTools model-class name used by the
# class-name-based runners (estimator_selection, heterogeneous_effects,
# benchmark_external). Lets those runners accept the shared vocabulary without
# changing their internal class-name dispatch or output labels.
_CLASS_ALIAS: dict[str, str] = {
    "SC": "SCModel",
    "ASC": "ASCModel",
    "RegSC": "RegularizedSCModel",
    "SDID": "SDIDModel",
    "GSDID": "GSDIDModel",
    "DID": "DIDModel",
    "Mean2": "Mean2Model",
}


def to_class_name(name: str) -> str:
    """Translate a shared bare method name to its SCMTools class name. Anything not a
    known bare name (e.g. an already-qualified ``SCModel``) passes through unchanged,
    so runners accept both the shared vocabulary and full class names."""
    return _CLASS_ALIAS.get(name, name)


def _pool_for_categories(
    category: str, order: Sequence[str], category_of: dict[str, str]
) -> list[str]:
    """Names (in ``order``) whose category is in the comma-separated ``category``.
    Raises ``ValueError`` on an unknown category."""
    cats = [c.strip() for c in category.split(",") if c.strip()]
    unknown = [c for c in cats if c not in CATEGORIES]
    if unknown:
        raise ValueError(
            f"unknown --category {unknown}; choose from {list(CATEGORIES)}"
        )
    return [name for name in order if category_of[name] in cats]


def _validate_methods(
    methods: str,
    order: Sequence[str],
    category_of: dict[str, str],
    pool: list[str] | None,
    category: str | None,
) -> list[str]:
    """Parse the comma-separated ``methods`` into a validated, ordered list. Raises if
    a name is unknown or (when a ``--category`` pool is set) lies outside it."""
    want = [m.strip() for m in methods.split(",") if m.strip()]
    unknown = [m for m in want if m not in category_of]
    if unknown:
        raise ValueError(f"unknown method(s) {unknown}; available: {list(order)}")
    if pool is not None:
        outside = [m for m in want if m not in set(pool)]
        if outside:
            raise ValueError(f"method(s) {outside} are not in --category {category}")
    return want


def resolve_methods(
    category: str | None,
    methods: str | None,
    available: Sequence[tuple[str, str]],
    default: Sequence[str] | None = None,
) -> list[str]:
    """Resolve the `--category` / `--methods` flags into an ordered list of methods.

    ``available`` is the runner's full method universe as ordered ``(name, category)``
    pairs -- built from the shared names above plus any runner-specific extras (e.g.
    canonical's ``RegSC``/``DID``/``Mean2``), each
    tagged ``SCMTOOLS`` or ``EXTERNAL``.

    Semantics:
      - neither flag: return ``default`` (or all of ``available`` if no default).
      - ``--category`` only: every available method in the named category(ies).
      - ``--methods`` only: exactly those names (validated against ``available``).
      - both: ``--methods``, additionally required to lie within ``--category``.

    ``--category`` accepts a comma-separated subset of ``CATEGORIES`` (so a single run
    can request ``SCMTools,External``). Unknown categories or method names raise
    ``ValueError`` with the valid set, rather than silently dropping them.
    """
    order: list[str] = [name for name, _ in available]
    category_of: dict[str, str] = dict(available)
    pool = (
        None if category is None else _pool_for_categories(category, order, category_of)
    )
    if methods is not None:
        return _validate_methods(methods, order, category_of, pool, category)
    if pool is not None:
        return pool
    return list(default) if default is not None else list(order)
