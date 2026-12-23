# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
#
# The SCMTools binding layer: the only part of the canonical suite that imports
# SCMTools. It wraps SCMTools estimators as `Method`s (contract.py), so the
# estimator-agnostic core stays SCMTools-free and shareable. SCMTools result objects
# are dynamically typed, so this module is intentionally pyre-unsafe; every fit is
# wrapped so a single failing cell records an error rather than aborting the run.

from __future__ import annotations

import contextlib
import importlib
import io
import multiprocessing
import warnings
from collections.abc import Callable, Generator, Sequence
from dataclasses import dataclass
from typing import Any, cast

import numpy as np

from ...configs import StudyConfig
from ...exceptions import SCMToolsWarning
from ...inference._test_inversion import _rank_test_cannot_reject
from ...inference.config import (
    Bootstrap,
    Conformal,
    InferenceSpec,
    Jackknife,
    Permutation,
    Placebo,
)
from ...methods.asc_model import ASCModel
from ...methods.did_model import DIDModel
from ...methods.gsdid_model import GSDIDModel
from ...methods.mean2_model import Mean2Model
from ...methods.regularized import RegularizedSCModel
from ...methods.sc_model import SCModel
from ...methods.sdid_model import SDIDModel
from ...selection.cv.select import CVObjective, select_estimator_by_cv
from ...utils.data_prep import DONOR_QUALITY_MESSAGE
from .. import method_vocab

# Effects-frame extraction for the analytical methods (DID/Mean2) whose CIs live in
# the effects frame, not the inference-comparison / cis frame result() reads.
from ..adapters import _scm_from_effects
from ..plugins import by_name, Plugin
from .contract import Estimate, PanelData

# All wired SCMTools estimators (staggered adoption is out of scope, so
# StaggeredDIDModel is not wired). name -> kind.
_KIND: dict[str, str] = {
    "SC": "sc",
    "SC_noInt": "sc_noint",
    "ASC": "asc",
    "ASC_noInt": "asc_noint",
    "RegSC": "reg",
    "SDID": "sdid",
    "SDID_noTW": "sdid_notw",
    "GSDID": "gsdid",
    "GSDID_noTW": "gsdid_notw",
    "DID": "did",
    "Mean2": "mean2",
}
_SCMTOOLS_METHODS: tuple[str, ...] = tuple(_KIND)
# External geo-experiment tools, wired but off by default: GeoLift-Legacy and
# CausalImpact in R, CausalPy and Google Matched Markets in Python, Google's Meridian GeoX, FectGsynth (fect's generalized SC, R) and diff-diff's
# SyntheticDiD at placebo and at pairs-bootstrap variance. GoogleMM, CausalImpact and MeridianGeoX
# report a summed-group LEVEL effect (n_treated x the per-unit mean), so their level
# fields are divided by n_treated to land on the per-unit ATT scale; GeoLift-Legacy and CausalPy already
# report the per-unit mean.
_EXTERNAL_METHODS: tuple[str, ...] = (
    "GeoLift-Legacy",
    "CausalPy",
    "GoogleMM",
    "CausalImpact",
    "MeridianGeoX",
    "FectGsynth",
    "DiffDiffSDID_placebo",
    "DiffDiffSDID_bootstrap",
    "AzcausalASDID_placebo",
    "AzcausalASDID_jackknife",
    "AzcausalSDID_placebo",
    "AzcausalSDID_jackknife",
)
_SUMMING_EXTERNAL: frozenset[str] = frozenset(
    {"GoogleMM", "CausalImpact", "MeridianGeoX"}
)
# The external-tool adapters live in `external/`, shared by every suite. They are imported by
# name at fit time, so the suite runs where they are not installed.
_EXTERNAL_ADAPTERS_MODULE: str = "..external.external_adapters"
# CV-selected methods: one row per held-out CV objective.
_CV_OBJECTIVE: dict[str, CVObjective] = {
    method_vocab.CV_ROLLING: "rolling_origin",
    method_vocab.CV_FISSION: "full_fission",
}
_CV_METHODS: tuple[str, ...] = tuple(_CV_OBJECTIVE)
# CV winner -> the `_KIND` key used to refit it.
_CV_WINNER: dict[str, str] = {
    "SC": "sc",
    "SC_noInt": "sc_noint",
    "ASC": "asc",
    "ASC_noInt": "asc_noint",
    "SDID": "sdid",
    "SDID_noTW": "sdid_notw",
    "GSDID": "gsdid",
    "GSDID_noTW": "gsdid_notw",
}
# Kind -> benchmark method name, for labelling CV picks.
_NAME_OF_KIND: dict[str, str] = {kind: name for name, kind in _KIND.items()}
ALL_METHODS: tuple[str, ...] = _SCMTOOLS_METHODS + _CV_METHODS + _EXTERNAL_METHODS
# On by default: the six fixed SCMTools estimators plus both CV selectors, the
# same GeoLift default as the other suites. Everything else (SC_noInt /
# ASC_noInt / RegSC / DID / Mean2 and every external tool) is wired but off by
# default (opt in via --methods).
# The CV rows dominate a default run's cost: each one fits the whole candidate set per
# replication before refitting its winner.
DEFAULT_METHODS: tuple[str, ...] = (
    "SC",
    "ASC",
    "SDID",
    "SDID_noTW",
    "GSDID",
    "GSDID_noTW",
) + _CV_METHODS

_SC_FAMILY: set[str] = {"sc", "sc_noint", "asc", "asc_noint", "reg"}
_SDID_FAMILY: set[str] = {"sdid", "sdid_notw", "gsdid", "gsdid_notw"}
# SDID and GSDID with time-weight estimation disabled: uniform 1/T_pre pre-period
# weights via use_time_weights=False. The library's no-time-weights variants; each
# routes and reports exactly like its base model otherwise.
_NO_TIME_WEIGHTS: set[str] = {"sdid_notw", "gsdid_notw"}
# SC and ASC without their default unit intercept (`fit_intercept=False`); each
# routes and reports exactly like its base model otherwise.
_FIT_INTERCEPT: dict[str, bool] = {"sc_noint": False, "asc_noint": False}
_MODEL: dict[
    str,
    type[SCModel]
    | type[ASCModel]
    | type[RegularizedSCModel]
    | type[SDIDModel]
    | type[GSDIDModel],
] = {
    "sc": SCModel,
    "sc_noint": SCModel,
    "asc": ASCModel,
    "asc_noint": ASCModel,
    "reg": RegularizedSCModel,
    "sdid": SDIDModel,
    "sdid_notw": SDIDModel,
    "gsdid": GSDIDModel,
    "gsdid_notw": GSDIDModel,
}

# Every DISTINCT (engine, ci_method) a user may select via --inference, per family
# (DID / Mean2 carry a single analytical inference, so they expose none). Exhaustive
# over each estimator's genuinely-supported configs; test_inference_lists_are_exhaustive
# pins the capability facts. SC supports every placebo/permutation ci_method, conformal,
# and jackknife (clt-only); not bootstrap.
_SC_INFERENCE: dict[str, Callable[[], InferenceSpec]] = {
    "placebo_clt": lambda: Placebo(ci_method="clt"),
    "placebo_quantile": lambda: Placebo(ci_method="quantile"),
    "placebo_inversion": lambda: Placebo(ci_method="inversion"),
    "permutation_clt": lambda: Permutation(ci_method="clt"),
    "permutation_quantile": lambda: Permutation(ci_method="quantile"),
    "permutation_inversion": lambda: Permutation(ci_method="inversion"),
    "jackknife": lambda: Jackknife(),
    "conformal": lambda: Conformal(),
}


# SDID supports placebo and jackknife (clt-only: it inherits
# supported_ci_methods=("clt",), so placebo quantile/inversion coerce to clt) and
# bootstrap in BOTH ci_methods (not gated by supported_ci_methods). No conformal or
# permutation. These four are the non-strict --inference labels (no shape gate):
# `jackknife` is controls-only at one treated unit and Algorithm 3 above
# it, the bootstraps re-run the penalty CV per draw, and a label the shape cannot
# run falls back to the model's default engine. The DEFAULT run routes per cell via
# each model's default_inference_specs.
_SDID_INFERENCE: dict[str, Callable[[], InferenceSpec]] = {
    "placebo": lambda: Placebo(ci_method="clt"),
    "jackknife": lambda: Jackknife(),
    "bootstrap_clt": lambda: Bootstrap(ci_method="clt"),
    "bootstrap_quantile": lambda: Bootstrap(ci_method="quantile"),
}


@dataclass(frozen=True)
class _StrictConstruction:
    """One SDID-family interval construction, named so it cannot be substituted.

    ``loo_scope`` pins which jackknife variant the label means; None for the other
    engines.
    """

    spec: Callable[[], InferenceSpec]
    loo_scope: str | None = None


# Strict SDID-family labels: one per construction an inference evaluation compares,
# so no label covers two estimators. A cell whose shape cannot run the construction
# is reported not applicable instead of falling back to the default engine, and a
# fit whose engine, ci_method or jackknife scope differs from the request fails.
# `bootstrap_frozen_clt` is the multi-treated default routing. The fit records no
# frozen flag, so a frozen bootstrap is verified by the requested spec being the only
# one run.
_SDID_STRICT_INFERENCE: dict[str, _StrictConstruction] = {
    "placebo_clt": _StrictConstruction(lambda: Placebo(ci_method="clt")),
    "placebo_quantile": _StrictConstruction(lambda: Placebo(ci_method="quantile")),
    "placebo_inversion": _StrictConstruction(lambda: Placebo(ci_method="inversion")),
    "jackknife_all_units": _StrictConstruction(lambda: Jackknife(), "all_units"),
    "jackknife_controls_only": _StrictConstruction(
        lambda: Jackknife(), "controls_only"
    ),
    "bootstrap_frozen_clt": _StrictConstruction(
        lambda: Bootstrap(ci_method="clt", freeze_regularization=True)
    ),
    "bootstrap_frozen_quantile": _StrictConstruction(
        lambda: Bootstrap(ci_method="quantile", freeze_regularization=True)
    ),
    "bootstrap_perdraw_clt": _StrictConstruction(lambda: Bootstrap(ci_method="clt")),
    "bootstrap_perdraw_quantile": _StrictConstruction(
        lambda: Bootstrap(ci_method="quantile")
    ),
}


def supported_inferences(kind: str) -> tuple[str, ...]:
    """Selectable inference-engine labels for a method kind (empty = default only)."""
    if kind in _SC_FAMILY:
        return tuple(_SC_INFERENCE)
    if kind in _SDID_FAMILY:
        return tuple(_SDID_INFERENCE) + tuple(_SDID_STRICT_INFERENCE)
    return ()


def inference_labels(
    kind: str, inference: str | tuple[str, ...] | None
) -> tuple[str | None, ...]:
    """The labels a method kind expands into under an ``--inference`` value; ``(None,)``
    is its default routing alone.

    ``"strict"`` keeps every SC-family label but only the strict SDID-family ones, so
    no SDID construction is fitted twice under a legacy name.
    """
    supported = supported_inferences(kind)
    if inference is None or not supported:
        return (None,)
    if inference == "all":
        return supported
    if inference == "strict":
        return tuple(_SDID_STRICT_INFERENCE) if kind in _SDID_FAMILY else supported
    return tuple(x for x in inference if x in supported)


def parse_inference(text: str | None) -> str | tuple[str, ...] | None:
    """An ``--inference`` flag value: unset, ``all``, ``strict``, or a comma list of
    labels."""
    if not text:
        return None
    if text in ("all", "strict"):
        return text
    return tuple(s.strip() for s in text.split(",") if s.strip())


def _strict(kind: str, label: str | None) -> _StrictConstruction | None:
    if kind not in _SDID_FAMILY or label is None:
        return None
    return _SDID_STRICT_INFERENCE.get(label)


def _spec(kind: str, label: str) -> InferenceSpec:
    strict = _strict(kind, label)
    if strict is not None:
        return strict.spec()
    table: dict[str, Callable[[], InferenceSpec]] = (
        _SC_INFERENCE if kind in _SC_FAMILY else _SDID_INFERENCE
    )
    return table[label]()


def inference_not_applicable(
    kind: str,
    label: str | None,
    n_treated: int,
    n_control: int,
    alpha: float = 0.05,
) -> str | None:
    """Why ``label`` cannot run on a panel of this shape at level ``1 - alpha``, or
    None if it can.

    Gates the strict SDID-family labels, SC-family permutation inversion and Mean2
    at one treated unit; every other label runs, or falls back to the default
    engine, on any shape.
    """
    if kind == "mean2" and n_treated < 2:
        return f"Mean2 needs at least two treated units (n_treated={n_treated})"
    if kind in _SC_FAMILY and label == "permutation_inversion":
        return _inversion_not_applicable(n_control, alpha)
    strict = _strict(kind, label)
    if strict is None:
        return None
    return _not_applicable(strict, kind, n_treated, n_control)


def _inversion_not_applicable(n_control: int, alpha: float) -> str | None:
    """Why permutation inversion cannot give an interval with ``n_control`` donors at
    ``alpha``, or None.

    With ``N_co`` donors the smallest permutation p-value is ``1 / (N_co + 1)``; when
    that is at least ``alpha`` every tau0 on the grid is accepted and both bounds are
    unlocalized, so the fit is all cost and no interval. Above the spec's
    ``max_total_fits`` the library refuses the grid (``grid_resolution`` points plus
    the point estimate) before fitting.
    """
    if _rank_test_cannot_reject(n_control, alpha):
        return (
            f"permutation inversion cannot reject at alpha={alpha:g} with N_co="
            f"{n_control}: the smallest p-value 1/(N_co+1) is at least alpha"
        )
    spec = cast(Permutation, _SC_INFERENCE["permutation_inversion"]())
    fits = (spec.grid_resolution + 1) * n_control
    if fits <= spec.max_total_fits:
        return None
    return (
        f"permutation inversion needs ~{fits} refits at N_co={n_control}, over the "
        f"library cap max_total_fits={spec.max_total_fits}"
    )


def _not_applicable(
    strict: _StrictConstruction, kind: str, nt: int, nc: int
) -> str | None:
    """Why ``strict`` cannot run at ``nt`` treated units and ``nc`` donors, or None.

    Mirrors the library's shape validity (`SCMBase._spec_valid_for_shape`) and its
    ci_method capability, which the library would otherwise answer by substituting
    another engine or construction.
    """
    spec = strict.spec()
    name = getattr(spec, "name", None)
    model_cls = _MODEL[kind]
    if name == "placebo" and nt > 1 and nc <= nt:
        return f"placebo needs more donors than treated units (n_treated={nt}, n_control={nc})"
    ci_method = getattr(spec, "ci_method", None)
    if name == "placebo" and ci_method not in model_cls.supported_ci_methods:
        return f"{model_cls.__name__} has no {ci_method} placebo construction"
    if name == "bootstrap" and nt < 2:
        return f"bootstrap needs at least two treated units (n_treated={nt})"
    if strict.loo_scope == "all_units" and nt < 2:
        return f"all-units jackknife needs at least two treated units (n_treated={nt})"
    if strict.loo_scope == "controls_only" and (
        nt != 1 or not model_cls.supports_controls_only_jackknife
    ):
        return f"controls-only jackknife runs only at one treated unit (n_treated={nt})"
    return None


# Fit diagnostics SCMTools warns about, ignored to keep them out of benchmark
# logs and GeoX's recorded `inference_warning`; results do not depend on them.
_QUIET_FIT_WARNINGS = (
    DONOR_QUALITY_MESSAGE.pattern,
    r"SLSQP did not converge ",
    r"(Full-fission|Rolling-origin) CV failed for ",
    r"Full-pre refit failed for ",
)


@contextlib.contextmanager
def quiet_fit_warnings() -> Generator[None, None, None]:
    """Ignores the `_QUIET_FIT_WARNINGS` inside the block."""
    with warnings.catch_warnings():
        for pattern in _QUIET_FIT_WARNINGS:
            # The pattern matches from the start, so allow the package tag first.
            warnings.filterwarnings(
                "ignore", f"(?:SCMTools: |GeoLift: )?(?:{pattern})", SCMToolsWarning
            )
        yield


@dataclass
class SCMToolsMethod:
    """A SCMTools estimator (optionally pinned to one inference engine) wrapped as a
    benchmark ``Method``.

    Extracts the LEVEL ATT + interval from the fitted model's ``result()``
    (uniform across every model), then converts to the panel's reporting scale: for
    the relative (count/revenue) families it divides by the TRUE counterfactual mean
    (shared across methods within each replication); the Gaussian family is reported
    on the level scale. ``inference_label=None`` uses the model's default inference
    routing.
    """

    name: str
    kind: str
    alpha: float
    inference_label: str | None

    def fit(self, panel: PanelData) -> Estimate:
        reason = inference_not_applicable(
            self.kind,
            self.inference_label,
            panel.n_treated,
            panel.n_control,
            self.alpha,
        )
        if reason is not None:
            return Estimate(not_applicable=reason)
        try:
            model = self._build_model()
            aggregate = self.kind in _SC_FAMILY and panel.n_treated > 1
            with quiet_fit_warnings():
                model.fit(study=_study(panel, aggregate=aggregate))
            att, lo, hi, se = self._extract(model)
            construction, loo_scope, mismatch = read_back(
                model, self.kind, self.inference_label
            )
        except Exception as e:  # noqa: BLE001  (benchmark: capture, keep going)
            return Estimate(error=f"{type(e).__name__}: {e}")
        est = (
            _to_estimate(att, lo, hi, se, panel)
            if mismatch is None
            else Estimate(error=f"{self.inference_label}: {mismatch}")
        )
        est.loo_scope = loo_scope
        return _with_construction(est, construction)

    def _extract(
        self, model: SCModel | SDIDModel | DIDModel | Mean2Model
    ) -> tuple[float | None, float | None, float | None, float | None]:
        """Level (att, lo, hi, se). Inference-based families read result();
        the analytical methods (DID/Mean2) read the effects frame, where their CIs
        live (result()'s cis frame is empty without an inference engine)."""
        if self.kind in ("did", "mean2"):
            att, lo, hi, se, _p = _scm_from_effects(
                cast(DIDModel, model), 1.0 - self.alpha
            )
            return att, lo, hi, se
        r = model.result()
        lo, hi = r.ci
        return r.att, lo, hi, r.se

    def _build_model(self) -> SCModel | SDIDModel | DIDModel | Mean2Model:
        cl = 1.0 - self.alpha
        if self.kind in _SC_FAMILY or self.kind in _SDID_FAMILY:
            kw: dict[str, Any] = {
                "do_backdating": False,
                "do_placebo_analysis": False,
                "print_weights": False,
                "verbose": False,
                "confidence_level": cl,
            }
            if self.kind in ("sc", "sc_noint", "reg"):
                kw["remove_outliers"] = False
            if self.kind in _NO_TIME_WEIGHTS:
                kw["use_time_weights"] = False
            if self.kind in _FIT_INTERCEPT:
                kw["fit_intercept"] = _FIT_INTERCEPT[self.kind]
            inference: list[InferenceSpec] | None = None
            if self.inference_label is not None:
                inference = [_spec(self.kind, self.inference_label)]
            return _MODEL[self.kind](**kw, inference=inference)
        if self.kind == "did":
            return DIDModel(
                clustered_std_errors=True,
                do_backdating=False,
                verbose=False,
                confidence_level=cl,
            )
        if self.kind == "mean2":
            return Mean2Model(do_backdating=False, verbose=False, confidence_level=cl)
        raise ValueError(f"unknown method kind {self.kind!r}")


def read_back(
    model: SCModel | SDIDModel | DIDModel | Mean2Model, kind: str, label: str | None
) -> tuple[tuple[str | None, str | None, int | None], str | None, str | None]:
    """A fitted model's (engine, ci_method, df), jackknife scope, and how it differs
    from the strict ``label`` it was asked for (None when it matches, or the label is
    not strict)."""
    construction = _construction(model, kind)
    loo_scope = _loo_scope(model, kind)
    strict = _strict(kind, label)
    mismatch = (
        None
        if strict is None
        else _construction_mismatch(model, strict, construction, loo_scope)
    )
    return construction, loo_scope, mismatch


def _construction(
    model: SCModel | SDIDModel | DIDModel | Mean2Model, kind: str
) -> tuple[str | None, str | None, int | None]:
    """The (engine, ci_method, df) that actually produced this fit's interval.

    The SDID family ROUTES per cell -- placebo at one treated unit, the freeze-lambda
    cluster bootstrap above it -- so the construction is a property of the cell, not
    of the run. With `se` and `df` stored, bounds can be rebuilt under a different
    cutoff instead of re-fitting.
    """
    if kind in ("did", "mean2"):
        return "analytic", None, None
    r = model.result()
    return r.method or None, r.ci_method or None, r.degrees_of_freedom


def _with_construction(
    est: Estimate, construction: tuple[str | None, str | None, float | None]
) -> Estimate:
    est.engine, est.ci_method, est.degrees_of_freedom = construction
    return est


def _loo_scope(
    model: SCModel | SDIDModel | DIDModel | Mean2Model, kind: str
) -> str | None:
    """The headline jackknife's leave-one-out scope, or None for any other engine.

    Read off the raw headline bounds, as `result()` does for `ci_tails`,
    because the typed `inference_result` raises on a malformed entry.
    """
    if kind in ("did", "mean2"):
        return None
    bounds = next(iter(getattr(model, "_inference_bounds", {}).values()), None)
    return None if bounds is None else bounds.get("loo_scope")


def _construction_mismatch(
    model: SCModel | SDIDModel | DIDModel | Mean2Model,
    strict: _StrictConstruction,
    construction: tuple[str | None, str | None, int | None],
    loo_scope: str | None,
) -> str | None:
    """How the fit's realized construction differs from ``strict``, or None.

    Compares engine, ci_method and jackknife scope, and treats any requested engine
    the fit dropped or failed as a mismatch: that is the only evidence that the
    frozen and per-draw bootstraps, which record the same label, ran as requested.
    """
    expected = strict.spec()
    want = (getattr(expected, "name", None), getattr(expected, "ci_method", None))
    label, ci_method, _df = construction
    got = (None if label is None else label.split("[", 1)[0], ci_method)
    problems: list[str] = []
    if got != want or loo_scope != strict.loo_scope:
        problems.append(
            f"requested engine={want[0]} ci_method={want[1]} loo_scope="
            f"{strict.loo_scope}, realized engine={got[0]} ci_method={got[1]} "
            f"loo_scope={loo_scope}"
        )
    dropped = getattr(model, "inference_failures", {})
    if dropped:
        problems.append(f"not run as requested: {dropped}")
    return "; ".join(problems) or None


def _study(panel: PanelData, *, aggregate: bool) -> StudyConfig:
    kw = {
        "panel": panel.df,
        "outcome_var": panel.outcome_var,
        "unit_id_var": panel.unit_id_var,
        "date_var": panel.date_var,
        "treatment_var": panel.treatment_var,
        "treatment_ds": panel.treatment_ds,
        "zero_fill": True,
    }
    if aggregate:
        kw["aggregation_method"] = "mean"
    return StudyConfig(**kw)


def _to_estimate(
    att: float | None,
    lo: float | None,
    hi: float | None,
    se: float | None,
    panel: PanelData,
) -> Estimate:
    """Convert a level (att, lo, hi, se) to the panel's reporting scale."""
    if att is None or lo is None or hi is None:
        return Estimate(error="no estimate or interval")
    att, lo, hi = float(att), float(lo), float(hi)
    if att != att or lo != lo or hi != hi:  # NaN => no usable estimate/interval
        return Estimate(error="nan estimate or interval")
    se = None if (se is None or se != se) else float(se)
    if panel.scale == "level":
        return Estimate(tau_hat=att, lo=lo, hi=hi, se=se)
    # Level over the true counterfactual mean estimates the pooled lift, `true_tau`.
    cf = panel.true_cf_mean
    if not cf:
        return Estimate(error="no counterfactual for relative scale")
    return Estimate(
        tau_hat=att / cf, lo=lo / cf, hi=hi / cf, se=None if se is None else se / cf
    )


@dataclass
class PluginMethod:
    """An estimator given to the runner as a `Plugin`, wrapped as a benchmark
    ``Method``. Its interval is its own, so ``--inference`` does not expand it."""

    name: str
    alpha: float
    plugin: Plugin

    def fit(self, panel: PanelData) -> Estimate:
        try:
            with quiet_fit_warnings():
                fit = self.plugin.fit(_study(panel, aggregate=False), 1.0 - self.alpha)
        except Exception as e:  # noqa: BLE001  (benchmark: capture, keep going)
            return Estimate(error=f"{type(e).__name__}: {e}")
        est = _to_estimate(fit.att, fit.lower, fit.upper, fit.se, panel)
        return _with_construction(est, (*self.plugin.interval, fit.degrees_of_freedom))


@dataclass
class ExternalMethod:
    """An external geo-experiment tool wrapped as a benchmark ``Method``.

    Delegates to the shared adapters in `external/external_adapters.py`, which
    return a LEVEL effect + level CI. Summed-group tools are rescaled to the per-unit
    ATT (÷ n_treated), then converted to the reporting scale like the SCMTools methods
    (÷ true counterfactual for the relative families). External tools carry a single
    analytical/MCMC inference, so ``--inference`` does not expand them.
    """

    name: str
    alpha: float
    seed: int | None
    summing: bool

    def fit(self, panel: PanelData) -> Estimate:
        try:
            # Imported by name so the suite runs without the external-tool
            # adapters; when they are absent, report rather than crash the worker.
            ext = importlib.import_module(
                _EXTERNAL_ADAPTERS_MODULE, package=__package__
            )
        except ImportError as e:
            return Estimate(
                error=f"{self.name} unavailable; the external-tool adapters could "
                f"not be imported ({e})"
            )
        # PanelData duck-types the external adapters' Panel interface (same
        # unit/date/outcome/treatment column attrs + post_periods).
        panel_arg: Any = panel
        kw: dict[str, Any] = {"seed": self.seed}
        # CausalPy drives pymc, which by default samples one OS process per chain.
        # The runner fits inside a daemonic worker pool, and a daemon process cannot
        # spawn children ("daemonic processes are not allowed to have children"), so
        # pin pymc to a single process there; in the main process (workers=1) leave
        # its default chain parallelism.
        if self.name == "CausalPy" and multiprocessing.current_process().daemon:
            kw["cores"] = 1
        try:
            res = ext.EXTERNAL_FITTERS[self.name](panel_arg, self.alpha, **kw)
        except Exception as e:  # noqa: BLE001  (benchmark: capture, keep going)
            return Estimate(error=f"{type(e).__name__}: {e}")
        if res.error is not None:
            estimate = Estimate(error=res.error)
            if self.name == "MeridianGeoX":
                return _meridian_metadata(estimate, res)
            return estimate
        att, lo, hi = res.att_level, res.ci_lower_level, res.ci_upper_level
        se = res.se_level
        if self.summing:
            nt = panel.n_treated
            att = None if att is None else att / nt
            lo = None if lo is None else lo / nt
            hi = None if hi is None else hi / nt
            se = None if se is None else se / nt
        if self.name != "MeridianGeoX":
            return _to_estimate(att, lo, hi, se, panel)
        return _meridian_metadata(_to_point_capable_estimate(att, lo, hi, panel), res)


def _to_point_capable_estimate(
    att: float | None,
    lo: float | None,
    hi: float | None,
    panel: PanelData,
) -> Estimate:
    if att is None or not np.isfinite(att):
        return Estimate(error="no finite point estimate")
    scale = 1.0
    if panel.scale != "level":
        if not panel.true_cf_mean:
            return Estimate(error="no counterfactual for relative scale")
        scale = panel.true_cf_mean
    est = Estimate(tau_hat=float(att) / scale)
    if lo is not None and hi is not None and np.isfinite(lo) and np.isfinite(hi):
        est.lo, est.hi = float(lo) / scale, float(hi) / scale
    return est


def _meridian_metadata(est: Estimate, result: Any) -> Estimate:
    est.engine = "native_placebo"
    est.point_status = "error" if est.error is not None else "ok"
    est.inference_status = result.inference_status
    est.inference_error = result.inference_error
    est.inference_warning = result.inference_warning
    est.warning_valid_placebo_count = result.warning_valid_placebo_count
    est.assignment_applicability = result.assignment_applicability
    est.point_equivalence_status = result.point_equivalence_status
    return est


@dataclass
class CVMethod:
    """CV-selected estimator wrapped as a benchmark ``Method``.

    Picks the candidate minimizing held-out CV error under one objective, then refits
    that winner with the same kwargs the fixed ``SCMToolsMethod`` rows use -- so a CV
    row and the fixed row for its winner are the identical fit, and the comparison
    between them is not confounded by differing estimator settings. The pick is
    recorded in ``Estimate.label`` as ``CV[<benchmark name>]`` (e.g. ``CV[ASC_noInt]``).

    ``inference=[]`` skips the selector's own inference machinery; the refit supplies
    the interval.
    """

    name: str
    alpha: float
    objective: CVObjective
    # Forwarded to the fission objective's Poisson split so each rep draws its own;
    # unused by rolling-origin, which has no random component.
    seed: int | None = None

    def fit(self, panel: PanelData) -> Estimate:
        try:
            # SCM fits are chatty and the CV path does dozens per rep; keep logs usable.
            with contextlib.redirect_stdout(io.StringIO()), quiet_fit_warnings():
                selected = select_estimator_by_cv(
                    _study(panel, aggregate=False),
                    objective=self.objective,
                    seed=self.seed if self.seed is not None else 0,
                    inference=[],
                )
            if selected.estimator is None:
                return Estimate(error=f"CV produced no estimator: {selected.error}")
            with quiet_fit_warnings():
                att, lo, hi, se, construction = self._refit(panel, selected.estimator)
        except Exception as e:  # noqa: BLE001  (benchmark: capture, keep going)
            return Estimate(error=f"{type(e).__name__}: {e}")
        est = _with_construction(_to_estimate(att, lo, hi, se, panel), construction)
        est.label = f"CV[{_NAME_OF_KIND[_CV_WINNER[selected.estimator]]}]"
        return est

    def _refit(
        self, panel: PanelData, winner: str
    ) -> tuple[
        float | None,
        float | None,
        float | None,
        float | None,
        tuple[str | None, str | None, int | None],
    ]:
        """Refit the picked estimator; mirrors ``SCMToolsMethod`` so the CV row is
        directly comparable to the fixed row for the same estimator."""
        kind = _CV_WINNER[winner]
        kw: dict[str, Any] = {
            "do_backdating": False,
            "do_placebo_analysis": False,
            "print_weights": False,
            "verbose": False,
            "confidence_level": 1.0 - self.alpha,
        }
        if kind in ("sc", "sc_noint", "reg"):
            kw["remove_outliers"] = False
        if kind in _NO_TIME_WEIGHTS:
            kw["use_time_weights"] = False
        if kind in _FIT_INTERCEPT:
            kw["fit_intercept"] = _FIT_INTERCEPT[kind]
        model = _MODEL[kind](**kw)
        model.fit(
            study=_study(panel, aggregate=kind in _SC_FAMILY and panel.n_treated > 1)
        )
        r = model.result()
        lo, hi = r.ci
        return r.att, lo, hi, r.se, _construction(model, kind)


def build_methods(
    names: tuple[str, ...],
    alpha: float,
    inference: str | tuple[str, ...] | None = None,
    seed: int | None = None,
    plugins: Sequence[Plugin] = (),
) -> list[SCMToolsMethod | ExternalMethod | CVMethod | PluginMethod]:
    """Build the requested methods.

    ``inference=None`` (default): each method uses its default inference routing (one
    row per method). ``inference="all"``: expand each SCMTools method into every
    inference engine it supports. ``inference="strict"``: the same minus the legacy
    SDID-family labels. ``inference=(labels,)``: only those engines each supports.
    Methods with no selectable engines (DID, Mean2, external tools) always yield their
    single default row. ``seed`` is passed to external MCMC tools. ``plugins`` add
    methods by name, each with its own single interval. Unknown method names raise.
    """
    named = by_name(plugins, ALL_METHODS)
    out: list[SCMToolsMethod | ExternalMethod | CVMethod | PluginMethod] = []
    for name in names:
        if name in named:
            out.append(PluginMethod(name=name, alpha=alpha, plugin=named[name]))
            continue
        if name in _CV_OBJECTIVE:
            out.append(
                CVMethod(
                    name=name, alpha=alpha, objective=_CV_OBJECTIVE[name], seed=seed
                )
            )
            continue
        if name in _EXTERNAL_METHODS:
            out.append(
                ExternalMethod(
                    name=name, alpha=alpha, seed=seed, summing=name in _SUMMING_EXTERNAL
                )
            )
            continue
        if name not in _KIND:
            known = sorted((*ALL_METHODS, *named))
            raise ValueError(f"unknown method {name!r}; known: {known}")
        kind = _KIND[name]
        for label in inference_labels(kind, inference):
            out.append(
                SCMToolsMethod(
                    name=name if label is None else f"{name}[{label}]",
                    kind=kind,
                    alpha=alpha,
                    inference_label=label,
                )
            )
    return out
