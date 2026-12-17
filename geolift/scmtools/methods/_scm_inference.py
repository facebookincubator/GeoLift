# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Inference capability flags, inference engine selection and confidence-interval
tables for `SCMBase`."""

import warnings
from collections.abc import Mapping
from typing import Any, Sequence, TYPE_CHECKING

import numpy as np
import pandas as pd

from ..exceptions import InferenceWarning
from ..utils.constants import (
    AVERAGE_EFFECT,
    ci_col,
    CITails,
    COL_P_VALUE,
    COL_SE,
    KEY_CIS_MAIN,
    KEY_ESTIMATED_EFFECTS,
    KEY_QUANTILE_CIS,
    RELATIVE_EFFECT,
    validate_ci_tails,
)
from ..utils.main import vprint
from ..utils.stats import get_p_value, p_value_test_type, relative_effect_denom
from ._model_base import SCMToolsModel

if TYPE_CHECKING:
    from ..inference.config import InferenceSpec


def _unique_label(label: str, taken: Mapping[str, Any]) -> str:
    """`label`, or `label#i` with the first free `i` from `len(taken)` up, so
    engines sharing a label keep separate entries."""
    if label not in taken:
        return label
    i = len(taken)
    while f"{label}#{i}" in taken:
        i += 1
    return f"{label}#{i}"


class _SCMInferenceMixin(SCMToolsModel):
    """Inference capability flags and engine selection, mixed into `SCMBase`."""

    # Set by `SCMBase.__init__`.
    _inference_notices: list[str]
    _inference_drops: dict[str, str]

    # CI-construction methods this estimator family supports. `compute_bounds`
    # on the inference engines routes against this capability flag
    # (NOT `isinstance`), so a new estimator opts into quantile / inversion by
    # widening this tuple rather than by editing the engines. The base default
    # is the conservative single-method set (Wald / CLT only); `SCModel`
    # widens it to the full matrix.
    supported_ci_methods: tuple[str, ...] = ("clt",)

    @property
    def effective_supported_ci_methods(self) -> tuple[str, ...]:
        """`supported_ci_methods` narrowed by this fit's `ci_tails`.

        One-sided fits drop `inversion`, which inverts an absolute-value rank
        statistic (`rank_inversion_radius` over `|donor effect|`) and would need
        a signed re-derivation, not just a different cutoff; a request for it
        then warns and is coerced to `clt`. This is a separate property because
        `supported_ci_methods` is read off the class as the estimator's maximum
        capability, which a property would turn into a descriptor.
        """
        if self.ci_tails == "two":
            return self.supported_ci_methods
        return tuple(m for m in self.supported_ci_methods if m != "inversion")

    # Whether the `clt` method studentizes the placebo effects (divide each by
    # its own pre-period RMSPE, then rescale the SE by the treated unit's
    # pre-period RMSPE) to strip constraint-induced heteroskedasticity
    # (Ferman & Pinto 2021). SC (intercept-fit SC is heteroskedastic) and SDID
    # turn this on; the base default uses the raw placebo-effect SD.
    clt_studentizes: bool = False

    # Whether this estimator supports the controls-only (Efron-Tukey,
    # augsynth-style) single-treated jackknife. `JackknifeInference` routes a
    # single-treated estimator to the donor-pool LOO (drop each donor, full
    # refit of the treated synthetic) only when this is True. SDID-style
    # estimators leave it False: their `_refit_with_jackknife_loo` is the
    # frozen-weight all-unit Algorithm 3, which is undefined with one treated
    # unit. SCModel (always single-treated) turns this on. Routing is by this
    # flag, NOT `isinstance`.
    supports_controls_only_jackknife: bool = False

    # Whether this estimator supports `ConformalInference`. True
    # requires working `_impose_null` + `_refit_main` hooks (the
    # refit-under-the-null). SCModel turns this on; the base
    # default is False so estimators without the hooks are rejected by
    # `ConformalInference.compute_bounds` rather than failing deep in a refit.
    # Routing is by this flag, NOT `isinstance`.
    supports_conformal: bool = False

    # Pre-period degrees-of-freedom offset for the conformal `df_adjustment`
    # correction `n_pre / (n_pre - p - offset)`, where `p = len(donor_columns)`.
    # `offset` counts the parameters the pre-period fit estimates BEYOND those
    # `p` donor weights (positive) net of any constraint that removes a free
    # weight (negative). Subclasses override: SDID adds the DID intercept;
    # SCModel computes it from its intercept / sum-to-one toggles (see there).
    _conformal_pre_period_df_offset: int = 0

    # Whether this estimator fits penalized (L1/L2) weights with a sklearn
    # backend that cannot enforce a simplex constraint. `RegularizedSCModel`
    # turns this on; geometric (MSPE / SDID) estimators leave it False.
    is_penalized: bool = False

    # Whether this estimator supports `PermutationInference`: single-treated,
    # and needs the `include_treated_as_donor` donor-pool refit path. SCModel
    # turns this on; SDIDModel raises on that path, so it stays False.
    # `_finalize_inference_specs` reads this flag (NOT `isinstance`) to drop a
    # permutation spec where it's invalid.
    supports_permutation: bool = False

    # Whether jackknife is a paper method for this estimator (SDID's Algorithm
    # 3), as opposed to SC, where jackknife is only the controls-only
    # Efron-Tukey variant. `_finalize_inference_specs` reads it to decide
    # whether an n == 1 jackknife degrading to controls-only warrants a notice.
    # SDIDModel overrides to True.
    jackknife_is_paper_default: bool = False

    # Preferred CI construction when an inference spec leaves `ci_method=None`.
    # `BaseInference._resolve_ci_method` resolves `None` to this, gated by the
    # engine's valid methods (intersected with `effective_supported_ci_methods`
    # for placebo / permutation). Every estimator currently prefers `clt`:
    # SCModel for the calibrated studentized placebo, SDID for Algorithms 3 / 4.
    # Routing by this attribute, NOT `isinstance`.
    preferred_ci_method: str = "clt"

    def default_inference_specs(
        self, n_treated: int, n_donors: int
    ) -> "list[InferenceSpec]":
        """Returns the default inference specs for a panel shape.

        Used when neither `inference=` nor the legacy booleans are set. Concrete
        subclasses override (SC -> placebo; SDID -> treated/donor-count routing).

        Args:
            n_treated: Number of treated units.
            n_donors: Number of donor units.

        Returns:
            The default specs, headline-preferred engine first.

        Raises:
            NotImplementedError: Always, on the base class.
        """
        raise NotImplementedError

    # ------------------------------------------------------------------
    # Inference selection (shared by SCModel + SDIDModel).
    #
    # These three helpers are deliberately spec-class-agnostic; they take
    # `type` objects and result dicts from the per-model `_run_inference_methods`
    # so this module does not import `inference.config` at runtime (it only needs
    # `InferenceSpec` for typing, under TYPE_CHECKING). The per-model method owns
    # which engines have an in-model runner and how each is invoked; these own
    # the shared role-split / headline / capability-rejection logic.
    # ------------------------------------------------------------------

    def _placebo_sensitivity_only(self, placebo_results: dict) -> dict:
        """Strip the inference CI frames (`KEY_CIS_MAIN` / `KEY_QUANTILE_CIS`)
        from a raw placebo results dict, keeping the sensitivity outputs
        (`KEY_SUMMARY` + the per-iteration / plotting frames). The inference CIs
        come from the engines' `compute_bounds`, so the rich placebo
        sweep runs here only for the `do_placebo_analysis` sensitivity role;
        compute-then-drop is fine since the refits are the cost and the dropped
        reductions are cheap."""
        if not placebo_results:
            return placebo_results
        drop = {KEY_CIS_MAIN, KEY_QUANTILE_CIS}
        return {k: v for k, v in placebo_results.items() if k not in drop}

    def _spec_valid_for_shape(self, spec: "InferenceSpec") -> bool:
        """Whether `spec`'s engine can run on this fitted estimator at its
        current `n_treated_units`. Routes by capability flags + shape (never
        `isinstance`), identifying the engine by `spec.name`:

        - placebo: `n_treated == 1`, or `n_donors > n_treated` (the
          multi-treated draw needs strictly more donors than treated);
        - permutation: `supports_permutation and n_treated == 1`;
        - jackknife: `n_treated >= 2` (paper Algorithm 3) or
          `supports_controls_only_jackknife` (the n==1 Efron-Tukey variant);
        - bootstrap: `n_treated >= 2` (cluster bootstrap needs treatment-side
          variation; single-treated -> invalid, which auto-drops it for SC);
        - conformal: `supports_conformal` and a two-sided `ci_tails`."""
        name = getattr(spec, "name", None)
        n = self.n_treated_units
        if name == "placebo":
            # Single-treated enumerates the donor pool one unit at a time;
            # multi-treated draws `n` DISTINCT donors as a pseudo-treated group
            # per replicate, so it needs STRICTLY MORE than `n` donors to leave
            # >= 1 control (at n_donors == n it draws the whole pool -> 0 controls
            # -> errors; `rng.choice(..., replace=False)` also raises at n_donors < n).
            return n == 1 or self.n_donors > n
        if name == "permutation":
            return self.supports_permutation and n == 1
        if name == "jackknife":
            return n >= 2 or self.supports_controls_only_jackknife
        if name == "bootstrap":
            return n >= 2
        if name == "conformal":
            # One-sided conformal is unsupported (absolute-value moving-block
            # statistic). Dropping it HERE gives an accurate selection-time
            # notice; left to `compute_bounds` it would surface as a generic
            # "inference failed" soft-fail.
            return self.supports_conformal and self.ci_tails == "two"
        return False

    def _emit_inference_notice(self, message: str) -> None:
        """Record an inference-selection notice (a requested engine dropped, a
        jackknife degraded to controls-only, a fallback to the model default, or
        a soft-failed engine). `warnings.warn` fires immediately for programmatic
        callers; the human-readable line is BUFFERED and written as a padded
        block at the end of the fit output by `_flush_inference_notices` (so it
        doesn't interrupt the results). `warnings.warn` alone is
        unreliable in notebook front-ends (stderr + once-per-location dedup), and a
        dropped engine is correctness-relevant, so the buffered block is shown
        regardless of `verbose`."""
        warnings.warn(message, InferenceWarning, stacklevel=3)
        self._inference_notices.append(message)

    def _flush_inference_notices(self) -> None:
        """Write the buffered inference-selection notices as a blank-line-padded
        `Note: …` block. Called once at the end of the fit output
        (just before the runtime line); a no-op when nothing was buffered.
        Unconditional (not `verbose`-gated); these are correctness-relevant."""
        if not self._inference_notices:
            return
        vprint()
        for message in self._inference_notices:
            vprint(f"Note: {message}")
        vprint()

    @property
    def inference_notices(self) -> tuple[str, ...]:
        """Engines the last fit dropped, fell back from, or soft-failed."""
        return tuple(self._inference_notices)

    def _finalize_inference_specs(
        self, inference_specs: "Sequence[InferenceSpec]"
    ) -> "list[InferenceSpec]":
        """Validity-filter + headline-order the resolved inference specs.

        Drops engines invalid for this estimator + study shape via
        `_spec_valid_for_shape` (each drop emits a `warnings.warn`); warns when
        an SDID jackknife degrades to the controls-only variant at
        `n_treated == 1`; falls back to the shape default if every requested
        engine is invalid; and reorders so the headline leads: the
        shape-preferred engine (`default_inference_specs(n)[0]`) if it's in the
        valid set, else the first valid spec in list order. `_compute_inference`
        then takes `specs[0]` as the headline. Returns the ordered valid list
        (empty only if the fallback default is itself empty, e.g. `inference=[]`).
        The returned specs are kept in `_inference_resolved` for the result's
        provenance."""
        n = self.n_treated_units
        # `default_inference_specs` is implemented by the concrete models; cache
        # the preferred engine for both the degrade-warning gate and the headline.
        shape_default = list(self.default_inference_specs(n, self.n_donors))
        preferred_name = (
            getattr(shape_default[0], "name", None) if shape_default else None
        )
        # SC's jackknife is always controls-only, so it stays silent; see
        # `jackknife_is_paper_default`.
        jackknife_is_paper_default = self.jackknife_is_paper_default

        valid: list["InferenceSpec"] = []
        drops: dict[str, str] = {}
        self._inference_drops = drops
        for spec in inference_specs:
            if not self._spec_valid_for_shape(spec):
                # Name the actual cause. Everything except one-sided conformal
                # is a shape rejection, and reporting a sidedness drop as
                # "n_treated=1" would send the reader after the wrong thing.
                cause = (
                    f"one-sided intervals (ci_tails={self.ci_tails!r})"
                    if getattr(spec, "name", None) == "conformal"
                    and self.ci_tails != "two"
                    else f"{type(self).__name__} at n_treated={n}"
                )
                self._emit_inference_notice(
                    f"{getattr(spec, 'name', type(spec).__name__)!r} inference is "
                    f"not valid for {cause}; dropping it."
                )
                label = _unique_label(str(getattr(spec, "label", spec)), drops)
                drops[label] = f"not run: not valid for {cause}"
                continue
            if (
                getattr(spec, "name", None) == "jackknife"
                and n == 1
                and jackknife_is_paper_default
            ):
                self._emit_inference_notice(
                    f"{type(self).__name__} jackknife at n_treated=1 uses the "
                    f"controls-only (Efron-Tukey) variant, not the paper n>1 "
                    f"Algorithm 3."
                )
            valid.append(spec)

        # Fall back to the shape default ONLY when the caller requested engines
        # but all were invalid. An explicit empty `inference=[]` (or a default
        # fully suppressed by `False` booleans) means "no inference" and is
        # kept empty; never resurrected to the default.
        if not valid and inference_specs:
            if shape_default:
                self._emit_inference_notice(
                    f"No requested inference engine is valid for "
                    f"{type(self).__name__} at n_treated={n}; falling back to the "
                    f"default ({preferred_name!r})."
                )
            valid = shape_default

        headline_idx = next(
            (
                i
                for i, spec in enumerate(valid)
                if getattr(spec, "name", None) == preferred_name
            ),
            0,
        )
        if headline_idx:
            valid = (
                [valid[headline_idx]] + valid[:headline_idx] + valid[headline_idx + 1 :]
            )
        self._inference_resolved = list(valid)
        return valid

    @staticmethod
    def _ci_cell(frame: pd.DataFrame, row: Any, col: str) -> float:
        """Float CI-frame cell, NaN when the column/row is absent."""
        if col not in frame.columns or row not in frame.index:
            return float("nan")
        return float(frame.loc[row, col])

    def _build_inference_comparison(
        self,
        results: list[tuple["InferenceSpec", pd.DataFrame, str, CITails]],
    ) -> pd.DataFrame:
        """Long-form side-by-side across every selected spec: one row per
        (method, effect), columns `[method, effect, estimate, ci_lower, ci_upper,
        se, p_value, ci_method, ci_tails]`. Each
        `(spec, frame, resolved_method, recorded_tails)` entry contributes its
        adapted CI frame; `method` is the spec label, `ci_method` is the engine's
        resolved CI construction, `ci_tails` is the sidedness that engine
        recorded, and `estimate` is the
        engine-independent main-fit effect. Empty frames are skipped;
        `results=[]` yields an empty, correctly-columned frame. The single-method
        default therefore yields a one-method frame of the same shape."""
        columns = [
            "method",
            "effect",
            "estimate",
            "ci_lower",
            "ci_upper",
            "se",
            "p_value",
            "ci_method",
            "ci_tails",
        ]
        estimates = self.main_results.get(KEY_ESTIMATED_EFFECTS)
        rows: list[dict[str, Any]] = []
        for spec, frame, resolved_method, recorded_tails in results:
            if frame is None or frame.empty:
                continue
            # PER FRAME, from the sidedness its own engine recorded -- the same
            # value `_bounds_to_ci_frame` labelled the columns with. Rebuilding
            # from `self.ci_tails` would look up a header the frame does not
            # have whenever an engine has not been taught `ci_tails` (it writes
            # two-sided headers even on a one-sided model), and `_ci_cell`
            # answers a missing column with NaN rather than an error -- the bound
            # would vanish silently.
            lower_col = ci_col(self.confidence_level, "Lower", recorded_tails)
            upper_col = ci_col(self.confidence_level, "Upper", recorded_tails)
            ci_method = resolved_method or getattr(spec, "ci_method", None) or "clt"
            for effect in frame.index:
                rows.append(
                    {
                        "method": spec.label,
                        "effect": effect,
                        "estimate": (
                            float(estimates.loc[effect].iloc[0])
                            if estimates is not None and effect in estimates.index
                            else float("nan")
                        ),
                        "ci_lower": self._ci_cell(frame, effect, lower_col),
                        "ci_upper": self._ci_cell(frame, effect, upper_col),
                        "se": self._ci_cell(frame, effect, COL_SE),
                        "p_value": self._ci_cell(frame, effect, COL_P_VALUE),
                        "ci_method": ci_method,
                        "ci_tails": recorded_tails,
                    }
                )
        return pd.DataFrame(rows, columns=columns)

    def _bounds_to_ci_frame(
        self,
        bounds: dict[str, Any],
        avg_predicted: float,
    ) -> pd.DataFrame:
        """Adapt a ``compute_bounds`` result dict into the 2-row CI frame
        (``AVERAGE_EFFECT`` + ``RELATIVE_EFFECT``) that ``cis_for_main_effects``,
        ``collate_results``, plotting, and ``inference_comparison`` consume.

        The engines return a single scalar bound on the average effect; the
        ``RELATIVE_EFFECT`` row is derived by dividing the average-effect bounds
        by ``relative_effect_denom(avg_predicted)`` (the in-model convention),
        with the p-value copied un-transformed. A non-positive ``avg_predicted``
        makes that denominator ``NaN`` (with a ``RuntimeWarning``), so the entire
        ``RELATIVE_EFFECT`` row is ``NaN``: a percent change is undefined when
        the counterfactual baseline is ``<= 0``. Columns match the in-model
        ``KEY_CIS_MAIN`` ``[CI Lower, CI Upper, SE, p-value]``.

        ``se`` is informational and present only for the CLT-style engines
        (placebo / permutation / bootstrap / jackknife ``clt``); test-inversion
        and conformal omit it, leaving ``se`` and the derived p-value ``NaN``.
        A p-value is computed from the Student-t tail of ``value / se``
        (matching the in-model CLT p-value) only when ``se`` and ``df`` are
        present; its direction is the one dual to the recorded ``ci_tails``, so
        it is two-sided exactly when the interval is. ``None`` bounds (e.g. an
        inversion side that ran off the grid) are coerced to ``NaN`` so the
        frame stays purely numeric for the downstream float consumers
        (collate / plotting)."""
        # Sidedness comes from the BOUNDS DICT, not `self`: the engine records
        # what it actually did, so the column header is provably consistent with
        # the number under it. That also gives `_with_ci_tails` (backdating) a
        # single point of effect.
        #
        # Validated HERE, before the labels are built rather than inside the
        # p-value branch below: that branch is skipped whenever an engine
        # supplied its own `p_value` (both quantile engines do), and `ci_col`
        # renders any unrecognized value as "bounded below", so an unvalidated
        # string would silently mislabel the frame on exactly the paths that
        # never reach the check.
        tails = validate_ci_tails(str(bounds.get("ci_tails", "two")))
        lower_col = ci_col(self.confidence_level, "Lower", tails)
        upper_col = ci_col(self.confidence_level, "Upper", tails)

        def _f(x: Any) -> float:
            return float("nan") if x is None else float(x)

        lower = _f(bounds.get("lower_ci"))
        upper = _f(bounds.get("upper_ci"))
        value = bounds.get("value")
        se = _f(bounds.get("se"))
        df = bounds.get("df")
        # Prefer an explicit p-value from the engine (placebo / permutation
        # expose the rank/randomization p-value at tau0=0 for their quantile +
        # inversion methods: distribution-free, no SE needed). Otherwise
        # reproduce the in-model CLT p-value where the engine exposes an SE + df
        # (the Wald path). Conformal carries neither, so its p-value stays NaN.
        explicit_p = bounds.get("p_value")
        if explicit_p is not None:
            p_value = _f(explicit_p)
        elif value is not None and np.isfinite(se) and se > 0 and df:
            # Direction dual to the interval: an upper-bounded CI rejects only
            # when its upper bound is below zero, so it pairs with the LOWER
            # tail. `p_value_test_type` owns that inversion.
            p_value = get_p_value(
                float(value) / se,
                degrees_of_freedom=int(df),
                test_type=p_value_test_type(tails),
            )
        else:
            p_value = float("nan")
        denom = relative_effect_denom(avg_predicted)

        avg_row = {
            lower_col: lower,
            upper_col: upper,
            COL_SE: se,
            COL_P_VALUE: p_value,
        }
        rel_row = {
            lower_col: lower / denom,
            upper_col: upper / denom,
            COL_SE: se / denom,
            # p-value is a probability, not on the outcome scale: copy it.
            COL_P_VALUE: p_value,
        }
        return pd.DataFrame(
            [avg_row, rel_row], index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT])
        )
