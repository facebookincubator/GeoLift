# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Refit hooks and per-iteration templates that the inference engines call on
`SCMBase`."""

from abc import ABC, abstractmethod
from contextlib import contextmanager
from typing import Any, Generator

import pandas as pd

from ..utils.constants import KEY_ESTIMATED_EFFECTS, KEY_OBSERVED, KEY_PREDICTED


class _SCMRefitHooks(ABC):
    """Refit hooks and per-iteration templates, mixed into `SCMBase`."""

    @contextmanager
    def _impose_null(
        self,
        tau0: float,
        post_periods: list[pd.Timestamp] | None = None,
    ) -> Generator[None, None, None]:
        """Temporarily install panel matrices where the treated unit's
        post-treatment outcome is shifted by ``tau0`` (hypothesized effect
        under the null, in original units; the impl handles the normalization
        rescaling). Restored on exit.

        Used by `confidence_interval_att` on the inference
        strategy classes: inside the context, calls like
        ``self._refit_with_pseudo_treated(...)`` see the shifted panel as
        if it were the main-fit data, which is exactly what test inversion
        needs.

        Subclasses override to also shift any model-specific auxiliary
        frames (e.g., SDIDModel's ``df_all_periods_long``). Default raises
        ``NotImplementedError`` so the inference layer can ``hasattr``-check
        support without every estimator paying the cost upfront."""
        raise NotImplementedError(
            f"{type(self).__name__} does not implement `_impose_null`. "
            f"This estimator cannot be used with test-inversion-based CIs."
        )
        yield  # pragma: no cover; unreachable, makes pyrefly recognize this as a generator

    def _refit_main(self) -> dict[str, Any]:
        """Refit the treated unit using the model's current panel state and
        return the usual ``{KEY_OBSERVED, KEY_PREDICTED, KEY_ESTIMATED_EFFECTS,
        ...}`` dict. Does NOT mutate ``self``.

        "Current panel state" is whatever the fitted estimator's persisted
        wide matrices say at call time: usually the main-fit panel, but
        callers can wrap the call in ``_impose_null(tau0)`` (or any
        other state-mutating context manager) so the refit runs on the
        shifted panel without this hook needing to know about the shift.

        That composition is exactly what ``confidence_interval_att`` does:

            with est._impose_null(tau0):
                treated_result = est._refit_main()
                donor_per_iter = self._dispatch(est, donor_pairs)

        Subclasses opt in by overriding. Default raises ``NotImplementedError``
        so the inference layer can ``hasattr``-check support without every
        estimator paying the cost upfront."""
        raise NotImplementedError(
            f"{type(self).__name__} does not implement `_refit_main`. "
            f"This estimator cannot be used with test-inversion-based CIs."
        )

    def _refit_with_jackknife_loo(
        self,
        unit_to_drop: str,
    ) -> dict:
        """Refit the model with ``unit_to_drop`` (a treated or donor unit)
        removed. Returns the usual ``{KEY_OBSERVED, KEY_PREDICTED,
        KEY_ESTIMATED_EFFECTS}`` dict; the caller
        (``_jackknife_iteration_run``) renames to the iteration label.

        Subclass-specific semantics:

        * ``SDIDModel`` (SDID-paper formula, Algorithm 3 of Arkhangelsky et
          al. 2021): holds the main-fit ``unit_weights`` / ``time_weights``
          FROZEN and refits only τ, α, β over the reduced panel. LOO set
          is treated + donor units (paper-faithful; not controls-only).
          ``unit_to_drop`` may be a treated or a donor unit.

        * ``SCModel`` (Efron-Tukey / augsynth-style, controls-only, full
          refit): drops ``unit_to_drop`` (always a donor) from the donor pool
          and fully re-fits the treated unit's synthetic over the remaining
          donors. Used for the single-treated jackknife, where the sole
          treated unit is never dropped.

        Subclasses opt in by overriding. Default raises ``NotImplementedError``
        so the inference layer can ``hasattr``-check support without every
        estimator paying the cost upfront."""
        raise NotImplementedError(
            f"{type(self).__name__} does not implement `_refit_with_jackknife_loo`. "
            f"This estimator cannot be used with `JackknifeInference`."
        )

    def _refit_with_bootstrap_resample(
        self,
        resampled_ids: list[str],
    ) -> dict:
        """Refit on a panel built from ``resampled_ids``: a length-``N`` draw
        WITH REPLACEMENT over the estimator's units (treated + donor) for the
        SDID cluster bootstrap (Arkhangelsky et al. 2021, Algorithm 2). Each
        draw position becomes a fresh synthetic unit copying its source unit's
        series and treated/control status, so duplicate draws are distinct
        units; weights are re-estimated (full refit).

        Returns the usual ``{KEY_OBSERVED, KEY_PREDICTED, KEY_ESTIMATED_EFFECTS}``
        dict with model-default column labels; the caller
        (``_bootstrap_iteration_run``) renames to the iteration label.

        Subclasses opt in by overriding. Default raises ``NotImplementedError``.
        SDIDModel implements it; SCModel is always single-treated, where the
        cluster bootstrap is invalid (no treatment-side sampling variation);
        ``BootstrapInference`` halts before any refit."""
        raise NotImplementedError(
            f"{type(self).__name__} does not implement `_refit_with_bootstrap_resample`. "
            f"This estimator cannot be used with `BootstrapInference`."
        )

    @abstractmethod
    def _refit_with_pseudo_treated(
        self,
        donor_subset: list[str],
        *,
        include_treated_as_donor: bool = False,
    ) -> dict:
        """Refit the model treating ``donor_subset`` as the (pseudo-)treated
        unit(s). Returns ``{KEY_OBSERVED, KEY_PREDICTED, KEY_ESTIMATED_EFFECTS}``
        with the model's own default column labels: the caller is
        responsible for renaming.

        ``include_treated_as_donor``: when ``False`` (placebo default), the
        original treated unit is excluded from the donor pool used to
        construct the synthetic, so the comparison set is donors-only.
        When ``True`` (permutation), the original treated unit stays in
        the donor pool as a candidate column; only ``donor_subset`` is removed
        (it is the fake-treated unit for this iteration).

        This is the per-iteration fit hook used by ``_iteration_run``, which
        the placebo and permutation engines build on. Subclasses implement it
        by calling their main fit function (``_runSC`` / ``_runSDID``) with
        kwargs derived from ``donor_subset`` and ``self``'s cached frames."""
        ...

    def _iteration_run(
        self,
        donor_subset: list[str],
        label: str,
        *,
        include_treated_as_donor: bool = False,
    ) -> dict:
        """Uniform-signature per-iteration refit + label-rename.

        Delegates the refit to the model-specific ``_refit_with_pseudo_treated``
        hook (see its docstring for ``include_treated_as_donor``), then applies
        the shared label rename. Defined on the base so the placebo and
        permutation engines call it without ``isinstance`` dispatch.
        """
        results = self._refit_with_pseudo_treated(
            donor_subset, include_treated_as_donor=include_treated_as_donor
        )
        for key in (KEY_OBSERVED, KEY_PREDICTED, KEY_ESTIMATED_EFFECTS):
            # The single-column contract is what makes column-wise concat in
            # `_dispatch` produce a tidy `n_periods × iterations` frame.
            # A subclass returning a multi-column frame here would either
            # length-mismatch (mysterious error) or silently rename ALL
            # columns to the iteration label, collapsing identity. Assert
            # the contract explicitly so the failure is loud and local.
            frame = results[key]
            if frame.shape[1] != 1:
                raise ValueError(
                    f"_refit_with_pseudo_treated returned a {frame.shape[1]}-column "
                    f"frame for {key!r}; the single-column contract is required "
                    f"for downstream column-wise concat in `_dispatch`."
                )
            frame.columns = [label]
        return results

    def _iteration_run_packed(
        self,
        packed: tuple[list[str], str],
        *,
        include_treated_as_donor: bool = False,
    ) -> dict:
        """Single-arg adapter for ``multiprocessing.pool.Pool.imap`` which
        only drives single-argument callables. Delegates to the
        uniform-signature ``_iteration_run(donor_subset, label)``.
        ``include_treated_as_donor`` is typically baked in by the caller
        via ``functools.partial`` before ``pool.imap`` dispatches."""
        donor_subset, label = packed
        return self._iteration_run(
            donor_subset, label, include_treated_as_donor=include_treated_as_donor
        )

    def _bootstrap_iteration_run(
        self,
        resampled_ids: list[str],
        label: str,
    ) -> dict:
        """Per-iteration refit + label-rename for bootstrap. Parallel to
        ``_iteration_run`` but delegates to ``_refit_with_bootstrap_resample``
        (units-with-replacement, SDID cluster bootstrap) instead of
        ``_refit_with_pseudo_treated`` (column-swap). Shared single-column
        contract enforced after refit so the downstream
        ``run_redrawn_iterations`` concat produces a tidy
        ``n_periods × iterations`` frame."""
        results = self._refit_with_bootstrap_resample(resampled_ids)
        for key in (KEY_OBSERVED, KEY_PREDICTED, KEY_ESTIMATED_EFFECTS):
            frame = results[key]
            if frame.shape[1] != 1:
                raise ValueError(
                    f"_refit_with_bootstrap_resample returned a {frame.shape[1]}-column "
                    f"frame for {key!r}; the single-column contract is required "
                    f"for downstream column-wise concat in `run_redrawn_iterations`."
                )
            frame.columns = [label]
        return results

    def _bootstrap_iteration_run_packed(
        self,
        packed: tuple[list[str], str],
    ) -> dict:
        """``pool.imap`` adapter for ``_bootstrap_iteration_run``."""
        resampled_ids, label = packed
        return self._bootstrap_iteration_run(resampled_ids, label)

    def _jackknife_iteration_run(
        self,
        unit_to_drop: str,
        label: str,
    ) -> dict:
        """Per-iteration LOO refit + label-rename for jackknife. Parallel to
        ``_iteration_run`` / ``_bootstrap_iteration_run`` but delegates to
        ``_refit_with_jackknife_loo``. Shared single-column contract enforced
        so downstream ``run_jackknife_iterations`` concat produces a tidy
        ``n_periods × iterations`` frame."""
        results = self._refit_with_jackknife_loo(unit_to_drop)
        for key in (KEY_OBSERVED, KEY_PREDICTED, KEY_ESTIMATED_EFFECTS):
            frame = results[key]
            if frame.shape[1] != 1:
                raise ValueError(
                    f"_refit_with_jackknife_loo returned a {frame.shape[1]}-column "
                    f"frame for {key!r}; the single-column contract is required "
                    f"for downstream column-wise concat in `run_jackknife_iterations`."
                )
            frame.columns = [label]
        return results

    def _jackknife_iteration_run_packed(
        self,
        packed: tuple[str, str],
    ) -> dict:
        """``pool.imap`` adapter for ``_jackknife_iteration_run``."""
        unit_to_drop, label = packed
        return self._jackknife_iteration_run(unit_to_drop, label)
