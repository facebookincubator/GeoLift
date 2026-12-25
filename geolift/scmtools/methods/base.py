# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from abc import ABC
from collections.abc import Mapping
from contextlib import contextmanager
from functools import cached_property
from typing import Any, Generator, Literal, Sequence, TYPE_CHECKING

import pandas as pd

from ..components._solvers import _print_weights_summary
from ..configs import _MODEL_DEFAULT, ModelConfig, PlotStyle
from ..utils.constants import (
    AVERAGE_EFFECT,
    CITails,
    DONOR_COL_PREFIX,
    INTERCEPT,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_PSEUDO_TREATMENT_DS,
    KEY_TIME_WEIGHTS,
    KEY_UNIT_REG_PARAM,
    KEY_UNIT_WEIGHTS,
    RELATIVE_EFFECT,
    TREATED_COL,
    validate_bool,
    validate_ci_tails,
    validate_int,
)
from ..utils.main import vprint
from ..utils.sc_objectives import get_unit_weights as _get_unit_weights
from ._model_base import (  # noqa: F401
    _CollateSpec,
    _StudyFitMixin,
    _wording,
    plot_module,
    SCMToolsModel,
)
from ._scm_inference import _SCMInferenceMixin, _unique_label
from ._scm_refits import _SCMRefitHooks

if TYPE_CHECKING:
    from ..inference.config import InferenceSpec


class SCMBase(_SCMInferenceMixin, _SCMRefitHooks, SCMToolsModel, ABC):
    """Intermediate base for synthetic control models (`SCModel`, `SDIDModel`).

    Adds optimisation settings, weight printing, placebo analysis, and input
    validation shared between `SCModel` and `SDIDModel` but not needed by
    non-SCMs (e.g. `DIDModel` or `StaggeredDIDModel`).

    Concrete subclasses must implement `_refit_with_pseudo_treated(donor_subset)`,
    which the placebo and permutation engines call through the `_iteration_run`
    template.

    Args:
        confidence_level: As in `SCMToolsModel`.
        ci_tails: As in `SCMToolsModel`.
        do_backdating: As in `SCMToolsModel`.
        backdating_test_split: As in `SCMToolsModel`.
        decimals: As in `SCMToolsModel`.
        verbose: As in `SCMToolsModel`.
        optimization_library: Library for the MSPE weight optimization, "scipy"
            or "cvxpy".
        scipy_solver: SciPy method for the MSPE optimization, "SLSQP" or
            "trust-constr".
        print_weights: Prints the main fit's full weight table when True, a
            one-line count when False; `verbose=False` mutes both.
        do_placebo_analysis: Whether to run the placebo sensitivity sweep
            (`placebo_results`); None defers to the subclass default.
        config: As in `SCMToolsModel`.
        n_jobs: Most worker processes an inference pool may use. None sizes the
            pool automatically from the CPUs this process may use, memory and
            `SCMTOOLS_MAX_WORKERS`; an int caps that size and 1 runs inference
            in this process. Results do not depend on it.

    Raises:
        TypeError: `print_weights` or `do_placebo_analysis` is not a bool,
            `n_jobs` is not None or an int, or a base argument has the wrong
            type (see `SCMToolsModel`).
        ValueError: `n_jobs` is below 1.
    """

    # Derived-frame caches (``treated_columns``, ``donor_columns``,
    # ``df_all_periods_donors``, etc.) are computed once via ``@cached_property``
    # and invalidated by the setters of their underlying frames. Listed here
    # so the invalidation helper (and reviewers) have a single source of truth.
    #
    # CACHE-INVALIDATION CONTRACT: any code path that mutates an underlying
    # wide-format frame (``df_all_periods``, ``df_pre_period``,
    # ``df_all_periods_long``, ``normalization_parameters``) MUST go through
    # the property setter, NOT direct assignment to ``self._df_<name>``.
    # The setters call ``_invalidate_derived_frame_caches``; direct backing-
    # field writes do not, and would leak shifted/outlier-filtered derivations
    # into post-mutation reads. This contract is load-bearing for
    # ``_impose_null`` (test-inversion CIs) which relies on
    # restore-on-exit refreshing the donor-subset caches.
    _DERIVED_FRAME_CACHE_KEYS: tuple[str, ...] = (
        "treated_columns",
        "donor_columns",
        "df_all_periods_donors",
        "df_pre_period_donors",
        "df_all_periods_long_donors",
        "treated_normalization",
    )

    def _invalidate_derived_frame_caches(self) -> None:
        """Drop any ``@cached_property`` values derived from the wide-format
        matrices or normalization parameters. Called from the setters of
        those underlying fields so that outlier removal (and any other
        mid-fit re-assignment) cannot leave stale entries behind."""
        for key in self._DERIVED_FRAME_CACHE_KEYS:
            self.__dict__.pop(key, None)

    VALID_OPTIMIZATION_LIBRARY_LIST = ["cvxpy", "scipy"]
    VALID_MSPE_SOLVER_LIST = ["SLSQP", "trust-constr"]

    def __init__(
        self,
        *,
        confidence_level: float = _MODEL_DEFAULT["confidence_level"],
        ci_tails: CITails = _MODEL_DEFAULT["ci_tails"],
        do_backdating: bool = _MODEL_DEFAULT["do_backdating"],
        backdating_test_split: float = _MODEL_DEFAULT["backdating_test_split"],
        decimals: int = _MODEL_DEFAULT["decimals"],
        verbose: bool = _MODEL_DEFAULT["verbose"],
        optimization_library: str = "scipy",
        scipy_solver: str = "SLSQP",
        print_weights: bool = True,
        do_placebo_analysis: bool | None = True,
        config: ModelConfig | None = None,
        n_jobs: int | None = None,
    ) -> None:
        # `config` + the base args (markers included) are forwarded as-is to
        # `SCMToolsModel.__init__`, which is the single resolution site.
        super().__init__(
            confidence_level=confidence_level,
            ci_tails=ci_tails,
            do_backdating=do_backdating,
            backdating_test_split=backdating_test_split,
            decimals=decimals,
            verbose=verbose,
            config=config,
        )

        self.optimization_library = optimization_library
        self.scipy_solver = scipy_solver
        # The warm-up may switch `scipy_solver` to trust-constr; each fit starts
        # again from the one passed.
        self._requested_scipy_solver = scipy_solver
        self.print_weights = validate_bool("print_weights", print_weights)
        self.do_placebo_analysis = (
            None
            if do_placebo_analysis is None
            else validate_bool("do_placebo_analysis", do_placebo_analysis)
        )
        self.n_jobs = (
            None if n_jobs is None else validate_int("n_jobs", n_jobs, minimum=1)
        )

        self._normalization_parameters: pd.DataFrame | None = None
        # `cis_for_main_effects` declared on SCMToolsModel so it's visible to
        # `FitResult` capture; populated by SCMBase subclasses' fit().
        self.placebo_results: dict = {}
        # Side-by-side view across all selected inference engines
        # (long-form, one row per method x effect). Populated in `fit`.
        self.inference_comparison: pd.DataFrame = pd.DataFrame()
        # Raw per-engine `compute_bounds` dicts keyed by the spec label, retained
        # from the MAIN fit so engine extras that the 2-row CI frame drops (e.g.
        # the jackknife per-LOO `loo_effects` vector) stay reachable via
        # `FitResult`. Populated in `fit`; the backdating inference pass does NOT
        # overwrite it (see `_run_inference_methods`).
        self._inference_bounds: dict[str, dict[str, Any]] = {}
        # Inference-selection notices (engine dropped / coerced / soft-failed)
        # buffered during the inference step and flushed as a padded block at the
        # END of the fit print output (after the results / placebo summary),
        # rather than mid-output. `warnings.warn` still fires immediately at each
        # event; only the human-readable `print` is deferred. Reset per fit.
        self._inference_notices: list[str] = []
        # Why each requested engine of the last main fit failed, by label.
        self.inference_failures: dict[str, str] = {}
        self._inference_drops: dict[str, str] = {}

        # Post-fit wide-format matrices read by the inference classes.
        # All three are persisted by `SCModel.fit()` / `SDIDModel.fit()` once
        # `prep_data_for_modeling` (and any outlier removal) has run.
        self._df_all_periods: pd.DataFrame | None = None
        self._df_pre_period: pd.DataFrame | None = None
        self._df_all_periods_long: pd.DataFrame | None = None
        # Power-of-ten factors of the last fit's outcome and covariates at
        # `normalize_data=False`; backdating reuses them so pinned or
        # cross-validated penalties keep their units.
        self._scale_factors: dict[str, float] = {}

    def _outcome_scale(self) -> float:
        """The outcome's power-of-ten factor; 1 when the fit scaled nothing."""
        return self._scale_factors.get(self._outcome_var or "") or 1.0

    @property
    def normalization_parameters(self) -> pd.DataFrame:
        """Per-column mean and std used to scale the wide matrices."""
        if self._normalization_parameters is None:
            raise AttributeError(f"normalization_parameters: {self._NOT_FITTED_MSG}")
        return self._normalization_parameters

    @normalization_parameters.setter
    def normalization_parameters(self, value: pd.DataFrame) -> None:
        self._normalization_parameters = value
        self._invalidate_derived_frame_caches()

    @contextmanager
    def _bootstrap_regularization(self, freeze: bool) -> Generator[None, None, None]:
        """Apply this estimator's penalty policy for a bootstrap sweep."""
        attribute = "_bootstrap_unit_regularization_parameter"
        if not freeze or not hasattr(self, attribute):
            yield
            return
        prior = getattr(self, attribute)
        setattr(self, attribute, float(self.main_results[KEY_UNIT_REG_PARAM]))
        try:
            yield
        finally:
            setattr(self, attribute, prior)

    @property
    def df_all_periods(self) -> pd.DataFrame:
        """Wide outcome matrix of all units over all periods, scaled for fitting."""
        if self._df_all_periods is None:
            raise AttributeError(f"df_all_periods: {self._NOT_FITTED_MSG}")
        return self._df_all_periods

    @df_all_periods.setter
    def df_all_periods(self, value: pd.DataFrame) -> None:
        self._df_all_periods = value
        self._invalidate_derived_frame_caches()

    @property
    def df_pre_period(self) -> pd.DataFrame:
        """Pre-treatment slice of `df_all_periods`, plus any covariate blocks."""
        if self._df_pre_period is None:
            raise AttributeError(f"df_pre_period: {self._NOT_FITTED_MSG}")
        return self._df_pre_period

    @df_pre_period.setter
    def df_pre_period(self, value: pd.DataFrame) -> None:
        self._df_pre_period = value
        self._invalidate_derived_frame_caches()

    @property
    def df_all_periods_long(self) -> pd.DataFrame:
        """Long-format panel with the raw-scale outcome and prefixed unit IDs."""
        if self._df_all_periods_long is None:
            raise AttributeError(f"df_all_periods_long: {self._NOT_FITTED_MSG}")
        return self._df_all_periods_long

    @df_all_periods_long.setter
    def df_all_periods_long(self, value: pd.DataFrame) -> None:
        self._df_all_periods_long = value
        self._invalidate_derived_frame_caches()

    # ------------------------------------------------------------------
    # Derived-frame caches (shared by all inference classes).
    #
    # Computed once on first access and invalidated by the setters above so
    # that outlier removal (or any other mid-fit re-assignment) cannot leak a
    # stale entry. Concretely: each placebo / permutation / bootstrap /
    # jackknife iteration would otherwise re-derive these from
    # ``df_all_periods`` per call, which adds real overhead under the
    # trust-constr serial path (no pool) and pointless work everywhere else.
    # ------------------------------------------------------------------

    @cached_property
    def treated_columns(self) -> list[str]:
        """Wide-format column names of the treated units.

        Identified by the `TREATED_COL` prefix of `_pivot_panel`'s ID map:
        single-treated is the literal `TREATED_COL`, multi-treated is
        `f"{TREATED_COL}_{unit_id}"`.
        """
        cols = self.df_all_periods.columns
        return cols[cols.str.startswith(TREATED_COL)].tolist()

    @cached_property
    def donor_columns(self) -> list[str]:
        """Wide-format column names of the donor units, in panel column order.

        All columns of `df_all_periods` not in `treated_columns`. The order is
        kept so seeded iterations (`rng.choice`) are reproducible across runs.
        """
        treated = set(self.treated_columns)
        return [c for c in self.df_all_periods.columns if c not in treated]

    @cached_property
    def df_all_periods_donors(self) -> pd.DataFrame:
        """`df_all_periods` with the treated columns dropped."""
        return self.df_all_periods.drop(columns=self.treated_columns)

    @cached_property
    def df_pre_period_donors(self) -> pd.DataFrame:
        """`df_pre_period` with the treated columns dropped."""
        return self.df_pre_period.drop(columns=self.treated_columns)

    @cached_property
    def df_all_periods_long_donors(self) -> pd.DataFrame:
        """`df_all_periods_long` without the originally-treated units' rows.

        Keeps the raw-scale outcome, with `x_`-prefixed donor IDs. `SCModel`
        and `SDIDModel` store the long frame in `fit`.
        """
        return self.df_all_periods_long[
            ~self.df_all_periods_long[self.unit_id_var].isin(self.treated_columns)
        ]

    def _donor_long_for_plot(self) -> pd.DataFrame:
        """Raw donor long-data ``[date, unit_id, outcome]`` for the
        weighted-donor-trends plot, reconstructed from the stored
        ``df_all_periods_long`` so callers need not re-pass ``df_donor`` and
        nothing is duplicated at fit. That frame keeps the RAW outcome (unlike
        the scaled wide matrices, which `prep_data_for_modeling` divides by a
        factor even at ``normalize_data=False``), so no de-normalization is
        needed: only the ``x_`` donor prefix is stripped, matching how
        `get_unit_weights` un-prefixes, so ids line up with the weights frame."""
        donors = self.df_all_periods_long_donors[
            [self.date_var, self.unit_id_var, self.outcome_var]
        ].copy()
        donors[self.unit_id_var] = donors[self.unit_id_var].str.replace(
            f"^{DONOR_COL_PREFIX}", "", regex=True
        )
        return donors

    @cached_property
    def treated_normalization(self) -> pd.Series:
        """Normalization parameters (mean and std rows) of the first treated column."""
        return self.normalization_parameters[self.treated_columns[0]]

    @property
    def unit_weights(self) -> pd.Series:
        """Unit weights from the main fit (`main_results[KEY_UNIT_WEIGHTS]`).

        Both SC- and SDID-style estimators populate this slot.
        """
        if not self.main_results:
            raise AttributeError(f"unit_weights: {self._NOT_FITTED_MSG}")
        if KEY_UNIT_WEIGHTS not in self.main_results:
            raise AttributeError(
                f"unit_weights: {type(self).__name__} does not produce unit weights."
            )
        return self.main_results[KEY_UNIT_WEIGHTS]

    @property
    def time_weights(self) -> pd.Series:
        """Time weights from the main fit; SDID-style estimators only.

        Reads `main_results[KEY_TIME_WEIGHTS]`. Raises `AttributeError` both
        before `fit()` and on estimators without time weights, so
        `hasattr(model, "time_weights")` is False for SC-style fits while the
        message names which case applies.
        """
        if not self.main_results:
            raise AttributeError(f"time_weights: {self._NOT_FITTED_MSG}")
        if KEY_TIME_WEIGHTS not in self.main_results:
            raise AttributeError(
                f"time_weights: {type(self).__name__} does not produce time weights."
            )
        return self.main_results[KEY_TIME_WEIGHTS]

    def predict(self) -> pd.DataFrame:
        """Returns the predicted counterfactual outcome path of the treated unit(s).

        Cached on `main_results[KEY_PREDICTED]` at fit time by the model's
        `_runSC` / `_runSDID` / etc. helper.

        Returns:
            The counterfactual outcome by date.

        Raises:
            AttributeError: The model has not been fitted.
        """
        if self.main_results and KEY_PREDICTED in self.main_results:
            return self.main_results[KEY_PREDICTED]
        raise AttributeError(f"predict(): {self._NOT_FITTED_MSG}")

    def residuals(self) -> pd.DataFrame:
        """Returns observed minus predicted outcomes of the treated unit(s).

        Both sides come from `main_results`.

        Returns:
            The residuals by date.

        Raises:
            AttributeError: The model has not been fitted.
        """
        if (
            self.main_results
            and KEY_OBSERVED in self.main_results
            and KEY_PREDICTED in self.main_results
        ):
            return self.main_results[KEY_OBSERVED] - self.main_results[KEY_PREDICTED]
        raise AttributeError(f"residuals(): {self._NOT_FITTED_MSG}")

    def _emit_weight_summary(
        self,
        weights: pd.Series,
        weight_type: Literal["Donor", "Time"],
    ) -> None:
        """Print the count of weights above the print threshold, the
        `print_weights=False` counterpart to the estimator's table.

        `verbose` gates diagnostics like this one; correctness notices are NOT
        `verbose`-gated (see `_emit_inference_notice` above), so do not fold
        them into this gate. The intercept is dropped by label, not position,
        so `fit_intercept=False` is handled."""
        axis_weights = weights.drop(index=INTERCEPT, errors="ignore")
        _print_weights_summary(
            weights=axis_weights.to_numpy(),
            columns=list(axis_weights.index),
            weight_type=weight_type,
            decimals=self.decimals,
        )

    def _compute_inference(
        self,
        inference_specs: "Sequence[InferenceSpec]",
        placebo_sweep: tuple[dict, int] | None = None,
        placebo_preparation_error: Exception | None = None,
    ) -> tuple[pd.DataFrame, pd.DataFrame, dict[str, dict[str, Any]], dict[str, str]]:
        """Return headline CI, comparison rows, raw bounds for surviving specs, and
        the reason each failed spec was dropped, by label.

        Isolate engine execution, CI conversion, and comparison failures per spec
        with a notice. The first survivor supplies the headline; no survivors yield
        empty outputs. Repeated labels retain separate raw bounds.

        Placebo specs share `placebo_sweep` (`PlaceboInference.sweep`'s frames
        and refit count) with sensitivity diagnostics.
        `placebo_preparation_error` drops those specs without retrying the sweep.
        """
        observed = self.main_results[KEY_OBSERVED]
        att = float(
            self.main_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT, TREATED_COL]
        )
        # Relative effects use the fitted post-period counterfactual mean.
        avg_predicted = float(
            observed[observed.index >= self.treatment_ds].mean().mean() - att
        )
        results: list[tuple["InferenceSpec", pd.DataFrame, str, CITails]] = []
        comparisons: list[pd.DataFrame] = []
        bounds_by_label: dict[str, dict[str, Any]] = {}
        failures: dict[str, str] = {}
        # Bootstrap CI variants share resamples within this fit.
        bootstrap_resample_cache: dict[tuple[int, int, bool], Any] = {}
        for spec in inference_specs:
            spec_name = getattr(spec, "name", None)
            extra: dict[str, Any] = {}
            if placebo_sweep is not None and spec_name == "placebo":
                extra["per_iter"], extra["attempts"] = placebo_sweep
            elif spec_name == "bootstrap":
                extra["resample_cache"] = bootstrap_resample_cache
            try:
                if spec_name == "placebo" and placebo_preparation_error is not None:
                    raise RuntimeError(
                        f"shared placebo sweep failed: {placebo_preparation_error}"
                    ) from placebo_preparation_error
                bounds = spec.run(self, **extra)
                result = (
                    spec,
                    self._bounds_to_ci_frame(bounds, avg_predicted),
                    str(bounds.get("method", "")),
                    validate_ci_tails(str(bounds.get("ci_tails", "two"))),
                )
                comparison = self._build_inference_comparison([result])
            except Exception as exc:
                label = _unique_label(str(getattr(spec, "label", spec)), failures)
                failures[label] = f"{type(exc).__name__}: {exc}"
                self._emit_inference_notice(
                    f"{getattr(spec, 'label', spec)!r} inference failed "
                    f"({type(exc).__name__}: {exc}); dropping its CIs from this fit."
                )
                continue

            bounds_by_label[_unique_label(spec.label, bounds_by_label)] = bounds
            results.append(result)
            comparisons.append(comparison)
        if results and inference_specs and results[0][0] is not inference_specs[0]:
            self._emit_inference_notice(
                f"headline inference fell back to "
                f"{getattr(results[0][0], 'label', results[0][0])!r} because the "
                f"requested headline engine "
                f"{getattr(inference_specs[0], 'label', inference_specs[0])!r} failed."
            )
        headline = results[0][1] if results else pd.DataFrame()
        comparison = (
            pd.concat(comparisons, ignore_index=True)
            if comparisons
            else self._build_inference_comparison([])
        )
        return headline, comparison, bounds_by_label, failures

    @contextmanager
    def _as_fit_state(
        self,
        *,
        main_results: dict,
        df_all_periods: pd.DataFrame,
        df_pre_period: pd.DataFrame,
        normalization_parameters: pd.DataFrame,
        treatment_ds: pd.Timestamp,
        df_all_periods_long: pd.DataFrame | None = None,
    ) -> Generator[None, None, None]:
        """Temporarily install an alternate post-fit state on `self` so the
        inference engines (which read `self.main_results` / `self.df_*` /
        `self.normalization_parameters` / `self.treatment_ds`) run against it,
        then restore. Used by backdating to compute CIs on the pseudo-treatment
        panel through the same `compute_bounds` path as the main fit.
        `df_all_periods_long` is swapped only when provided (SDID; SC has none).
        Restoring the backing fields directly (then invalidating the
        derived-frame caches) avoids re-running the setters' side effects on the
        saved frames."""
        saved = (
            self.main_results,
            self._df_all_periods,
            self._df_pre_period,
            self._df_all_periods_long,
            self._normalization_parameters,
            self._treatment_ds,
        )
        try:
            self.main_results = main_results
            self.df_all_periods = df_all_periods
            self.df_pre_period = df_pre_period
            if df_all_periods_long is not None:
                self.df_all_periods_long = df_all_periods_long
            self.normalization_parameters = normalization_parameters
            self.treatment_ds = treatment_ds
            yield
        finally:
            # Restore the backing fields directly, not via the setters, then drop
            # the derived-frame caches. That fully reverts the swap only while the
            # setters write nothing beyond their field and those caches.
            (
                self.main_results,
                self._df_all_periods,
                self._df_pre_period,
                self._df_all_periods_long,
                self._normalization_parameters,
                self._treatment_ds,
            ) = saved
            self._invalidate_derived_frame_caches()

    def _validate_library_and_solver(self) -> None:
        """
        Validate the optimization_library and scipy_solver values.

        Raises:
            ValueError: If the specified optimization library is not in the
                list of valid libraries OR if the specified MSPE solver is not
                in the list of valid solvers.
        """
        cls = type(self)
        if self.optimization_library not in cls.VALID_OPTIMIZATION_LIBRARY_LIST:
            raise ValueError(
                f"'{self.optimization_library}' is not a valid optimization library. "
                f"Valid options are: {cls.VALID_OPTIMIZATION_LIBRARY_LIST}."
            )
        if self.scipy_solver not in cls.VALID_MSPE_SOLVER_LIST:
            raise ValueError(
                f"'{self.scipy_solver}' is not a valid method. "
                f"Valid options are: {cls.VALID_MSPE_SOLVER_LIST}."
            )

    def _validate_inputs(
        self,
        df_treated: pd.DataFrame,
        df_donor: pd.DataFrame,
        outcome_var: str,
        date_var: str,
        treatment_ds_var: str | None,
        treatment_ds: pd.Timestamp | None,
        unit_id_var: str | None = None,
    ) -> pd.Timestamp:
        """
        Validate input DataFrames and resolve the treatment date.

        Parameters:
            df_treated (pd.DataFrame): Data for the treated unit(s).
            df_donor (pd.DataFrame): Data for the donor units.
            outcome_var (str): The name of the outcome variable column.
            date_var (str): The name of the date variable column.
            treatment_ds_var (str, optional): Column in ``df_treated`` that
                contains the treatment date.
            treatment_ds (pd.Timestamp): Explicit treatment date.
            unit_id_var (str, optional): Unit identifier column.

        Returns:
            pd.Timestamp: The validated treatment date.
        """
        if not (treatment_ds_var or treatment_ds):
            raise ValueError(
                "Either `treatment_ds_var` or `treatment_ds` must be specified."
            )

        if treatment_ds_var is not None:
            if df_treated[treatment_ds_var].nunique() > 1:
                raise ValueError(
                    f"Only one unique value is allowed for {treatment_ds_var}."
                )
            else:
                treatment_ds = df_treated[treatment_ds_var].unique()[0]

        if not isinstance(treatment_ds, pd.Timestamp):
            # pyrefly: ignore [bad-argument-type, bad-assignment]
            treatment_ds = pd.Timestamp(treatment_ds)

        if not (
            (outcome_var in df_treated.columns) and (outcome_var in df_donor.columns)
        ):
            raise ValueError(
                f"{outcome_var} must be a column in both df_treated or df_donor."
            )

        if not ((date_var in df_treated.columns) and (date_var in df_donor.columns)):
            raise ValueError(
                f"{date_var} must be a column in both df_treated or df_donor."
            )

        # pyrefly: ignore [bad-return]
        return treatment_ds

    # ------------------------------------------------------------------
    # Shared plotting helpers (SC + SDID)
    # ------------------------------------------------------------------

    # Subclasses must define:
    #   get_unit_weights(include_intercept: bool) -> pd.DataFrame

    def _plot_main_results(
        self,
        resolved: Mapping[str, Any],
        date_cadence: str,
        outcome_label: str,
        date_label: str,
        treatment_date_label: str | None,
        treated_label: str | None,
        print_effects: bool,
        rolling_window: int,
        show_figures: bool,
        save_figures: bool,
        file_path: str | None,
        width: int,
        height: int,
        date_tick: str | None,
        date_tickformat: str | None,
        universal_font_size: int,
        decimals: int = 2,
        date_weights: pd.Series | None = None,
        style: PlotStyle = "classic",
    ) -> None:
        """Plot observed vs. counterfactual for the main estimation."""
        vprint("MAIN RESULTS...", verbose=self.verbose)
        extra: dict[str, Any] = (
            {"date_weights": date_weights} if date_weights is not None else {}
        )
        plot_module(style).plot_observed_v_counterfactual(
            observed=self.main_results[KEY_OBSERVED],
            predicted_counterfactual=self.main_results[KEY_PREDICTED],
            treatment_ds=self.treatment_ds,
            date_cadence=date_cadence,
            outcome_label=outcome_label,
            date_label=date_label,
            treatment_date_label=treatment_date_label,
            treated_label=treated_label,
            print_effects=print_effects,
            estimated_effects=self.main_results[KEY_ESTIMATED_EFFECTS],
            estimated_effects_cis=self.cis_for_main_effects
            if self.cis_for_main_effects is not None
            else None,
            confidence_level=self.confidence_level,
            rolling_window=rolling_window,
            show_figure=show_figures,
            save_figure=save_figures,
            file_path=file_path,
            estimates_type="main",
            width=width,
            height=height,
            date_tick=date_tick,
            tickformat=date_tickformat,
            universal_font_size=universal_font_size,
            decimals=decimals,
            **extra,
            **_wording(resolved),
        )

    def _plot_backdating_results(
        self,
        resolved: Mapping[str, Any],
        date_cadence: str,
        outcome_label: str,
        date_label: str,
        treated_label: str | None,
        print_effects: bool,
        rolling_window: int,
        show_figures: bool,
        save_figures: bool,
        file_path: str | None,
        width: int,
        height: int,
        date_tick: str | None,
        date_tickformat: str | None,
        universal_font_size: int,
        decimals: int = 2,
        date_weights: pd.Series | None = None,
        style: PlotStyle = "classic",
    ) -> None:
        """Plot observed vs. counterfactual for the backdating analysis."""
        if not self.backdating_results:
            return

        vprint("BACKDATING RESULTS...", verbose=self.verbose)
        backdating_cis = self.backdating_results[KEY_ESTIMATED_EFFECTS].drop(
            columns=[TREATED_COL]
        )
        extra: dict[str, Any] = (
            {"date_weights": date_weights} if date_weights is not None else {}
        )
        plot_module(style).plot_observed_v_counterfactual(
            observed=self.backdating_results[KEY_OBSERVED],
            predicted_counterfactual=self.backdating_results[KEY_PREDICTED],
            treatment_ds=self.backdating_results[KEY_PSEUDO_TREATMENT_DS],
            date_cadence=date_cadence,
            outcome_label=outcome_label,
            date_label=date_label,
            treated_label=treated_label,
            print_effects=print_effects,
            estimated_effects=self.backdating_results[KEY_ESTIMATED_EFFECTS][
                [TREATED_COL]
            ],
            estimated_effects_cis=backdating_cis
            if backdating_cis.shape[1] > 0
            else None,
            confidence_level=self.confidence_level,
            rolling_window=rolling_window,
            show_figure=show_figures,
            save_figure=save_figures,
            file_path=file_path,
            estimates_type="backdating",
            width=width,
            height=height,
            date_tick=date_tick,
            tickformat=date_tickformat,
            universal_font_size=universal_font_size,
            decimals=decimals,
            **extra,
            **_wording(resolved),
        )

    def _plot_placebo_results(
        self,
        resolved: Mapping[str, Any],
        weights_key: str,
        date_cadence: str,
        outcome_label: str,
        date_label: str,
        treatment_date_label: str | None,
        treated_label: str | None,
        rolling_window: int,
        show_figures: bool,
        save_figures: bool,
        file_path: str | None,
        width: int,
        height: int,
        date_tick: str | None,
        date_tickformat: str | None,
        universal_font_size: int,
        style: PlotStyle = "classic",
        decimals: int = 2,
    ) -> None:
        """Plot placebo estimated effects and pointwise effects; `decimals` sets the
        pointwise hovers' precision."""
        if not self.placebo_results:
            return

        vprint("PLACEBO ANALYSIS RESULTS...", verbose=self.verbose)
        module = plot_module(style)
        # Only the GeoLift placebo plot draws the treated gap beside the donors.
        treated: dict[str, Any] = (
            {
                "observed": self.main_results[KEY_OBSERVED],
                "predicted_counterfactual": self.main_results[KEY_PREDICTED],
            }
            if style == "geolift"
            else {}
        )

        module.plot_placebo_estimated_effects(
            estimated_effects=self.placebo_results[KEY_ESTIMATED_EFFECTS],
            weights=self.main_results[weights_key],
            effects_name=RELATIVE_EFFECT,
            treated_label=treated_label,
            decimals=self.decimals,
            show_figure=show_figures,
            save_figure=save_figures,
            file_path=file_path,
            width=width,
            height=height,
            universal_font_size=universal_font_size,
            **_wording(resolved),
        )

        module.plot_placebo_pointwise_effects(
            observed_placebo=self.placebo_results[KEY_OBSERVED],
            predicted_placebo=self.placebo_results[KEY_PREDICTED],
            treatment_ds=self.treatment_ds,
            date_cadence=date_cadence,
            outcome_label=outcome_label,
            date_label=date_label,
            treatment_date_label=treatment_date_label,
            treated_label=treated_label,
            rolling_window=rolling_window,
            show_figure=show_figures,
            save_figure=save_figures,
            file_path=file_path,
            width=width,
            height=height,
            date_tick=date_tick,
            tickformat=date_tickformat,
            universal_font_size=universal_font_size,
            decimals=decimals,
            **treated,
            **_wording(resolved),
        )

    def _plot_raw_trends_of_weighted_units(
        self,
        resolved: Mapping[str, Any],
        df_donor: pd.DataFrame,
        top_n_units: int,
        include_intercept: bool,
        outcome_label: str,
        date_label: str,
        treatment_date_label: str | None,
        treated_label: str | None,
        show_figure: bool,
        save_figure: bool,
        file_path: str | None,
        width: int,
        height: int,
        date_tick: str | None,
        date_tickformat: str | None,
        universal_font_size: int,
        decimals: int,
        style: PlotStyle = "classic",
    ) -> None:
        """Plot the raw trends of the top weighted donor units."""
        plot_module(style).plot_raw_trends_of_weighted_units(
            # Solver units: the plot de-normalizes the intercept itself.
            dweights=pd.DataFrame(
                _get_unit_weights(
                    self.main_results, include_intercept=include_intercept
                )
            ),
            df_donor=df_donor,
            dobserved=pd.DataFrame(self.main_results[KEY_OBSERVED]),
            normalization_parameters=self.normalization_parameters,
            top_n_units=top_n_units,
            include_intercept=include_intercept,
            outcome_var=self.outcome_var,
            date_var=self.date_var,
            unit_id_var=self.unit_id_var,
            outcome_label=outcome_label,
            date_label=date_label,
            treatment_ds=self.treatment_ds,
            treatment_date_label=treatment_date_label,
            treated_label=treated_label,
            show_figure=show_figure,
            save_figure=save_figure,
            file_path=file_path,
            width=width,
            height=height,
            date_tick=date_tick,
            tickformat=date_tickformat,
            universal_font_size=universal_font_size,
            decimals=decimals,
            **_wording(resolved),
        )
