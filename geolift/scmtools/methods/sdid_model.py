# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.


import time
import warnings
from contextlib import contextmanager
from typing import Any, ClassVar, Generator, Self, Sequence

import numpy as np
import pandas as pd

from ..components import CounterfactualBuilder, WeightedTWFEEstimator
from ..components._solvers import final_solver, start_weight_record
from ..configs import _MODEL_DEFAULT, ModelConfig
from ..exceptions import _boundary, SCMToolsWarning
from ..inference._sdid_resampling import placebo_refit
from ..inference.config import InferenceSpec, resolve_inference
from ..utils.constants import (
    CITails,
    COL_ESTIMATE,
    COL_NO_DONORS,
    COL_NO_TREATED,
    COL_TREATED,
    COL_TREATED_UNITS,
    INTERCEPT,
    KEY_ESTIMATED_EFFECTS,
    KEY_SUMMARY,
    KEY_TIME_WEIGHTS,
    KEY_UNIT_REG_PARAM,
    KEY_UNIT_WEIGHTS,
    NORM_STD,
    TREATED_COL,
    validate_bool,
    validate_int,
)
from ..utils.data_prep import check_donor_quality, prep_data_for_modeling
from ..utils.main import arrow_to_numpy, print_df, vprint, warn_caller
from ..utils.sc_objectives import get_unit_weights as _get_unit_weights
from ._sdid_estimation import _SDIDEstimation
from ._sdid_plots import _SDIDPlots
from .base import _CollateSpec, _StudyFitMixin, SCMToolsModel


@_boundary
class SDIDModel(_StudyFitMixin, _SDIDEstimation, _SDIDPlots):
    """Synthetic difference-in-differences (SDiD) estimator.

    Args:
        print_weights: With `verbose`, print the full unit and time weight
            tables (True) or one count line per axis (False).
        do_backdating: Refit at a pseudo treatment date inside the pre-period
            as a falsification check. Defaults to True.
        backdating_test_split: Final fraction of pre-period dates used as the
            backdating post-period. Defaults to 0.3.
        do_placebo_analysis: Run the placebo sweep for the sensitivity summary
            in `placebo_results`; it does not choose the headline CI. None runs
            it only for one treated unit. Skipped unless donors outnumber
            treated units.
        placebo_iterations: Pseudo-treated replicates per placebo sweep with
            several treated units, at least 2; one treated unit enumerates the
            donors instead.
        confidence_level: Level of every interval and test. Defaults to 0.95.
        ci_tails: "two", or the finite bound of a one-sided interval ("lower"
            tests a positive effect). Defaults to "two".
        decimals: Rounding of printed tables. Defaults to 4.
        optimization_library: Weight solver backend, "cvxpy" or "scipy";
            "scipy" does not take covariates.
        scipy_solver: scipy method, "SLSQP" or "trust-constr"; read when
            `optimization_library="scipy"`.
        cv_for_regularization: Pick the unit penalty from 20 values in
            [0, zeta] by fitting on the first 70% of the pre-period and scoring
            on the rest; False uses zeta, the paper's default.
        verbose: Print progress and results; correctness notices print
            regardless. Defaults to True.
        inference: Inference specs, all reported in `inference_comparison`.
            The headline CI comes from the first that succeeds, after the
            default engine, if listed, moves to the front. None uses
            `default_inference_specs`; `[]` runs no inference. Placebo and
            jackknife intervals are `clt` only, and conformal is not supported.
        config: Shared base arguments. An explicit argument wins over `config`,
            which wins over the default.
        n_jobs: Most inference worker processes; None sizes the pool
            automatically and 1 runs inference in this process. See `SCMBase`.
        fast_resample: Use cached rows and, on eligible panels without
            covariates, compute placebo paths and frozen-penalty bootstrap
            effects directly from the wide panel. False requests full refits.
            Numerical solvers can differ slightly within tolerance.
        use_time_weights: Estimate the time weights; False uses uniform
            `1/T_pre` weights with a zero intercept.

    References:
        Arkhangelsky, D., Athey, S., Hirshberg, D. A., Imbens, G. W. and
        Wager, S. (2021). Synthetic Difference-in-Differences. American
        Economic Review, 111(12), 4088-4118.

    Examples:
        One treated unit routes inference to the donor placebo:

        >>> import pandas as pd
        >>> from geolift.scmtools import SDIDModel, StudyConfig
        >>> from geolift.scmtools.datasets import load_abadie_et_al_2010
        >>> df = load_abadie_et_al_2010()
        >>> df["year"] = pd.to_datetime(df["year"].astype(str), format="%Y")
        >>> df["treated"] = df["california"].astype(int)
        >>> study = StudyConfig(
        ...     panel=df,
        ...     outcome_var="cigsale",
        ...     unit_id_var="statename",
        ...     date_var="year",
        ...     treatment_var="treated",
        ...     treatment_ds="1989-01-01",
        ... )
        >>> result = SDIDModel(do_backdating=False, verbose=False).fit(study=study).result()
        >>> round(result.att, 1)
        -15.3
        >>> result.method
        'placebo'
    """

    # Conformal inference is NOT supported for SDID, for two reasons (the second
    # fatal): (1) ESTIMAND: the moving-block conformal CI brackets the gap-ATT
    # (`X @ ω + ω0`), which differs from the reported TWFE τ̂ (the time weights λ
    # and the two-way fixed effects that define τ̂ never enter the gap); and
    # (2) VALIDITY: SDID's λ are estimated to balance the pre-period, shrinking
    # pre- vs post-period residuals, so they are non-exchangeable over time and
    # break the time-stationarity conformal requires (Chernozhukov, Wuthrich and
    # Zhu 2021, Assumption 5).
    # SDID uses τ̂-centered placebo/jackknife/bootstrap instead. `_impose_null` /
    # `_refit_main` remain but are unreachable while this flag is False.
    supports_conformal: bool = False

    # SDID exposes the controls-only (Efron-Tukey / augsynth-style) jackknife at
    # N_treated == 1 ONLY: a second τ̂-centered option there alongside placebo.
    # `JackknifeInference` consults this flag only when N_treated == 1; at N>=2
    # it always uses the paper Algorithm 3 (frozen-weight all-unit LOO), so the
    # flag is irrelevant there. `_refit_with_jackknife_loo` branches on
    # N_treated to provide the full-refit donor LOO the controls-only variant needs.
    supports_controls_only_jackknife: bool = True

    # Jackknife is a paper method for SDID (Algorithm 3), so an n == 1 jackknife
    # degrading to the controls-only variant warrants a notice.
    jackknife_is_paper_default: bool = True

    # Placebo variance follows Arkhangelsky et al. (2021) Algorithm 4:
    # V̂_placebo = (1/iterations) Σ (τ̂_b - τ̄)²: divide by iterations (ddof=0) at
    # any N_treated, not the sample-variance (ddof=1) convention SC uses over
    # enumerated donors.
    # Read by `PlaceboInference._clt_bounds`.
    _placebo_population_variance: bool = True

    # SDID studentizes the `clt` placebo effects (each placebo replicate's effect
    # / its own pre-period two-way RMSPE, SE rescaled by the treated unit(s)')
    # rather than the raw effect SD. The raw SD assumes cross-unit homoskedasticity
    # (Arkhangelsky et al. 2021, Alg. 4), which an outlier treated unit violates,
    # collapsing coverage; studentizing restores it. Applies at every n_treated
    # (single-treated: per-donor RMSPE; multi-treated: per-cluster aggregate
    # RMSPE). The `KEY_PREDICTED` it reads is the donor-only DiD form, whose ω/λ
    # are renormalized; that differs from the raw-weight two-way path only when
    # Σω != 1, i.e. the frozen-weight jackknife, which reads no counterfactual.
    # Bootstrap and jackknife likewise read none, so this affects the placebo
    # route only -- the default at n_treated == 1.
    clt_studentizes: bool = True

    _estimator_label: ClassVar[str] = "SDID"

    def __init__(
        self,
        *,
        print_weights: bool = True,
        do_backdating: bool = _MODEL_DEFAULT["do_backdating"],
        backdating_test_split: float = _MODEL_DEFAULT["backdating_test_split"],
        do_placebo_analysis: bool | None = None,
        placebo_iterations: int = 100,
        confidence_level: float = _MODEL_DEFAULT["confidence_level"],
        ci_tails: CITails = _MODEL_DEFAULT["ci_tails"],
        decimals: int = _MODEL_DEFAULT["decimals"],
        optimization_library: str = "cvxpy",
        scipy_solver: str = "SLSQP",
        cv_for_regularization: bool = True,
        verbose: bool = _MODEL_DEFAULT["verbose"],
        inference: Sequence[InferenceSpec] | None = None,
        config: ModelConfig | None = None,
        fast_resample: bool = True,
        use_time_weights: bool = True,
        n_jobs: int | None = None,
    ) -> None:
        super().__init__(
            confidence_level=confidence_level,
            ci_tails=ci_tails,
            do_backdating=do_backdating,
            backdating_test_split=backdating_test_split,
            decimals=decimals,
            verbose=verbose,
            optimization_library=optimization_library,
            scipy_solver=scipy_solver,
            print_weights=print_weights,
            do_placebo_analysis=do_placebo_analysis,
            config=config,
            n_jobs=n_jobs,
        )
        self._validate_library_and_solver()

        self.cv_for_regularization = validate_bool(
            "cv_for_regularization", cv_for_regularization
        )
        self._fast_resample = validate_bool("fast_resample", fast_resample)
        # When False, skip the SDiD time-weight estimation stage entirely and use
        # uniform 1/T_pre pre-period weights (zero intercept). Consumed in `_runSDID`;
        # forwarded by GSDIDModel (its ridge correction then reads
        # the uniform λ too). Direct resampling fits honor this flag as well.
        self.use_time_weights = validate_bool("use_time_weights", use_time_weights)
        # Lazy cache for `fast_resample`: {unit_id -> its long-panel rows}. Guarded by a LIVE reference
        # to the exact long frame it was built from (`_long_by_unit_frame`, compared with `is`) plus the
        # `unit_id_var`. Holding the frame reference both makes the identity check mechanically safe
        # (the source object can't be GC'd and have its id reused under us) and self-invalidates the
        # cache whenever a new fit installs a different long frame.
        self._long_by_unit_frame: pd.DataFrame | None = None
        self._long_by_unit_cache: dict[Any, pd.DataFrame] | None = None
        self._long_by_unit_key: tuple | None = None
        self.placebo_iterations = validate_int(
            "placebo_iterations", placebo_iterations, minimum=2
        )
        self.inference = inference

        # Per-iteration unit regularization parameter for `_refit_with_pseudo_treated`.
        # ``None`` (default) means re-estimate per iteration. Callers wanting
        # to reuse the main fit's value (e.g. for stricter iteration-to-
        # iteration comparability) can set this after `fit()`:
        #
        #     model.fit(...)
        #     model.placebo_unit_regularization_parameter = (
        #         model.main_results[KEY_UNIT_REG_PARAM]
        #     )
        #     results = PlaceboInference().run(model)
        #
        # Set/read through the property below: assignment validates that the
        # value is None or a finite non-negative float. Spawn-mode workers
        # pickle the estimator with whatever value is set at submit time, so
        # mutating mid-run on the main process does NOT propagate; set the
        # value before invoking `PlaceboInference().run(model)`.
        self._placebo_unit_regularization_parameter: float | None = None

        # Per-resample unit regularization for `_refit_with_bootstrap_resample`.
        # ``None`` (default) re-estimates the penalty per draw (CV when
        # `cv_for_regularization`); `BootstrapInference` sets it to the main fit's
        # penalty for the `freeze_regularization` fast path (rationale in its
        # `compute_bounds`). Spawn-mode workers pickle the value set at dispatch.
        self._bootstrap_unit_regularization_parameter: float | None = None
        self._warm_start_unit_regularization_parameter: float | None = None

        # SDIDModel composes the weight estimator + counterfactual
        # builder + effects estimator from `components/`. `CounterfactualBuilder`
        # produces the per-period synthetic trajectory (KEY_PREDICTED); the
        # `WeightedTWFEEstimator` produces the SDID scalar τ̂ (KEY_ESTIMATED_EFFECTS)
        # given the SDID-derived unit + time weights: via the closed-form ω/λ
        # double difference on the eligible fast path, else the equivalent
        # weighted PanelOLS (entity + time fixed effects). Both are stateless and
        # reused across every fit; weight estimators are rebuilt per-call
        # inside `_runSDID` so inference loops can pass `print_weights=False`
        # without mutating a shared instance.
        self._counterfactual_builder = CounterfactualBuilder()
        self._twfe_estimator = WeightedTWFEEstimator()

    @property
    def placebo_unit_regularization_parameter(self) -> float | None:
        """Unit penalty pinned for placebo refits; None re-estimates it per refit."""
        return self._placebo_unit_regularization_parameter

    @placebo_unit_regularization_parameter.setter
    def placebo_unit_regularization_parameter(self, value: float | None) -> None:
        if value is None:
            self._placebo_unit_regularization_parameter = None
            return
        if not isinstance(value, (int, float)) or isinstance(value, bool):
            raise TypeError(
                "placebo_unit_regularization_parameter must be None or a "
                f"finite non-negative float; got {value!r}."
            )
        if not np.isfinite(value) or value < 0:
            raise ValueError(
                "placebo_unit_regularization_parameter must be None or a "
                f"finite non-negative float; got {value!r}."
            )
        self._placebo_unit_regularization_parameter = float(value)

    def _fit_from_frames(
        self,
        df_treated: pd.DataFrame,
        df_donor: pd.DataFrame,
        outcome_var: str,
        covariates: list[str],
        date_var: str,
        unit_id_var: str,
        treatment_ds_var: str | None = None,
        treatment_ds: pd.Timestamp | None = None,
    ) -> Self:
        """
        Fits SDiD model to a given set of treated units and donor pool.

        Parameters:
            df_treated (pd.DataFrame): A pandas DataFrame containing data for the treated unit.
            df_donor (pd.DataFrame): A pandas DataFrame containing data for the donor units.
            outcome_var (str): The name of the outcome variable column in both `df_treated` and `df_donor`.
            covariates (List[str]): A list of time-varying covariate columns
                present in both ``df_treated`` and ``df_donor``. Covariates are
                incorporated via stacking (Abadie et al. 2010): each covariate's
                pre-treatment values are pivoted, divided by their own
                power-of-ten factor and appended as extra rows to the
                pre-treatment data, influencing unit weight estimation only,
                with the unit-weight intercept on the outcome rows. They are not
                included in the final TWFE regression, unlike the outcome
                adjustment of Arkhangelsky et al. (2021), so a covariate that
                treatment moves cannot bias the effect.
            date_var (str): The name of the date variable column in both `df_treated` and `df_donor`.
            unit_id_var (str): The name of the unit identifier variable column in both `df_treated` and `df_donor`.
            treatment_ds_var (str, optional): The name of the column in `df_treated` that contains the date
            treatment_ds (pd.Timestamp): A pandas Timestamp representing the date of treatment.

        Returns:
            SDIDModel: The fitted SDiD model instance.

        Notes:
            This function performs the following steps:
            1. Stores the input parameters for later use.
            2. Prepares the data for modeling by sorting, resetting indices, and
               stacking covariates (if any) onto the pre-treatment data per
               Abadie et al. (2010).
            3. Runs SDiD model using the prepared data and prints the estimated effects.
            4. Optionally runs backdating analysis, placebo tests, and jackknife analysis if specified.
        """

        fit_st = time.time()

        treatment_ds = self._validate_inputs(
            df_treated, df_donor, outcome_var, date_var, treatment_ds_var, treatment_ds
        )

        self._store_parameters(
            outcome_var, covariates, date_var, unit_id_var, treatment_ds=treatment_ds
        )

        if covariates:
            warnings.warn(
                "SDIDModel uses covariates for unit weight estimation only "
                "(stacking per Abadie et al. 2010). Covariates are not included "
                "in the final TWFE regression formula.",
                SCMToolsWarning,
                # 3, not 2: warn -> _fit_from_frames -> fit (dispatcher) -> user.
                stacklevel=3,
            )

        df_treated = arrow_to_numpy(
            df_treated.sort_values(by=[unit_id_var, date_var]).reset_index(drop=True)
        )
        df_donor = arrow_to_numpy(
            df_donor.sort_values(by=[unit_id_var, date_var]).reset_index(drop=True)
        )

        fold = self._cv_fold
        if fold is not None and fold.panel is not None:
            panel = fold.panel
            self._scale_factors = fold.scales.copy()
        else:
            self._scale_factors = {}
            panel = prep_data_for_modeling(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var=self.outcome_var,
                covariates=self.covariates,
                date_var=self.date_var,
                treatment_ds=self.treatment_ds,
                unit_id_var=self.unit_id_var,
                normalize_data=False,
                scale_factors=self._scale_factors,
            )
            if fold is not None:
                fold.panel = panel
                fold.scales = self._scale_factors.copy()
        df_all_periods, df_pre_period, normalization_parameters, df_all_periods_long = (
            panel
        )
        self.normalization_parameters = normalization_parameters
        self.df_all_periods = df_all_periods
        self.df_pre_period = df_pre_period
        self.df_all_periods_long = df_all_periods_long

        treated_columns = df_all_periods.columns[
            df_all_periods.columns.str.startswith(TREATED_COL)
        ].tolist()
        donor_columns = df_all_periods.columns[
            ~df_all_periods.columns.isin(treated_columns)
        ].tolist()

        self.n_treated_units = len(treated_columns)
        self.n_donors = len(donor_columns)

        check_donor_quality(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var=self.outcome_var,
            date_var=self.date_var,
            unit_id_var=self.unit_id_var,
            treatment_ds=self.treatment_ds,
            method="SDID",
            n_treated=self.n_treated_units,
            verbose=self.verbose,
        )

        # MAIN RESULTS
        vprint("Getting main results...\n".upper(), verbose=self.verbose)
        vprint(
            f"{'*' * 4} Sample sizes {'*' * 4}\n"
            f"Number of treated units: {self.n_treated_units:,}\n"
            f"Number of donor units: {self.n_donors:,}\n",
            verbose=self.verbose,
        )

        start_weight_record()
        self.main_results = self._runSDID(
            df_all_periods=df_all_periods,
            df_pre_period=df_pre_period,
            df_all_periods_long=df_all_periods_long,
            treated_columns=treated_columns,
            donor_columns=donor_columns,
            normalization_parameters=self.normalization_parameters.iloc[:, 0],
            treatment_ds=self.treatment_ds,
            print_weights=self.verbose and self.print_weights,
            verbose=self.verbose,
        )
        self.final_solver = final_solver()
        if self.verbose and not self.print_weights:
            self._emit_weight_summary(
                self.main_results[KEY_UNIT_WEIGHTS], weight_type="Donor"
            )
            # Skipped when `use_time_weights=False`: KEY_TIME_WEIGHTS still holds
            # a synthesized uniform 1/T_pre series, which no estimator produced.
            if self.use_time_weights:
                self._emit_weight_summary(
                    self.main_results[KEY_TIME_WEIGHTS], weight_type="Time"
                )
        effects_to_print = self.main_results[KEY_ESTIMATED_EFFECTS]

        inference_specs = resolve_inference(
            self.inference,
            self.default_inference_specs(self.n_treated_units, self.n_donors),
        )
        (
            self.placebo_results,
            self.cis_for_main_effects,
            self.inference_comparison,
            self._inference_bounds,
        ) = self._run_inference_methods(
            inference_specs=inference_specs,
            do_placebo_analysis=self.do_placebo_analysis,
            verbose=False,
        )
        effects_to_print = pd.concat(
            [effects_to_print, self.cis_for_main_effects], axis=1
        )
        print_df(
            df=effects_to_print.rename(columns={TREATED_COL: COL_ESTIMATE}),
            text="Estimated Effects",
            decimals=self.decimals,
            verbose=self.verbose,
        )

        # BACKDATING RESULTS
        if self.do_backdating:
            vprint("\nGetting backdating results...".upper(), verbose=self.verbose)
            self.backdating_results = self._run_backdating(
                df_treated=df_treated,
                df_donor=df_donor,
                backdating_test_split=self.backdating_test_split,
            )
            if self.backdating_results:
                print_df(
                    df=self.backdating_results[KEY_ESTIMATED_EFFECTS].rename(
                        columns={TREATED_COL: COL_ESTIMATE}
                    ),
                    text="Backdating Effects",
                    decimals=self.decimals,
                    verbose=self.verbose,
                )

        # PLACEBO RESULTS (sensitivity summary; absent when placebo ran as an
        # inference-only engine, e.g. multi-treated
        # SDID where sensitivity is scoped to n_treated == 1).
        if self.placebo_results and KEY_SUMMARY in self.placebo_results:
            vprint("\nGetting placebo results...".upper(), verbose=self.verbose)
            print_df(
                df=self.placebo_results[KEY_SUMMARY],
                text="Summary of Placebo Effects",
                decimals=self.decimals,
                verbose=self.verbose,
            )

        # Deferred inference-selection notices (drops / coercions / soft-fails),
        # printed as a padded block here at the end rather than mid-output.
        self._flush_inference_notices()

        fit_et = time.time()
        vprint(
            "\nAggregate Runtime: ",
            f"{(fit_et - fit_st) / 60:,.2f}",
            "minutes",
            verbose=self.verbose,
        )

        return self

    def warm_start_from(self, other: SCMToolsModel) -> Self:
        """Pin the unit penalty to another SDID fit; re-estimate all weights."""
        super().warm_start_from(other)
        penalty = other.main_results.get(KEY_UNIT_REG_PARAM)
        if penalty is None:
            raise ValueError("warm_start_from requires a resolved SDID unit penalty.")
        self._warm_start_unit_regularization_parameter = float(penalty)
        return self

    def _refit_with_pseudo_treated(
        self,
        donor_subset: list[str],
        *,
        include_treated_as_donor: bool = False,
    ) -> dict[str, Any]:
        """Refit with ``donor_subset`` in the pseudo-treated role."""
        if include_treated_as_donor:
            raise NotImplementedError(
                "SDIDModel does not support `include_treated_as_donor=True` "
                "(permutation-style donor-pool semantics)."
            )
        donors = [x for x in self.donor_columns if x not in donor_subset]
        if self._fast_resample:
            result = placebo_refit(self, donor_subset, donors)
            if result is not None:
                return result
        return self._refit_block(
            treated_source_units=donor_subset,
            donor_source_units=donors,
            normalization_parameters=self.treated_normalization,
            unit_regularization_parameter=self.placebo_unit_regularization_parameter,
        )

    @contextmanager
    def _impose_null(
        self,
        tau0: float,
        post_periods: list[pd.Timestamp] | None = None,
    ) -> Generator[None, None, None]:
        """Shift treated post outcomes by ``tau0`` on both model scales."""
        if not np.isfinite(tau0):
            raise ValueError(f"_impose_null: `tau0` must be finite; got {tau0!r}.")
        norm_std = float(self.normalization_parameters.loc[NORM_STD].iloc[0])
        tau0_scaled = tau0 / norm_std

        orig_wide = self.df_all_periods
        orig_long = self.df_all_periods_long
        treated_cols = self.treated_columns

        shifted_wide = orig_wide.copy()
        if post_periods is None:
            wide_mask = shifted_wide.index >= self.treatment_ds
        else:
            wide_mask = shifted_wide.index.isin(post_periods)
        shifted_wide.loc[wide_mask, treated_cols] = (
            shifted_wide.loc[wide_mask, treated_cols] - tau0_scaled
        )

        shifted_long = orig_long.copy()
        long_treated = shifted_long[self.unit_id_var].isin(treated_cols)
        if post_periods is None:
            long_post = shifted_long[self.date_var] >= self.treatment_ds
        else:
            long_post = shifted_long[self.date_var].isin(post_periods)
        shifted_long.loc[long_treated & long_post, self.outcome_var] = (
            shifted_long.loc[long_treated & long_post, self.outcome_var] - tau0
        )

        self.df_all_periods = shifted_wide
        self.df_all_periods_long = shifted_long
        try:
            yield
        finally:
            self.df_all_periods = orig_wide
            self.df_all_periods_long = orig_long

    def _refit_main(self) -> dict[str, Any]:
        """Fully re-estimate SDID on the model's current panel state."""
        return self._runSDID(
            df_all_periods=self.df_all_periods,
            df_pre_period=self.df_pre_period,
            df_all_periods_long=self.df_all_periods_long,
            treated_columns=self.treated_columns,
            donor_columns=self.donor_columns,
            normalization_parameters=self.normalization_parameters.iloc[:, 0],
            treatment_ds=self.treatment_ds,
            print_weights=False,
            verbose=False,
        )

    def _long_by_unit(self) -> dict[Any, pd.DataFrame]:
        """Cache long-panel slices by unit for resample refits."""
        df = self.df_all_periods_long
        key = (self.unit_id_var,)
        cache = self._long_by_unit_cache
        if (
            cache is None
            or self._long_by_unit_frame is not df
            or self._long_by_unit_key != key
        ):
            # An explicit loop avoids pandas GroupBy's mapping-like `.keys`
            # behavior and the C416 autofix that would reintroduce it.
            cache = {}
            for uid, grp in df.groupby(self.unit_id_var, sort=False):
                cache[uid] = grp
            self._long_by_unit_cache = cache
            self._long_by_unit_frame = df
            self._long_by_unit_key = key
        return cache

    def _refit_block(
        self,
        *,
        treated_source_units: Sequence[str],
        donor_source_units: Sequence[str],
        unit_regularization_parameter: float | None = None,
        normalization_parameters: pd.Series | None = None,
        synthetic_unit_prefix: str | None = None,
    ) -> dict[str, Any]:
        """Refit an isolated SDID-family block from source-unit occurrences.

        A prefix gives repeated sources distinct identities. Dispatch through
        ``_runSDID`` preserves subclass corrections without replacing fit state.
        """
        treated_sources = tuple(treated_source_units)
        donor_sources = tuple(donor_source_units)
        overlap = set(treated_sources) & set(donor_sources)
        if overlap:
            raise ValueError(
                "Source units cannot be both treated and donor units in one "
                f"block refit; overlap: {sorted(overlap, key=str)}."
            )
        if synthetic_unit_prefix is None and (
            len(set(treated_sources)) != len(treated_sources)
            or len(set(donor_sources)) != len(donor_sources)
        ):
            raise ValueError(
                "Repeated source units require `synthetic_unit_prefix` so each "
                "occurrence receives a distinct identity."
            )

        wide: dict[str, pd.Series] = {}
        pre: dict[str, pd.Series] = {}
        long_parts: list[pd.DataFrame] = []
        treated_columns: list[str] = []
        donor_columns: list[str] = []
        long_by_unit = self._long_by_unit() if self._fast_resample else None

        for is_treated, sources, output_columns in (
            (True, treated_sources, treated_columns),
            (False, donor_sources, donor_columns),
        ):
            role = "y" if is_treated else "x"
            for index, source in enumerate(sources):
                output = (
                    source
                    if synthetic_unit_prefix is None
                    else f"{role}_{synthetic_unit_prefix}{index}"
                )
                output_columns.append(output)
                wide[output] = self.df_all_periods[source]
                pre[output] = self.df_pre_period[source]
                rows = (
                    long_by_unit[source].copy()
                    if long_by_unit is not None
                    else self.df_all_periods_long[
                        self.df_all_periods_long[self.unit_id_var] == source
                    ].copy()
                )
                rows[self.unit_id_var] = output
                rows[COL_TREATED] = int(is_treated)
                long_parts.append(rows)

        normalization = (
            self.normalization_parameters.iloc[:, 0]
            if normalization_parameters is None
            else normalization_parameters
        )
        return self._runSDID(
            df_all_periods=pd.DataFrame(wide),
            df_pre_period=pd.DataFrame(pre),
            df_all_periods_long=pd.concat(long_parts, ignore_index=True),
            treated_columns=treated_columns,
            donor_columns=donor_columns,
            normalization_parameters=normalization,
            treatment_ds=self.treatment_ds,
            unit_regularization_parameter=unit_regularization_parameter,
            print_weights=False,
            verbose=False,
        )

    def _refit_with_bootstrap_resample(
        self,
        resampled_ids: list[str],
    ) -> dict[str, Any]:
        """Refit one whole-unit bootstrap draw with occurrence identities."""
        treated_set = set(self.treated_columns)
        return self._refit_block(
            treated_source_units=[x for x in resampled_ids if x in treated_set],
            donor_source_units=[x for x in resampled_ids if x not in treated_set],
            synthetic_unit_prefix="boot",
            # None re-estimates the penalty per draw; a set value freezes the
            # main-fit penalty across draws.
            unit_regularization_parameter=self._bootstrap_unit_regularization_parameter,
        )

    def _refit_with_jackknife_loo(
        self,
        unit_to_drop: str,
    ) -> dict[str, Any]:
        """Leave one unit out, freezing weights only for multi-treated SDID."""
        jackknife_long = self.df_all_periods_long[
            self.df_all_periods_long[self.unit_id_var] != unit_to_drop
        ]
        shared_kwargs: dict[str, Any] = {
            "df_all_periods": self.df_all_periods.drop(columns=[unit_to_drop]),
            "df_pre_period": self.df_pre_period.drop(columns=[unit_to_drop]),
            "df_all_periods_long": jackknife_long,
            "treated_columns": [x for x in self.treated_columns if x != unit_to_drop],
            "donor_columns": [x for x in self.donor_columns if x != unit_to_drop],
            "normalization_parameters": self.normalization_parameters.iloc[:, 0],
            "treatment_ds": self.treatment_ds,
            "print_weights": False,
            "verbose": False,
        }
        if self.n_treated_units == 1:
            # Controls-only full refit: pass NO frozen weights so `_runSDID`
            # re-estimates ω, λ, τ over the reduced donor pool.
            return self._runSDID(**shared_kwargs)
        # Algorithm 3: freeze the main-fit unit/time weights; only τ, α, β refit.
        unit_weights = self.main_results[KEY_UNIT_WEIGHTS]
        time_weights = self.main_results[KEY_TIME_WEIGHTS]
        return self._runSDID(
            **shared_kwargs,
            unit_weights=unit_weights[
                [x for x in unit_weights.index if x != unit_to_drop]
            ],
            time_weights=time_weights,
        )

    _COLLATE_SPEC: ClassVar[_CollateSpec] = _CollateSpec(
        rename_main_to_estimate=True,
        include_main_cis=True,
        optional_summary_sources=(("placebo_results", "Placebo Effects "),),
        leading_scalar_cols=(
            (COL_NO_TREATED, "n_treated_units"),
            (COL_NO_DONORS, "n_donors"),
        ),
        treated_label_col=COL_TREATED_UNITS,
    )

    def collate_results(
        self,
        treated_label: str | None = None,
    ) -> pd.DataFrame:
        """Returns the fit's results as one wide DataFrame.

        Main effects with CIs, `[Backdating] ` columns when backdating ran, the
        placebo sensitivity summary when present, and leading treated and donor
        counts.

        Args:
            treated_label: Value of a leading treated-units column; omitted
                when None.

        Returns:
            One row per effect (average and relative).
        """
        return self.result().to_frame(treated_label)

    def get_unit_weights(self, include_intercept: bool = True) -> pd.DataFrame | None:
        """Returns the donor weights of the main fit.

        Args:
            include_intercept: Keep the intercept row, in outcome units.

        Returns:
            `unit` and `weight` columns sorted by descending weight, or None
            before `fit()`.
        """
        return _get_unit_weights(
            self.main_results,
            weights_key=KEY_UNIT_WEIGHTS,
            include_intercept=include_intercept,
            intercept_scale=self._outcome_scale(),
        )

    def get_time_weights(self, include_intercept: bool = True) -> pd.DataFrame | None:
        """Returns the pre-period time weights of the main fit.

        Args:
            include_intercept: Keep the intercept row, in outcome units.

        Returns:
            `date_var` and `weight` columns, the intercept row first, or None
            before `fit()`.
        """
        if KEY_TIME_WEIGHTS not in self.main_results:
            warn_caller("Time weights are not estimated yet; call fit() first.")
            vprint("Time weights not yet estimated. Run fit() first.")
            return None

        dw = pd.DataFrame(self.main_results[KEY_TIME_WEIGHTS], copy=True)
        dw.insert(0, self.date_var, dw.index)
        dw.columns = [self.date_var, "weight"]
        dw.loc[dw[self.date_var] == INTERCEPT, "weight"] *= self._outcome_scale()
        dw = dw if include_intercept else dw[dw[self.date_var] != INTERCEPT]

        return dw.reset_index(drop=True)
