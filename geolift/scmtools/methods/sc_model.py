# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.


import time
import warnings
from typing import Any, cast, ClassVar, Literal, Self, Sequence  # noqa: F401

import pandas as pd

from ..components import (
    BaseWeightsEstimator,
    CounterfactualBuilder,
    MSPEWeightEstimator,
    RegularizedSCWeightEstimator,
)
from ..components._solvers import (
    _demean_outcome_rows,
    _is_exact_fit,
    _solve_mspe_scipy,
    final_solver,
    start_weight_record,
)
from ..components.weights import (  # noqa: F401
    ElasticNetWeightEstimator,
    LassoWeightEstimator,
)
from ..configs import _MODEL_DEFAULT, ModelConfig
from ..exceptions import _boundary
from ..inference.config import InferenceSpec, resolve_inference
from ..utils.constants import (
    CITails,
    COL_ESTIMATE,
    COL_NO_DONORS,
    COL_TREATED_UNIT,
    DONOR_COL_PREFIX,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_PSEUDO_TREATMENT_DS,
    KEY_SUMMARY,
    KEY_UNIT_WEIGHTS,
    TREATED_COL,
    validate_bool,
)
from ..utils.data_prep import check_donor_quality, prep_data_for_modeling
from ..utils.main import arrow_to_numpy, print_df, vprint, warn_caller
from ..utils.sc_objectives import (
    calculate_errors,
    get_unit_weights as _get_unit_weights,
)
from ._sc_estimation import _SCEstimation
from ._sc_plots import _SCPlots
from .base import _CollateSpec, _StudyFitMixin


@_boundary
class SCModel(_StudyFitMixin, _SCEstimation, _SCPlots):
    """Synthetic control (SC) estimator for a single treated unit.

    Args:
        method: Weight method; "mspe" is the supported value.
            SCModel(method='lasso') is deprecated and will be removed in a
            future release; use RegularizedSCModel instead.
            SCModel(method='elastic_net') is deprecated and will be removed in
            a future release; use RegularizedSCModel instead.
            SCModel(method=None) is deprecated and will be removed in a future
            release; use SCModel, ASCModel or RegularizedSCModel instead. None
            picks the method by backdating cross-validation.
        normalize_data: Z-score each series on its pre-period mean and SD. When
            False, the outcome and each covariate are instead divided by their
            own power of ten, which puts their pre-period level in [10, 100),
            and the fit runs `check_donor_quality`, which warns about donors
            far from the treated level.
        fit_intercept: Fit an intercept alongside the donor weights, on the
            outcome rows only, so covariates are matched in levels.
        print_weights: With `verbose`, print the full weight table (True) or a
            one-line count (False).
        do_backdating: Refit at a pseudo treatment date inside the pre-period
            as a falsification check. Defaults to True.
        backdating_test_split: Final fraction of pre-period dates used as the
            backdating post-period. Defaults to 0.3.
        do_permutation_test: SCModel(do_permutation_test=...) is deprecated and
            will be removed in a future release; use inference=[Permutation()]
            instead. When `inference` is None, True adds permutation to the
            default and False removes it.
        do_placebo_analysis: Run the donor placebo sweep for the sensitivity
            summary in `placebo_results`; it does not choose the headline CI.
        remove_outliers: Before the main fit, drop donors whose placebo fits
            their own pre-period unusually poorly: the donor's pre-period
            RMSPE over the mean absolute value of its pre-period outcome is
            above the donors' mean plus two SDs. Post-period outcomes are not
            read. Inference treats the pruned donor pool as fixed, so the
            interval does not reflect this selection. Dropped donors are in
            `result().provenance["dropped_donors"]`. Defaults to False.
        do_bootstrap: SCModel(do_bootstrap=...) is deprecated and will be
            removed in a future release; use inference=[Placebo()] instead. It
            has no effect.
        bootstrap_iterations: SCModel(bootstrap_iterations=...) is deprecated
            and will be removed in a future release; use inference=[Placebo()]
            instead. It has no effect.
        confidence_level: Level of every interval and test. Defaults to 0.95.
        ci_tails: "two", or the finite bound of a one-sided interval ("lower"
            tests a positive effect). Defaults to "two".
        decimals: Rounding of printed tables. Defaults to 4.
        optimization_library: MSPE solver backend, "cvxpy" or "scipy".
        scipy_solver: scipy method, "SLSQP" or "trust-constr"; read when
            `optimization_library="scipy"`.
        error_type: Cross-validation loss ("squared", "absolute" or "mean") for
            lasso / elastic-net weights and for `method=None`.
        restrict_weights: SCModel(restrict_weights=...) is deprecated and will
            be removed in a future release; use non_negative_weights and
            sum_to_one_weights instead. Its "mspe" entry sets both.
        non_negative_weights: Constrain MSPE donor weights to [0, 1].
        sum_to_one_weights: Constrain MSPE donor weights to sum to one.
        verbose: Print progress and results; correctness notices print
            regardless. Defaults to True.
        inference: Inference specs, all reported in `inference_comparison`.
            The headline CI comes from the first that succeeds, after the
            default engine, if listed, moves to the front. None uses
            `default_inference_specs` adjusted by `do_permutation_test`; `[]`
            runs no inference.
        config: Shared base arguments. An explicit argument wins over `config`,
            which wins over the default.
        n_jobs: Most inference worker processes; None sizes the pool
            automatically and 1 runs inference in this process. See `SCMBase`.

    Attributes:
        VALID_METHOD_LIST: Weight methods `method` accepts.

    References:
        Abadie, A. and Gardeazabal, J. (2003). The Economic Costs of Conflict:
        A Case Study of the Basque Country. American Economic Review, 93(1),
        113-132.
        Abadie, A., Diamond, A. and Hainmueller, J. (2010). Synthetic Control
        Methods for Comparative Case Studies: Estimating the Effect of
        California's Tobacco Control Program. Journal of the American
        Statistical Association, 105(490), 493-505.

    Examples:
        California's tobacco program, with the 38 other states as donors:

        >>> import pandas as pd
        >>> from geolift.scmtools import Placebo, SCModel, StudyConfig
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
        >>> model = SCModel(
        ...     remove_outliers=False,
        ...     do_backdating=False,
        ...     inference=[Placebo(ci_method="clt")],
        ...     verbose=False,
        ... )
        >>> result = model.fit(study=study).result()
        >>> round(result.att, 2)
        -11.11
        >>> result.lower_ci < result.att < result.upper_ci
        True
    """

    VALID_METHOD_LIST: ClassVar[list[str]] = ["mspe", "lasso", "elastic_net"]

    # SC supports the full inference matrix: Wald/CLT, empirical quantile, and
    # exact rank test-inversion. See `PlaceboInference` / `PermutationInference`
    # `compute_bounds`.
    supported_ci_methods: tuple[str, ...] = ("clt", "quantile", "inversion")

    # SC `clt` studentizes the placebo effects (Ferman & Pinto 2021): see
    # `SCMBase.clt_studentizes`.
    clt_studentizes: bool = True

    # SC supports the controls-only (Efron-Tukey / augsynth-style) jackknife:
    # the single treated unit can't be dropped, so LOO runs over the donor pool
    # (see `_refit_with_jackknife_loo` and `JackknifeInference`).
    supports_controls_only_jackknife: bool = True

    # SC supports conformal inference; it has the
    # `_impose_null` / `_refit_main` test-inversion hooks. The pre-period df
    # offset is config-dependent (intercept vs sum-to-one), set in __init__.
    supports_conformal: bool = True

    # SC-family weights are fit on the pre-period ONLY, and `_impose_null(tau0)`
    # shifts ONLY the treated post-period outcomes. So the refit-under-the-null
    # counterfactual (KEY_PREDICTED) is tau0-invariant, and the DID residual is
    # exactly `u(tau0) = u_main` with the post block shifted by -tau0. This lets
    # `ConformalInference` compute the whole tau0 grid analytically from the main
    # fit (no per-grid-point refit). Inherited by ASCModel / RegularizedSCModel
    # (also pre-period-fit). The flag gates the fast path; estimators that leave
    # it False fall back to the exact per-grid-point refit.
    _conformal_refit_tau0_affine: bool = True

    # SC supports permutation inference (single-treated; donor pool keeps the
    # original treated as a candidate via `include_treated_as_donor`).
    supports_permutation: bool = True

    # SC's preferred CI construction when an inference spec leaves
    # `ci_method=None`: the studentized `clt` placebo, which in simulation came
    # closest to nominal coverage at modest width, including under AR(1) serial
    # correlation, while `inversion` over-covers and `quantile` under-covers. It
    # also matches SDID, whose placebo CI is CLT-based.
    preferred_ci_method: str = "clt"

    _estimator_label: ClassVar[str] = "SC"

    def __init__(
        self,
        *,
        method: str | None = "mspe",
        normalize_data: bool = False,
        fit_intercept: bool = True,
        print_weights: bool = True,
        do_backdating: bool = _MODEL_DEFAULT["do_backdating"],
        backdating_test_split: float = _MODEL_DEFAULT["backdating_test_split"],
        do_permutation_test: bool | None = None,
        do_placebo_analysis: bool = True,
        remove_outliers: bool = False,
        do_bootstrap: bool = False,
        bootstrap_iterations: int | None = None,
        confidence_level: float = _MODEL_DEFAULT["confidence_level"],
        ci_tails: CITails = _MODEL_DEFAULT["ci_tails"],
        decimals: int = _MODEL_DEFAULT["decimals"],
        optimization_library: str = "cvxpy",
        scipy_solver: str = "SLSQP",
        error_type: str = "squared",
        restrict_weights: dict[str, bool] | None = None,
        non_negative_weights: bool = True,
        sum_to_one_weights: bool = True,
        verbose: bool = _MODEL_DEFAULT["verbose"],
        inference: Sequence[InferenceSpec] | None = None,
        config: ModelConfig | None = None,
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

        # Subclasses pass `method="mspe"`, so only direct callers see these
        # warnings.
        if method != "mspe":
            if method is None:
                warnings.warn(
                    "SCModel(method=None) is deprecated and will be removed in a "
                    "future release; use SCModel, ASCModel or RegularizedSCModel "
                    "instead.",
                    FutureWarning,
                    stacklevel=2,
                )
            else:
                warnings.warn(
                    f"SCModel(method={method!r}) is deprecated and will be "
                    "removed in a future release; use RegularizedSCModel instead.",
                    FutureWarning,
                    stacklevel=2,
                )

        # `method` and `restrict_weights` are deprecated; the MSPE constraints
        # are the `non_negative_weights` / `sum_to_one_weights` toggles.
        self.do_cv = method is None
        self.method = "" if method is None else method
        self.normalize_data = validate_bool("normalize_data", normalize_data)
        self.fit_intercept = validate_bool("fit_intercept", fit_intercept)
        self.error_type = error_type
        # MSPE weight constraints: with `fit_intercept`, the eight
        # Doudchenko-Imbens combinations (cvxpy solver). True/True is the simplex.
        self.non_negative_weights = validate_bool(
            "non_negative_weights", non_negative_weights
        )
        self.sum_to_one_weights = validate_bool(
            "sum_to_one_weights", sum_to_one_weights
        )
        self.restrict_weights = {
            "mspe": True,
            "lasso": True,
            "elastic_net": True,
        }
        if restrict_weights is not None:
            warnings.warn(
                "SCModel(restrict_weights=...) is deprecated and will be removed "
                "in a future release; use non_negative_weights and "
                "sum_to_one_weights instead.",
                FutureWarning,
                stacklevel=2,
            )
            # The deprecated `restrict_weights["mspe"]` sets both constraints and
            # overrides the toggles.
            self.restrict_weights.update(restrict_weights)
            self.non_negative_weights = self.restrict_weights["mspe"]
            self.sum_to_one_weights = self.restrict_weights["mspe"]

        # Conformal `df_adjustment` pre-period DOF offset over the `p` donor
        # weights (base default 0). The pre-period MSPE fit estimates
        # `(p - 1 if sum_to_one_weights else p) + (1 if fit_intercept else 0)`
        # parameters (see `_solve_mspe_scipy`), so the offset is
        # `int(fit_intercept) - int(sum_to_one_weights)`: 0 for the default
        # simplex+intercept (the intercept's DOF and the sum-to-one constraint's
        # lost DOF cancel), +1 when only an intercept is fit, -1 when only the
        # simplex constraint applies. Set after the `restrict_weights` shim so it
        # reflects the effective constraints. (Penalized subclasses inherit this
        # via super().__init__; for sklearn weights the count is approximate.)
        self._conformal_pre_period_df_offset = int(self.fit_intercept) - int(
            self.sum_to_one_weights
        )

        # `do_permutation_test` is a deprecated boolean selector, resolved
        # against `inference` and the shape default in `fit` via
        # `resolve_inference`.
        self.inference = inference
        # Warn only when the legacy boolean is actively selecting (truthy),
        # mirroring `do_bootstrap` below; an explicit `False` is the benign
        # "leave it off" idiom (the engine is not in the default anyway).
        if do_permutation_test:
            warnings.warn(
                "SCModel(do_permutation_test=...) is deprecated and will be "
                "removed in a future release; use inference=[Permutation()] "
                "instead.",
                FutureWarning,
                stacklevel=2,
            )
        self.do_permutation_test = (
            None
            if do_permutation_test is None
            else validate_bool("do_permutation_test", do_permutation_test)
        )

        # `do_bootstrap` is ignored: a donor-pool bootstrap is not a valid
        # inference procedure with one treated unit, and `BootstrapInference`
        # (the SDID cluster bootstrap) needs several.
        self.do_bootstrap = do_bootstrap
        self.bootstrap_iterations = bootstrap_iterations
        if do_bootstrap:
            warnings.warn(
                "SCModel(do_bootstrap=...) is deprecated and will be removed in a "
                "future release; use inference=[Placebo()] instead.",
                FutureWarning,
                stacklevel=2,
            )
        if bootstrap_iterations is not None:
            warnings.warn(
                "SCModel(bootstrap_iterations=...) is deprecated and will be "
                "removed in a future release; use inference=[Placebo()] instead.",
                FutureWarning,
                stacklevel=2,
            )

        self.remove_outliers = validate_bool("remove_outliers", remove_outliers)
        self.outliers: list[Any] | None = None

        # SCModel composes the weight estimator + counterfactual
        # builder ABCs from `components/`. The counterfactual builder is
        # stateless and reused across every fit; the weight estimator is
        # rebuilt per call inside `_runSC` because `self.method` can be ""
        # until `_choose_method_with_cv` resolves it (see fit()).
        self._counterfactual_builder = CounterfactualBuilder()

    def _build_weight_estimator(self, *, print_weights: bool) -> BaseWeightsEstimator:
        """Return a fresh weight estimator for `self.method`. Inference loops
        (placebo / permutation / bootstrap) call this with `print_weights=False`
        so the per-iteration fits stay quiet."""
        if self.method == "mspe":
            # `optimization_library` / `scipy_solver` are validated against the
            # class lists in `SCMBase._validate_library_and_solver` at __init__,
            # so the cast to the Literal types is safe here.
            return MSPEWeightEstimator(
                optimization_library=cast(
                    Literal["cvxpy", "scipy"], self.optimization_library
                ),
                scipy_solver=cast(Literal["SLSQP", "trust-constr"], self.scipy_solver),
                fit_intercept=self.fit_intercept,
                non_negative_weights=self.non_negative_weights,
                sum_to_one_weights=self.sum_to_one_weights,
                # Unique weights when several fit the pre-period exactly.
                min_norm_ties=self.fit_intercept
                and self.non_negative_weights
                and self.sum_to_one_weights,
                print_weights=print_weights,
                decimals=self.decimals,
            )
        if self.method == "lasso":
            return RegularizedSCWeightEstimator(
                l1_ratio=1.0,
                fit_intercept=self.fit_intercept,
                non_negative_weights=self.restrict_weights["lasso"],
                error_type=self.error_type,
                print_weights=print_weights,
                decimals=self.decimals,
            )
        if self.method == "elastic_net":
            return RegularizedSCWeightEstimator(
                fit_intercept=self.fit_intercept,
                non_negative_weights=self.restrict_weights["elastic_net"],
                error_type=self.error_type,
                print_weights=print_weights,
                decimals=self.decimals,
            )
        raise ValueError(
            f"'{self.method}' is not a valid method. Valid options are: "
            f"{SCModel.VALID_METHOD_LIST}."
        )

    def _validate_method(
        self,
    ) -> None:
        """
        Validate the method and MSPE solver used.

        Raises:
            ValueError: If the method is not valid or if the scipy_solver is not valid.
        """
        if self.method not in SCModel.VALID_METHOD_LIST:
            raise ValueError(
                f"'{self.method}' is not a valid method. Valid options are: {SCModel.VALID_METHOD_LIST}."
            )
        if self.scipy_solver not in SCModel.VALID_MSPE_SOLVER_LIST:
            raise ValueError(
                f"'{self.scipy_solver}' is not a valid method. Valid options are: {SCModel.VALID_MSPE_SOLVER_LIST}."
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
        Validate all input parameters and return validated treatment date.

        Extends the base validation with a check that only one treated unit
        is present in df_treated.

        Parameters:
            df_treated (pd.DataFrame): A pandas DataFrame containing data for the treated unit.
            df_donor (pd.DataFrame): A pandas DataFrame containing data for the donor units.
            outcome_var (str): The name of the outcome variable column in both `df_treated` and `df_donor`.
            date_var (str): The name of the date variable column in both `df_treated` and `df_donor`.
            treatment_ds_var (str, optional): The name of the column in `df_treated` that contains the date.
            treatment_ds (pd.Timestamp): A pandas Timestamp representing the date of treatment.
            unit_id_var (str, optional): The name of the unit identifier variable column.
        """

        if unit_id_var is not None:
            n_treated = df_treated[unit_id_var].unique().shape[0]
            if n_treated > 1:
                raise ValueError(
                    f"Only one treated unit is allowed (got {n_treated}); set "
                    'StudyConfig(aggregation_method="mean") (or "sum") to '
                    "collapse the treated units into one first."
                )

        return super()._validate_inputs(
            df_treated, df_donor, outcome_var, date_var, treatment_ds_var, treatment_ds
        )

    def _check_and_set_scipy_solver(self, df_pre_period: pd.DataFrame) -> None:
        """
        Check and set the MSPE solver.

        Parameters:
            df_pre_period (pd.DataFrame): The dataframe containing the pre-treatment period data.

        Notes:
            This function checks if the specified MSPE solver converges and updates the solver if necessary.
            It is called when the method is either set to MSPE or left unspecified.
        """
        self.scipy_solver = self._requested_scipy_solver

        if self.optimization_library == "scipy":
            vprint(
                f"Assessing convergence of mspe w/ {self.scipy_solver} solver (called when optimization_library is set to scipy and method is either set to mspe or left unspecified)...".upper(),
                verbose=self.verbose,
            )
            if self.do_cv or self.method == "mspe":
                # Reach past `MSPEWeightEstimator` down to the scipy primitive
                # directly: the warm-up needs the resolved solver name (SLSQP
                # vs trust-constr fallback) to mutate `self.scipy_solver`, and
                # the estimator abstraction discards that tuple element. The
                # mutated value gates several multiprocessing-vs-serial
                # decisions later in the fit path because trust-constr isn't
                # spawn-safe. As in the main fit, any intercept applies to the
                # outcome rows only, not the stacked covariate rows.
                y = df_pre_period[TREATED_COL]
                X = df_pre_period.drop(columns=TREATED_COL)
                fit_intercept = self.fit_intercept
                n_out = int((self.df_all_periods.index < self.treatment_ds).sum())
                if fit_intercept and n_out < len(y):
                    y, X, _, _ = _demean_outcome_rows(y, X, n_out)
                    fit_intercept = False
                _, self.scipy_solver = _solve_mspe_scipy(
                    y=y,
                    X=X,
                    fit_intercept=fit_intercept,
                    non_negative_weights=self.non_negative_weights,
                    sum_to_one_weights=self.sum_to_one_weights,
                    initial_scipy_solver=self.scipy_solver,
                )
            vprint("Assessment complete.".upper(), "\n\n", verbose=self.verbose)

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
        Fits the Synthetic Control model to a given treated unit and fixed donor pool.

        Parameters:
            df_treated (pd.DataFrame): A pandas DataFrame containing data for the treated unit.
            df_donor (pd.DataFrame): A pandas DataFrame containing data for the donor units.
            outcome_var (str): The name of the outcome variable column in both `df_treated` and `df_donor`.
            covariates (List[str]): A list of names of covariate columns in both `df_treated` and `df_donor`, used to estimate SC weights. Each is scaled separately, so a power-of-ten change of its units (persons vs thousands) does not change the weights.
            date_var (str): The name of the date variable column in both `df_treated` and `df_donor`.
            unit_id_var (str): The name of the unit identifier variable column in both `df_treated` and `df_donor`.
            treatment_ds_var (str, optional): The name of the column in `df_treated` that contains the date
            treatment_ds (pd.Timestamp): A pandas Timestamp representing the date of treatment.

        Returns:
            SCModel: The fitted synthetic control model instance.

        Notes:
            This function performs the following steps:
            1. Chooses the optimal method using cross-validation if none is specified.
            2. Prepares the data for modeling by normalizing and splitting it into pre-treatment and all periods DataFrames.
            3. Runs the synthetic control model using the chosen method and prints the estimated effects.
            4. Optionally runs backdating analysis, permutation tests, and placebo analysis.
        """

        fit_st = time.time()

        treatment_ds = self._validate_inputs(
            df_treated,
            df_donor,
            outcome_var,
            date_var,
            treatment_ds_var,
            treatment_ds,
            unit_id_var=unit_id_var,
        )

        self._store_parameters(
            outcome_var, covariates, date_var, unit_id_var, treatment_ds=treatment_ds
        )

        df_treated = arrow_to_numpy(
            df_treated.sort_values(by=[unit_id_var, date_var]).reset_index(drop=True)
        )
        df_donor = arrow_to_numpy(
            df_donor.sort_values(by=[unit_id_var, date_var]).reset_index(drop=True)
        )

        # The level ratios mean nothing on normalized outcomes.
        if not self.normalize_data:
            check_donor_quality(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var=self.outcome_var,
                date_var=self.date_var,
                unit_id_var=self.unit_id_var,
                treatment_ds=self.treatment_ds,
                verbose=self.verbose,
            )

        self._scale_factors = {}
        df_all_periods, df_pre_period, normalization_parameters, df_all_periods_long = (
            prep_data_for_modeling(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var=self.outcome_var,
                covariates=self.covariates,
                date_var=self.date_var,
                treatment_ds=self.treatment_ds,
                unit_id_var=self.unit_id_var,
                normalize_data=self.normalize_data,
                scale_factors=self._scale_factors,
            )
        )
        # Populate the post-fit wide-matrix properties immediately so the
        # uniform-signature `_iteration_run` (which reads them
        # via `self.df_all_periods` etc.) works during outlier detection
        # (`_find_outliers` runs a pre-fit placebo pass before the main fit).
        # They are updated below if outlier removal drops donor columns.
        self.normalization_parameters = normalization_parameters
        self.df_all_periods = df_all_periods
        self.df_pre_period = df_pre_period
        self.df_all_periods_long = df_all_periods_long
        # SCModel is single-treated by construction. Set BEFORE
        # `_remove_outliers` (which runs `_find_outliers` → `_run_placebo_analysis`)
        # so any inference path that reads `n_treated_units` mid-fit
        # (e.g. the outlier-detection pre-fit placebo) sees the correct count.
        self.n_treated_units = 1

        self._check_and_set_scipy_solver(df_pre_period)

        self.outliers = None
        if self.remove_outliers:
            df_all_periods, df_pre_period, df_donor, self.normalization_parameters = (
                self._remove_outliers(
                    df_all_periods=df_all_periods,
                    df_pre_period=df_pre_period,
                    df_donor=df_donor,
                    unit_id_var=self.unit_id_var,
                    normalization_parameters=self.normalization_parameters,
                    treatment_ds=self.treatment_ds,
                )
            )
            # Keep df_all_periods_long consistent with the wide-format frames:
            # _remove_outliers drops outlier donor columns from the wide format,
            # so drop the corresponding rows from the long format too. Donor
            # units are stored under the `DONOR_COL_PREFIX` prefix per
            # `prep_data_for_modeling`'s `id_map` convention.
            if self.outliers:
                df_all_periods_long = df_all_periods_long[
                    ~df_all_periods_long[self.unit_id_var].isin(
                        [f"{DONOR_COL_PREFIX}{u}" for u in self.outliers]
                    )
                ]
            self.df_all_periods = df_all_periods
            self.df_pre_period = df_pre_period
            self.df_all_periods_long = df_all_periods_long
        self.n_donors = int(df_donor[self.unit_id_var].nunique())

        if self.do_cv:
            vprint(
                "Running cross-validation to choose method...".upper(),
                verbose=self.verbose,
            )
            self.method = self._choose_method_with_cv(
                df_treated=df_treated,
                df_donor=df_donor,
                cv_test_split=self.backdating_test_split,
            )
        self._validate_method()

        # MAIN RESULTS
        vprint(
            f"Getting main results (method = {self.method})...\n".upper(),
            verbose=self.verbose,
        )
        vprint(
            f"{'*' * 4} Sample sizes {'*' * 4}\n"
            f"Number of treated units: {df_treated[[self.unit_id_var]].nunique().values[0]:,}\n"
            f"Number of donor units: {self.n_donors:,}\n",
            verbose=self.verbose,
        )
        start_weight_record()
        self.main_results = self._runSC(
            df_all_periods=df_all_periods,
            df_pre_period=df_pre_period,
            treated_column=TREATED_COL,
            normalization_parameters=self.normalization_parameters[TREATED_COL],
            treatment_ds=self.treatment_ds,
            print_weights=self.verbose and self.print_weights,
        )
        self.final_solver = final_solver()
        self._warn_if_exact_pre_fit()
        if self.verbose and not self.print_weights:
            self._emit_weight_summary(
                self.main_results[KEY_UNIT_WEIGHTS], weight_type="Donor"
            )
        effects_to_print = self.main_results[KEY_ESTIMATED_EFFECTS]
        inference_specs = resolve_inference(
            self.inference,
            self.default_inference_specs(self.n_treated_units, self.n_donors),
            do_permutation_test=self.do_permutation_test,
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
            vprint(
                f"\nGetting backdating results (method = {self.method})...".upper(),
                verbose=self.verbose,
            )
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
        # inference-only engine).
        if self.placebo_results and KEY_SUMMARY in self.placebo_results:
            vprint(
                f"\nGetting placebo results (method = {self.method})...".upper(),
                verbose=self.verbose,
            )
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

    def _warn_if_exact_pre_fit(self) -> None:
        """Warn when the main fit matches the treated pre-period exactly
        (`_is_exact_fit`), as it can when donors outnumber pre-periods: the
        weights then have the freedom to fit noise."""
        observed = self.main_results[KEY_OBSERVED].iloc[:, 0]
        predicted = self.main_results[KEY_PREDICTED].iloc[:, 0]
        pre = observed.index < self.treatment_ds
        y = observed[pre].to_numpy(dtype=float)
        if _is_exact_fit(y, y - predicted[pre].to_numpy(dtype=float)):
            warn_caller(
                f"The pre-period fit is exact ({self.n_donors} donors, "
                f"{int(pre.sum())} pre-periods), so the weights can fit noise; "
                "SDIDModel or fewer donors is more reliable."
            )

    def _choose_method_with_cv(
        self,
        df_treated: pd.DataFrame,
        df_donor: pd.DataFrame,
        cv_test_split: float = 0.3,  # when calling it in fit(), we will set to backdating_test_split!
    ) -> str:
        """
        Performs cross-validation to determine the synthetic control method with the lowest pre-treatment prediction error.

        Parameters:
            df_treated (pd.DataFrame): A pandas DataFrame containing data for the treated unit.
            df_donor (pd.DataFrame): A pandas DataFrame containing data for the donor units.
            cv_test_split (float, optional): The proportion of pre-treatment data to use for cross-validation. Defaults to 0.3.

        Returns:
            str: The name of the method with the lowest mean squared prediction error in the cross-validation test.

        Raises:
            ValueError: Backdating failed for every method.

        Notes:
            This function performs the following steps:
            1. Iterates over a list of valid methods and applies each method to the data using backdating, skipping a method whose backdating fails.
            2. Computes the mean squared prediction error for each method in the cross-validation test.
            3. Returns the method with the lowest mean squared prediction error.
        """

        cv_results = {}
        for method_to_try in SCModel.VALID_METHOD_LIST:
            self.method = method_to_try
            cv_model = self._run_backdating(
                df_treated=df_treated,
                df_donor=df_donor,
                backdating_test_split=cv_test_split,
            )
            if not cv_model:
                continue

            cv_model.update(
                {
                    key: cv_model[key][
                        cv_model[key].index >= cv_model[KEY_PSEUDO_TREATMENT_DS]
                    ]
                    for key in [KEY_OBSERVED, KEY_PREDICTED]
                }
            )
            cv_results[method_to_try] = calculate_errors(
                cv_model[KEY_OBSERVED][TREATED_COL],
                cv_model[KEY_PREDICTED][TREATED_COL],
                error_type=self.error_type,
            )

        if not cv_results:
            raise ValueError(
                "Cross-validation could not choose a method: backdating failed for "
                "every method."
            )

        if self.verbose:
            vprint(
                f"CV identified {min(cv_results, key=cv_results.__getitem__).upper()} as the best method to estimate SC weights."
            )
            output_str = {k: f"{v:,.{self.decimals}f}" for k, v in cv_results.items()}
            vprint(
                "Avg prediction errors by method:",
                output_str,
                " \n\n",
            )

        # return method with the lowest prediction error in CV-test
        return min(cv_results, key=cv_results.__getitem__)

    _COLLATE_SPEC: ClassVar[_CollateSpec] = _CollateSpec(
        rename_main_to_estimate=True,
        include_main_cis=True,
        # Only placebo retains a sensitivity summary block; permutation /
        # bootstrap are inference engines (their CIs live in `cis_for_main_effects`
        # / `inference_comparison`), not summary sources.
        optional_summary_sources=(("placebo_results", "Placebo Effects "),),
        leading_scalar_cols=((COL_NO_DONORS, "n_donors"),),
        treated_label_col=COL_TREATED_UNIT,
    )

    def collate_results(
        self,
        treated_label: str | None = None,
    ) -> pd.DataFrame:
        """Returns the fit's results as one wide DataFrame.

        Main effects with CIs, `[Backdating] ` columns when backdating ran, the
        placebo sensitivity summary when present, and a leading donor count.

        Args:
            treated_label: Value of a leading treated-unit column; omitted when
                None.

        Returns:
            One row per effect (average and relative).
        """
        return self.result().to_frame(treated_label)

    def get_weights(self, include_intercept: bool = True) -> pd.DataFrame | None:
        """get_weights() is deprecated and will be removed in a future release; use
        get_unit_weights() instead.

        Args:
            include_intercept: Keep the intercept row, in outcome units.

        Returns:
            `unit` and `weight` columns sorted by descending weight, or None
            before `fit()`.
        """
        warnings.warn(
            "get_weights() is deprecated and will be removed in a future release; "
            "use get_unit_weights() instead.",
            FutureWarning,
            stacklevel=2,
        )
        return self.get_unit_weights(include_intercept)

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
