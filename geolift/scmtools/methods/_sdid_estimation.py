# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""SDID regularization penalties, the unit- and time-weight fit, and backdating for
`SDIDModel`."""

from dataclasses import dataclass, field
from typing import Any, cast, Literal

import numpy as np
import pandas as pd

from ..components import (
    CounterfactualBuilder,
    MSPEWeightEstimator,
    WeightedTWFEEstimator,
)
from ..components._solvers import start_weight_record
from ..utils.constants import (
    INTERCEPT,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_PSEUDO_TREATMENT_DS,
    KEY_TIME_REG_PARAM,
    KEY_TIME_WEIGHTS,
    KEY_UNIT_REG_PARAM,
    KEY_UNIT_WEIGHTS,
    NORM_MEAN,
    NORM_STD,
    TREATED_COL,
)
from ..utils.data_prep import prep_data_for_modeling
from ..utils.main import vprint, warn_caller
from ..utils.sc_objectives import reverse_normalization
from ._sdid_inference import _SDIDInference


def _get_first_diff_std(
    X: pd.DataFrame,
) -> float:
    """Compute the standard deviation of first differences across donor units.

    Parameters:
        X (pd.DataFrame): Pre-period data for donor units (columns = donors,
            rows = time periods).
    """
    deltas = X.diff()
    deltas = deltas.iloc[1:]  # drop first NaN row

    ## average first differences
    delta_mean = deltas.to_numpy().mean()

    sigma2 = ((deltas - delta_mean) ** 2).to_numpy().mean()

    return sigma2**0.5


def _get_sdid_regularization_parameter(
    df_pre_period: pd.DataFrame,
    donor_columns: list[str],
    n_treated_units: float,
    t_treatment_periods: float,
) -> float:
    """
    Returns the baseline regularization parameter (zeta) used for estimating SDID unit and time weights.

    Follows Arkhangelsky et al. (2021):
        zeta = (N_treated * T_post)^{1/4} * sigma_delta

    Parameters:
        df_pre_period (pd.DataFrame): Pre-period data.
        donor_columns (List[str]): Column names for donor units.
        n_treated_units (float): Number of treated units.
        t_treatment_periods (float): Number of post-treatment periods.
    """

    first_diff_std = _get_first_diff_std(X=df_pre_period[donor_columns])
    zeta = ((n_treated_units * t_treatment_periods) ** 0.25) * first_diff_std

    return zeta


def _runCVforUnitRegularization(
    y: pd.DataFrame,
    X: pd.DataFrame,
    default_regularization_parameter: float,
    weight_estimator: MSPEWeightEstimator,
) -> float:
    """Pick the SDID unit-regularization penalty via 70/30 walk-forward CV.

    Tests 20 candidates linearly spaced in `[0, default_regularization_parameter]`;
    for each, fits SDID unit weights on the first 70% of the pre-period and
    scores MSE on the held-out 30%. Returns the penalty with the lowest test
    error.

    `weight_estimator` is a pre-configured `MSPEWeightEstimator` (typically
    via `SDIDModel._build_weight_estimator(weight_type="Donor",
    print_weights=False)`); stateless, so one instance serves the batched
    `fit_path` call over all 20 candidates."""
    # Only use frac_cv of pre-treatment data for CV
    frac_cv = 0.70
    y_cv = y.iloc[: int(y.shape[0] * frac_cv),]
    X_cv = X.iloc[: int(X.shape[0] * frac_cv), :]

    num_penalties_to_test = 20
    penalties_to_test = np.linspace(
        0, 1.0 * default_regularization_parameter, num_penalties_to_test
    ).tolist()
    y_cv_mean = y_cv.mean(axis=1)
    # Caller-side `x.shape[0] * zeta^2` scaling matches the SDID paper's
    # `n * zeta^2` regularization (Arkhangelsky et al. 2021, Section 5). The
    # design is fixed across the grid, so `fit_path` canonicalizes the cvxpy
    # problem once instead of rebuilding it per candidate.
    results = weight_estimator.fit_path(
        y=y_cv_mean,
        X=X_cv,
        regularization_parameters=[X_cv.shape[0] * pen**2 for pen in penalties_to_test],
    )

    ### calculate errors on pseudo-test period
    d_errors: dict[float, Any] = {}
    y_p = y.iloc[y_cv.shape[0] :, :].mean(axis=1)
    X_p = X.iloc[X_cv.shape[0] :, :]
    X_aug = np.hstack((np.ones((X_p.shape[0], 1)), X_p))
    for i in range(len(penalties_to_test)):
        d_errors[penalties_to_test[i]] = np.mean((y_p - X_aug.dot(results[i])) ** 2)
    ### return penalty with the lowest prediction error
    return min(d_errors, key=d_errors.__getitem__)


@dataclass
class _SDIDFold:
    """Read-only panel and uncorrected fits for one prediction-only CV window."""

    panel: tuple[pd.DataFrame, pd.DataFrame, pd.DataFrame, pd.DataFrame] | None = None
    scales: dict[str, float] = field(default_factory=dict)
    bases: dict[bool, dict[str, Any]] = field(default_factory=dict)


class _SDIDEstimation(_SDIDInference):
    """The SDID fit (`_runSDID`) and backdating, mixed into `SDIDModel`."""

    # Set by `SDIDModel.__init__`.
    _cv_fold: _SDIDFold | None = None
    cv_for_regularization: bool
    use_time_weights: bool
    _warm_start_unit_regularization_parameter: float | None
    _counterfactual_builder: CounterfactualBuilder
    _twfe_estimator: WeightedTWFEEstimator

    def _build_weight_estimator(
        self,
        *,
        weight_type: Literal["Donor", "Time"],
        print_weights: bool,
    ) -> MSPEWeightEstimator:
        """Return a fresh `MSPEWeightEstimator` configured for SDID's
        sum-to-one + non-negative constraints. `weight_type` selects the
        print-table label ("Donor units" vs "Time periods"). When several
        weight vectors fit exactly, both take the minimum-norm one."""
        return MSPEWeightEstimator(
            optimization_library=cast(
                Literal["cvxpy", "scipy"], self.optimization_library
            ),
            scipy_solver=cast(Literal["SLSQP", "trust-constr"], self.scipy_solver),
            fit_intercept=True,
            non_negative_weights=True,
            sum_to_one_weights=True,
            min_norm_ties=True,
            print_weights=print_weights,
            decimals=self.decimals,
            weight_type=weight_type,
        )

    def _runSDID(
        self,
        df_all_periods: pd.DataFrame,
        df_pre_period: pd.DataFrame,
        df_all_periods_long: pd.DataFrame,
        treated_columns: list[str],
        donor_columns: list[str],
        normalization_parameters: pd.Series,
        treatment_ds: pd.Timestamp,
        unit_weights: pd.Series | None = None,
        time_weights: pd.Series | None = None,
        unit_regularization_parameter: float | None = None,
        print_weights: bool = False,  # Not using class print_weights to allow for print-suppression when backdating
        verbose: bool = True,
    ) -> dict[str, Any]:
        """
        Runs the core logic of SDiD.

        Parameters:
            df_all_periods (pd.DataFrame): A pandas DataFrame containing data for all periods (datetime index).
            df_pre_period (pd.DataFrame): A pandas DataFrame containing pre-treatment period data.
            df_all_periods_long (pd.DataFrame): Long-format panel with
                raw-scale outcome, prefixed unit IDs (``y``/``y_``/``x_``),
                and a ``treated`` indicator. Used to build the TWFE
                regression panel.
            treated_columns (List[str]): A list of column names for the treated units.
            donor_columns (List[str]): A list of column names for the donor units.
            normalization_parameters (pd.Series): A pandas Series containing normalization parameters.
            treatment_ds (pd.Timestamp): A pandas Timestamp representing the treatment date.
            unit_weights (Optional[pd.Series]): A pandas Series containing unit weights. If not provided, will be estimated. Defaults to None.
            time_weights (Optional[pd.Series]): A pandas Series containing time weights. If not provided, will be estimated. Defaults to None.
            unit_regularization_parameter (Optional[float]): The regularization parameter for unit weights. If not provided, will be estimated. Defaults to None.
            print_weights (bool): Whether to print the estimated weights. Defaults to False.
            verbose (bool): Whether to print verbose output. Defaults to True.

        Returns:
            dict: A dictionary containing the results of the SDiD analysis, including observed values, predicted counterfactuals, and estimated treatment effects.

        Notes:
            ``t_treatment_periods`` is computed from ``df_all_periods.index``
            (which retains its datetime index), rather than from row-count
            differences with ``df_pre_period``.
        """

        # `results` holds a mix of DataFrame (observed/predicted/estimated_effects)
        # and Series (unit_weights, time_weights), so annotate as Any to allow
        # both.
        results: dict[str, Any] = {}

        # Only prediction-only CV fits install this fold-local cache. GSDID
        # adds its correction after this method returns, replacing entries
        # in the result dictionary. Keep the uncorrected base separate.
        bases = self._cv_fold.bases if self._cv_fold is not None else None
        if bases:
            if self.use_time_weights in bases:
                return bases[self.use_time_weights].copy()
            other = bases[not self.use_time_weights]
            unit_weights = other[KEY_UNIT_WEIGHTS]
            results[KEY_UNIT_WEIGHTS] = unit_weights
            results[KEY_UNIT_REG_PARAM] = other[KEY_UNIT_REG_PARAM]

        n_treated_units = len(treated_columns)
        t_treatment_periods = (df_all_periods.index >= treatment_ds).sum()

        # Number of outcome-only rows in df_pre_period (before covariate blocks).
        # When covariates are stacked, df_pre_period has extra rows appended.
        # Regularization parameters must be computed from outcome rows only to
        # avoid cross-block boundary artifacts in _get_first_diff_std.
        n_pre_outcome = (df_all_periods.index < treatment_ds).sum()

        df_all_periods_raw_scale = reverse_normalization(
            df=df_all_periods,
            normalization_mean=normalization_parameters[NORM_MEAN],
            normalization_sd=normalization_parameters[NORM_STD],
        )
        results[KEY_OBSERVED] = pd.DataFrame(
            df_all_periods_raw_scale[treated_columns].mean(axis=1)
        )
        results[KEY_OBSERVED].columns = [TREATED_COL]

        if unit_regularization_parameter is None:
            unit_regularization_parameter = (
                self._warm_start_unit_regularization_parameter
            )
        if unit_weights is None:
            if unit_regularization_parameter is None:
                results[KEY_UNIT_REG_PARAM] = _get_sdid_regularization_parameter(
                    df_pre_period=df_pre_period.iloc[:n_pre_outcome],
                    donor_columns=donor_columns,
                    n_treated_units=n_treated_units,
                    t_treatment_periods=t_treatment_periods,
                )
                if self.cv_for_regularization:
                    default_param = results[KEY_UNIT_REG_PARAM]
                    # Its time split must not reach the stacked covariate rows.
                    results[KEY_UNIT_REG_PARAM] = _runCVforUnitRegularization(
                        y=df_pre_period[treated_columns].iloc[:n_pre_outcome],
                        X=df_pre_period[donor_columns].iloc[:n_pre_outcome],
                        default_regularization_parameter=default_param,
                        weight_estimator=self._build_weight_estimator(
                            weight_type="Donor", print_weights=False
                        ),
                    )
                    vprint(
                        f"Unit Regularization Parameter (after CV): {results[KEY_UNIT_REG_PARAM]:.3f} (from default: {default_param:.3f})",
                        verbose=verbose,
                    )
                    # The penalty CV's solves are not the main fit's weights.
                    start_weight_record()
            else:
                results[KEY_UNIT_REG_PARAM] = unit_regularization_parameter

            # SDID's caller-side scaling: regularization_parameter = X.shape[0] * zeta**2.
            X_donors = df_pre_period[donor_columns]
            unit_estimator = self._build_weight_estimator(
                weight_type="Donor", print_weights=print_weights
            )
            results[KEY_UNIT_WEIGHTS] = unit_estimator.fit(
                y=df_pre_period[treated_columns].mean(axis=1),
                X=X_donors,
                regularization_parameter=(
                    X_donors.shape[0] * results[KEY_UNIT_REG_PARAM] ** 2
                ),
                n_outcome_rows=int(n_pre_outcome),
            )

        if time_weights is None:
            if not self.use_time_weights:
                # Skip the time-weight estimation stage entirely: use uniform
                # 1/T_pre pre-period weights with a zero intercept. The Series is
                # intercept-first, matching `MSPEWeightEstimator.fit`'s output shape,
                # so downstream consumers (the closed-form τ̂ and the two-way
                # counterfactual, which drop the intercept and index by pre-period
                # date) and GSDIDModel's ridge correction treat it identically.
                # KEY_TIME_REG_PARAM has no downstream reader, so it is not written
                # on this path.
                pre_dates = df_all_periods.index[df_all_periods.index < treatment_ds]
                n_pre = len(pre_dates)
                if n_pre == 0:
                    raise ValueError(
                        "use_time_weights=False requires at least one pre-treatment "
                        f"period, but none precede treatment_ds={treatment_ds}."
                    )
                results[KEY_TIME_WEIGHTS] = pd.Series(
                    [0.0] + [1.0 / n_pre] * n_pre,
                    index=pd.Index([INTERCEPT, *pre_dates]),
                )
            else:
                # Time penalty per Clarke, Pailañir, Athey and Imbens (2024): 1e-6
                # times the first-difference SD.
                results[KEY_TIME_REG_PARAM] = _get_sdid_regularization_parameter(
                    df_pre_period=df_pre_period.iloc[:n_pre_outcome],
                    donor_columns=donor_columns,
                    n_treated_units=1e-12,
                    t_treatment_periods=1e-12,
                )
                X_pre = df_all_periods.loc[
                    df_all_periods.index < treatment_ds, donor_columns
                ].T
                time_estimator = self._build_weight_estimator(
                    weight_type="Time", print_weights=print_weights
                )
                # Each donor's pre-period mean comes off both sides. The time
                # weights sum to one, so the objective and the intercept are
                # unchanged, and when several exact fits exist (more
                # pre-periods than donors) a constant added to a unit does not
                # change which one the solver returns.
                pre_mean = X_pre.mean(axis=1)
                results[KEY_TIME_WEIGHTS] = time_estimator.fit(
                    y=df_all_periods.loc[
                        df_all_periods.index >= treatment_ds, donor_columns
                    ].T.mean(axis=1)
                    - pre_mean,
                    X=X_pre.sub(pre_mean, axis=0),
                    regularization_parameter=(
                        X_pre.shape[0] * results[KEY_TIME_REG_PARAM] ** 2
                    ),
                )

        # On the jackknife path `unit_weights` / `time_weights` are supplied
        # as frozen Series so only τ, α, β refit (Algorithm 3); otherwise we
        # read the freshly-fit series from `results`. Cast is safe: SDID
        # weight calls always store a Series in the union-typed dict.
        unit_weights_arg: pd.Series = cast(
            pd.Series,
            results[KEY_UNIT_WEIGHTS] if unit_weights is None else unit_weights,
        )
        time_weights_arg: pd.Series = cast(
            pd.Series,
            results[KEY_TIME_WEIGHTS] if time_weights is None else time_weights,
        )
        effects = self._twfe_estimator.estimate(
            df_all_periods_long=df_all_periods_long,
            unit_weights=unit_weights_arg,
            time_weights=time_weights_arg,
            observed=results[KEY_OBSERVED],
            treatment_ds=treatment_ds,
            n_treated_units=n_treated_units,
            t_treatment_periods=t_treatment_periods,
            outcome_var=self.outcome_var,
            unit_id_var=self.unit_id_var,
            date_var=self.date_var,
            # Covariates enter SDID only via stacked unit-weight estimation, not
            # the TWFE outcome panel, so the closed form would still match here;
            # gate on them anyway to keep the fast path scoped to the plain
            # two-way block that is validated for exact equivalence.
            has_covariates=bool(self.covariates),
        )
        results[KEY_ESTIMATED_EFFECTS] = effects
        # KEY_PREDICTED is the SDID counterfactual in DiD form, built from the
        # donors alone. It reproduces τ̂ on the post-period mean, and unlike the
        # two-way fitted path (μ̂+α̂_i+β̂_t, whose regression includes the treated
        # rows) it never reads the treated unit's own outcomes -- so it is the
        # SC-analogous out-of-sample synthetic. Its pre-period residual is that
        # gap centred on the λ-weighted mean; ω's objective centres on the uniform
        # mean (its fitted intercept), which is the minimizer of the uniform RMSPE
        # the studentizer measures -- so this denominator is never the smaller.
        #
        # It is load-bearing for inference, not only `predict()` / `residuals()`:
        # the studentized placebo CI divides each replicate's τ̂ by its pre-period
        # RMSPE off this frame and rescales the SE by the treated unit's, per
        # `PlaceboInference._clt_bounds` and `SDIDModel.clt_studentizes`. Bootstrap
        # and jackknife read no counterfactual, so that is the placebo route only
        # -- the default at n_treated == 1.
        results[KEY_PREDICTED] = self._counterfactual_builder.build_sdid(
            observed=results[KEY_OBSERVED],
            donor_wide=df_all_periods_raw_scale[donor_columns],
            treated_pre_profile=(
                df_all_periods_raw_scale.loc[
                    df_all_periods_raw_scale.index < treatment_ds, treated_columns
                ]
                .mean(axis=1)
                .to_numpy(dtype=float)
            ),
            unit_weights=unit_weights_arg,
            time_weights=time_weights_arg,
            treatment_ds=treatment_ds,
        )

        if bases is not None:
            bases[self.use_time_weights] = results.copy()
        return results

    def _run_backdating(
        self,
        df_treated: pd.DataFrame,
        df_donor: pd.DataFrame,
        backdating_test_split: float = 0.3,
    ) -> dict[str, Any]:
        """
        Performs backdating analysis by adjusting the input datasets to simulate a pseudo-treatment date and then running the synthetic difference-in-differences model on the adjusted datasets.

        Parameters:
            df_treated (pd.DataFrame): A pandas DataFrame containing data for the treated unit.
            df_donor (pd.DataFrame): A pandas DataFrame containing data for the donor units.
            backdating_test_split (float, optional): The proportion of pre-treatment data to use for backdating. Defaults to 0.3.

        Returns:
            dict: A dictionary containing the results of the backdating analysis, including the pseudo-treatment date and the estimated treatment effects.

        Notes:
            This function performs the following steps:
            1. Removes treated days from the input datasets.
            2. Determines a pseudo-treatment date based on the specified backdating test split.
            3. Prepares the adjusted datasets for synthetic difference-in-differences modeling.
            4. Runs the synthetic difference-in-differences model on the adjusted datasets using the specified method.
        """

        final_results: dict[str, Any] = {}

        try:
            results: dict[str, Any] = {}
            backdating_df_treated = df_treated.loc[
                df_treated[self.date_var] < self.treatment_ds,
            ]
            backdating_df_donor = df_donor.loc[
                df_donor[self.date_var] < self.treatment_ds,
            ]

            unique_dates = (
                backdating_df_treated[self.date_var]
                .drop_duplicates()
                .sort_values()
                .reset_index(drop=True)
            )
            results[KEY_PSEUDO_TREATMENT_DS] = unique_dates[
                unique_dates.index > (1 - backdating_test_split) * unique_dates.shape[0]
            ].min()

            if sum(unique_dates >= results[KEY_PSEUDO_TREATMENT_DS]) < 2:
                raise ValueError(
                    f"Insufficient data for backdating analysis. There are only {len(unique_dates)} unique dates in the pre-period."
                )

            (
                df_all_periods,
                df_pre_period,
                normalization_parameters,
                df_all_periods_long,
            ) = prep_data_for_modeling(
                df_treated=backdating_df_treated,
                df_donor=backdating_df_donor,
                outcome_var=self.outcome_var,
                covariates=self.covariates,
                date_var=self.date_var,
                treatment_ds=results[KEY_PSEUDO_TREATMENT_DS],
                unit_id_var=self.unit_id_var,
                normalize_data=False,
                scale_factors=self._scale_factors,
            )
            treated_columns = df_all_periods.columns[
                df_all_periods.columns.str.startswith(TREATED_COL)
            ].tolist()
            donor_columns = df_all_periods.columns[
                df_all_periods.columns.str.startswith("x")
            ].tolist()

            results.update(
                self._runSDID(
                    df_all_periods=df_all_periods,
                    df_pre_period=df_pre_period,
                    df_all_periods_long=df_all_periods_long,
                    treated_columns=treated_columns,
                    donor_columns=donor_columns,
                    normalization_parameters=normalization_parameters.iloc[:, 0],
                    treatment_ds=results[KEY_PSEUDO_TREATMENT_DS],
                    print_weights=False,
                    verbose=False,
                )
            )

            # Backdating CIs use the model's shape default engine
            # (`default_inference_specs`): deliberately the shape default, NOT
            # any user-passed `inference=`: backdating is an engine-stable
            # diagnostic, so it stays on the default regardless of the headline
            # selection. The inference engines read post-fit state off `self`, so
            # install the backdating fit as the temporary state and run the same
            # `compute_bounds` path; keep only the headline CI frame.
            with (
                self._as_fit_state(
                    main_results=results,
                    df_all_periods=df_all_periods,
                    df_pre_period=df_pre_period,
                    df_all_periods_long=df_all_periods_long,
                    normalization_parameters=normalization_parameters,
                    treatment_ds=results[KEY_PSEUDO_TREATMENT_DS],
                ),
                self._with_ci_tails("two"),
            ):
                backdating_CIs, _, _, _ = self._compute_inference(
                    self.default_inference_specs(self.n_treated_units, self.n_donors)
                )
            results[KEY_ESTIMATED_EFFECTS] = pd.concat(
                [results[KEY_ESTIMATED_EFFECTS], backdating_CIs],
                axis=1,
            )

            final_results.update(results)

        except Exception as e:
            warn_caller(
                f"Backdating failed ({type(e).__name__}: {e}); the fit has no "
                "backdating results."
            )
            vprint(f"\nError running backdating: {e}", verbose=self.verbose)

        return final_results
