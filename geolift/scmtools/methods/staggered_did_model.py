# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.


import re
import warnings
from collections.abc import Iterator, Mapping
from typing import Any, ClassVar, Self  # noqa: F401

import numpy as np
import pandas as pd
import scipy.stats
from numpy.random.bit_generator import SeedSequence

from ..configs import (
    _MODEL_DEFAULT,
    _PLOT_DEFAULT,
    ModelConfig,
    PlotConfig,
    PlotStyle,
    resolve_plot_config,
    StaggeredStudyConfig,
)
from ..exceptions import _boundary, SCMToolsWarning
from ..inference._staggered import MAX_ATTEMPT_MULTIPLIER
from ..utils import plot_text
from ..utils.constants import (
    AVERAGE_EFFECT,
    ci_col,
    CITails,
    COL_ESTIMATE,
    COL_LOWER,
    COL_NOBS,
    COL_P_VALUE,
    COL_POINT_EST,
    COL_RELATIVE_DATE,
    COL_RELATIVE_EFFECT,
    COL_SE,
    COL_SE_RAW,
    COL_UPPER,
    COL_VARIABLE,
    KEY_BOOTSTRAP_SEED,
    KEY_ESTIMATED_EFFECTS,
    RELATIVE_EFFECT,
    TREATED_COL,
    validate_bool,
    validate_int,
)
from ..utils.main import arrow_to_numpy, print_df, resample_data_frame, vprint
from ..utils.parallel import single_threaded_blas
from ..utils.stats import ci_critical_value, relative_effect_denom
from ._model_base import plot_module
from .base import _wording, SCMToolsModel


def _bootstrap_resamples(
    df: pd.DataFrame, unit_id_var: str, treatment_ds_var: str, n: int, seed: int
) -> Iterator[pd.DataFrame]:
    """`n` unit-level resamples that keep both treated and untreated units, as
    the main fit requires. Others are discarded and redrawn, as in the SDID
    bootstrap of Arkhangelsky et al. (2021, Algorithm 2). Attempt `i` uses the
    `i`-th child of `SeedSequence(seed)`, so different seeds give independent
    draws."""
    parent = SeedSequence(seed)
    found = 0
    # On a copy, so the str IDs stay out of the caller's frame.
    df = df.assign(**{unit_id_var: df[unit_id_var].astype(str)})
    for _ in range(n * MAX_ATTEMPT_MULTIPLIER):
        child_seed = int(parent.spawn(1)[0].generate_state(1)[0])
        sample = resample_data_frame(df, unit_id_var=unit_id_var, seed=child_seed)
        untreated = pd.isna(sample[treatment_ds_var])
        if untreated.any() and not untreated.all():
            yield sample
            found += 1
            if found == n:
                return
    raise ValueError(
        f"only {found} of {n * MAX_ATTEMPT_MULTIPLIER} bootstrap resamples drew both "
        f"treated and untreated units; {n} are needed."
    )


def _pre_post_bounds(
    point: float,
    se: float,
    t_crit: float,
    ci_tails: CITails,
) -> tuple[float | None, float | None]:
    """`(lower, upper)` Wald limits for the pre/post headline effect.

    `(None, None)` on a falsy SE, such as the zero SE of degenerate bootstrap
    resamples, which the caller renders as NA rather than a bound.
    """
    if not se:
        return None, None
    margin = t_crit * se
    if ci_tails == "lower":
        return point - margin, float("inf")
    if ci_tails == "upper":
        return float("-inf"), point + margin
    return point - margin, point + margin


def _pre_post_p_value(t_stat: float, ci_tails: CITails) -> float:
    """p-value for the pre/post headline effect, matched to its own interval.

    Uses the normal, as the interval does, so the CI excludes zero exactly when
    `p < alpha`. The normal fits here because the only SE that reaches a fit is
    the bootstrap SD, which no residual degrees of freedom describe.
    """
    if ci_tails == "two":
        return float(2.0 * scipy.stats.norm.sf(abs(t_stat)))
    # `"lower"` tests H1: effect > 0, so its evidence is the UPPER tail;
    # `"upper"` mirrors it on the lower tail. Each tail is taken from the
    # routine that computes it directly: `sf` and `cdf`, never `1 - the other`.
    # A strongly significant `"upper"` result sits far out in the left tail,
    # where `sf` rounds to exactly 1.0 and `1 - sf` would collapse to 0.0
    # instead of the true value (6e-16 at z = -8).
    if ci_tails == "lower":
        return float(scipy.stats.norm.sf(t_stat))
    return float(scipy.stats.norm.cdf(t_stat))


# Private names for the columns the fit adds to the panel, so they cannot
# collide with the study's own columns.
_RELATIVE_DATE_COL = "_scmtools_relative_date"
_COHORT_X_TIME_COL = "_scmtools_cohort_x_time"


@_boundary
class StaggeredDIDModel(SCMToolsModel):
    """Experimental staggered difference-in-differences with the Sun-Abraham (2021)
    estimator.

    Still under development and not validated for production inference. As an
    experimental name it is outside the package deprecation policy and can
    change or be removed in any release.

    Args:
        confidence_level: Level of every interval and test. Defaults to 0.95.
        ci_tails: "two", or the finite bound of a one-sided interval ("lower"
            tests a positive effect). Defaults to "two".
        do_event_study: Also estimate effects by period relative to adoption,
            which `plot()` draws.
        do_bootstrap: Must be True: the analytical standard errors are
            discarded, so the bootstrap supplies the only one.
        bootstrap_iterations: Unit-level bootstrap resamples behind the standard
            errors.
        seed: Seed of the unit bootstrap, used by both the pre/post and the
            event-study pass and recorded as `main_results[KEY_BOOTSTRAP_SEED]`.
            Defaults to 0.
        decimals: Rounding of printed tables. Defaults to 4.
        verbose: Print progress and results. Defaults to True.
        config: Shared base arguments. An explicit argument wins over `config`,
            which wins over the default.

    Raises:
        TypeError: `do_event_study` or `do_bootstrap` is not a bool, or
            `bootstrap_iterations` or `seed` is not an int.
        ValueError: `do_bootstrap` is False, `bootstrap_iterations` is below 2,
            or `seed` is negative.
    """

    do_bootstrap: bool
    bootstrap_iterations: int
    seed: int
    do_event_study: bool
    event_study_results: dict[str, pd.DataFrame]
    n_treated_units: int
    n_donors: int
    main_results: dict[str, Any]

    _estimator_label: ClassVar[str] = "Staggered DID"

    def __init__(
        self,
        *,
        confidence_level: float = _MODEL_DEFAULT["confidence_level"],
        ci_tails: CITails = _MODEL_DEFAULT["ci_tails"],
        do_event_study: bool = True,
        do_bootstrap: bool = True,
        bootstrap_iterations: int = 30,
        seed: int = 0,
        decimals: int = _MODEL_DEFAULT["decimals"],
        verbose: bool = _MODEL_DEFAULT["verbose"],
        config: ModelConfig | None = None,
    ) -> None:
        super().__init__(
            confidence_level=confidence_level,
            ci_tails=ci_tails,
            decimals=decimals,
            verbose=verbose,
            config=config,
        )

        self._treatment_ds_var: str | None = None

        if not validate_bool("do_bootstrap", do_bootstrap):
            raise ValueError(
                "StaggeredDIDModel requires do_bootstrap=True: its uncertainty "
                "is bootstrap-based, and the analytical regression standard "
                "errors are deliberately discarded as not credible for the "
                "interaction-weighted estimator. Set do_bootstrap=True (the "
                "default) and tune bootstrap_iterations instead."
            )
        self.do_bootstrap = True
        self.bootstrap_iterations = validate_int(
            "bootstrap_iterations", bootstrap_iterations, minimum=2
        )
        self.seed = validate_int("seed", seed, minimum=0)

        self.do_event_study = validate_bool("do_event_study", do_event_study)
        self.event_study_results: dict[str, pd.DataFrame] = {}

    def fit(self, *, study: StaggeredStudyConfig) -> Self:
        """Fits the model to a staggered study.

        Args:
            study: The staggered study, read for the panel and adoption dates.

        Returns:
            This model, fitted.
        """
        with single_threaded_blas():
            return self._fit_from_study(study)

    def _fit_from_study(self, study: StaggeredStudyConfig) -> Self:
        """Adapt a `StaggeredStudyConfig` onto the legacy `_fit_from_frames` pipeline.

        Uses `StaggeredStudyConfig.to_legacy()` for the single panel `df`
        (a defensive copy; the staggered pipeline mutates in place) and reads
        the remaining arguments off the config. Staggered studies carry per-unit
        treatment dates in `treatment_ds_var`, so there is no fixed
        `treatment_ds` and no treated/donor split. The panel is fitted as given,
        so `zero_fill=True` has no effect here and warns.
        """
        if study.zero_fill:
            warnings.warn(
                "StaggeredDIDModel fits the panel as given and ignores "
                "zero_fill=True; absent unit-dates stay absent.",
                SCMToolsWarning,
                stacklevel=3,
            )
        return self._fit_from_frames(
            df=study.to_legacy(),
            outcome_var=study.outcome_var,
            date_var=study.date_var,
            unit_id_var=study.unit_id_var,
            treatment_ds_var=study.treatment_ds_var,
            covariates=list(study.covariates),
        )

    def _fit_from_frames(
        self,
        df: pd.DataFrame,
        outcome_var: str,
        date_var: str,
        unit_id_var: str,
        treatment_ds_var: str,
        covariates: list[str] | None = None,
    ) -> Self:
        """
        Run the full Staggered DiD flow.

        Parameters:
            df (pd.DataFrame): Long panel of treated and never-treated units.
            outcome_var (str): The name of the outcome variable.
            covariates (list): The names of the covariate variables.
            date_var (str): The name of the date variable.
            unit_id_var (str): The name of the unit identifier column.
            treatment_ds_var (str): Per-unit adoption date column, NA for
                never-treated units.

        Returns:
            StaggeredDIDModel: This model, fitted.
        """

        # confirm inputs are valid
        covariates = covariates or []
        if len(df) == 0:
            raise ValueError("Input dataframe is empty.")

        missing_cols = [
            col for col in [outcome_var, date_var, unit_id_var] if col not in df.columns
        ]
        if len(missing_cols) > 0:
            raise ValueError(
                f"Input dataframe is missing the following columns: {missing_cols}."
            )
        if df[date_var].nunique() < 2:
            raise ValueError(
                f"Input dataframe has less than 2 unique time periods for {date_var}."
            )

        n_treated_units = df[~pd.isna(df[treatment_ds_var])][unit_id_var].nunique()
        n_donors = df[pd.isna(df[treatment_ds_var])][unit_id_var].nunique()

        if (n_treated_units == 0) | (n_donors == 0):
            raise ValueError(
                f"Please check your input data to ensure there are both treated and untreated units (N_t={n_treated_units:,}, N_c={n_donors:,})."
            )

        df = arrow_to_numpy(df.sort_values(by=[unit_id_var, date_var]))

        vprint(
            "Staggered DiD: Getting main results using Sun-Abraham's (2021) Interaction-Weighted Estimator",
            verbose=self.verbose,
        )

        main_results: dict[str, Any] = self._runStaggeredDID(
            df=df,
            outcome_var=outcome_var,
            unit_id_var=unit_id_var,
            date_var=date_var,
            treatment_ds_var=treatment_ds_var,
            covariates=covariates,
            do_bootstrap=self.do_bootstrap,
            bootstrap_iterations=self.bootstrap_iterations,
            seed=self.seed,
            estimator_type="pre_post",
        )
        main_results[KEY_BOOTSTRAP_SEED] = self.seed

        print_df(
            df=main_results[KEY_ESTIMATED_EFFECTS],
            text="Estimated Effects",
            decimals=self.decimals,
            verbose=self.verbose,
        )

        ### print sample sizes
        vprint(
            f"\n{'*' * 4} Sample sizes {'*' * 4}\n"
            f"Number of treated units: {n_treated_units:,}\n"
            f"Number of control units: {n_donors:,}\n"
            f"Number of time periods: {df[date_var].nunique():,}\n"
            f"Total number of observations: {df.shape[0]:,}",
            verbose=self.verbose,
        )
        vprint(
            f"Number of Bootstrap Iterations: {self.bootstrap_iterations:,}",
            verbose=self.verbose and self.do_bootstrap,
        )
        vprint("\n", verbose=self.verbose)

        ## Run Event Study if more than 2 time periods
        event_study_results: dict[str, pd.DataFrame] = {}
        if self.do_event_study:
            if df[date_var].nunique() < 2:
                raise ValueError(
                    f"Must have at least 3 time periods to run Event Study. Input data only has {df[date_var].nunique()} unique {date_var}"
                )
            vprint("Staggered DiD: Running Event Study", verbose=self.verbose)
            event_study_results = self._runStaggeredDID(
                df=df,
                outcome_var=outcome_var,
                unit_id_var=unit_id_var,
                date_var=date_var,
                treatment_ds_var=treatment_ds_var,
                covariates=covariates,
                do_bootstrap=self.do_bootstrap,
                bootstrap_iterations=self.bootstrap_iterations,
                seed=self.seed,
                estimator_type="event_study",
            )

        vprint("\n", verbose=self.verbose)

        # Assigned only once both passes succeed, so a failed refit keeps the
        # previous fit whole.
        self._store_parameters(
            outcome_var,
            covariates,
            date_var,
            unit_id_var,
            treatment_ds_var=treatment_ds_var,
        )
        self.n_treated_units = n_treated_units
        self.n_donors = n_donors
        self.main_results = main_results
        self.event_study_results = event_study_results
        return self

    def _runStaggeredDID(
        self,
        df: pd.DataFrame,
        outcome_var: str,
        unit_id_var: str,
        date_var: str,
        treatment_ds_var: str,
        covariates: list[str] | None = None,
        do_bootstrap: bool = False,
        bootstrap_iterations: int = 30,
        reference_period: int = -1,
        seed: int = 0,
        estimator_type: str = "pre_post",
    ) -> dict[str, pd.DataFrame]:
        """
        Runs the Sun-Abraham (2021) regression, with bootstrap SEs when
        `do_bootstrap` is True.

        `estimator_type="pre_post"` estimates one post-adoption effect;
        `"event_study"` estimates one effect per period relative to adoption.

        Returns:
            dict: `KEY_ESTIMATED_EFFECTS` mapped to the effects frame.
        """

        valid_estimator_types = ["pre_post", "event_study"]
        if estimator_type not in valid_estimator_types:
            raise ValueError(
                f"Estimator type {estimator_type} not valid. Must be in {','.join(valid_estimator_types)}"
            )

        results: dict[str, pd.DataFrame] = {}
        vars_to_drop: list[str] = [_RELATIVE_DATE_COL]

        # Event time is the position on the panel's date axis, as in
        # `StaggeredSDIDModel`, so it counts panel periods at any frequency.
        dates = pd.Index(df[date_var].unique()).sort_values()
        adoption = df[treatment_ds_var]
        if pd.api.types.is_datetime64_any_dtype(df[date_var]):
            adoption = pd.to_datetime(adoption)
        adopted = adoption.notna().to_numpy()
        relative = np.full(len(df), np.nan)
        relative[adopted] = dates.get_indexer(
            df.loc[adopted, date_var]
        ) - dates.searchsorted(adoption[adopted])
        df[_RELATIVE_DATE_COL] = relative

        def _assignPrePostRelativeDate(x: float) -> int | None:
            if pd.isna(x):
                return None
            return -1 if x < 0 else 1

        if estimator_type == "pre_post":
            df[_RELATIVE_DATE_COL] = df[_RELATIVE_DATE_COL].apply(
                _assignPrePostRelativeDate
            )
        df[_RELATIVE_DATE_COL] = df[_RELATIVE_DATE_COL].astype("Int64")

        dcoefs = self._run_regression(
            df=df,
            outcome_var=outcome_var,
            date_var=date_var,
            unit_id_var=unit_id_var,
            treatment_ds_var=treatment_ds_var,
            relative_date_var=_RELATIVE_DATE_COL,
            covariates=covariates,
            reference_period=reference_period,
            verbose=self.verbose,
        )

        if do_bootstrap:
            # Serial: a process-pool version of this loop ran slower.
            l_estimates: list[pd.DataFrame] = []
            for sample in _bootstrap_resamples(
                df, unit_id_var, treatment_ds_var, bootstrap_iterations, seed
            ):
                l_estimates.append(
                    self._run_regression(
                        df=sample,  ## re-sampled at the unit_id_var level
                        outcome_var=outcome_var,
                        date_var=date_var,
                        unit_id_var=unit_id_var,
                        treatment_ds_var=treatment_ds_var,
                        relative_date_var=_RELATIVE_DATE_COL,
                        covariates=covariates,
                        reference_period=reference_period,
                        verbose=False,
                    )
                )
            ### calculate SEs
            dboot = (
                pd.concat(list(l_estimates), ignore_index=True)
                .groupby(COL_RELATIVE_DATE, as_index=False)
                .agg(
                    se=(COL_POINT_EST, "std"), relative_se=(COL_RELATIVE_EFFECT, "std")
                )
                .reset_index(drop=True)
            )
            dcoefs = pd.merge(
                dcoefs.drop(columns=COL_SE_RAW, errors="ignore"),
                dboot,
                on=[COL_RELATIVE_DATE],
                how="left",
            )

        df = df.drop(columns=vars_to_drop, errors="ignore")  # reset dataframe

        # Two cutoffs: the event-study bands are a pre-trend diagnostic read for
        # gaps on either side of 0, which a one-sided band cannot show, so they
        # keep the two-sided cutoff regardless of `ci_tails`.
        t_crit_two_sided = scipy.stats.norm.ppf(1 - (1 - self.confidence_level) / 2)
        t_crit = ci_critical_value(self.confidence_level, self.ci_tails)

        if estimator_type == "pre_post":
            dcoefs = dcoefs[dcoefs[COL_RELATIVE_DATE] != reference_period].reset_index(
                drop=True
            )

            lower_bound, upper_bound = _pre_post_bounds(
                dcoefs[COL_POINT_EST].iloc[0],
                dcoefs[COL_SE_RAW].iloc[0],
                t_crit,
                self.ci_tails,
            )
            estimated_effects = pd.DataFrame(
                {
                    COL_ESTIMATE: [dcoefs[COL_POINT_EST].iloc[0]],
                    ci_col(self.confidence_level, "Lower", self.ci_tails): [
                        lower_bound
                    ],
                    ci_col(self.confidence_level, "Upper", self.ci_tails): [
                        upper_bound
                    ],
                    COL_SE: [dcoefs[COL_SE_RAW].iloc[0]],
                },
                index=pd.Index([AVERAGE_EFFECT]),
            )
            estimated_effects.loc[RELATIVE_EFFECT] = estimated_effects.loc[
                AVERAGE_EFFECT
            ] / relative_effect_denom(
                dcoefs[TREATED_COL].iloc[0] - dcoefs[COL_POINT_EST].iloc[0]
            )
            estimated_effects[COL_P_VALUE] = _pre_post_p_value(
                dcoefs[COL_POINT_EST].iloc[0] / dcoefs[COL_SE_RAW].iloc[0],
                self.ci_tails,
            )
            estimated_effects = estimated_effects.fillna(pd.NA)
            results[KEY_ESTIMATED_EFFECTS] = estimated_effects
        elif estimator_type == "event_study":
            # Two-sided regardless of `ci_tails` -- see the cutoff note above.
            dcoefs[COL_LOWER] = (
                dcoefs[COL_POINT_EST] - t_crit_two_sided * dcoefs[COL_SE_RAW]
            )
            dcoefs[COL_UPPER] = (
                dcoefs[COL_POINT_EST] + t_crit_two_sided * dcoefs[COL_SE_RAW]
            )
            results[KEY_ESTIMATED_EFFECTS] = dcoefs

        return results

    def _run_regression(
        self,
        df: pd.DataFrame,
        outcome_var: str,
        unit_id_var: str,
        date_var: str,
        treatment_ds_var: str,
        relative_date_var: str,
        covariates: list[str] | None = None,
        reference_period: int = -1,
        verbose: bool = True,
    ) -> pd.DataFrame:
        """
        This implements the fully-saturated TWFE Estimator from Sun-Abraham (2021).
        """

        ## Build time dummies manually to zero out reference date
        vars_to_drop: list[str] = [_COHORT_X_TIME_COL]
        df[_COHORT_X_TIME_COL] = (
            "cohort"
            + df[treatment_ds_var].astype(str)
            + "_time_"
            + df[relative_date_var].astype(str)
        )
        dummary_prefix = "dummy"
        date_dummies = pd.get_dummies(
            df[
                (~pd.isna(df[treatment_ds_var]))
                & (df[relative_date_var] != reference_period)
            ][_COHORT_X_TIME_COL],
            prefix=dummary_prefix,
            drop_first=False,
        )
        date_dummies = date_dummies.fillna(False)

        ### remove special characters in date vars for later regression. Store mapping as dict
        d_date_labels = {
            re.sub(" |-|:", "_", v): re.sub(f"{dummary_prefix}_", "", v)
            for v in date_dummies.columns
        }
        date_dummies.columns = [re.sub(" |-|:", "_", v) for v in date_dummies.columns]
        date_dummy_vars = list(date_dummies.columns)

        df[date_dummy_vars] = date_dummies[date_dummy_vars].astype(float).astype(int)
        df[date_dummy_vars] = df[date_dummy_vars].fillna(0)

        vars_to_drop = (
            vars_to_drop + date_dummy_vars
        )  # drop dummies from final data frame

        formula_twfe = f"{outcome_var} ~ EntityEffects + TimeEffects + " + (
            "+".join(date_dummy_vars)
        )
        if covariates:
            # Backticks keep names such as "x-1" from parsing as expressions.
            formula_twfe += " + " + "+".join(f"`{c}`" for c in covariates)

        # linearmodels is loaded on first fit rather than on import.
        from linearmodels.panel import PanelOLS

        with warnings.catch_warnings(
            record=not verbose
        ):  # record = True removes the print outs
            warnings.filterwarnings(
                "ignore", message=".*fully absorbed.*", category=UserWarning
            )  ## this suppresses the "fully absorbed" text during bootstrap runs
            model = PanelOLS.from_formula(
                formula_twfe,
                df.set_index([unit_id_var, date_var]),
                drop_absorbed=True,
                check_rank=True,
            ).fit()

        # Extract coefficients into DataFrame
        dcoefs = pd.DataFrame(
            {
                COL_POINT_EST: model.params,
                COL_SE_RAW: model.std_errors,
            }
        )
        # Only the cohort-time dummies carry effects; covariate terms do not.
        dcoefs = dcoefs.loc[dcoefs.index.isin(date_dummy_vars)].copy()
        dcoefs.insert(0, COL_VARIABLE, dcoefs.index)
        dcoefs[COL_VARIABLE] = dcoefs[COL_VARIABLE].apply(
            lambda x: d_date_labels.get(x, x)
        )

        dcoefs[COL_RELATIVE_DATE] = dcoefs[COL_VARIABLE].apply(
            lambda x: x.rsplit("_time_", 1)[-1]
        )
        dcoefs[COL_RELATIVE_DATE] = dcoefs[COL_RELATIVE_DATE].apply(
            lambda x: int(float(x))
        )
        dcoefs[treatment_ds_var] = dcoefs[COL_VARIABLE].apply(
            lambda x: x.rsplit("_time_", 1)[0]
        )
        dcoefs[treatment_ds_var] = dcoefs[treatment_ds_var].apply(
            lambda x: re.sub("cohort", "", x)
        )
        dcoefs[treatment_ds_var] = dcoefs[treatment_ds_var].astype(
            df[treatment_ds_var].dtype
        )
        ## Weighted average of coefficients based on exposure-cohort size
        dsample = (
            df[~pd.isna(df[treatment_ds_var])]
            .groupby([treatment_ds_var, relative_date_var], as_index=False)
            .agg(
                nobs=(unit_id_var, "count"),
                y=(outcome_var, "mean"),
            )
            .rename(columns={relative_date_var: COL_RELATIVE_DATE})
            .reset_index(drop=True)
        )
        dcoefs = pd.merge(
            dcoefs,
            dsample,
            on=[COL_RELATIVE_DATE, treatment_ds_var],
            how="left",
        )
        dcoefs = dcoefs.groupby([COL_RELATIVE_DATE], as_index=False).agg(
            point_est=(
                COL_POINT_EST,
                lambda x: np.average(x, weights=dcoefs.loc[x.index, COL_NOBS]),
            ),
            y=(
                TREATED_COL,
                lambda x: np.average(x, weights=dcoefs.loc[x.index, COL_NOBS]),
            ),
            nobs=(COL_NOBS, "sum"),
        )
        ## add back in refererence period estimate
        dcoefs = pd.concat(
            [
                dcoefs,
                pd.DataFrame(
                    {
                        COL_POINT_EST: 0,
                        COL_SE_RAW: 0,
                        COL_RELATIVE_DATE: reference_period,
                        COL_NOBS: (df[relative_date_var] == reference_period).sum(),
                    },
                    index=pd.Index([0]),
                ),
            ],
            ignore_index=True,
        )
        dcoefs[COL_SE_RAW] = None  ## Analytical CIs aren't credible

        ## calculate relative effects
        dcoefs[COL_RELATIVE_EFFECT] = dcoefs[COL_POINT_EST] / relative_effect_denom(
            dcoefs[TREATED_COL] - dcoefs[COL_POINT_EST]
        )

        ### only include estimates where we have sufficient number of observations
        mean_control_obs = dcoefs[dcoefs[COL_RELATIVE_DATE] < 0][COL_NOBS].mean()
        mean_test_obs = dcoefs[dcoefs[COL_RELATIVE_DATE] >= 0][COL_NOBS].mean()
        dcoefs = dcoefs[
            (
                (dcoefs[COL_RELATIVE_DATE] < 0)
                & (dcoefs[COL_NOBS] >= 0.33 * mean_control_obs)
            )
            | (
                (dcoefs[COL_RELATIVE_DATE] >= 0)
                & (dcoefs[COL_NOBS] >= 0.33 * mean_test_obs)
            )
        ]

        df = df.drop(columns=vars_to_drop, errors="ignore")

        return dcoefs.sort_values(COL_RELATIVE_DATE).reset_index(drop=True)

    def plot(
        self,
        date_cadence: str = _PLOT_DEFAULT["date_cadence"],
        outcome_label: str | None = _PLOT_DEFAULT["outcome_label"],
        date_label: str | None = _PLOT_DEFAULT["date_label"],
        treatment_date_label: str | None = _PLOT_DEFAULT["treatment_date_label"],
        treated_label: str | None = _PLOT_DEFAULT["treated_label"],
        show_figures: bool = _PLOT_DEFAULT["show_figures"],
        save_figures: bool = _PLOT_DEFAULT["save_figures"],
        file_path: str | None = _PLOT_DEFAULT["file_path"],
        width: int = _PLOT_DEFAULT["width"],
        height: int = _PLOT_DEFAULT["height"],
        date_tick: str | None = _PLOT_DEFAULT["date_tick"],
        date_tickformat: str | None = _PLOT_DEFAULT["date_tickformat"],
        universal_font_size: int = _PLOT_DEFAULT["universal_font_size"],
        decimals: int = _PLOT_DEFAULT["decimals"],
        config: PlotConfig | None = None,
        style: PlotStyle = _PLOT_DEFAULT["style"],
        labels: Mapping[str, str] | None = _PLOT_DEFAULT["labels"],
    ) -> None:
        """Plots the event-study effects by period relative to adoption.

        Args:
            date_cadence: "Year", "Month", "Week" or "Day"; validated only, as
                the axis is relative time. Defaults to "Day".
            outcome_label: Outcome axis label, shown as given; defaults to
                `outcome_var` with underscores as spaces, each word capitalized.
            date_label: Time axis label, shown as given. Defaults to "Time
                Relative to Treatment".
            treatment_date_label: Adoption marker label, shown as given; classic
                defaults to "Adoption", GeoLift draws none.
            treated_label: Not drawn; names the saved file. None uses the
                treated units' default name.
            show_figures: Display the figure. Defaults to True.
            save_figures: Save the figure as a PNG file. Defaults to False.
            file_path: Directory for the saved figure; defaults to a dated
                `scm_output_` folder in the working directory.
            width: Figure width in pixels. Defaults to 1000.
            height: Figure height in pixels. Defaults to 600.
            date_tick: Ignored; the axis is relative time.
            date_tickformat: Ignored; the axis is relative time.
            universal_font_size: Font size of all text. Defaults to 13.
            decimals: Precision of the coefficient and CI hover text. Defaults
                to 2, independent of the model's `decimals`.
            config: Shared plot arguments. An explicit argument wins over
                `config`, which wins over the default.
            style: "classic" (the default) or "geolift", the GeoLift look.
            labels: Wording overrides for this call, keyed like
                `utils.plot_text.LABELS`; unknown keys raise.
        """
        # Resolve the shared plot args (explicit kwarg > `config` > default).
        _pc = resolve_plot_config(
            config,
            date_cadence=date_cadence,
            outcome_label=outcome_label,
            date_label=date_label,
            treatment_date_label=treatment_date_label,
            treated_label=treated_label,
            show_figures=show_figures,
            save_figures=save_figures,
            file_path=file_path,
            width=width,
            height=height,
            date_tick=date_tick,
            date_tickformat=date_tickformat,
            universal_font_size=universal_font_size,
            decimals=decimals,
            style=style,
            labels=labels,
        )
        date_cadence = _pc["date_cadence"]
        outcome_label = _pc["outcome_label"]
        date_label = _pc["date_label"]
        treatment_date_label = _pc["treatment_date_label"]
        treated_label = _pc["treated_label"]
        show_figures = _pc["show_figures"]
        save_figures = _pc["save_figures"]
        file_path = _pc["file_path"]
        width = _pc["width"]
        height = _pc["height"]
        date_tick = _pc["date_tick"]
        date_tickformat = _pc["date_tickformat"]
        universal_font_size = _pc["universal_font_size"]
        decimals = _pc["decimals"]
        style = _pc["style"]
        labels = _pc["labels"]

        w = plot_text.words(labels)
        if treatment_date_label is None and style == "classic":
            treatment_date_label = w["adoption"]
        p = self._resolve_plot_args(
            date_cadence=date_cadence,
            outcome_label=outcome_label,
            date_label=w["time_relative"] if date_label is None else date_label,
            treatment_date_label=treatment_date_label,
            treated_label=treated_label,
            date_tick=date_tick,
            date_tickformat=date_tickformat,
            labels=labels,
        )

        vprint("EVENT STUDY RESULTS...", verbose=self.verbose)
        plot_module(style).plot_event_study_results(
            effects=self.event_study_results[KEY_ESTIMATED_EFFECTS],
            treatment_ds=0,
            confidence_level=self.confidence_level,
            outcome_label=p["outcome_label"],
            date_label=p["date_label"],
            date_var=COL_RELATIVE_DATE,
            treatment_date_label=p["treatment_date_label"],
            treated_label=p["treated_label"],
            show_figure=show_figures,
            save_figure=save_figures,
            file_path=file_path,
            width=width,
            height=height,
            date_tick=None,
            tickformat=None,
            universal_font_size=universal_font_size,
            decimals=decimals,
            **_wording(p),
        )
