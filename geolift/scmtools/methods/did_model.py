# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.


import warnings
from collections.abc import Mapping
from typing import Any, ClassVar, Self

import pandas as pd

from ..configs import (
    _MODEL_DEFAULT,
    _PLOT_DEFAULT,
    ModelConfig,
    PlotConfig,
    PlotStyle,
    resolve_plot_config,
)
from ..exceptions import _boundary, SCMToolsWarning
from ..utils.constants import (
    AVERAGE_EFFECT,
    ci_col,
    CITails,
    COL_ESTIMATE,
    COL_LOWER,
    COL_NO_DONORS,
    COL_NO_TREATED,
    COL_P_VALUE,
    COL_POINT_EST,
    COL_POST_TREAT,
    COL_POST_TREATMENT,
    COL_SE,
    COL_SE_RAW,
    COL_TREATED,
    COL_TREATED_UNITS,
    COL_UPPER,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PSEUDO_TREATMENT_DS,
    RELATIVE_EFFECT,
    validate_bool,
)
from ..utils.main import arrow_to_numpy, print_df, vprint, warn_caller
from ..utils.stats import relative_effect_denom
from ._model_base import plot_module
from .base import _CollateSpec, _StudyFitMixin, _wording, SCMToolsModel


@_boundary
class DIDModel(_StudyFitMixin, SCMToolsModel):
    """Two-way fixed-effects difference-in-differences (DiD) estimator.

    Args:
        clustered_std_errors: Cluster the main regression's standard errors by
            unit. The event study clusters regardless.
        do_backdating: Refit at a pseudo treatment date inside the pre-period
            as a falsification check. Defaults to True.
        backdating_test_split: Final fraction of pre-period dates used as the
            backdating post-period. Defaults to 0.3.
        confidence_level: Level of every interval and test. Defaults to 0.95.
        ci_tails: "two", or the finite bound of a one-sided interval ("lower"
            tests a positive effect). Defaults to "two".
        decimals: Rounding of printed tables. Defaults to 4.
        verbose: Print progress and results. Defaults to True.
        config: Shared base arguments. An explicit argument wins over `config`,
            which wins over the default.

    References:
        Bertrand, M., Duflo, E. and Mullainathan, S. (2004). How Much Should
        We Trust Differences-in-Differences Estimates? Quarterly Journal of
        Economics, 119(1), 249-275.

    Examples:
        >>> import pandas as pd
        >>> from geolift.scmtools import DIDModel, StudyConfig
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
        >>> result = DIDModel(do_backdating=False, verbose=False).fit(study=study).result()
        >>> round(result.att, 1)
        -27.3
    """

    _estimator_label: ClassVar[str] = "DID"

    def __init__(
        self,
        *,
        clustered_std_errors: bool = True,
        do_backdating: bool = _MODEL_DEFAULT["do_backdating"],
        backdating_test_split: float = _MODEL_DEFAULT["backdating_test_split"],
        confidence_level: float = _MODEL_DEFAULT["confidence_level"],
        ci_tails: CITails = _MODEL_DEFAULT["ci_tails"],
        decimals: int = _MODEL_DEFAULT["decimals"],
        verbose: bool = _MODEL_DEFAULT["verbose"],
        config: ModelConfig | None = None,
    ) -> None:
        super().__init__(
            confidence_level=confidence_level,
            ci_tails=ci_tails,
            do_backdating=do_backdating,
            backdating_test_split=backdating_test_split,
            decimals=decimals,
            verbose=verbose,
            config=config,
        )

        self.clustered_std_errors = validate_bool(
            "clustered_std_errors", clustered_std_errors
        )
        self.event_study_results: pd.DataFrame | dict[str, Any] = {}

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
        Run the full DiD flow.

        Parameters:
            df_treated (pd.DataFrame): The dataframe containing the treated units.
            df_donor (pd.DataFrame): The dataframe containing the donor units.
            outcome_var (str): The name of the outcome variable.
            covariates (list): Accepted for interface compatibility with
                other SCMTools models but not used. DIDModel does not include
                covariates in the TWFE regression or event study formulas.
            date_var (str): The name of the date variable.
            unit_id_var (str): The name of the unit identifier variable column in both `df_treated` and `df_donor`.
            treatment_ds_var (str, optional): The name of the column in `df_treated` that contains the treatment date.
            treatment_ds (pd.Timestamp): A pandas Timestamp representing the date of treatment.

        Returns:
            DIDModel: The fitted DIDModel object.
        """

        if not (treatment_ds_var or treatment_ds):
            raise ValueError(
                "Either `treatment_ds_var` or `treatment_ds` must be specified."
            )

        # One treatment date; staggered adoption goes to the Staggered models.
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

        self._store_parameters(
            outcome_var, covariates, date_var, unit_id_var, treatment_ds=treatment_ds
        )

        if covariates:
            warnings.warn(
                "DIDModel does not include covariates in the TWFE regression. "
                "The covariates parameter is accepted for interface compatibility "
                "but will be ignored.",
                SCMToolsWarning,
                # 3, not 2: warn -> _fit_from_frames -> fit (dispatcher) -> user.
                stacklevel=3,
            )

        self.n_treated_units = df_treated[unit_id_var].nunique()
        self.n_donors = df_donor[unit_id_var].nunique()

        df_treated = arrow_to_numpy(df_treated.sort_values(by=[unit_id_var, date_var]))
        df_donor = arrow_to_numpy(df_donor.sort_values(by=[unit_id_var, date_var]))
        df = pd.concat(
            [
                df_treated.assign(**{COL_TREATED: 1}),
                df_donor.assign(**{COL_TREATED: 0}),
            ],
            axis=0,
        ).reset_index(drop=True)

        # MAIN RESULTS
        vprint("Getting main results...\n".upper(), verbose=self.verbose)
        ### print sample sizes
        vprint(
            f"{'*' * 4} Sample sizes {'*' * 4}\n"
            f"Number of treated units: {self.n_treated_units:,}\n"
            f"Number of control units: {self.n_donors:,}\n"
            f"Total number of observations: {df_treated.shape[0] + df_donor.shape[0]:,}",
            verbose=self.verbose,
        )
        self.main_results = self._runDID(
            df=df,
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=treatment_ds,
        )
        print_df(
            df=self.main_results[KEY_ESTIMATED_EFFECTS],
            text="Estimated Effects",
            decimals=self.decimals,
            verbose=self.verbose,
        )

        if self.do_backdating:
            vprint("\nGetting backdating results...".upper(), verbose=self.verbose)
            self.backdating_results = self._run_backdating(
                df=df,
                backdating_test_split=self.backdating_test_split,
            )
            if self.backdating_results:
                print_df(
                    df=self.backdating_results[KEY_ESTIMATED_EFFECTS],
                    text="Backdating Effects",
                    decimals=self.decimals,
                    verbose=self.verbose,
                )

        self.event_study_results = self._run_event_study(
            df=df,
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=treatment_ds,
        )

        vprint("\n", verbose=self.verbose)

        return self

    def _runDID(
        self,
        df: pd.DataFrame,
        treatment_ds: pd.Timestamp,
    ) -> dict[str, pd.DataFrame]:
        """
        Runs the core logic of DiD.

        Parameters:
            df (pd.DataFrame): The dataframe containing the data.
            treatment_ds (pd.Timestamp): The date of the treatment.

        Returns:
            dict: A dictionary containing the observed and estimated effects.

        Notes:
            This function performs the following steps:
            1. Calculates the observed effect by grouping the treated units by date and calculating the mean outcome variable.
            2. Creates a new column 'post_treatment' indicating whether each row is after the treatment date.
            3. Runs a regression with time and entity fixed effects to estimate the treatment effect.
        """
        results: dict[str, pd.DataFrame] = {}

        df = df.copy()

        results[KEY_OBSERVED] = (
            df.loc[df[COL_TREATED] == 1]
            .groupby(self.date_var)[self.outcome_var]
            .mean()
            .sort_index()
            .to_frame()
            .rename_axis(None, axis=0)
        )

        df[COL_POST_TREATMENT] = df[self.date_var].apply(
            lambda x: 1 if x >= treatment_ds else 0
        )
        results[KEY_ESTIMATED_EFFECTS] = self._run_regression(
            df=df,
            observed=results[KEY_OBSERVED],
            outcome_var=self.outcome_var,
            treatment_ds=treatment_ds,
        )

        return results

    def _run_regression(
        self,
        df: pd.DataFrame,
        observed: pd.DataFrame,
        outcome_var: str,
        treatment_ds: pd.Timestamp,
    ) -> pd.DataFrame:
        """
        Run DiD regression with time and entity fixed effects to estimate the treatment effect.

        The regression formula is:
            outcome ~ post_treat + EntityEffects + TimeEffects

        Parameters:
            df (pd.DataFrame): The dataframe containing the data.
            observed (pd.DataFrame): The observed effect calculated in `_runDID`.
            outcome_var (str): The name of the outcome variable.
            treatment_ds (pd.Timestamp): The date of the treatment.

        Returns:
            pd.DataFrame: Estimate, confidence interval, standard error and p-value, in the
                shared column order the SC / SDID families print.

        Notes:
            The standard errors will be clustered at the unit level if `clustered_std_errors` is True.
        """

        # linearmodels is loaded on first fit rather than on import.
        from linearmodels.panel import PanelOLS

        df[COL_POST_TREAT] = df[COL_TREATED] * df[COL_POST_TREATMENT]

        myf = f"{outcome_var} ~ {COL_POST_TREAT} + EntityEffects + TimeEffects"
        model = PanelOLS.from_formula(
            myf, data=df.set_index([self.unit_id_var, self.date_var])
        )
        results = (
            model.fit(cov_type="clustered", cluster_entity=True)
            if self.clustered_std_errors
            else model.fit()
        )
        # One-sided reuses linearmodels' OWN cutoff via the identity
        # `one-sided(1-a) == two-sided(1-2a)`, rather than rebuilding it here.
        # `conf_int` picks Student-t at `df_resid` or normal from the private
        # `_debiased`, so recomputing would have to replicate that choice and
        # would drift if it ever changed. `confidence_level > 0.5` is enforced
        # at construction, which keeps the doubled level inside (0, 1).
        alpha = 1 - self.confidence_level
        level = self.confidence_level if self.ci_tails == "two" else 1 - 2 * alpha
        cis = results.conf_int(level=level)
        lower = float(cis.loc[COL_POST_TREAT, COL_LOWER])
        upper = float(cis.loc[COL_POST_TREAT, COL_UPPER])
        if self.ci_tails == "lower":
            upper = float("inf")
        elif self.ci_tails == "upper":
            lower = float("-inf")

        estimated_effects = pd.DataFrame(
            {
                COL_ESTIMATE: [results.params[COL_POST_TREAT]],
                ci_col(self.confidence_level, "Lower", self.ci_tails): [lower],
                ci_col(self.confidence_level, "Upper", self.ci_tails): [upper],
                COL_SE: [results.std_errors[COL_POST_TREAT]],
            },
            index=pd.Index([AVERAGE_EFFECT]),
        )
        avg_observed_post = observed[observed.index >= treatment_ds].mean(axis=0).values
        avg_counterfactual = avg_observed_post - results.params[COL_POST_TREAT]
        estimated_effects.loc[RELATIVE_EFFECT] = estimated_effects.loc[
            AVERAGE_EFFECT
        ] / relative_effect_denom(avg_counterfactual)
        # Folded from linearmodels' TWO-SIDED p-value and the t-stat's sign, not
        # recomputed through SCMTools' `get_p_value`: that helper is Student-t
        # only, while linearmodels may have used the normal, so routing through
        # it would silently swap the distribution.
        two_sided_p = float(results.pvalues[COL_POST_TREAT])
        if self.ci_tails == "two":
            p_value = two_sided_p
        else:
            t_stat = float(results.tstats[COL_POST_TREAT])
            in_tested_direction = (
                t_stat >= 0 if self.ci_tails == "lower" else t_stat <= 0
            )
            p_value = two_sided_p / 2 if in_tested_direction else 1 - two_sided_p / 2
        estimated_effects[COL_P_VALUE] = p_value

        return estimated_effects

    def _run_backdating(
        self,
        df: pd.DataFrame,
        backdating_test_split: float = 0.3,
    ) -> dict[str, Any]:
        """
        Run a backdating analysis to test the robustness of the DiD results.

        Parameters:
            df (pd.DataFrame): The dataframe containing the data.
            backdating_test_split (float, optional): The proportion of data to use for backdating testing. Defaults to 0.3.

        Returns:
            dict: A dictionary containing the pseudo treatment date and the results of the backdating analysis.

        Notes:
            This function performs the following steps:
            1. Selects a subset of the data before the treatment date.
            2. Calculates a pseudo treatment date based on the selected subset.
            3. Runs a DiD analysis using the pseudo treatment date.
        """

        final_results: dict[str, Any] = {}

        try:
            results: dict[str, Any] = {}
            backdating_df = df.loc[df[self.date_var] < self.treatment_ds,]

            unique_dates = (
                backdating_df[self.date_var]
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

            # Backdating is a falsification check whose acceptance rule is
            # "does the interval contain 0", so it stays two-sided even on a
            # one-sided fit -- it reuses `_run_regression`, which would
            # otherwise inherit `ci_tails`.
            with self._with_ci_tails("two"):
                results.update(
                    self._runDID(
                        df=backdating_df,
                        treatment_ds=results[KEY_PSEUDO_TREATMENT_DS],
                    )
                )

            final_results.update(results)

        except Exception as e:
            warn_caller(
                f"Backdating failed ({type(e).__name__}: {e}); the fit has no "
                "backdating results."
            )
            vprint(f"\nError running backdating: {e}", verbose=self.verbose)

        return final_results

    def _run_event_study(
        self,
        df: pd.DataFrame,
        treatment_ds: pd.Timestamp,
    ) -> pd.DataFrame:
        """
        Run an event study to test the parallel trends assumption.

        Estimates period-specific treatment effects by interacting time dummies
        with a treated indicator. The last pre-treatment period is used as the
        reference date (coefficient normalized to zero).

        Parameters:
            df (pd.DataFrame): The dataframe containing the data.
            treatment_ds (pd.Timestamp): The date of the treatment.

        Returns:
            pd.DataFrame: A dataframe with point estimates, standard errors,
                and confidence intervals for each period's treatment effect.
        """

        df = df.copy()

        ref_date = df[df[self.date_var] < treatment_ds][self.date_var].max()

        date_dummies = pd.get_dummies(
            df[self.date_var], drop_first=False, dtype=int
        ).drop(columns=ref_date)
        date_dummies.columns = date_dummies.columns.astype(str).str.replace(
            " |-", "_", regex=True
        )

        df = pd.concat([df, date_dummies], axis=1)

        new_columns = {}
        for col in date_dummies.columns:
            new_columns[f"{col}_x_treated"] = date_dummies[col] * df[COL_TREATED]
        new_columns_df = pd.DataFrame(new_columns, index=df.index)
        df = pd.concat([df, new_columns_df], axis=1)
        date_columns = date_dummies.columns.tolist() + list(new_columns.keys())

        df = df.set_index([self.unit_id_var, self.date_var])

        from linearmodels.panel import PanelOLS

        myf = f"{self.outcome_var} ~ " + ("+".join(date_columns)) + " + EntityEffects"
        model = PanelOLS.from_formula(myf, df, drop_absorbed=True).fit(
            cov_type="clustered", cluster_entity=True
        )

        estimates = pd.DataFrame(
            {
                COL_POINT_EST: model.params,
                COL_SE_RAW: model.std_errors,
            }
        )
        estimates = estimates.merge(
            model.conf_int(level=self.confidence_level),
            left_index=True,
            right_index=True,
        )

        results = estimates[estimates.index.str.contains("_x_treated")]
        results.index = pd.to_datetime(
            results.index.str.replace("_x_treated", "").str.replace("_", "-")
        )
        results = pd.concat(
            [
                results,
                pd.DataFrame(
                    [[0] * len(results.columns)],
                    index=pd.Index([ref_date]),
                    columns=results.columns,
                ),
            ],
            axis=0,
        ).sort_index(ascending=True)

        return results

    _COLLATE_SPEC: ClassVar[_CollateSpec] = _CollateSpec(
        rename_main_to_estimate=False,
        include_main_cis=False,
        optional_summary_sources=(),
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

        Main effects with the regression CIs, `[Backdating] ` columns when
        backdating ran, and leading treated and donor counts. There is no
        inference-engine or placebo block.

        Args:
            treated_label: Value of a leading treated-units column; omitted
                when None.

        Returns:
            One row per effect (average and relative).
        """
        return self.result().to_frame(treated_label)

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
        """Plots the event-study coefficients and their CIs.

        Args:
            date_cadence: "Year", "Month", "Week" or "Day"; sets the default
                ticks. Defaults to "Day".
            outcome_label: Outcome axis label, shown as given; defaults to
                `outcome_var` with underscores as spaces, each word capitalized.
            date_label: Date axis label, shown as given; defaults to `date_var`
                the same way.
            treatment_date_label: Treatment-date marker label, shown as given;
                classic defaults to "Treatment Date", GeoLift draws none.
            treated_label: Not drawn; names the saved file. None uses the
                treated units' default name.
            show_figures: Display the figure. Defaults to True.
            save_figures: Save the figure as a PNG file. Defaults to False.
            file_path: Directory for the saved figure; defaults to a dated
                `scm_output_` folder in the working directory.
            width: Figure width in pixels. Defaults to 1000.
            height: Figure height in pixels. Defaults to 600.
            date_tick: Plotly `dtick` of the date axis; None picks the spacing
                from the plotted dates.
            date_tickformat: strftime format of date ticks; None picks it from the
                plotted dates.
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

        p = self._resolve_plot_args(
            date_cadence=date_cadence,
            outcome_label=outcome_label,
            date_label=date_label,
            treatment_date_label=treatment_date_label,
            treated_label=treated_label,
            date_tick=date_tick,
            date_tickformat=date_tickformat,
            labels=labels,
        )

        vprint("EVENT STUDY RESULTS...", verbose=self.verbose)
        plot_module(style).plot_event_study_results(
            # pyrefly: ignore [bad-argument-type]
            effects=self.event_study_results,
            treatment_ds=self.treatment_ds,
            confidence_level=self.confidence_level,
            outcome_label=p["outcome_label"],
            date_label=p["date_label"],
            treatment_date_label=p["treatment_date_label"],
            treated_label=p["treated_label"],
            show_figure=show_figures,
            save_figure=save_figures,
            file_path=file_path,
            width=width,
            height=height,
            date_tick=p["date_tick"],
            tickformat=p["date_tickformat"],
            universal_font_size=universal_font_size,
            decimals=decimals,
            **_wording(p),
        )
