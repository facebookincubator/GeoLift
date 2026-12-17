# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import math
import warnings
from typing import Any, ClassVar, Dict, List, Optional, Self

import numpy as np
import pandas as pd
from scipy.stats.mstats import winsorize

from ..configs import _MODEL_DEFAULT, ModelConfig
from ..exceptions import _boundary, SCMToolsWarning
from ..utils.constants import (
    AVERAGE_EFFECT,
    ci_col,
    CITails,
    COL_ESTIMATE,
    COL_I_PRE_VAR_C,
    COL_NO_DONORS,
    COL_NO_TREATED,
    COL_P_VALUE,
    COL_POST_OUTCOME,
    COL_PRE_OUTCOME,
    COL_PRE_VAR_C,
    COL_SE,
    COL_TREATED,
    COL_TREATED_UNITS,
    KEY_ESTIMATED_EFFECTS,
    KEY_PSEUDO_TREATMENT_DS,
    RELATIVE_EFFECT,
    validate_bool,
)
from ..utils.main import arrow_to_numpy, print_df, vprint, warn_caller
from ..utils.stats import (
    get_p_value,
    p_value_test_type,
    relative_effect_denom,
    wald_limits,
)
from .base import _CollateSpec, _StudyFitMixin, SCMToolsModel

try:
    # Optional statsmodels shim, absent from the released package.
    # pyrefly: ignore[missing-import]
    from ..internal.statsmodels_compat import sm  # @manual
except ModuleNotFoundError as error:
    # Only the shim may be missing; anything else is a real error.
    _internal = f"{__name__.rsplit('.', 2)[0]}.internal"
    if error.name not in (_internal, f"{_internal}.statsmodels_compat"):
        raise
    import statsmodels.api as sm


@_boundary
class Mean2Model(_StudyFitMixin, SCMToolsModel):
    """Mean 2.0 covariate-adjusted estimator for panel data.

    Implements the Lin (2013) "giant regression" version of Mean 2.0. For each
    unit the pre-period outcome mean is the covariate and the post-period
    outcome mean the dependent variable:

        post_mean ~ treated + pre_mean_centered
                  + treated * pre_mean_centered

    This is the Freedman (2008) covariate-adjusted estimator with Lin's full
    treatment-covariate interaction. Each unit's pre-period mean is centered on
    their pooled mean over all units, so the treatment coefficient is the effect
    at that mean: the ATT only when the effect does not scale with the
    pre-period level. The panel is aggregated to one row per unit before the
    regression. There is no `plot()`, as the estimator is
    cross-sectional. It needs at least two treated units and raises
    `ValueError` with one, including a study aggregated to one; use an
    SC-family or SDID-family model for a single treated unit.

    Args:
        wins_threshold: Fraction of the unit-level pre and post means left
            unclipped, in (0, 1]; 0.998 clips the most extreme 0.2%, and 1.0
            disables winsorization.
        one_sided: Winsorize only the upper tail; False splits the clipped
            fraction equally between both tails. This is winsorization, not
            interval sidedness, which `ci_tails` sets.
        do_backdating: Refit at a pseudo treatment date inside the pre-period
            as a placebo-in-time check. Defaults to True.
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
        Freedman, D. A. (2008). On Regression Adjustments to Experimental Data.
        Advances in Applied Mathematics, 40(2), 180-193.
        Lin, W. (2013). Agnostic Notes on Regression Adjustments to
        Experimental Data: Reexamining Freedman's Critique. The Annals of
        Applied Statistics, 7(1), 295-318.

    Examples:
        Twenty of forty units get a lift of 5 over the last ten days:

        >>> import numpy as np
        >>> import pandas as pd
        >>> from geolift.scmtools import Mean2Model, StudyConfig
        >>> units = [f"u{i:02d}" for i in range(40)]
        >>> dates = pd.date_range("2024-01-01", periods=30)
        >>> panel = pd.MultiIndex.from_product(
        ...     [units, dates], names=["unit", "ds"]
        ... ).to_frame(index=False)
        >>> panel["treated"] = (panel["unit"] < "u20").astype(int)
        >>> post = panel["ds"] >= "2024-01-21"
        >>> noise = np.random.default_rng(0).normal(0, 1, len(panel))
        >>> panel["revenue"] = (
        ...     100 + panel["unit"].str[1:].astype(int) + noise + 5 * panel["treated"] * post
        ... )
        >>> study = StudyConfig(
        ...     panel=panel,
        ...     outcome_var="revenue",
        ...     unit_id_var="unit",
        ...     date_var="ds",
        ...     treatment_var="treated",
        ...     treatment_ds="2024-01-21",
        ... )
        >>> result = Mean2Model(do_backdating=False, verbose=False).fit(study=study).result()
        >>> round(result.att, 1)
        4.9
    """

    def __init__(
        self,
        *,
        wins_threshold: float = 1.0,
        one_sided: bool = True,
        do_backdating: bool = _MODEL_DEFAULT["do_backdating"],
        backdating_test_split: float = _MODEL_DEFAULT["backdating_test_split"],
        confidence_level: float = _MODEL_DEFAULT["confidence_level"],
        ci_tails: CITails = _MODEL_DEFAULT["ci_tails"],
        decimals: int = _MODEL_DEFAULT["decimals"],
        verbose: bool = _MODEL_DEFAULT["verbose"],
        config: Optional[ModelConfig] = None,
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

        self.wins_threshold = wins_threshold
        self.one_sided = validate_bool("one_sided", one_sided)
        self._diagnostics: Optional[Dict[str, Any]] = None

    def _fit_from_frames(
        self,
        df_treated: pd.DataFrame,
        df_donor: pd.DataFrame,
        outcome_var: str,
        covariates: List[str],
        date_var: str,
        unit_id_var: str,
        treatment_ds_var: str | None = None,
        treatment_ds: pd.Timestamp | None = None,
    ) -> Self:
        """
        Fit the Mean 2.0 model.

        The panel is aggregated to one row per unit (pre-period mean and
        post-period mean of ``outcome_var``), winsorized, and then the
        Lin (2013) regression is estimated via OLS.

        Parameters:
            df_treated (pd.DataFrame): Data for the treated unit(s).
            df_donor (pd.DataFrame): Data for the donor (control) units.
            outcome_var (str): Name of the outcome variable column.
            covariates (list): Accepted for interface compatibility with
                other SCMTools models but not used. Mean 2.0 uses the
                pre-period outcome mean as its sole covariate.
            date_var (str): Name of the date variable column.
            unit_id_var (str): Name of the unit identifier column.
            treatment_ds_var (str, optional): Column in df_treated
                containing the treatment date.
            treatment_ds (pd.Timestamp, optional): Explicit treatment date.

        Returns:
            Mean2Model: The fitted model (self).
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

        n_treated_units = df_treated[unit_id_var].nunique()
        if n_treated_units < 2:
            raise ValueError(
                "Mean2Model needs at least 2 treated units; for one treated unit "
                "use an SC-family or SDID-family model."
            )
        self._store_parameters(
            outcome_var, covariates, date_var, unit_id_var, treatment_ds=treatment_ds
        )

        if covariates:
            warnings.warn(
                "Mean2Model does not use covariates. The covariates parameter "
                "is accepted for interface compatibility but will be ignored. "
                "Mean 2.0 uses only the pre-period outcome mean as its "
                "covariate.",
                SCMToolsWarning,
                # 3, not 2: warn -> _fit_from_frames -> fit (dispatcher) -> user.
                stacklevel=3,
            )

        self.n_treated_units = n_treated_units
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
        wins_label = "None"
        if self.wins_threshold < 1.0:
            pct = (1.0 - self.wins_threshold) * 100
            side = "one-sided" if self.one_sided else "two-sided"
            wins_label = f"{pct:.1f}% ({side})"

        vprint(
            f"{'*' * 4} Sample sizes {'*' * 4}\n"
            f"Number of treated units: {self.n_treated_units:,}\n"
            f"Number of control units: {self.n_donors:,}\n"
            f"Total number of observations: {df.shape[0]:,}\n"
            f"Winsorization: {wins_label}",
            verbose=self.verbose,
        )

        # pyrefly: ignore [bad-argument-type]
        self.main_results = self._run_mean2(df=df, treatment_ds=treatment_ds)
        print_df(
            df=self.main_results[KEY_ESTIMATED_EFFECTS],
            text="Estimated Effects",
            decimals=self.decimals,
            verbose=self.verbose,
        )

        vprint("\n", verbose=self.verbose)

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

        vprint("\n", verbose=self.verbose)

        return self

    def _run_mean2(
        self,
        df: pd.DataFrame,
        treatment_ds: pd.Timestamp,
    ) -> dict:
        """
        Aggregate panel data to cross-sectional form and run the
        Lin (2013) regression.

        For each unit, computes the pre-period and post-period mean of
        the outcome variable, then delegates to ``_run_lin_regression``.

        Parameters:
            df (pd.DataFrame): Combined treated/donor panel data with a
                ``treated`` column (1/0).
            treatment_ds (pd.Timestamp): Treatment date.

        Returns:
            dict with key ``estimated_effects`` (DataFrame of estimates).
        """
        results = {}

        pre_df = df.loc[df[self.date_var] < treatment_ds]
        post_df = df.loc[df[self.date_var] >= treatment_ds]

        if pre_df.empty or post_df.empty:
            raise ValueError(
                f"treatment_ds ({treatment_ds}) must fall within the date range "
                f"of the data so that both pre-period and post-period are non-empty."
            )

        pre_agg = (
            pre_df.groupby(self.unit_id_var)
            .agg({self.outcome_var: "mean", COL_TREATED: "first"})
            .rename(columns={self.outcome_var: COL_PRE_OUTCOME})
        )
        post_agg = (
            post_df.groupby(self.unit_id_var)[self.outcome_var]
            .mean()
            .rename(COL_POST_OUTCOME)
        )

        df_unit = pre_agg.join(post_agg, how="inner")

        if df_unit.empty:
            raise ValueError(
                "No units have data in both pre-period and post-period. "
                "Check that df_treated and df_donor cover the treatment date."
            )

        results[KEY_ESTIMATED_EFFECTS] = self._run_lin_regression(df_unit=df_unit)

        return results

    def _run_backdating(
        self,
        df: pd.DataFrame,
        backdating_test_split: float = 0.3,
    ) -> dict:
        """
        Run a backdating analysis as a placebo-in-time check.

        Selects a pseudo treatment date within the pre-period and re-runs
        the Mean 2.0 estimator. A well-specified model should find no
        effect at the pseudo treatment date.

        Parameters:
            df (pd.DataFrame): Combined treated/donor panel data with a
                ``treated`` column (1/0).
            backdating_test_split (float, optional): Fraction of
                pre-treatment dates to use as the pseudo post-period.
                Defaults to 0.3.

        Returns:
            dict: Contains ``pseudo_treatment_ds`` and
                ``estimated_effects`` from the backdating run. Empty dict
                if backdating fails.
        """
        final_results = {}

        try:
            results = {}
            backdating_df = df.loc[df[self.date_var] < self.treatment_ds]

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

            # Two-sided even on a one-sided fit: the check asks whether the
            # interval contains 0, and `_run_mean2` builds the headline CI.
            with self._with_ci_tails("two"):
                results.update(
                    self._run_mean2(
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

    def _run_lin_regression(
        self,
        df_unit: pd.DataFrame,
    ) -> pd.DataFrame:
        """
        Winsorize and run the Lin (2013) OLS regression.

        Steps:
            1. Winsorize ``pre_outcome`` and ``post_outcome`` according
               to ``wins_threshold`` / ``one_sided``.
            2. Center the winsorized pre-period mean and interact it with
               the treatment indicator.
            3. Regress winsorized post-period mean on a constant,
               ``treated``, ``pre_var_centered``, and their interaction.
            4. Compute absolute and relative treatment effects with CIs
               and p-values. The relative effect divides the absolute
               effect by the winsorized control-group post-period mean,
               and is NaN when that mean is not positive.
               Both rows share the same p-value (from the absolute
               effect's t-statistic) because H0: b = 0 implies both
               effects are zero.

        Parameters:
            df_unit (pd.DataFrame): Unit-level data with columns
                ``treated``, ``pre_outcome``, and ``post_outcome``
                (one row per unit).

        Returns:
            pd.DataFrame with Average Effect and Relative Effect rows.
        """
        # -- 1. Sample sizes ------------------------------------------------
        n_c = int((df_unit[COL_TREATED] == 0).sum())
        n_t = int((df_unit[COL_TREATED] == 1).sum())

        # -- 2. Winsorization ------------------------------------------------
        tail = (
            (1.0 - self.wins_threshold)
            if self.one_sided
            else (1.0 - self.wins_threshold) / 2.0
        )
        wins_limits = (0.0, tail) if self.one_sided else (tail, tail)

        w_post = np.asarray(
            winsorize(df_unit[COL_POST_OUTCOME].to_numpy(), limits=wins_limits)
        )
        w_pre = np.asarray(
            winsorize(df_unit[COL_PRE_OUTCOME].to_numpy(), limits=wins_limits)
        )

        # Winsorize control-group post-period separately for the relative
        # effect denominator.
        ctrl_post = df_unit.loc[df_unit[COL_TREATED] == 0, COL_POST_OUTCOME].to_numpy()
        w_control_post = np.asarray(winsorize(ctrl_post, limits=wins_limits))
        w_m_y = w_control_post.mean()
        var_w_m_y = w_control_post.var(ddof=1) / n_c
        w_m_y_denom = relative_effect_denom(w_m_y)

        # Unwinsorized control-group post-period mean (diagnostics only).
        m_y = df_unit.loc[df_unit[COL_TREATED] == 0, COL_POST_OUTCOME].mean()

        # -- 3. Lin (2013) regression ----------------------------------------
        pre_centered = w_pre - w_pre.mean()

        # If all pre-period means are identical after winsorization,
        # pre_centered is all zeros and the interaction term is collinear
        # with the treated indicator. Fall back to a model without the
        # interaction (equivalent to a simple difference-in-means).
        if np.allclose(pre_centered, 0):
            dm = pd.DataFrame(
                {COL_TREATED: df_unit[COL_TREATED]},
                index=df_unit.index,
            )
        else:
            interaction = pre_centered * df_unit[COL_TREATED]
            dm = pd.DataFrame(
                {
                    COL_TREATED: df_unit[COL_TREATED],
                    COL_PRE_VAR_C: pre_centered,
                    COL_I_PRE_VAR_C: interaction,
                },
                index=df_unit.index,
            )

        model = sm.OLS(w_post, sm.add_constant(dm)).fit()
        b = model.params[COL_TREATED]
        b_se = model.bse[COL_TREATED]

        # -- 4. Absolute effect ----------------------------------------------
        dof = n_c + n_t - dm.shape[1] - 1
        abs_lower, abs_upper = wald_limits(
            b, b_se, self.confidence_level, self.ci_tails, dof
        )

        estimated_effects = pd.DataFrame(
            {
                COL_ESTIMATE: [b],
                ci_col(self.confidence_level, "Lower", self.ci_tails): [abs_lower],
                ci_col(self.confidence_level, "Upper", self.ci_tails): [abs_upper],
                COL_SE: [b_se],
            },
            index=pd.Index([AVERAGE_EFFECT]),
        )

        # -- 5. Relative effect (b / winsorized control mean) ----------------
        rel_effect = b / w_m_y_denom
        rel_se = math.sqrt(b_se**2 / w_m_y_denom**2 + b**2 / w_m_y_denom**4 * var_w_m_y)

        rel_lower, rel_upper = wald_limits(
            rel_effect, rel_se, self.confidence_level, self.ci_tails, dof
        )
        # Positional: must stay in `estimated_effects`' column order above.
        estimated_effects.loc[RELATIVE_EFFECT] = [
            rel_effect,
            rel_lower,
            rel_upper,
            rel_se,
        ]

        # -- 6. p-value (shared) ---------------------------------------------
        # H0: b = 0 implies both absolute and relative effects are zero,
        # so they share the same p-value, unless the relative effect is
        # undefined. Its direction follows the interval.
        estimated_effects[COL_P_VALUE] = get_p_value(
            b / b_se,
            degrees_of_freedom=dof,
            test_type=p_value_test_type(self.ci_tails),
        )
        if np.isnan(rel_effect):
            estimated_effects.loc[RELATIVE_EFFECT, COL_P_VALUE] = np.nan

        # -- 7. Diagnostics --------------------------------------------------
        self._diagnostics = {
            "control_mean": m_y,
            "w_control_mean": w_m_y,
            "n_control": n_c,
            "n_treated": n_t,
            "wins_threshold": self.wins_threshold,
            "one_sided": self.one_sided,
            "r_squared": model.rsquared,
        }

        return estimated_effects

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
        treated_label: Optional[str] = None,
    ) -> pd.DataFrame:
        """Returns the fit's results as one wide DataFrame.

        Main effects with their Wald CIs, `[Backdating] ` columns when
        backdating ran, and leading treated and donor counts.

        Args:
            treated_label: Value of a leading treated-units column; omitted
                when None.

        Returns:
            One row per effect (average and relative).
        """
        return self.result().to_frame(treated_label)

    @property
    def diagnostics(self) -> dict:
        """Diagnostics of the fitted Lin regression; raises before `fit()`.

        Keys: `control_mean` and `w_control_mean` (unwinsorized and winsorized
        control post-period means), `n_control`, `n_treated`, `wins_threshold`,
        `one_sided` (whether winsorization was one-sided) and `r_squared`.
        """
        if self._diagnostics is None:
            raise AttributeError(f"diagnostics: {self._NOT_FITTED_MSG}")
        return self._diagnostics
