# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""The SC fit, refit hooks, backdating and outlier removal for `SCModel`."""

import warnings
from contextlib import contextmanager
from typing import Any, Generator, TYPE_CHECKING

import numpy as np
import pandas as pd

from ..components import BaseWeightsEstimator, CounterfactualBuilder
from ..exceptions import SCMToolsWarning
from ..inference.placebo import PlaceboInference
from ..utils.constants import (
    DONOR_COL_PREFIX,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_PSEUDO_TREATMENT_DS,
    KEY_UNIT_WEIGHTS,
    NORM_MEAN,
    NORM_STD,
    TREATED_COL,
)
from ..utils.data_prep import prep_data_for_modeling
from ..utils.main import vprint, warn_caller
from ..utils.sc_objectives import compute_treatment_effects, reverse_normalization
from ._sc_inference import _SCInference


class _SCEstimation(_SCInference):
    """The SC fit (`_runSC`), refit hooks, backdating and outlier removal, mixed into `SCModel`."""

    # Set by `SCModel.__init__`.
    fit_intercept: bool
    normalize_data: bool
    outliers: list[str] | None
    _counterfactual_builder: CounterfactualBuilder

    if TYPE_CHECKING:
        # Defined on `SCModel`, whose error message names that class.
        def _build_weight_estimator(
            self, *, print_weights: bool
        ) -> BaseWeightsEstimator:
            raise NotImplementedError

    def _runSC(
        self,
        df_all_periods: pd.DataFrame,
        df_pre_period: pd.DataFrame,
        treated_column: str,
        normalization_parameters: pd.Series,
        treatment_ds: pd.Timestamp,
        print_weights: bool = False,  # Not using class print_weights to allow for print-suppression when backdating
    ) -> dict:
        """
        Runs the core logic of SC.

        Parameters:
            df_all_periods (pd.DataFrame): A pandas DataFrame containing data for all periods.
            df_pre_period (pd.DataFrame): A pandas DataFrame containing pre-treatment period data.
            treated_column (str): The name of the treated column.
            normalization_parameters (pd.Series): A pandas Series containing normalization parameters.
            treatment_ds (pd.Timestamp): A pandas Timestamp representing the treatment date.
            print_weights (bool): Whether to print the weights used in the synthetic control analysis. Defaults to False.

        Returns:
            dict: A dictionary containing the results of the synthetic control analysis, including observed values, weights, predicted counterfactuals, and estimated treatment effects.

        Notes:
            This function performs the following steps:
            1. Normalizes the observed values using the provided normalization parameters.
            2. Computes the synthetic control weights using the specified method.
            3. Calculates the predicted counterfactual values using the computed weights.
            4. Estimates the treatment effects by comparing observed and predicted values.
        """

        # `results` holds a mix of DataFrame (observed/predicted/estimated_effects)
        # and Series (unit_weights), so annotate as Any to allow both.
        results: dict[str, Any] = {}
        results[KEY_OBSERVED] = reverse_normalization(
            df=df_all_periods[[treated_column]],
            normalization_mean=normalization_parameters[NORM_MEAN],
            normalization_sd=normalization_parameters[NORM_STD],
        )
        estimator = self._build_weight_estimator(print_weights=print_weights)
        # Covariate blocks are stacked below the pre-period outcome rows.
        results[KEY_UNIT_WEIGHTS] = estimator.fit(
            y=df_pre_period[treated_column],
            X=df_pre_period.drop(columns=treated_column),
            n_outcome_rows=int((df_all_periods.index < treatment_ds).sum()),
        )
        results[KEY_PREDICTED] = self._counterfactual_builder.build(
            X=df_all_periods.drop(columns=treated_column),
            unit_weights=results[KEY_UNIT_WEIGHTS],
            observed=results[KEY_OBSERVED],
            fit_intercept=self.fit_intercept,
            normalization_mean=normalization_parameters[NORM_MEAN],
            normalization_sd=normalization_parameters[NORM_STD],
        )
        results[KEY_ESTIMATED_EFFECTS] = compute_treatment_effects(
            observed=results[KEY_OBSERVED],
            predicted=results[KEY_PREDICTED],
            treatment_ds=treatment_ds,
        )
        return results

    @contextmanager
    def _impose_null(
        self,
        tau0: float,
        post_periods: list[pd.Timestamp] | None = None,
    ) -> Generator[None, None, None]:
        """SC implementation of the SCMBase test-inversion context.

        Replaces ``self.df_all_periods`` with a copy where the treated
        column ``TREATED_COL = "y"`` is shifted by ``tau0`` (hypothesized
        effect under the null, in original outcome units) over
        post-treatment rows. ``self.df_pre_period`` is untouched (shift is
        post-only). Restored on exit.

        ``tau0`` is always rescaled by the treated unit's ``NORM_STD``."""
        if not np.isfinite(tau0):
            raise ValueError(f"_impose_null: `tau0` must be finite; got {tau0!r}.")
        norm_treated: pd.Series = self.normalization_parameters[TREATED_COL]
        tau0_scaled = tau0 / norm_treated[NORM_STD]
        original = self.df_all_periods
        shifted = original.copy()
        if post_periods is None:
            mask = shifted.index >= self.treatment_ds
        else:
            mask = shifted.index.isin(post_periods)
        shifted.loc[mask, TREATED_COL] = shifted.loc[mask, TREATED_COL] - tau0_scaled
        self.df_all_periods = shifted
        try:
            yield
        finally:
            self.df_all_periods = original

    def _refit_main(self) -> dict[str, Any]:
        """SC impl of `SCMBase._refit_main`: refits the treated unit using
        the model's current panel state. Caller (e.g.
        ``PlaceboInference.confidence_interval_att``) is responsible for
        wrapping in ``_impose_null(tau0)`` when test-inverting."""
        return self._runSC(
            df_all_periods=self.df_all_periods,
            df_pre_period=self.df_pre_period,
            treated_column=TREATED_COL,
            normalization_parameters=self.normalization_parameters[TREATED_COL],
            treatment_ds=self.treatment_ds,
            print_weights=False,
        )

    def _refit_with_jackknife_loo(self, unit_to_drop: str) -> dict:
        """SC impl of `SCMBase._refit_with_jackknife_loo`: the controls-only
        (Efron-Tukey / augsynth-style) leave-one-out refit used by the
        single-treated jackknife. ``unit_to_drop`` is a donor: it is removed
        from the donor pool and the treated unit's synthetic is FULLY re-fit
        over the remaining donors (weights re-estimated, not frozen). The
        treated unit itself is never dropped (its outcome is unchanged).

        Returns single-column ``{KEY_OBSERVED, KEY_PREDICTED,
        KEY_ESTIMATED_EFFECTS}`` frames for the treated unit;
        ``SCMBase._jackknife_iteration_run`` renames to the iteration label."""
        return self._runSC(
            df_all_periods=self.df_all_periods.drop(columns=[unit_to_drop]),
            df_pre_period=self.df_pre_period.drop(columns=[unit_to_drop]),
            treated_column=TREATED_COL,
            normalization_parameters=self.normalization_parameters[TREATED_COL],
            treatment_ds=self.treatment_ds,
            print_weights=False,
        )

    def _run_backdating(
        self,
        df_treated: pd.DataFrame,
        df_donor: pd.DataFrame,
        backdating_test_split: float = 0.3,
    ) -> dict:
        """
        Performs backdating analysis by adjusting the input datasets to simulate a pseudo-treatment date and then running the synthetic control model on the adjusted datasets.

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
            3. Prepares the adjusted datasets for synthetic control modeling.
            4. Runs the synthetic control model on the adjusted datasets using
               `self.method`.
        """

        final_results = {}

        try:
            results = {}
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

            df_all_periods, df_pre_period, normalization_parameters, _ = (
                prep_data_for_modeling(
                    df_treated=backdating_df_treated,
                    df_donor=backdating_df_donor,
                    outcome_var=self.outcome_var,
                    covariates=self.covariates,
                    date_var=self.date_var,
                    treatment_ds=results[KEY_PSEUDO_TREATMENT_DS],
                    unit_id_var=self.unit_id_var,
                    normalize_data=self.normalize_data,
                    scale_factors=self._scale_factors,
                )
            )
            results.update(
                self._runSC(
                    df_all_periods=df_all_periods,
                    df_pre_period=df_pre_period,
                    treated_column=TREATED_COL,
                    normalization_parameters=normalization_parameters[TREATED_COL],
                    treatment_ds=results[KEY_PSEUDO_TREATMENT_DS],
                    print_weights=False,  # don't print weights for backdating
                )
            )
            # Backdating CIs use the model's shape default engine (placebo for
            # SC): deliberately the shape default, NOT any user-passed
            # `inference=`: backdating is an engine-stable placebo-in-time
            # diagnostic, so it stays on the default regardless of the headline
            # selection. The inference engines read post-fit state off `self`, so install
            # the backdating fit as the temporary fit state and run the same
            # `compute_bounds` path; only the headline CI frame is kept.
            with (
                self._as_fit_state(
                    main_results=results,
                    df_all_periods=df_all_periods,
                    df_pre_period=df_pre_period,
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

    def _find_outliers(
        self,
        df_all_periods: pd.DataFrame,
        df_pre_period: pd.DataFrame,
        normalization_parameters: pd.DataFrame,
        treatment_ds: pd.Timestamp,
    ) -> list[str]:
        """Donors whose placebo fits their own pre-period unusually poorly.

        A donor's score is its placebo pre-period RMSPE over the mean absolute
        value of its own pre-period outcome, both in its own units. A donor is
        an outlier when its score is finite and above the mean plus two SDs of
        the finite scores. Only pre-period rows reach the fits, so no
        post-period outcome can change the result.

        Returns:
            The outlier donors' unit IDs; empty, with a `Warning`, if the
            placebo sweep raises a `ValueError` or `RuntimeError` (including
            `NumericalError`). Any other error raises.
        """
        df_pre = df_all_periods.loc[df_all_periods.index < treatment_ds]
        # Outlier detection deliberately uses lasso (when scipy_solver is
        # trust-constr; lasso supports multiprocessing) or mspe otherwise.
        # Install on `self.method` so the uniform-signature `_iteration_run`
        # (which reads `self.method`) picks it up; restore after.
        prev_method = self.method
        self.method = "lasso" if self.scipy_solver == "trust-constr" else "mspe"
        try:
            # The treated fit comes first so ASC and RegSC cache its
            # cross-validated penalty for the main fit.
            main_results = self._runSC(
                df_all_periods=df_pre,
                df_pre_period=df_pre_period,
                treated_column=TREATED_COL,
                normalization_parameters=normalization_parameters[TREATED_COL],
                treatment_ds=treatment_ds,
                print_weights=False,
            )
            with self._as_fit_state(
                main_results=main_results,
                df_all_periods=df_pre,
                df_pre_period=df_pre_period,
                normalization_parameters=normalization_parameters,
                treatment_ds=treatment_ds,
            ):
                per_iter = PlaceboInference().sweep(self)[0]
        except (ValueError, RuntimeError) as error:
            warnings.warn(
                f"outlier removal failed, keeping every donor: {error}",
                SCMToolsWarning,
                stacklevel=2,
            )
            return []
        finally:
            self.method = prev_method

        donors = per_iter[KEY_OBSERVED].columns
        mean = normalization_parameters.loc[NORM_MEAN, donors]
        sd = normalization_parameters.loc[NORM_STD, donors]
        # Placebo frames are on the treated unit's scale; rescale to each donor's.
        residual = (per_iter[KEY_OBSERVED] - per_iter[KEY_PREDICTED]) * (
            sd / normalization_parameters.loc[NORM_STD, TREATED_COL]
        )
        level = (df_pre[donors] * sd + mean).abs().mean()
        score = np.sqrt((residual**2).mean()) / level
        score = score[np.isfinite(score)]
        flagged = score.index[score > score.mean() + 2 * score.std()]
        return [label.removeprefix(DONOR_COL_PREFIX) for label in flagged]

    def _remove_outliers(
        self,
        df_all_periods: pd.DataFrame,
        df_pre_period: pd.DataFrame,
        df_donor: pd.DataFrame,
        unit_id_var: str,
        normalization_parameters: pd.DataFrame,
        treatment_ds: pd.Timestamp,
    ) -> tuple[pd.DataFrame, pd.DataFrame, pd.DataFrame, pd.DataFrame]:
        """Drops the donors `_find_outliers` flags from the frames and records
        them in `self.outliers`."""

        vprint(
            "\nChecking for obvious outlier donor units...".upper(),
            verbose=self.verbose,
        )
        labels = self._find_outliers(
            df_all_periods=df_all_periods,
            df_pre_period=df_pre_period,
            normalization_parameters=normalization_parameters,
            treatment_ds=treatment_ds,
        )
        # The labels are the pivot's `str` of each ID; record the IDs themselves.
        is_outlier = df_donor[unit_id_var].astype(str).isin(labels)
        self.outliers = list(df_donor.loc[is_outlier, unit_id_var].unique())
        df_donor = df_donor[~is_outlier]
        columns = [f"{DONOR_COL_PREFIX}{u}" for u in self.outliers]
        df_all_periods = df_all_periods.drop(columns=columns)
        df_pre_period = df_pre_period.drop(columns=columns)
        normalization_parameters = normalization_parameters.drop(columns=columns)
        vprint(
            f"Removed {len(self.outliers)} {'outliers' if len(self.outliers) > 1 else 'outlier'}: {self.outliers}.".upper(),
            "\n\n",
            verbose=self.verbose,
        )

        return df_all_periods, df_pre_period, df_donor, normalization_parameters

    def _refit_with_pseudo_treated(
        self,
        donor_subset: list[str],
        *,
        include_treated_as_donor: bool = False,
    ) -> dict:
        """Refit SCModel treating ``donor_subset`` as pseudo-treated. SC is
        single-treated by construction, so ``donor_subset`` must have
        exactly one element.

        ``include_treated_as_donor=False`` (placebo default): synthetic is
        built from the donor pool with the original treated dropped: uses
        the cached ``df_all_periods_donors`` / ``df_pre_period_donors``.

        ``include_treated_as_donor=True`` (permutation): the original
        treated stays in the pool as a candidate donor for the synthetic;
        only ``donor_subset`` (the fake-treated for this iteration) is
        treated as the outcome. Uses the unfiltered ``df_all_periods`` /
        ``df_pre_period`` (the permutation pooled-pool semantic).

        Reads the treated-unit normalization Series via
        ``self.treated_normalization`` regardless of the flag: the
        normalization parameters come from the original treated unit's
        pre-period in both cases. Column labels on the returned frames are
        the donor's own column name; ``SCMBase._iteration_run`` renames to
        the iteration label."""
        if len(donor_subset) != 1:
            raise ValueError(
                f"SCModel._refit_with_pseudo_treated requires a single-element "
                f"donor_subset (SCModel is single-treated), got "
                f"{len(donor_subset)} elements: {donor_subset!r}"
            )
        [i] = donor_subset
        if include_treated_as_donor:
            df_all_periods = self.df_all_periods
            df_pre_period = self.df_pre_period
        else:
            df_all_periods = self.df_all_periods_donors
            df_pre_period = self.df_pre_period_donors
        return self._runSC(
            df_all_periods=df_all_periods,
            df_pre_period=df_pre_period,
            treated_column=i,
            # Normalizes each donor unit's data by the treated unit's mean and std.
            normalization_parameters=self.treated_normalization,
            treatment_ds=self.treatment_ds,
            print_weights=False,  # don't print weights for placebo analysis
        )
