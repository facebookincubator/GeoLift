# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Placebo sensitivity sweep and inference routing for `SCModel`."""

import time
from typing import Any, Sequence

import pandas as pd
import scipy.stats as stats

from ..inference.config import InferenceSpec, Placebo
from ..inference.placebo import PlaceboInference
from ..utils.constants import (
    AVERAGE_EFFECT,
    ci_col,
    COL_MEAN,
    COL_MEDIAN,
    COL_P_VALUE,
    COL_SE,
    KEY_CIS_MAIN,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_QUANTILE_CIS,
    KEY_SUMMARY,
    RELATIVE_EFFECT,
    TREATED_COL,
)
from ..utils.main import print_df, vprint, warn_caller
from ..utils.stats import relative_effect_denom
from .base import SCMBase


class _SCInference(SCMBase):
    """Placebo sweep and inference routing, mixed into `SCModel`."""

    # Set by `SCModel.__init__`.
    method: str

    def _run_placebo_analysis(
        self,
        observed: pd.DataFrame,
        estimated_effects: pd.DataFrame,
        verbose: bool = True,
        per_iter: dict | None = None,
    ) -> dict:
        """
        Runs a placebo analysis to estimate the distribution of treatment effects under the null hypothesis.

        ``per_iter`` (when not None) is a precomputed donor sweep (the
        ``{KEY_OBSERVED, KEY_PREDICTED, KEY_ESTIMATED_EFFECTS}`` frames from
        ``PlaceboInference.sweep``) shared with the placebo headline engine, so
        the sensitivity summary reuses that one sweep instead of refitting the
        donor pool a second time. When None the sweep runs here.

        Reads the wide-format matrices, normalization parameters, method, and
        treatment date from ``self`` (populated by ``fit()`` before this is
        called). Iterates by dispatching to the uniform-signature
        ``_iteration_run(donor_subset, label)``, so the per-iteration math
        stays in one place and ``PlaceboInference`` can reuse it
        without duplicating logic.

        Parameters:
            observed (pd.DataFrame): A pandas DataFrame containing the observed values for the treated unit.
            estimated_effects (pd.DataFrame): A pandas DataFrame containing the estimated treatment effects for the treated unit.
            verbose (bool, optional): Whether to print verbose output. Defaults to True.

        Returns:
            dict: A dictionary containing the results of the placebo analysis, including the estimated treatment effects, confidence intervals, and summary statistics.

        Notes:
            This function performs the following steps:
            1. Refits one placebo per donor via ``PlaceboInference.sweep``, which leaves out a donor whose refit fails numerically.
            2. Estimates the distribution of treatment effects under the null hypothesis using the placebo effects.
            3. Computes the standard error and margin of error for the estimated treatment effects.
            4. Constructs confidence intervals for the estimated treatment effects using the central limit theorem (CLT). Quantile-based bounds from the placebo distribution are also tracked under `KEY_QUANTILE_CIS` for reference.
        """

        donor_columns = self.donor_columns

        st = time.time()
        vprint(
            f"Running placebo analysis on {len(donor_columns)} donors (method = {self.method})...".upper(),
            verbose=verbose,
        )

        final_results = {}

        try:
            if per_iter is None:
                per_iter = PlaceboInference().sweep(self)[0]
            combined_results = {
                KEY_OBSERVED: per_iter[KEY_OBSERVED],
                KEY_PREDICTED: per_iter[KEY_PREDICTED],
                # Copied: the AVERAGE_EFFECT row is rescaled in place below, and
                # a shared sweep also feeds the placebo headline engine.
                KEY_ESTIMATED_EFFECTS: per_iter[KEY_ESTIMATED_EFFECTS].copy(),
            }

            avg_observed = observed[observed.index >= self.treatment_ds].mean().values
            avg_predicted = (
                avg_observed - estimated_effects.loc[AVERAGE_EFFECT, TREATED_COL]
            )
            combined_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT] = (
                combined_results[KEY_ESTIMATED_EFFECTS].loc[RELATIVE_EFFECT]
                * relative_effect_denom(avg_predicted)
            )  # Use the average of the predicted values to scale the relative effects
            avg_effects = combined_results[
                KEY_ESTIMATED_EFFECTS
            ].drop(
                RELATIVE_EFFECT
            )  # Drop the relative effects column because it won't work well with linear combinations (so won't work well with CIs)

            placebo_se = avg_effects.std(axis=1)
            # dof = donor-iteration count - 1 (n_donors - 1 for the
            # single-treated SC case). Student-t per `get_p_value`
            # convention (utils/stats.py).
            degrees_of_freedom = avg_effects.shape[1] - 1
            if degrees_of_freedom < 1:
                raise ValueError(
                    "Student-t inference requires at least 2 placebo iterations "
                    f"(got {avg_effects.shape[1]}); `stats.t.ppf(q, 0)` would "
                    "silently return NaN CIs and p-values."
                )
            # Two-sided regardless of `ci_tails`, cutoff and column labels alike:
            # this falsification block's acceptance rule is "does the interval
            # contain 0", which a one-sided interval satisfies on its open side
            # by construction.
            margin_of_error = (
                stats.t.ppf((1 + self.confidence_level) / 2, degrees_of_freedom)
                * placebo_se
            )
            tstat = estimated_effects[TREATED_COL] / placebo_se
            combined_results[KEY_SUMMARY] = pd.DataFrame(
                {
                    COL_MEAN: avg_effects.mean(axis=1),
                    COL_MEDIAN: avg_effects.median(axis=1),
                    COL_SE: placebo_se,
                    ci_col(self.confidence_level, "Lower"): avg_effects.mean(axis=1)
                    - margin_of_error,
                    ci_col(self.confidence_level, "Upper"): avg_effects.mean(axis=1)
                    + margin_of_error,
                }
            )
            combined_results[KEY_CIS_MAIN] = pd.DataFrame(
                {
                    ci_col(self.confidence_level, "Lower"): estimated_effects[
                        TREATED_COL
                    ]
                    - margin_of_error,
                    ci_col(self.confidence_level, "Upper"): estimated_effects[
                        TREATED_COL
                    ]
                    + margin_of_error,
                    COL_SE: placebo_se,
                    COL_P_VALUE: 2 * (1 - stats.t.cdf(abs(tstat), degrees_of_freedom)),
                }
            )
            combined_results[KEY_QUANTILE_CIS] = pd.DataFrame(
                {
                    ci_col(self.confidence_level, "Lower"): estimated_effects[
                        TREATED_COL
                    ]
                    + avg_effects.quantile(
                        q=((1 - self.confidence_level) / 2),
                        axis=1,
                        interpolation="midpoint",
                    ),
                    ci_col(self.confidence_level, "Upper"): estimated_effects[
                        TREATED_COL
                    ]
                    + avg_effects.quantile(
                        q=1 - ((1 - self.confidence_level) / 2),
                        axis=1,
                        interpolation="midpoint",
                    ),
                }
            )
            # Transform average effects back to relative effects
            combined_results[KEY_CIS_MAIN].loc[RELATIVE_EFFECT] = combined_results[
                KEY_CIS_MAIN
            ].loc[AVERAGE_EFFECT] / relative_effect_denom(avg_predicted)
            combined_results[KEY_QUANTILE_CIS].loc[RELATIVE_EFFECT] = combined_results[
                KEY_QUANTILE_CIS
            ].loc[AVERAGE_EFFECT] / relative_effect_denom(avg_predicted)
            combined_results[KEY_SUMMARY].loc[RELATIVE_EFFECT] = combined_results[
                KEY_SUMMARY
            ].loc[AVERAGE_EFFECT] / relative_effect_denom(avg_predicted)
            # Don't transform pvalue for Relative Effects
            combined_results[KEY_CIS_MAIN].loc[RELATIVE_EFFECT, COL_P_VALUE] = (
                combined_results[KEY_CIS_MAIN].loc[AVERAGE_EFFECT, COL_P_VALUE]
            )

            et = time.time()
            elapsed_time = (et - st) / 60

            vprint("\nRuntime: ", f"{elapsed_time:,.2f}", "minutes", verbose=verbose)
            print_df(
                df=combined_results[KEY_CIS_MAIN],
                text="[Placebo Analysis] CIs for Main Effects",
                decimals=self.decimals,
                verbose=verbose,
            )
            vprint("\n\n", verbose=verbose)

            final_results.update(combined_results)

        except Exception as e:
            warn_caller(
                f"Placebo analysis failed ({type(e).__name__}: {e}); the fit has "
                "no placebo summary."
            )
            vprint(f"\nError running placebo analysis: {e}", verbose=verbose)

        return final_results

    def default_inference_specs(
        self, n_treated: int, n_donors: int
    ) -> list[InferenceSpec]:
        """Returns the inference specs used when `inference` is None.

        Always placebo, since `SCModel` is single-treated. Placebo rests on
        donor exchangeability; conformal needs time-stationary gap residuals
        (Chernozhukov, Wuthrich and Zhu 2021, Assumption 5), which the
        pre-period weight fit partly breaks, pinning its p-value at the 1/T
        floor. Conformal resolves finer than placebo's ~1/(n_donors + 1) only
        with a small donor pool and a long panel; opt in with
        `inference=[Conformal()]`.

        Args:
            n_treated: Unused; kept for the signature `SDIDModel` routes on.
            n_donors: Unused; kept for the signature `SDIDModel` routes on.

        Returns:
            `[Placebo()]`.
        """
        return [Placebo()]

    def _run_inference_methods(
        self,
        inference_specs: Sequence[InferenceSpec],
        do_placebo_analysis: bool | None = None,
        verbose: bool = False,
    ) -> tuple[dict, pd.DataFrame, pd.DataFrame, dict[str, dict[str, Any]]]:
        """Return placebo diagnostics, headline CI, comparison, and raw bounds.

        Finalize specs, then delegate per-engine failure isolation to
        `_compute_inference`. When both request placebo, inference and sensitivity
        share one sweep; its failure skips placebo while other engines continue.
        SC sensitivity defaults on.
        """
        self._inference_notices = []
        if do_placebo_analysis is None:
            do_placebo_analysis = True
        inference_specs = self._finalize_inference_specs(inference_specs)
        share_placebo = do_placebo_analysis and any(
            getattr(spec, "name", None) == "placebo" for spec in inference_specs
        )
        sweep = None
        placebo_preparation_error: Exception | None = None
        if share_placebo:
            try:
                sweep = PlaceboInference().sweep(self)
            except Exception as error:
                placebo_preparation_error = error
                do_placebo_analysis = False

        headline, comparison, inference_bounds, failures = self._compute_inference(
            inference_specs,
            placebo_sweep=sweep,
            placebo_preparation_error=placebo_preparation_error,
        )
        self.inference_failures = {**self._inference_drops, **failures}

        placebo_results: dict = {}
        if do_placebo_analysis:
            placebo_results = self._placebo_sensitivity_only(
                self._run_placebo_analysis(
                    observed=self.main_results[KEY_OBSERVED],
                    estimated_effects=self.main_results[KEY_ESTIMATED_EFFECTS],
                    verbose=verbose,
                    per_iter=sweep[0] if sweep else None,
                )
            )

        return placebo_results, headline, comparison, inference_bounds
