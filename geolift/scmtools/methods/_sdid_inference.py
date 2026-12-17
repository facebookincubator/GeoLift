# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Placebo sensitivity sweep and inference routing for `SDIDModel`."""

import time
from typing import Any, Sequence

import pandas as pd
import scipy.stats as stats

from ..inference.config import Bootstrap, InferenceSpec, Placebo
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


class _SDIDInference(SCMBase):
    """Placebo sweep and inference routing, mixed into `SDIDModel`."""

    def _run_placebo_analysis(
        self,
        observed: pd.DataFrame,
        estimated_effects: pd.DataFrame,
        verbose: bool = True,
        per_iter: dict[str, Any] | None = None,
    ) -> dict[str, Any]:
        """
        Performs a placebo analysis by running multiple iterations of the synthetic difference-in-differences model on adjusted datasets.

        ``per_iter`` (when not None) is the donor sweep the placebo headline
        engine already ran (``PlaceboInference.sweep`` frames), so the summary
        reuses it instead of refitting the donor pool a second time. When None
        the same sweep runs here: single-treated panels enumerate one donor per
        iteration; multi-treated panels draw ``placebo_iterations`` clusters of
        ``n_treated_units`` donors.

        Wide-format matrices, normalization parameters, and treatment date are
        read from ``self`` (populated by ``fit()``).

        Parameters:
            observed (pd.DataFrame): A pandas DataFrame containing the observed values for the treated units.
            estimated_effects (pd.DataFrame): A pandas DataFrame containing the estimated treatment effects.
            verbose (bool, optional): Whether to print verbose output. Defaults to True.

        Returns:
            dict: A dictionary containing the results of the placebo analysis, including summary statistics and confidence intervals for the estimated treatment effects.
        """

        if self.n_treated_units >= self.n_donors:
            raise ValueError(
                f"Placebo analysis is inappropriate for cases where number of treated units ({self.n_treated_units}) >= number of donor units ({self.n_donors}). For inference, please select Jackknife or bootstrap instead."
            )

        st = time.time()

        vprint(
            f"Running placebo analysis on {self._panel_shape}...".upper(),
            verbose=verbose,
        )

        final_results: dict[str, Any] = {}

        try:
            if per_iter is None:
                per_iter = PlaceboInference().sweep(self)[0]
            # Copy the effects frame: its AVERAGE_EFFECT row is rescaled in place
            # below and `per_iter` may be shared with the headline engine.
            combined_results: dict[str, Any] = {
                KEY_OBSERVED: per_iter[KEY_OBSERVED],
                KEY_PREDICTED: per_iter[KEY_PREDICTED],
                KEY_ESTIMATED_EFFECTS: per_iter[KEY_ESTIMATED_EFFECTS].copy(),
            }

            avg_observed = observed[observed.index >= self.treatment_ds].mean().values
            avg_predicted = (
                avg_observed - estimated_effects.loc[AVERAGE_EFFECT, TREATED_COL]
            )
            combined_results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT] = (
                combined_results[KEY_ESTIMATED_EFFECTS].loc[RELATIVE_EFFECT]
                * relative_effect_denom(avg_predicted)
            )
            avg_effects = combined_results[KEY_ESTIMATED_EFFECTS].drop(RELATIVE_EFFECT)

            # This ddof=1 SE (pandas `.std()`) drives every output of THIS
            # placebo-sensitivity block: the SUMMARY (`KEY_SUMMARY`) and the
            # `COL_SE` / margin-of-error / t-stat p-value in both `KEY_CIS_MAIN`
            # and `KEY_QUANTILE_CIS` below. It is intentionally NOT the headline
            # placebo CI when placebo runs as the selected inference engine;
            # that path comes from `PlaceboInference._clt_bounds`, which uses
            # ddof=0 for SDID (the Algorithm-4 population variance). The two
            # need not match.
            placebo_se = avg_effects.std(axis=1)
            # Single-treated, dof counts the donors that refit; multi-treated it
            # is n_donors - 1, as `placebo_iterations` is resolution, not
            # information. Student-t per `get_p_value` convention (utils/stats.py).
            n_replicates = avg_effects.shape[1]
            degrees_of_freedom = (
                n_replicates if self.n_treated_units == 1 else self.n_donors
            ) - 1
            if degrees_of_freedom < 1 or n_replicates < 2:
                raise ValueError(
                    f"Student-t inference needs >= 2 donors (got {self.n_donors}) "
                    f"and >= 2 placebo replicates (got {n_replicates}); below "
                    "either, the CIs and p-values are silently NaN."
                )
            # TWO-SIDED regardless of `ci_tails`, cutoff and column labels
            # alike -- see the matching note in `SCModel._run_placebo_analysis`.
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
            if self.n_treated_units < 10:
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

        One treated unit gets placebo, since bootstrap and the Algorithm-3
        jackknife need at least two. Several get the cluster bootstrap: in
        simulation it stayed calibrated while placebo and jackknife under-covered
        as treated units grew, and placebo cannot run when donors <= treated.
        `freeze_regularization` reuses the main fit's unit penalty, about
        halving the runtime.

        Args:
            n_treated: Number of treated units.
            n_donors: Unused; kept for signature stability.

        Returns:
            `[Placebo()]` for one treated unit, else
            `[Bootstrap(freeze_regularization=True)]`.
        """
        if n_treated == 1:
            return [Placebo()]
        return [Bootstrap(freeze_regularization=True)]

    def _run_inference_methods(
        self,
        inference_specs: Sequence[InferenceSpec],
        do_placebo_analysis: bool | None = None,
        verbose: bool = False,
    ) -> tuple[dict[str, Any], pd.DataFrame, pd.DataFrame, dict[str, dict[str, Any]]]:
        """Return placebo diagnostics, headline CI, comparison, and raw bounds.

        Finalize specs, then delegate per-engine failure isolation to
        `_compute_inference`. When both request placebo and every placebo spec
        has the same seed, inference and sensitivity share one sweep at that
        seed; its failure skips placebo while other engines continue. SDID
        sensitivity defaults on only for a single treated unit.
        """
        self._inference_notices = []
        inference_specs = self._finalize_inference_specs(inference_specs)
        do_sensitivity = (
            self.n_treated_units == 1
            if do_placebo_analysis is None
            else do_placebo_analysis
        )
        run_sensitivity = do_sensitivity and self.n_treated_units < self.n_donors
        placebo_seeds = {
            getattr(spec, "seed", 0)
            for spec in inference_specs
            if getattr(spec, "name", None) == "placebo"
        }
        share_placebo = run_sensitivity and len(placebo_seeds) == 1
        sweep = None
        placebo_preparation_error: Exception | None = None
        if share_placebo:
            try:
                sweep = PlaceboInference().sweep(self, next(iter(placebo_seeds)))
            except Exception as error:
                placebo_preparation_error = error
                run_sensitivity = False

        headline, comparison, inference_bounds, failures = self._compute_inference(
            inference_specs,
            placebo_sweep=sweep,
            placebo_preparation_error=placebo_preparation_error,
        )
        self.inference_failures = {**self._inference_drops, **failures}

        placebo_results: dict[str, Any] = {}
        if run_sensitivity:
            placebo_results = self._placebo_sensitivity_only(
                self._run_placebo_analysis(
                    observed=self.main_results[KEY_OBSERVED],
                    estimated_effects=self.main_results[KEY_ESTIMATED_EFFECTS],
                    verbose=verbose,
                    per_iter=sweep[0] if sweep else None,
                )
            )

        return placebo_results, headline, comparison, inference_bounds
