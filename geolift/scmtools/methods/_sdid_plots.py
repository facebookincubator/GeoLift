# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""`SDIDModel.plot` and the weighted-donor trends plot."""

from collections.abc import Mapping

import pandas as pd

from ..configs import _PLOT_DEFAULT, PlotConfig, PlotStyle, resolve_plot_config
from ..utils.constants import KEY_OBSERVED, KEY_TIME_WEIGHTS, KEY_UNIT_WEIGHTS
from ..utils.main import vprint, warn_caller
from .base import SCMBase


class _SDIDPlots(SCMBase):
    """Plotting, mixed into `SDIDModel`."""

    def plot(
        self,
        date_cadence: str = _PLOT_DEFAULT["date_cadence"],
        outcome_label: str | None = _PLOT_DEFAULT["outcome_label"],
        date_label: str | None = _PLOT_DEFAULT["date_label"],
        treatment_date_label: str | None = _PLOT_DEFAULT["treatment_date_label"],
        treated_label: str | None = _PLOT_DEFAULT["treated_label"],
        print_effects: bool = True,
        rolling_window: int = 1,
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
        show_weighted_donor_trends: bool = True,
        style: PlotStyle = _PLOT_DEFAULT["style"],
        labels: Mapping[str, str] | None = _PLOT_DEFAULT["labels"],
    ) -> None:
        """Plots observed against synthetic outcomes and the pointwise effects.

        The main plot shows the time weights. Also plots the backdating results
        when present, and the placebo results for one treated unit. Prints a
        notice and returns if the model is not fitted.

        Args:
            date_cadence: "Year", "Month", "Week" or "Day"; sets the default
                ticks and the period named in labels. Defaults to "Day".
            outcome_label: Outcome axis label, shown as given; defaults to
                `outcome_var` with underscores as spaces, each word capitalized.
            date_label: Date axis label, shown as given; defaults to `date_var`
                the same way.
            treatment_date_label: Treatment-date marker label, shown as given;
                classic defaults to "Treatment Date", GeoLift draws none.
            treated_label: Treated-series label, shown as given; defaults to
                "Treated Unit", or "Treated Units (Mean)" / "(Sum)" for several.
            print_effects: Annotate the main plot with the effects and CIs.
            rolling_window: Periods in a rolling mean of the plotted series.
            show_figures: Display the figures. Defaults to True.
            save_figures: Save the figures as PNG files. Defaults to False.
            file_path: Directory for saved figures; defaults to a dated
                `scm_output_` folder in the working directory.
            width: Figure width in pixels. Defaults to 1000.
            height: Figure height in pixels. Defaults to 600.
            date_tick: Plotly `dtick` of the date axis; None picks the spacing
                from the plotted dates.
            date_tickformat: strftime format of date ticks; None picks it from the
                plotted dates.
            universal_font_size: Font size of all text. Defaults to 13.
            decimals: Precision of plotted effects and weights. Defaults to 2,
                independent of the model's `decimals`.
            config: Shared plot arguments. An explicit argument wins over
                `config`, which wins over the default.
            show_weighted_donor_trends: Also plot the raw trends of the top
                weighted donors, saved as an extra file under `save_figures`.
            style: "classic" (the default) or "geolift", the GeoLift look.
            labels: Wording overrides for this call, keyed like
                `utils.plot_text.LABELS`; unknown keys raise.
        """
        if KEY_OBSERVED not in self.main_results:
            warn_caller(
                "The model is not fitted, so nothing was plotted; call fit() first."
            )
            vprint("SDIDModel is not estimated. Run fit() first.")
            return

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

        self._plot_main_results(
            date_cadence=date_cadence,
            outcome_label=p["outcome_label"],
            date_label=p["date_label"],
            treatment_date_label=p["treatment_date_label"],
            treated_label=p["treated_label"],
            print_effects=print_effects,
            rolling_window=rolling_window,
            show_figures=show_figures,
            save_figures=save_figures,
            file_path=file_path,
            width=width,
            height=height,
            date_tick=p["date_tick"],
            date_tickformat=p["date_tickformat"],
            universal_font_size=universal_font_size,
            decimals=decimals,
            date_weights=self.main_results[KEY_TIME_WEIGHTS][1:].round(
                decimals=decimals
            ),
            style=style,
            resolved=p,
        )

        self._plot_backdating_results(
            date_cadence=date_cadence,
            outcome_label=p["outcome_label"],
            date_label=p["date_label"],
            treated_label=p["treated_label"],
            print_effects=print_effects,
            rolling_window=rolling_window,
            show_figures=show_figures,
            save_figures=save_figures,
            file_path=file_path,
            width=width,
            height=height,
            date_tick=p["date_tick"],
            date_tickformat=p["date_tickformat"],
            universal_font_size=universal_font_size,
            decimals=decimals,
            date_weights=self.backdating_results.get(KEY_TIME_WEIGHTS, pd.Series())[
                1:
            ].round(decimals=decimals)
            if self.backdating_results
            else None,
            style=style,
            resolved=p,
        )

        if self.placebo_results and (self.n_treated_units == 1):
            self._plot_placebo_results(
                weights_key=KEY_UNIT_WEIGHTS,
                date_cadence=date_cadence,
                outcome_label=p["outcome_label"],
                date_label=p["date_label"],
                treatment_date_label=p["treatment_date_label"],
                treated_label=p["treated_label"],
                rolling_window=rolling_window,
                show_figures=show_figures,
                save_figures=save_figures,
                file_path=file_path,
                width=width,
                height=height,
                date_tick=p["date_tick"],
                date_tickformat=p["date_tickformat"],
                universal_font_size=universal_font_size,
                style=style,
                resolved=p,
                decimals=decimals,
            )

        if show_weighted_donor_trends:
            # `df_donor=None` -> the raw donor panel stashed at fit.
            self.plot_raw_trends_of_weighted_units(
                outcome_label=p["outcome_label"],
                date_label=p["date_label"],
                treatment_date_label=p["treatment_date_label"],
                treated_label=p["treated_label"],
                show_figure=show_figures,
                save_figure=save_figures,
                file_path=file_path,
                width=width,
                height=height,
                date_cadence=date_cadence,
                date_tickformat=p["date_tickformat"],
                universal_font_size=universal_font_size,
                decimals=decimals,
                style=style,
                labels=p["labels"],
            )

    def plot_raw_trends_of_weighted_units(
        self,
        df_donor: pd.DataFrame | None = None,
        top_n_units: int = 5,
        include_intercept: bool = True,
        outcome_label: str | None = None,
        date_label: str | None = None,
        treatment_date_label: str | None = None,
        treated_label: str | None = None,
        show_figure: bool = True,
        save_figure: bool = False,
        file_path: str | None = None,
        width: int = 1000,
        height: int = 600,
        date_cadence: str = "Day",
        date_tick: str | None = None,
        date_tickformat: str | None = None,
        universal_font_size: int = 13,
        decimals: int | None = None,
        style: PlotStyle = "classic",
        labels: Mapping[str, str] | None = None,
    ) -> None:
        """Plots the raw outcomes of the top weighted donors and the treated mean.

        Prints a notice and returns if the model is not fitted.

        Args:
            df_donor: Long donor panel to plot; defaults to the fitted donors.
            top_n_units: Number of donors plotted, by descending weight; donors
                with weight at or below 1e-4 are skipped.
            include_intercept: Also plot the intercept as a dashed level.
            outcome_label: Outcome axis label, shown as given; defaults to
                `outcome_var` with underscores as spaces, each word capitalized.
            date_label: Date axis label, shown as given; defaults to `date_var`
                the same way.
            treatment_date_label: Treatment-date marker label, shown as given;
                classic defaults to "Treatment Date", GeoLift draws none.
            treated_label: Treated label, shown as given; defaults as in `plot`.
            show_figure: Display the figure.
            save_figure: Save the figure as a PNG file.
            file_path: Directory for the saved figure; defaults to a dated
                `scm_output_` folder in the working directory.
            width: Figure width in pixels.
            height: Figure height in pixels.
            date_cadence: "Year", "Month", "Week" or "Day".
            date_tick: Plotly `dtick` of the date axis; None picks the spacing
                from the plotted dates.
            date_tickformat: strftime format of date ticks; None picks it from the
                plotted dates.
            universal_font_size: Font size of all text.
            decimals: Precision of the weight labels; defaults to the model's
                `decimals`.
            style: "classic" (the default) or "geolift", the GeoLift look.
            labels: Wording overrides for this call, keyed like
                `utils.plot_text.LABELS`; unknown keys raise.
        """
        if KEY_OBSERVED not in self.main_results:
            warn_caller(
                "The model is not fitted, so nothing was plotted; call fit() first."
            )
            vprint("SDIDModel is not estimated. Run fit() first.")
            return
        # `df_donor` defaults to the raw donor panel reconstructed from the
        # stored long frame (no fit-time copy), so callers (and
        # `plot(show_weighted_donor_trends=True)`) get this for free.
        if df_donor is None:
            df_donor = self._donor_long_for_plot()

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

        self._plot_raw_trends_of_weighted_units(
            df_donor=df_donor,
            top_n_units=top_n_units,
            include_intercept=include_intercept,
            outcome_label=p["outcome_label"],
            date_label=p["date_label"],
            treatment_date_label=p["treatment_date_label"],
            treated_label=p["treated_label"],
            show_figure=show_figure,
            save_figure=save_figure,
            file_path=file_path,
            width=width,
            height=height,
            date_tick=p["date_tick"],
            date_tickformat=p["date_tickformat"],
            universal_font_size=universal_font_size,
            # decimals=None (standalone) -> model table precision; plot() passes its own.
            decimals=decimals if decimals is not None else self.decimals,
            style=resolve_plot_config(None, style=style)["style"],
            resolved=p,
        )
