# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for `utils.plots`, also run against `utils.plots_geolift`.

`plots.py` is mostly Plotly figure assembly, but it also
holds several pure layout helpers (date-cadence resolution, greedy title
wrapping, treated-label sizing, legend-width estimation) that are trivially
unit-testable. This file covers those directly, plus a pass over every public
`plot_*` function with the renderer and PNG writer mocked (so nothing displays
or hits disk) to exercise figure assembly and the show/save paths, and the
`save_plot_as_png` success/mkdir/error branches.
"""

import os
import re
import tempfile
from types import ModuleType
from typing import Any, Callable, cast
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd
import plotly.graph_objects as go

from ..exceptions import SCMToolsWarning
from ..utils import plot_text, plots, plots_geolift
from ..utils.constants import (
    AVERAGE_EFFECT,
    COL_LOWER,
    COL_NOBS,
    COL_POINT_EST,
    COL_UNIT,
    COL_UPPER,
    COL_WEIGHT,
    RELATIVE_EFFECT,
    TREATED_COL,
)

_DATES = pd.date_range("2024-01-01", periods=10, freq="D")
# `pd.Timestamp(str)` is typed `NaTType | Timestamp`; narrow for the plot
# functions' `treatment_ds: pd.Timestamp` parameter.
_TREATMENT_DS: pd.Timestamp = cast(pd.Timestamp, pd.Timestamp("2024-01-06"))


def _rng(seed: int) -> np.random.RandomState:
    return np.random.RandomState(seed)


class PrepDateTest(TestCase):
    def test_invalid_cadence_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "is not a valid date_cadence"):
            plots.prep_date(date_cadence="fortnight")

    def test_default_ticks_per_cadence(self) -> None:
        self.assertEqual(plots.prep_date("year"), ("M12", "%Y"))
        self.assertEqual(plots.prep_date("month"), ("M6", "%b-%Y"))
        self.assertEqual(plots.prep_date("week"), ("M3", "%b-%Y"))
        self.assertEqual(plots.prep_date("day"), ("M3", "%b-%Y"))

    def test_cadence_is_case_insensitive(self) -> None:
        self.assertEqual(plots.prep_date("Year"), ("M12", "%Y"))

    def test_explicit_overrides_passthrough(self) -> None:
        self.assertEqual(
            plots.prep_date("day", date_tick="M1", date_tickformat="%d"),
            ("M1", "%d"),
        )


class WrapLabelTest(TestCase):
    plots: ModuleType = plots

    def test_short_text_is_not_wrapped(self) -> None:
        self.assertEqual(self.plots._wrap_label("a b c", line_chars=100), "a b c")

    def test_wraps_when_over_budget(self) -> None:
        wrapped = self.plots._wrap_label("aaaa bbbb cccc", line_chars=4)
        self.assertEqual(wrapped, "aaaa<br>bbbb<br>cccc")

    def test_first_line_budget_is_separate(self) -> None:
        wrapped = self.plots._wrap_label("aa bb cc", line_chars=100, first_line_chars=2)
        self.assertTrue(wrapped.startswith("aa<br>"))


class DateTicksTest(TestCase):
    """Without a caller tick or format, spacing follows the span of the plotted dates."""

    def _auto(self, days: int) -> tuple[object, object]:
        dates = pd.date_range("2030-01-01", periods=days + 1, freq="D")
        return plots.date_ticks(dates)

    def test_spacing_follows_the_span(self) -> None:
        self.assertEqual(self._auto(30), (7 * 86_400_000, "%b %d"))
        self.assertEqual(self._auto(137), ("M1", "%b-%Y"))
        self.assertEqual(self._auto(730), ("M3", "%b-%Y"))
        self.assertEqual(self._auto(1825), ("M12", "%Y"))

    def test_caller_values_win(self) -> None:
        dates = pd.date_range("2030-01-01", periods=138, freq="D")
        self.assertEqual(plots.date_ticks(dates, "M6", "%Y"), ("M6", "%Y"))
        self.assertEqual(plots.date_ticks(dates, "M2"), ("M2", "%b-%Y"))
        self.assertEqual(plots.date_ticks(dates, None, "%d %b"), ("M1", "%d %b"))

    def test_non_date_axis_is_unchanged(self) -> None:
        self.assertEqual(plots.date_ticks(pd.Index([-2, -1, 0, 1])), (None, None))


class FigureDateTicksTest(TestCase):
    plots: ModuleType = plots

    def _xaxis(
        self, date_tick: str | None = None, tickformat: str | None = None
    ) -> Any:
        dates = pd.date_range("2030-10-01", periods=138, freq="D")
        frame = pd.DataFrame({TREATED_COL: np.linspace(1.0, 2.0, 138)}, index=dates)
        fig = self.plots.plot_observed_v_counterfactual(
            observed=frame,
            predicted_counterfactual=frame - 0.1,
            treatment_ds=dates[100],
            date_cadence="Day",
            method="SC",
            show_figure=False,
            date_tick=date_tick,
            tickformat=tickformat,
        )[0]
        return fig.layout.xaxis

    def test_a_four_month_daily_panel_gets_monthly_ticks(self) -> None:
        xaxis = self._xaxis()
        self.assertEqual((xaxis.dtick, xaxis.tickformat), ("M1", "%b-%Y"))

    def test_explicit_tick_and_format_win(self) -> None:
        xaxis = self._xaxis(date_tick="M2", tickformat="%Y-%m")
        self.assertEqual((xaxis.dtick, xaxis.tickformat), ("M2", "%Y-%m"))


class RightLegendWidthTest(TestCase):
    plots: ModuleType = plots

    def test_empty_figure_returns_zero(self) -> None:
        self.assertEqual(self.plots._right_legend_width(go.Figure(), 12.0), 0)

    def test_named_traces_return_positive_width(self) -> None:
        fig = go.Figure()
        fig.add_trace(go.Scatter(x=[1], y=[1], name="a-long-legend-entry"))
        self.assertGreater(self.plots._right_legend_width(fig, 12.0), 0)


def _observed() -> pd.DataFrame:
    return pd.DataFrame({TREATED_COL: np.linspace(1.0, 2.0, 10)}, index=_DATES)


def _predicted() -> pd.DataFrame:
    return pd.DataFrame({TREATED_COL: np.linspace(1.1, 1.9, 10)}, index=_DATES)


class PlotObservedVCounterfactualTest(TestCase):
    plots: ModuleType = plots

    def test_with_effects_cis_and_time_weights(self) -> None:
        effects = pd.DataFrame(
            {"Estimate": [0.10, 0.05]},
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        )
        cis = pd.DataFrame(
            {"90% CI (Lower)": [0.01, 0.01], "90% CI (Upper)": [0.20, 0.10]},
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        )
        result = self.plots.plot_observed_v_counterfactual(
            observed=_observed(),
            predicted_counterfactual=_predicted(),
            treatment_ds=_TREATMENT_DS,
            date_cadence="Day",
            method="SDID",
            date_weights=pd.Series(np.linspace(0.0, 0.2, 10), index=_DATES),
            print_effects=True,
            estimated_effects=effects,
            estimated_effects_cis=cis,
            confidence_level=0.9,
            rolling_window=2,
            show_figure=False,
            save_figure=False,
        )
        self.assertEqual(len(result), 2)
        for fig in result:
            self.assertIsInstance(fig, go.Figure)
            self.assertEqual(fig.layout.xaxis.title.font.size, 13)
            self.assertEqual(fig.layout.yaxis.title.font.size, 13)
        self.assertEqual(result[0].layout.yaxis2.title.text, "Time Weights")

    def test_one_sided_annotation_opens_the_bracket(self) -> None:
        """A one-sided fit leaves the untested side at `-inf`. The annotation
        must say `one-sided CI` and open the bracket rather than print an
        infinity inside `[...]` under a plain `CI` heading, and the `(Lower)`
        / `(Upper)` substring routing above must still pick the right column
        out of a `bounded above` label."""
        effects = pd.DataFrame(
            {"Estimate": [-0.10, -0.05]},
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        )
        cis = pd.DataFrame(
            {
                "90% one-sided CI bounded above (Lower)": [-np.inf, -np.inf],
                "90% one-sided CI bounded above (Upper)": [-0.02, -0.01],
            },
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        )
        with patch.object(go.Figure, "show", autospec=True) as show:
            self.plots.plot_observed_v_counterfactual(
                observed=_observed(),
                predicted_counterfactual=_predicted(),
                treatment_ds=_TREATMENT_DS,
                date_cadence="Day",
                method="SDID",
                print_effects=True,
                estimated_effects=effects,
                estimated_effects_cis=cis,
                confidence_level=0.9,
                show_figure=True,
                save_figure=False,
            )
        title = str(show.call_args_list[0][0][0].layout.title.text)
        # `decimals` defaults to 2 here, so the finite side is 2 dp.
        self.assertIn("SDID: −5.00% · 90% One-Sided CI (−∞, −1.00%]", title)
        self.assertIn(
            "Average Effect: −0.10 per Day · 90% One-Sided CI (−∞, −0.02]", title
        )
        self.assertNotIn("inf", title)

    def test_unlocalized_two_sided_bound_is_not_called_one_sided(self) -> None:
        """A two-sided placebo inversion reports `+/-inf` when the rank test
        cannot reject at any `tau0`. That is a failure to localize the bound,
        NOT a one-sided interval, so the heading must stay `90% CI`: inferring
        sidedness from `isinf` alone gets this wrong."""
        effects = pd.DataFrame(
            {"Estimate": [-0.10, -0.05]},
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        )
        cis = pd.DataFrame(
            {
                "90% CI (Lower)": [-np.inf, -np.inf],
                "90% CI (Upper)": [0.20, 0.10],
            },
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        )
        with patch.object(go.Figure, "show", autospec=True) as show:
            self.plots.plot_observed_v_counterfactual(
                observed=_observed(),
                predicted_counterfactual=_predicted(),
                treatment_ds=_TREATMENT_DS,
                date_cadence="Day",
                method="SC",
                print_effects=True,
                estimated_effects=effects,
                estimated_effects_cis=cis,
                confidence_level=0.9,
                show_figure=True,
                save_figure=False,
            )
        title = str(show.call_args[0][0].layout.title.text)
        self.assertIn("90% CI (−∞, ", title)
        self.assertNotIn("one-sided", title.lower())


class SavePlotAsPngTest(TestCase):
    plots: ModuleType = plots

    def test_writes_image_when_dir_exists(self) -> None:
        fig = go.Figure()
        with tempfile.TemporaryDirectory() as tmp:
            with patch.object(go.Figure, "write_image") as write_image:
                self.plots.save_plot_as_png(fig, file_name="out", file_path=tmp)
            write_image.assert_called_once()
            # ".png" suffix appended to a bare name.
            self.assertTrue(write_image.call_args.args[0].endswith("out.png"))

    def test_creates_missing_directory(self) -> None:
        fig = go.Figure()
        with tempfile.TemporaryDirectory() as tmp:
            target = os.path.join(tmp, "nested")
            with patch.object(go.Figure, "write_image"):
                self.plots.save_plot_as_png(fig, file_name="x.png", file_path=target)
            self.assertTrue(os.path.isdir(target))

    def test_swallows_write_errors(self) -> None:
        # A failed render warns rather than raising, so a plotting call never
        # crashes a fit.
        fig = go.Figure()
        with tempfile.TemporaryDirectory() as tmp:
            with (
                patch.object(go.Figure, "write_image", side_effect=Exception("boom")),
                self.assertWarnsRegex(
                    SCMToolsWarning, r"not saved \(Exception: boom\)"
                ),
            ):
                self.plots.save_plot_as_png(fig, file_name="x.png", file_path=tmp)

    def test_default_path_and_name(self) -> None:
        # file_path=None -> get_default_file_path(); file_name=None -> a generated
        # scm_plot_<today>.png name.
        with tempfile.TemporaryDirectory() as tmp:
            with patch.object(self.plots, "get_default_file_path", return_value=tmp):
                with patch.object(go.Figure, "write_image") as write_image:
                    self.plots.save_plot_as_png(go.Figure())
            write_image.assert_called_once()
            self.assertTrue(write_image.call_args.args[0].endswith(".png"))

    def test_swallows_file_not_found(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with (
                patch.object(go.Figure, "write_image", side_effect=FileNotFoundError),
                self.assertWarnsRegex(SCMToolsWarning, "not saved: cannot create"),
            ):
                self.plots.save_plot_as_png(
                    go.Figure(), file_name="x.png", file_path=tmp
                )


class PlotShowSaveBranchesTest(TestCase):
    """Drives the `show_figure=True` / `save_figure=True` branches of every
    `plot_*` function (renderer and writer mocked so nothing displays or hits
    disk), plus the rolling-window and outlier-annotation sub-branches."""

    plots: ModuleType = plots

    def _render_and_save(self, call: Callable[[str], object]) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with (
                patch.object(go.Figure, "show") as show,
                patch.object(go.Figure, "write_image") as write_image,
            ):
                call(tmp)
            # show_figure=True / save_figure=True must both reach the renderer.
            self.assertTrue(show.called)
            self.assertTrue(write_image.called)

    def test_observed_v_counterfactual(self) -> None:
        self._render_and_save(
            lambda tmp: self.plots.plot_observed_v_counterfactual(
                observed=_observed(),
                predicted_counterfactual=_predicted(),
                treatment_ds=_TREATMENT_DS,
                date_cadence="Day",
                method="SC",
                show_figure=True,
                save_figure=True,
                file_path=tmp,
            )
        )

    def test_observed_custom_title_can_suppress_pointwise_effect_plot(self) -> None:
        with patch.object(go.Figure, "show", autospec=True) as show:
            self.plots.plot_observed_v_counterfactual(
                observed=_observed(),
                predicted_counterfactual=_predicted(),
                treatment_ds=_TREATMENT_DS,
                date_cadence="Day",
                method="SDID",
                show_figure=True,
                show_pointwise_effects=False,
                title="Observed and Synthetic Outcomes: 2024 Cohort",
                subtitle="Staggered SDID; 2 treated units",
            )
        self.assertEqual(show.call_count, 1)

    def test_placebo_pointwise_with_rolling_window(self) -> None:
        cols = ["x_A", "x_B"]
        obs = pd.DataFrame(_rng(0).normal(size=(10, 2)), index=_DATES, columns=cols)
        pred = pd.DataFrame(_rng(1).normal(size=(10, 2)), index=_DATES, columns=cols)
        self._render_and_save(
            lambda tmp: self.plots.plot_placebo_pointwise_effects(
                observed_placebo=obs,
                predicted_placebo=pred,
                treatment_ds=_TREATMENT_DS,
                date_cadence="Day",
                method="SC",
                rolling_window=2,
                show_figure=True,
                save_figure=True,
                file_path=tmp,
            )
        )

    def test_event_study(self) -> None:
        effects = pd.DataFrame(
            {
                COL_POINT_EST: np.linspace(-1.0, 1.0, 10),
                COL_LOWER: np.linspace(-2.0, 0.0, 10),
                COL_UPPER: np.linspace(0.0, 2.0, 10),
            },
            index=_DATES,
        )
        self._render_and_save(
            lambda tmp: self.plots.plot_event_study_results(
                effects=effects,
                treatment_ds=_TREATMENT_DS,
                method="DID",
                confidence_level=0.9,
                show_figure=True,
                save_figure=True,
                file_path=tmp,
            )
        )

    def test_event_study_hover_includes_support_when_present(self) -> None:
        effects = pd.DataFrame(
            {
                COL_POINT_EST: [0.1, 0.2],
                COL_LOWER: [np.nan, np.nan],
                COL_UPPER: [np.nan, np.nan],
                COL_NOBS: [12, 8],
            },
            index=pd.Index([-1, 0]),
        )
        with patch.object(go.Figure, "show", autospec=True) as show:
            self.plots.plot_event_study_results(
                effects=effects,
                treatment_ds=0,
                method="Staggered SDID",
                show_figure=True,
            )
        figure = show.call_args.args[0]
        self.assertIn("Observations: 12", figure.data[0].hovertext[0])
        self.assertNotIn("nan", figure.data[0].hovertext[0])

    def test_placebo_estimated_effects_with_outlier(self) -> None:
        donors = [f"x_{c}" for c in "ABCDEFGHIJ"]
        weights = pd.Series(
            [0.5, 0.1, 0.1, 0.05, 0.05, 0.05, 0.04, 0.03, 0.02, 0.01], index=donors
        )
        # Nine identical values + one extreme -> a single >2sd outlier, so the
        # outlier-annotation loop body executes.
        vals = [0.0] * 9 + [10.0]
        estimated_effects = pd.DataFrame(
            [vals], columns=donors, index=pd.Index([AVERAGE_EFFECT])
        )
        self._render_and_save(
            lambda tmp: self.plots.plot_placebo_estimated_effects(
                estimated_effects=estimated_effects,
                weights=weights,
                effects_name=AVERAGE_EFFECT,
                method="SC",
                show_figure=True,
                save_figure=True,
                file_path=tmp,
            )
        )

    def test_raw_trends(self) -> None:
        units = ["A", "B", "C"]
        dweights = pd.DataFrame({COL_UNIT: units, COL_WEIGHT: [0.5, 0.3, 0.2]})
        rng = _rng(0)
        rows = [{"ds": d, "unit": u, "y": rng.normal()} for u in units for d in _DATES]
        df_donor = pd.DataFrame(rows)
        dobserved = pd.DataFrame({"treated_y": np.linspace(1.0, 2.0, 10)}, index=_DATES)
        self._render_and_save(
            lambda tmp: self.plots.plot_raw_trends_of_weighted_units(
                dweights=dweights,
                df_donor=df_donor,
                dobserved=dobserved,
                normalization_parameters=pd.DataFrame(),
                top_n_units=3,
                include_intercept=False,
                outcome_var="y",
                date_var="ds",
                unit_id_var="unit",
                outcome_label="Y",
                date_label="Date",
                treatment_ds=_TREATMENT_DS,
                show_figure=True,
                save_figure=True,
                file_path=tmp,
            )
        )


_DAYS = pd.date_range("2024-01-01", periods=40, freq="D")


class ClassicLabelsTest(TestCase):
    """The classic fit plot places its labels where the drawn data leaves the most
    room, in its own colours, on the soft plot background."""

    def _figures(
        self,
        values: list[float],
        weights: list[float] | None = None,
        treated_at: int = 20,
        rolling_window: int = 1,
    ) -> list[Any]:
        frame = pd.DataFrame({TREATED_COL: values}, index=_DAYS)
        return plots.plot_observed_v_counterfactual(
            observed=frame,
            predicted_counterfactual=frame,
            treatment_ds=_DAYS[treated_at],
            date_cadence="Day",
            method="SC",
            date_weights=None if weights is None else pd.Series(weights, index=_DAYS),
            rolling_window=rolling_window,
            show_figure=False,
        )

    def _figure(self, values: list[float], weights: list[float] | None = None) -> Any:
        return self._figures(values, weights)[0]

    def _spot(self, fig: Any, text: str) -> tuple[object, object]:
        label = next(a for a in fig.layout.annotations if text in a.text)
        return label.xanchor, label.yanchor

    def test_a_mean_label_moves_right_when_the_left_is_crowded(self) -> None:
        pre = [10.0] * 5 + [0.0, 20.0] * 7 + [10.0]
        fig = self._figure(pre + [30.0] * 20)
        self.assertEqual(self._spot(fig, "Pre-Treatment Mean")[0], "right")

    def test_a_mean_label_moves_below_when_above_is_crowded(self) -> None:
        values = [12.0] * 8 + [104 / 12] * 12 + [0.0] * 15 + [12.0] * 5
        fig = self._figure(values)
        self.assertEqual(self._spot(fig, "Pre-Treatment Mean"), ("left", "top"))

    def test_close_means_take_different_spots(self) -> None:
        fig = self._figure([0.0, 20.0] * 10 + [0.4, 20.0] * 10)
        self.assertNotEqual(
            self._spot(fig, "Pre-Treatment Mean"),
            self._spot(fig, "Post-Treatment Mean"),
        )

    def test_the_treatment_date_label_goes_up_when_bars_crowd_the_bottom(self) -> None:
        values = [10.0] + [0.0] * 13 + [9.0] * 13 + [0.0] * 13
        bars = [0.0] * 14 + [0.9] * 13 + [0.0] * 13
        self.assertEqual(
            self._spot(self._figure(values), "Treatment Date")[1], "bottom"
        )
        self.assertEqual(
            self._spot(self._figure(values, bars), "Treatment Date")[1], "top"
        )

    def test_when_every_spot_is_crowded_the_least_covered_wins(self) -> None:
        # Both boxes touch the data; the first is crossed by two long segments,
        # the second only clipped by one short one.
        canvas = plots._Canvas(
            width=100.0,
            height=100.0,
            x_px=lambda v: v,
            y_px=lambda v: v,
            segments=np.array(
                [[0, 0, 40, 40], [0, 40, 40, 0], [60, 35, 65, 40]], dtype=float
            ),
            rects=np.empty((0, 4)),
        )
        boxes = [(0.0, 40.0, 0.0, 40.0), (60.0, 100.0, 0.0, 40.0)]
        self.assertEqual(plots._pick(canvas, boxes, []), 1)

    def test_the_range_keeps_both_means_under_a_rolling_window(self) -> None:
        # Three pre-treatment days are all inside the first window, so the rolled
        # line never reaches the pre-treatment mean.
        fig = self._figures([500.0] * 3 + [10.0] * 37, treated_at=3, rolling_window=7)[
            0
        ]
        low, high = fig.layout.yaxis.range
        means = [s.y0 for s in fig.layout.shapes if s.y0 == s.y1]
        self.assertEqual(sorted(means), [10.0, 500.0])
        self.assertTrue(all(low < m < high for m in means), (low, high))

    def test_a_zero_gap_gets_a_range_to_place_labels_against(self) -> None:
        with np.errstate(all="raise"):
            gap = self._figures([10.0] * 40)[1]
        low, high = gap.layout.yaxis.range
        self.assertLess(low, 0.0)
        self.assertGreater(high, 0.0)
        self.assertIn("Treatment Date", [a.text for a in gap.layout.annotations])

    def test_colours_and_background(self) -> None:
        main, gap = self._figures([12.0] * 20 + [8.0] * 20)
        observed = main.data[0].line.color
        lines = {s.line.color for s in main.layout.shapes}
        labels = {
            a.text.split("</span>")[0].split(">")[-1]: a
            for a in main.layout.annotations
        }
        post, pre = labels["Post-Treatment Mean"], labels["Pre-Treatment Mean"]
        treatment = labels["Treatment Date"]
        self.assertEqual(post.font.color, observed)
        self.assertEqual(len(lines), 3)
        self.assertLessEqual(
            {post.font.color, pre.font.color, treatment.font.color}, lines
        )
        self.assertEqual(
            len({post.font.color, pre.font.color, treatment.font.color}), 3
        )
        self.assertTrue(all(a.bgcolor and not a.showarrow for a in labels.values()))
        event = plots.plot_event_study_results(
            effects=pd.DataFrame(
                {
                    COL_POINT_EST: [0.0, 1.0],
                    COL_LOWER: [-1.0, 0.0],
                    COL_UPPER: [1.0, 2.0],
                },
                index=_DAYS[:2],
            ),
            treatment_ds=_DAYS[1],
            method="DID",
            show_figure=False,
        )[0]
        backgrounds = {
            f.layout.template.layout.plot_bgcolor for f in (main, gap, event)
        }
        self.assertEqual(len(backgrounds), 1)


# The same tests against the GeoLift style, which shares every helper and signature.


class GeoLiftWrapLabelTest(WrapLabelTest):
    plots = plots_geolift


class GeoLiftFigureDateTicksTest(FigureDateTicksTest):
    plots = plots_geolift


class GeoLiftPlotObservedVCounterfactualTest(PlotObservedVCounterfactualTest):
    plots = plots_geolift


class GeoLiftTitleCaseTest(TestCase):
    def test_small_words_stay_lowercase_after_the_first(self) -> None:
        self.assertEqual(
            plot_text.title_case("MEAN OF HOLDOUT GEOS"), "Mean of Holdout Geos"
        )
        self.assertEqual(
            plot_text.title_case("THE PRE-TREATMENT WINDOW"),
            "The Pre-Treatment Window",
        )


class GeoLiftMarginTest(TestCase):
    """The fit plot's right margin holds its mean callouts, the title and legend sit
    above the plot without overlapping, and outlier labels widen the right margin."""

    def test_observed_figures_margins_title_and_legend(self) -> None:
        figures = plots_geolift.plot_observed_v_counterfactual(
            observed=_observed(),
            predicted_counterfactual=_predicted(),
            treatment_ds=_TREATMENT_DS,
            date_cadence="Day",
            method="SDID",
            date_weights=pd.Series(np.linspace(0.0, 0.2, 10), index=_DATES),
            show_figure=False,
        )
        fit = figures[0].layout
        plot_w = fit.width - fit.margin.l - fit.margin.r
        callouts = [a for a in fit.annotations if "Treatment Mean" in str(a.text)]
        self.assertEqual(len(callouts), 2)
        for a in callouts:
            name, value = a.text.split("<br>")
            name_px = float(re.findall(r"font-size:([\d.]+)px", name)[0])
            widest = plots_geolift._GLYPH_W_FRAC * max(
                len(re.sub(r"<[^>]+>", "", name)) * name_px,
                len(re.sub(r"<[^>]+>", "", value)) * a.font.size,
            )
            self.assertLessEqual((a.x - 1) * plot_w + widest, fit.margin.r)
        for lay in (fig.layout for fig in figures):
            # Container px from the top: title block, then legend, then the plot.
            _, *sub = lay.title.text.split("<br>")
            sub_px = [
                float(x) for x in re.findall(r"font-size:([\d.]+)px", lay.title.text)
            ]
            title_px = lay.title.font.size + len(sub) * max(sub_px, default=0.0)
            title_bottom = (1 - lay.title.y) * lay.height + title_px
            legend_top = (1 - lay.legend.y) * lay.height
            self.assertLessEqual(title_bottom, legend_top)
            self.assertLess(legend_top, lay.margin.t)

    def test_right_side_outlier_labels_widen_it(self) -> None:
        donors = [f"x_{c}" for c in "ABCDEFGHIJ"]
        weights = pd.Series(np.linspace(0.5, 0.01, 10), index=donors)
        effects = pd.DataFrame(
            [[0.0] * 9 + [10.0]], columns=donors, index=pd.Index([AVERAGE_EFFECT])
        )
        fig = plots_geolift.plot_placebo_estimated_effects(
            estimated_effects=effects,
            weights=weights,
            effects_name=AVERAGE_EFFECT,
            method="SC",
            show_figure=False,
        )[0]
        self.assertGreater(fig.layout.margin.r, 80)
        self.assertEqual(
            fig.layout.title.text.split("<br>")[0],
            "<b>SC Placebo Average Effects by Donor</b>",
        )


class GeoLiftSavePlotAsPngTest(SavePlotAsPngTest):
    plots = plots_geolift


class GeoLiftPlotShowSaveBranchesTest(PlotShowSaveBranchesTest):
    plots = plots_geolift


class GeoLiftConfidenceLabelTest(TestCase):
    def test_the_effect_heading_shows_the_exact_level(self) -> None:
        effects = pd.DataFrame(
            {"Estimate": [-0.10, -0.05]},
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        )
        cis = pd.DataFrame(
            {"97.5% CI (Lower)": [-0.2, -0.1], "97.5% CI (Upper)": [0.0, 0.0]},
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        )
        with patch.object(go.Figure, "show", autospec=True) as show:
            plots_geolift.plot_observed_v_counterfactual(
                observed=_observed(),
                predicted_counterfactual=_predicted(),
                treatment_ds=_TREATMENT_DS,
                date_cadence="Day",
                method="SC",
                print_effects=True,
                estimated_effects=effects,
                estimated_effects_cis=cis,
                confidence_level=0.975,
                show_figure=True,
                save_figure=False,
            )
        self.assertIn("97.5% CI [", str(show.call_args[0][0].layout.title.text))

    def test_the_event_study_shows_the_exact_level_and_names_its_file(self) -> None:
        effects = pd.DataFrame(
            {
                COL_POINT_EST: np.linspace(-1.0, 1.0, 10),
                COL_LOWER: np.linspace(-2.0, 0.0, 10),
                COL_UPPER: np.linspace(0.0, 2.0, 10),
            },
            index=_DATES,
        )
        with (
            patch.object(go.Figure, "show", autospec=True) as show,
            patch.object(plots_geolift, "save_plot_as_png") as save,
        ):
            plots_geolift.plot_event_study_results(
                effects=effects,
                treatment_ds=_TREATMENT_DS,
                method="DID",
                confidence_level=0.995,
                show_figure=True,
                save_figure=True,
            )
        figure = show.call_args[0][0]
        self.assertIn("(99.5% CI)", str(figure.layout.yaxis.title.text))
        self.assertIn("_event_study_", save.call_args.args[1])
