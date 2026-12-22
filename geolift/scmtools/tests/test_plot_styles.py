# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""`plot(style=...)`: every model draws through `utils/plots_geolift.py` under
`style="geolift"`, and an unknown style raises."""

import re
from functools import partial
from typing import Any, cast
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd
import plotly.graph_objects as go

from ..configs import (
    PlotConfig,
    PlotStyle,
    resolve_plot_config,
    StaggeredCells,
    StaggeredStudyConfig,
    StudyConfig,
)
from ..methods.asc_model import ASCModel
from ..methods.did_model import DIDModel
from ..methods.gsdid_model import GSDIDModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..methods.staggered_did_model import StaggeredDIDModel
from ..methods.staggered_sdid_model import StaggeredSDIDModel
from ..utils import plot_text, plots, plots_geolift
from ..utils.constants import (
    AVERAGE_EFFECT,
    COL_LOWER,
    COL_POINT_EST,
    COL_UNIT,
    COL_UPPER,
    COL_WEIGHT,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    RELATIVE_EFFECT,
    TREATED_COL,
)
from ..utils.main import REPORT_LOGGER_NAME, today

_START = pd.Timestamp("2024-01-01")
_TREATMENT_DS = cast(pd.Timestamp, _START + pd.Timedelta(days=10))


def _panel(
    adoption_days: list[int], n_donors: int = 6, n_days: int = 20
) -> pd.DataFrame:
    """Positive outcomes for treated units adopting on the given days and
    never-treated donors, with a +3 effect after adoption."""
    rng = np.random.RandomState(0)
    rows = []
    days = [*adoption_days, *[None] * n_donors]
    for i, day in enumerate(days):
        adoption = None if day is None else _START + pd.Timedelta(days=day)
        for t in range(n_days):
            effect = 3.0 if day is not None and t >= day else 0.0
            rows.append(
                {
                    "unit": f"u{i:02d}",
                    "ds": _START + pd.Timedelta(days=t),
                    "y": 100.0 + 5.0 * i + 0.5 * t + rng.normal(0, 1) + effect,
                    "treated": int(day is not None),
                    "adoption": adoption,
                }
            )
    return pd.DataFrame(rows)


def _study(n_treated: int, aggregation_method: str | None = None) -> StudyConfig:
    return StudyConfig(
        panel=_panel([10] * n_treated).drop(columns="adoption"),
        outcome_var="y",
        unit_id_var="unit",
        date_var="ds",
        treatment_var="treated",
        treatment_ds=_TREATMENT_DS,
        aggregation_method=aggregation_method,
    )


def _staggered_study() -> StaggeredStudyConfig:
    return StaggeredStudyConfig(
        panel=_panel([8, 8, 12]).drop(columns="treated"),
        outcome_var="y",
        unit_id_var="unit",
        date_var="ds",
        treatment_ds_var="adoption",
    )


class GeoLiftStyleRenderTest(TestCase):
    """Each model's `plot(style="geolift")` draws through the GeoLift module."""

    def _assert_geolift_draws(
        self, model: SCModel | SDIDModel | DIDModel | StaggeredDIDModel
    ) -> None:
        with patch.object(plots_geolift, "_emit", wraps=plots_geolift._emit) as emit:
            model.plot(style="geolift", show_figures=False, save_figures=False)
        self.assertTrue(emit.called)

    def test_sc(self) -> None:
        self._assert_geolift_draws(SCModel(verbose=False).fit(study=_study(1)))

    def test_sdid(self) -> None:
        self._assert_geolift_draws(
            SDIDModel(verbose=False, inference=[]).fit(study=_study(2))
        )

    def test_did(self) -> None:
        self._assert_geolift_draws(DIDModel(verbose=False).fit(study=_study(2)))

    def test_staggered_did(self) -> None:
        model = StaggeredDIDModel(verbose=False, bootstrap_iterations=5)
        self._assert_geolift_draws(model.fit(study=_staggered_study()))

    def test_staggered_sdid(self) -> None:
        model = StaggeredSDIDModel(
            cv_for_regularization=False,
            use_time_weights=False,
            verbose=False,
            inference=[],
        )
        study = _staggered_study()
        model.fit(study=study, cells=StaggeredCells.common_pool(study=study))
        with patch.object(plots_geolift, "_emit", wraps=plots_geolift._emit) as emit:
            model.plot(config=PlotConfig(style="geolift"), show_figures=False)
        self.assertTrue(emit.called)

    def test_unknown_style_raises_naming_both_styles(self) -> None:
        with self.assertRaisesRegex(ValueError, "classic.*geolift.*'fancy'"):
            resolve_plot_config(None, style="fancy")
        model = SCModel(verbose=False).fit(study=_study(1))
        with self.assertRaisesRegex(ValueError, "`style` must be one of"):
            # pyrefly: ignore [bad-argument-type]
            model.plot(style="fancy", show_figures=False)
        with self.assertRaisesRegex(ValueError, "`style` must be one of"):
            # pyrefly: ignore [bad-argument-type]
            model.plot_raw_trends_of_weighted_units(style="fancy", show_figure=False)


class QuietPlotTest(TestCase):
    """`plot` prints its section headers only when the model is verbose."""

    def test_a_quiet_model_plots_without_printing(self) -> None:
        for name, model in (
            ("SC", SCModel(verbose=False).fit(study=_study(1))),
            ("SDID", SDIDModel(verbose=False, inference=[]).fit(study=_study(2))),
            ("DID", DIDModel(verbose=False).fit(study=_study(2))),
            (
                "StaggeredDID",
                StaggeredDIDModel(verbose=False, bootstrap_iterations=5).fit(
                    study=_staggered_study()
                ),
            ),
        ):
            with (
                self.subTest(model=name),
                self.assertNoLogs(REPORT_LOGGER_NAME, "INFO"),
            ):
                model.plot(show_figures=False, save_figures=False)

    def test_a_verbose_model_prints_the_section_headers(self) -> None:
        model = SCModel(verbose=False).fit(study=_study(1))
        model.verbose = True
        with self.assertLogs(REPORT_LOGGER_NAME, "INFO") as logs:
            model.plot(show_figures=False, save_figures=False)
        self.assertIn("MAIN RESULTS...", "\n".join(logs.output))


class CumulativeCaptionTest(TestCase):
    """The GeoLift cumulative caption ends with the fit's reported relative effect."""

    def _caption_relative(self, model: SCModel | SDIDModel) -> str:
        results = model.main_results
        figures = plots_geolift.plot_observed_v_counterfactual(
            observed=results[KEY_OBSERVED],
            predicted_counterfactual=results[KEY_PREDICTED],
            treatment_ds=model.treatment_ds,
            date_cadence="Day",
            method="test",
            print_effects=True,
            estimated_effects=results[KEY_ESTIMATED_EFFECTS],
            show_figure=False,
        )
        caption = next(
            str(a.text)
            for a in figures[1].layout.annotations
            if "Total " in str(a.text)
        )
        match = re.search(r"→ ([+-]\d+\.\d\d%) of Counterfactual Mean", caption)
        assert match is not None, caption
        return match.group(1)

    def test_single_treated_asc(self) -> None:
        model = ASCModel(verbose=False).fit(study=_study(1))
        self.assertEqual(
            self._caption_relative(model), f"{model.result().relative_att:+.2%}"
        )

    def test_multi_treated_gsdid(self) -> None:
        model = GSDIDModel(verbose=False, inference=[]).fit(study=_study(3))
        self.assertEqual(
            self._caption_relative(model), f"{model.result().relative_att:+.2%}"
        )


class HeadlineTest(TestCase):
    """In both styles the title carries the relative effect with its interval when
    defined, else the average effect, and the subtitle never repeats its number."""

    def _title(self, relative: float, cis: pd.DataFrame | None, module: Any) -> str:
        dates = pd.date_range(_START, periods=20, freq="D")
        observed = pd.DataFrame({TREATED_COL: np.linspace(1.0, 2.0, 20)}, index=dates)
        effects = pd.DataFrame(
            {TREATED_COL: [0.25, relative]},
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        )
        with patch.object(go.Figure, "show", autospec=True) as show:
            module.plot_observed_v_counterfactual(
                observed=observed,
                predicted_counterfactual=observed - 0.25,
                treatment_ds=_TREATMENT_DS,
                date_cadence="Day",
                method="SC on 1 Treated Unit & 6 Donor Units · No Covariates",
                print_effects=True,
                estimated_effects=effects,
                estimated_effects_cis=cis,
                confidence_level=0.9,
                show_pointwise_effects=False,
            )
        return str(show.call_args.args[0].layout.title.text)

    def _titles(self, relative: float, cis: pd.DataFrame | None) -> list[str]:
        return [self._title(relative, cis, m) for m in (plots, plots_geolift)]

    def _cis(self, relative_bound: float) -> pd.DataFrame:
        return pd.DataFrame(
            {
                "90% CI (Lower)": [-0.10, relative_bound],
                "90% CI (Upper)": [0.40, 0.30],
            },
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        )

    def test_relative_effect_with_interval(self) -> None:
        for title in self._titles(0.2, self._cis(0.05)):
            self.assertIn("<b>SC: +20.00% · 90% CI [+5.00%, +30.00%]</b>", title)
            self.assertIn(
                "Average Effect: +0.25 per Day · 90% CI [−0.10, +0.40]", title
            )
            self.assertIn("1 Treated Unit & 6 Donor Units · No Covariates", title)
            self.assertNotIn("Relative Effect", title)

    def test_undefined_relative_effect_shows_level_effect(self) -> None:
        for title in self._titles(np.nan, self._cis(np.nan)):
            self.assertIn("SC: +0.25 per Day · 90% CI [−0.10, +0.40]</b>", title)
            self.assertNotIn("Average Effect", title)
            self.assertNotIn("nan", title)

    def test_undefined_relative_bound_shows_level_effect(self) -> None:
        for title in self._titles(0.2, self._cis(np.nan)):
            self.assertIn("SC: +0.25 per Day · 90% CI [−0.10, +0.40]</b>", title)

    def test_no_interval(self) -> None:
        for title in self._titles(0.2, None):
            self.assertIn("SC: +20.00%</b>", title)
            self.assertIn("Average Effect: +0.25 per Day", title)
        for title in self._titles(np.nan, None):
            self.assertIn("SC: +0.25 per Day</b>", title)
            self.assertNotIn("nan", title)

    def test_one_sided_interval_uses_infinity_sign(self) -> None:
        cis = pd.DataFrame(
            {
                "90% one-sided CI (Lower)": [0.10, 0.05],
                "90% one-sided CI (Upper)": [np.inf, np.inf],
            },
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        )
        for title in self._titles(0.2, cis):
            self.assertIn("90% One-Sided CI [+5.00%, +∞)", title)
            self.assertNotIn("inf", title)


class TitleCaseTest(TestCase):
    """GeoLift figure titles use title case for the library's own wording."""

    def test_titles_without_effects(self) -> None:
        dates = pd.date_range(_START, periods=20, freq="D")
        observed = pd.DataFrame({TREATED_COL: np.linspace(1.0, 2.0, 20)}, index=dates)
        figures = plots_geolift.plot_observed_v_counterfactual(
            observed=observed,
            predicted_counterfactual=observed - 0.25,
            treatment_ds=_TREATMENT_DS,
            date_cadence="Day",
            method="SC on 1 Treated Unit",
            show_figure=False,
        )
        heads = [str(f.layout.title.text).split("<br>")[0] for f in figures]
        self.assertEqual(
            heads,
            [
                "<b>SC: Observed vs Counterfactual</b>",
                "<b>SC: Gap and Cumulative Effect</b>",
            ],
        )


_METHOD = "ASDiD on 2 Treated Units & 23 Donor Units (No Covariates)"


class MethodSubtitleTest(TestCase):
    """A library-written title already names the short method, so the subtitle drops
    it; a caller's title and subtitle are drawn as given."""

    def _fit_titles(
        self, method: str, title: str | None = None, subtitle: str | None = None
    ) -> list[str]:
        dates = pd.date_range(_START, periods=20, freq="D")
        observed = pd.DataFrame({TREATED_COL: np.linspace(1.0, 2.0, 20)}, index=dates)
        figures = plots_geolift.plot_observed_v_counterfactual(
            observed=observed,
            predicted_counterfactual=observed - 0.25,
            treatment_ds=_TREATMENT_DS,
            date_cadence="Day",
            method=method,
            show_figure=False,
            title=title,
            subtitle=subtitle,
        )
        return [str(f.layout.title.text) for f in figures]

    def _event_study_title(
        self, method: str, title: str | None = None, subtitle: str | None = None
    ) -> str:
        effects = pd.DataFrame(
            {
                COL_POINT_EST: [0.1, 0.2],
                COL_LOWER: [np.nan] * 2,
                COL_UPPER: [np.nan] * 2,
            },
            index=pd.Index([-1, 0]),
        )
        figure = plots_geolift.plot_event_study_results(
            effects=effects,
            treatment_ds=0,
            method=method,
            show_figure=False,
            title=title,
            subtitle=subtitle,
        )[0]
        return str(figure.layout.title.text)

    def test_library_title_drops_the_method_from_the_subtitle(self) -> None:
        for title in [*self._fit_titles(_METHOD), self._event_study_title(_METHOD)]:
            self.assertIn("<b>ASDiD", title)
            self.assertIn("2 Treated Units & 23 Donor Units (No Covariates)", title)
            self.assertNotIn("ASDiD on", title)

    def test_caller_title_keeps_the_full_subtitle(self) -> None:
        for title in [
            *self._fit_titles(_METHOD, "2024 Cohort", _METHOD),
            self._event_study_title(_METHOD, "2024 Cohort", _METHOD),
        ]:
            self.assertIn("ASDiD on 2 Treated Units", title)

    def test_method_without_on_is_unchanged(self) -> None:
        self.assertIn(
            "Staggered SDID",
            self._event_study_title("Staggered SDID").split("<br>", 1)[1],
        )


class GapAndMeansTest(TestCase):
    """The gap figure's panel titles, its caption wording, the estimate-type prefix
    and the pre/post-treatment mean lines of the GeoLift style."""

    def _figures(self, estimates_type: str = "") -> list[go.Figure]:
        dates = pd.date_range(_START, periods=20, freq="D")
        observed = pd.DataFrame({TREATED_COL: np.linspace(1.0, 2.0, 20)}, index=dates)
        effects = pd.DataFrame(
            {TREATED_COL: [0.25, 0.2]},
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        )
        return plots_geolift.plot_observed_v_counterfactual(
            observed=observed,
            predicted_counterfactual=observed - 0.25,
            treatment_ds=_TREATMENT_DS,
            date_cadence="Day",
            method="SC on 1 Treated Unit",
            outcome_label="Revenue",
            print_effects=True,
            estimated_effects=effects,
            estimates_type=estimates_type,
            show_figure=False,
        )

    def test_panel_titles_carry_units_and_share_one_x_position(self) -> None:
        gap = self._figures()[1]
        titles = [a for a in gap.layout.annotations if a.textangle == -90]
        self.assertEqual(
            [a.text for a in titles],
            [
                f"{plots_geolift.LABELS['gap_axis']}<br>in Revenue",
                f"{plots_geolift.LABELS['cumulative_axis']}<br>in Revenue",
            ],
        )
        # Each title's longest line fits its panel's height at the default size.
        layout = gap.layout
        plot_px = layout.height - layout.margin.t - layout.margin.b
        for title, axis in zip(titles, (layout.yaxis, layout.yaxis2)):
            longest = max(
                len(re.sub(r"<[^>]+>", "", line)) for line in title.text.split("<br>")
            )
            panel_px = plot_px * (axis.domain[1] - axis.domain[0])
            self.assertLessEqual(
                longest * plots_geolift._GLYPH_W_FRAC * title.font.size, panel_px
            )
        self.assertEqual(len({(a.x, a.xref, a.xshift, a.xanchor) for a in titles}), 1)
        self.assertEqual(gap.layout.xaxis.domain, gap.layout.xaxis2.domain)

    def test_caption_and_prefix_are_capitalized(self) -> None:
        caption = next(
            str(a.text)
            for a in self._figures()[1].layout.annotations
            if "Total " in str(a.text)
        )
        self.assertEqual(
            caption,
            "Total +2.50 Over 10 Days → Average +0.25 per Day → +16.52% of "
            "Counterfactual Mean 1.51",
        )
        head = str(self._figures("placebo")[0].layout.title.text)
        self.assertTrue(head.startswith("<b>Placebo · SC: +20.00%"), head)

    def test_backdating_window_labels(self) -> None:
        texts = [str(a.text) for a in self._figures("backdating")[0].layout.annotations]
        self.assertIn("Fit Window", texts)
        self.assertIn("Backdated Window", texts)
        self.assertNotIn("Pre-Treatment", texts)

    def _mean_marks(self, fig: go.Figure) -> tuple[list, list]:
        ticks = [s for s in fig.layout.shapes if s.xref == "x domain" and s.x0 >= 1]
        labels = [a for a in fig.layout.annotations if "Treatment Mean" in str(a.text)]
        return ticks, labels

    def test_period_means_are_labelled_ticks_past_the_right_edge(self) -> None:
        for estimates_type in ("", "backdating"):
            fig = self._figures(estimates_type)[0]
            ticks, labels = self._mean_marks(fig)
            self.assertEqual([round(s.y0, 2) for s in ticks], [1.24, 1.76])
            self.assertEqual(
                [s for s in fig.layout.shapes if s.y0 == s.y1 and s not in ticks], []
            )
            self.assertTrue(all(a.xref == "x domain" and a.x > 1 for a in labels))
            self.assertEqual([a.y for a in labels], [s.y0 for s in ticks])
            # The lower (pre) mean's label hangs below its tick, the higher above.
            self.assertEqual(
                [(a.text.split("<br>")[-1], a.yanchor) for a in labels],
                [("<b>1.24</b>", "top"), ("<b>1.76</b>", "bottom")],
            )
            self.assertIn("Pre-Treatment Mean", labels[0].text)

    def test_equal_means_put_pre_above(self) -> None:
        dates = pd.date_range(_START, periods=20, freq="D")
        observed = pd.DataFrame({TREATED_COL: np.ones(20)}, index=dates)
        fig = plots_geolift.plot_observed_v_counterfactual(
            observed=observed,
            predicted_counterfactual=observed - 0.25,
            treatment_ds=_TREATMENT_DS,
            date_cadence="Day",
            method="SC on 1 Treated Unit",
            show_figure=False,
        )[0]
        _, labels = self._mean_marks(fig)
        self.assertEqual([a.yanchor for a in labels], ["bottom", "top"])
        self.assertIn("Pre-Treatment Mean", labels[0].text)


class AxisTitleTest(TestCase):
    """A defaulted outcome or date label is the column name with underscores as
    spaces and each word capitalized, in both styles; a caller's label is kept as
    given."""

    def test_default_and_explicit_labels(self) -> None:
        panel = (
            _panel([10])
            .drop(columns="adoption")
            .rename(columns={"y": "num_conversions", "ds": "report_date"})
        )
        model = SCModel(verbose=False).fit(
            study=StudyConfig(
                panel=panel,
                outcome_var="num_conversions",
                unit_id_var="unit",
                date_var="report_date",
                treatment_var="treated",
                treatment_ds=_TREATMENT_DS,
            )
        )

        def labels(
            outcome_label: str | None = None, date_label: str | None = None
        ) -> tuple[str, str]:
            p = model._resolve_plot_args(
                outcome_label=outcome_label, date_label=date_label
            )
            return p["outcome_label"], p["date_label"]

        self.assertEqual(labels(), ("Num Conversions", "Report Date"))
        self.assertEqual(
            labels(outcome_label="conversions", date_label="day"),
            ("conversions", "day"),
        )

    def test_column_label(self) -> None:
        for column, label in {
            "num_conversions": "Num Conversions",
            "GMV_USD": "GMV USD",
            "number_of_orders": "Number of Orders",
            "revenueUSD": "RevenueUSD",
            "gmv": "Gmv",
            "ds": "Ds",
        }.items():
            self.assertEqual(plot_text.column_label(column), label)


class CallerLabelTest(TestCase):
    """A label the caller passes is drawn exactly as given in both styles; only a
    label the caller left out gets the style's default."""

    _LABELS = {
        "outcome_label": "conversions (k)",
        "date_label": "report day",
        "treatment_date_label": "go dark",
        "treated_label": "holdout geo",
    }

    def _main_call(
        self, style: PlotStyle, labels: dict[str, str] | None = None
    ) -> dict[str, object]:
        labels = labels or {}
        model = SCModel(verbose=False).fit(study=_study(1))
        module = plots_geolift if style == "geolift" else plots
        with patch.object(module, "plot_observed_v_counterfactual") as draw:
            model.plot(
                style=style,
                show_figures=False,
                show_weighted_donor_trends=False,
                outcome_label=labels.get("outcome_label"),
                date_label=labels.get("date_label"),
                treatment_date_label=labels.get("treatment_date_label"),
                treated_label=labels.get("treated_label"),
            )
        return dict(draw.call_args_list[0].kwargs)

    def test_passed_labels_are_verbatim(self) -> None:
        for style in ("geolift", "classic"):
            with self.subTest(style=style):
                kwargs = self._main_call(style, self._LABELS)
                self.assertEqual({k: kwargs[k] for k in self._LABELS}, self._LABELS)

    def test_default_treated_text_and_saved_names(self) -> None:
        """The default text follows the treated units and their aggregation in both
        styles; classic saved names stay as they always were, GeoLift's read
        `treated`, and a passed label keeps its letters and digits."""
        for n, aggregation, text, classic, event in (
            (1, None, "Treated Unit", "treated_unit", "treated_unit"),
            (2, None, "Treated Units (Mean)", "mean_of_treated_units", "treated_units"),
            (2, "mean", "Treated Units (Mean)", "treated_unit", "treated_unit"),
            (2, "sum", "Treated Units (Sum)", "treated_unit", "treated_unit"),
        ):
            with self.subTest(n=n, aggregation=aggregation):
                name = partial(plot_text.treated_name, None, None, n_treated=n)
                self.assertEqual(
                    name("classic", aggregation=aggregation), (text, classic)
                )
                self.assertEqual(
                    name("classic", aggregation=aggregation, several="treated_units"),
                    (text, event),
                )
                self.assertEqual(
                    name("geolift", aggregation=aggregation), (text, "treated")
                )
        self.assertEqual(
            plot_text.treated_name("Holdout Geos (Mean)", None, "classic"),
            ("Holdout Geos (Mean)", "holdout_geos_mean"),
        )
        self.assertEqual(plot_text.file_slug("Holdout A/B"), "holdout_a_b")

    def test_models_save_under_their_default_names(self) -> None:
        day = today()
        no_trends: dict[str, Any] = {"show_weighted_donor_trends": False}
        cases: list[tuple[SDIDModel | DIDModel, PlotStyle, dict[str, Any], str]] = [
            (
                SDIDModel(verbose=False, inference=[]),
                "classic",
                no_trends,
                "mean_of_treated_units_main",
            ),
            (
                DIDModel(verbose=False, do_backdating=False),
                "classic",
                {},
                "treated_units_placebo",
            ),
            (
                SDIDModel(verbose=False, inference=[]),
                "geolift",
                no_trends,
                "treated_main",
            ),
        ]
        for model, style, kwargs, first in cases:
            module = plots_geolift if style == "geolift" else plots
            with (
                self.subTest(model=type(model).__name__, style=style),
                patch.object(module, "save_plot_as_png") as save,
            ):
                model.fit(study=_study(2)).plot(
                    style=style, show_figures=False, save_figures=True, **kwargs
                )
                self.assertEqual(save.call_args_list[0].args[1], f"{first}_{day}.png")

    def test_an_aggregated_fit_counts_its_collapsed_units(self) -> None:
        model = SCModel(verbose=False).fit(study=_study(2, "sum"))
        self.assertEqual(
            model._method_line(),
            "SC on 2 Treated Units (Sum) & 6 Donor Units · No Covariates",
        )
        with patch.object(plots, "plot_observed_v_counterfactual") as draw:
            model.plot(show_figures=False, show_weighted_donor_trends=False)
        kwargs = draw.call_args_list[0].kwargs
        self.assertEqual(
            [
                kwargs[k]
                for k in ("treated_label", "n_treated_units", "aggregation_method")
            ],
            [None, 2, "sum"],
        )
        native = SDIDModel(verbose=False, inference=[]).fit(study=_study(2))
        self.assertEqual(
            native._method_line(),
            "SDID on 2 Treated Units & 6 Donor Units · No Covariates",
        )

    def test_staggered_did_marks_adoption_in_the_classic_style(self) -> None:
        model = StaggeredDIDModel(verbose=False, bootstrap_iterations=5)
        model.fit(study=_staggered_study())
        for style, expected in (("classic", "Adoption"), ("geolift", None)):
            module = plots_geolift if style == "geolift" else plots
            with patch.object(module, "plot_event_study_results") as draw:
                model.plot(style=style, show_figures=False)
            self.assertEqual(draw.call_args.kwargs["treatment_date_label"], expected)

    def test_treatment_date_label(self) -> None:
        """Only the GeoLift look skips an unpassed treatment-date label; a passed
        one, even the library's own text, is drawn."""

        def texts(module: Any, treatment_date_label: str | None = None) -> str:
            dates = pd.date_range(_START, periods=20, freq="D")
            observed = pd.DataFrame(
                {TREATED_COL: np.linspace(1.0, 2.0, 20)}, index=dates
            )
            fig = module.plot_observed_v_counterfactual(
                observed=observed,
                predicted_counterfactual=observed - 0.25,
                treatment_ds=_TREATMENT_DS,
                date_cadence="Day",
                method="SC on 1 Treated Unit",
                show_figure=False,
                treatment_date_label=treatment_date_label,
            )[0]
            return " ".join(str(a.text) for a in fig.layout.annotations)

        self.assertNotIn("Treatment Date", texts(plots_geolift))
        self.assertIn("Treatment Date", texts(plots_geolift, "Treatment Date"))
        self.assertIn("Treatment Date", texts(plots))
        self.assertIn("go dark", texts(plots, "go dark"))
        for style in ("geolift", "classic"):
            self.assertIsNone(self._main_call(style)["treatment_date_label"])

    def test_caller_title_and_subtitle_are_verbatim(self) -> None:
        dates = pd.date_range(_START, periods=20, freq="D")
        observed = pd.DataFrame({TREATED_COL: np.linspace(1.0, 2.0, 20)}, index=dates)
        for module in (plots, plots_geolift):
            fig = module.plot_observed_v_counterfactual(
                observed=observed,
                predicted_counterfactual=observed - 0.25,
                treatment_ds=_TREATMENT_DS,
                date_cadence="Day",
                method="SC on 1 Treated Unit",
                show_figure=False,
                title="my TITLE",
                subtitle="a subtitle",
            )[0]
            text = str(fig.layout.title.text)
            self.assertIn("<b>my TITLE</b>", text)
            self.assertIn("a subtitle", text)


class LabelsOverrideTest(TestCase):
    """`labels=` renames wording for one call in both styles, leaves the next call
    alone, and rejects unknown keys."""

    def _title(self, module: Any, labels: dict[str, str] | None) -> str:
        dates = pd.date_range(_START, periods=20, freq="D")
        observed = pd.DataFrame({TREATED_COL: np.linspace(1.0, 2.0, 20)}, index=dates)
        fig = module.plot_observed_v_counterfactual(
            observed=observed,
            predicted_counterfactual=observed - 0.25,
            treatment_ds=_TREATMENT_DS,
            date_cadence="Day",
            method="SC on 1 Treated Unit",
            show_figure=False,
            labels=labels,
        )[0]
        return str(fig.layout.title.text) + " ".join(t.name or "" for t in fig.data)

    def test_override_applies_to_one_call(self) -> None:
        for module in (plots, plots_geolift):
            overridden = self._title(module, {"counterfactual": "Synthetic Control"})
            self.assertIn("Observed vs Synthetic Control", overridden)
            self.assertIn("Observed vs Counterfactual", self._title(module, None))
            with self.assertRaisesRegex(KeyError, "unknown label keys"):
                self._title(module, {"not_a_key": "x"})

    def test_model_plot_counts_with_passed_nouns(self) -> None:
        model = SDIDModel(verbose=False, inference=[]).fit(study=_study(2))
        geo = {"treated_units": "Holdout Geos", "donor_units": "Donor Geos"}
        with patch.object(plots, "plot_observed_v_counterfactual") as draw:
            model.plot(show_figures=False, show_weighted_donor_trends=False, labels=geo)
        kwargs = draw.call_args_list[0].kwargs
        self.assertEqual(
            kwargs["method"], "SDID on 2 Holdout Geos & 6 Donor Geos · No Covariates"
        )
        self.assertEqual(kwargs["labels"], geo)
        self.assertEqual(model._method_line()[:24], "SDID on 2 Treated Units ")


class EstimatorLabelTest(TestCase):
    def test_backdating_is_tagged_and_main_is_not(self) -> None:
        dates = pd.date_range(_START, periods=20, freq="D")
        observed = pd.DataFrame({TREATED_COL: np.linspace(1.0, 2.0, 20)}, index=dates)
        for module in (plots, plots_geolift):
            heads = [
                str(
                    module.plot_observed_v_counterfactual(
                        observed=observed,
                        predicted_counterfactual=observed - 0.25,
                        treatment_ds=_TREATMENT_DS,
                        date_cadence="Day",
                        method="SC on 1 Treated Unit",
                        estimates_type=kind,
                        show_figure=False,
                        show_pointwise_effects=False,
                    )[0].layout.title.text
                )
                for kind in ("main", "backdating")
            ]
            self.assertIn("<b>SC: Observed vs Counterfactual</b>", heads[0])
            self.assertIn(
                "<b>Backdating · SC: Observed vs Counterfactual</b>", heads[1]
            )

    def test_a_treated_label_starting_with_treated_is_shown(self) -> None:
        cols = ["x_A", "x_B", "x_C"]
        rng = np.random.RandomState(0)
        dates = pd.date_range(_START, periods=20, freq="D")
        placebo = pd.DataFrame(rng.normal(size=(20, 3)), index=dates, columns=cols)
        observed = pd.DataFrame({TREATED_COL: np.linspace(1.0, 2.0, 20)}, index=dates)
        fig = plots_geolift.plot_placebo_pointwise_effects(
            observed_placebo=placebo,
            predicted_placebo=placebo * 0.9,
            treatment_ds=_TREATMENT_DS,
            date_cadence="Day",
            method="SC on 1 Treated Unit",
            treated_label="Treated Region",
            show_figure=False,
            observed=observed,
            predicted_counterfactual=observed - 0.25,
            decimals=3,
        )[0]
        self.assertIn("SC Placebo Check: Treated Region Ranks", fig.layout.title.text)
        gaps = [t.hovertemplate for t in fig.data if t.yaxis == "y"]
        self.assertEqual(len(gaps), 4)
        self.assertTrue(all("%{y:+,.3f}" in h for h in gaps), gaps)

    def test_spellings(self) -> None:
        self.assertEqual(
            [
                m._estimator_label
                for m in (SDIDModel, StaggeredSDIDModel, DIDModel, StaggeredDIDModel)
            ],
            ["SDID", "Staggered SDID", "DID", "Staggered DID"],
        )


class TimeWeightStripTest(TestCase):
    """Time weights get their own gray strip under the main panel; the gap chart's
    cumulative panel is gray too, and only lower panels are."""

    def _figures(self, weights: bool) -> list[go.Figure]:
        dates = pd.date_range(_START, periods=20, freq="D")
        observed = pd.DataFrame({TREATED_COL: np.linspace(1.0, 2.0, 20)}, index=dates)
        return plots_geolift.plot_observed_v_counterfactual(
            observed=observed,
            predicted_counterfactual=observed - 0.25,
            treatment_ds=_TREATMENT_DS,
            date_cadence="Day",
            method="SDID on 1 Treated Unit",
            date_weights=(
                pd.Series(np.linspace(0.0, 0.2, 20), index=dates) if weights else None
            ),
            show_figure=False,
        )

    def _fills(self, fig: go.Figure) -> list[str]:
        theme = plots_geolift.current_theme()
        return [s.yref for s in fig.layout.shapes if s.fillcolor == theme.lower_panel]

    def test_strip_with_time_weights(self) -> None:
        fig = self._figures(weights=True)[0]
        strip = fig.layout.yaxis2
        self.assertEqual(strip.title.text, plots_geolift.LABELS["time_weights"])
        self.assertEqual(list(strip.ticktext), ["0", "0.20"])
        self.assertAlmostEqual(strip.tickvals[1], 0.2)
        self.assertAlmostEqual(strip.range[1], 0.23)
        self.assertFalse(strip.showgrid)
        theme = plots_geolift.current_theme()
        post = {s.yref for s in fig.layout.shapes if s.fillcolor == theme.post}
        vlines = {
            s.yref for s in fig.layout.shapes if s.type == "line" and s.x0 == s.x1
        }
        self.assertEqual(post, {"y domain", "y2 domain"})
        self.assertEqual(vlines, {"y domain", "y2 domain"})
        self.assertEqual(self._fills(fig), ["y2 domain"])
        self.assertEqual(fig.layout.shapes[0].fillcolor, theme.lower_panel)
        self.assertEqual(fig.layout.xaxis2.title.text, "Date")

    def test_no_strip_without_time_weights(self) -> None:
        fig = self._figures(weights=False)[0]
        self.assertNotIn("yaxis2", fig.layout.to_plotly_json())
        self.assertEqual(self._fills(fig), [])

    def test_gap_chart_fills_only_its_lower_panel(self) -> None:
        self.assertEqual(self._fills(self._figures(weights=False)[1]), ["y2 domain"])


class DonorTrendsRangeTest(TestCase):
    """The donor-trends y-axis fits the highlighted series +/- 8% of their span."""

    def _title_and_range(self, outlier: bool) -> tuple[str, list[float]]:
        dates = pd.date_range(_START, periods=20, freq="D")
        levels = {"A": 1.5, "B": 1.2, "D": 1.5} | ({"C": 10.0} if outlier else {})
        df_donor = pd.DataFrame(
            [{"ds": d, "unit": u, "y": v} for u, v in levels.items() for d in dates]
        )
        fig = plots_geolift.plot_raw_trends_of_weighted_units(
            dweights=pd.DataFrame({COL_UNIT: ["A", "B"], COL_WEIGHT: [0.6, 0.4]}),
            df_donor=df_donor,
            dobserved=pd.DataFrame({"y": np.linspace(1.0, 2.0, 20)}, index=dates),
            normalization_parameters=pd.DataFrame(),
            top_n_units=2,
            include_intercept=False,
            outcome_var="y",
            date_var="ds",
            unit_id_var="unit",
            outcome_label="Y",
            date_label="Date",
            treatment_ds=_TREATMENT_DS,
            show_figure=False,
        )[0]
        return str(fig.layout.title.text), list(fig.layout.yaxis.range)

    def test_range_and_disclosure(self) -> None:
        title, y_range = self._title_and_range(outlier=True)
        self.assertAlmostEqual(y_range[0], 0.92)
        self.assertAlmostEqual(y_range[1], 2.08)
        self.assertIn("Other Donors Faded · 1 of 2 Beyond the Axis", title)

    def test_no_disclosure_when_every_donor_fits(self) -> None:
        title, _ = self._title_and_range(outlier=False)
        self.assertIn("Other Donors Faded", title)
        self.assertNotIn("Beyond the Axis", title)
