# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""`plot_power_curve` and `plot_mde_by_test_length` draw what the design reports in
both plot styles, and name what they leave out."""

from __future__ import annotations

import re
from dataclasses import replace
from statistics import NormalDist
from types import ModuleType
from typing import Any, cast
from unittest import mock, TestCase

import numpy as np
import pandas as pd
import plotly.graph_objects as go

from ..configs import PlotStyle
from ..design.design import _mde_or_peak, DesignResult, Detectability, HistoricalWindow
from ..power import MdeResult
from ..power.analysis import _FitSnapshot, PowerAnalysis
from ..power.mde import _critical_value
from ..utils import plot_text, plots, plots_geolift
from ..utils.constants import CITails
from ..utils.main import SCMToolsWarning


def _one_window(
    ci_tails: CITails = "two", relative_se: float = 0.02, target_power: float = 0.8
) -> Detectability:
    analysis = PowerAnalysis(
        status="fitted",
        ci_tails=ci_tails,
        _snapshot=_FitSnapshot(
            att=0.0,
            relative_att=0.0,
            average_se=2.0,
            relative_se=relative_se,
            degrees_of_freedom=20,
            alpha=0.05,
            inference_method="placebo",
            ci_method="clt",
            estimator="SCModel",
            inference_extras={},
            relative_unavailable_reason=None,
        ),
    )
    mde = analysis.mde(power=target_power)
    return Detectability(
        status="estimated",
        target_power=target_power,
        relative_mde=mde.relative_mde,
        relative_status="available",
        ci_tails=ci_tails,
        estimator="SC",
        mde=mde,
        mde_windows_used=1,
    )


_C = _critical_value(0.05, 20)


def _several_windows(windows: int = 4) -> Detectability:
    one = _one_window()
    z = NormalDist().inv_cdf(0.8)
    mde = replace(
        cast(MdeResult, one.mde),
        average_mde=_C * 2.0 + z * 3.0,
        relative_mde=_C * 0.02 + z * 0.03,
    )
    return replace(
        one,
        relative_mde=mde.relative_mde,
        mde=mde,
        mde_windows_used=windows,
        # SEbar = 2.0 / 0.02 and S = RMS = 3.0 / 0.03 with no SE growth.
        mde_window_terms=(
            ("average", 2.0, 3.0, 0.0, 20.0),
            ("relative", 0.02, 0.03, 0.0, 20.0),
        ),
    )


def _unreachable() -> Detectability:
    found = _several_windows()
    # c^2 x v > 1, so power peaks below 50% on each scale.
    terms = (("average", 2.0, 3.0, 1.0, 20.0), ("relative", 0.02, 0.03, 1.0, 20.0))
    peaks = tuple(
        (scale, *cast(tuple[float, float], _mde_or_peak(se, v, rms, _C, 0.84)[1]))
        for scale, se, rms, v, _ in terms
    )
    return replace(
        found,
        status="unreachable",
        relative_mde=None,
        mde=replace(cast(MdeResult, found.mde), average_mde=None, relative_mde=None),
        mde_window_terms=terms,
        mde_peak=peaks,
    )


def _with_intervals() -> Detectability:
    found = _several_windows()
    return replace(
        found,
        average_mde_interval=(5.0, 9.0),
        relative_mde_interval=(0.05, 0.09),
    )


_STYLES: dict[str, ModuleType] = {"classic": plots, "geolift": plots_geolift}


def _drawn(fig: go.Figure) -> list[Any]:
    """The figure's traces without the target-power lines and interval bands."""
    return [
        t
        for t in fig.data
        if t.fill != "toself"
        and not re.fullmatch(r"Target Power [\d.]+%", t.name or "")
    ]


_ONE = "Analytic Power, Assuming No Effect in 1 Historical Window"
_FOUR = "Backtested Power, Assuming No Effect in 4 Historical Windows"


def _title(fig: go.Figure) -> str:
    """The title block with its wrapping removed."""
    return fig.layout.title.text.replace("<br>", " ")


def _table(
    reason: str,
    ci_tails: str = "two",
    windows: tuple[int | None, ...] = (4, 4, 3),
    status: tuple[str, ...] = ("estimated", "rejected", "estimated"),
) -> pd.DataFrame:
    n = len(status)
    return pd.DataFrame(
        {
            "test_periods": [7, 14, 21, 28][:n],
            "relative_mde": [0.08 if s == "estimated" else np.nan for s in status],
            "mde_windows_used": pd.array(list(windows), dtype="Int64"),
            "status": list(status),
            "reason": [None if s == "estimated" else reason for s in status],
            "target_power": 0.8,
            "ci_tails": ci_tails,
            "confidence_level": 0.95,
        }
    )


class PowerCurveTest(TestCase):
    def test_draws_the_design_power_through_its_mde_at_the_target(self) -> None:
        cases = {
            "one window": (_one_window(), _ONE),
            "several windows": (_several_windows(), _FOUR),
            "lower": (_one_window("lower"), _ONE),
            "upper": (_one_window("upper"), _ONE),
        }
        for style, module in _STYLES.items():
            for name, (found, basis) in cases.items():
                for scale in ("relative", "average"):
                    with self.subTest(style, case=name, effect_scale=scale):
                        (fig,) = module.plot_power_curve(
                            found, effect_scale=scale, show_figure=False
                        )
                        line, marker = _drawn(fig)
                        x = list(line.x)
                        mde = cast(MdeResult, found.mde)
                        value = (
                            found.relative_mde
                            if scale == "relative"
                            else mde.average_mde
                        )
                        sign = -1.0 if found.ci_tails == "upper" else 1.0

                        np.testing.assert_allclose(
                            line.y, [power for _, power in found.power(x, scale)]
                        )
                        self.assertAlmostEqual(marker.x[1], sign * cast(float, value))
                        self.assertAlmostEqual(line.y[x.index(marker.x[1])], 0.8)
                        self.assertAlmostEqual(marker.y[1], 0.8)
                        self.assertIn("<b>SC: Power by Effect Size</b>", _title(fig))
                        self.assertIn(basis, _title(fig))
                        self.assertEqual(line.name.startswith("MDE −"), sign < 0)
                        self.assertIn("20 Degrees of Freedom", marker.hovertemplate)

    def test_an_unreachable_target_draws_the_curve_and_names_the_peak(self) -> None:
        found = _unreachable()
        peaks = {scale: (effect, power) for scale, effect, power in found.mde_peak}
        for style, module in _STYLES.items():
            for scale in ("relative", "average"):
                with self.subTest(style, effect_scale=scale):
                    (fig,) = module.plot_power_curve(
                        found, effect_scale=scale, show_figure=False
                    )
                    (line,) = _drawn(fig)
                    effect, power = peaks[scale]

                    self.assertLess(effect, max(line.x))
                    self.assertAlmostEqual(max(line.y), power)
                    self.assertTrue(line.showlegend)
                    self.assertEqual(
                        line.name, f"Target Power Unreachable · Peak {power:.0%}"
                    )

    def test_an_unreachable_design_without_a_relative_scale_names_that_reason(
        self,
    ) -> None:
        reason = "relative SE 1e-07 is below the floor 1e-06"
        found = replace(
            _unreachable(), relative_status="rejected", relative_reason=reason
        )
        for style, module in _STYLES.items():
            with self.subTest(style):
                (fig,) = module.plot_power_curve(
                    {"A": found, "B": _one_window()},
                    effect_scale="relative",
                    show_figure=False,
                )
                self.assertIn(reason, _title(fig))
                self.assertNotIn("power peaks", _title(fig))

    def test_left_out_candidates_share_a_note_per_reason_and_none_left_is_empty(
        self,
    ) -> None:
        reason = "relative SE 1e-07 is below the floor 1e-06"
        rejected = replace(
            _one_window(),
            relative_mde=None,
            relative_status="rejected",
            relative_reason=reason,
        )
        for style, module in _STYLES.items():
            with self.subTest(style):
                (fig,) = module.plot_power_curve(
                    {"SC": _one_window(), "ASC": rejected, "GSDID": rejected},
                    show_figure=False,
                )
                self.assertEqual(len(_drawn(fig)), 2)
                self.assertTrue(_drawn(fig)[0].name.startswith("SC · MDE"))
                self.assertIn(f"Left Out: ASC, GSDID ({reason})", _title(fig))
                with self.assertWarnsRegex(
                    SCMToolsWarning, "every candidate was left out"
                ):
                    (empty,) = module.plot_power_curve(
                        {"ASC": rejected}, show_figure=False
                    )
                self.assertEqual(empty.layout.annotations[0].text, "No MDE to Draw")

    def test_a_mapping_names_its_entries_even_alone(self) -> None:
        for style, module in _STYLES.items():
            with self.subTest(style):
                (named,) = module.plot_power_curve(
                    {"Holdout A": _one_window()}, show_figure=False
                )
                (bare,) = module.plot_power_curve(_one_window(), show_figure=False)
                self.assertTrue(_drawn(named)[0].name.startswith("Holdout A · MDE "))
                self.assertTrue(_drawn(bare)[0].name.startswith("MDE "))

    def test_different_window_counts_drop_the_count_and_name_their_own(
        self,
    ) -> None:
        cases = {
            "one and several": (
                {"SC": _one_window(), "SDID": _several_windows()},
                "Power, Assuming No Effect in Historical Windows",
                ("1 Window", "4 Windows"),
            ),
            "all backtested": (
                {"SC": _several_windows(2), "SDID": _several_windows()},
                "Backtested Power, Assuming No Effect in Historical Windows",
                ("2 Windows", "4 Windows"),
            ),
        }
        for style, module in _STYLES.items():
            for name, (candidates, basis, counts) in cases.items():
                with self.subTest(style, case=name):
                    (fig,) = module.plot_power_curve(candidates, show_figure=False)
                    self.assertIn(f"{basis} · 95% Two-Sided", _title(fig))
                    self.assertTrue(_drawn(fig)[0].name.endswith(f" · {counts[0]}"))
                    self.assertTrue(_drawn(fig)[2].name.endswith(f" · {counts[1]}"))

    def test_each_candidate_gets_its_own_grid(self) -> None:
        small, large = _one_window(relative_se=0.0005), _one_window(relative_se=0.01)
        (fig,) = plots.plot_power_curve({"A": small, "B": large}, show_figure=False)
        reach = 2.5 * cast(float, small.relative_mde)
        self.assertGreaterEqual(sum(0 <= e <= reach for e in _drawn(fig)[0].x), 41)

    def test_different_target_powers_warn_and_name_their_own(self) -> None:
        with self.assertWarnsRegex(SCMToolsWarning, "different target power"):
            (fig,) = plots.plot_power_curve(
                {"A": _one_window(), "B": _one_window(target_power=0.9)},
                show_figure=False,
            )
        self.assertIn("at 80% Power", _drawn(fig)[0].name)
        self.assertIn("at 90% Power", _drawn(fig)[2].name)
        self.assertAlmostEqual(_drawn(fig)[3].y[1], 0.9)


class IntervalTest(TestCase):
    def test_the_band_and_the_mde_whisker_follow_the_design(self) -> None:
        found = _with_intervals()
        for style, module in _STYLES.items():
            with self.subTest(style):
                (fig,) = module.plot_power_curve(
                    found, effect_scale="relative", show_figure=False
                )
                band = next(t for t in fig.data if t.fill == "toself")
                line, marker = _drawn(fig)
                rows = found.power_interval(list(line.x), "relative")
                whisker = marker.error_x

                self.assertEqual(list(band.x), list(line.x) + list(line.x)[::-1])
                np.testing.assert_allclose(
                    band.y,
                    [hi for _, _, hi in rows] + [lo for _, lo, _ in rows][::-1],
                )
                self.assertEqual(band.fill, "toself")
                self.assertEqual(band.opacity, 0.14)
                self.assertFalse(band.showlegend)
                self.assertEqual(band.legendgroup, line.legendgroup)
                self.assertTrue(line.name.endswith(" [5.0%, 9.0%]"))
                self.assertAlmostEqual(marker.x[1] + whisker.array[1], 0.09)
                self.assertAlmostEqual(marker.x[1] - whisker.arrayminus[1], 0.05)
                self.assertEqual(whisker.width, 0)
                self.assertIn("Two-Sided · Interval Band", _title(fig))
                target = fig.data[0]
                self.assertEqual(list(target.x), [min(line.x), max(line.x)])
                self.assertEqual(list(target.y), [0.8, 0.8])
                self.assertEqual(target.line.dash, "dot")
                self.assertEqual(target.hoverinfo, "skip")
                self.assertFalse(target.showlegend)
                self.assertEqual(fig.layout.shapes, ())
                self.assertIn(
                    "Target Power 80%", [a.text for a in fig.layout.annotations]
                )

    def test_a_decrease_test_reaches_the_negative_interval_ends(self) -> None:
        found = _with_intervals()
        found = replace(
            found,
            ci_tails="upper",
            mde=replace(cast(MdeResult, found.mde), ci_tails="upper"),
        )
        for style, module in _STYLES.items():
            with self.subTest(style):
                (fig,) = module.plot_power_curve(
                    found, effect_sizes=[0.02], show_figure=False
                )
                line, marker = _drawn(fig)
                whisker = marker.error_x

                self.assertTrue(line.name.endswith(" [−9.0%, −5.0%]"))
                self.assertAlmostEqual(marker.x[1] + whisker.array[1], -0.05)
                self.assertAlmostEqual(marker.x[1] - whisker.arrayminus[1], -0.09)
                self.assertAlmostEqual(min(line.x), -0.09)
                self.assertEqual(list(fig.data[0].x), [min(line.x), max(line.x)])

    def test_several_curves_keep_the_legend_interval_but_drop_the_whisker(
        self,
    ) -> None:
        candidates = {"A": _with_intervals(), "B": _with_intervals()}
        for style, module in _STYLES.items():
            with self.subTest(style):
                (fig,) = module.plot_power_curve(candidates, show_figure=False)
                drawn = _drawn(fig)
                markers = [t for t in drawn if t.mode == "lines+markers"]
                legends = [t.name for t in drawn if t.showlegend]

                self.assertEqual(len(markers), 2)
                for marker in markers:
                    self.assertIsNone(marker.error_x.array)
                self.assertEqual(len(legends), 2)
                for name in legends:
                    self.assertTrue(name.endswith(" [5.0%, 9.0%]"))

    def test_whiskers_span_each_lengths_mde_interval(self) -> None:
        table = _table("", status=("estimated", "estimated", "estimated")).assign(
            relative_mde_lower=[0.06, 0.05, np.nan],
            relative_mde_upper=[0.11, 0.1, np.nan],
        )
        for style, module in _STYLES.items():
            with self.subTest(style):
                (fig,) = module.plot_mde_by_test_length(table, show_figure=False)
                (line,) = _drawn(fig)
                whisker = line.error_y

                np.testing.assert_allclose(
                    np.array(line.y[:2]) + whisker.array[:2], [0.11, 0.1]
                )
                np.testing.assert_allclose(
                    np.array(line.y[:2]) - whisker.arrayminus[:2], [0.06, 0.05]
                )
                self.assertEqual(whisker.width, 0)
                self.assertIn("Interval [6.0%, 11.0%]", line.customdata[0])
                self.assertNotIn("Interval", line.customdata[2])
                self.assertIn("Two-Sided · Interval Whiskers", _title(fig))


class MdeByTestLengthTest(TestCase):
    def test_draws_the_table_with_gaps_and_names_the_basis(self) -> None:
        reason = "relative SE 0.004046 is below the floor 0.0042"
        for style, module in _STYLES.items():
            with self.subTest(style):
                (fig,) = module.plot_mde_by_test_length(
                    {"GSDID": _table(reason)},
                    method="GSDID on 2 Treated Units & 23 Donor Units",
                    show_figure=False,
                )
                (trace,) = _drawn(fig)
                title = _title(fig)

                self.assertEqual(list(trace.x), [7, 14, 21])
                self.assertEqual([trace.y[0], trace.y[2]], [0.08, 0.08])
                self.assertTrue(np.isnan(trace.y[1]))
                self.assertFalse(trace.connectgaps)
                self.assertIn(
                    "<b>GSDID: Minimum Detectable Effect (MDE) by Test Length</b>",
                    title,
                )
                self.assertIn("2 Treated Units & 23 Donor Units", title)
                self.assertIn(
                    "Backtested MDE, Assuming No Effect in 3–4 Historical Windows"
                    " · 80% Power · 95% Two-Sided",
                    title,
                )
                self.assertIn(f"Left Out: GSDID at 14 Periods ({reason})", title)
                self.assertEqual(trace.customdata[2], "Backtested (3 Windows)")
                self.assertEqual(fig.layout.xaxis.title.text, "Test Length (Periods)")
                self.assertEqual(fig.layout.yaxis.title.text, "Relative MDE")

    def test_a_decrease_test_draws_negative_mdes(self) -> None:
        for style, module in _STYLES.items():
            with self.subTest(style):
                (fig,) = module.plot_mde_by_test_length(
                    _table("x", ci_tails="upper"), show_figure=False
                )
                self.assertEqual(
                    [_drawn(fig)[0].y[0], _drawn(fig)[0].y[2]], [-0.08, -0.08]
                )
                self.assertIn("80% Power · 95% One-Sided, Decrease", _title(fig))

    def test_window_counts_and_reasons_read_as_decided(self) -> None:
        reason = "too short"
        mixed = _table(reason, windows=(1, 4, 4), status=("estimated",) * 3)
        same = _table(reason, windows=(4, 4, 4), status=("estimated",) * 3)
        gone = _table(reason, windows=(None,) * 4, status=("rejected",) * 4)
        for style, module in _STYLES.items():
            with self.subTest(style):
                (fig,) = module.plot_mde_by_test_length(mixed, show_figure=False)
                self.assertIn(
                    "MDE, Assuming No Effect in 1–4 Historical Windows · 80%",
                    _title(fig),
                )
                self.assertEqual(
                    list(_drawn(fig)[0].customdata[:2]),
                    ["Analytic (1 Window)", "Backtested (4 Windows)"],
                )
                (fig,) = module.plot_mde_by_test_length(same, show_figure=False)
                self.assertIn(
                    "Backtested MDE, Assuming No Effect in 4 Historical Windows",
                    _title(fig),
                )
                with self.assertWarnsRegex(
                    SCMToolsWarning, "every candidate was left out"
                ):
                    (fig,) = module.plot_mde_by_test_length(gone, show_figure=False)
                self.assertIn(
                    f"Left Out: 7, 14, 21, 28 Periods ({reason})", _title(fig)
                )

    def test_no_candidate_draws_the_empty_note(self) -> None:
        for style, module in _STYLES.items():
            with self.subTest(style):
                with self.assertWarnsRegex(
                    SCMToolsWarning, "every candidate was left out"
                ):
                    (fig,) = module.plot_mde_by_test_length({}, show_figure=False)
                self.assertEqual(fig.layout.annotations[0].text, "No MDE to Draw")


class LabelsTest(TestCase):
    def test_per_call_labels_rename_the_words_for_that_call_only(self) -> None:
        days = {"period": "Day", "periods": "Days"}
        (mde,) = plots_geolift.plot_mde_by_test_length(
            {"SC": _table("too short")}, labels=days, show_figure=False
        )
        (power,) = plots.plot_power_curve(
            _one_window(), effect_scale="average", labels=days, show_figure=False
        )

        self.assertEqual(mde.layout.xaxis.title.text, "Test Length (Days)")
        self.assertIn("Left Out: SC at 14 Days (too short)", _title(mde))
        self.assertIn("Average Effects per Day, Not Totals", _title(power))
        self.assertEqual(plot_text.LABELS["periods"], "Periods")
        with self.assertRaisesRegex(KeyError, "unknown label keys"):
            plots.plot_power_curve(_one_window(), labels={"perod": "Day"})


def _design(**changes: Any) -> DesignResult:
    fields: dict[str, Any] = {
        "assignment_status": "assigned",
        "cost_arm": "treated",
        "requested_cost_share": 0.2,
        "window": HistoricalWindow(
            30, 7, 37, "2025-01-01", "2025-01-30", "2025-01-31", "2025-02-06"
        ),
        "specification": {},
        "provenance": {},
        "treated_unit_ids": (1, 2),
        "donor_unit_ids": (3, 4, 5),
        "detectability": _one_window(),
    }
    return DesignResult(**(fields | changes))


class DesignResultPlotTest(TestCase):
    def test_draws_the_design_curve_with_its_arms_in_the_subtitle(self) -> None:
        geo = {"treated_units": "Holdout Geos", "donor_units": "Donor Geos"}
        (fig,) = _design().figures()
        (geo_fig,) = _design().figures(labels=geo)

        self.assertIn("<b>SC: Power by Effect Size</b>", _title(fig))
        self.assertIn("2 Treated Units & 3 Donor Units", _title(fig))
        self.assertIn(f"{_ONE} · 95% Two-Sided", _title(fig))
        self.assertIn("2 Holdout Geos & 3 Donor Geos", _title(geo_fig))

    def test_plot_shows_the_figures_and_figures_returns_them_unshown(self) -> None:
        held = _design(mde_by_test_periods=_table("too short"))
        for style in _STYLES:
            with self.subTest(style), mock.patch.object(go.Figure, "show") as show:
                self.assertEqual(len(held.figures(style=cast(PlotStyle, style))), 2)
                show.assert_not_called()
                self.assertIsNone(held.plot(style=cast(PlotStyle, style)))
                self.assertEqual(show.call_count, 2)
        with self.assertRaisesRegex(TypeError, "figures"):
            held.figures(show_figure=False)

    def test_effect_scale_defaults_to_the_designs_own(self) -> None:
        average = _design(detectability=replace(_one_window(), effect_scale="average"))
        (own,) = average.figures()
        (passed,) = average.figures(effect_scale="relative")
        (unset,) = _design().figures()

        self.assertEqual(own.layout.xaxis.title.text, "True Average Effect")
        self.assertEqual(passed.layout.xaxis.title.text, "True Relative Effect")
        self.assertEqual(unset.layout.xaxis.title.text, "True Relative Effect")

    def test_style_picks_the_module_and_defaults_to_classic(self) -> None:
        cases: list[tuple[PlotStyle | None, ModuleType]] = [
            (None, plots),
            ("classic", plots),
            ("geolift", plots_geolift),
        ]
        for style, module in cases:
            with (
                self.subTest(style),
                mock.patch.object(module, "plot_power_curve") as draw,
            ):
                _design().figures(style=style)
                draw.assert_called_once()
        with self.assertRaisesRegex(ValueError, "`style` must be one of"):
            _design().plot(style=cast(Any, "dark"))

    def test_draws_the_mde_by_test_length_when_the_design_holds_it(self) -> None:
        held = _design(mde_by_test_periods=_table("too short"))
        power, mde = held.figures(width=900, effect_sizes=[0.05])
        (alone,) = _design().figures()

        self.assertIn("Power by Effect Size", _title(power))
        self.assertIn("<b>SC: Minimum Detectable Effect (MDE)", _title(mde))
        self.assertIn("2 Treated Units & 3 Donor Units", _title(mde))
        self.assertEqual(mde.layout.xaxis.title.text, "Test Length (Periods)")
        self.assertEqual((power.layout.width, mde.layout.width), (900, 900))
        self.assertIn("Power by Effect Size", _title(alone))

    def test_one_design_is_drawn_in_the_treated_colour(self) -> None:
        held = _design(mde_by_test_periods=_table("too short"))
        treated = {
            "classic": plots._TREATED_COLOR,
            "geolift": plots_geolift.current_theme().treated,
        }
        for style, module in _STYLES.items():
            with self.subTest(style):
                figures = held.figures(style=cast(PlotStyle, style))
                compared = module.plot_power_curve(
                    {"SC": _one_window(), "SDID": _several_windows()},
                    show_figure=False,
                )[0]
                colours = {
                    trace.line.color
                    for fig in figures
                    for trace in _drawn(fig)
                    if trace.line.color
                }

                self.assertEqual(colours, {treated[style]})
                self.assertEqual(
                    len({t.line.color for t in _drawn(compared) if t.line.color}), 2
                )

    def test_a_design_without_detectability_names_the_assignment_reason(
        self,
    ) -> None:
        reason = "no split meets max_unit_share"
        result = _design(
            assignment_status="infeasible",
            assignment_reason=reason,
            detectability=Detectability(status="not_evaluated"),
        )
        with self.assertWarnsRegex(SCMToolsWarning, "every candidate was left out"):
            (fig,) = result.figures()
        self.assertIn(f"Left Out: ({reason})", _title(fig))
        self.assertNotIn("None", _title(fig))
