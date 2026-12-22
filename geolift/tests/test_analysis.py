# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import contextlib
import importlib
import inspect
import io
import json
import os
import unittest
import warnings
from collections.abc import Sequence
from dataclasses import asdict, replace
from datetime import datetime, timedelta, timezone
from enum import Enum
from typing import Any, is_typeddict
from unittest import mock
from zoneinfo import ZoneInfo

import numpy as np
import pandas as pd
import plotly.graph_objects as go

from ..analysis import (
    ALL_OTHER_GEOS,
    analyze_geo_study,
    DEFAULT_TIMEZONE,
    GeoAnalysis,
    SelectionRecord,
)
from ..datasets import simulated_example_panel
from ..declaration import SavedSettings
from ..design import DEFAULT_ESTIMATORS, design_geo_study, GeoDesignConfig, Intervention
from ..scmtools import (
    CVSelection,
    GSDIDModel,
    Jackknife,
    NumericalError,
    Placebo,
    PlotConfig,
    SCMToolsWarning,
)
from ..submission import Connection

geolift = importlib.import_module(__name__.rsplit(".", 2)[0])
_GEOS: tuple[str, ...] = tuple(f"com-{500 + i}" for i in range(12))
_FIRST_DAY = "2026-01-01"
_HISTORY_DAYS = 50
_STUDY_DAYS = 14
# `_HISTORY_DAYS` and `_HISTORY_DAYS + _STUDY_DAYS - 1` days after `_FIRST_DAY`.
_START_DAY = "2026-02-20"
_END_DAY = "2026-03-05"
_START = datetime(2026, 2, 20, 8, tzinfo=timezone.utc)
# Noon Pacific on `_END_DAY`, so the default last post-period day is `_END_DAY`.
_END = datetime(2026, 3, 5, 20, tzinfo=timezone.utc)


def setUpModule() -> None:
    unittest.enterModuleContext(
        mock.patch.dict(os.environ, {"SCMTOOLS_MAX_WORKERS": "1"})
    )


def _panel(
    days: int,
    *,
    planted: Sequence[str] = (),
    effect: float = 0.0,
    level: float = 100.0,
) -> pd.DataFrame:
    """Geos sharing a weekly cycle, with `effect` added to `planted` from
    `_START_DAY` on."""
    rng = np.random.default_rng(7)
    dates = pd.date_range(_FIRST_DAY, periods=days, freq="D")
    cycle = 5.0 * np.sin(2 * np.pi * np.arange(days) / 7)
    rows = []
    for i, geo in enumerate(_GEOS):
        y = level + 15.0 * i + cycle + rng.normal(scale=0.5, size=days)
        if geo in planted:
            y = y + effect * (dates >= _START_DAY)
        rows += [{"geo": geo, "ds": d, "y": v} for d, v in zip(dates, y)]
    return pd.DataFrame(rows)


def _inference(*specs: Placebo) -> list[dict[str, Any]]:
    return [{"name": spec.name, **asdict(spec)} for spec in specs]


def _specification(
    estimator: str | None = "GSDID",
    *,
    inference: list[dict[str, Any]] | None = None,
    ci_tails: str = "two",
) -> dict[str, Any]:
    return {
        "schema_version": 1,
        "estimator": estimator,
        "aggregation_method": None,
        "confidence_level": 0.95,
        "ci_tails": ci_tails,
        "inference": [] if inference is None else inference,
        "selection": None,
        "selection_objective": None,
    }


def _settings(
    intervention: Intervention,
    holdout: Sequence[str],
    specification: dict[str, Any],
    start_time: datetime = _START,
    end_time: datetime = _END,
) -> SavedSettings:
    return SavedSettings(
        holdout_geos=holdout,
        start_time=start_time,
        end_time=end_time,
        intervention=intervention,
        specification=specification,
    )


def _analyze(
    settings: SavedSettings,
    exposed: Sequence[str] | Any,
    panel: pd.DataFrame | None = None,
    **dates: Any,
) -> GeoAnalysis:
    data = _panel(_HISTORY_DAYS + _STUDY_DAYS) if panel is None else panel
    if panel is None and exposed is not ALL_OTHER_GEOS:
        study_geos = {*settings.holdout_geos, *exposed}
        data = data[data["geo"].isin(study_geos)]
    return analyze_geo_study(
        data,
        settings,
        exposed=exposed,
        outcome_var="y",
        geo_var="geo",
        date_var="ds",
        **dates,
    )


def _strict(text: str) -> Any:
    def refuse(constant: str) -> None:
        raise AssertionError(f"JSON holds {constant}")

    return json.loads(text, parse_constant=refuse)


class RoundTripTest(unittest.TestCase):
    def test_automatic_selection_respects_saved_inference(self) -> None:
        for engines in ([], [Jackknife()]):
            with self.subTest(engines=engines):
                design = design_geo_study(
                    GeoDesignConfig(
                        panel=_panel(_HISTORY_DAYS),
                        outcome_var="y",
                        geo_var="geo",
                        date_var="ds",
                        intervention=Intervention.GO_DARK,
                        holdout_geos=_GEOS[:3],
                        training_periods=40,
                        test_periods=10,
                        mde_windows=1,
                        inference=engines,
                    )
                )
                saved = SavedSettings.from_design(
                    design, start_time=_START, end_time=_END
                )
                settings = SavedSettings.from_json(saved.to_json())
                self.assertIs(settings.specification["inference_default"], False)
                analysis = _analyze(settings, _GEOS[3:])
                self.assertEqual(analysis.estimator_source, "selected")
                result = analysis.result
                assert result is not None
                if engines:
                    self.assertEqual(result.method, "jackknife")
                else:
                    self.assertEqual(analysis.status, "inference_disabled")
                    self.assertIsNone(result.is_significant)
                    self.assertIsNone(result.p_value)

    def test_design_save_and_analyze(self) -> None:
        design = design_geo_study(
            GeoDesignConfig(
                panel=_panel(_HISTORY_DAYS),
                outcome_var="y",
                geo_var="geo",
                date_var="ds",
                intervention=Intervention.GO_DARK,
                holdout_share=0.25,
                training_periods=40,
                test_periods=10,
                estimator="GSDID",
                inference=[Placebo(ci_method="clt")],
            )
        )
        self.assertEqual(design.assignment_status, "assigned")
        saved = SavedSettings.from_design(design, start_time=_START, end_time=_END)
        settings = SavedSettings.from_json(saved.to_json())
        self.assertEqual(settings, saved)

        # Days after the study end must not reach the post-period.
        panel = _panel(_HISTORY_DAYS + _STUDY_DAYS + 3)
        exposed = tuple(map(str, design.exposed_geos))
        analysis = _analyze(settings, exposed, panel)

        self.assertEqual(analysis.status, "succeeded", analysis.reason)
        self.assertEqual(analysis.treatment_ds, pd.Timestamp(_START_DAY))
        self.assertEqual(analysis.timezone, DEFAULT_TIMEZONE)
        self.assertEqual(analysis.treated_geos, design.treated_geos)
        self.assertEqual(analysis.donor_geos, design.donor_geos)
        self.assertEqual(analysis.estimator, design.specification["estimator"])
        self.assertEqual(analysis.estimator_source, "saved")
        result = analysis.result
        assert result is not None
        self.assertEqual(result.method, "placebo")
        self.assertEqual(result.effect_path["date"].max(), pd.Timestamp(_END_DAY))
        record = _strict(analysis.to_json())
        self.assertEqual(
            record["settings"],
            {**saved.to_dict(), "exposed_geos": list(design.exposed_geos)},
        )
        self.assertEqual(record["geo"]["post_end_ds"], _END_DAY)
        self.assertIs(record["geo"]["panel_complete"], True)
        self.assertEqual(record["validity_warnings"], [])
        self.assertEqual(record["geo"]["intervention"], "GO_DARK")

        # The same holdout, exposed arm, dates, intervention and specification
        # through `from_holdout` analyze identically.
        held = replace(
            SavedSettings.from_holdout(
                holdout_geos=tuple(map(str, design.holdout_geos)),
                start_time=_START,
                end_time=_END,
                intervention=design.intervention,
                exposed_geos=exposed,
            ),
            specification=design.specification,
        )
        self.assertEqual(held, saved)
        self.assertEqual(_analyze(held, exposed, panel).to_dict(), analysis.to_dict())

    def test_a_design_stage_selected_estimator_is_analyzed_as_saved(self) -> None:
        selected = {
            **_specification("SDID_noTW"),
            "selection": "design_stage",
            "selection_objective": "rolling_origin",
        }
        settings = SavedSettings.from_json(
            _settings(Intervention.GO_DARK, _GEOS[:3], selected).to_json()
        )
        analysis = _analyze(settings, _GEOS[3:])
        self.assertEqual(analysis.status, "inference_disabled", analysis.reason)
        self.assertEqual(
            (analysis.estimator, analysis.estimator_source), ("SDID_noTW", "saved")
        )
        self.assertEqual(analysis.settings.specification, selected)


class ChosenHoldoutTest(unittest.TestCase):
    def test_a_chosen_holdout_is_designed_saved_and_analyzed(self) -> None:
        holdout, exposed = _GEOS[:3], _GEOS[3:]
        design = design_geo_study(
            GeoDesignConfig(
                panel=_panel(_HISTORY_DAYS),
                outcome_var="y",
                geo_var="geo",
                date_var="ds",
                intervention=Intervention.GO_DARK,
                holdout_geos=list(holdout),
                training_periods=40,
                test_periods=10,
                estimator="GSDID",
                inference=[Placebo(ci_method="clt")],
            )
        )
        self.assertEqual(design.holdout_geos, holdout)
        self.assertEqual(design.detectability.status, "estimated")

        settings = SavedSettings.from_design(design, start_time=_START, end_time=_END)
        panel = _panel(_HISTORY_DAYS + _STUDY_DAYS, planted=holdout, effect=-10.0)
        analysis = _analyze(settings, exposed, panel)

        self.assertEqual(analysis.status, "succeeded", analysis.reason)
        self.assertEqual(analysis.treated_geos, holdout)
        self.assertEqual(
            (analysis.estimator, analysis.estimator_source),
            (design.specification["estimator"], "saved"),
        )
        result = analysis.result
        assert result is not None
        self.assertAlmostEqual(result.att, -10.0, delta=1.5)


class StudyDayTest(unittest.TestCase):
    # 03:00 UTC on Feb 21 is the evening of Feb 20 in Pacific time.
    _LATE_START = datetime(2026, 2, 21, 3, tzinfo=timezone.utc)

    def _settings(self) -> SavedSettings:
        return _settings(
            Intervention.GO_DARK, _GEOS[:3], _specification(), self._LATE_START
        )

    def _midnight(self, zone: str, *, named: bool = True) -> SavedSettings:
        """Settings for a study from midnight to midnight in `zone`, whose times
        carry that timezone, or UTC, as from Meta's record, unless `named`."""
        tz = ZoneInfo(zone)
        start, end = datetime(2026, 2, 20, tzinfo=tz), datetime(2026, 3, 6, tzinfo=tz)
        if not named:
            start, end = start.astimezone(timezone.utc), end.astimezone(timezone.utc)
        return _settings(Intervention.GO_DARK, _GEOS[:3], _specification(), start, end)

    def test_the_study_keeps_the_days_of_its_own_timezone(self) -> None:
        for zone in (
            "America/Los_Angeles",
            "America/New_York",
            "Europe/London",
            "Asia/Tokyo",
            "Pacific/Honolulu",
        ):
            settings = self._midnight(zone)
            for name, kept in (
                ("typed", settings),
                ("saved", SavedSettings.from_json(settings.to_json())),
            ):
                with self.subTest(zone=zone, settings=name), warnings.catch_warnings():
                    warnings.simplefilter("error", SCMToolsWarning)
                    analysis = _analyze(kept, _GEOS[3:])
                    self.assertEqual(
                        (analysis.treatment_ds, analysis.post_end_ds),
                        (pd.Timestamp(_START_DAY), pd.Timestamp(_END_DAY)),
                    )
                    self.assertEqual(analysis.timezone, zone)
                    self.assertEqual(analysis.validity_warnings, ())

    def test_utc_under_any_name_keeps_the_default_days(self) -> None:
        """Meta's times are UTC, so every spelling of UTC analyzes like
        `datetime.timezone.utc`, in US Pacific."""
        utc = self._midnight("America/Los_Angeles", named=False)
        base = _analyze(utc, _GEOS[3:])
        self.assertEqual(base.timezone, DEFAULT_TIMEZONE)
        expected = _strict(base.to_json())
        times = pd.DatetimeIndex([utc.start_time, utc.end_time])
        for name, typed in (
            ('ZoneInfo("UTC")', ZoneInfo("UTC")),
            ('ZoneInfo("Etc/UTC")', ZoneInfo("Etc/UTC")),
            ('pandas tz="UTC"', "UTC"),
            # A `pytz` zone where pandas uses pytz.
            ('pandas tz="Etc/UTC"', "Etc/UTC"),
        ):
            start, end = (t.to_pydatetime() for t in times.tz_convert(typed))
            settings = replace(utc, start_time=start, end_time=end)
            with self.subTest(name), warnings.catch_warnings():
                warnings.simplefilter("error", SCMToolsWarning)
                analysis = _analyze(settings, _GEOS[3:])
                self.assertEqual(_strict(analysis.to_json()), expected)

    def test_midnight_elsewhere_warns_when_the_timezone_is_unknown(self) -> None:
        for zone, local in (
            ("America/New_York", "2026-02-19 21:00:00"),
            ("Europe/London", "2026-02-19 16:00:00"),
            ("Asia/Tokyo", "2026-02-19 07:00:00"),
        ):
            with self.subTest(zone=zone):
                with self.assertWarnsRegex(
                    SCMToolsWarning,
                    rf"`start_time` is {local} in America/Los_Angeles \(the default"
                    ".*not midnight.*first treated day is 2026-02-19.*`timezone=`",
                ) as caught:
                    analysis = _analyze(self._midnight(zone, named=False), _GEOS[3:])
                self.assertEqual(analysis.treatment_ds, pd.Timestamp("2026-02-19"))
                self.assertEqual(analysis.timezone, DEFAULT_TIMEZONE)
                message = str(caught.warning).removeprefix("GeoLift: ")
                self.assertEqual(analysis.validity_warnings, (message,))
                self.assertEqual(
                    _strict(analysis.to_json())["validity_warnings"], [message]
                )

    def test_a_start_off_midnight_in_the_settings_timezone_warns(self) -> None:
        settings = replace(self._midnight("America/New_York"), timezone="UTC")
        with self.assertWarnsRegex(
            SCMToolsWarning, r"2026-02-20 05:00:00 in UTC \(the settings' timezone\)"
        ):
            analysis = _analyze(settings, _GEOS[3:])
        self.assertEqual(analysis.treatment_ds, pd.Timestamp(_START_DAY))

    def test_no_timezone_warning_when_the_caller_settles_the_day(self) -> None:
        unknown = self._midnight("America/New_York", named=False)
        cases: tuple[tuple[str, SavedSettings, dict[str, Any]], ...] = (
            ("timezone", unknown, {"timezone": "America/New_York"}),
            ("day", unknown, {"treatment_ds": _START_DAY}),
            ("default, passed", self._settings(), {"timezone": DEFAULT_TIMEZONE}),
        )
        for name, settings, given in cases:
            with self.subTest(name), warnings.catch_warnings():
                warnings.simplefilter("error", SCMToolsWarning)
                analysis = _analyze(settings, _GEOS[3:], **given)
                self.assertEqual(analysis.treatment_ds, pd.Timestamp(_START_DAY))
                self.assertEqual(analysis.post_end_ds, pd.Timestamp(_END_DAY))

    def test_a_passed_timezone_overrides_the_settings(self) -> None:
        analysis = _analyze(
            self._midnight("America/New_York"), _GEOS[3:], timezone=DEFAULT_TIMEZONE
        )
        self.assertEqual(analysis.treatment_ds, pd.Timestamp("2026-02-19"))
        self.assertEqual(analysis.timezone, DEFAULT_TIMEZONE)

    def test_days_default_to_the_placeholder_timezone(self) -> None:
        with self.assertWarnsRegex(SCMToolsWarning, "not midnight"):
            analysis = _analyze(self._settings(), _GEOS[3:])
        self.assertEqual(analysis.treatment_ds, pd.Timestamp("2026-02-20"))
        self.assertEqual(analysis.post_end_ds, pd.Timestamp(_END_DAY))
        self.assertEqual(analysis.timezone, "America/Los_Angeles")

    def test_timezone_and_explicit_days_override(self) -> None:
        utc = _analyze(self._settings(), _GEOS[3:], timezone="UTC")
        self.assertEqual(utc.treatment_ds, pd.Timestamp("2026-02-21"))
        given = _analyze(
            self._settings(),
            _GEOS[3:],
            treatment_ds="2026-02-22",
            post_end_ds="2026-03-03",
        )
        self.assertEqual(
            (given.treatment_ds, given.post_end_ds),
            (pd.Timestamp("2026-02-22"), pd.Timestamp("2026-03-03")),
        )
        self.assertIsNone(given.timezone)


class DayBoundaryTest(unittest.TestCase):
    """Midnight Pacific on a February or March 2026 day is 08:00 UTC."""

    _MIDNIGHT = datetime(2026, 2, 20, 8, tzinfo=timezone.utc)
    _END_MIDNIGHT = datetime(2026, 3, 5, 8, tzinfo=timezone.utc)

    def _analysis(
        self,
        start_time: datetime = _START,
        end_time: datetime = _END,
        panel: pd.DataFrame | None = None,
    ) -> GeoAnalysis:
        settings = _settings(
            Intervention.GO_DARK, _GEOS[:3], _specification(), start_time, end_time
        )
        return _analyze(settings, _GEOS[3:], panel)

    def test_start_day_at_and_around_midnight_pacific(self) -> None:
        second = timedelta(seconds=1)
        for start_time, day in (
            (self._MIDNIGHT - second, "2026-02-19"),
            (self._MIDNIGHT, "2026-02-20"),
            (self._MIDNIGHT + second, "2026-02-20"),
        ):
            with self.subTest(start_time=start_time.isoformat()):
                analysis = self._analysis(start_time=start_time)
                self.assertEqual(analysis.treatment_ds, pd.Timestamp(day))

    def test_end_day_at_and_around_midnight_pacific(self) -> None:
        """The declared end is exclusive: an end at midnight closes the
        post-period on the day before."""
        second = timedelta(seconds=1)
        for end_time, day in (
            (self._END_MIDNIGHT - second, "2026-03-04"),
            (self._END_MIDNIGHT, "2026-03-04"),
            (self._END_MIDNIGHT + second, "2026-03-05"),
        ):
            with self.subTest(end_time=end_time.isoformat()):
                analysis = self._analysis(end_time=end_time)
                self.assertEqual(analysis.post_end_ds, pd.Timestamp(day))
                result = analysis.result
                assert result is not None
                self.assertEqual(result.effect_path["date"].max(), pd.Timestamp(day))

    def test_a_panel_past_the_declared_end_is_capped(self) -> None:
        long = _panel(_HISTORY_DAYS + _STUDY_DAYS + 5)
        analysis = self._analysis(panel=long[long["geo"].isin(_GEOS)])
        self.assertEqual(analysis.post_end_ds, pd.Timestamp(_END_DAY))
        self.assertEqual(analysis.timezone, DEFAULT_TIMEZONE)
        self.assertTrue(analysis.panel_complete)
        self.assertEqual(analysis.validity_warnings, ())

    def test_a_panel_that_stops_early_runs_to_its_last_day_and_warns(self) -> None:
        short = _panel(_HISTORY_DAYS + _STUDY_DAYS - 2)
        with self.assertWarnsRegex(
            SCMToolsWarning,
            r"ends on 2026-03-03, before the declared end day 2026-03-05",
        ) as caught:
            analysis = self._analysis(panel=short)
        self.assertEqual(analysis.post_end_ds, pd.Timestamp("2026-03-03"))
        self.assertEqual(analysis.timezone, DEFAULT_TIMEZONE)
        self.assertFalse(analysis.panel_complete)
        self.assertEqual(
            analysis.validity_warnings, (str(caught.warning).removeprefix("GeoLift: "),)
        )
        record = _strict(analysis.to_json())
        self.assertIs(record["geo"]["panel_complete"], False)
        self.assertEqual(
            record["validity_warnings"],
            [str(caught.warning).removeprefix("GeoLift: ")],
        )
        result = analysis.result
        assert result is not None
        self.assertEqual(result.effect_path["date"].max(), pd.Timestamp("2026-03-03"))

    def test_an_explicit_end_day_overrides_the_panel_and_the_declaration(
        self,
    ) -> None:
        short = _panel(_HISTORY_DAYS + _STUDY_DAYS - 2)
        with warnings.catch_warnings():
            warnings.simplefilter("error", SCMToolsWarning)
            analysis = _analyze(
                _settings(Intervention.GO_DARK, _GEOS[:3], _specification()),
                _GEOS[3:],
                short,
                post_end_ds="2026-03-01",
            )
        self.assertEqual(analysis.post_end_ds, pd.Timestamp("2026-03-01"))
        self.assertEqual(analysis.timezone, DEFAULT_TIMEZONE)
        self.assertTrue(analysis.panel_complete)


class FitWarningTest(unittest.TestCase):
    def test_fit_warnings_are_reemitted_and_recorded(self) -> None:
        panel = _panel(_HISTORY_DAYS + _STUDY_DAYS)
        panel.loc[panel["geo"] == _GEOS[-1], "y"] *= 50.0
        with self.assertWarnsRegex(
            SCMToolsWarning, r"^GeoLift: 1 of 9 donors average more than 20x"
        ) as caught:
            analysis = _analyze(
                _settings(Intervention.GO_DARK, _GEOS[:3], _specification()),
                _GEOS[3:],
                panel,
            )
        message = str(caught.warning).removeprefix("GeoLift: ")
        self.assertIsNotNone(analysis.result)
        self.assertIn(message, analysis.validity_warnings)
        self.assertIn(message, _strict(analysis.to_json())["validity_warnings"])


class VerboseTest(unittest.TestCase):
    def test_the_default_fit_prints_nothing_and_matches_the_verbose_fit(self) -> None:
        spec = _specification(inference=_inference(Placebo(ci_method="clt")))
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], spec)
        loud, quiet = io.StringIO(), io.StringIO()
        with contextlib.redirect_stdout(loud):
            reported = _analyze(settings, _GEOS[3:], verbose=True)
        with contextlib.redirect_stdout(quiet):
            silent = _analyze(settings, _GEOS[3:])
        self.assertEqual(silent.status, "succeeded", silent.reason)
        self.assertIn("GETTING MAIN RESULTS", loud.getvalue())
        self.assertEqual(quiet.getvalue(), "")
        self.assertEqual(silent.to_dict(), reported.to_dict())

    def test_a_quiet_fit_still_warns(self) -> None:
        panel = _panel(_HISTORY_DAYS + _STUDY_DAYS)
        panel.loc[panel["geo"] == _GEOS[-1], "y"] *= 50.0
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], _specification())
        with self.assertWarnsRegex(SCMToolsWarning, "donors average") as caught:
            analysis = _analyze(settings, _GEOS[3:], panel)
        self.assertIn(
            str(caught.warning).removeprefix("GeoLift: "), analysis.validity_warnings
        )


class ExposedArmTest(unittest.TestCase):
    def test_all_other_geos_resolves_and_is_recorded(self) -> None:
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], _specification())
        analysis = _analyze(settings, ALL_OTHER_GEOS)
        self.assertEqual(analysis.exposed_geos, _GEOS[3:])
        self.assertEqual(analysis.settings.exposed_geos, _GEOS[3:])
        record = _strict(analysis.to_json())
        self.assertEqual(record["settings"]["exposed_geos"], list(_GEOS[3:]))
        self.assertEqual(_analyze(analysis.settings, _GEOS[3:]).exposed_geos, _GEOS[3:])

    def test_an_arm_other_than_the_recorded_one_raises(self) -> None:
        settings = replace(
            _settings(Intervention.GO_DARK, _GEOS[:3], _specification()),
            exposed_geos=_GEOS[3:],
        )
        with self.assertRaisesRegex(ValueError, "record the exposed arm"):
            _analyze(settings, _GEOS[4:])

    def test_all_other_geos_analyzes_the_saved_arm(self) -> None:
        settings = replace(
            _settings(Intervention.GO_DARK, _GEOS[:3], _specification()),
            exposed_geos=_GEOS[3:-1],
        )
        with self.assertWarnsRegex(SCMToolsWarning, "outside the saved arms"):
            analysis = _analyze(settings, ALL_OTHER_GEOS)
        self.assertEqual(analysis.exposed_geos, _GEOS[3:-1])
        self.assertNotIn(_GEOS[-1], analysis.donor_geos)
        self.assertTrue(any(_GEOS[-1] in w for w in analysis.validity_warnings))
        # Clearing the saved arm analyzes every panel geo outside the holdout.
        everything = _analyze(replace(settings, exposed_geos=None), ALL_OTHER_GEOS)
        self.assertEqual(everything.exposed_geos, _GEOS[3:])

    def test_switched_geos_are_left_out_with_a_warning(self) -> None:
        settings = replace(
            _settings(Intervention.GO_DARK, _GEOS[:3], _specification()),
            exposed_geos=_GEOS[3:],
            switched_geos=[_GEOS[2], _GEOS[-1]],
        )
        with self.assertWarnsRegex(SCMToolsWarning, "switched arms") as caught:
            analysis = _analyze(settings, ALL_OTHER_GEOS)
        self.assertEqual(analysis.holdout_geos, _GEOS[:2])
        self.assertEqual(analysis.exposed_geos, _GEOS[3:-1])
        self.assertEqual(analysis.settings.exposed_geos, _GEOS[3:])
        self.assertNotIn(_GEOS[-1], analysis.donor_geos)
        self.assertIn(
            str(caught.warning).removeprefix("GeoLift: "), analysis.validity_warnings
        )
        elsewhere = replace(settings, switched_geos=["com-999"])
        quiet = _analyze(elsewhere, ALL_OTHER_GEOS)
        self.assertFalse(any("switched arms" in w for w in quiet.validity_warnings))

    def test_switched_geos_that_empty_an_arm_raise_naming_them(self) -> None:
        settings = replace(
            _settings(Intervention.GO_DARK, _GEOS[:2], _specification()),
            exposed_geos=_GEOS[2:],
            switched_geos=_GEOS[:2],
        )
        message = rf"every geo in the holdout switched.*{_GEOS[0]}"
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", SCMToolsWarning)
            with self.assertRaisesRegex(ValueError, message):
                _analyze(settings, ALL_OTHER_GEOS)

    def test_a_saved_geo_missing_from_the_panel_raises(self) -> None:
        settings = replace(
            _settings(Intervention.GO_DARK, _GEOS[:3], _specification()),
            exposed_geos=_GEOS[3:],
        )
        panel = _panel(_HISTORY_DAYS + _STUDY_DAYS)
        with self.assertRaisesRegex(ValueError, "1 missing"):
            _analyze(settings, ALL_OTHER_GEOS, panel[panel["geo"] != _GEOS[-1]])

    def test_a_geo_excluded_at_design_stays_out_of_the_analysis(self) -> None:
        excluded = _GEOS[-1]
        design = design_geo_study(
            GeoDesignConfig(
                panel=_panel(_HISTORY_DAYS),
                outcome_var="y",
                geo_var="geo",
                date_var="ds",
                intervention=Intervention.GO_DARK,
                holdout_share=0.25,
                training_periods=40,
                test_periods=10,
                excluded_geos=[excluded],
                inference=[Placebo(ci_method="clt")],
            )
        )
        settings = SavedSettings.from_design(design, start_time=_START, end_time=_END)
        self.assertEqual(settings.exposed_geos, design.exposed_geos)
        self.assertNotIn(excluded, settings.exposed_geos or ())
        analysis = _analyze(settings, ALL_OTHER_GEOS)
        self.assertNotIn(excluded, (*analysis.treated_geos, *analysis.donor_geos))
        self.assertTrue(any(excluded in w for w in analysis.validity_warnings))

    def test_mixed_known_levels_need_an_opt_in(self) -> None:
        panel = _panel(_HISTORY_DAYS + _STUDY_DAYS).replace({"geo": {_GEOS[-1]: "r-1"}})
        exposed = (*_GEOS[3:-1], "r-1")
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], _specification())
        with self.assertRaisesRegex(ValueError, "allow_mixed_levels=True"):
            _analyze(settings, exposed, panel)
        with self.assertWarnsRegex(
            SCMToolsWarning,
            "areas at different levels can overlap, so the effect may be biased",
        ) as caught:
            analysis = _analyze(settings, exposed, panel, allow_mixed_levels=True)
        self.assertEqual(analysis.geo_levels, ("Comscore market", "US state"))
        self.assertEqual(
            analysis.validity_warnings, (str(caught.warning).removeprefix("GeoLift: "),)
        )
        record = _strict(analysis.to_json())
        self.assertEqual(record["geo"]["levels"], ["Comscore market", "US state"])
        self.assertEqual(
            record["validity_warnings"],
            [str(caught.warning).removeprefix("GeoLift: ")],
        )


def _defaulted(estimator: str) -> dict[str, Any]:
    return {**_specification(estimator), "estimator_default": True}


def _quiet_analyze(
    settings: SavedSettings, exposed: Sequence[str], **options: Any
) -> tuple[GeoAnalysis, list[str]]:
    """The analysis and the text of every Python warning it raised."""
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        analysis = _analyze(settings, exposed, **options)
    return analysis, [str(w.message) for w in caught]


class RoutingTest(unittest.TestCase):
    def test_an_unsaved_or_defaulted_estimator_is_chosen_by_rolling_origin(
        self,
    ) -> None:
        holdout = SavedSettings.from_holdout(
            holdout_geos=_GEOS[:6],
            start_time=_START,
            end_time=_END,
            intervention=Intervention.LAUNCH,
        )
        unsaved = "no estimator was saved, so rolling-origin cross-validation chose {}"
        defaulted = (
            f"the design used {DEFAULT_ESTIMATORS[1]}, GeoLift's default, so "
            "rolling-origin cross-validation chose {} for the analysis"
        )
        cases = {
            "from_holdout, one geo": (holdout, _GEOS[6:7], unsaved),
            "from_holdout, two geos": (holdout, _GEOS[6:8], unsaved),
            "defaulted, two geos": (
                _settings(
                    Intervention.LAUNCH, _GEOS[:6], _defaulted(DEFAULT_ESTIMATORS[1])
                ),
                _GEOS[6:8],
                defaulted,
            ),
        }
        for name, (settings, exposed, reason) in cases.items():
            with self.subTest(name):
                analysis, warned = _quiet_analyze(settings, exposed)
                explicit = _analyze(settings, exposed, selection="rolling_origin")
                record = analysis.selection
                assert record is not None
                self.assertEqual(record, explicit.selection)
                self.assertEqual(
                    (analysis.estimator, analysis.estimator_source),
                    (record["estimator"], "selected"),
                )
                self.assertFalse([w for w in warned if "cross-validation" in w])
                note = (
                    f"{reason.format(record['estimator'])}; pass `estimator=` to "
                    "fit one estimator instead."
                )
                self.assertIn(note, analysis.validity_warnings)
                self.assertIn(
                    f"Estimator          {record['estimator']}, chosen by "
                    "rolling_origin cross-validation",
                    analysis.summary().splitlines(),
                )
                result = analysis.result
                assert result is not None
                self.assertEqual(
                    (result.confidence_level, result.ci_tails), (0.95, "two")
                )

    def test_an_estimator_chosen_at_design_is_fitted_as_saved(self) -> None:
        chosen = {**_defaulted("SDID"), "estimator_default": False}
        cases = {"chosen": chosen, "no estimator_default": _specification("SDID")}
        for name, spec in cases.items():
            with self.subTest(name):
                settings = _settings(Intervention.LAUNCH, _GEOS[:6], spec)
                analysis, warned = _quiet_analyze(settings, _GEOS[6:8])
                self.assertEqual(
                    (analysis.estimator, analysis.estimator_source), ("SDID", "saved")
                )
                self.assertIsNone(analysis.selection)
                self.assertEqual(analysis.validity_warnings, ())
                self.assertEqual(warned, [])
                self.assertIn(
                    "Estimator          SDID, from the saved settings",
                    analysis.summary().splitlines(),
                )

    def test_a_departure_the_call_makes_still_warns(self) -> None:
        settings = _settings(
            Intervention.LAUNCH, _GEOS[:6], _defaulted(DEFAULT_ESTIMATORS[1])
        )
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            analysis = _analyze(settings, _GEOS[6:8], confidence_level=0.9)
        departs = [
            str(w.message).removeprefix("GeoLift: ")
            for w in caught
            if "departs" in str(w.message)
        ]
        self.assertEqual(len(departs), 1)
        self.assertIn("confidence_level 0.9", departs[0])
        self.assertNotIn("estimator", departs[0])
        self.assertEqual(analysis.estimator_source, "selected")
        self.assertIn(departs[0], analysis.validity_warnings)

    def test_an_estimator_passed_at_analysis_skips_selection(self) -> None:
        settings = _settings(
            Intervention.LAUNCH, _GEOS[:6], _defaulted(DEFAULT_ESTIMATORS[1])
        )
        with self.assertWarnsRegex(SCMToolsWarning, "departs"):
            analysis = _analyze(settings, _GEOS[6:8], estimator="SDID")
        self.assertEqual(
            (analysis.estimator, analysis.estimator_source), ("SDID", "override")
        )
        self.assertIsNone(analysis.selection)

    def test_without_a_winner_the_default_routing_applies_with_a_note(self) -> None:
        empty = CVSelection(
            estimator=None,
            objective="rolling_origin",
            score=float("inf"),
            model=None,
            error="every candidate failed",
        )
        module = importlib.import_module(f"{geolift.__name__}.analysis")
        unsaved = _specification(None)
        one, more = DEFAULT_ESTIMATORS
        for exposed, estimator, spec, source in (
            (_GEOS[6:7], one, unsaved, "default"),
            (_GEOS[6:8], more, unsaved, "default"),
            (_GEOS[6:8], more, _defaulted(more), "saved"),
        ):
            with (
                self.subTest(estimator=estimator, source=source),
                mock.patch.object(module, "select_estimator_by_cv", return_value=empty),
            ):
                settings = _settings(Intervention.LAUNCH, _GEOS[:6], spec)
                analysis, warned = _quiet_analyze(settings, exposed)
                self.assertEqual(
                    (analysis.estimator, analysis.estimator_source), (estimator, source)
                )
                self.assertIsNone(analysis.aggregation_method)
                self.assertFalse([w for w in warned if "chose no estimator" in w])
                self.assertTrue(
                    any("chose no estimator" in w for w in analysis.validity_warnings)
                )

    def test_sc_with_several_treated_geos_takes_the_mean(self) -> None:
        settings = _settings(Intervention.LAUNCH, _GEOS[:6], _specification("SC"))
        analysis = _analyze(settings, _GEOS[6:9])
        self.assertEqual(analysis.aggregation_method, "mean")
        result = analysis.result
        assert result is not None
        self.assertEqual(result.n_treated_units, 1)

    def test_no_intercept_sc_variants_with_several_treated_geos_take_the_mean(
        self,
    ) -> None:
        for estimator in ("SC_noInt", "ASC_noInt"):
            with self.subTest(estimator):
                spec = _specification(estimator)
                settings = _settings(Intervention.LAUNCH, _GEOS[:6], spec)
                analysis = _analyze(settings, _GEOS[6:9])
                self.assertEqual(analysis.aggregation_method, "mean")
                result = analysis.result
                assert result is not None
                self.assertEqual(result.n_treated_units, 1)


class OverrideTest(unittest.TestCase):
    """The call's analysis choices win over the saved specification, and a
    change to a saved value warns."""

    def test_an_estimator_override_fits_it_with_its_own_defaults(self) -> None:
        placebo = _inference(Placebo(ci_method="clt"))
        saved = _settings(
            Intervention.GO_DARK,
            _GEOS[:3],
            {**_specification(inference=placebo), "inference_default": True},
        )
        with self.assertWarnsRegex(
            SCMToolsWarning,
            "departs from the saved specification: estimator 'SDID' instead of 'GSDID'",
        ) as caught:
            analysis = _analyze(saved, _GEOS[3:], estimator="SDID")
        self.assertEqual(
            (analysis.estimator, analysis.estimator_source), ("SDID", "override")
        )
        self.assertIn(
            str(caught.warning).removeprefix("GeoLift: "), analysis.validity_warnings
        )
        # The saved placebo was GSDID's; SDID gets its own default inference.
        reference = _analyze(
            _settings(
                Intervention.GO_DARK,
                _GEOS[:3],
                {**_specification("SDID"), "inference": None},
            ),
            _GEOS[3:],
        )
        result, expected = analysis.result, reference.result
        assert result is not None and expected is not None
        self.assertEqual(result.method, expected.method)
        self.assertEqual(result.ci, expected.ci)

    def test_passing_the_saved_estimator_changes_nothing(self) -> None:
        placebo = _inference(Placebo(ci_method="clt"))
        settings = _settings(
            Intervention.GO_DARK, _GEOS[:3], _specification(inference=placebo)
        )
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            analysis = _analyze(settings, _GEOS[3:], estimator="GSDID")
        self.assertFalse([w for w in caught if "departs" in str(w.message)])
        self.assertEqual(
            (analysis.estimator, analysis.estimator_source), ("GSDID", "saved")
        )
        result = analysis.result
        assert result is not None
        self.assertEqual(result.method, "placebo")

    def test_same_cv_winner_keeps_the_design_time_default(self) -> None:
        # Simulate a file from a release with a different default engine.
        saved = {
            **_defaulted("GSDID"),
            "inference": _inference(Placebo(ci_method="clt")),
            "inference_default": True,
        }
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], saved)
        winner = CVSelection(
            estimator="GSDID", objective="rolling_origin", score=1.0, model=None
        )
        module = importlib.import_module(f"{geolift.__name__}.analysis")
        with mock.patch.object(module, "select_estimator_by_cv", return_value=winner):
            analysis = _analyze(settings, _GEOS[3:])
        assert analysis.result is not None
        self.assertEqual(analysis.result.method, "placebo")
        self.assertFalse(any("departs" in w for w in analysis.validity_warnings))

    def test_legacy_settings_keep_inference_when_estimator_changes(self) -> None:
        saved = _specification(inference=_inference(Placebo(ci_method="clt")))
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], saved)
        with self.assertWarnsRegex(SCMToolsWarning, "departs"):
            analysis = _analyze(settings, _GEOS[3:], estimator="SDID")
        assert analysis.result is not None
        self.assertEqual(analysis.result.method, "placebo")

    def test_selection_scores_and_fits_the_saved_sum(self) -> None:
        saved = {
            **_defaulted("GSDID"),
            "aggregation_method": "sum",
            "aggregation_default": False,
        }
        settings = _settings(Intervention.LAUNCH, _GEOS[:6], saved)
        analysis = _analyze(settings, _GEOS[6:9])
        assert analysis.result is not None and analysis.selection is not None
        self.assertEqual(analysis.aggregation_method, "sum")
        self.assertEqual(analysis.result.n_treated_units, 1)
        self.assertEqual(analysis.status, "inference_disabled")
        self.assertEqual(len(analysis.selection["candidates"]), 8)

    def test_a_new_estimator_drops_default_aggregation(self) -> None:
        saved = {
            **_specification("ASC"),
            "aggregation_method": "mean",
            "aggregation_default": True,
        }
        settings = _settings(Intervention.LAUNCH, _GEOS[:6], saved)
        with self.assertWarnsRegex(
            SCMToolsWarning, "aggregation_method dropped for 'GSDID'"
        ):
            analysis = _analyze(settings, _GEOS[6:9], estimator="GSDID")
        self.assertIsNone(analysis.aggregation_method)

    def test_older_settings_treat_the_saved_aggregation_as_a_default(self) -> None:
        # Saved before the flags: an ASC design on three geos filled in "mean".
        saved = {
            **_specification("ASC", inference=_inference(Placebo(ci_method="clt"))),
            "aggregation_method": "mean",
        }
        settings = _settings(Intervention.LAUNCH, _GEOS[:6], saved)
        sdid, _ = _quiet_analyze(settings, _GEOS[6:9], estimator="SDID")
        chosen, _ = _quiet_analyze(settings, _GEOS[6:9], selection="rolling_origin")
        for analysis in (sdid, chosen):
            assert analysis.result is not None
            self.assertIsNone(analysis.aggregation_method)
            self.assertEqual(analysis.result.n_treated_units, 3)
            self.assertEqual(analysis.result.method, "placebo")
        assert chosen.selection is not None
        self.assertEqual(len(chosen.selection["candidates"]), 4)

    def test_choosing_an_estimator_for_unsaved_settings_does_not_warn(self) -> None:
        settings = SavedSettings.from_holdout(
            holdout_geos=list(_GEOS[:1]),
            start_time=_START,
            end_time=_END,
            intervention=Intervention.GO_DARK,
        )
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            analysis = _analyze(settings, _GEOS[1:], estimator="SC")
        self.assertEqual(
            (analysis.estimator, analysis.estimator_source), ("SC", "override")
        )
        self.assertFalse([w for w in caught if "departs" in str(w.message)])

    def test_level_sides_inference_and_aggregation_overrides_reach_the_fit(
        self,
    ) -> None:
        settings = _settings(Intervention.LAUNCH, _GEOS[:6], _specification("ASC"))
        with self.assertWarnsRegex(SCMToolsWarning, "departs") as caught:
            analysis = _analyze(
                settings,
                _GEOS[6:9],
                confidence_level=0.9,
                ci_tails="lower",
                inference=[Placebo(ci_method="clt")],
                aggregation_method="sum",
            )
        message = str(caught.warning)
        for change in (
            "inference [placebo] instead of []",
            "confidence_level 0.9 instead of 0.95",
            "ci_tails 'lower' instead of 'two'",
            "aggregation_method 'sum' instead of None",
        ):
            self.assertIn(change, message)
        result = analysis.result
        assert result is not None
        self.assertEqual(analysis.status, "succeeded")
        self.assertEqual(result.method, "placebo")
        self.assertEqual((result.confidence_level, result.ci_tails), (0.9, "lower"))
        self.assertEqual(analysis.aggregation_method, "sum")
        self.assertEqual(result.aggregation_method, "sum")

    def test_empty_inference_disables_the_interval(self) -> None:
        placebo = _inference(Placebo(ci_method="clt"))
        settings = _settings(
            Intervention.GO_DARK, _GEOS[:1], _specification("ASC", inference=placebo)
        )
        with self.assertWarnsRegex(SCMToolsWarning, r"inference \[\] instead"):
            analysis = _analyze(settings, _GEOS[1:], inference=[])
        self.assertEqual(analysis.status, "inference_disabled")

    def test_selection_fits_the_cross_validated_winner_and_records_it(self) -> None:
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], _specification())
        with (
            warnings.catch_warnings(),
            contextlib.redirect_stdout(io.StringIO()) as stdout,
        ):
            warnings.simplefilter("ignore", SCMToolsWarning)
            analysis = _analyze(settings, _GEOS[3:], selection="rolling_origin")
        self.assertEqual(stdout.getvalue(), "")  # verbose=False drops fit reports
        record = analysis.selection
        assert record is not None
        scores = {c["model"]: c["score"] for c in record["candidates"]}
        self.assertEqual(set(scores), {"SDID", "SDID_noTW", "GSDID", "GSDID_noTW"})
        finite = {m: v for m, v in scores.items() if v is not None}
        self.assertEqual(record["estimator"], min(finite, key=finite.__getitem__))
        self.assertEqual(record["objective"], "rolling_origin")
        self.assertEqual(
            (analysis.estimator, analysis.estimator_source),
            (record["estimator"], "selected"),
        )
        lines = analysis.summary().splitlines()
        self.assertIn(
            f"Estimator          {record['estimator']}, chosen by rolling_origin "
            "cross-validation",
            lines,
        )
        self.assertTrue(
            any(line.startswith("Selection          rolling_origin") for line in lines)
        )
        payload = _strict(analysis.to_json())
        self.assertEqual(
            payload["analysis"]["selection"]["estimator"], record["estimator"]
        )

    def test_fission_selection_ignores_treated_post_outcomes(self) -> None:
        settings = SavedSettings.from_holdout(
            holdout_geos=["com-2001", "com-2002"],
            start_time=datetime(2030, 12, 16, 8, tzinfo=timezone.utc),
            end_time=datetime(2030, 12, 30, 8, tzinfo=timezone.utc),
            intervention=Intervention.GO_DARK,
        )
        panel = simulated_example_panel(seed=4)
        panel = panel.loc[(panel.geo <= "com-2007") & (panel.date >= "2030-11-11")]
        changed = panel.copy()
        changed.loc[
            (changed.geo == "com-2001") & (changed.date >= "2030-12-16"), "conversions"
        ] *= 2

        def analyze(data: pd.DataFrame) -> GeoAnalysis:
            return analyze_geo_study(
                data,
                settings,
                exposed=ALL_OTHER_GEOS,
                outcome_var="conversions",
                geo_var="geo",
                date_var="date",
                selection="full_fission",
                inference=[],
            )

        original, doubled = analyze(panel), analyze(changed)
        self.assertIsNotNone(original.selection)
        self.assertEqual(original.selection, doubled.selection)
        assert original.result is not None and doubled.result is not None
        self.assertGreater(
            doubled.result.att,
            original.result.att,
            "the final fit must see the treated post-period outcomes",
        )

    def test_a_selection_without_a_winner_fits_the_saved_estimator(self) -> None:
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], _specification())
        empty = CVSelection(
            estimator=None,
            objective="full_fission",
            score=float("inf"),
            model=None,
            error="every candidate failed",
        )
        module = importlib.import_module(f"{geolift.__name__}.analysis")
        with (
            mock.patch.object(module, "select_estimator_by_cv", return_value=empty),
            self.assertWarnsRegex(SCMToolsWarning, "chose no estimator"),
        ):
            analysis = _analyze(settings, _GEOS[3:], selection="full_fission")
        self.assertEqual(
            (analysis.estimator, analysis.estimator_source), ("GSDID", "saved")
        )
        assert analysis.selection is not None
        self.assertEqual(analysis.selection["error"], "every candidate failed")

    def test_refuses_conflicting_or_misnamed_choices(self) -> None:
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], _specification())
        neither = "neither `estimator` nor `aggregation_method`"
        cases: dict[str, tuple[dict[str, Any], str]] = {
            "with estimator": (
                {"estimator": "SDID", "selection": "rolling_origin"},
                neither,
            ),
            "with aggregation": (
                {"aggregation_method": "mean", "selection": "full_fission"},
                neither,
            ),
            "misspelled": ({"estimator": "gsdid"}, "'gsdid' is not an estimator"),
            "objective as estimator": (
                {"estimator": "full_fission"},
                "cross-validation objective.*chooses by rolling-origin "
                'cross-validation, or pass it `selection="full_fission"`',
            ),
        }
        for name, (options, message) in cases.items():
            with self.subTest(name), warnings.catch_warnings(record=True) as caught:
                warnings.simplefilter("always")
                with self.assertRaisesRegex(ValueError, message):
                    _analyze(settings, _GEOS[3:], **options)
            self.assertEqual(caught, [])  # raised before any warning


class SignTest(unittest.TestCase):
    """Signs stay raw: an effective campaign is positive under LAUNCH, where the
    exposed geos gain, and negative under GO_DARK, where the holdout loses."""

    def test_planted_effect_sign_under_both_interventions(self) -> None:
        holdout, exposed = _GEOS[:6], _GEOS[6:]
        for intervention, planted, effect in (
            (Intervention.LAUNCH, exposed, 10.0),
            (Intervention.GO_DARK, holdout, -10.0),
        ):
            with self.subTest(intervention.value):
                panel = _panel(
                    _HISTORY_DAYS + _STUDY_DAYS, planted=planted, effect=effect
                )
                settings = _settings(intervention, holdout, _specification())
                analysis = _analyze(settings, exposed, panel)
                self.assertEqual(analysis.treated_geos, tuple(sorted(planted)))
                result = analysis.result
                assert result is not None
                self.assertAlmostEqual(result.att, effect, delta=1.5)


class PayloadTest(unittest.TestCase):
    def test_one_sided_bound_is_inf_and_every_null_has_a_reason(self) -> None:
        spec = _specification(
            "ASC", inference=_inference(Placebo(ci_method="clt")), ci_tails="lower"
        )
        settings = _settings(Intervention.GO_DARK, _GEOS[:1], spec)
        record = _strict(_analyze(settings, _GEOS[1:]).to_json())
        self.assertEqual(record["schema_version"], 2)
        self.assertEqual(record["status"], "succeeded")
        self.assertIsNone(record["reason"])
        headline = record["result"]["headline"]
        self.assertEqual(headline["upper_ci"], "Infinity")
        self.assertIsInstance(headline["lower_ci"], float)
        nulls = {name for name, value in headline.items() if value is None}
        self.assertEqual(set(record["unavailable"]), nulls)

    def test_disabled_inference_gives_each_null_its_reason(self) -> None:
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], _specification())
        analysis = _analyze(settings, _GEOS[3:])
        self.assertEqual(analysis.status, "inference_disabled")
        record = _strict(analysis.to_json())
        headline = record["result"]["headline"]
        self.assertIsInstance(headline["att"], float)
        for name in ("lower_ci", "upper_ci", "se", "p_value", "is_significant"):
            with self.subTest(name):
                self.assertIsNone(headline[name])
                self.assertIn("inference=[]", record["unavailable"][name])

    def test_undefined_relative_effect_is_null_with_its_reason(self) -> None:
        panel = _panel(_HISTORY_DAYS + _STUDY_DAYS, level=-500.0)
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], _specification())
        record = _strict(_analyze(settings, _GEOS[3:], panel).to_json())
        self.assertIsNone(record["result"]["headline"]["relative_att"])
        self.assertIn("not positive", record["unavailable"]["relative_att"])

    def test_failed_fit_is_null_with_its_reason(self) -> None:
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], _specification())
        with mock.patch.object(
            GSDIDModel, "fit", side_effect=NumericalError("did not converge")
        ):
            analysis = _analyze(settings, _GEOS[3:])
        self.assertEqual(analysis.status, "fit_failed")
        self.assertIsNone(analysis.result)
        record = _strict(analysis.to_json())
        self.assertIsNone(record["result"])
        self.assertEqual(record["reason"], "NumericalError: did not converge")
        self.assertEqual(record["unavailable"], {"result": record["reason"]})


class PlotTest(unittest.TestCase):
    def test_plot_names_the_treated_arm_in_geo_words(self) -> None:
        for intervention, holdout, estimator, label, counts in (
            (
                Intervention.GO_DARK,
                _GEOS[:3],
                "GSDID",
                "Holdout Geos (Mean)",
                "3 Holdout Geos & 9 Donor Geos",
            ),
            (
                Intervention.LAUNCH,
                _GEOS[:9],
                "GSDID",
                "Exposed Geos (Mean)",
                "3 Exposed Geos & 9 Donor Geos",
            ),
            (
                Intervention.GO_DARK,
                _GEOS[:1],
                None,
                "Holdout Geo",
                "1 Holdout Geo & 11 Donor Geos",
            ),
        ):
            with self.subTest(intervention=intervention, n_holdout=len(holdout)):
                settings = _settings(intervention, holdout, _specification(estimator))
                analysis = _analyze(settings, _GEOS[len(holdout) :])
                with mock.patch.object(go.Figure, "show", autospec=True) as show:
                    analysis.plot(show_weighted_donor_trends=False)
                main = show.call_args_list[0].args[0]
                self.assertIn(label, [trace.name for trace in main.data])
                self.assertIn(counts, main.layout.title.text)
                self.assertNotIn("_model", repr(analysis))
                self.assertNotIn("_model", analysis.to_json())

    def test_plot_puts_geo_words_under_a_config_and_the_call(self) -> None:
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], _specification())
        analysis = _analyze(settings, _GEOS[3:])
        geo = {
            "treated_unit": "Holdout Geo",
            "treated_units": "Holdout Geos",
            "donor_unit": "Donor Geo",
            "donor_units": "Donor Geos",
            "donor": "Donor Geo",
            "donors": "Donor Geos",
            "donor_placebos": "Donor Geo Placebos",
            "period": "Day",
            "periods": "Days",
        }
        with mock.patch.object(type(analysis._model), "plot") as plot:
            analysis.plot(style="classic")
            analysis.plot(
                config=PlotConfig(labels={"donors": "Markets"}, width=800),
                labels={"counterfactual": "SC"},
                treated_label="T",
            )
        first, second = (call.kwargs for call in plot.call_args_list)
        self.assertEqual(first["style"], "classic")
        self.assertEqual(first["config"].as_kwargs(), {"labels": geo})
        self.assertEqual(
            second["config"].as_kwargs(),
            {"width": 800, "labels": {**geo, "donors": "Markets"}},
        )
        self.assertEqual(
            (second["style"], second["labels"], second["treated_label"]),
            ("geolift", {"counterfactual": "SC"}, "T"),
        )

    def test_plot_draws_the_scmtools_figures(self) -> None:
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], _specification())
        analysis = _analyze(settings, _GEOS[3:])
        self.assertIsNone(analysis.plot(show_figures=False, save_figures=False))

    def test_a_failed_fit_cannot_be_plotted(self) -> None:
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], _specification())
        with mock.patch.object(
            GSDIDModel, "fit", side_effect=NumericalError("did not converge")
        ):
            analysis = _analyze(settings, _GEOS[3:])
        with self.assertRaisesRegex(ValueError, "did not converge"):
            analysis.plot()


def _meta(*replies: tuple[int, dict[str, Any]]) -> mock.Mock:
    """Stands in for `submission._send`, answering each call with the next reply."""
    return mock.Mock(side_effect=[(s, json.dumps(b).encode()) for s, b in replies])


def _record(end: datetime) -> dict[str, Any]:
    """Study 555 as `GET /<STUDY_ID>` returns it, ending at `end`."""
    iso = "%Y-%m-%dT%H:%M:%S%z"
    return {
        "id": "555",
        "name": "Study",
        "type": "GEO_LIFT",
        "start_time": _START.strftime(iso),
        "end_time": end.strftime(iso),
        "updated_time": (_START - timedelta(days=7)).strftime(iso),
    }


class MetaRecordTest(unittest.TestCase):
    _HOLDOUT = _GEOS[:2]
    _CELLS = {"data": [{"id": "777", "exclusion_geo": list(_HOLDOUT)}]}

    def _submitted(self, **fields: Any) -> SavedSettings:
        settings = _settings(Intervention.GO_DARK, self._HOLDOUT, _specification())
        return replace(settings, study_id="555", **fields)

    def test_without_a_connection_the_summary_flags_the_unchecked_settings(
        self,
    ) -> None:
        with (
            mock.patch.object(geolift.submission, "_send") as send,
            self.assertWarnsRegex(SCMToolsWarning, "not checked against Meta's"),
        ):
            analysis = _analyze(self._submitted(), _GEOS[2:])
        send.assert_not_called()
        self.assertEqual(analysis.meta_record, "not_checked")
        self.assertEqual(analysis.post_end_ds, pd.Timestamp(_END_DAY))
        self.assertIn("connection=CONNECTION", analysis.validity_warnings[0])
        fit, record = analysis.summary().splitlines()[0:4:3]
        self.assertTrue(fit.startswith("Fit "))
        self.assertRegex(record, r"^Meta's record +not checked; pass connection=")
        unsubmitted = _analyze(replace(self._submitted(), study_id=None), _GEOS[2:])
        self.assertIsNone(unsubmitted.meta_record)
        self.assertNotIn("Meta's record", unsubmitted.summary())

    def test_a_connection_reads_the_study_and_analyzes_meta_s_record(self) -> None:
        earlier = _END - timedelta(days=2)
        connection = Connection(access_token="t")
        for end, check in ((_END, "matched"), (earlier, "followed")):
            send = _meta((200, _record(end)), (200, self._CELLS))
            with (
                self.subTest(check),
                mock.patch.object(geolift.submission, "_send", send),
            ):
                analysis = _analyze(self._submitted(), _GEOS[2:], connection=connection)
                self.assertEqual(analysis.meta_record, check)
                self.assertEqual(analysis.settings.end_time, end)
                self.assertIn(
                    "checked; " if check == "matched" else "now follow it",
                    analysis.summary().splitlines()[3],
                )
        self.assertEqual(analysis.post_end_ds, pd.Timestamp("2026-03-03"))
        self.assertIn("end_time", analysis.validity_warnings[0])

    def test_a_stopped_study_is_not_read_and_one_that_never_ran_is_refused(
        self,
    ) -> None:
        stop = _START + timedelta(days=10)
        with mock.patch.object(geolift.submission, "_send") as send:
            analysis = _analyze(
                self._submitted(end_time=stop, canceled_time=stop), _GEOS[2:]
            )
            with self.assertRaisesRegex(ValueError, "before its start.*never ran"):
                _analyze(
                    self._submitted(canceled_time=_START - timedelta(days=1)),
                    _GEOS[2:],
                )
        send.assert_not_called()
        self.assertEqual(analysis.meta_record, "stopped")
        self.assertEqual(analysis.post_end_ds, pd.Timestamp("2026-03-01"))

    def test_a_failed_read_says_how_to_go_on(self) -> None:
        hidden = {
            "error": {
                "message": "Unsupported get request",
                "code": 100,
                "error_subcode": 33,
            }
        }
        with (
            mock.patch.object(geolift.submission, "_send", _meta((400, hidden))),
            self.assertRaises(geolift.StudyDeclarationAPIError) as caught,
        ):
            _analyze(
                self._submitted(), _GEOS[2:], connection=Connection(access_token="t")
            )
        error = caught.exception
        self.assertRegex(
            str(error), "check the settings failed.*leave out `connection`"
        )
        assert error.hint is not None
        self.assertEqual(str(error).splitlines()[-1], error.hint)
        self.assertIsInstance(error.__cause__, geolift.StudyDeclarationAPIError)


class CallerErrorTest(unittest.TestCase):
    def test_caller_errors_raise(self) -> None:
        settings = _settings(Intervention.LAUNCH, _GEOS[:6], _specification())
        before_start = _panel(_HISTORY_DAYS)
        full = _panel(_HISTORY_DAYS + _STUDY_DAYS)
        cases: dict[str, tuple[type[Exception], Sequence[str], pd.DataFrame | None]] = {
            "arms overlap": (ValueError, _GEOS[5:], None),
            "geo missing from the arms": (ValueError, _GEOS[7:], full),
            "panel ends before the start": (ValueError, _GEOS[6:], before_start),
            "bare string": (TypeError, "com-506", None),
        }
        for name, (error, exposed, panel) in cases.items():
            with self.subTest(name), warnings.catch_warnings():
                warnings.simplefilter("ignore", SCMToolsWarning)
                with self.assertRaises(error):
                    _analyze(settings, exposed, panel)

    def test_a_bad_override_raises_before_the_fit(self) -> None:
        settings = _settings(Intervention.LAUNCH, _GEOS[:6], _specification())
        cases: tuple[tuple[dict[str, Any], type[Exception], str], ...] = (
            ({"confidence_level": "0.9"}, TypeError, "`confidence_level`"),
            ({"confidence_level": True}, TypeError, "`confidence_level`"),
            ({"confidence_level": 1.5}, ValueError, "`confidence_level`"),
        )
        analysis = importlib.import_module(f"{geolift.__name__}.analysis")
        for override, error, message in cases:
            with (
                self.subTest(override),
                mock.patch.object(analysis, "_checked_against_meta") as read,
                self.assertRaisesRegex(error, message),
            ):
                _analyze(settings, _GEOS[6:], **override)
            read.assert_not_called()

    def test_an_unexpected_fit_error_raises(self) -> None:
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], _specification())
        with (
            mock.patch.object(GSDIDModel, "fit", side_effect=KeyError("missing")),
            self.assertRaises(KeyError),
        ):
            _analyze(settings, _GEOS[3:])


class SummaryTest(unittest.TestCase):
    _PLACEBO: list[dict[str, Any]] = _inference(Placebo(ci_method="clt"))

    def _go_dark(self) -> GeoAnalysis:
        holdout = _GEOS[:3]
        panel = _panel(_HISTORY_DAYS + _STUDY_DAYS, planted=holdout, effect=-10.0)
        spec = _specification(inference=self._PLACEBO)
        settings = _settings(Intervention.GO_DARK, holdout, spec)
        return _analyze(settings, _GEOS[3:], panel)

    def test_an_ok_analysis_reads_in_reader_words(self) -> None:
        analysis = self._go_dark()
        result = analysis.result
        assert result is not None
        self.assertEqual(
            analysis.summary(),
            "Fit                succeeded: fit and interval available\n"
            "                   (possible outcomes: succeeded, fit failed, no interval,\n"
            "                   inference turned off)\n"
            "Estimator          GSDID, from the saved settings\n"
            "Treated            3 holdout geos: com-500, com-501, com-502\n"
            "Donors             9 exposed geos: com-503, com-504, com-505, com-506, "
            "com-507, com-508,\n"
            "                   com-509, com-510, com-511\n"
            "Study days         2026-02-20 to 2026-03-05 (14 days)\n"
            "Effect             ATT = -10.0315  95% CI [-10.3766, -9.6865]  "
            "(placebo, CLT interval)  significant\n"
            "Relative effect    -8.72%  95% CI [-9.02%, -8.42%]\n"
            "Validity warnings  none",
        )
        self.assertEqual(repr(analysis), analysis.summary())

    def test_a_study_day_absent_for_every_geo_is_counted_and_recorded(self) -> None:
        holdout = _GEOS[:3]
        panel = _panel(_HISTORY_DAYS + _STUDY_DAYS, planted=holdout, effect=-10.0)
        panel = panel[panel["ds"] != pd.Timestamp("2026-02-25")]
        spec = _specification(inference=self._PLACEBO)
        message = (
            "1 day is absent for every geo and skipped, e.g. ['2026-02-25']; periods "
            "count only the days the panel has. 1 of them is in the study period, "
            "so the effect covers 1 fewer day."
        )
        with self.assertWarnsRegex(SCMToolsWarning, "1 day is absent for every geo"):
            analysis = _analyze(
                _settings(Intervention.GO_DARK, holdout, spec), _GEOS[3:], panel
            )
        self.assertIn(message, analysis.validity_warnings)
        lines = analysis.summary().splitlines()
        self.assertIn(
            "Study days         2026-02-20 to 2026-03-05 (13 of 14 days; 1 absent "
            "for every geo)",
            lines,
        )
        self.assertIn("Validity warnings  1", lines)

    def test_a_day_absent_for_every_geo_warns_once_under_selection(self) -> None:
        holdout = _GEOS[:3]
        panel = _panel(_HISTORY_DAYS + _STUDY_DAYS, planted=holdout, effect=-10.0)
        panel = panel[panel["ds"] != pd.Timestamp("2026-02-01")]
        settings = _settings(Intervention.GO_DARK, holdout, _specification(None))
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            analysis = _analyze(settings, _GEOS[3:], panel)
        raised = [str(w.message) for w in caught]
        self.assertEqual(analysis.estimator_source, "selected")
        self.assertEqual(
            sum("absent for every geo" in text for text in raised), 1, raised
        )
        self.assertFalse(any("unevenly spaced" in text for text in raised))
        self.assertFalse(
            any("unevenly spaced" in text for text in analysis.validity_warnings)
        )

    def test_an_aggregated_fit_says_how_in_its_own_row(self) -> None:
        holdout = _GEOS[:3]
        panel = _panel(_HISTORY_DAYS + _STUDY_DAYS, planted=holdout, effect=-10.0)
        spec = {
            **_specification("ASC", inference=self._PLACEBO),
            "aggregation_method": "sum",
        }
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", SCMToolsWarning)
            analysis = _analyze(
                _settings(Intervention.GO_DARK, holdout, spec), _GEOS[3:], panel
            )
        lines = analysis.summary().splitlines()
        self.assertIn(
            "Effect             ATT = -30.0684  95% CI [-30.8156, -29.3211]  "
            "(placebo, CLT interval)  significant",
            lines,
        )
        self.assertIn("Aggregation        3 holdout geos summed into one (sum)", lines)

    def test_the_interval_label_shows_the_exact_level(self) -> None:
        holdout = _GEOS[:3]
        panel = _panel(_HISTORY_DAYS + _STUDY_DAYS, planted=holdout, effect=-10.0)
        spec = {**_specification(inference=self._PLACEBO), "confidence_level": 0.975}
        analysis = _analyze(
            _settings(Intervention.GO_DARK, holdout, spec), _GEOS[3:], panel
        )
        self.assertIn("Relative effect    -8.72%  97.5% CI [", analysis.summary())

    def test_a_one_sided_launch_with_a_warning(self) -> None:
        panel = _panel(_HISTORY_DAYS + _STUDY_DAYS)
        panel.loc[panel["geo"] == _GEOS[0], "y"] *= 50.0
        spec = _specification("ASC", inference=self._PLACEBO, ci_tails="lower")
        settings = _settings(Intervention.LAUNCH, _GEOS[:11], spec)
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", SCMToolsWarning)
            analysis = _analyze(settings, _GEOS[11:], panel)
        self.assertEqual(
            analysis.summary(),
            "Fit                succeeded: fit and interval available\n"
            "                   (possible outcomes: succeeded, fit failed, no interval,\n"
            "                   inference turned off)\n"
            "Estimator          ASC, from the saved settings\n"
            "Treated            1 exposed geo: com-511\n"
            "Donors             11 holdout geos: com-500, com-501, com-502, com-503, "
            "com-504,\n"
            "                   com-505, com-506, com-507, com-508, com-509, com-510\n"
            "Study days         2026-02-20 to 2026-03-05 (14 days)\n"
            "Effect             ATT = 0.1311  95% one-sided CI [-0.1872, inf)  "
            "(placebo, CLT interval)  not significant\n"
            "Relative effect    0.05%  95% one-sided CI [-0.07%, inf)\n"
            "Validity warnings  1",
        )

    def test_a_failed_fit(self) -> None:
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], _specification())
        with mock.patch.object(
            GSDIDModel, "fit", side_effect=NumericalError("did not converge")
        ):
            analysis = _analyze(settings, _GEOS[3:])
        self.assertEqual(
            analysis.summary(),
            "Fit                fit failed: NumericalError: did not converge\n"
            "                   (possible outcomes: succeeded, fit failed, no interval,\n"
            "                   inference turned off)\n"
            "Estimator          GSDID, from the saved settings\n"
            "Treated            3 holdout geos: com-500, com-501, com-502\n"
            "Donors             9 exposed geos: com-503, com-504, com-505, com-506, "
            "com-507, com-508,\n"
            "                   com-509, com-510, com-511\n"
            "Study days         2026-02-20 to 2026-03-05 (14 days)\n"
            "Effect             unavailable: NumericalError: did not converge\n"
            "Relative effect    unavailable: NumericalError: did not converge\n"
            "Validity warnings  none",
        )

    def test_unavailable_inference(self) -> None:
        with (
            warnings.catch_warnings(),
            mock.patch.object(Placebo, "run", side_effect=RuntimeError("no draws")),
            contextlib.redirect_stdout(io.StringIO()),
        ):
            warnings.simplefilter("ignore", SCMToolsWarning)
            analysis = self._go_dark()
        self.assertEqual(
            analysis.summary(),
            "Fit                no interval: RuntimeError: no draws\n"
            "                   (possible outcomes: succeeded, fit failed, no interval,\n"
            "                   inference turned off)\n"
            "Estimator          GSDID, from the saved settings\n"
            "Treated            3 holdout geos: com-500, com-501, com-502\n"
            "Donors             9 exposed geos: com-503, com-504, com-505, com-506, "
            "com-507, com-508,\n"
            "                   com-509, com-510, com-511\n"
            "Study days         2026-02-20 to 2026-03-05 (14 days)\n"
            "Effect             ATT = -10.0315  no interval\n"
            "Relative effect    -8.72%  CI unavailable: RuntimeError: no draws\n"
            "Validity warnings  1",
        )

    def test_without_an_interval_the_p_value_gives_the_verdict(self) -> None:
        """An effect that grows over the study fits no constant shift, so the
        MSPE-ratio inversion returns no interval and the p-value decides."""
        holdout = _GEOS[5:6]
        panel = _panel(_HISTORY_DAYS + _STUDY_DAYS)
        study = (panel["geo"] == holdout[0]) & (panel["ds"] >= _START_DAY)
        panel.loc[study, "y"] -= 3.0 * np.arange(1, _STUDY_DAYS + 1)
        placebo = Placebo(ci_method="inversion", metric="mspe_ratio")
        # With 11 donors no placebo p-value is below 1/12, so at 95% nothing is
        # rejected and the interval is the whole line.
        for level, significant, interval, verdict in (
            (
                0.9,
                None,
                "no 90% CI",
                "effect detected (p = 0.08333), its average not tested",
            ),
            (0.95, False, "95% CI (-inf, inf)", "not significant"),
        ):
            spec = _specification("SC_noInt", inference=_inference(placebo))
            spec["confidence_level"] = level
            settings = _settings(Intervention.GO_DARK, holdout, spec)
            exposed = [geo for geo in _GEOS if geo not in holdout]
            analysis = _analyze(settings, exposed, panel)
            result = analysis.result
            assert result is not None
            effect = next(
                line
                for line in analysis.summary().splitlines()
                if line.startswith("Effect")
            )
            with self.subTest(level=level):
                self.assertIs(result.is_significant, significant)
                self.assertIn(f"  {interval}  (placebo[inversion], ", effect)
                self.assertTrue(effect.endswith(f")  {verdict}"), effect)


class PackageTest(unittest.TestCase):
    def test_exports(self) -> None:
        self.assertIs(geolift.analyze_geo_study, analyze_geo_study)
        self.assertIs(geolift.GeoAnalysis, GeoAnalysis)
        self.assertIs(geolift.SelectionRecord, SelectionRecord)


class NoEngineNameTest(unittest.TestCase):
    """A GeoLift user never sees "SCMTools": every entry point carries GeoLift's
    boundary, and what SCMTools warns or raises inside it reads "GeoLift: ...",
    including what the stored notes and summaries say."""

    def test_every_entry_point_carries_geolift_boundary(self) -> None:
        unwrapped = []
        for name in geolift.__all__:
            obj = getattr(geolift, name)
            if inspect.isfunction(obj):
                members = {name: obj}
            elif inspect.isclass(obj) and obj.__module__.startswith(geolift.__name__):
                if issubclass(obj, (BaseException, Enum)) or is_typeddict(obj):
                    continue
                members = {
                    f"{name}.{m}": getattr(obj, m)
                    for m in ("__init__", *dir(obj))
                    if (m == "__init__" or not m.startswith("_"))
                    and inspect.isfunction(inspect.getattr_static(obj, m))
                }
            else:
                continue
            unwrapped += [
                label
                for label, call in members.items()
                if getattr(call, "_call_boundary", None) != "GeoLift"
            ]
        self.assertEqual(unwrapped, [])

    def test_engine_warnings_and_errors_read_geolift(self) -> None:
        panel = _panel(_HISTORY_DAYS + _STUDY_DAYS)
        panel.loc[panel["geo"] == _GEOS[-1], "y"] *= 50.0
        settings = _settings(Intervention.GO_DARK, _GEOS[:3], _specification())
        shown: list[str] = []
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            design = design_geo_study(
                GeoDesignConfig(
                    panel=panel,
                    outcome_var="y",
                    geo_var="geo",
                    date_var="ds",
                    intervention=Intervention.GO_DARK,
                    training_periods=13,
                    test_periods=7,
                    holdout_share=0.25,
                    max_geo_share=1.0,
                )
            )
            analysis = _analyze(settings, _GEOS[3:], panel)
            analysis.plot(show_figures=False)
        shown += [str(w.message) for w in caught]
        for bad in (
            lambda: GeoDesignConfig(
                panel=panel,
                outcome_var="y",
                geo_var="geo",
                date_var="ds",
                intervention=Intervention.GO_DARK,
                training_periods=56,
                test_periods=14,
                holdout_share=0.25,
                confidence_level=1.5,
            ),
            lambda: analysis.plot(show_figure=False),
        ):
            with self.assertRaises((ValueError, TypeError)) as raised:
                bad()
            shown.append(str(raised.exception))
        stored = [
            *design.validity_warnings,
            design.summary(),
            *analysis.validity_warnings,
            analysis.summary(),
        ]

        self.assertTrue(any(text.startswith("GeoLift: ") for text in shown), shown)
        self.assertEqual([text for text in shown + stored if "SCMTools" in text], [])
