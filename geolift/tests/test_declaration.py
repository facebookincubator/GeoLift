# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import json
import os
import tempfile
import unittest
import warnings
from collections.abc import Sequence
from dataclasses import replace
from datetime import datetime, timedelta, timezone
from typing import Any, cast
from unittest import mock
from zoneinfo import ZoneInfo

import numpy as np
import pandas as pd

from ..declaration import SavedSettings, StudyCell, StudyDeclaration
from ..design import (
    DEFAULT_ESTIMATORS,
    design_geo_study,
    GeoDesignConfig,
    GeoDesignResult,
    Intervention,
)
from ..scmtools import SCMToolsWarning
from ..submission import GeoStudy, reconcile_settings

_START = datetime(2027, 3, 1, 8, tzinfo=timezone.utc)
_END = _START + timedelta(days=28)
_STOP = _START + timedelta(days=3)
_NOW = datetime(2026, 11, 4, tzinfo=timezone.utc)


def _cell(
    exclusion_geo: Sequence[str] = ("com-2001", "r-3847"),
    adaccounts: Sequence[str] = ("123",),
    campaigns: Sequence[str] = (),
) -> StudyCell:
    return StudyCell(
        name="test group",
        exclusion_geo=exclusion_geo,
        adaccounts=adaccounts,
        campaigns=campaigns,
    )


def _declaration(
    start_time: datetime = _START,
    end_time: datetime = _END,
    description: str | None = None,
) -> StudyDeclaration:
    return StudyDeclaration(
        name="My geo lift study",
        description=description,
        start_time=start_time,
        end_time=end_time,
        cell=_cell(),
    )


def _design_panel() -> pd.DataFrame:
    rng = np.random.default_rng(0)
    days = pd.date_range("2026-01-01", periods=30, freq="D")
    rows = [
        {"geo": f"com-{500 + i}", "ds": day, "y": 100.0 * (i + 1) + rng.normal()}
        for i in range(8)
        for day in days
    ]
    return pd.DataFrame(rows)


def _design(intervention: Intervention, training_periods: int = 24) -> GeoDesignResult:
    return design_geo_study(
        GeoDesignConfig(
            panel=_design_panel(),
            outcome_var="y",
            geo_var="geo",
            date_var="ds",
            intervention=intervention,
            holdout_share=0.25,
            training_periods=training_periods,
            test_periods=6,
            inference=[],
        )
    )


def _settings(**overrides: Any) -> SavedSettings:
    fields: dict[str, Any] = {
        "holdout_geos": ["com-2001", "r-3847"],
        "start_time": _START,
        "end_time": _END,
        "intervention": "GO_DARK",
        "specification": {"estimator": "GSDID", "confidence_level": 0.95},
        **overrides,
    }
    return SavedSettings(**fields)


class StudyCellTest(unittest.TestCase):
    def test_stores_tuples_and_serializes_set_entities_only(self) -> None:
        cell = _cell(campaigns=["9"])
        self.assertEqual(cell.exclusion_geo, ("com-2001", "r-3847"))
        self.assertEqual(
            cell.to_dict(),
            {
                "name": "test group",
                "adaccounts": ["123"],
                "campaigns": ["9"],
                "exclusion_geo": ["com-2001", "r-3847"],
            },
        )

    def test_construction_needs_a_holdout_and_the_payload_rejects_repeats(
        self,
    ) -> None:
        with self.assertRaisesRegex(ValueError, "at least one"):
            _cell(exclusion_geo=[])
        declaration = StudyDeclaration(
            name="s", start_time=_START, end_time=_END, cell=_cell(["com-1"] * 2)
        )
        with self.assertRaisesRegex(ValueError, "repeats"):
            declaration.to_payload(now=_NOW)

    def test_the_payload_leaves_the_code_count_to_the_api(self) -> None:
        codes = [f"com-{i}" for i in range(5001)]
        declaration = StudyDeclaration(
            name="s", start_time=_START, end_time=_END, cell=_cell(codes)
        )
        exclusion = declaration.to_payload(now=_NOW)["cells"][0]["exclusion_geo"]
        self.assertEqual(len(exclusion), 5001)

    def test_rejects_a_bare_string_or_non_string_ids(self) -> None:
        with self.assertRaises(TypeError):
            # pyrefly: ignore [string-as-iterable]
            _cell(exclusion_geo="com-2001")
        with self.assertRaises(ValueError):
            _cell(adaccounts=cast(Any, [123]))

    def test_needs_an_ad_entity(self) -> None:
        with self.assertRaisesRegex(ValueError, "at least one ad account"):
            _cell(adaccounts=[])


class StudyDeclarationTest(unittest.TestCase):
    def test_payload_matches_the_documented_request(self) -> None:
        start, end = int(_START.timestamp()), int(_END.timestamp())
        self.assertEqual(
            _declaration(description="d").to_payload(now=_NOW),
            {
                "type": "GEO_LIFT",
                "name": "My geo lift study",
                "description": "d",
                "start_time": start,
                "end_time": end,
                "cells": [_cell().to_dict()],
            },
        )

    def test_only_the_payload_requires_well_formed_codes(self) -> None:
        declaration = StudyDeclaration(
            name="s",
            start_time=_START,
            end_time=_END,
            cell=_cell(exclusion_geo=["com-2001", "DMA 501"]),
        )
        self.assertEqual(len(declaration.to_dict()["cells"][0]["exclusion_geo"]), 2)
        with self.assertRaisesRegex(ValueError, "malformed"):
            declaration.to_payload(now=_NOW)

    def test_only_the_payload_requires_a_future_start(self) -> None:
        finished = _declaration()
        later = _END + timedelta(days=1)
        self.assertEqual(finished.to_dict()["name"], "My geo lift study")
        with self.assertRaisesRegex(ValueError, "in the future"):
            finished.to_payload(now=later)
        with self.assertRaisesRegex(ValueError, "in the future"):
            finished.to_payload(now=_START)

    def test_rejects_naive_fractional_or_reversed_times(self) -> None:
        with self.assertRaisesRegex(ValueError, "timezone"):
            _declaration(start_time=_START.replace(tzinfo=None))
        with self.assertRaisesRegex(ValueError, "whole seconds"):
            _declaration(start_time=_START.replace(microsecond=5))
        with self.assertRaisesRegex(ValueError, "after"):
            _declaration(end_time=_START)

    def test_round_trips_through_dict(self) -> None:
        declaration = _declaration(description="d")
        self.assertEqual(StudyDeclaration.from_dict(declaration.to_dict()), declaration)

    def test_round_trips_through_json(self) -> None:
        declaration = _declaration(description="d")
        self.assertEqual(
            StudyDeclaration.from_dict(json.loads(declaration.to_json())), declaration
        )

    def test_from_dict_rejects_what_geo_lift_forbids(self) -> None:
        base = _declaration().to_dict()
        cell = base["cells"][0]
        cases = {
            "objectives": {**base, "objectives": []},
            "two cells": {**base, "cells": [cell, cell]},
            "percentage": {
                **base,
                "cells": [{**cell, "treatment_percentage": 100}],
            },
            "type": {**base, "type": "LIFT"},
            "cooldown": {**base, "cooldown_start_time": base["start_time"]},
            "unknown": {**base, "budget": 1},
        }
        for name, params in cases.items():
            with self.subTest(name), self.assertRaises(ValueError):
                StudyDeclaration.from_dict(params)

    def test_from_dict_accepts_null_percentages(self) -> None:
        base = _declaration().to_dict()
        cell = {**base["cells"][0], "control_percentage": None}
        self.assertEqual(
            StudyDeclaration.from_dict({**base, "cells": [cell]}), _declaration()
        )


class FromDesignTest(unittest.TestCase):
    def test_declaration_payload_holds_the_holdout_under_both_interventions(
        self,
    ) -> None:
        start, end = int(_START.timestamp()), int(_END.timestamp())
        for intervention in Intervention:
            with self.subTest(intervention.value):
                design = _design(intervention)
                self.assertEqual(design.assignment_status, "assigned")
                settings = SavedSettings.from_design(
                    design, start_time=_START, end_time=_END
                )
                self.assertEqual(
                    (
                        settings.holdout_geos,
                        settings.intervention,
                        settings.specification,
                        settings.exposed_geos,
                    ),
                    (
                        design.holdout_geos,
                        intervention,
                        design.specification,
                        design.exposed_geos,
                    ),
                )
                declaration = settings.to_declaration(
                    name="s",
                    cell_name="c",
                    adaccounts=["1"],
                    campaigns=["2"],
                    adsets=["3"],
                    description="d",
                )
                self.assertEqual(
                    declaration.to_payload(now=_NOW),
                    {
                        "type": "GEO_LIFT",
                        "name": "s",
                        "description": "d",
                        "start_time": start,
                        "end_time": end,
                        "cells": [
                            {
                                "name": "c",
                                "adaccounts": ["1"],
                                "campaigns": ["2"],
                                "adsets": ["3"],
                                "exclusion_geo": list(design.holdout_geos),
                            }
                        ],
                    },
                )

    def test_refuses_a_design_without_an_assignment_or_string_ids(self) -> None:
        with self.assertRaisesRegex(ValueError, "insufficient_history"):
            SavedSettings.from_design(
                _design(Intervention.LAUNCH, training_periods=60),
                start_time=_START,
                end_time=_END,
            )
        design = _design(Intervention.LAUNCH)
        for numbered in (
            replace(design, holdout_geos=(501, 502)),
            replace(design, exposed_geos=(503, 504)),
        ):
            with self.assertRaisesRegex(TypeError, "must be strings"):
                SavedSettings.from_design(numbered, start_time=_START, end_time=_END)


class SavedSettingsTest(unittest.TestCase):
    def test_records_versions_and_coerces_the_intervention(self) -> None:
        settings = _settings()
        self.assertIs(settings.intervention, Intervention.GO_DARK)
        self.assertEqual(settings.schema_version, 1)
        self.assertIn("geolift", settings.package_versions)
        record = json.loads(settings.to_json())
        self.assertEqual(record["intervention"], "GO_DARK")

    def test_rejects_a_cross_validation_objective_as_the_estimator(self) -> None:
        with self.assertRaisesRegex(
            ValueError, "cross-validation objective.*`analyze_geo_study`"
        ):
            _settings(specification={"estimator": "full_fission"})

    def test_rejects_non_finite_specification_values(self) -> None:
        for value in (float("nan"), float("inf")):
            with self.subTest(value), self.assertRaises(ValueError):
                _settings(specification={"confidence_level": value})

    def test_rejects_a_bad_saved_confidence_level_or_ci_tails(self) -> None:
        cases: tuple[tuple[dict[str, Any], type[Exception], str], ...] = (
            ({"confidence_level": "0.9"}, TypeError, "`confidence_level`"),
            ({"confidence_level": None}, TypeError, "`confidence_level`"),
            ({"confidence_level": 1.5}, ValueError, "`confidence_level`"),
            ({"ci_tails": "both"}, ValueError, "`ci_tails`"),
        )
        for specification, error, message in cases:
            with self.subTest(specification), self.assertRaisesRegex(error, message):
                _settings(specification={"estimator": "GSDID", **specification})

    def test_rejects_an_unknown_schema_version_or_intervention(self) -> None:
        with self.assertRaisesRegex(ValueError, "schema_version"):
            SavedSettings.from_dict({**_settings().to_dict(), "schema_version": 2})
        with self.assertRaises(ValueError):
            _settings(intervention="HOLDOUT")

    def test_records_the_exposed_arm_sorted_and_reads_records_without_it(
        self,
    ) -> None:
        settings = _settings()
        self.assertIsNone(settings.exposed_geos)
        recorded = replace(settings, exposed_geos=["com-9", "com-3"])
        self.assertEqual(recorded.exposed_geos, ("com-3", "com-9"))
        self.assertEqual(SavedSettings.from_json(recorded.to_json()), recorded)
        record = settings.to_dict()
        for key in ("exposed_geos", "switched_geos", "study_id"):
            del record[key]
        self.assertEqual(SavedSettings.from_dict(record), settings)
        with self.assertRaisesRegex(ValueError, "exposed and held out"):
            replace(settings, exposed_geos=["com-2001"])

    def test_rejects_repeated_holdout_or_exposed_geos(self) -> None:
        settings = _settings()
        with self.assertRaisesRegex(ValueError, "`holdout_geos` repeats"):
            replace(settings, holdout_geos=["com-2001", "com-2001"])
        with self.assertRaisesRegex(ValueError, "`exposed_geos` repeats"):
            replace(settings, exposed_geos=["com-3", "com-3"])

    def test_mixed_levels_warn_that_analysis_needs_an_opt_in(self) -> None:
        with self.assertWarnsRegex(SCMToolsWarning, "allow_mixed_levels=True"):
            SavedSettings.from_holdout(
                holdout_geos=["com-2001", "z-1_94101"],
                start_time=_START,
                end_time=_END,
                intervention=Intervention.GO_DARK,
            )

    def test_records_switched_geos_sorted_once(self) -> None:
        settings = replace(_settings(), switched_geos=["r-3847", "com-9", "com-9"])
        self.assertEqual(settings.switched_geos, ("com-9", "r-3847"))
        self.assertEqual(SavedSettings.from_json(settings.to_json()), settings)
        self.assertEqual(_settings().switched_geos, ())
        with self.assertRaisesRegex(TypeError, "list of strings"):
            # pyrefly: ignore [string-as-iterable]
            replace(_settings(), switched_geos="com-9")

    def test_a_hand_written_record_loads_and_writes_unchanged(self) -> None:
        record = {
            "schema_version": 1,
            "package_versions": {"geolift": "0.1.0"},
            "holdout_geos": ["com-2001", "r-3847"],
            "start_time": int(_START.timestamp()),
            "end_time": int(_END.timestamp()),
            "intervention": "GO_DARK",
            "specification": {"estimator": "GSDID"},
            "exposed_geos": ["com-9"],
            "switched_geos": [],
            "study_id": "555",
            "canceled_time": int(_STOP.timestamp()),
            "timezone": "Europe/London",
        }
        settings = SavedSettings.from_dict(record)
        self.assertEqual(
            (settings.holdout_geos, settings.start_time, settings.end_time),
            (("com-2001", "r-3847"), _START, _END),
        )
        self.assertEqual((settings.study_id, settings.canceled_time), ("555", _STOP))
        self.assertEqual(SavedSettings.from_json(settings.to_json()), settings)
        self.assertEqual(settings.to_dict(), record)
        older = {k: v for k, v in record.items() if k != "canceled_time"}
        self.assertIsNone(SavedSettings.from_dict(older).canceled_time)
        with self.assertRaisesRegex(ValueError, "unknown fields"):
            SavedSettings.from_dict({**record, "declaration": _declaration().to_dict()})

    def test_a_stop_needs_the_study_id_and_a_timezone(self) -> None:
        with self.assertRaisesRegex(ValueError, "needs the stopped study's"):
            _settings(canceled_time=_STOP)
        with self.assertRaisesRegex(ValueError, "must carry a timezone"):
            _settings(study_id="555", canceled_time=_STOP.replace(tzinfo=None))

    def test_replace_corrects_the_holdout_and_dates(self) -> None:
        later = _END + timedelta(days=7)
        settings = replace(_settings(), end_time=later)
        self.assertEqual(settings.end_time, later)
        self.assertEqual(SavedSettings.from_json(settings.to_json()), settings)
        moved = replace(settings, holdout_geos=["com-3000"])
        self.assertEqual(moved.holdout_geos, ("com-3000",))
        with self.assertRaisesRegex(ValueError, "after"):
            replace(settings, end_time=_START)


class SaveLoadTest(unittest.TestCase):
    def test_round_trip_and_resave_replace_the_file(self) -> None:
        with tempfile.TemporaryDirectory() as folder:
            path = os.path.join(folder, "study_settings.json")
            settings = _settings()
            settings.save(path)
            self.assertEqual(SavedSettings.load(path), settings)
            moved = replace(settings, study_id="555")
            moved.save(path)
            self.assertEqual(SavedSettings.load(path), moved)
            self.assertEqual(os.listdir(folder), ["study_settings.json"])

    def test_failed_write_keeps_the_old_file_and_no_temporary_one(self) -> None:
        with tempfile.TemporaryDirectory() as folder:
            path = os.path.join(folder, "study_settings.json")
            settings = _settings()
            settings.save(path)
            with (
                mock.patch.object(
                    SavedSettings, "to_json", side_effect=RuntimeError("boom")
                ),
                self.assertRaisesRegex(RuntimeError, "boom"),
            ):
                replace(settings, study_id="555").save(path)
            self.assertEqual(os.listdir(folder), ["study_settings.json"])
            self.assertEqual(SavedSettings.load(path), settings)

    def test_new_file_takes_the_umask_mode_and_a_replaced_file_keeps_its_mode(
        self,
    ) -> None:
        previous = os.umask(0o027)
        try:
            # `os.fchmod` is missing on Windows before Python 3.13.
            with (
                tempfile.TemporaryDirectory() as folder,
                mock.patch.object(os, "fchmod", side_effect=AssertionError),
            ):
                path = os.path.join(folder, "study_settings.json")
                _settings().save(path)
                self.assertEqual(os.stat(path).st_mode & 0o777, 0o640)
                os.chmod(path, 0o604)
                _settings(study_id="555").save(path)
                self.assertEqual(os.stat(path).st_mode & 0o777, 0o604)
        finally:
            os.umask(previous)

    def test_load_of_a_missing_file_raises(self) -> None:
        with tempfile.TemporaryDirectory() as folder:
            with self.assertRaises(FileNotFoundError):
                SavedSettings.load(os.path.join(folder, "missing.json"))


def _study(**fields: Any) -> GeoStudy:
    record: dict[str, Any] = {
        "study_id": "555",
        "name": "Spring go-dark",
        "description": None,
        "start_time": _START,
        "end_time": _END,
        "canceled_time": None,
        "updated_time": _START - timedelta(days=7),
        "cell_id": "777",
        "cell_name": "holdout",
        "holdout_geos": ("com-2001", "r-3847"),
        **fields,
    }
    return GeoStudy(**record)


class FromStudyTest(unittest.TestCase):
    def test_copies_the_study_and_reconciles_without_differences(self) -> None:
        study = _study()
        settings = SavedSettings.from_study(
            study, intervention=Intervention.GO_DARK, exposed_geos=["com-2002"]
        )
        self.assertEqual(settings.holdout_geos, study.holdout_geos)
        self.assertEqual((settings.start_time, settings.end_time), (_START, _END))
        self.assertEqual(settings.study_id, "555")
        self.assertEqual(settings.exposed_geos, ("com-2002",))
        self.assertIsNone(settings.specification["estimator"])
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            self.assertIs(reconcile_settings(settings, study), settings)
        self.assertEqual(caught, [])

    def test_a_study_changed_after_its_start_warns_about_switched_geos(
        self,
    ) -> None:
        study = _study(updated_time=_START + timedelta(days=2))
        with self.assertWarnsRegex(SCMToolsWarning, "switched_geos=") as caught:
            settings = SavedSettings.from_study(
                study, intervention=Intervention.GO_DARK
            )
        self.assertIn("cannot be read from Meta", str(caught.warning))
        self.assertEqual(settings.switched_geos, ())

    def test_a_canceled_study_ends_at_its_cancellation(self) -> None:
        canceled = _START + timedelta(days=10)
        settings = SavedSettings.from_study(
            _study(canceled_time=canceled), intervention=Intervention.GO_DARK
        )
        self.assertEqual(settings.end_time, canceled)
        with self.assertRaisesRegex(ValueError, "canceled before it started"):
            SavedSettings.from_study(
                _study(canceled_time=_START), intervention=Intervention.GO_DARK
            )


class TimezoneTest(unittest.TestCase):
    """The settings keep the timezone the study's start was given in."""

    _NEW_YORK = ZoneInfo("America/New_York")
    _TYPED = datetime(2027, 3, 1, tzinfo=_NEW_YORK)

    def test_comes_from_the_start_and_survives_saving(self) -> None:
        settings = _settings(start_time=self._TYPED)
        self.assertEqual(settings.timezone, "America/New_York")
        read = SavedSettings.from_json(settings.to_json())
        self.assertEqual(read, settings)
        self.assertEqual(read.timezone, "America/New_York")

    def test_is_unknown_without_a_named_timezone(self) -> None:
        for tz in (timezone.utc, timezone(timedelta(hours=-5))):
            with self.subTest(tz=str(tz)):
                settings = _settings(start_time=_START.astimezone(tz))
                self.assertIsNone(settings.timezone)
        older = _settings(start_time=self._TYPED).to_dict()
        del older["timezone"]
        self.assertIsNone(SavedSettings.from_dict(older).timezone)

    def test_utc_under_any_name_is_unknown(self) -> None:
        """Meta's times are UTC, so every spelling of UTC writes the record
        `datetime.timezone.utc` does."""
        expected = _settings().to_dict()
        stamp = pd.Timestamp(_START)
        for name, start in (
            ('ZoneInfo("UTC")', _START.astimezone(ZoneInfo("UTC"))),
            ('ZoneInfo("Etc/UTC")', _START.astimezone(ZoneInfo("Etc/UTC"))),
            ('pandas tz="UTC"', stamp.tz_convert("UTC").to_pydatetime()),
            # A `pytz` zone where pandas uses pytz.
            ('pandas tz="Etc/UTC"', stamp.tz_convert("Etc/UTC").to_pydatetime()),
        ):
            with self.subTest(name):
                settings = _settings(start_time=start)
                self.assertIsNone(settings.timezone)
                self.assertEqual(settings.to_dict(), expected)

    def test_a_record_without_one_has_the_earlier_keys(self) -> None:
        """Earlier readers reject unknown keys, so an unset timezone is left out."""
        settings = _settings()
        record = settings.to_dict()
        self.assertEqual(
            sorted(record),
            [
                "canceled_time",
                "end_time",
                "exposed_geos",
                "holdout_geos",
                "intervention",
                "package_versions",
                "schema_version",
                "specification",
                "start_time",
                "study_id",
                "switched_geos",
            ],
        )
        read = SavedSettings.from_json(settings.to_json())
        self.assertEqual(read, settings)
        self.assertEqual(read.to_dict(), record)

    def test_a_given_name_is_kept_and_checked(self) -> None:
        given = replace(_settings(start_time=self._TYPED), timezone="Asia/Tokyo")
        self.assertEqual(given.timezone, "Asia/Tokyo")
        for name in ("Nowhere/City", "America", "../UTC", ""):
            with self.subTest(name), self.assertRaisesRegex(ValueError, "`timezone`"):
                _settings(timezone=name)

    def test_following_meta_s_record_keeps_it(self) -> None:
        """Meta's times carry no named timezone, even when they moved."""
        start = self._TYPED + timedelta(days=7)
        settings = _settings(start_time=self._TYPED, study_id="555")
        study = _study(start_time=start.astimezone(timezone.utc))
        with self.assertWarnsRegex(SCMToolsWarning, "start_time"):
            followed = reconcile_settings(settings, study)
        self.assertEqual(followed.start_time, start)
        self.assertEqual(followed.timezone, "America/New_York")

    def test_a_study_read_from_meta_has_none_until_set(self) -> None:
        settings = SavedSettings.from_study(_study(), intervention=Intervention.GO_DARK)
        self.assertIsNone(settings.timezone)
        known = replace(settings, timezone="America/New_York")
        self.assertEqual(known.timezone, "America/New_York")


class LargeHoldoutTest(unittest.TestCase):
    _ZIPS = [f"z-1_{i:05d}" for i in range(5_001)]

    def test_a_holdout_past_meta_s_limit_warns_and_says_why_under_launch(self) -> None:
        for intervention, launch in (
            (Intervention.LAUNCH, "Under LAUNCH the holdout is every geo"),
            (Intervention.GO_DARK, None),
        ):
            with (
                self.subTest(intervention),
                warnings.catch_warnings(record=True) as caught,
            ):
                warnings.simplefilter("always")
                SavedSettings.from_holdout(
                    holdout_geos=self._ZIPS,
                    start_time=_START,
                    end_time=_END,
                    intervention=intervention,
                )
            [message] = [str(w.message) for w in caught]
            self.assertIn(
                "holds out 5,001 geos, more than the 5,000 Meta let one study hold "
                "out as of December 2026.",
                message,
            )
            self.assertIn("validate=True)` checks Meta's current limit.", message)
            if launch is None:
                self.assertNotIn("LAUNCH", message)
            else:
                self.assertIn(launch, message)
        design = replace(
            _design(Intervention.LAUNCH),
            holdout_geos=tuple(self._ZIPS),
            exposed_geos=("z-1_99999",),
        )
        with self.assertWarnsRegex(SCMToolsWarning, "holds out 5,001 geos"):
            SavedSettings.from_design(design, start_time=_START, end_time=_END)

    def test_a_holdout_within_the_limit_does_not_warn(self) -> None:
        with warnings.catch_warnings():
            warnings.simplefilter("error", SCMToolsWarning)
            SavedSettings.from_holdout(
                holdout_geos=self._ZIPS[:5_000],
                start_time=_START,
                end_time=_END,
                intervention=Intervention.LAUNCH,
            )


class FromHoldoutTest(unittest.TestCase):
    def _settings(self, **overrides: Any) -> SavedSettings:
        study: dict[str, Any] = {
            "holdout_geos": ["com-2001", "r-3847"],
            "start_time": _START,
            "end_time": _END,
            **overrides,
        }
        return SavedSettings.from_holdout(intervention=Intervention.GO_DARK, **study)

    def test_saves_the_default_specification_and_round_trips(self) -> None:
        settings = self._settings()
        self.assertEqual(settings.holdout_geos, ("com-2001", "r-3847"))
        self.assertEqual(
            settings.specification,
            {"estimator": None, "confidence_level": 0.95, "ci_tails": "two"},
        )
        recorded = self._settings(exposed_geos=["com-9"])
        for saved in (settings, recorded):
            self.assertEqual(SavedSettings.from_json(saved.to_json()), saved)
        with self.assertRaisesRegex(ValueError, "at least one ad account"):
            settings.to_declaration(name="s", cell_name="c")

    def test_accepts_the_intervention_as_a_string(self) -> None:
        settings = SavedSettings.from_holdout(
            holdout_geos=["com-2001"],
            start_time=_START,
            end_time=_END,
            intervention="LAUNCH",
        )
        self.assertIs(settings.intervention, Intervention.LAUNCH)

    def test_applies_each_check(self) -> None:
        cases: dict[str, tuple[type[Exception], str, dict[str, Any]]] = {
            "empty holdout": (ValueError, "at least one", {"holdout_geos": []}),
            "bare string": (TypeError, "list of strings", {"holdout_geos": "com-1"}),
            "non-string ID": (ValueError, "non-empty string", {"holdout_geos": [1]}),
            "not a datetime": (TypeError, "datetime", {"start_time": "2027-03-01"}),
            "naive": (
                ValueError,
                "timezone",
                {"start_time": _START.replace(tzinfo=None)},
            ),
            "fractional": (
                ValueError,
                "whole seconds",
                {"end_time": _END.replace(microsecond=5)},
            ),
            "end not after start": (ValueError, "after", {"end_time": _START}),
            "overlap": (
                ValueError,
                "exposed and held out",
                {"exposed_geos": ["com-2001"]},
            ),
        }
        for name, (error, message, overrides) in cases.items():
            with self.subTest(name), self.assertRaisesRegex(error, message):
                self._settings(**overrides)


class SummaryTest(unittest.TestCase):
    def test_settings_from_a_design(self) -> None:
        design = _design(Intervention.GO_DARK)
        settings = SavedSettings.from_design(design, start_time=_START, end_time=_END)
        self.assertEqual(
            settings.summary(),
            "Intervention   GO_DARK\n"
            "Holdout geos   2: com-506, com-507\n"
            "Exposed geos   6: com-500, com-501, com-502, com-503, com-504, com-505\n"
            "Start / end    2027-03-01 08:00 to 2027-03-29 08:00 UTC (end exclusive)\n"
            f"Estimator      {DEFAULT_ESTIMATORS[1]}, the default; analysis chooses by "
            "rolling-origin "
            "cross-validation\n"
            "Inference      95% two-sided; disabled\n"
            "Study ID       not submitted",
        )
        self.assertEqual(repr(settings), settings.summary())

    def test_settings_from_a_holdout(self) -> None:
        settings = SavedSettings.from_holdout(
            holdout_geos=["com-2001", "r-3847"],
            start_time=_START,
            end_time=_END,
            intervention=Intervention.GO_DARK,
        )
        self.assertEqual(
            repr(settings),
            "Intervention   GO_DARK\n"
            "Holdout geos   2: com-2001, r-3847\n"
            "Exposed geos   not saved; ALL_OTHER_GEOS uses every panel geo outside "
            "the holdout\n"
            "Start / end    2027-03-01 08:00 to 2027-03-29 08:00 UTC (end exclusive)\n"
            "Estimator      not saved; analysis chooses by rolling-origin cross-validation\n"
            "Inference      95% two-sided; the estimator's default\n"
            "Study ID       not submitted",
        )

    def test_submitted_settings_with_switched_geos(self) -> None:
        specification = {
            "schema_version": 1,
            "estimator": "SDID_noTW",
            "aggregation_method": "mean",
            "confidence_level": 0.9,
            "ci_tails": "lower",
            "inference": [
                {
                    "name": "bootstrap",
                    "ci_method": "quantile",
                    "iterations": 200,
                    "seed": 7,
                    "freeze_regularization": True,
                },
                {"name": "jackknife", "ci_method": "clt"},
            ],
            "selection": "design_stage",
            "selection_objective": "rolling_origin",
        }
        settings = _settings(
            start_time=_START.astimezone(timezone(timedelta(hours=-8))),
            specification=specification,
            exposed_geos=["com-9", "com-3"],
            switched_geos=["r-3847"],
            study_id="555",
            canceled_time=_STOP,
        )
        self.assertEqual(
            settings.summary(),
            "Intervention   GO_DARK\n"
            "Holdout geos   2: com-2001, r-3847\n"
            "Exposed geos   2: com-3, com-9\n"
            "Start / end    2027-03-01 08:00 to 2027-03-29 08:00 UTC (end exclusive)\n"
            "Estimator      SDID_noTW, chosen by rolling_origin\n"
            "Aggregation    mean\n"
            "Inference      90% one-sided (ci_tails=lower); bootstrap, quantile "
            "interval, 200 draws, seed 7; jackknife, CLT interval\n"
            "Switched geos  1: r-3847 (left out of the analysis)\n"
            "Study ID       555\n"
            "Stopped        2027-03-04 08:00 UTC",
        )
        for hidden in ("schema_version", "design_stage", "freeze", "scmtools"):
            self.assertNotIn(hidden, settings.summary())

    def test_a_long_geo_list_stops_at_30_and_wraps(self) -> None:
        def geos(first: int, last: int) -> str:
            return ", ".join(f"com-{n}" for n in range(first, last + 1))

        settings = _settings(holdout_geos=[f"com-{3000 + i}" for i in range(35)])
        lines = settings.summary().splitlines()
        self.assertEqual(
            lines[1:7],
            [
                f"Holdout geos   35: {geos(3000, 3006)},",
                f"               {geos(3007, 3013)},",
                f"               {geos(3014, 3020)},",
                f"               {geos(3021, 3027)},",
                "               com-3028, com-3029, … and 5 more",
                "Exposed geos   not saved; ALL_OTHER_GEOS uses every panel geo "
                "outside the holdout",
            ],
        )
        self.assertEqual(max(len(line) for line in lines[1:6]), 88)
