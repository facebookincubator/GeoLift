# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import unittest
import warnings

import pandas as pd

from ..design import Intervention
from ..geo import (
    check_daily_calendar,
    check_holdout_codes,
    COMSCORE_MARKET,
    geo_level,
    geo_study_config,
    GeoLevel,
    known_levels,
    split_geo_codes,
    treated_and_donor_geos,
    US_STATE,
    US_ZIP_CODE,
)
from ..scmtools import SCMToolsWarning, StudyConfig

_TREATED = ("com-1", "com-2")
_DONORS = ("com-3", "com-4", "com-5")


def _panel(days: int = 10) -> pd.DataFrame:
    dates = pd.date_range("2026-09-01", periods=days, freq="D")
    rows = [
        {"geo": geo, "date": day, "y": float(i + 1) * 10.0 + d}
        for i, geo in enumerate(_TREATED + _DONORS)
        for d, day in enumerate(dates)
    ]
    return pd.DataFrame(rows)


def _config(
    panel: pd.DataFrame,
    zero_fill: bool = False,
    treated: tuple[str, ...] = _TREATED,
    donors: tuple[str, ...] = _DONORS,
    allow_mixed_levels: bool = False,
) -> StudyConfig:
    return geo_study_config(
        panel,
        outcome_var="y",
        geo_var="geo",
        date_var="date",
        treated_geos=treated,
        donor_geos=donors,
        treatment_ds="2026-09-08",
        zero_fill=zero_fill,
        allow_mixed_levels=allow_mixed_levels,
    )


class GeoCodeTest(unittest.TestCase):
    def test_parses_the_known_levels(self) -> None:
        self.assertIs(geo_level("com-2001"), COMSCORE_MARKET)
        self.assertIs(geo_level("r-3847"), US_STATE)
        self.assertIs(geo_level("z-1_94025"), US_ZIP_CODE)

    def test_rejects_malformed_and_non_string_codes(self) -> None:
        for code in ("com-", "com-20a1", "COM-2001", "r_3847", "z-1_9402", 2001, None):
            with self.subTest(code=code):
                self.assertIsNone(geo_level(code))

    def test_levels_are_configuration(self) -> None:
        dma = GeoLevel("DMA", "dma-", r"[0-9]{3}")
        self.assertIs(geo_level("dma-501", (dma,)), dma)
        self.assertIsNone(geo_level("com-2001", (dma,)))

    def test_split_keeps_input_order(self) -> None:
        split = split_geo_codes(["r-1", "bad", "com-2", 3])
        self.assertEqual(split.well_formed, ("r-1", "com-2"))
        self.assertEqual(split.malformed, ("bad", 3))


class HoldoutCodesTest(unittest.TestCase):
    def test_leaves_the_count_to_the_api_and_mixes_levels(self) -> None:
        codes = ["r-1", "z-1_94101", *(f"com-{i}" for i in range(5000))]
        self.assertEqual(check_holdout_codes(codes), tuple(codes))

    def test_rejects_malformed_empty_and_repeated_lists(self) -> None:
        for codes, message in (
            (["com-1", "x-2"], "malformed"),
            ([], "at least one"),
            (["com-1", "com-1"], "repeats"),
        ):
            with (
                self.subTest(message),
                self.assertRaisesRegex(ValueError, message),
            ):
                check_holdout_codes(codes)


class KnownLevelsTest(unittest.TestCase):
    def test_lists_distinct_known_levels_and_ignores_other_ids(self) -> None:
        self.assertEqual(known_levels(["r-1", "r-2", "bad"]), (US_STATE,))
        self.assertEqual(known_levels(["r-1", "com-2"]), (COMSCORE_MARKET, US_STATE))
        self.assertEqual(known_levels(["DMA 501", 7]), ())


class TreatedAndDonorGeosTest(unittest.TestCase):
    def test_maps_arms_by_intervention(self) -> None:
        holdout, exposed = ["com-2", "com-1"], ["com-3"]
        self.assertEqual(
            treated_and_donor_geos(
                Intervention.LAUNCH, holdout=holdout, exposed=exposed
            ),
            (("com-3",), ("com-1", "com-2")),
        )
        self.assertEqual(
            treated_and_donor_geos("GO_DARK", holdout=holdout, exposed=exposed),
            (("com-1", "com-2"), ("com-3",)),
        )

    def test_rejects_empty_or_overlapping_arms(self) -> None:
        with self.assertRaisesRegex(ValueError, "both the holdout"):
            treated_and_donor_geos("LAUNCH", holdout=["com-1"], exposed=[])
        with self.assertRaisesRegex(ValueError, "both arms"):
            treated_and_donor_geos("LAUNCH", holdout=["com-1"], exposed=["com-1"])

    def test_rejects_an_arm_that_repeats_a_geo(self) -> None:
        """A repeat would count one geo twice when choosing the estimator."""
        for holdout, exposed in (
            (["com-1"], ["com-2", "com-2"]),
            (["com-1", "com-1"], ["com-2"]),
        ):
            with self.subTest(holdout=holdout, exposed=exposed):
                with self.assertRaisesRegex(ValueError, "repeats"):
                    treated_and_donor_geos("LAUNCH", holdout=holdout, exposed=exposed)


class DailyCalendarTest(unittest.TestCase):
    def test_rejects_a_day_absent_for_every_geo(self) -> None:
        days = pd.DatetimeIndex(["2026-09-01", "2026-09-02", "2026-09-04"])
        with self.assertRaisesRegex(ValueError, r"1 days .*2026-09-03"):
            check_daily_calendar(days)

    def test_checks_expected_bounds(self) -> None:
        days = pd.date_range("2026-09-01", periods=3, freq="D")
        check_daily_calendar(days, first_date="2026-09-01", last_date="2026-09-03")
        with self.assertRaisesRegex(ValueError, "last date"):
            check_daily_calendar(days, last_date="2026-09-04")

    def test_accepts_days_in_any_order(self) -> None:
        days = pd.DatetimeIndex(
            ["2026-09-03", "2026-09-01", "2026-09-02", "2026-09-01"]
        )
        check_daily_calendar(days, first_date="2026-09-01", last_date="2026-09-03")


class GeoStudyConfigTest(unittest.TestCase):
    def test_builds_the_study_with_treated_geos_marked(self) -> None:
        study = geo_study_config(
            _panel(),
            outcome_var="y",
            geo_var="geo",
            date_var="date",
            treated_geos=_TREATED,
            donor_geos=_DONORS,
            treatment_ds="2026-09-08",
            first_date="2026-09-01",
            last_date="2026-09-10",
        )
        treated = study.panel.groupby("geo")[study.treatment_var].first()
        self.assertEqual(sorted(treated[treated == 1].index), list(_TREATED))
        self.assertEqual(study.zero_filled_cells, 0)

    def test_rejects_repeated_treated_geos(self) -> None:
        with self.assertRaisesRegex(ValueError, "treated_geos` repeats"):
            geo_study_config(
                _panel(),
                outcome_var="y",
                geo_var="geo",
                date_var="date",
                treated_geos=[*_TREATED, _TREATED[0]],
                donor_geos=_DONORS,
                treatment_ds="2026-09-08",
            )

    def test_missing_geo_day_raises_unless_zero_fill(self) -> None:
        panel = _panel().drop(index=[3, 4])
        with self.assertRaises(ValueError):
            _config(panel)
        study = _config(panel, zero_fill=True)
        self.assertEqual(study.zero_filled_cells, 2)

    def test_rejects_panel_geos_that_differ_from_the_study(self) -> None:
        extra = pd.concat([_panel(), _panel().assign(geo="com-9")], ignore_index=True)
        with self.assertRaisesRegex(ValueError, r"0 missing.*1 extra"):
            _config(extra)
        missing = _panel()[_panel()["geo"] != "com-5"]
        with self.assertRaisesRegex(ValueError, r"1 missing"):
            _config(missing)

    def test_rejects_rows_with_no_geo_code(self) -> None:
        panel = _panel()
        panel.loc[0, "geo"] = None
        with self.assertRaisesRegex(ValueError, "no geo code"):
            _config(panel)

    def test_skips_a_day_absent_for_every_geo_with_one_warning(self) -> None:
        skipped = "absent for every geo and skipped, e.g."
        for day, pre, post, during in (
            ("2026-09-05", 6, 3, ""),
            (
                "2026-09-09",
                7,
                2,
                " 1 of them is in the study period, so the effect covers 1 fewer day.",
            ),
        ):
            with self.subTest(day=day):
                panel = _panel()
                with warnings.catch_warnings(record=True) as caught:
                    warnings.simplefilter("always")
                    study = _config(panel[panel["date"] != pd.Timestamp(day)])
                self.assertEqual(
                    [str(w.message).removeprefix("GeoLift: ") for w in caught],
                    [
                        f"1 day is {skipped} ['{day}']; periods count only the days "
                        f"the panel has.{during}"
                    ],
                )
                self.assertEqual(
                    (len(study.pre_periods), len(study.post_periods)), (pre, post)
                )

    def test_mixed_known_levels_need_an_opt_in_and_any_string_ids_pass(self) -> None:
        mixed = _panel().replace({"geo": {"com-3": "r-3"}})
        donors = ("r-3", "com-4", "com-5")
        with self.assertRaisesRegex(ValueError, "allow_mixed_levels=True"):
            _config(mixed, donors=donors)
        with self.assertWarnsRegex(SCMToolsWarning, "strongly recommend one level"):
            _config(mixed, donors=donors, allow_mixed_levels=True)
        zips = _panel().replace({"geo": {"com-3": "z-1_94101"}})
        with self.assertRaisesRegex(ValueError, "US ZIP code"):
            _config(zips, donors=("z-1_94101", "com-4", "com-5"))
        names = {geo: f"DMA {i}" for i, geo in enumerate(_TREATED + _DONORS)}
        plain = _panel().replace({"geo": names})
        with warnings.catch_warnings():
            warnings.simplefilter("error", SCMToolsWarning)
            study = _config(
                plain,
                treated=("DMA 0", "DMA 1"),
                donors=("DMA 2", "DMA 3", "DMA 4"),
            )
        self.assertEqual(study.treated_units, ("DMA 0", "DMA 1"))

    def test_rejects_times_of_day(self) -> None:
        timed = _panel().assign(date=lambda df: df["date"] + pd.Timedelta(hours=7))
        with self.assertRaisesRegex(ValueError, "calendar days"):
            _config(timed)
