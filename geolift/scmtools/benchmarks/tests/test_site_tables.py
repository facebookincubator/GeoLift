# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""The Benchmarks page's tables rebuilt from results/ folders."""

from __future__ import annotations

import csv
import gzip
import math
import os
import tempfile
import unittest

from .. import rescore, site_tables

METHODS: dict[str, tuple[str, str]] = {
    "SC": ("SC", "GeoLift"),
    "GeoLift-Legacy": ("GeoLift-Legacy", "GeoLift-Legacy"),
    "MeridianGeoX": ("GeoX (TBR)", "Other tools"),
}
SUITE = {"canonical": "canonical", "geox": "geox_designed", "tw": "tw_sim_v3_neutral"}
FOLDER = {
    "canonical": "no_library_designs",
    "tw": "no_library_designs",
    "geox": "library_designs/geox",
}
COLUMNS = [
    "suite",
    "method",
    "cell_id",
    "effect",
    "applicable",
    "failure_rate",
    "coverage",
    "interval_score",
    "mean_width",
    "rmse",
    "bias",
    "size",
]


def _cell(effect: float, rmse: float, **values: float | str) -> dict[str, float | str]:
    row: dict[str, float | str] = {
        "effect": effect,
        "applicable": "True",
        "failure_rate": 0.0,
        "coverage": 0.95,
        "interval_score": 1.0,
        "mean_width": 0.2,
        "rmse": rmse,
        "bias": 0.01,
        "size": 0.05 if effect == 0 else "",
    }
    row.update(values)
    return row


def _study(
    sc_rmse: tuple[float, float], legacy_rmse: tuple[float, float]
) -> dict[str, dict[str, dict]]:
    """method -> cell_id -> row: a no-effect cell and a 5% cell per method."""

    def two(rmse: tuple[float, float]) -> dict[str, dict]:
        return {"null": _cell(0.0, rmse[0]), "lift": _cell(0.05, rmse[1])}

    return {
        "SC": two(sc_rmse),
        "GeoLift-Legacy": two(legacy_rmse),
        "MeridianGeoX": two(legacy_rmse),
    }


def _write(root: str, studies: dict[str, dict[str, dict[str, dict]]]) -> str:
    rows: dict[str, list[dict]] = {}
    for tab, methods in studies.items():
        for method, cells in methods.items():
            for cell_id, row in cells.items():
                rows.setdefault(FOLDER[tab], []).append(
                    {**row, "suite": SUITE[tab], "method": method, "cell_id": cell_id}
                )
    for folder, folder_rows in rows.items():
        os.makedirs(os.path.join(root, folder), exist_ok=True)
        with gzip.open(
            os.path.join(root, folder, "cells.csv.gz"), "wt", newline=""
        ) as f:
            writer = csv.DictWriter(f, fieldnames=COLUMNS)
            writer.writeheader()
            writer.writerows(folder_rows)
    return root


def _studies() -> dict[str, dict[str, dict[str, dict]]]:
    return {
        "canonical": _study(sc_rmse=(0.10, 0.12), legacy_rmse=(0.10, 0.10)),
        "geox": _study(sc_rmse=(0.004, 0.004), legacy_rmse=(0.001, 0.001)),
        "tw": _study(sc_rmse=(0.20, 0.20), legacy_rmse=(0.25, 0.25)),
    }


def _float(row: dict[str, object], key: str) -> float:
    value = row[key]
    assert isinstance(value, float), f"{key} is {value!r}"
    return value


class SiteTablesTest(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)

    def _tables(
        self, studies: dict[str, dict[str, dict[str, dict]]]
    ) -> dict[tuple[str, str, str], dict[str, object]]:
        rows = site_tables.tables(
            site_tables.read(_write(self.tmp.name, studies)), METHODS
        )
        return {(str(r["tab"]), str(r["statistic"]), str(r["method"])): r for r in rows}

    def test_study_tab_uses_every_cell_but_the_false_positive_rate(self) -> None:
        studies = _studies()
        studies["canonical"]["SC"]["null"].update(bias=-0.02, size=0.08)
        studies["canonical"]["SC"]["lift"].update(bias=0.04, size=0.9)
        sc = self._tables(studies)["canonical", "mean", "SC"]
        self.assertAlmostEqual(_float(sc, "rmse"), 0.11)
        self.assertAlmostEqual(_float(sc, "abs_bias"), 0.03)
        self.assertAlmostEqual(_float(sc, "false_positive_rate"), 0.08)
        self.assertEqual((sc["rmse_cells"], sc["false_positive_rate_cells"]), (2, 1))
        self.assertEqual(sc["rmse_shown"], "11.0 pp")

    def test_all_is_the_geometric_mean_of_matched_study_ratios(self) -> None:
        sc = self._tables(_studies())["all", "median", "SC"]
        expected = math.exp((math.log(0.11 / 0.10) + math.log(4.0) + math.log(0.8)) / 3)
        self.assertAlmostEqual(_float(sc, "rmse"), expected)
        self.assertEqual(sc["rmse_shown"], f"{expected:.2f}×")

    def test_ratios_compare_with_legacy_over_the_same_cells(self) -> None:
        studies = _studies()
        studies["canonical"]["SC"]["lift"]["rmse"] = ""
        sc = self._tables(studies)["all", "median", "SC"]
        expected = math.exp((math.log(0.10 / 0.10) + math.log(4.0) + math.log(0.8)) / 3)
        self.assertAlmostEqual(_float(sc, "rmse"), expected)

    def test_all_rates_are_points_from_each_study_target(self) -> None:
        studies = _studies()
        for cell in studies["geox"]["SC"].values():
            cell["coverage"] = 0.92
        sc = self._tables(studies)["all", "median", "SC"]
        self.assertAlmostEqual(_float(sc, "coverage"), 0.02 / 3)
        self.assertEqual(sc["coverage_shown"], "+0.7 pts")
        self.assertAlmostEqual(_float(sc, "false_positive_rate"), -0.05 / 3)

    def test_better_than_legacy_counts_strict_wins_on_shown_values(self) -> None:
        studies = _studies()
        studies["tw"]["SC"]["null"]["coverage"] = studies["tw"]["SC"]["lift"][
            "coverage"
        ] = 0.9504
        rows = self._tables(studies)
        self.assertEqual(rows["tw", "median", "SC"]["better_than_legacy"], "1/6")
        self.assertEqual(
            rows["tw", "median", "GeoLift-Legacy"]["better_than_legacy"], "ref"
        )
        self.assertEqual(rows["geox", "median", "SC"]["better_wins"], 0)

    def test_gray_values(self) -> None:
        studies = _studies()
        for cell in studies["tw"]["SC"].values():
            cell["failure_rate"] = 0.2
        rows = self._tables(studies)
        self.assertTrue(rows["tw", "median", "SC"]["gray"])
        self.assertFalse(rows["canonical", "median", "SC"]["gray"])
        self.assertTrue(rows["all", "median", "SC"]["gray"])
        self.assertTrue(rows["canonical", "median", "GeoX (TBR)"]["gray"])
        self.assertFalse(rows["geox", "median", "GeoX (TBR)"]["gray"])

    def test_large_ratios_on_all(self) -> None:
        studies = _studies()
        for tab in ("canonical", "tw"):
            for cell in studies[tab]["SC"].values():
                cell["mean_width"] = 1.0
        rows = self._tables(studies)
        self.assertEqual(rows["all", "median", "SC"]["large"], "ci_width")
        self.assertEqual(rows["canonical", "median", "SC"]["large"], "")

    def test_rows_follow_the_table_order(self) -> None:
        rows = site_tables.tables(
            site_tables.read(_write(self.tmp.name, _studies())), METHODS
        )
        canonical = [
            r["method"]
            for r in rows
            if r["tab"] == "canonical" and r["statistic"] == "median"
        ]
        self.assertEqual(canonical, ["SC", "GeoLift-Legacy", "GeoX (TBR)"])
        self.assertEqual(
            [r["tab"] for r in rows][::3],
            ["canonical", "canonical", "tw", "tw", "geox", "geox", "all", "all"],
        )

    def test_rounding_is_half_away_from_zero(self) -> None:
        self.assertEqual(
            site_tables.shown("canonical", "false_positive_rate", 0.0535)[0], "5.4%"
        )
        self.assertEqual(
            site_tables.shown("all", "false_positive_rate", -0.0905)[0], "−9.1 pts"
        )
        self.assertEqual(site_tables.shown("geox", "coverage", 0.996), (">99%", 99.6))
        self.assertEqual(
            site_tables.shown("geox", "interval_score", 0.01235)[0], "1.24"
        )

    def test_incomplete_results_raise(self) -> None:
        missing = _studies()
        del missing["tw"]["SC"]
        with self.assertRaisesRegex(ValueError, "no SC cells in the tw study"):
            self._tables(missing)
        uneven = _studies()
        del uneven["geox"]["SC"]["lift"]
        with self.assertRaisesRegex(ValueError, "SC's cells in the geox study differ"):
            self._tables(uneven)

    def test_unreadable_results_exit(self) -> None:
        with self.assertRaisesRegex(SystemExit, "no cells.csv.gz or cells.csv"):
            site_tables.read(self.tmp.name)

    def test_non_positive_ratio_raises(self) -> None:
        studies = _studies()
        for cell in studies["geox"]["GeoLift-Legacy"].values():
            cell["bias"] = 0.0
        with self.assertRaisesRegex(
            ValueError, "geox SC abs_bias: a ratio needs positive values"
        ):
            self._tables(studies)

    def test_cli_writes_one_row_per_tab_statistic_and_method(self) -> None:
        root = _write(self.tmp.name, _studies())
        out = os.path.join(self.tmp.name, "tables.csv")
        with self.assertRaisesRegex(ValueError, "no CV_rolling cells"):
            site_tables.main([root, out])
        site_tables.write(site_tables.tables(site_tables.read(root), METHODS), out)
        with open(out, encoding="utf-8") as f:
            rows = list(csv.DictReader(f))
        self.assertEqual(len(rows), 4 * 2 * len(METHODS))
        self.assertIn("better_than_legacy", rows[0])

    def test_studies_and_alphas_match_rescore(self) -> None:
        for folder, suites in site_tables.FOLDERS.items():
            self.assertTrue(set(suites) <= set(rescore.FOLDERS[folder]))
            for suite, tab in suites.items():
                self.assertEqual(site_tables.ALPHA[tab], rescore.suite_alpha(suite))
