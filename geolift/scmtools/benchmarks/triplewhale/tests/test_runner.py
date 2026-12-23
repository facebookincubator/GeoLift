# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import hashlib
import math
import os
import subprocess
import tempfile
import unittest
from importlib.util import find_spec
from unittest.mock import patch

import numpy as np
import pandas as pd

if any(find_spec(name) is None for name in ("diff_diff",)):
    raise unittest.SkipTest("needs the geolift[benchmarks] extra (diff_diff)")

from ....methods.sdid_model import SDIDModel
from ...plugins import Plugin
from .. import geobench, runner
from ..geobench import DUR, PRE, TEST_OFFSETS

KEY = "state_00, state_03"


def _sdid(confidence_level: float) -> SDIDModel:
    return SDIDModel(
        confidence_level=confidence_level,
        verbose=False,
        print_weights=False,
        do_backdating=False,
        do_placebo_analysis=False,
    )


def _degrees_of_freedom(model: SDIDModel) -> float:
    return 7.5


# A plug-in with a Student-t interval label, standing in for an unshipped estimator.
PLUGIN = Plugin("Plugged", _sdid, ("analytic", "t"), _degrees_of_freedom)


def holdout() -> dict:
    return {
        "shop": "sim_0007",
        "cutoff": "2025-03-01",
        "n_treated": 2,
        "states": KEY,
        "assignment_hash": hashlib.sha256(KEY.encode()).hexdigest(),
    }


def panel(n_states: int = 8) -> pd.DataFrame:
    rng = np.random.default_rng(3)
    index = pd.date_range(
        "2024-01-01", periods=PRE + TEST_OFFSETS[-1] + DUR + 100, name="date"
    )
    trend = 100.0 + 10.0 * np.sin(np.arange(len(index)) / 7.0)
    wide = pd.DataFrame(
        trend[:, None] * rng.uniform(0.5, 1.5, n_states)
        + rng.normal(0, 2, (len(index), n_states)),
        index=index,
        columns=[f"state_{j:02d}" for j in range(n_states)],
    )
    wide["__outage__"] = 0.0
    return wide


def fit_row(method: str, index: int, drop: float, **kw: object) -> dict:
    row = {
        "shop": "sim_0007",
        "method": method,
        "extrapolated": False,
        "index": index,
        "drop": drop,
        "att": -50.0,
        "lo": -80.0,
        "hi": -20.0,
        "se_raw": 15.0,
        "df": None,
        "y": 1000.0,
        "pick": "",
        "engine": "ext/",
        "error": None,
        "seconds": 1.0,
    }
    return {**row, **kw}


class RawRowsTest(unittest.TestCase):
    def test_rows_take_the_raw_schema_labels_and_scales(self) -> None:
        fits = pd.DataFrame(
            [
                fit_row("GSDID", 28, 0.05, engine="bootstrap/clt", df=40),
                fit_row(
                    "SDID",
                    0,
                    0.0,
                    engine=None,
                    att=None,
                    lo=None,
                    hi=None,
                    se_raw=None,
                    error="RuntimeError: x",
                ),
                fit_row("CV_rolling", 56, 0.3, engine="bootstrap/clt", pick="GSDID"),
                fit_row("GoogleMM", 0, 0.075),
                fit_row("GoogleMM", 28, 0.0, y=0.0),
            ]
        )
        raw = runner.raw_rows(fits, holdout())
        self.assertEqual(list(raw.columns), runner.RAW_COLUMNS)
        self.assertEqual(
            raw.method.tolist(),
            [
                "GSDID[bootstrap_frozen_clt]",
                "SDID[bootstrap_frozen_clt]",
                "CV_rolling",
                "GoogleMM",
            ],
        )
        self.assertEqual(raw.rep.tolist(), [22, 21, 23, 21])
        self.assertEqual(raw.effect.tolist(), [-0.05, 0.0, -0.3, -0.075])
        self.assertEqual(raw.tau_hat[0], -0.05)
        self.assertEqual(raw.se[0], 0.015)
        self.assertTrue(math.isnan(raw.se[3]))
        self.assertEqual(raw.true_cf_mean[0], 1000.0 / (2 * DUR))
        self.assertEqual(raw.pick.tolist(), [None, None, "CV[GSDID]", None])
        self.assertEqual(raw.engine[3], "ext")
        self.assertEqual(raw.n_control[0], runner.N_STATES - 2)

    def test_plugin_rows_keep_their_standard_error_and_engine(self) -> None:
        fits = pd.DataFrame([fit_row("Plugged", 28, 0.0, engine="analytic/t", df=7.5)])
        raw = runner.raw_rows(fits, holdout(), {"analytic/t"})
        self.assertEqual(raw.method.tolist(), ["Plugged"])
        self.assertEqual(raw.se[0], 0.015)
        self.assertEqual(
            (raw.engine[0], raw.ci_method[0], raw.df[0]), ("analytic", "t", 7.5)
        )
        self.assertTrue(math.isnan(runner.raw_rows(fits, holdout()).se[0]))

    def test_a_failed_one_state_fit_takes_the_placebo_label(self) -> None:
        self.assertEqual(runner._label("SDID", None, 1), "SDID[placebo_clt]")
        self.assertEqual(runner._label("SC", None, 3), "SC[placebo_clt]")
        self.assertEqual(runner._label("FectGsynth", None, 3), "FectGsynth")


class OrderTest(unittest.TestCase):
    def test_rows_go_by_method_group_then_shop_group_then_name(self) -> None:
        raw = pd.DataFrame(
            {
                "shop": ["sim_0003", "sim_0002", "sim_0002", "sim_0001", "sim_0001"],
                "method": [
                    "CausalPy",
                    "CausalPy",
                    "SC[placebo_clt]",
                    "CausalPy",
                    "CV_rolling",
                ],
            }
        )
        out = runner._ordered(raw, {"sim_0001": 6, "sim_0002": 0, "sim_0003": 1})
        self.assertEqual(
            list(zip(out.shop, out.method)),
            [
                ("sim_0002", "SC[placebo_clt]"),
                ("sim_0001", "CV_rolling"),
                ("sim_0002", "CausalPy"),
                ("sim_0001", "CausalPy"),
                ("sim_0003", "CausalPy"),
            ],
        )

    def test_plugins_come_last_in_their_own_group(self) -> None:
        raw = pd.DataFrame(
            {"shop": ["sim_0001", "sim_0001"], "method": ["Plugged", "CausalPy"]}
        )
        out = runner._ordered(raw, {"sim_0001": 0}, (*runner.ROW_GROUPS, ("Plugged",)))
        self.assertEqual(out.method.tolist(), ["CausalPy", "Plugged"])


class JobsTest(unittest.TestCase):
    def test_one_job_per_window_and_drop_one_per_asc_window_one_for_geolift_legacy(
        self,
    ) -> None:
        h = holdout()
        p = panel()
        h["cutoff"] = str(p.index[PRE + 4 * DUR].date())
        work = runner.jobs(p, h, ["SC", "ASC", runner.GEOLIFT_LEGACY])
        self.assertEqual(
            [
                sum(j[2] == m for j in work)
                for m in ("SC", "ASC", runner.GEOLIFT_LEGACY)
            ],
            [len(TEST_OFFSETS) * len(runner.DROPS), len(TEST_OFFSETS), 1],
        )
        self.assertEqual(work[0][5].shape, (PRE + DUR, 8))

    def test_asc_drops_shift_its_zero_drop_fit_exactly(self) -> None:
        h = holdout()
        p = panel()
        h["cutoff"] = str(p.index[PRE + 4 * DUR].date())
        (job,) = [j for j in runner.jobs(p, h, ["ASC"]) if j[3] == TEST_OFFSETS[1]]
        rows = runner._job(job)
        base = rows[0]
        self.assertIsNone(base["error"])
        self.assertEqual([r["drop"] for r in rows], list(runner.DROPS))
        self.assertEqual(
            [r["extrapolated"] for r in rows],
            [False] + [True] * (len(runner.DROPS) - 1),
        )
        for r in rows[1:]:
            self.assertEqual(r["att"], base["att"] - r["drop"] * base["y"])
            self.assertEqual(r["se_raw"], base["se_raw"])


def windows() -> dict[int, pd.DataFrame]:
    p = panel()
    cut = PRE + 4 * DUR
    cols = [c for c in p.columns if c != "__outage__"]
    return {o: p.iloc[cut + o - PRE : cut + o + DUR][cols] for o in TEST_OFFSETS}


def fake_r(args: list[str], **kwargs: object) -> subprocess.CompletedProcess:
    """Stands in for `geolift_legacy.R`: every window's effect is -10 x its number,
    with no interval for window 1."""
    w = pd.read_csv(args[3]).window.unique()
    r = pd.DataFrame({"window": w, "incremental": -10.0 * w, "pvalue": 0.5})
    r["lower"], r["upper"] = r.incremental - 5, (r.incremental + 5).where(r.window != 1)
    r.assign(error=None, seconds=1.25).to_csv(args[4], index=False)
    return subprocess.CompletedProcess(args, 0, "", "")


class GeoLiftLegacyTest(unittest.TestCase):
    def test_rows_come_from_the_r_script_one_per_window_and_drop(self) -> None:
        with (
            patch.object(runner, "_find_rscript", return_value=("Rscript", "")),
            patch.object(runner.subprocess, "run", side_effect=fake_r),
        ):
            rows = runner._geolift_legacy(windows(), KEY)
        self.assertEqual(len(rows), len(TEST_OFFSETS) * len(runner.DROPS))
        self.assertEqual(
            (rows[2]["att"], rows[2]["lo"], rows[2]["hi"]), (-20, -25, -15)
        )
        self.assertEqual((rows[2]["engine"], rows[2]["seconds"]), ("geolift_r", 1.25))
        self.assertIsNone(rows[1]["att"])
        self.assertIn("no estimate or interval", rows[1]["error"])

    def test_a_failed_r_run_is_recorded_on_every_row(self) -> None:
        failed = subprocess.CompletedProcess([], 1, "", "Error in GeoDataRead")
        cases = {
            "no R loads GeoLift": {"return_value": (None, "no R loads GeoLift")},
            "geolift_legacy.R failed: Error in GeoDataRead": {
                "return_value": ("Rscript", "")
            },
        }
        for message, find in cases.items():
            with (
                patch.object(runner, "_find_rscript", **find),
                patch.object(runner.subprocess, "run", return_value=failed),
            ):
                rows = runner._geolift_legacy(windows(), KEY)
            self.assertEqual({r["error"] for r in rows}, {f"RuntimeError: {message}"})
            self.assertEqual({r["att"] for r in rows}, {None})


def shop_panels(n_shops: int) -> dict[str, pd.DataFrame]:
    rng = np.random.default_rng(5)
    index = pd.date_range("2024-01-01", periods=600, name="date")
    out = {}
    for i in range(n_shops):
        wide = pd.DataFrame(
            rng.gamma(2.0, 50.0, (len(index), 40)),
            index=index,
            columns=[f"state_{j:02d}" for j in range(40)],
        )
        wide["__outage__"] = 0.0
        out[f"sim_{i:04d}"] = wide
    return out


class RunTest(unittest.TestCase):
    def test_shards_then_one_run_scores_and_each_shop_fits_only_missing_methods(
        self,
    ) -> None:
        panels = shop_panels(geobench.FIRST_SLOTS + 2)
        mm, az = "GoogleMM", "AzcausalASDID_jackknife"
        with (
            tempfile.TemporaryDirectory() as out,
            patch.object(runner.geobench, "fetch", return_value="shops.parquet"),
            patch.object(runner.geobench, "load_panels", return_value=panels),
        ):
            for shard in ("0/2", "1/2"):
                part = runner.run(out, None, [mm], 2, shard, 1, 8)
                self.assertEqual(len(part), len(TEST_OFFSETS) * len(runner.DROPS))
            self.assertFalse(os.path.exists(f"{out}/raw"))
            with patch.object(runner, "parallel_reps") as refit:
                first = runner.run(out, None, [mm], 2, "0/1", 1, 8)
            refit.assert_not_called()
            self.assertEqual(set(first.method), {mm})
            self.assertTrue(first.tau_hat.notna().all())
            cells = pd.read_csv(f"{out}/cells.csv")
            self.assertEqual((set(cells.method), len(cells)), ({mm}, len(runner.DROPS)))
            with patch.object(
                runner, "parallel_reps", wraps=runner.parallel_reps
            ) as fit:
                runner.run(out, None, [az], 2, "0/1", 1, 8)
            self.assertEqual({j[2] for j in fit.call_args.args[0]}, {az})
            shop = pd.read_parquet(f"{out}/shops/{first.shop.iat[0]}.parquet")
            self.assertEqual(shop.method.drop_duplicates().tolist(), [mm, az])
            again = runner.run(out, None, [mm], 2, "0/1", 1, 8)
            cols = [c for c in first.columns if c != "seconds"]
            self.assertTrue(again[cols].equals(first[cols]))
            self.assertEqual(
                sorted(os.listdir(f"{out}/shops")),
                sorted(f"{s}.parquet" for s in set(first.shop)),
            )


class PluginTest(unittest.TestCase):
    def test_a_plugin_job_is_fitted_by_the_plugin(self) -> None:
        h = holdout()
        p = panel()
        h["cutoff"] = str(p.index[PRE + 4 * DUR].date())
        work = runner.jobs(p, h, ["Plugged"], {"Plugged": PLUGIN})
        self.assertEqual(len(work), len(TEST_OFFSETS) * len(runner.DROPS))
        self.assertIs(work[0][6], PLUGIN)
        (row,) = runner._job(work[0])
        self.assertIsNone(row["error"])
        self.assertEqual((row["engine"], row["df"]), ("analytic/t", 7.5))
        self.assertTrue(math.isfinite(row["att"]))

    def test_a_plugin_cannot_take_a_shipped_name(self) -> None:
        taken = Plugin("SDID", _sdid, ("analytic", "t"), _degrees_of_freedom)
        with self.assertRaisesRegex(ValueError, "already in use"):
            runner.main(["--out-dir", "unused", "--methods", "SC"], plugins=(taken,))


class MainTest(unittest.TestCase):
    def test_unknown_method_is_refused(self) -> None:
        with self.assertRaises(SystemExit):
            runner.main(["--out-dir", "unused", "--methods", "SC,NotAMethod"])

    def test_plugins_are_selectable_but_not_default(self) -> None:
        with patch.object(runner, "run", return_value=pd.DataFrame()) as run:
            runner.main(["--out-dir", "o", "--methods", "Plugged"], plugins=(PLUGIN,))
            runner.main(["--out-dir", "o"], plugins=(PLUGIN,))
        (picked, plugins), (default, _) = [
            (c.args[2], c.args[7]) for c in run.call_args_list
        ]
        self.assertEqual((picked, plugins), (["Plugged"], (PLUGIN,)))
        self.assertNotIn("Plugged", default)
