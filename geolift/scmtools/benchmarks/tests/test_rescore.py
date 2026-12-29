# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""The published scoring rule and the cells.csv / metric_summaries.csv writer."""

from __future__ import annotations

import gzip
import math
import os
import tempfile
import unittest
from statistics import NormalDist
from unittest.mock import patch

import numpy as np
import pandas as pd

from .. import rescore

_NAN = float("nan")


def _fits(rows: list[tuple[float, float, float]], truth: float = 0.1) -> pd.DataFrame:
    tau, lo, hi = zip(*rows)
    return pd.DataFrame(
        {
            "tau_hat": tau,
            "lo": lo,
            "hi": hi,
            "se": _NAN,
            "true_tau": truth,
            "rep": range(len(rows)),
        }
    )


def _raw(method: str, effect: float, n: int, **cols: object) -> pd.DataFrame:
    """``n`` fits of one method and cell, each covering ``effect`` with width 0.2."""
    shift = np.linspace(-0.05, 0.05, n)
    d = pd.DataFrame(
        {
            "scenario": "S1",
            "effect": effect,
            "method": method,
            "rep": range(n),
            "tau_hat": effect + shift,
            "lo": effect + shift - 0.1,
            "hi": effect + shift + 0.1,
            "se": 0.05,
            "true_tau": effect,
        }
    )
    return d.assign(**cols)


class ScoreCellTest(unittest.TestCase):
    def test_zero_width_and_non_finite_intervals_are_failures(self) -> None:
        """Metrics use only fits with lo < hi, both finite; the rest set failure_rate."""
        t = _fits(
            [
                (0.10, 0.00, 0.20),  # covers, does not reject
                (0.12, 0.05, 0.19),  # covers, rejects
                (0.30, 0.25, 0.35),  # misses, rejects
                (0.10, 0.20, 0.20),  # zero width
                (0.10, 0.00, math.inf),
                (_NAN, _NAN, _NAN),
            ]
        )
        out = rescore.score_cell(t, 0.05, "rep")
        self.assertEqual((out["n"], out["n_point"], out["n_interval"]), (6, 5, 3))
        self.assertEqual(out["failure_rate"], 0.5)
        self.assertEqual(out["coverage"], 2 / 3)
        self.assertEqual(out["reject_rate"], 2 / 3)
        err = np.array([0.10, 0.12, 0.30]) - 0.1
        self.assertEqual(out["rmse"], math.sqrt(float((err**2).mean())))

    def test_mc_se_sums_within_clusters(self) -> None:
        x = np.array([1.0, 2.0, 3.0, 4.0])
        self.assertEqual(
            rescore.clustered_se(x, np.array(["a", "a", "b", "b"])), math.sqrt(8) / 4
        )
        self.assertEqual(rescore.clustered_se(x, np.arange(4)), math.sqrt(5) / 4)
        self.assertIsNone(rescore.clustered_se(x[:1], np.arange(1)))


class RescoreMainTest(unittest.TestCase):
    def _run(
        self, suites: dict[str, pd.DataFrame]
    ) -> tuple[pd.DataFrame, pd.DataFrame]:
        return self._run_folders(suites)["no_library_designs"]

    def _run_folders(
        self, suites: dict[str, pd.DataFrame]
    ) -> dict[str, tuple[pd.DataFrame, pd.DataFrame]]:
        """Each written results/ folder's cells and summaries."""
        with tempfile.TemporaryDirectory() as tmp:
            raw, out = os.path.join(tmp, "raw"), os.path.join(tmp, "out")
            for suite, frame in suites.items():
                os.makedirs(os.path.join(raw, suite))
                frame.to_csv(os.path.join(raw, suite, "part.csv.gz"), index=False)
            with patch("sys.argv", ["rescore", raw, out]):
                rescore.main()
            return {
                folder: (
                    pd.read_csv(os.path.join(out, folder, "cells.csv")),
                    pd.read_csv(os.path.join(out, folder, "metric_summaries.csv")),
                )
                for folder in rescore.FOLDERS
                if os.path.exists(os.path.join(out, folder))
            }

    def test_cells_and_summaries(self) -> None:
        shape = {"n_treated": 1, "n_control": 10}
        geox = _raw("MeridianGeoX", 0.1, 20, **shape)
        geox.loc[:1, ["lo", "hi"]] = _NAN  # two point-only fits: 10% failed
        canonical = pd.concat(
            [
                _raw("SDID[placebo_clt]", 0.0, 20, **shape),
                _raw("SDID[bootstrap_frozen_clt]", 0.0, 20, **shape),
                _raw("SDID[placebo_clt]", 0.1, 20, **shape),
                geox,
                _raw(
                    "DiffDiffSDID_placebo", 0.1, 20, not_applicable="too few", **shape
                ),
            ]
        )
        tw = _raw("SC[placebo_clt]", 0.0, 6, scenario="v3", shop=[0, 0, 1, 1, 2, 2])
        tw["n_treated"] = [1, 2, 1, 2, 1, 2]
        tw_sdid = [  # each test at its own default: placebo for one treated state
            _raw("SDID[placebo_clt]", 0.0, 2, scenario="v3", shop=[3, 4], n_treated=1),
            _raw("SDID[bootstrap_frozen_clt]", 0.0, 2, scenario="v3", shop=[3, 4]),
            _raw(
                "SDID[bootstrap_frozen_clt]", 0.0, 4, scenario="v3", shop=[5, 5, 6, 6]
            ),
            _raw("DESIGN", 0.0, 1, scenario="v3", shop=[7], n_treated=1),
        ]
        tw_sdid[1]["n_treated"], tw_sdid[2]["n_treated"] = 1, 2
        tw = pd.concat([tw, *tw_sdid]).assign(n_control=40)
        cells, summaries = self._run({"canonical": canonical, "tw_sim_v3_neutral": tw})

        self.assertEqual(list(cells.columns), rescore.CELL_COLUMNS)
        by = cells[cells.suite == "canonical"].set_index(["method", "effect"])
        g = by.loc[("MeridianGeoX", 0.1)]
        self.assertEqual((g.n_reps, g.n_fail), (20, 2))
        self.assertAlmostEqual(g.failure_rate, 0.1)
        self.assertTrue(g.cell_failed)
        self.assertEqual(g.coverage, 1.0)
        self.assertEqual(g.cell_id, "canonical/S1_baseline/nt1_nc10/eff0.1")
        null = by.loc[("SDID", 0.0)]  # one row: the bootstrap is not a default here
        self.assertEqual((null.inference, null.n_reps), ("placebo_clt", 20))
        self.assertEqual(null["size"], 0.0)
        self.assertTrue(math.isnan(null.power))
        self.assertEqual(by.loc[("SDID", 0.1)].power, 0.5)
        self.assertTrue(math.isnan(g.inference))  # outside tools name no interval
        na = by.loc[("DiffDiffSDID_placebo", 0.1)]
        self.assertFalse(na.applicable)
        self.assertEqual(na.na_reason, "too few")

        by_tw = cells[cells.suite == "tw_sim_v3_neutral"].set_index("method")
        self.assertEqual(sorted(by_tw.index), ["SC", "SDID"])  # no DESIGN row
        self.assertEqual(
            (by_tw.loc["SDID"].n_reps, by_tw.loc["SDID"].inference), (6, "mixed")
        )
        sc = by_tw.loc["SC"]
        self.assertTrue(math.isnan(sc.n_treated))  # holdout sizes vary
        self.assertEqual(sc.cell_id, "tw_sim_v3_neutral/v3/eff0.0")
        fits = tw[tw.method == "SC[placebo_clt]"]
        err = (fits.tau_hat - fits.true_tau).to_numpy()
        self.assertAlmostEqual(
            sc.mc_se_bias, rescore.clustered_se(err, fits.shop.to_numpy())
        )

        rate = summaries[summaries.metric == "failure_rate"]
        self.assertEqual(set(rate.failed_cells), {"included"})
        coverage = summaries[
            (summaries.method == "MeridianGeoX")
            & (summaries.metric == "coverage")
            & (summaries.grouping == "overall")
        ].set_index("failed_cells")
        self.assertEqual(coverage.loc["included", "n_failed_cells"], 1)
        self.assertNotIn("excluded", coverage.index)
        self.assertEqual(
            summaries[summaries.method == "DiffDiffSDID_placebo"].na_reason.tolist(),
            ["too few"],
        )

    def test_rejections_split_by_direction(self) -> None:
        shape = {"n_treated": 1, "n_control": 10}
        null = _raw("SDID[placebo_clt]", 0.0, 4, **shape)
        # a false lift each in reps 0 and 1, a false drop in rep 2, none in rep 3
        null["lo"] = [0.05, 0.01, -0.20, -0.05]
        null["hi"] = [0.15, 0.20, -0.05, 0.05]
        lift = _raw("SDID[placebo_clt]", 0.1, 4, **shape)
        # a wrong-sign drop in rep 0 and a detected lift in rep 1
        lift["lo"] = [-0.30, 0.05, -0.05, 0.0]
        lift["hi"] = [-0.10, 0.20, 0.25, 0.20]
        cells, summaries = self._run({"canonical": pd.concat([null, lift])})

        by = cells.set_index("effect")
        n = by.loc[0.0]
        self.assertEqual(
            (n["size"], n.false_lift_rate, n.false_drop_rate), (0.75, 0.5, 0.25)
        )
        self.assertAlmostEqual(
            n.mc_se_false_lift,
            rescore.clustered_se(np.array([1.0, 1, 0, 0]), np.arange(4)),
        )
        self.assertTrue(math.isnan(n.wrong_sign_rate))
        e = by.loc[0.1]
        self.assertEqual((e.power, e.wrong_sign_rate), (0.5, 0.25))
        self.assertTrue(math.isnan(e.false_lift_rate))
        self.assertTrue(math.isnan(e.false_drop_rate))
        wrong = summaries[
            (summaries.metric == "wrong_sign_rate")
            & (summaries.grouping == "overall")
            & (summaries.failed_cells == "included")
        ]
        self.assertEqual(wrong.level.tolist(), ["0.1"])  # by effect, like power

    def test_geox_designed_reads_its_intervals_at_90_percent(self) -> None:
        """The same fits score at alpha 0.10 as `geox_designed`, in its own folder,
        and at 0.05 as `geox_neutral`."""
        shape = {"scenario": "factor", "n_treated": 12, "n_control": 90}
        fits = _raw("SC", 0.0, 20, se=_NAN, **shape)
        fits.loc[0, ["lo", "hi"]] = [0.02, 0.22]  # misses the truth, 0, by 0.02
        failed_design = _raw("DESIGN", 0.0, 1, se=_NAN, **shape)
        designed = pd.concat([fits, failed_design]).assign(design_id="d", r2=0.9)
        out = self._run_folders({"geox_neutral": fits, "geox_designed": designed})

        self.assertEqual(set(out), {"no_library_designs", "library_designs/geox"})
        neutral = out["no_library_designs"][0].set_index("suite").loc["geox_neutral"]
        cells = out["library_designs/geox"][0]
        self.assertEqual(cells.suite.tolist(), ["geox_designed"])  # no DESIGN row
        g = cells.iloc[0]
        self.assertEqual(
            (g.n_reps, g.cell_id), (20, "geox_designed/factor/nt12_nc90/eff0.0")
        )
        self.assertEqual(g.inference, "placebo_clt")  # its own routing, unlabelled
        self.assertEqual((g.coverage, g["size"]), (0.95, 0.05))
        self.assertEqual((neutral.coverage, neutral["size"]), (0.95, 0.05))
        self.assertAlmostEqual(g.interval_score, 0.2 + (2 / 0.10) * 0.02 / 20)
        self.assertAlmostEqual(neutral.interval_score, 0.2 + (2 / 0.05) * 0.02 / 20)
        # interval-only fits: SE is the half-width over the alpha's normal quantile
        self.assertAlmostEqual(
            g.se_over_sd / neutral.se_over_sd,
            NormalDist().inv_cdf(0.975) / NormalDist().inv_cdf(0.95),
        )

    def test_unlabelled_sdid_rows_are_named_by_the_multi_treated_default(self) -> None:
        """An unlabelled SDID-family row reads as the bootstrap above one treated
        unit and the placebo at one, as the labelled runs name them."""
        shape = {"scenario": "factor", "n_control": 90}
        designed = pd.concat(
            [
                _raw("SDID", 0.0, 4, n_treated=12, **shape),
                _raw("GSDID_noTW", 0.0, 4, n_treated=12, **shape),
                _raw("SDID_noTW", 0.0, 4, n_treated=1, **shape),
            ]
        )
        cells = self._run_folders({"geox_designed": designed})["library_designs/geox"][
            0
        ]
        self.assertEqual(
            cells.set_index("method").inference.to_dict(),
            {
                "GSDID_noTW": "bootstrap_frozen_clt",
                "SDID": "bootstrap_frozen_clt",
                "SDID_noTW": "placebo_clt",
            },
        )

    def test_a_suite_in_no_folder_stops_the_run(self) -> None:
        folders = {"no_library_designs": ("canonical",)}
        with patch.dict(rescore.FOLDERS, folders, clear=True):
            with self.assertRaisesRegex(SystemExit, "suites in no results/ folder"):
                self._run({"canonical": _raw("SC", 0.0, 2, n_treated=1, n_control=9)})

    def test_a_default_route_that_disagrees_with_the_raw_engine_fails(self) -> None:
        shape = {"scenario": "factor", "n_treated": 12, "n_control": 90}
        ok = _raw("SDID", 0.0, 2, engine="bootstrap", ci_method="clt", **shape)
        self._run_folders({"geox_designed": ok})
        wrong = _raw("SDID", 0.0, 2, engine="placebo", ci_method="clt", **shape)
        with self.assertRaisesRegex(
            ValueError, r"SDID\[bootstrap_frozen_clt\]: placebo/clt"
        ):
            self._run_folders({"geox_designed": wrong})


class RawFileCheckTest(unittest.TestCase):
    """A raw file that cannot hold scorable fits stops the run, naming it."""

    def _main(self, files: dict[str, bytes], raw_name: str = "raw") -> pd.DataFrame:
        with tempfile.TemporaryDirectory() as tmp:
            raw, out = os.path.join(tmp, raw_name), os.path.join(tmp, "out")
            for rel, data in files.items():
                os.makedirs(os.path.dirname(os.path.join(raw, rel)), exist_ok=True)
                with open(os.path.join(raw, rel), "wb") as f:
                    f.write(data)
            with patch("sys.argv", ["rescore", raw, out]):
                rescore.main()
            return pd.read_csv(
                os.path.join(out, "library_designs", "geox", "cells.csv")
            )

    def _fails(self, data: bytes, message: str) -> None:
        with self.assertRaisesRegex(
            ValueError, "geox_designed .*part.csv.gz: .*" + message
        ):
            self._main({"geox_designed/part.csv.gz": data})

    def _csv(self, frame: pd.DataFrame) -> bytes:
        return frame.to_csv(index=False).encode()

    def _fits(self, method: str = "SC", **cols: object) -> pd.DataFrame:
        shape = {"scenario": "factor", "n_treated": 12, "n_control": 90}
        return _raw(method, 0.0, 4, **shape).assign(**cols)

    def test_unreadable_and_empty_files(self) -> None:
        whole = gzip.compress(self._csv(self._fits()))
        self._fails(b"", "not a whole gzip file|empty file")
        self._fails(whole[: len(whole) // 2], "not a whole gzip file")
        self._fails(gzip.compress(b""), "empty file")
        header = self._csv(self._fits()).split(b"\n")[0] + b"\n"
        self._fails(gzip.compress(header), "a header and no rows")
        self._fails(gzip.compress(self._csv(self._fits())[:-5]), "last row is cut off")

    def test_missing_columns(self) -> None:
        for col in ("se", "n_treated", "true_tau"):
            data = gzip.compress(self._csv(self._fits().drop(columns=col)))
            self._fails(data, f"missing columns \\['{col}'\\]")

    def test_files_with_nothing_to_score(self) -> None:
        self._fails(gzip.compress(self._csv(self._fits("DESIGN"))), "only DESIGN rows")
        na = self._fits(not_applicable="too few")
        self._fails(gzip.compress(self._csv(na)), "every fit is not applicable")
        jackknife = self._fits("SDID[jackknife_all_units]")
        self._fails(gzip.compress(self._csv(jackknife)), "no fit at its method's")

    def test_unlabelled_no_intercept_rows_are_dropped_not_checked(self) -> None:
        fits = pd.concat(
            [self._fits("SC_noInt"), self._fits("ASC_noInt"), self._fits("SC")]
        ).assign(engine="placebo", ci_method="clt")
        cells = self._main(
            {"geox_designed/part.csv.gz": gzip.compress(self._csv(fits))}
        )
        self.assertEqual(cells.method.tolist(), ["SC"])

    def test_a_labelled_default_that_disagrees_with_the_raw_engine_fails(self) -> None:
        fits = self._fits(
            "SDID[bootstrap_frozen_clt]", engine="placebo", ci_method="clt"
        )
        self._fails(gzip.compress(self._csv(fits)), "disagree with the raw engine")

    def test_a_fit_both_labelled_and_unlabelled_fails(self) -> None:
        fits = pd.concat([self._fits("SC"), self._fits("SC[placebo_clt]")])
        self._fails(gzip.compress(self._csv(fits)), "both labelled and unlabelled")

    def test_unknown_folders_warn_and_paths_are_escaped(self) -> None:
        data = gzip.compress(self._csv(self._fits()))
        files = {"geox_designed/part.csv.gz": data, "geox-designed/part.csv.gz": data}
        with self.assertLogs(rescore.logger, "WARNING") as logs:
            cells = self._main(files, raw_name="raw[1]")
        self.assertIn("geox-designed", logs.output[0])
        self.assertEqual(cells.n_reps.tolist(), [4])
