# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""The interface between the adapters and our R scripts, checked without R or the
benchmarks extra: the command lines, the panels and JSON they exchange, and how
`Rscript` is found."""

import json
import math
import os
import tempfile
import unittest
from types import SimpleNamespace
from typing import cast
from unittest import mock

import pandas as pd

from .. import external_adapters


def _tiny_panel() -> SimpleNamespace:
    """Four geos over six days; geos 0 and 1 are treated on the last two days."""
    dates = pd.date_range("2026-01-01", periods=6)
    df = pd.DataFrame(
        [
            {"unit": u, "date": d, "y": 10.0 * (u + 1) + t, "treated": int(u < 2)}
            for u in range(4)
            for t, d in enumerate(dates)
        ]
    )
    return SimpleNamespace(
        df=df,
        unit_id_var="unit",
        date_var="date",
        outcome_var="y",
        treatment_var="treated",
        post_periods=[4, 5],
    )


_FITTED: dict[str, object] = {
    "outcome": "fitted",
    "effect": 2.0,
    "effect_se": 0.5,
    "effect_lower": 1.0,
    "effect_upper": 3.0,
    "lift": 0.1,
    "lift_lower": 0.05,
    "lift_upper": 0.15,
    "p_value": 0.01,
    "excludes_zero": True,
    "counterfactual_mean": 20.0,
    "seconds": 9.0,
}

# (adapter, script, panel columns R reads, flags after --panel and --result) for
# `_tiny_panel()` at alpha 0.1 and seed 3.
_R_TOOLS: tuple[tuple[str, str, list[str], list[str]], ...] = (
    (
        "geolift_legacy_fit",
        "run_geolift.R",
        ["location", "date", "Y"],
        ["--treated", "0,1", "--first-day", "5", "--last-day", "6", "--alpha", "0.1"],
    ),
    (
        "causalimpact_fit",
        "run_causalimpact.R",
        ["geo", "date", "Y"],
        [
            "--treated",
            "0,1",
            "--first-day",
            "5",
            "--last-day",
            "6",
            "--alpha",
            "0.1",
            "--seasons",
            "1",
            "--mcmc-draws",
            "1000",
            "--seed",
            "3",
        ],
    ),
    (
        "fect_fit",
        "run_fect.R",
        ["id", "time", "Y", "D"],
        ["--alpha", "0.1", "--nboots", "200", "--seed", "3"],
    ),
)


class RPayloadTest(unittest.TestCase):
    """`_r_payload_result` maps each JSON shape our R scripts can write."""

    def _result(self, payload: dict[str, object]) -> external_adapters.ExtResult:
        return external_adapters._r_payload_result(payload, 1.5)

    def test_a_fitted_payload_fills_every_number(self) -> None:
        expected = external_adapters.ExtResult(
            att_pct=0.1,
            ci_lo=0.05,
            ci_hi=0.15,
            att_level=2.0,
            ci_lower_level=1.0,
            ci_upper_level=3.0,
            se_level=0.5,
            seconds=1.5,
        )
        self.assertEqual(self._result(_FITTED), expected)

    def test_null_missing_and_unparsable_numbers_are_none(self) -> None:
        payload: dict[str, object] = {
            "outcome": "fitted",
            "effect": None,
            "lift": "0.2",
            "effect_lower": "n/a",
            "lift_upper": math.nan,
        }
        expected = external_adapters.ExtResult(att_pct=0.2, seconds=1.5)
        self.assertEqual(self._result(payload), expected)

    def test_a_failure_keeps_its_message_and_no_numbers(self) -> None:
        payload: dict[str, object] = {
            "outcome": "failed",
            "failure": "singular matrix",
            "effect": 2.0,
        }
        expected = external_adapters.ExtResult(error="singular matrix", seconds=1.5)
        self.assertEqual(self._result(payload), expected)

    def test_a_null_failure_message_is_still_an_error(self) -> None:
        payload: dict[str, object] = {"outcome": "failed", "failure": None}
        expected = external_adapters.ExtResult(error="R error", seconds=1.5)
        self.assertEqual(self._result(payload), expected)

    def test_a_payload_without_an_outcome_is_an_r_error(self) -> None:
        expected = external_adapters.ExtResult(error="R error", seconds=1.5)
        self.assertEqual(self._result({"effect": 2.0}), expected)


class RToolInterfaceTest(unittest.TestCase):
    """Each R adapter's command line and the panel it writes."""

    def _run(
        self,
        adapter: str,
        result_text: str,
        seen: dict[str, object],
        returncode: int = 0,
        stderr: str = "",
    ) -> external_adapters.ExtResult:
        def run(command: list[str], **kwargs: object) -> SimpleNamespace:
            panel_path = command[command.index("--panel") + 1]
            seen["command"] = command
            seen["env"] = kwargs["env"]
            seen["columns"] = list(pd.read_csv(panel_path).columns)
            seen["workdir"] = os.path.dirname(panel_path)
            with open(command[command.index("--result") + 1], "w") as f:
                f.write(result_text)
            return SimpleNamespace(returncode=returncode, stdout="", stderr=stderr)

        with (
            mock.patch.object(
                external_adapters, "_find_rscript", return_value=("/r/Rscript", "")
            ),
            mock.patch.object(external_adapters.subprocess, "run", side_effect=run),
        ):
            fit = getattr(external_adapters, adapter)
            return fit(_tiny_panel(), 0.1, seed=3)

    def test_each_tool_runs_its_script_with_its_flags(self) -> None:
        for adapter, script, columns, flags in _R_TOOLS:
            with self.subTest(adapter=adapter):
                seen: dict[str, object] = {}
                result = self._run(adapter, json.dumps(_FITTED), seen)
                workdir = cast(str, seen["workdir"])
                expected = [
                    "/r/Rscript",
                    os.path.join(workdir, script),
                    "--panel",
                    os.path.join(workdir, "panel.csv"),
                    "--result",
                    os.path.join(workdir, "result.json"),
                    *flags,
                ]
                self.assertEqual(seen["command"], expected)
                self.assertEqual(seen["columns"], columns)
                env = cast(dict[str, str], seen["env"])
                self.assertEqual(
                    (env["OMP_NUM_THREADS"], env["OPENBLAS_NUM_THREADS"]), ("1", "1")
                )
                self.assertEqual((result.att_level, result.se_level), (2.0, 0.5))
                self.assertFalse(os.path.exists(workdir))

    def test_unreadable_json_raises_and_removes_the_workdir(self) -> None:
        seen: dict[str, object] = {}
        with self.assertRaises(json.JSONDecodeError):
            self._run("fect_fit", "not json", seen)
        self.assertFalse(os.path.exists(cast(str, seen["workdir"])))

    def test_a_failed_rscript_reports_its_exit_code_and_last_output(self) -> None:
        seen: dict[str, object] = {}
        result = self._run(
            "geolift_legacy_fit", json.dumps(_FITTED), seen, 1, "x" * 400
        )
        expected = external_adapters.ExtResult(
            error="Rscript rc=1: " + "x" * 300, seconds=result.seconds
        )
        self.assertEqual(result, expected)


class FindRscriptTest(unittest.TestCase):
    def setUp(self) -> None:
        external_adapters._find_rscript.cache_clear()
        self.addCleanup(external_adapters._find_rscript.cache_clear)
        env = {k: v for k, v in os.environ.items() if k != "GEOLIFT_RSCRIPT"}
        patcher = mock.patch.dict("os.environ", env, clear=True)
        patcher.start()
        self.addCleanup(patcher.stop)

    def test_probes_and_returns_the_path_shutil_which_resolves(self) -> None:
        """Each PATH directory is resolved by `shutil.which("Rscript", path=d)`, which
        gives `Rscript.exe` on Windows; that exact path is probed and returned."""
        bin_dir = r"C:\Program Files\R\R-4.6.2\bin"
        exe = bin_dir + r"\Rscript.exe"
        with (
            mock.patch.object(
                external_adapters.os, "get_exec_path", return_value=[bin_dir]
            ),
            mock.patch.object(
                external_adapters.shutil, "which", return_value=exe
            ) as which,
            mock.patch.object(
                external_adapters.subprocess,
                "run",
                return_value=SimpleNamespace(returncode=0),
            ) as run,
        ):
            found = external_adapters._find_rscript(("GeoLift", "jsonlite"))
        self.assertEqual(found, (exe, ""))
        which.assert_called_once_with("Rscript", path=bin_dir)
        self.assertEqual(run.call_args.args[0][:2], [exe, "-e"])

    def test_skips_a_directory_named_rscript_on_path(self) -> None:
        """With the real lookup, a directory called `Rscript` earlier on PATH is never
        probed; the executable `Rscript` after it is the only candidate run."""
        with tempfile.TemporaryDirectory() as tmp:
            first, second = os.path.join(tmp, "first"), os.path.join(tmp, "second")
            os.makedirs(os.path.join(first, "Rscript"))
            os.makedirs(second)
            rscript = os.path.join(second, "Rscript")
            with open(rscript, "w") as f:
                f.write("#!/bin/sh\nexit 0\n")
            os.chmod(rscript, 0o755)
            os.environ["PATH"] = os.pathsep.join([first, second])
            real_run = external_adapters.subprocess.run
            with mock.patch.object(
                external_adapters.subprocess, "run", wraps=real_run
            ) as run:
                found = external_adapters._find_rscript(("GeoLift", "jsonlite"))
        self.assertEqual(found, (rscript, ""))
        self.assertEqual([c.args[0][0] for c in run.call_args_list], [rscript])
