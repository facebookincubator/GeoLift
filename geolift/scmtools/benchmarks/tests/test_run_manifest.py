# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""The provenance record written beside a run's artifacts."""

from __future__ import annotations

import json
import os
import tempfile
import unittest
from collections.abc import Callable
from unittest.mock import patch

from .. import run_manifest


def _fake_sl(commit: str, status: str = "", diff: str = "") -> Callable[..., str]:
    def answer(*args: str) -> str:
        if args and args[0] == "log":
            return commit
        return diff if args and args[0] == "diff" else status

    return answer


class BuildTest(unittest.TestCase):
    def test_carries_code_library_and_flag_provenance(self) -> None:
        m = run_manifest.build("canonical", {"reps": 500})
        self.assertEqual(m["runner"], "canonical")
        self.assertEqual(m["config"], {"reps": 500})
        for field in (
            "commit",
            "working_copy_dirty",
            "working_copy_diff_sha256",
            "numpy_version",
            "started_utc",
        ):
            self.assertIn(field, m)

    def test_reports_unknown_rather_than_clean_without_sapling(self) -> None:
        """A run outside a Sapling checkout still gets a manifest, but an unanswerable
        tree must not be recorded as a clean one."""
        with patch.object(run_manifest, "_sl", return_value=None):
            m = run_manifest.build("canonical", {})
        self.assertIsNone(m["commit"])
        self.assertIsNone(m["working_copy_dirty"])

    def test_distinguishes_a_clean_tree_from_an_unanswerable_one(self) -> None:
        with patch.object(run_manifest, "_sl", _fake_sl("abc123", status="")):
            m = run_manifest.build("canonical", {})
        self.assertEqual(m["commit"], "abc123")
        self.assertFalse(m["working_copy_dirty"])  # an empty status IS a clean tree


class WriteTest(unittest.TestCase):
    def test_writes_json_into_the_output_directory(self) -> None:
        with tempfile.TemporaryDirectory() as d:
            out = os.path.join(d, "run")
            run_manifest.write(out, "canonical_benchmark", {"reps": 1000})
            with open(os.path.join(out, run_manifest.MANIFEST_NAME)) as f:
                on_disk = json.load(f)
        self.assertEqual(on_disk["runner"], "canonical_benchmark")
        self.assertEqual(on_disk["config"]["reps"], 1000)

    def test_rejects_incompatible_resume(self) -> None:
        cases = (
            (_fake_sl("new"), {"reps": 1}, "commit"),
            (_fake_sl("old"), {"reps": 2}, "config"),
            (_fake_sl("old", "M file", "patch"), {"reps": 1}, "working_copy"),
        )
        for fake_sl, config, mismatch in cases:
            with self.subTest(mismatch=mismatch), tempfile.TemporaryDirectory() as d:
                with patch.object(run_manifest, "_sl", _fake_sl("old")):
                    run_manifest.write(d, "canonical", {"reps": 1})
                with patch.object(run_manifest, "_sl", fake_sl):
                    with self.assertRaisesRegex(SystemExit, mismatch):
                        run_manifest.write(d, "canonical", config)

    def test_identical_resume_is_allowed(self) -> None:
        with tempfile.TemporaryDirectory() as d:
            for _ in range(2):
                with patch.object(run_manifest, "_sl", _fake_sl("same")):
                    manifest = run_manifest.write(
                        d, "canonical", {"inference": ("a", "b")}
                    )
        self.assertEqual(manifest["config"]["inference"], ["a", "b"])

    def test_rejects_artifacts_without_a_readable_manifest(self) -> None:
        cases = (("scorecard.csv", "x"), (run_manifest.MANIFEST_NAME, "not json"))
        for filename, content in cases:
            with self.subTest(filename=filename), tempfile.TemporaryDirectory() as d:
                with open(os.path.join(d, filename), "w") as f:
                    f.write(content)
                with self.assertRaisesRegex(SystemExit, "fresh output directory"):
                    run_manifest.write(d, "canonical", {})
