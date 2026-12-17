# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Provenance written beside every benchmark run's artifacts.

A results CSV records what the numbers are, never which code produced them. `commit`
is the load-bearing field: seeds are stable, but the panels and the fits also depend
on the DGP, the estimators and the inference layer, all of which live in code.
`working_copy_dirty` qualifies it -- a dirty tree means the results match no commit
at all.
"""

from __future__ import annotations

import hashlib
import json
import os
import subprocess
from datetime import datetime, timezone
from typing import Any

import numpy as np
import pandas as pd

MANIFEST_NAME: str = "manifest.json"
_SL_TIMEOUT_S: int = 30
# The fields two launches must share for their rows to form one result set.
IDENTITY: tuple[str, ...] = (
    "runner",
    "commit",
    "working_copy_dirty",
    "working_copy_diff_sha256",
    "numpy_version",
    "pandas_version",
    "config",
)


def _sl(*args: str) -> str | None:
    """Best-effort `sl` query, or None when Sapling could not answer (not installed, or
    run outside a Sapling checkout). None and "" differ: an empty `sl status` is a CLEAN
    tree, no answer is unknown, and collapsing them would report the latter as the
    former."""
    try:
        done = subprocess.run(
            ["sl", *args],
            capture_output=True,
            text=True,
            timeout=_SL_TIMEOUT_S,
            check=False,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    return done.stdout.strip() if done.returncode == 0 else None


def build(runner: str, config: dict[str, Any]) -> dict[str, Any]:
    """The manifest for one run; unknown Sapling fields remain None."""
    status = _sl("status")
    diff = _sl("diff")
    return {
        "runner": runner,
        "commit": _sl("log", "-r", ".", "-T", "{node}"),
        "working_copy_dirty": None if status is None else bool(status),
        "working_copy_diff_sha256": (
            None if diff is None else hashlib.sha256(diff.encode()).hexdigest()
        ),
        "started_utc": datetime.now(timezone.utc).isoformat(timespec="seconds"),
        "numpy_version": np.__version__,
        "pandas_version": pd.__version__,
        "config": json.loads(json.dumps(config, default=str)),
    }


def write(out_dir: str, runner: str, config: dict[str, Any]) -> dict[str, Any]:
    """Write a manifest, rejecting an incompatible resume."""
    os.makedirs(out_dir, exist_ok=True)
    path = os.path.join(out_dir, MANIFEST_NAME)
    if not os.path.exists(path) and os.listdir(out_dir):
        raise SystemExit(
            f"{out_dir} contains artifacts without {MANIFEST_NAME}; use a fresh output "
            "directory."
        )
    manifest = build(runner, config)
    prior = read(path)
    if os.path.exists(path) and prior is None:
        raise SystemExit(f"{path} is unreadable; use a fresh output directory.")
    mismatches = [
        key for key in IDENTITY if prior is not None and prior.get(key) != manifest[key]
    ]
    if mismatches:
        raise SystemExit(
            f"{path} is incompatible with this run ({', '.join(mismatches)} differ); "
            "use a fresh output directory."
        )
    with open(path, "w") as f:
        json.dump(manifest, f, indent=2, default=str)
    return manifest


def read(path: str) -> dict[str, Any] | None:
    """Read a manifest dictionary, or return None."""
    if not os.path.exists(path):
        return None
    try:
        with open(path) as f:
            loaded = json.load(f)
    except (OSError, ValueError):
        return None
    return loaded if isinstance(loaded, dict) else None
