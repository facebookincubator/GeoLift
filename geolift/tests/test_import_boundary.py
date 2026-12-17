# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import ast
import fnmatch
import importlib
import os
import unittest
from pathlib import Path

from .. import scmtools

_PACKAGE: str = __name__.rsplit(".", 2)[0]
# `scmtools` re-exports from the engine in the source tree and is the engine in the
# release.
_ENGINE: str = scmtools.StudyConfig.__module__.rpartition(".")[0]
# The engine's public names kept out of its `__all__` (`Warning`, `Error`, aliases).
_QUALIFIED: set[str] = set(importlib.import_module(_ENGINE)._QUALIFIED)
_ALLOWED: set[str] = set(scmtools.__all__) | _QUALIFIED


def _crosses_boundary(
    node: ast.Import | ast.ImportFrom, depth: int, bridge: bool, public: set[str]
) -> bool:
    """Whether `node` breaks the boundary `ImportBoundaryTest` describes. `depth` is
    the most relative levels that stay inside GeoLift, and `bridge` marks the
    source tree's `scmtools.py`."""
    if isinstance(node, ast.Import):
        return any(
            a.name == p or a.name.startswith(f"{p}.")
            for a in node.names
            for p in (_PACKAGE, _ENGINE)
        )
    module = node.module or ""
    names = {a.name for a in node.names}
    if node.level:
        return (
            node.level > depth
            or module.startswith("scmtools.")
            or (module == "scmtools" and not names <= _ALLOWED)
        )
    parent, _, leaf = _ENGINE.rpartition(".")
    engine = module == _ENGINE or (module == parent and leaf in names)
    return (
        module == _PACKAGE
        or module.startswith(f"{_PACKAGE}.")
        or module.startswith(f"{_ENGINE}.")
        or (engine and not (bridge and names <= public | _QUALIFIED))
    )


class ImportBoundaryTest(unittest.TestCase):
    """GeoLift reaches SCMTools only as `from .scmtools import <name>`, for a name in
    `scmtools.__all__` or one of the engine's qualified names (`Warning`, `Error` and
    their aliases), and imports itself relatively, so the same source runs in
    the source tree and in the release. Only the source tree's `scmtools.py`, which
    the release leaves out, imports the engine by its own name, and only its public
    names."""

    def test_engine_is_reached_only_through_scmtools(self) -> None:
        public = set(importlib.import_module(_ENGINE).__all__)
        root = os.path.dirname(importlib.import_module(_PACKAGE).__file__ or "")
        offenders: list[str] = []
        scanned = 0
        for dirpath, dirnames, filenames in os.walk(root):
            rel = os.path.relpath(dirpath, root)
            if rel == ".":
                # In the release the engine is nested here, and its own tests check it.
                dirnames[:] = [d for d in dirnames if d != "scmtools"]
            # The deepest relative import that stays inside the GeoLift package.
            depth = 1 if rel == "." else rel.count(os.sep) + 2
            for filename in fnmatch.filter(filenames, "*.py"):
                scanned += 1
                path = os.path.join(dirpath, filename)
                bridge = rel == "." and filename == "scmtools.py"
                tree = ast.parse(Path(path).read_text(), filename=path)
                offenders += [
                    f"{path}:{node.lineno}"
                    for node in ast.walk(tree)
                    if isinstance(node, (ast.Import, ast.ImportFrom))
                    and _crosses_boundary(node, depth, bridge, public)
                ]
        self.assertGreater(scanned, 0, "found no GeoLift modules to check")
        self.assertEqual(offenders, [], "import public names from `.scmtools`")

    def test_base_classes_are_reached_qualified(self) -> None:
        geolift = importlib.import_module(_PACKAGE)
        self.assertIs(geolift.Warning, scmtools.Warning)
        self.assertIs(geolift.Error, scmtools.Error)
        self.assertTrue({"Warning", "Error"}.isdisjoint(geolift.__all__))
