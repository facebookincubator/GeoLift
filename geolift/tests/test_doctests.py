# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Runs every `>>>` example in GeoLift's docstrings, including the package vignette."""

from __future__ import annotations

import doctest
import importlib
import pkgutil
import sys
import unittest
from types import ModuleType

from .. import scmtools

_PACKAGE: ModuleType = importlib.import_module(__name__.rsplit(".", 2)[0])
# The engine itself: in the source tree `scmtools` re-exports only the names
# GeoLift uses.
_ENGINE: ModuleType = importlib.import_module(
    scmtools.StudyConfig.__module__.rpartition(".")[0]
)
_OPTIONFLAGS: int = doctest.ELLIPSIS | doctest.NORMALIZE_WHITESPACE


def _modules() -> list[str]:
    prefix = f"{_PACKAGE.__name__}."
    # In the release `scmtools` is the nested engine, whose own tests run its examples.
    return [_PACKAGE.__name__] + [
        info.name
        for info in pkgutil.walk_packages(_PACKAGE.__path__, prefix)
        if info.name[len(prefix) :].split(".")[0] not in ("tests", "scmtools")
    ]


class DocstringExamplesTest(unittest.TestCase):
    def test_discovery_reaches_the_package_and_analysis(self) -> None:
        names = set(_modules())
        self.assertIn(_PACKAGE.__name__, names)
        self.assertIn(f"{_PACKAGE.__name__}.analysis", names)

    def test_docstring_examples_pass(self) -> None:
        # Examples import the released names, where `geolift.scmtools` is the engine.
        aliases: dict[str, ModuleType] = {}
        for name in _modules():
            alias = "geolift" + name[len(_PACKAGE.__name__) :]
            aliases[alias] = importlib.import_module(name)
        aliases["geolift.scmtools"] = _ENGINE
        for alias, module in aliases.items():
            if alias not in sys.modules:
                sys.modules[alias] = module
                self.addCleanup(sys.modules.pop, alias, None)
        finder = doctest.DocTestFinder()
        examples = 0
        for name in _modules():
            runner = doctest.DocTestRunner(optionflags=_OPTIONFLAGS)
            for test in finder.find(importlib.import_module(name)):
                examples += len(test.examples)
                runner.run(test)
            with self.subTest(module=name):
                self.assertEqual(runner.failures, 0)
        self.assertGreater(examples, 0, "found no docstring examples to run")
