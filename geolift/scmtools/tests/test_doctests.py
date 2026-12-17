# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Runs every `>>>` example in the library's docstrings as a test.

Covers the library modules; `internal/`, `benchmarks/` and the tests are left
out. A docstring example that stops matching its output fails
here, so examples stay correct as the code changes.
"""

from __future__ import annotations

import doctest
import importlib
import pkgutil
import sys
import unittest
from types import ModuleType

_PACKAGE: ModuleType = importlib.import_module(__name__.rsplit(".", 2)[0])
_EXCLUDED_TOP_LEVEL: frozenset[str] = frozenset({"benchmarks", "internal", "tests"})
_OPTIONFLAGS: int = doctest.ELLIPSIS | doctest.NORMALIZE_WHITESPACE


def _is_core(name: str) -> bool:
    relative = name[len(_PACKAGE.__name__) + 1 :]
    return relative.split(".")[0] not in _EXCLUDED_TOP_LEVEL


def _raise_if_core(name: str) -> None:
    if _is_core(name):
        raise ImportError(f"{name} failed to import, so its examples cannot run.")


def _core_modules() -> list[str]:
    prefix = f"{_PACKAGE.__name__}."
    return [
        info.name
        for info in pkgutil.walk_packages(
            _PACKAGE.__path__, prefix, onerror=_raise_if_core
        )
        if _is_core(info.name)
    ]


class DocstringExamplesTest(unittest.TestCase):
    def test_discovery_reaches_the_estimators(self) -> None:
        """Guards against a walk that finds nothing and so passes vacuously."""
        names = {name.rsplit(".", 1)[-1] for name in _core_modules()}
        for module in ("configs", "sc_model", "sdid_model", "placebo", "analysis"):
            self.assertIn(module, names)

    def test_docstring_examples_pass(self) -> None:
        # Examples import the released name; point it at this package.
        prefix = _PACKAGE.__name__
        released = "geolift.scmtools"
        aliases = {released: _PACKAGE}
        for name in _core_modules():
            aliases[released + name[len(prefix) :]] = importlib.import_module(name)
        for alias, module in aliases.items():
            if alias not in sys.modules:
                sys.modules[alias] = module
                self.addCleanup(sys.modules.pop, alias, None)
        finder = doctest.DocTestFinder()
        for name in _core_modules():
            module = importlib.import_module(name)
            runner = doctest.DocTestRunner(optionflags=_OPTIONFLAGS)
            for test in finder.find(module):
                runner.run(test)
            with self.subTest(module=name):
                self.assertEqual(runner.failures, 0)
