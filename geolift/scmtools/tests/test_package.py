# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import ast
import importlib
import inspect
import sys
import traceback
import warnings
from typing import Any
from unittest import mock, TestCase

package = importlib.import_module("..", __package__)
_EXPECTED_TAG = "GeoLift" if __name__.startswith("geolift.") else "SCMTools"


class PackageTest(TestCase):
    def test_exports_load_on_first_access(self) -> None:
        self.assertNotIn("SDIDModel", vars(package))
        sdid = importlib.import_module(".methods.sdid_model", package.__name__)
        self.assertIs(package.SDIDModel, sdid.SDIDModel)

    def test_every_export_resolves(self) -> None:
        for name in package.__all__:
            with self.subTest(name):
                self.assertTrue(hasattr(package, name))

    def test_gsdid_is_public_without_legacy_asdid(self) -> None:
        gsdid = importlib.import_module(".methods.gsdid_model", package.__name__)
        self.assertIs(package.GSDIDModel, gsdid.GSDIDModel)
        self.assertNotIn("ASDIDModel", package.__all__)
        with self.assertRaises(AttributeError):
            package.ASDIDModel  # noqa: B018
        with self.assertRaisesRegex(ModuleNotFoundError, r"\.methods\.asdid_model"):
            importlib.import_module(".methods.asdid_model", package.__name__)

    def test_staggered_gsdid_is_public_without_legacy_asdid(self) -> None:
        staggered = importlib.import_module(
            ".methods.staggered_sdid_model", package.__name__
        )
        self.assertIs(package.StaggeredGSDIDModel, staggered.StaggeredGSDIDModel)
        self.assertIs(package.StaggeredGSDIDModel._cell_model_class, package.GSDIDModel)
        self.assertIn("StaggeredGSDIDModel", package.__all__)
        self.assertNotIn("StaggeredASDIDModel", package.__all__)
        with self.assertRaises(AttributeError):
            package.StaggeredASDIDModel  # noqa: B018
        with self.assertRaises(AttributeError):
            staggered.StaggeredASDIDModel  # noqa: B018

    def test_mean2_imports_statsmodels_without_internal(self) -> None:
        # Like the release, this test runs without `internal/`.
        with self.assertRaises(ModuleNotFoundError):
            importlib.import_module(".internal", package.__name__)
        mean2 = importlib.import_module(".methods.mean2_model", package.__name__)
        self.assertIs(mean2.sm, sys.modules["statsmodels.api"])

    def test_unknown_name_raises_attribute_error(self) -> None:
        with self.assertRaises(AttributeError):
            package.NotAName  # noqa: B018

    def test_type_checking_imports_match_exports(self) -> None:
        tree = ast.parse(inspect.getsource(package))
        guarded = next(
            node
            for node in tree.body
            if isinstance(node, ast.If) and ast.unparse(node.test) == "TYPE_CHECKING"
        )
        imported = {
            alias.name
            for node in guarded.body
            if isinstance(node, ast.ImportFrom)
            for alias in node.names
        }
        self.assertEqual(
            imported, (set(package.__all__) - {"__version__"}) | set(package._QUALIFIED)
        )

    def test_base_classes_are_plain_and_kept_out_of_star_imports(self) -> None:
        exceptions = importlib.import_module(".exceptions", package.__name__)
        self.assertEqual(
            (exceptions.Warning.__name__, exceptions.Error.__name__),
            ("Warning", "Error"),
        )
        self.assertIs(package.Warning, exceptions.Warning)
        self.assertIs(package.SCMToolsWarning, exceptions.Warning)
        self.assertIs(package.SCMToolsError, exceptions.Error)
        self.assertTrue(set(package.__all__).isdisjoint(package._QUALIFIED))
        shown = warnings.formatwarning("x", exceptions.Warning, "f.py", 1, line="")
        self.assertEqual(shown, "f.py:1: Warning: x\n")


class CallTagTest(TestCase):
    def setUp(self) -> None:
        self.mde = importlib.import_module(".power.mde", package.__name__)
        self.utils = importlib.import_module(".utils.main", package.__name__)

    def test_an_error_from_a_direct_call_is_tagged(self) -> None:
        try:
            package.mde_from_se(-1.0, alpha=0.05, power=0.8)
        except ValueError as error:
            caught = error
        else:
            self.fail("mde_from_se(-1.0) did not raise")

        self.assertEqual(
            str(caught),
            f"{_EXPECTED_TAG}: se must be finite and strictly positive; got -1.0.",
        )
        frames = traceback.extract_tb(caught.__traceback__)
        self.assertEqual(frames[-1].filename, self.mde.__file__)

    def test_an_error_raised_outside_the_package_is_not_tagged(self) -> None:
        with (
            mock.patch.object(
                self.mde.stats.norm, "ppf", side_effect=ValueError("scipy says no")
            ),
            self.assertRaises(ValueError) as caught,
        ):
            package.mde_from_se(1.0, alpha=0.05, power=0.8)

        self.assertEqual(str(caught.exception), "scipy says no")

    def test_an_error_raised_outside_python_follows_its_own_flag(self) -> None:
        def raising(own: bool) -> ValueError:
            error = ValueError("from the Rust core")
            error._own = own  # pyrefly: ignore[missing-attribute]
            return error

        for own, shown in (
            (True, f"{_EXPECTED_TAG}: from the Rust core"),
            (False, "from the Rust core"),
        ):
            with (
                self.subTest(own=own),
                mock.patch.object(self.mde.stats.norm, "ppf", side_effect=raising(own)),
                self.assertRaises(ValueError) as caught,
            ):
                package.mde_from_se(1.0, alpha=0.05, power=0.8)
            self.assertEqual(str(caught.exception), shown)

    def test_an_error_python_raises_on_a_package_line_is_not_tagged(self) -> None:
        with self.assertRaises(TypeError) as caught:
            package.mde_from_se("abc", alpha=0.05, power=0.8)

        self.assertEqual(str(caught.exception), "must be real number, not str")

    def test_a_warning_from_a_direct_call_is_tagged_at_the_caller(self) -> None:
        real = self.mde.stats.norm.ppf

        def noisy(*args: Any) -> Any:
            warnings.warn("numpy text", DeprecationWarning, stacklevel=2)
            self.utils.warn_caller("note")
            return real(*args)

        with (
            mock.patch.object(self.mde.stats.norm, "ppf", noisy),
            warnings.catch_warnings(record=True) as caught,
        ):
            warnings.simplefilter("always")
            package.mde_from_se(1.0, alpha=0.05, power=0.8)

        seen = {(w.category, str(w.message), w.filename) for w in caught}
        self.assertEqual(
            seen,
            {
                (DeprecationWarning, "numpy text", __file__),
                (package.Warning, f"{_EXPECTED_TAG}: note", __file__),
            },
        )
        note = next(w for w in caught if w.category is package.Warning)
        shown = warnings.formatwarning(note.message, note.category, "f.py", 1, line="")
        self.assertEqual(shown, f"f.py:1: Warning: {_EXPECTED_TAG}: note\n")

    def test_wrapped_calls_keep_their_signature(self) -> None:
        for call in (package.mde_from_se, package.SCModel.fit, package.StudyConfig):
            with self.subTest(call.__qualname__):
                self.assertEqual(
                    inspect.signature(call),
                    inspect.signature(getattr(call, "__wrapped__", call)),
                )
                self.assertNotIn("args", inspect.signature(call).parameters)
