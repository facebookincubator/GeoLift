# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import unittest

from .. import method_vocab as mv


class ResolveMethodsTest(unittest.TestCase):
    def setUp(self) -> None:
        # A representative runner universe: the shared SCMTools names + a runner-
        # specific extra (RegSC), plus two external tools. Order matters: resolve
        # preserves the `available` order.
        self.available: list[tuple[str, str]] = [
            (mv.SC, mv.SCMTOOLS),
            (mv.ASC_NOINT, mv.SCMTOOLS),
            (mv.SDID, mv.SCMTOOLS),
            (mv.GSDID, mv.SCMTOOLS),
            (mv.GSDID_NOTW, mv.SCMTOOLS),
            ("RegSC", mv.SCMTOOLS),
            (mv.GEOLIFT_LEGACY, mv.EXTERNAL),
            (mv.CAUSALIMPACT, mv.EXTERNAL),
        ]
        self.default: list[str] = [mv.SC, mv.ASC_NOINT, mv.SDID, mv.GSDID]

    def test_no_flags_returns_default(self) -> None:
        self.assertEqual(
            mv.resolve_methods(None, None, self.available, default=self.default),
            self.default,
        )

    def test_no_flags_no_default_returns_all_available(self) -> None:
        self.assertEqual(
            mv.resolve_methods(None, None, self.available),
            [name for name, _ in self.available],
        )

    def test_category_scmtools_selects_all_scmtools_in_order(self) -> None:
        self.assertEqual(
            mv.resolve_methods(mv.SCMTOOLS, None, self.available),
            [mv.SC, mv.ASC_NOINT, mv.SDID, mv.GSDID, mv.GSDID_NOTW, "RegSC"],
        )

    def test_category_external_selects_externals(self) -> None:
        self.assertEqual(
            mv.resolve_methods(mv.EXTERNAL, None, self.available),
            [mv.GEOLIFT_LEGACY, mv.CAUSALIMPACT],
        )

    def test_multi_category_unions_in_available_order(self) -> None:
        self.assertEqual(
            mv.resolve_methods("SCMTools,External", None, self.available),
            [name for name, _ in self.available],
        )

    def test_methods_only_returns_exactly_requested(self) -> None:
        self.assertEqual(
            mv.resolve_methods(None, "SC,GSDID_noTW", self.available),
            [mv.SC, mv.GSDID_NOTW],
        )

    def test_category_and_methods_selects_within_category(self) -> None:
        self.assertEqual(
            mv.resolve_methods(mv.SCMTOOLS, "GSDID_noTW", self.available),
            [mv.GSDID_NOTW],
        )

    def test_methods_outside_requested_category_raises(self) -> None:
        with self.assertRaises(ValueError):
            mv.resolve_methods(mv.SCMTOOLS, "GeoLift-Legacy", self.available)

    def test_unknown_method_raises(self) -> None:
        with self.assertRaises(ValueError):
            mv.resolve_methods(None, "NotAMethod", self.available)

    def test_int_suffixed_names_are_not_method_names(self) -> None:
        """The bare name already means `fit_intercept=True`, so `SC_Int` / `ASC_Int`
        are rejected as unknown."""
        for name in ("SC_Int", "ASC_Int"):
            with self.subTest(name=name), self.assertRaises(ValueError):
                mv.resolve_methods(None, name, self.available)

    def test_unknown_category_raises(self) -> None:
        with self.assertRaises(ValueError):
            mv.resolve_methods("Bogus", None, self.available)


class ToClassNameTest(unittest.TestCase):
    def test_bare_names_translate_to_classes(self) -> None:
        self.assertEqual(mv.to_class_name("SC"), "SCModel")
        self.assertEqual(mv.to_class_name("ASC"), "ASCModel")
        self.assertEqual(mv.to_class_name("SDID"), "SDIDModel")
        self.assertEqual(mv.to_class_name("GSDID"), "GSDIDModel")
        self.assertEqual(mv.to_class_name("DID"), "DIDModel")
        self.assertEqual(mv.to_class_name("RegSC"), "RegularizedSCModel")

    def test_class_names_pass_through(self) -> None:
        self.assertEqual(mv.to_class_name("SCModel"), "SCModel")
        self.assertEqual(mv.to_class_name("DIDModel"), "DIDModel")

    def test_unknown_passes_through(self) -> None:
        # GSDID_noTW has no plain class alias (it is GSDIDModel with a flag), so it
        # passes through for runners to accept or reject.
        self.assertEqual(mv.to_class_name("GSDID_noTW"), "GSDID_noTW")
