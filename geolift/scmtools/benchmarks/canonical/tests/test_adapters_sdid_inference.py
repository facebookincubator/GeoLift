# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Strict SDID-family inference labels: the shape gate, the realized-construction
check, and the non-strict labels they sit beside."""

from __future__ import annotations

import csv
import os
import tempfile
import unittest
from importlib.util import find_spec
from types import SimpleNamespace
from typing import cast
from unittest import mock

if any(find_spec(name) is None for name in ("diff_diff",)):
    raise unittest.SkipTest("needs the geolift[benchmarks] extra (diff_diff)")

from ....inference.config import Bootstrap, Jackknife, Placebo
from .. import adapters, generator, runner
from ..contract import PanelData
from ..scenarios import Cell, Shape

_ALPHA: float = 0.05
_CFG: generator.GeneratorConfig = generator.GeneratorConfig(n_pre=20, n_post=10)


def _panel(n_treated: int, n_control: int) -> PanelData:
    return generator.generate(
        _CFG,
        scenario="S1",
        n_treated=n_treated,
        n_control=n_control,
        effect=0.10,
        family="counts",
        seed=11,
    )


def _method(label: str | None, name: str = "SDID") -> adapters.SCMToolsMethod:
    return adapters.SCMToolsMethod(
        name=name, kind=adapters._KIND[name], alpha=_ALPHA, inference_label=label
    )


class LegacyLabelsTest(unittest.TestCase):
    def test_legacy_labels_build_the_same_specs(self) -> None:
        self.assertEqual(adapters._spec("sdid", "placebo"), Placebo(ci_method="clt"))
        self.assertEqual(adapters._spec("sdid", "jackknife"), Jackknife())
        self.assertEqual(
            adapters._spec("sdid", "bootstrap_clt"), Bootstrap(ci_method="clt")
        )
        self.assertEqual(
            adapters._spec("sdid", "bootstrap_quantile"),
            Bootstrap(ci_method="quantile"),
        )

    def test_legacy_label_still_falls_back_off_shape(self) -> None:
        """Bootstrap cannot run at one treated unit; the non-strict label reports
        whatever the library substituted, with the engine recording it."""
        est = _method("bootstrap_clt").fit(_panel(1, 10))
        self.assertIsNone(est.error)
        self.assertIsNone(est.not_applicable)
        self.assertEqual(est.engine, "placebo")

    def test_legacy_jackknife_follows_the_shape(self) -> None:
        est = _method("jackknife").fit(_panel(1, 10))
        self.assertIsNone(est.error)
        self.assertEqual(est.loo_scope, "controls_only")


class ShapeGateTest(unittest.TestCase):
    def _reason(self, label: str, n_treated: int, n_control: int) -> str | None:
        return adapters.inference_not_applicable("sdid", label, n_treated, n_control)

    def test_single_treated(self) -> None:
        for label in (
            "bootstrap_frozen_clt",
            "bootstrap_frozen_quantile",
            "bootstrap_perdraw_clt",
            "bootstrap_perdraw_quantile",
            "jackknife_all_units",
        ):
            self.assertRegex(
                cast(str, self._reason(label, 1, 10)), "two treated units", label
            )
        for label in ("placebo_clt", "jackknife_controls_only"):
            self.assertIsNone(self._reason(label, 1, 10), label)

    def test_more_treated_than_donors(self) -> None:
        self.assertRegex(
            cast(str, self._reason("placebo_clt", 5, 3)), "more donors than treated"
        )
        self.assertRegex(
            cast(str, self._reason("jackknife_controls_only", 5, 3)),
            "one treated unit",
        )
        for label in ("jackknife_all_units", "bootstrap_frozen_clt"):
            self.assertIsNone(self._reason(label, 5, 3), label)

    def test_sdid_has_only_the_clt_placebo(self) -> None:
        for label in ("placebo_quantile", "placebo_inversion"):
            self.assertRegex(
                cast(str, self._reason(label, 1, 10)), "no .* placebo construction"
            )

    def test_not_applicable_skips_the_fit(self) -> None:
        method = _method("bootstrap_frozen_clt")
        with mock.patch.object(method, "_build_model") as build:
            est = method.fit(_panel(1, 10))
        build.assert_not_called()
        self.assertIsNotNone(est.not_applicable)
        self.assertIsNone(est.error)
        self.assertIsNone(est.tau_hat)


class RealizedConstructionTest(unittest.TestCase):
    def test_jackknife_scopes_read_back(self) -> None:
        single = _method("jackknife_controls_only").fit(_panel(1, 10))
        self.assertIsNone(single.error)
        self.assertEqual(single.loo_scope, "controls_only")
        multi = _method("jackknife_all_units").fit(_panel(3, 9))
        self.assertIsNone(multi.error)
        self.assertEqual(multi.loo_scope, "all_units")
        self.assertEqual(multi.engine, "jackknife")

    def test_frozen_bootstrap_is_the_default_multi_treated_routing(self) -> None:
        panel = _panel(3, 9)
        default = _method(None).fit(panel)
        frozen = _method("bootstrap_frozen_clt").fit(panel)
        self.assertIsNone(default.error)
        self.assertIsNone(frozen.error)
        for field in ("tau_hat", "lo", "hi", "se"):
            self.assertEqual(getattr(frozen, field), getattr(default, field), field)
        self.assertEqual(frozen.engine, "bootstrap")
        self.assertEqual(frozen.ci_method, "clt")

    def test_frozen_quantile_bootstrap_reads_back(self) -> None:
        for name in ("SDID", "SDID_noTW"):
            est = _method("bootstrap_frozen_quantile", name).fit(_panel(3, 9))
            self.assertIsNone(est.error, name)
            self.assertEqual(
                (est.engine, est.ci_method), ("bootstrap[quantile]", "quantile")
            )

    def test_a_substituted_engine_fails_the_row(self) -> None:
        """With the gate bypassed the library falls back to placebo; the readback
        must turn that into an error rather than a mislabeled estimate."""
        with mock.patch.object(adapters, "_not_applicable", return_value=None):
            est = _method("bootstrap_frozen_clt").fit(_panel(1, 10))
        self.assertRegex(
            cast(str, est.error),
            r"bootstrap_frozen_clt: requested engine=bootstrap .* realized "
            r"engine=placebo",
        )
        self.assertIn("not run as requested", cast(str, est.error))
        self.assertIsNone(est.tau_hat)
        self.assertEqual(est.engine, "placebo")

    def test_mismatch_reports_ci_method_and_scope(self) -> None:
        strict = cast(
            adapters._StrictConstruction,
            adapters._strict("sdid", "jackknife_all_units"),
        )
        model = cast(adapters.SDIDModel, SimpleNamespace(inference_failures={}))
        self.assertIsNone(
            adapters._construction_mismatch(
                model, strict, ("jackknife", "clt", 11), "all_units"
            )
        )
        self.assertRegex(
            cast(
                str,
                adapters._construction_mismatch(
                    model, strict, ("jackknife", "clt", 9), "controls_only"
                ),
            ),
            "realized engine=jackknife ci_method=clt loo_scope=controls_only",
        )


class RunnerNotApplicableTest(unittest.TestCase):
    def test_not_applicable_is_dumped_but_not_scored(self) -> None:
        cells = [Cell("S1", Shape(1, 10), 0.0)]
        with tempfile.TemporaryDirectory() as d:
            raw_path = os.path.join(d, "raw.csv")
            scores = runner.run(
                _CFG,
                cells,
                family="counts",
                method_names=("SDID",),
                reps=2,
                alpha=_ALPHA,
                workers=1,
                inference=("bootstrap_frozen_clt", "placebo_clt"),
                raw_path=raw_path,
            )
            with open(raw_path) as f:
                rows = list(csv.DictReader(f))
        self.assertEqual({s.method for s in scores}, {"SDID[placebo_clt]"})
        frozen = [r for r in rows if r["method"] == "SDID[bootstrap_frozen_clt]"]
        self.assertEqual(len(frozen), 2)
        for r in frozen:
            self.assertRegex(r["not_applicable"], "two treated units")
            self.assertEqual(r["error"], "")
