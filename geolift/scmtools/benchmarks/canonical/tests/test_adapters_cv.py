# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""CV-selected method rows: wiring, the regime-dependent candidate set, and the
apples-to-apples property the benchmark depends on."""

from __future__ import annotations

import unittest
import warnings
from importlib.util import find_spec
from typing import cast
from unittest import mock

if any(find_spec(name) is None for name in ("diff_diff",)):
    raise unittest.SkipTest("needs the geolift[benchmarks] extra (diff_diff)")

from ....exceptions import _PACKAGE_TAG, SCMToolsWarning
from ....selection.cv import select
from ....selection.cv._common import CVScore
from .. import adapters, generator
from ..contract import PanelData


_ALPHA: float = 0.05
_LEGACY_SINGLE = (
    "SC",
    "SC_noInt",
    "ASC",
    "ASC_noInt",
    "SDID",
    "SDID_noTW",
    "GSDID",
    "GSDID_noTW",
)
_LEGACY_MULTI = ("SDID", "SDID_noTW", "GSDID", "GSDID_noTW")


def _panel(n_treated: int = 1, n_control: int = 10) -> PanelData:
    return generator.generate(
        generator.GeneratorConfig(),
        scenario="S1",
        n_treated=n_treated,
        n_control=n_control,
        effect=0.10,
        family="counts",
        seed=7,
    )


class QuietFitWarningsTest(unittest.TestCase):
    def test_ignores_only_the_fit_diagnostics_benchmarks_trip(self) -> None:
        quieted = (
            "The treated pre-period average of y (1.000) differs from the donor "
            "average (9.000) by more than 2x; SC is more reliable when donors are "
            "on the treated scale.",
            "3 of 40 donors average more than 20x or less than 1/20 of the treated "
            "level of y; such donors widen intervals without improving the fit.",
            "SLSQP did not converge (Iteration limit reached); refitting the donor "
            "weights with trust-constr.",
            "Full-fission CV failed for SC, scored inf: fold 0: ValueError: x",
            "Rolling-origin CV failed for SC, scored inf: fold 0: ValueError: x",
            "Full-pre refit failed for SC, excluded: x",
        )
        kept = "outlier removal failed, keeping every donor: x"
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            with adapters.quiet_fit_warnings():
                for message in (*quieted, kept):
                    warnings.warn(message, SCMToolsWarning, stacklevel=2)
        self.assertEqual([str(w.message) for w in caught], [f"{_PACKAGE_TAG}: {kept}"])


class BuildMethodsTest(unittest.TestCase):
    def test_builds_one_method_per_objective(self) -> None:
        built = adapters.build_methods(("CV_rolling", "CV_fission"), _ALPHA, seed=3)
        self.assertEqual([m.name for m in built], ["CV_rolling", "CV_fission"])
        self.assertEqual(
            [cast(adapters.CVMethod, m).objective for m in built],
            ["rolling_origin", "full_fission"],
        )

    def test_both_rows_are_on_by_default(self) -> None:
        for name in ("CV_rolling", "CV_fission"):
            self.assertIn(name, adapters.ALL_METHODS)
            self.assertIn(name, adapters.DEFAULT_METHODS)

    def test_no_cv_hybrid_row(self) -> None:
        """There is no `CV_hybrid` row; asking for one raises as an unknown method."""
        self.assertNotIn("CV_hybrid", adapters.ALL_METHODS)
        with self.assertRaisesRegex(ValueError, "unknown method"):
            adapters.build_methods(("CV_hybrid",), _ALPHA)


class CVMethodFitTest(unittest.TestCase):
    def test_library_default_preserves_previous_candidate_order(self) -> None:
        for n_treated, expected in ((1, _LEGACY_SINGLE), (5, _LEGACY_MULTI)):
            for objective in ("rolling_origin", "full_fission"):
                with (
                    self.subTest(n_treated=n_treated, objective=objective),
                    mock.patch.object(
                        adapters,
                        "select_estimator_by_cv",
                        wraps=select.select_estimator_by_cv,
                    ) as selector,
                    mock.patch.object(
                        select,
                        "score_cv_candidate",
                        side_effect=lambda name, **kwargs: CVScore(name, float("inf")),
                    ) as score,
                ):
                    adapters.CVMethod(name="CV", alpha=_ALPHA, objective=objective).fit(
                        _panel(n_treated)
                    )
                self.assertNotIn("candidates", selector.call_args.kwargs)
                self.assertEqual(
                    tuple(call.args[0] for call in score.call_args_list),
                    expected,
                )

    def test_labels_the_picked_estimator(self) -> None:
        est = adapters.build_methods(("CV_rolling",), _ALPHA, seed=0)[0].fit(_panel())
        self.assertIsNone(est.error)
        self.assertIsNotNone(est.tau_hat)
        label = cast(str, est.label)
        self.assertRegex(label, r"^CV\[.+\]$")
        self.assertIn(
            label[3:-1],
            {adapters._NAME_OF_KIND[k] for k in adapters._CV_WINNER.values()},
        )

    def test_pick_labels_use_the_benchmark_names(self) -> None:
        """A pick is labelled by its fixed row's benchmark name, which is also its
        library name."""
        self.assertEqual(
            {w: adapters._NAME_OF_KIND[k] for w, k in adapters._CV_WINNER.items()},
            {
                "SC": "SC",
                "SC_noInt": "SC_noInt",
                "ASC": "ASC",
                "ASC_noInt": "ASC_noInt",
                "SDID": "SDID",
                "SDID_noTW": "SDID_noTW",
                "GSDID": "GSDID",
                "GSDID_noTW": "GSDID_noTW",
            },
        )
        self.assertEqual(set(adapters._CV_WINNER), set(select.DEFAULT_CANDIDATES))

    def test_multi_treated_restricts_to_the_native_sdid_family(self) -> None:
        """The SC and ASC variants pool treated units into one series, so they are
        not candidates once the panel has several."""
        est = adapters.build_methods(("CV_fission",), _ALPHA, seed=0)[0].fit(
            _panel(n_treated=5, n_control=15)
        )
        self.assertIsNone(est.error)
        self.assertIn(cast(str, est.label)[3:-1], _LEGACY_MULTI)
        self.assertNotIn("SC_noInt", _LEGACY_MULTI)
        self.assertNotIn("ASC_noInt", _LEGACY_MULTI)

    def test_records_the_construction_behind_the_interval(self) -> None:
        """`se` alone cannot be turned back into bounds; the engine + df that produced
        them have to travel with the estimate."""
        est = adapters.build_methods(("CV_rolling",), _ALPHA, seed=0)[0].fit(_panel())
        self.assertIsNone(est.error)
        self.assertTrue(est.engine)
        self.assertIsNotNone(est.degrees_of_freedom)

    def test_cv_row_is_the_same_fit_as_the_fixed_row_it_picked(self) -> None:
        """Without this the CV-vs-fixed comparison is confounded by differing kwargs."""
        panel = _panel()
        cv_est = adapters.build_methods(("CV_rolling",), _ALPHA, seed=0)[0].fit(panel)
        self.assertIsNone(cv_est.error)
        winner = cast(str, cv_est.label)[3:-1]
        fixed_est = adapters.build_methods((winner,), _ALPHA)[0].fit(panel)
        self.assertIsNone(fixed_est.error)
        for field in ("tau_hat", "lo", "hi"):
            self.assertAlmostEqual(
                cast(float, getattr(cv_est, field)),
                cast(float, getattr(fixed_est, field)),
                places=10,
                msg=field,
            )

    def test_each_sc_family_refit_matches_its_fixed_row(self) -> None:
        """Every SC-family winner refits as the fixed row its pick label names, so
        the intercept setting survives the CV path."""
        panel = _panel()
        method = cast(
            adapters.CVMethod, adapters.build_methods(("CV_rolling",), _ALPHA)[0]
        )
        for winner in ("SC", "SC_noInt", "ASC", "ASC_noInt"):
            with self.subTest(winner=winner):
                att, lo, hi, _se, _construction = method._refit(panel, winner)
                name = adapters._NAME_OF_KIND[adapters._CV_WINNER[winner]]
                fixed = adapters.build_methods((name,), _ALPHA)[0].fit(panel)
                self.assertIsNone(fixed.error)
                cv = adapters._to_estimate(att, lo, hi, None, panel)
                for field in ("tau_hat", "lo", "hi"):
                    self.assertAlmostEqual(
                        cast(float, getattr(cv, field)),
                        cast(float, getattr(fixed, field)),
                        places=10,
                        msg=field,
                    )
