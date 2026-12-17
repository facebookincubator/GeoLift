# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""One-sided confidence intervals: the `ci_tails` contract, end to end.

Two properties carry most of the weight here.

The DEFAULT MUST NOT MOVE. `ci_tails="two"` has to reproduce the shipped
interval exactly, not approximately, so the invariance checks assert equality
rather than a tolerance. The golden snapshots cover this too, but they are
skipped under `SCMTOOLS_SKIP_ACADEMIC=1` and their CI frames run at a 5% band,
so they cannot be the guard.

The DIRECTION IS CONFIGURATION. `"lower"` / `"upper"` name which bound is
finite, and the implied test runs the other way: an upper-bounded interval
rejects only when its upper bound is below zero, so it tests `H1: effect < 0`.
That inversion is the single most likely thing to be implemented backwards, so
it is pinned on the sign of the p-value's movement, not just on the bounds.
"""

from __future__ import annotations

import math
import unittest
from types import SimpleNamespace
from typing import Any, cast

import numpy as np
import pandas as pd

from ..configs import ModelConfig, StaggeredStudyConfig, StudyConfig
from ..exceptions import SCMToolsWarning
from ..inference.config import Bootstrap, Conformal, Placebo
from ..inference.conformal import ConformalInference
from ..inference.permutation import PermutationInference
from ..inference.placebo import PlaceboInference
from ..inference.result import InferenceResult
from ..methods.did_model import DIDModel
from ..methods.mean2_model import Mean2Model
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..methods.staggered_did_model import _pre_post_p_value, StaggeredDIDModel
from ..power import analyze_power, MdeResult
from ..utils.constants import (
    AVERAGE_EFFECT,
    ci_col,
    CITails,
    COL_ESTIMATE,
    COL_LOWER,
    COL_SE,
    COL_UPPER,
    KEY_ESTIMATED_EFFECTS,
)
from ..utils.main import format_ci_interval
from ..utils.stats import ci_critical_value, p_value_test_type, wald_limits

_N_PRE = 15
_N_POST = 5
_CL = 0.90


def _panel(
    *, n_treated: int = 1, n_donors: int = 6, effect: float = 0.0
) -> pd.DataFrame:
    """Balanced panel, unit FE + trend + noise, with an additive post-period
    `effect` on the treated units."""
    rng = np.random.RandomState(0)
    rows = []
    for unit in range(n_treated + n_donors):
        unit_fe = rng.normal(0, 1)
        treated = unit < n_treated
        for period in range(_N_PRE + _N_POST):
            shift = effect if (treated and period >= _N_PRE) else 0.0
            rows.append(
                {
                    "unit_id": unit,
                    "ds": pd.Timestamp("2024-01-01") + pd.Timedelta(days=period),
                    "outcome": 100.0
                    + unit_fe
                    + 0.5 * period
                    + rng.normal(0, 0.5)
                    + shift,
                    "is_treated": int(treated),
                }
            )
    return pd.DataFrame(rows)


def _study(panel: pd.DataFrame) -> StudyConfig:
    return StudyConfig(
        panel=panel,
        outcome_var="outcome",
        unit_id_var="unit_id",
        date_var="ds",
        treatment_var="is_treated",
        treatment_ds=cast(
            pd.Timestamp, pd.Timestamp("2024-01-01") + pd.Timedelta(days=_N_PRE)
        ),
    )


def _fit_sc(
    ci_tails: CITails = "two", *, effect: float = 0.0, cl: float = _CL
) -> SCModel:
    model = SCModel(
        confidence_level=cl,
        ci_tails=ci_tails,
        do_backdating=False,
        do_placebo_analysis=False,
        remove_outliers=False,
        print_weights=False,
        verbose=False,
    )
    model.fit(study=_study(_panel(effect=effect)))
    return model


class CutoffHelperTest(unittest.TestCase):
    """The shared arithmetic, independent of any estimator."""

    def test_two_sided_cutoff_is_bit_identical_to_the_legacy_expression(self) -> None:
        import scipy.stats as stats

        for cl in (0.80, 0.90, 0.95, 0.99):
            with self.subTest(cl=cl):
                self.assertEqual(
                    ci_critical_value(cl, "two", 9),
                    float(stats.t.ppf((1 + cl) / 2, 9)),
                )

    def test_one_sided_cutoff_is_smaller(self) -> None:
        self.assertLess(
            ci_critical_value(_CL, "lower", 9), ci_critical_value(_CL, "two", 9)
        )

    def test_open_side_is_infinite_not_nan(self) -> None:
        lo, hi = wald_limits(1.0, 0.5, _CL, "lower", 9)
        self.assertEqual(hi, float("inf"))
        self.assertTrue(math.isfinite(lo))
        lo, hi = wald_limits(1.0, 0.5, _CL, "upper", 9)
        self.assertEqual(lo, float("-inf"))
        self.assertTrue(math.isfinite(hi))

    def test_one_sided_equals_two_sided_at_doubled_alpha(self) -> None:
        """`one-sided(1-a) == two-sided(1-2a)`. The identity the DiD path is
        built on and the reason one-sided requires `confidence_level > 0.5`."""
        alpha = 1 - _CL
        _, hi_one = wald_limits(2.0, 0.7, _CL, "upper", 12)
        _, hi_two = wald_limits(2.0, 0.7, 1 - 2 * alpha, "two", 12)
        self.assertAlmostEqual(hi_one, hi_two, places=12)

    def test_direction_table(self) -> None:
        """The inversion, pinned. An upper-bounded interval tests `effect < 0`."""
        self.assertEqual(p_value_test_type("two"), "two-sided")
        self.assertEqual(p_value_test_type("upper"), "one-sided less")
        self.assertEqual(p_value_test_type("lower"), "one-sided greater")

    def test_ci_col_default_is_unchanged(self) -> None:
        self.assertEqual(ci_col(0.9, "Lower"), "90% CI (Lower)")
        self.assertEqual(ci_col(0.9, "Lower", "two"), "90% CI (Lower)")

    def test_ci_col_one_sided_keeps_the_matched_substrings(self) -> None:
        """`benchmarks/adapters` and `utils/plots` match `(Lower)` / `(Upper)`
        by substring rather than rebuilding the label, and adapters
        disambiguates on the confidence percentage. Both must survive, and the
        direction word must not collide with the bound token even case-folded,
        which is why it is `above` / `below` and not `upper` / `lower`."""
        for tails in ("lower", "upper"):
            with self.subTest(ci_tails=tails):
                label = ci_col(0.9, "Lower", tails)
                self.assertIn("(Lower)", label)
                self.assertIn("90", label)
                # Case-folded, the bound token is still the ONLY occurrence of
                # either direction word, so a consumer matching case-
                # insensitively cannot pick up the sidedness by mistake.
                folded = label.lower()
                self.assertEqual(folded.count("lower"), 1)
                self.assertEqual(folded.count("upper"), 0)

    def test_ci_col_one_sided_labels_carry_the_direction(self) -> None:
        """The two one-sided variants must be DISTINGUISHABLE from the header
        alone; otherwise the only clue to the direction is which cell is
        infinite, which a persisted frame loses to a formatter."""
        self.assertEqual(
            ci_col(0.9, "Lower", "upper"), "90% one-sided CI bounded above (Lower)"
        )
        self.assertEqual(
            ci_col(0.9, "Upper", "lower"), "90% one-sided CI bounded below (Upper)"
        )
        self.assertNotEqual(
            ci_col(0.9, "Lower", "upper"), ci_col(0.9, "Lower", "lower")
        )


class ConfigTest(unittest.TestCase):
    def test_rejects_an_unknown_value(self) -> None:
        with self.assertRaisesRegex(ValueError, "ci_tails"):
            # Deliberately a value the Literal forbids: this pins the RUNTIME
            # guard, which a dynamic caller can still reach.
            # pyrefly: ignore [bad-argument-type]
            SCModel(ci_tails="both")

    def test_one_sided_requires_more_than_half_confidence(self) -> None:
        with self.assertRaisesRegex(ValueError, "confidence_level > 0.5"):
            SCModel(confidence_level=0.5, ci_tails="lower")
        # Two-sided is unaffected by the guard.
        SCModel(confidence_level=0.5)

    def test_precedence_explicit_over_config_over_default(self) -> None:
        self.assertEqual(SCModel().ci_tails, "two")
        self.assertEqual(
            SCModel(config=ModelConfig(ci_tails="lower")).ci_tails, "lower"
        )
        self.assertEqual(
            SCModel(config=ModelConfig(ci_tails="lower"), ci_tails="upper").ci_tails,
            "upper",
        )


class WaldEngineTest(unittest.TestCase):
    """Placebo `clt` end to end: SC's default routed engine."""

    def test_two_sided_default_is_exactly_unchanged(self) -> None:
        explicit = _fit_sc("two").result()
        default = _fit_sc().result()
        self.assertEqual(default.lower_ci, explicit.lower_ci)
        self.assertEqual(default.upper_ci, explicit.upper_ci)
        self.assertEqual(default.ci_tails, "two")

    def test_point_estimate_and_se_do_not_move(self) -> None:
        """Only the cutoff changes; the fit does not."""
        two, upper = _fit_sc("two").result(), _fit_sc("upper").result()
        self.assertEqual(two.att, upper.att)
        self.assertEqual(two.se, upper.se)

    def test_open_side_and_tighter_finite_bound(self) -> None:
        two, upper = _fit_sc("two").result(), _fit_sc("upper").result()
        self.assertEqual(upper.lower_ci, float("-inf"))
        self.assertLess(upper.upper_ci, two.upper_ci)

        lower = _fit_sc("lower").result()
        self.assertEqual(lower.upper_ci, float("inf"))
        self.assertGreater(lower.lower_ci, two.lower_ci)

    def test_matches_two_sided_at_doubled_alpha(self) -> None:
        alpha = 1 - _CL
        one = _fit_sc("upper").result()
        two = _fit_sc("two", cl=1 - 2 * alpha).result()
        self.assertAlmostEqual(one.upper_ci, two.upper_ci, places=9)

    def test_is_significant_needs_no_special_case(self) -> None:
        """A clearly negative effect: the upper-bounded interval excludes zero
        and reads significant even though its lower bound is `-inf`."""
        result = _fit_sc("upper", effect=-25.0).result()
        self.assertEqual(result.lower_ci, float("-inf"))
        self.assertLess(result.upper_ci, 0.0)
        self.assertTrue(result.is_significant)

    def test_direction_drives_the_p_value(self) -> None:
        """With a strongly NEGATIVE effect, `"upper"` (testing `effect < 0`) is
        the direction with evidence; `"lower"` is not. Catches a flipped
        direction table, which the bounds alone would not."""
        negative = _panel(effect=-25.0)

        def _p(tails: CITails) -> float:
            model = SCModel(
                confidence_level=_CL,
                ci_tails=tails,
                do_backdating=False,
                do_placebo_analysis=False,
                remove_outliers=False,
                print_weights=False,
                verbose=False,
            )
            model.fit(study=_study(negative))
            return cast(float, model.result().p_value)

        self.assertLess(_p("upper"), 0.05)
        self.assertGreater(_p("lower"), 0.95)

    def test_bounds_dict_records_the_sidedness(self) -> None:
        """Honouring and recording are inseparable: `power/` and the CI frame
        both need the engine to say what it actually did."""
        model = _fit_sc("lower")
        bounds = next(iter(model._inference_bounds.values()))
        self.assertEqual(bounds["ci_tails"], "lower")
        self.assertEqual(set(model.inference_comparison["ci_tails"]), {"lower"})

    def test_column_labels_follow_the_sidedness(self) -> None:
        model = _fit_sc("upper")
        self.assertIn(ci_col(_CL, "Upper", "upper"), model.cis_for_main_effects.columns)
        self.assertNotIn(ci_col(_CL, "Upper"), model.cis_for_main_effects.columns)


class OpenBoundTest(unittest.TestCase):
    """`+/-inf` means two different things and the code must keep them apart:
    intentionally open (a one-sided fit) versus not localized (a two-sided
    inversion that could not reject at any `tau0`). The renderer reads the
    values; `InferenceResult.open_sides` reads the recorded `ci_tails`."""

    def _result(self, **overrides: object) -> InferenceResult:
        bounds: dict[str, object] = {
            "value": -2.0,
            "lower_ci": -5.0,
            "upper_ci": 1.0,
            "confidence_level": _CL,
            "method": "clt",
        }
        bounds.update(overrides)
        return InferenceResult.from_bounds(bounds)

    def test_format_opens_only_the_infinite_side(self) -> None:
        self.assertEqual(format_ci_interval(-1.5, 2.5), "[-1.5000, 2.5000]")
        self.assertEqual(format_ci_interval(float("-inf"), 2.5), "(-inf, 2.5000]")
        self.assertEqual(format_ci_interval(-1.5, float("inf")), "[-1.5000, inf)")

    def test_format_leaves_nan_closed(self) -> None:
        """`NaN` is a failure to localize a bound, not an open side; a round
        bracket would claim the interval runs to infinity there."""
        self.assertEqual(format_ci_interval(float("nan"), 2.5), "[nan, 2.5000]")

    def test_format_honours_the_format_spec(self) -> None:
        """The plot annotation renders the relative row as a percentage and the
        absolute row with a thousands separator, off this one helper."""
        self.assertEqual(
            format_ci_interval(-0.125, float("inf"), ".1%"), "[-12.5%, inf)"
        )
        self.assertEqual(
            format_ci_interval(float("-inf"), 1234.5, ",.2f"), "(-inf, 1,234.50]"
        )

    def test_open_sides_follow_ci_tails_not_the_values(self) -> None:
        """The inversion once more: `ci_tails` names the BOUNDED side, so
        `"upper"` is the one whose LOWER side is open."""
        self.assertEqual(
            self._result(ci_tails="upper", lower_ci=float("-inf")).open_sides,
            (True, False),
        )
        self.assertEqual(
            self._result(ci_tails="lower", upper_ci=float("inf")).open_sides,
            (False, True),
        )
        self.assertEqual(self._result(ci_tails="two").open_sides, (False, False))

    def test_an_unlocalized_two_sided_bound_is_not_open(self) -> None:
        """A two-sided inversion that cannot reject also reports `+/-inf`. That
        is the case `open_sides` exists to separate, so it must read `False`."""
        unlocalized = self._result(lower_ci=float("-inf"), upper_ci=float("inf"))
        self.assertEqual(unlocalized.ci_tails, "two")
        self.assertEqual(unlocalized.open_sides, (False, False))


class ComparisonLabelTest(unittest.TestCase):
    """`_build_inference_comparison` looks its bounds up BY COLUMN NAME in each
    engine's frame, and `_ci_cell` answers a missing column with NaN rather than
    an error. So the label it rebuilds has to come from the same place the frame
    was labelled from -- the engine's recorded `ci_tails` -- not from the model's
    setting. An engine that has not been taught `ci_tails` writes two-sided
    headers even on a one-sided model, and keying the lookup off `self` would
    make its bound vanish silently."""

    def test_an_engine_that_records_no_sidedness_still_reports_its_bounds(
        self,
    ) -> None:
        model = SCModel(
            confidence_level=_CL,
            ci_tails="upper",
            do_backdating=False,
            do_placebo_analysis=False,
            remove_outliers=False,
            print_weights=False,
            verbose=False,
        )
        model.fit(study=_study(_panel()))
        # Re-label one engine's frame as though it had never recorded
        # `ci_tails`, as an engine without `ci_tails` support would.
        frame = next(iter(model._inference_bounds.values()))
        two_sided = {
            "value": frame["value"],
            "lower_ci": frame["lower_ci"],
            "upper_ci": frame["upper_ci"],
            "confidence_level": _CL,
            "method": "quantile",
        }
        comparison = model._build_inference_comparison(
            # pyrefly: ignore [bad-argument-type]
            [
                (
                    SimpleNamespace(label="stub", ci_method="quantile"),
                    model._bounds_to_ci_frame(two_sided, 100.0),
                    "quantile",
                    str(two_sided.get("ci_tails", "two")),
                )
            ]
        )
        self.assertFalse(comparison[["ci_lower", "ci_upper"]].isna().any().any())
        self.assertEqual(set(comparison["ci_tails"]), {"two"})


class FalsificationStaysTwoSidedTest(unittest.TestCase):
    """The published acceptance rule for backdating and placebo is "does the
    interval contain 0". A one-sided interval contains 0 on its open side by
    construction, so half the check would silently stop existing."""

    def test_backdating_cis_are_two_sided_and_finite(self) -> None:
        model = SDIDModel(
            confidence_level=_CL,
            ci_tails="upper",
            do_backdating=True,
            do_placebo_analysis=False,
            print_weights=False,
            verbose=False,
        )
        model.fit(study=_study(_panel(n_treated=3, n_donors=8)))
        backdating = model.backdating_results["estimated_effects"]
        self.assertIn(ci_col(_CL, "Lower"), backdating.columns)
        self.assertTrue(np.isfinite(backdating[ci_col(_CL, "Lower")].to_numpy()).all())

    def test_backdating_numbers_match_a_two_sided_fit(self) -> None:
        """Compared against a separately-configured two-sided fit, not just
        checked for finiteness: a label-only override would pass that while
        still carrying one-sided numbers."""

        def _backdating(tails: CITails) -> pd.DataFrame:
            model = SDIDModel(
                confidence_level=_CL,
                ci_tails=tails,
                do_backdating=True,
                do_placebo_analysis=False,
                print_weights=False,
                verbose=False,
            )
            model.fit(study=_study(_panel(n_treated=3, n_donors=8)))
            return model.backdating_results["estimated_effects"]

        pd.testing.assert_frame_equal(_backdating("upper"), _backdating("two"))

    def test_placebo_sensitivity_summary_stays_two_sided(self) -> None:
        """The sensitivity block is two-sided because `_run_placebo_analysis`
        hardcodes the two-sided cutoff and calls `ci_col` without a `tails`
        argument: NOT because anything routes it through `_with_ci_tails`.
        That makes it the one falsification output a future edit could flip by
        applying the same conversion the headline paths got, so it is pinned
        here on both the labels and the numbers."""

        def _summary(tails: CITails) -> pd.DataFrame:
            model = SCModel(
                confidence_level=_CL,
                ci_tails=tails,
                do_backdating=False,
                do_placebo_analysis=True,
                remove_outliers=False,
                print_weights=False,
                verbose=False,
            )
            model.fit(study=_study(_panel()))
            return model.result().placebo_summary

        one_sided = _summary("upper")
        self.assertFalse(one_sided.empty)
        # Two-sided LABELS: the one-sided variant must not appear at all.
        self.assertIn(ci_col(_CL, "Lower"), one_sided.columns)
        self.assertNotIn(ci_col(_CL, "Lower", "upper"), one_sided.columns)
        self.assertTrue(np.isfinite(one_sided[ci_col(_CL, "Lower")].to_numpy()).all())
        # Two-sided NUMBERS, against a separately-configured two-sided fit.
        pd.testing.assert_frame_equal(one_sided, _summary("two"))


class _QuantileStub:
    """The attributes either `_quantile_bounds` reads: nothing else, so the two
    engines can be compared on one hand-built reference vector with no fit in
    the way."""

    def __init__(self, ci_tails: CITails, n_donors: int) -> None:
        self.confidence_level: float = _CL
        self.ci_tails: CITails = ci_tails
        self.n_donors: int = n_donors


class QuantileEngineTest(unittest.TestCase):
    """Both engines invert the SAME rank functional; what separates
    them is POOL COMPOSITION, and that is what must not be collapsed.

    Placebo's vector is the donor placebo effects, which exclude the treated
    unit. Permutation's `pooled` INCLUDES it, so the engine must drop that one
    element from the ranking vector and let the `+ 1` come from the formula --
    while leaving the treated unit a candidate donor inside the refits. Given
    the same donor set, the two must therefore agree exactly; given
    permutation's pooled vector, they must not."""

    # Deliberately asymmetric, so an accidental symmetry cannot mask a
    # mis-selected order statistic.
    SKEWED: tuple[float, ...] = (-0.2, -0.1, 0.0, 0.1, 0.3, 0.9, 2.5)
    ATT = 1.0

    def test_same_donor_set_gives_identical_bounds(self) -> None:
        """The rank functional is shared, so feeding permutation a pool whose
        treated element is `att` must reproduce placebo's donor-only answer."""
        donors = np.asarray(self.SKEWED)
        att = self.ATT
        for tails in ("two", "lower", "upper"):
            with self.subTest(ci_tails=tails):
                stub = cast(Any, _QuantileStub(cast(CITails, tails), len(donors)))
                placebo = PlaceboInference()._quantile_bounds(
                    stub, pd.Series(donors), att
                )
                permutation = PermutationInference()._quantile_bounds(
                    stub, pd.Series(np.append(donors, att)), att
                )
                self.assertEqual(placebo["lower_ci"], permutation["lower_ci"])
                self.assertEqual(placebo["upper_ci"], permutation["upper_ci"])
                # ...while the pool it REPORTS still counts the treated unit, so
                # the drop is from the ranking vector only, not from the refits.
                self.assertEqual(permutation["n_pooled"], len(donors) + 1)

    def test_placebo_quantile_one_sided(self) -> None:
        model = SCModel(
            confidence_level=_CL,
            ci_tails="upper",
            inference=[Placebo(ci_method="quantile")],
            do_backdating=False,
            do_placebo_analysis=False,
            remove_outliers=False,
            print_weights=False,
            verbose=False,
        )
        # 6 donors puts the smallest attainable rank p-value at 1/7 = 0.143,
        # above alpha = 0.10, so the exact inversion CANNOT reject at any tau0
        # and BOTH bounds are infinite. That is the contract, not a defect: a
        # finite bound here would contradict a rank p-value that can never clear
        # alpha. A pool large enough to reject is exercised below.
        model.fit(study=_study(_panel()))
        bounds = next(iter(model._inference_bounds.values()))
        self.assertEqual(bounds["method"], "quantile")
        self.assertEqual(bounds["lower_ci"], float("-inf"))
        self.assertEqual(bounds["upper_ci"], float("inf"))
        self.assertEqual(bounds["ci_tails"], "upper")
        self.assertIn("cannot reject", str(bounds["notes"]))

    def test_placebo_quantile_one_sided_is_finite_with_enough_donors(self) -> None:
        """The same fit with a pool big enough that 1/(n+1) < alpha."""
        model = SCModel(
            confidence_level=_CL,
            ci_tails="upper",
            inference=[Placebo(ci_method="quantile")],
            do_backdating=False,
            do_placebo_analysis=False,
            remove_outliers=False,
            print_weights=False,
            verbose=False,
        )
        model.fit(study=_study(_panel(n_donors=20)))
        bounds = next(iter(model._inference_bounds.values()))
        self.assertEqual(bounds["lower_ci"], float("-inf"))
        self.assertTrue(math.isfinite(bounds["upper_ci"]))


class UnsupportedConstructionTest(unittest.TestCase):
    """Four paths, three of which coerce and one of which raises."""

    def _fit(self, **kwargs: object) -> SCModel:
        model = SCModel(
            confidence_level=_CL,
            do_backdating=False,
            do_placebo_analysis=False,
            remove_outliers=False,
            print_weights=False,
            verbose=False,
            # pyrefly: ignore [bad-argument-type]
            **kwargs,
        )
        model.fit(study=_study(_panel()))
        return model

    def test_inversion_is_dropped_from_the_effective_capability(self) -> None:
        two = SCModel(ci_tails="two")
        one = SCModel(ci_tails="upper")
        self.assertIn("inversion", two.effective_supported_ci_methods)
        self.assertNotIn("inversion", one.effective_supported_ci_methods)
        # The CLASS-level tuple is the max capability and must not move: the
        # suite reads it off the class, where a property would return the
        # descriptor rather than a tuple.
        self.assertEqual(SCModel.supported_ci_methods, ("clt", "quantile", "inversion"))

    def test_explicit_inversion_coerces_to_clt(self) -> None:
        with self.assertWarns(SCMToolsWarning):
            model = self._fit(
                ci_tails="upper", inference=[Placebo(ci_method="inversion")]
            )
        self.assertEqual(set(model.inference_comparison["ci_method"]), {"clt"})

    def test_conformal_is_dropped_at_selection(self) -> None:
        """The notice must name the SIDEDNESS. Every other drop from
        `_spec_valid_for_shape` is a shape rejection, so the default wording
        blames `n_treated` and would send the reader after the wrong thing."""
        with self.assertWarnsRegex(SCMToolsWarning, r"one-sided intervals \(ci_tails="):
            model = self._fit(ci_tails="upper", inference=[Conformal()])
        self.assertNotIn("conformal", set(model.inference_comparison["method"]))

    def test_shape_drops_still_report_the_shape(self) -> None:
        """The sidedness wording must not swallow the shape reason: a bootstrap
        on a single-treated SC fit is still dropped for `n_treated`."""
        with self.assertWarnsRegex(SCMToolsWarning, r"n_treated=1"):
            self._fit(ci_tails="upper", inference=[Bootstrap(), Placebo()])

    def test_direct_conformal_engine_call_raises(self) -> None:
        model = self._fit(ci_tails="upper")
        with self.assertRaisesRegex(ValueError, "does not support one-sided"):
            ConformalInference().compute_bounds(model)


class SignedRankPValueTest(unittest.TestCase):
    """Placebo and permutation keep DIFFERENT denominators: `n + 1` versus
    `len`, because permutation's pooled vector already contains the treated
    effect. Ties count in both."""

    def test_placebo_rank_p_is_directional(self) -> None:
        def _p(tails: CITails) -> float:
            model = SCModel(
                confidence_level=_CL,
                ci_tails=tails,
                inference=[Placebo(ci_method="quantile")],
                do_backdating=False,
                do_placebo_analysis=False,
                remove_outliers=False,
                print_weights=False,
                verbose=False,
            )
            model.fit(study=_study(_panel(effect=-25.0)))
            return float(next(iter(model._inference_bounds.values()))["p_value"])

        # A strongly negative effect is evidence for `H1: effect < 0` only.
        self.assertLess(_p("upper"), _p("lower"))

    def test_directional_p_values_are_complementary_in_rank(self) -> None:
        """No donor can be both strictly above and strictly below the treated
        effect, so the two directional counts partition the pool up to ties."""
        donors = np.array([-2.0, -1.0, 0.0, 1.0, 2.0])
        att = 0.0
        n = donors.shape[0]
        p_lower = (1 + int(np.sum(donors >= att))) / (n + 1)
        p_upper = (1 + int(np.sum(donors <= att))) / (n + 1)
        # One tie at att, counted by both.
        self.assertAlmostEqual(p_lower + p_upper, (n + 3) / (n + 1), places=12)


class NonScmModelTest(unittest.TestCase):
    """DiD and Mean2 build their own intervals, outside the inference engines."""

    def _did(self, ci_tails: CITails, *, backdating: bool = False) -> DIDModel:
        model = DIDModel(
            confidence_level=_CL,
            ci_tails=ci_tails,
            do_backdating=backdating,
            verbose=False,
        )
        model.fit(study=_study(_panel(n_treated=3, n_donors=6, effect=-20.0)))
        return model

    def test_did_one_sided_bound_and_open_side(self) -> None:
        eff = self._did("upper").result().effects
        self.assertEqual(
            eff.loc["Average Effect", ci_col(_CL, "Lower", "upper")], float("-inf")
        )
        self.assertTrue(
            math.isfinite(eff.loc["Average Effect", ci_col(_CL, "Upper", "upper")])
        )

    def test_did_uses_the_one_sided_cutoff_not_the_two_sided_one(self) -> None:
        """DiD gets its bound from `conf_int(level=1-2a)`, i.e. from the very
        identity `test_one_sided_equals_two_sided_at_doubled_alpha` checks, so it
        is pinned against an INDEPENDENT recompute instead.

        `df_resid` is not exposed, so the pin is a bracket that only the
        one-sided cutoff can satisfy: for every finite `df`,
        `t_{1-a,df} >= z_{1-a}` and `t_{1-a/2,df} > z_{1-a/2}`, so a bound built
        from the two-sided cutoff lands at or above `z_{1-a/2}` and fails the
        upper end."""
        model = self._did("upper")
        eff = model.result().effects.loc["Average Effect"]
        point = float(eff["Estimate"])
        se = float(eff["SE"])
        bound = float(eff[ci_col(_CL, "Upper", "upper")])
        implied = (bound - point) / se
        # `>=` not `>`: linearmodels drops to the normal when `_debiased` is
        # False, which lands exactly on the lower end.
        self.assertGreaterEqual(implied, ci_critical_value(_CL, "lower", None))
        self.assertLess(implied, ci_critical_value(_CL, "two", None))

    def test_did_p_value_follows_the_direction(self) -> None:
        upper = float(
            self._did("upper").result().effects.loc["Average Effect", "p-value"]
        )
        lower = float(
            self._did("lower").result().effects.loc["Average Effect", "p-value"]
        )
        # The panel carries a negative effect, so `"upper"` is the direction
        # with evidence and the two must sum to ~1.
        self.assertLess(upper, lower)
        self.assertAlmostEqual(upper + lower, 1.0, places=9)

    def test_did_backdating_stays_two_sided(self) -> None:
        model = self._did("upper", backdating=True)
        backdating = model.backdating_results["estimated_effects"]
        self.assertIn(ci_col(_CL, "Lower"), backdating.columns)
        self.assertTrue(
            np.isfinite(backdating[ci_col(_CL, "Lower")].to_numpy(dtype=float)).all()
        )

    def test_facade_exposes_non_scm_cis(self) -> None:
        """DID / Mean 2.0 / Staggered keep their CIs in the estimated-effects
        frame, and the `FitResult` CI accessors fall back to it, so a one-sided
        DID fit reads as "open on one side" rather than "no CI". `method` stays
        empty: they ran no inference ENGINE."""
        result = self._did("upper").result()
        self.assertEqual(result.lower_ci, float("-inf"))
        self.assertTrue(math.isfinite(result.upper_ci))
        self.assertLess(result.upper_ci, 0.0)
        self.assertTrue(result.is_significant)
        self.assertIsNotNone(result.se)
        self.assertEqual(result.method, "")

    def test_facade_two_sided_did_is_a_finite_interval(self) -> None:
        two = self._did("two").result()
        self.assertTrue(math.isfinite(two.lower_ci))
        self.assertTrue(math.isfinite(two.upper_ci))
        self.assertLess(two.lower_ci, two.upper_ci)

    def test_mean2_one_sided_covers_both_effect_rows(self) -> None:
        model = Mean2Model(
            confidence_level=_CL, ci_tails="lower", do_backdating=False, verbose=False
        )
        model.fit(study=_study(_panel(n_treated=3, n_donors=6, effect=20.0)))
        eff = model.result().effects
        for row in ("Average Effect", "Relative Effect"):
            with self.subTest(row=row):
                self.assertEqual(
                    eff.loc[row, ci_col(_CL, "Upper", "lower")], float("inf")
                )
                self.assertTrue(
                    math.isfinite(eff.loc[row, ci_col(_CL, "Lower", "lower")])
                )


def _staggered_study() -> StaggeredStudyConfig:
    """Staggered adoption: two treated units with different treatment dates and
    three never-treated controls (`NaT`)."""
    rng = np.random.RandomState(0)
    rows = []
    for unit, treat_period in (("T1", 5), ("T2", 8)):
        unit_fe = rng.normal(0, 1)
        for t in range(14):
            rows.append(
                {
                    "unit": unit,
                    "ds": pd.Timestamp("2024-01-01") + pd.Timedelta(days=t),
                    "treat_ds": pd.Timestamp("2024-01-01")
                    + pd.Timedelta(days=treat_period),
                    "y": unit_fe
                    + 0.5 * t
                    + rng.normal(0, 0.1)
                    + (2.0 if t >= treat_period else 0.0),
                }
            )
    for unit in ("C1", "C2", "C3"):
        unit_fe = rng.normal(0, 1)
        for t in range(14):
            rows.append(
                {
                    "unit": unit,
                    "ds": pd.Timestamp("2024-01-01") + pd.Timedelta(days=t),
                    "treat_ds": pd.NaT,
                    "y": unit_fe + 0.5 * t + rng.normal(0, 0.1),
                }
            )
    return StaggeredStudyConfig(
        panel=pd.DataFrame(rows),
        outcome_var="y",
        unit_id_var="unit",
        date_var="ds",
        treatment_ds_var="treat_ds",
    )


class StaggeredTest(unittest.TestCase):
    """Staggered resolves TWO cutoffs from one `confidence_level`. The pre/post
    headline follows `ci_tails`; the event-study bands keep the two-sided one,
    because their acceptance rule is "the pre-period CIs contain 0" and a
    one-sided band cannot express it.

    The bands are pinned against a separately-configured two-sided fit rather
    than on labels: the bootstrap is seeded, so the SEs are identical across fits
    and the bands have to match exactly."""

    def _fit(self, ci_tails: CITails) -> StaggeredDIDModel:
        model = StaggeredDIDModel(
            confidence_level=_CL,
            ci_tails=ci_tails,
            do_event_study=True,
            bootstrap_iterations=5,
            verbose=False,
        )
        model.fit(study=_staggered_study())
        return model

    def test_headline_is_one_sided_at_the_normal_cutoff(self) -> None:
        """Staggered uses the NORMAL cutoff, not Student-t, so the bound is
        pinned against an independent `norm.ppf` rather than a helper call."""
        import scipy.stats as stats

        eff = self._fit("upper").main_results[KEY_ESTIMATED_EFFECTS]
        row = eff.loc[AVERAGE_EFFECT]
        self.assertEqual(row[ci_col(_CL, "Lower", "upper")], float("-inf"))
        self.assertAlmostEqual(
            float(row[ci_col(_CL, "Upper", "upper")]),
            float(row[COL_ESTIMATE]) + float(stats.norm.ppf(_CL)) * float(row[COL_SE]),
            places=9,
        )

    def test_one_sided_p_value_keeps_far_tail_precision(self) -> None:
        """Each tail comes from the routine that computes it directly: `sf` for
        `"lower"`, `cdf` for `"upper"`, never `1 - the other`. A strongly
        significant `"upper"` result sits far out in the LEFT tail, where
        `sf(-8)` rounds to exactly 1.0 and `1 - sf` would report the p-value as
        0.0 instead of 6.2e-16. The end-to-end assertion above cannot catch this:
        `assertAlmostEqual` passes trivially when both values are ~0."""
        import scipy.stats as stats

        self.assertEqual(_pre_post_p_value(-8.0, "upper"), float(stats.norm.cdf(-8.0)))
        self.assertGreater(_pre_post_p_value(-8.0, "upper"), 0.0)
        self.assertEqual(_pre_post_p_value(8.0, "lower"), float(stats.norm.sf(8.0)))
        self.assertGreater(_pre_post_p_value(8.0, "lower"), 0.0)

    def test_no_bootstrap_is_rejected_at_construction(self) -> None:
        """`do_bootstrap=False` is refused up front: the analytical SEs are
        discarded unconditionally, so there is no partial result behind the
        flag."""
        with self.assertRaisesRegex(ValueError, "do_bootstrap=True"):
            StaggeredDIDModel(do_bootstrap=False, verbose=False)

    def test_one_sided_p_value_agrees_with_its_own_interval(self) -> None:
        """The headline CI uses a NORMAL cutoff, so the one-sided p-value uses
        the normal too and the two agree exactly: the interval excludes zero
        precisely when `p < alpha`. Two-sided keeps Student-t for bit-identity,
        so it is deliberately not asserted here."""
        import scipy.stats as stats

        for tails in ("lower", "upper"):
            with self.subTest(ci_tails=tails):
                eff = self._fit(cast(CITails, tails)).main_results[
                    KEY_ESTIMATED_EFFECTS
                ]
                row = eff.loc[AVERAGE_EFFECT]
                z = float(row[COL_ESTIMATE]) / float(row[COL_SE])
                expected = (
                    float(stats.norm.sf(z))
                    if tails == "lower"
                    else float(stats.norm.cdf(z))
                )
                self.assertAlmostEqual(float(row["p-value"]), expected, places=12)
                lo = float(row[ci_col(_CL, "Lower", cast(CITails, tails))])
                hi = float(row[ci_col(_CL, "Upper", cast(CITails, tails))])
                excludes_zero = (lo > 0 and hi > 0) or (lo < 0 and hi < 0)
                self.assertEqual(excludes_zero, float(row["p-value"]) < 1 - _CL)

    def test_event_study_bands_stay_two_sided(self) -> None:
        one = self._fit("upper").event_study_results[KEY_ESTIMATED_EFFECTS]
        two = self._fit("two").event_study_results[KEY_ESTIMATED_EFFECTS]
        pd.testing.assert_frame_equal(one, two)
        for col in (COL_LOWER, COL_UPPER):
            with self.subTest(column=col):
                self.assertTrue(np.isfinite(one[col].to_numpy(dtype=float)).all())


class MultiTreatedMdeIntegrationTest(unittest.TestCase):
    """The path `power/` actually consumes: a multi-treated SDID fit routed to
    the cluster bootstrap, read back through `analyze_power`.

    Also guards a coupling that is invisible in either file alone.
    `_bounds_to_ci_frame` labels its columns from the BOUNDS DICT, while the
    `FitResult` accessors (`lower_ci` / `upper_ci` / `relative_*`) rebuild the
    label from the MODEL's `self.ci_tails`. Those are two different sources for
    one string, and `_ci_cell` answers a missing column with NaN rather than
    raising, so a disagreement would silently empty the headline interval
    rather than fail. Both the comparison frame and the facade accessors are
    therefore asserted non-null on every sidedness.

    (`_build_inference_comparison` is NOT part of that coupling: it takes the
    recorded sidedness through from the same bounds dict, so it cannot
    disagree.)"""

    def _model(self, ci_tails: CITails) -> SDIDModel:
        return SDIDModel(
            confidence_level=_CL,
            ci_tails=ci_tails,
            do_backdating=False,
            do_placebo_analysis=False,
            print_weights=False,
            verbose=False,
        )

    def _fit(self, ci_tails: CITails) -> SDIDModel:
        model = self._model(ci_tails)
        model.fit(study=_study(_panel(n_treated=4, n_donors=10, effect=-15.0)))
        return model

    def test_comparison_bounds_are_never_silently_nan(self) -> None:
        for tails in ("two", "lower", "upper"):
            with self.subTest(ci_tails=tails):
                model = self._fit(cast(CITails, tails))
                comp = model.inference_comparison
                self.assertFalse(comp[["ci_lower", "ci_upper"]].isna().any().any())
                self.assertEqual(set(comp["ci_tails"]), {tails})
                # The real coupling: the facade rebuilds the column label from
                # the MODEL while the frame was labelled from the bounds dict.
                # A disagreement reads as NaN, not as an error.
                result = model.result()
                self.assertFalse(math.isnan(result.lower_ci))
                self.assertFalse(math.isnan(result.upper_ci))
                self.assertFalse(math.isnan(result.relative_lower_ci))
                self.assertFalse(math.isnan(result.relative_upper_ci))

    def _mde(self, ci_tails: CITails) -> MdeResult:
        return analyze_power(
            _study(_panel(n_treated=4, n_donors=10, effect=-15.0)),
            model_factory=lambda: self._model(ci_tails),
        ).mde(power=0.80)

    def test_mde_is_a_non_negative_magnitude_carrying_its_direction(self) -> None:
        for tails in ("two", "lower", "upper"):
            with self.subTest(ci_tails=tails):
                mde = self._mde(cast(CITails, tails))
                self.assertEqual(mde.status, "fitted", mde.error)
                self.assertGreaterEqual(cast(float, mde.average_mde), 0.0)
                self.assertEqual(mde.ci_tails, tails)
                self.assertIn(f"ci_tails={tails}", mde.summary())

    def test_one_sided_mde_is_tighter_than_two_sided(self) -> None:
        two = cast(float, self._mde("two").average_mde)
        one = cast(float, self._mde("upper").average_mde)
        self.assertLess(one, two)


if __name__ == "__main__":
    unittest.main()
