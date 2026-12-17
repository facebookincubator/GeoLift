# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for `power.analysis`: the prospective MDE / power front door.

Fixtures use integer unit ids and a generic `outcome` column: nothing in
`power/` may assume markets, conversions, or a geo panel.
"""

from __future__ import annotations

import math
from collections.abc import Callable, Sequence
from dataclasses import replace
from typing import Any, cast, Literal
from unittest import TestCase
from unittest.mock import patch, PropertyMock

import numpy as np
import pandas as pd

from ..configs import StudyConfig
from ..inference.config import Conformal, Placebo
from ..inference.result import InferenceResult
from ..methods.did_model import DIDModel
from ..methods.fit_result import FitResult
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..power import analyze_power, MdeResult, PowerAnalysis, PowerPoint, PowerResult
from ..power.analysis import provenance_extras

_N_PRE = 15
_N_POST = 5

# Every fit-derived field a successful readout must carry. Listed once so a key
# dropped from `PowerAnalysis._shared_fields` cannot slip past by being absent
# from the assertion too.
_PROVENANCE_FIELDS: tuple[str, ...] = (
    "att",
    "relative_att",
    "average_se",
    "relative_se",
    "degrees_of_freedom",
    "inference_method",
    "ci_method",
    "ci_tails",
    "estimator",
    "alpha",
)


def _panel(
    *,
    n_treated: int = 1,
    n_donors: int = 6,
    level: float = 100.0,
    seed: int = 0,
) -> pd.DataFrame:
    """Balanced panel with integer unit ids: unit FE + linear trend + noise, no
    treatment effect (the null a historical candidate window assumes).

    `level` shifts every outcome, so a negative `level` drives the fitted
    counterfactual level below zero and blanks the relative scale."""
    rng = np.random.RandomState(seed)
    rows = []
    for unit in range(n_treated + n_donors):
        unit_fe = rng.normal(0, 1)
        for period in range(_N_PRE + _N_POST):
            rows.append(
                {
                    "unit_id": unit,
                    "ds": pd.Timestamp("2024-01-01") + pd.Timedelta(days=period),
                    "outcome": level + unit_fe + 0.5 * period + rng.normal(0, 0.5),
                    "is_treated": int(unit < n_treated),
                }
            )
    return pd.DataFrame(rows)


def _study(panel: pd.DataFrame, aggregation_method: str | None = None) -> StudyConfig:
    """The candidate study: a HISTORICAL cut leaving `_N_POST` periods at the
    end of the panel, which is the planned test length."""
    return StudyConfig(
        panel=panel,
        outcome_var="outcome",
        unit_id_var="unit_id",
        date_var="ds",
        treatment_var="is_treated",
        treatment_ds=cast(
            pd.Timestamp,
            pd.Timestamp("2024-01-01") + pd.Timedelta(days=_N_PRE),
        ),
        aggregation_method=aggregation_method,
    )


def _sc_factory() -> SCModel:
    # The engine is forced rather than routed, so these tests survive a change
    # to `default_inference_specs`.
    return SCModel(
        inference=[Placebo(ci_method="clt")],
        confidence_level=0.90,
        do_backdating=False,
        do_placebo_analysis=False,
        verbose=False,
    )


def _sdid_factory() -> SDIDModel:
    return SDIDModel(
        inference=[Placebo(ci_method="clt")],
        confidence_level=0.90,
        do_backdating=False,
        do_placebo_analysis=False,
        verbose=False,
    )


def _upper_tailed_factory() -> SCModel:
    """A one-sided candidate. The MDE is a non-negative magnitude whose direction
    lives in `ci_tails`, so an `"upper"` candidate round-trips through `-mde`."""
    return SCModel(
        inference=[Placebo(ci_method="clt")],
        confidence_level=0.90,
        ci_tails="upper",
        do_backdating=False,
        do_placebo_analysis=False,
        verbose=False,
    )


def _negative_level_factory() -> SCModel:
    """For the `level=-100` panel."""
    return SCModel(
        inference=[Placebo(ci_method="clt")],
        confidence_level=0.90,
        do_backdating=False,
        do_placebo_analysis=False,
        verbose=False,
    )


def _mde(
    study: StudyConfig,
    *,
    model_factory: Callable[[], SCModel | SDIDModel],
    power: float = 0.80,
) -> MdeResult:
    """Fit and read one MDE. A shorthand for the many tests that need a readout
    rather than the handle; `AnalyzePowerTest` exercises the handle itself."""
    return analyze_power(study, model_factory=model_factory).mde(power=power)


def _curve(
    study: StudyConfig,
    *,
    model_factory: Callable[[], SCModel | SDIDModel],
    effect_sizes: Sequence[float],
    effect_scale: Literal["relative", "average"] = "relative",
) -> PowerResult:
    """Fit and read one power curve; see `_mde`."""
    return analyze_power(study, model_factory=model_factory).power(
        effect_sizes=effect_sizes, effect_scale=effect_scale
    )


class MdeReadoutTest(TestCase):
    def test_reports_both_scales_for_a_valid_candidate(self) -> None:
        result = _mde(_study(_panel()), model_factory=_sc_factory)
        self.assertEqual(result.status, "fitted")
        self.assertIsNone(result.error)
        self.assertEqual(result.power, 0.80)
        self.assertAlmostEqual(cast(float, result.alpha), 0.10)
        self.assertEqual(result.estimator, "SCModel")
        relative_mde, average_mde = result.relative_mde, result.average_mde
        if relative_mde is None or average_mde is None:
            self.fail(f"expected both scales, got {result.summary()}")
        self.assertTrue(math.isfinite(relative_mde) and relative_mde > 0)
        self.assertTrue(math.isfinite(average_mde) and average_mde > 0)
        # Both scales carry the same multiplier: the conversion is exact.
        self.assertAlmostEqual(
            average_mde / cast(float, result.average_se),
            relative_mde / cast(float, result.relative_se),
            places=12,
        )

    def test_records_the_realized_engine_and_its_extras(self) -> None:
        result = _mde(_study(_panel()), model_factory=_sc_factory)
        self.assertEqual(result.inference_method, "placebo")
        self.assertEqual(result.ci_method, "clt")
        self.assertIsNotNone(result.degrees_of_freedom)
        # Whatever the realized engine emitted, less the typed keys.
        self.assertIn("n_donors", result.inference_extras)
        self.assertNotIn("se", result.inference_extras)
        self.assertNotIn("df", result.inference_extras)

    def test_a_higher_target_costs_a_larger_mde(self) -> None:
        study, panel = _study(_panel()), None
        del panel
        strict = _mde(study, model_factory=_sc_factory, power=0.95)
        lenient = _mde(study, model_factory=_sc_factory, power=0.80)
        self.assertGreater(
            cast(float, strict.average_mde), cast(float, lenient.average_mde)
        )

    def test_sc_and_sdid_families_both_carry_degrees_of_freedom(self) -> None:
        study = _study(_panel())
        for factory in (_sc_factory, _sdid_factory):
            with self.subTest(estimator=factory().__class__.__name__):
                result = _mde(study, model_factory=factory)
                self.assertEqual(result.status, "fitted")
                self.assertIsNotNone(result.degrees_of_freedom)
                self.assertIsNotNone(result.average_mde)

    def test_aggregation_is_the_studys_not_ours(self) -> None:
        # `compute_mde` fits the study exactly as constructed and performs no
        # aggregation of its own, so a hand-collapsed panel and the same panel
        # through `aggregation_method="mean"` agree.
        panel = _panel(n_treated=3)
        by_config = _mde(
            _study(panel, aggregation_method="mean"), model_factory=_sc_factory
        )
        treated = panel[panel["is_treated"] == 1]
        collapsed = (
            treated.groupby("ds", as_index=False)["outcome"]
            .mean()
            .assign(unit_id=-1, is_treated=1)
        )
        by_hand = _mde(
            _study(
                cast(
                    pd.DataFrame,
                    pd.concat(
                        [panel[panel["is_treated"] == 0], collapsed], ignore_index=True
                    ),
                )
            ),
            model_factory=_sc_factory,
        )
        self.assertEqual(by_hand.status, "fitted")
        self.assertAlmostEqual(
            cast(float, by_config.average_mde),
            cast(float, by_hand.average_mde),
            places=9,
        )

    def test_relative_scale_unavailable_leaves_the_absolute_one_ok(self) -> None:
        # A non-positive fitted counterfactual level makes a percent change
        # undefined. The fit and the inference both succeeded, so the status
        # stays "fitted" and only that readout is missing.
        result = _mde(
            _study(_panel(level=-100.0)), model_factory=_negative_level_factory
        )
        self.assertEqual(result.status, "fitted", result.error)
        self.assertIsNone(result.relative_mde)
        self.assertIsNotNone(result.relative_unavailable_reason)
        self.assertTrue(math.isfinite(cast(float, result.average_mde)))
        self.assertIn("n/a rel", result.summary())


class PowerAnalysisStatusTest(TestCase):
    def test_conformal_yields_no_standard_error_with_a_real_interval(self) -> None:
        # Conformal ran and the interval is real; there is simply no SE to
        # invert. `inference_unavailable` would misname that.
        def factory() -> SCModel:
            return SCModel(
                inference=[Conformal()],
                confidence_level=0.90,
                do_backdating=False,
                do_placebo_analysis=False,
                verbose=False,
            )

        result = _mde(_study(_panel()), model_factory=factory)
        self.assertEqual(result.status, "no_standard_error")
        self.assertIn("no standard error", cast(str, result.error))
        self.assertIsNone(result.average_mde)

    def test_no_inference_yields_inference_unavailable(self) -> None:
        def factory() -> SCModel:
            return SCModel(
                inference=[],
                confidence_level=0.90,
                do_backdating=False,
                do_placebo_analysis=False,
                verbose=False,
            )

        result = _mde(_study(_panel()), model_factory=factory)
        self.assertEqual(result.status, "inference_unavailable")
        self.assertIn("no inference engine", cast(str, result.error))

    def test_a_df_that_is_not_a_replicate_count_is_no_standard_error(self) -> None:
        # Reported rather than raised: this is the one Wald input that can go
        # bad per fit, so a caller looping over candidate studies drops that one
        # instead of losing the loop. A bare int() would truncate 9.5 to 9.
        bad = InferenceResult(
            value=1.0,
            lower_ci=0.0,
            upper_ci=2.0,
            confidence_level=0.90,
            ci_method="clt",
            name="placebo",
            extras={"se": 0.5, "df": 9.5},
        )
        with patch.object(
            FitResult, "inference_result", new_callable=PropertyMock, return_value=bad
        ):
            result = _mde(_study(_panel()), model_factory=_sc_factory)
        self.assertEqual(result.status, "no_standard_error")
        self.assertIn("whole unit count", cast(str, result.error))

    def test_a_failing_fit_is_reported_not_raised(self) -> None:
        study = _study(_panel())
        with patch.object(SCModel, "fit", side_effect=RuntimeError("solver blew up")):
            result = _mde(study, model_factory=_sc_factory)
        self.assertEqual(result.status, "fit_failed")
        self.assertIn("RuntimeError: solver blew up", cast(str, result.error))
        self.assertIsNone(result.average_mde)
        self.assertIn("MDE unavailable (fit failed): RuntimeError", result.summary())


class CallerErrorTest(TestCase):
    def test_power_outside_the_unit_interval_raises(self) -> None:
        for power in (0.0, 1.0, float("nan")):
            with self.subTest(power=power):
                with self.assertRaisesRegex(ValueError, "power must be finite"):
                    _mde(_study(_panel()), model_factory=_sc_factory, power=power)

    def test_bad_effect_sizes_raise(self) -> None:
        for effect_sizes in ([], [0.05, -0.05], [0.05, float("inf")]):
            with self.subTest(effect_sizes=effect_sizes):
                with self.assertRaises(ValueError):
                    _curve(
                        _study(_panel()),
                        model_factory=_sc_factory,
                        effect_sizes=effect_sizes,
                    )

    def test_unknown_effect_scale_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "effect_scale must be one of"):
            _curve(
                _study(_panel()),
                model_factory=_sc_factory,
                effect_sizes=[0.05],
                # pyrefly: ignore [bad-argument-type]
                effect_scale="pct",
            )

    def test_native_multi_treated_with_an_sc_factory_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "natively multi-treated"):
            _mde(_study(_panel(n_treated=3)), model_factory=_sc_factory)

    def test_an_out_of_scope_estimator_raises(self) -> None:
        with self.assertRaisesRegex(TypeError, "SC-family or SDID-family"):
            _mde(
                _study(_panel()),
                # pyrefly: ignore [bad-argument-type]
                model_factory=lambda: DIDModel(verbose=False),
            )

    def test_an_out_of_range_confidence_level_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "confidence_level"):
            _mde(
                _study(_panel()),
                model_factory=lambda: SCModel(
                    confidence_level=1.0,
                    do_backdating=False,
                    do_placebo_analysis=False,
                    verbose=False,
                ),
            )

    def test_an_engine_recorded_level_outside_the_unit_interval_raises(self) -> None:
        # `_validate_candidate` clears the factory's model before the fit, so a bad
        # level in the bounds dict is a library invariant violation rather than
        # a property of the candidate: it raises rather than becoming a `status`.
        bad = InferenceResult(
            value=1.0,
            lower_ci=0.0,
            upper_ci=2.0,
            confidence_level=1.0,
            ci_method="clt",
            name="placebo",
            extras={"se": 0.5, "df": 12},
        )
        with patch.object(
            FitResult, "inference_result", new_callable=PropertyMock, return_value=bad
        ):
            with self.assertRaisesRegex(ValueError, "recorded confidence_level"):
                _mde(_study(_panel()), model_factory=_sc_factory)

    def test_a_staggered_study_raises(self) -> None:
        with self.assertRaisesRegex(TypeError, "must be a StudyConfig"):
            _mde(
                # pyrefly: ignore [bad-argument-type]
                object(),
                model_factory=_sc_factory,
            )


class PowerReadoutTest(TestCase):
    def test_curve_is_monotone_and_keeps_input_order(self) -> None:
        sizes = [0.02, 0.10, 0.05, 0.10]
        curve = _curve(_study(_panel()), model_factory=_sc_factory, effect_sizes=sizes)
        self.assertEqual(curve.status, "fitted")
        self.assertEqual(curve.effect_scale, "relative")
        self.assertEqual([point.effect for point in curve.power_at], sizes)
        # A tuple of records, so the duplicate survives and reads the same.
        self.assertEqual(curve.power_at[1].power, curve.power_at[3].power)
        self.assertLess(curve.power_at[0].power, curve.power_at[1].power)

    def test_inverts_compute_mde_on_the_same_candidate(self) -> None:
        # The structural claim: MDE is the inversion of this very curve. Taken
        # off ONE analysis, so this is the same fit on both sides rather than
        # two fits that merely ought to agree.
        analysis = analyze_power(_study(_panel()), model_factory=_sc_factory)
        result = analysis.mde(power=0.80)
        for scale, mde in (
            ("relative", result.relative_mde),
            ("average", result.average_mde),
        ):
            with self.subTest(scale=scale):
                curve = analysis.power(
                    effect_sizes=[cast(float, mde)],
                    effect_scale=scale,
                )
                self.assertAlmostEqual(curve.power_at[0].power, 0.80, places=9)

    def test_zero_effect_reads_back_the_tests_own_null_rejection_rate(self) -> None:
        curve = _curve(_study(_panel()), model_factory=_sc_factory, effect_sizes=[0.0])
        # `Phi(-t)`, strictly below alpha / 2 at finite df: not 0.
        self.assertGreater(curve.power_at[0].power, 0.0)
        self.assertLess(curve.power_at[0].power, 0.05)

    def test_an_unavailable_scale_empties_the_curve_without_failing(self) -> None:
        curve = _curve(
            _study(_panel(level=-100.0)),
            model_factory=_negative_level_factory,
            effect_sizes=[0.05, 0.10],
            effect_scale="relative",
        )
        self.assertEqual(curve.status, "fitted")
        self.assertEqual(curve.power_at, ())
        self.assertEqual(curve.effect_sizes, (0.05, 0.10))
        self.assertIn('effect_scale="average"', str(curve.relative_unavailable_reason))
        self.assertIn("No relative power curve", curve.summary())

    def test_the_absolute_scale_still_works_on_that_same_fit(self) -> None:
        curve = _curve(
            _study(_panel(level=-100.0)),
            model_factory=_negative_level_factory,
            effect_sizes=[1.0, 5.0],
            effect_scale="average",
        )
        self.assertEqual(curve.status, "fitted")
        self.assertEqual(len(curve.power_at), 2)
        self.assertLess(curve.power_at[0].power, curve.power_at[1].power)

    def test_status_propagates_with_the_requested_grid(self) -> None:
        def factory() -> SCModel:
            return SCModel(
                inference=[],
                confidence_level=0.90,
                do_backdating=False,
                do_placebo_analysis=False,
                verbose=False,
            )

        curve = _curve(_study(_panel()), model_factory=factory, effect_sizes=[0.05])
        self.assertEqual(curve.status, "inference_unavailable")
        self.assertEqual(curve.effect_sizes, (0.05,))
        self.assertEqual(curve.power_at, ())


class AnalyzePowerTest(TestCase):
    """The one-fit handle: what it saves, and what it must not lose doing so."""

    def _count_fits(self, thunk: Callable[[], None]) -> int:
        """Total `SCModel.fit` calls made by `thunk`.

        Compared as a RATIO against one front-door call rather than asserted
        equal to a literal: an engine that refits through the public `fit()`
        would raise the count without changing what the caller pays per
        question. (Measured at 1 for placebo/clt today; its donor refits do not
        re-enter `fit()`.)"""
        calls = {"n": 0}
        real_fit = SCModel.fit

        def counting_fit(model: SCModel, *args: Any, **kwargs: Any) -> Any:
            calls["n"] += 1
            return real_fit(model, *args, **kwargs)

        with patch.object(SCModel, "fit", counting_fit):
            thunk()
        return calls["n"]

    def test_every_readout_shares_the_single_fit(self) -> None:
        study = _study(_panel())
        factory_calls = {"n": 0}

        def counting_factory() -> SCModel:
            factory_calls["n"] += 1
            return _sc_factory()

        def one_front_door() -> None:
            _mde(study, model_factory=counting_factory)

        def four_readouts_off_one_analysis() -> None:
            analysis = analyze_power(study, model_factory=counting_factory)
            analysis.mde(power=0.80)
            analysis.mde(power=0.95)
            analysis.power(effect_sizes=[0.02, 0.05])
            analysis.power(effect_sizes=[1.0], effect_scale="average")

        def both_front_doors() -> None:
            _mde(study, model_factory=counting_factory)
            _curve(study, model_factory=counting_factory, effect_sizes=[0.05])

        baseline = self._count_fits(one_front_door)
        self.assertGreater(baseline, 0)

        factory_calls["n"] = 0
        self.assertEqual(self._count_fits(four_readouts_off_one_analysis), baseline)
        # The factory is the other half of the cost: one model, not one per read.
        self.assertEqual(factory_calls["n"], 1)

        # ...and the thing this exists to avoid: asking both questions through
        # the front doors pays for the candidate twice.
        self.assertEqual(self._count_fits(both_front_doors), 2 * baseline)

    def test_every_provenance_field_survives_the_snapshot(self) -> None:
        """`_shared_fields` is the single snapshot -> result mapping, so a key
        dropped there leaves a result field sitting at its `None` default and
        `_engine_tag` renders `ci_tails=?` with nothing failing."""
        analysis = analyze_power(_study(_panel()), model_factory=_sc_factory)
        mde_result = analysis.mde()
        curve = analysis.power(effect_sizes=[0.05])
        for result in (mde_result, curve):
            with self.subTest(type=type(result).__name__):
                for name in _PROVENANCE_FIELDS:
                    self.assertIsNotNone(getattr(result, name), name)
                self.assertEqual(result.ci_tails, "two")
                self.assertEqual(result.estimator, "SCModel")
                self.assertIn("n_donors", result.inference_extras)
                self.assertIn("ci_tails=two", result.summary())
        # Same fit, so every readout reports the same provenance.
        for name in _PROVENANCE_FIELDS:
            with self.subTest(field=name):
                self.assertEqual(getattr(mde_result, name), getattr(curve, name))
        # ...but not the same mutable extras object: one caller's edit must not
        # reach into every other readout off this analysis.
        self.assertIsNot(mde_result.inference_extras, curve.inference_extras)

    def test_an_upper_tailed_candidate_round_trips_through_the_negated_mde(
        self,
    ) -> None:
        analysis = analyze_power(_study(_panel()), model_factory=_upper_tailed_factory)
        self.assertEqual(analysis.ci_tails, "upper")
        mde = cast(float, analysis.mde(power=0.80).relative_mde)
        self.assertGreater(mde, 0.0)
        # `-mde` is the tested direction; `+mde` scores the untested one and
        # lands below the null floor rather than at the target.
        self.assertAlmostEqual(
            analysis.power(effect_sizes=[-mde]).power_at[0].power, 0.80, places=9
        )
        self.assertLess(analysis.power(effect_sizes=[mde]).power_at[0].power, 0.80)

    def test_a_target_below_the_null_floor_is_a_generalized_inverse(self) -> None:
        """`mde_from_se` returns `0.0` at or below the rule's own null rejection
        probability, so a caller round-tripping through `power()` must branch on
        which side of that floor the target sits."""
        analysis = analyze_power(_study(_panel()), model_factory=_sc_factory)
        floor = analysis.power(effect_sizes=[0.0]).power_at[0].power
        # Below the floor there is no effect to find: the smallest magnitude
        # attaining the target is 0, and the round-trip overshoots to `floor`.
        unreachable = analysis.mde(power=floor / 2.0)
        self.assertEqual(unreachable.average_mde, 0.0)
        self.assertEqual(unreachable.relative_mde, 0.0)
        self.assertGreater(
            analysis.power(effect_sizes=[0.0]).power_at[0].power, floor / 2.0
        )
        # Above it the inversion is exact again: the contrast is what makes the
        # zero above a documented generalized inverse rather than a silent floor.
        reachable = analysis.mde(power=min(0.99, floor + (1.0 - floor) / 2.0))
        average_mde = cast(float, reachable.average_mde)
        self.assertGreater(average_mde, 0.0)
        self.assertAlmostEqual(
            analysis.power(effect_sizes=[average_mde], effect_scale="average")
            .power_at[0]
            .power,
            cast(float, reachable.power),
            places=9,
        )

    def test_a_failed_analysis_keeps_its_sidedness_and_still_validates(self) -> None:
        study = _study(_panel())
        with patch.object(SCModel, "fit", side_effect=RuntimeError("solver blew up")):
            analysis = analyze_power(study, model_factory=_sc_factory)
        self.assertEqual(analysis.status, "fit_failed")
        self.assertIn("RuntimeError: solver blew up", cast(str, analysis.error))
        # Captured before the fit, so it survives the fit's failure.
        self.assertEqual(analysis.ci_tails, "two")
        self.assertIn(
            "Power analysis unavailable (fit failed): RuntimeError", analysis.summary()
        )

        mde_result = analysis.mde(power=0.90)
        self.assertEqual(mde_result.status, "fit_failed")
        self.assertEqual(mde_result.power, 0.90)
        self.assertIsNone(mde_result.average_mde)

        curve = analysis.power(effect_sizes=[0.05, 0.10])
        self.assertEqual(curve.status, "fit_failed")
        self.assertEqual(curve.effect_sizes, (0.05, 0.10))
        self.assertEqual(curve.power_at, ())

        # Query arguments are validated before `status` is consulted, and the
        # retained `ci_tails` is what makes the signed-effect rule reachable.
        with self.assertRaisesRegex(ValueError, "non-negative magnitudes"):
            analysis.power(effect_sizes=[-0.05])
        with self.assertRaisesRegex(ValueError, "power must be finite"):
            analysis.mde(power=0.0)

    def test_rejects_a_status_that_disagrees_with_the_snapshot(self) -> None:
        fitted = analyze_power(_study(_panel()), model_factory=_sc_factory)
        with self.assertRaisesRegex(ValueError, "exactly when it carries"):
            PowerAnalysis(status="fitted", ci_tails="two")
        with self.assertRaisesRegex(ValueError, "exactly when it carries"):
            PowerAnalysis(
                status="fit_failed",
                ci_tails="two",
                error="boom",
                _snapshot=fitted._snapshot,
            )

    def test_repr_echoes_the_one_line_summary(self) -> None:
        """A bare analysis as a cell's last expression must show the headline,
        not a dump of the whole snapshot."""
        fitted = analyze_power(_study(_panel()), model_factory=_sc_factory)
        for analysis in (
            fitted,
            PowerAnalysis(status="fit_failed", ci_tails="two", error="boom"),
        ):
            with self.subTest(status=analysis.status):
                self.assertEqual(repr(analysis), analysis.summary())
                self.assertEqual(str(analysis), analysis.summary())
                self.assertNotIn("PowerAnalysis(", repr(analysis))
                self.assertNotIn("_FitSnapshot(", repr(analysis))
        self.assertIn("SCModel, placebo/clt, ci_tails=two", repr(fitted))


# A conventional alpha/power pair.
_ALPHA = 0.10
_POWER = 0.80


class ProvenanceExtrasTest(TestCase):
    def test_drops_typed_and_bulk_keys_only(self) -> None:
        extras = {
            "se": 1.0,
            "df": 99,
            "loo_effects": [0.1, 0.2],
            "n_replicates": 100,
            "distribution": "t",
        }
        self.assertEqual(
            provenance_extras(extras), {"n_replicates": 100, "distribution": "t"}
        )


class ResultTypesTest(TestCase):
    def _ok_mde(self) -> MdeResult:
        return MdeResult(
            status="fitted",
            relative_mde=0.083,
            average_mde=1240.5,
            relative_se=0.031,
            average_se=463.7,
            att=-10.4,
            relative_att=-0.0007,
            degrees_of_freedom=99,
            inference_method="bootstrap",
            ci_method="clt",
            ci_tails="two",
            estimator="SDIDModel",
            alpha=_ALPHA,
            power=_POWER,
            inference_extras={"n_replicates": 100},
        )

    def test_frozen(self) -> None:
        for result in (
            PowerPoint(effect=0.05, power=0.38),
            self._ok_mde(),
            MdeResult(status="fitted"),
            PowerResult(status="fitted"),
        ):
            with self.subTest(type=type(result).__name__):
                with self.assertRaises(AttributeError):
                    # pyrefly: ignore[read-only]: intentional frozen-write test
                    result.status = "fit_failed"

    def test_repr_and_str_echo_the_one_line_summary(self) -> None:
        """A bare result as a cell's last expression must show the headline, not
        the generated dataclass field dump.

        `MdeResult` / `PowerResult` reach this only through
        `@dataclass(repr=False)`: `@dataclass` skips generating `__repr__` only
        when the class's OWN `__dict__` carries one, so an inherited definition
        is not enough and dropping `repr=False` silently restores the dump."""
        for result in (
            self._ok_mde(),
            MdeResult(status="fit_failed", error="solver did not converge"),
            PowerResult(status="fitted", effect_scale="relative"),
        ):
            with self.subTest(type=type(result).__name__):
                self.assertEqual(repr(result), result.summary())
                self.assertEqual(str(result), result.summary())
                self.assertNotIn(f"{type(result).__name__}(", repr(result))

    def test_the_average_scale_is_labelled_not_a_total(self) -> None:
        """`avg` names the `AVERAGE_EFFECT` row; the trap left is reading it as a
        post-period total, which is out by the period count."""
        self.assertIn("avg (not a total)", self._ok_mde().summary())
        average_curve = PowerResult(
            status="fitted",
            estimator="SDIDModel",
            inference_method="bootstrap",
            ci_method="clt",
            degrees_of_freedom=99,
            effect_scale="average",
            effect_sizes=(500.0,),
            power_at=(PowerPoint(effect=500.0, power=0.38),),
        )
        self.assertIn("Power (average):", average_curve.summary())
        # The relative scale carries no such note: `%` already says it is a lift.
        self.assertIn(
            "Power (relative):",
            replace(average_curve, effect_scale="relative").summary(),
        )

    def test_mde_result_summary_reports_both_scales(self) -> None:
        summary = self._ok_mde().summary()
        self.assertIn("8.30% rel", summary)
        self.assertIn("1240 avg", summary)
        self.assertIn("SDIDModel, bootstrap/clt, ci_tails=two, df=99", summary)

    def test_mde_result_summary_reports_status_when_not_ok(self) -> None:
        failed = MdeResult(status="fit_failed", error="solver did not converge")
        self.assertEqual(
            failed.summary(), "MDE unavailable (fit failed): solver did not converge"
        )

    def test_mde_result_summary_marks_a_missing_scale_n_a(self) -> None:
        # Scale-unavailable is still `status="fitted"`: the fit and the inference
        # both succeeded, only that readout is undefined.
        result = MdeResult(
            status="fitted",
            average_mde=1240.5,
            power=_POWER,
            alpha=_ALPHA,
            estimator="SDIDModel",
            inference_method="bootstrap",
            ci_method="clt",
            degrees_of_freedom=99,
            relative_unavailable_reason="counterfactual level is non-positive",
        )
        self.assertIn("n/a rel", result.summary())
        self.assertIn("1240 avg", result.summary())

    def test_power_result_summary_lists_the_curve_in_input_order(self) -> None:
        result = PowerResult(
            status="fitted",
            estimator="SDIDModel",
            inference_method="bootstrap",
            ci_method="clt",
            degrees_of_freedom=99,
            effect_sizes=(0.05, 0.02, 0.05),
            power_at=(
                PowerPoint(effect=0.05, power=0.38),
                PowerPoint(effect=0.02, power=0.11),
                PowerPoint(effect=0.05, power=0.38),
            ),
        )
        # A tuple of records, so a duplicated request and the exact order both
        # survive: neither would with a Mapping.
        self.assertEqual(result.summary().count("0.05->0.38"), 2)
        self.assertLess(
            result.summary().index("0.02->0.11"),
            result.summary().rindex("0.05->0.38"),
        )

    def test_power_result_summary_explains_an_empty_curve(self) -> None:
        result = PowerResult(
            status="fitted",
            effect_scale="relative",
            effect_sizes=(0.05,),
            relative_unavailable_reason="counterfactual level is non-positive",
        )
        self.assertIn("No relative power curve", result.summary())
        self.assertIn("non-positive", result.summary())
