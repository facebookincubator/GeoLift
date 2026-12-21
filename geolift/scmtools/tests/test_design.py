# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for experiment design."""

from __future__ import annotations

import json
import math
import sys
import warnings
from dataclasses import replace
from statistics import NormalDist
from typing import Any, cast
from unittest import TestCase
from unittest.mock import MagicMock, patch

import numpy as np
import pandas as pd

from ..configs import StudyConfig
from ..design import (
    _estimator_selection as estimator_selection,
    CandidateMethod,
    design as design_module,
    design_candidates,
    design_study,
    DesignConfig,
    DesignResult,
    evaluate_design_candidate,
    model_from_specification,
    selectors,
)
from ..exceptions import _PACKAGE_TAG, SCMToolsWarning
from ..inference.config import Bootstrap, inference_from_dict, Jackknife, Placebo
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..power import analyze_power, mde_from_se, MdeResult
from ..power.mde import _critical_value
from ..selection.cv import full_fission, rolling_origin
from ..selection.cv._common import build_model

_START = pd.Timestamp("2025-01-01")
_N_DAYS = 50
# 30 training + 7 test days end on day 36; days 37-49 stand in for the study.
_END = _START + pd.Timedelta(days=36)


def _fit_mde(result: DesignResult) -> MdeResult:
    mde = result.detectability.mde
    assert mde is not None
    return mde


def _wrap_window_fits(wrap: Any) -> Any:
    """Patch the design so `wrap(fit)` replaces the fit of windows 2 and up."""
    real = design_module._past_window_mdes

    def past(
        config: Any,
        frame: Any,
        end: Any,
        units: Any,
        first: Any,
        fit: Any,
        **kwargs: Any,
    ) -> Any:
        return real(config, frame, end, units, first, wrap(fit), **kwargs)

    return patch.object(design_module, "_past_window_mdes", past)


def _panel(
    n_units: int = 12,
    seed: int = 0,
    ids: list[Any] | None = None,
    n_days: int = _N_DAYS,
) -> pd.DataFrame:
    """Daily counts: unit scale x shared weekly cycle with unit-specific loading."""
    rng = np.random.default_rng(seed)
    days = np.arange(n_days)
    cycle = 0.2 * np.sin(2 * np.pi * days / 7) + 0.002 * days
    frames = []
    for g in range(n_units):
        mean = rng.uniform(40, 120) * (1 + rng.uniform(0.6, 1.4) * cycle)
        frames.append(
            pd.DataFrame(
                {
                    "unit": (ids or list(range(n_units)))[g],
                    "ds": pd.date_range(_START, periods=n_days, freq="D"),
                    "conversions": rng.poisson(mean).astype(float),
                }
            )
        )
    return pd.concat(frames, ignore_index=True)


def _config(panel: pd.DataFrame, **overrides: Any) -> DesignConfig:
    kwargs: dict[str, Any] = {
        "panel": panel,
        "outcome_var": "conversions",
        "unit_id_var": "unit",
        "date_var": "ds",
        "frequency": "D",
        "cost_arm": "treated",
        "cost_share": 0.2,
        "training_periods": 30,
        "test_periods": 7,
        "evaluation_end_ds": _END,
        "inference": [],
        "mde_windows": 1,
    }
    kwargs.update(overrides)
    return DesignConfig(**kwargs)


def _training_volume(panel: pd.DataFrame) -> pd.Series:
    train = panel[
        (panel["ds"] >= _START) & (panel["ds"] < _START + pd.Timedelta(days=30))
    ]
    return train.groupby("unit")["conversions"].sum()


class ConfigContractTest(TestCase):
    def test_share_arm_window_and_frequency_have_no_defaults(self) -> None:
        for missing in (
            "cost_share",
            "cost_arm",
            "training_periods",
            "test_periods",
            "frequency",
        ):
            kwargs: dict[str, Any] = {
                "panel": _panel(),
                "outcome_var": "conversions",
                "unit_id_var": "unit",
                "date_var": "ds",
                "frequency": "D",
                "cost_arm": "donor",
                "cost_share": 0.1,
                "training_periods": 30,
                "test_periods": 7,
                "evaluation_end_ds": _END,
            }
            del kwargs[missing]
            with self.subTest(missing=missing), self.assertRaises(TypeError):
                DesignConfig(**kwargs)

    def test_rejects_invalid_requests(self) -> None:
        cases: list[tuple[dict[str, Any], str]] = [
            ({"cost_share": 0.0}, "cost_share"),
            ({"cost_share": 1.0}, "cost_share"),
            ({"cost_share": float("nan")}, "cost_share"),
            ({"cost_share": True}, "cost_share"),
            ({"training_periods": 1}, "at least 2 training"),
            ({"cost_var": "unit"}, "cost_var"),
            ({"test_periods": 0}, "test_periods"),
            ({"cost_arm": "holdout"}, "cost_arm"),
            ({"frequency": "fortnightly"}, "offset alias"),
            ({"confidence_level": 1.0}, "confidence_level"),
            ({"ci_tails": "lower", "confidence_level": 0.5}, "one-sided"),
            ({"effect_sizes": [0.05]}, "effect_scale"),
            ({"selection": "deferred"}, "`selection` must be"),
            ({"estimator": "DID"}, "estimator"),
            ({"default_estimators": ("SC",)}, "default_estimators"),
            ({"default_estimators": ("SC", "DID")}, "default_estimators"),
            ({"max_unit_share": 0.0}, "max_unit_share"),
            ({"min_unit_outcome": -1.0}, "min_unit_outcome"),
            ({"max_unit_outcome": -1.0}, "max_unit_outcome"),
            ({"max_unit_outcome": float("inf")}, "max_unit_outcome"),
            ({"max_unit_outcome": float("nan")}, "max_unit_outcome"),
            ({"max_unit_outcome": True}, "max_unit_outcome"),
            ({"min_unit_outcome": 2, "max_unit_outcome": 1}, "must be <="),
            ({"excluded_units": [1, 1]}, "duplicate"),
            ({"evaluation_end_ds": _END + pd.Timedelta(hours=6)}, "period start"),
            ({"min_units": 1}, "min_units"),
            ({"min_cost_arm_units": 0}, "min_cost_arm_units"),
            ({"min_cost_arm_units": True}, "min_cost_arm_units"),
            ({"min_relative_se": -1.0}, "min_relative_se"),
            ({"max_abs_relative_effect": 0.0}, "max_abs_relative_effect"),
        ]
        for overrides, message in cases:
            with self.subTest(overrides=overrides):
                with self.assertRaisesRegex(ValueError, message):
                    _config(_panel(), **overrides)

    def test_confidence_level_of_the_wrong_type_raises_type_error(self) -> None:
        for level in (None, "0.9", True):
            with self.subTest(level=level):
                with self.assertRaisesRegex(TypeError, "`confidence_level`"):
                    _config(_panel(), confidence_level=level)
                with self.assertRaisesRegex(TypeError, "`confidence_level`"):
                    model_from_specification(
                        {
                            "estimator": "SC",
                            "confidence_level": level,
                            "ci_tails": "two",
                        }
                    )

    def test_target_power_must_be_at_least_one_half(self) -> None:
        for power in (0.3, 0.49):
            with self.subTest(power=power):
                with self.assertRaisesRegex(
                    ValueError, rf"`target_power` must be .* \[0\.5, 1\); got {power}\."
                ):
                    _config(_panel(), target_power=power)

        self.assertEqual(_config(_panel(), target_power=0.5).target_power, 0.5)

    def test_thirty_training_periods_is_accepted_as_a_numpy_int(self) -> None:
        config = _config(_panel(), training_periods=np.int64(30))

        self.assertEqual(config.training_periods, 30)
        self.assertIs(type(config.training_periods), int)

    def test_fractions_are_stored_as_float(self) -> None:
        config = _config(
            _panel(),
            cost_share=np.float64(0.2),
            max_unit_share=1,
            confidence_level=np.float64(0.9),
            target_power=np.float64(0.8),
            max_abs_relative_effect=1,
        )

        for name in (
            "cost_share",
            "max_abs_relative_effect",
            "max_unit_share",
            "confidence_level",
            "target_power",
        ):
            self.assertIs(type(getattr(config, name)), float, name)

    def test_frequency_must_be_a_string(self) -> None:
        with self.assertRaisesRegex(TypeError, "offset alias"):
            _config(_panel(), frequency=7)

    def test_two_training_periods_run_end_to_end(self) -> None:
        with self.assertWarnsRegex(SCMToolsWarning, "at least twice the test"):
            result = design_study(_config(_panel(), training_periods=2))

        self.assertEqual(result.assignment_status, "assigned")
        self.assertEqual(result.window.training_periods, 2)


class SettingsHashTest(TestCase):
    def test_hash_covers_every_setting_and_ignores_order(self) -> None:
        def digest(**overrides: Any) -> str | None:
            result = design_study(_config(_panel(), **overrides))
            return result.provenance["assignment_hash"]

        base = digest(excluded_units=[1, 3])

        self.assertEqual(digest(excluded_units=[3, 1]), base)
        self.assertEqual(digest(excluded_units=[1, 3], cost_var="conversions"), base)
        self.assertNotEqual(digest(excluded_units=[1, 3], zero_fill=True), base)
        self.assertNotEqual(digest(excluded_units=[1, 3], min_units=3), base)
        self.assertNotEqual(digest(excluded_units=[1, 3], max_unit_outcome=1e6), base)
        self.assertNotEqual(
            digest(excluded_units=[1, 3], require_positive_cost=True), base
        )
        forced = digest(excluded_units=[1, 3], forced_treated_units=[5, 4])
        self.assertIsNotNone(forced)
        self.assertNotEqual(forced, base)
        self.assertEqual(
            digest(excluded_units=[1, 3], forced_treated_units=[4, 5]), forced
        )


class PanelValidationTest(TestCase):
    def test_outcome_bounds_are_inclusive_and_independent_of_cost(self) -> None:
        panel = _panel(n_units=6).assign(ones=1.0)
        panel["conversions"] = panel["unit"] + 1.0
        for arm in ("treated", "donor"):
            for method in ("factor", "random"):
                with self.subTest(arm=arm, method=method):
                    result = design_study(
                        _config(
                            panel,
                            cost_arm=arm,
                            cost_var="ones",
                            cost_share=0.5,
                            design_method=method,
                            min_unit_outcome=60,
                            max_unit_outcome=120,
                        )
                    )
                    selected = (
                        result.treated_unit_ids
                        if arm == "treated"
                        else result.donor_unit_ids
                    )
                    self.assertEqual(result.assignment_status, "assigned")
                    self.assertCountEqual(selected, [1, 2, 3])
                    self.assertEqual(result.total_cost, 180)
                    self.assertEqual(
                        {
                            unit.unit_id: unit.reason
                            for unit in result.cost_arm_ineligible_units
                        },
                        {
                            0: "below_min_unit_outcome",
                            4: "above_max_unit_outcome",
                            5: "above_max_unit_outcome",
                        },
                    )
                    self.assertEqual(result.provenance["max_unit_outcome"], 120)

    def test_maximum_can_make_target_infeasible_and_forced_units_override_it(
        self,
    ) -> None:
        panel = _panel(n_units=6).assign(conversions=10.0)
        config = _config(panel, max_unit_outcome=299)
        result = design_study(config)
        self.assertEqual(result.assignment_status, "infeasible")
        self.assertEqual(len(result.cost_arm_ineligible_units), 6)
        with self.assertWarnsRegex(SCMToolsWarning, "max_unit_outcome"):
            forced = design_study(replace(config, forced_treated_units=[0, 1]))
        self.assertEqual(forced.assignment_status, "assigned")
        self.assertEqual(forced.treated_unit_ids, (0, 1))

    def test_an_excluded_unit_neither_adds_days_nor_hides_negative_cost(
        self,
    ) -> None:
        panel = _panel()
        later = (panel["ds"] > _END) & (panel["unit"] != 0)
        result = design_study(
            _config(
                panel[~later],
                excluded_units=[0],
                zero_fill=True,
                evaluation_end_ds=_END + pd.Timedelta(days=1),
            )
        )
        negative = panel.assign(
            conversions=np.where(panel["unit"] == 3, -1.0, panel["conversions"])
        )

        self.assertEqual(result.assignment_status, "insufficient_history")
        with self.assertRaisesRegex(ValueError, "negative training cost"):
            design_study(_config(negative, excluded_units=[3]))

    def test_rejects_malformed_panels_before_selection(self) -> None:
        panel = _panel()
        day = _START + pd.Timedelta(days=10)
        cases: list[tuple[pd.DataFrame, type[Exception], str]] = [
            (pd.concat([panel, panel.head(1)]), ValueError, "duplicate unit-date"),
            (panel.drop(index=5), ValueError, "missing unit-date cells"),
            (
                panel.assign(ds=panel["ds"] + pd.Timedelta(hours=1)),
                ValueError,
                "period starts",
            ),
            (
                panel.assign(unit=panel["unit"].map(lambda g: str(g) if g == 0 else g)),
                TypeError,
                "not a mix",
            ),
            (
                panel.assign(
                    conversions=np.where(
                        panel["ds"] == day, np.inf, panel["conversions"]
                    )
                ),
                ValueError,
                "finite",
            ),
            (
                panel.assign(
                    conversions=np.where(panel["unit"] == 3, -1.0, panel["conversions"])
                ),
                ValueError,
                "negative training cost",
            ),
        ]
        for bad, error, message in cases:
            with self.subTest(message=message):
                with self.assertRaisesRegex(error, message):
                    design_study(_config(bad))

    def test_cost_var_sizes_the_arms_and_the_floor_reads_the_outcome(self) -> None:
        panel = _panel().assign(ones=1.0)
        outcome = _training_volume(panel)
        minimum = float(outcome.quantile(0.25))

        result = design_study(_config(panel, cost_var="ones", min_unit_outcome=minimum))

        self.assertEqual(result.assignment_status, "assigned")
        self.assertEqual(result.total_cost, 12 * 30)
        self.assertAlmostEqual(
            result.realized_cost_share or 0.0, len(result.treated_unit_ids) / 12
        )
        self.assertEqual(
            {e.unit_id for e in result.cost_arm_ineligible_units},
            set(outcome[outcome < minimum].index),
        )
        self.assertEqual(result.provenance["cost_var"], "ones")

    def test_cost_var_must_be_numeric_and_nonnegative(self) -> None:
        panel = _panel().assign(ones=1.0)
        signed = panel.assign(
            conversions=np.where(panel["unit"] == 3, -1.0, panel["conversions"])
        )

        self.assertEqual(
            design_study(_config(signed, cost_var="ones")).assignment_status, "assigned"
        )
        with self.assertRaisesRegex(ValueError, "negative training cost"):
            design_study(_config(panel.assign(ones=-1.0), cost_var="ones"))
        with self.assertRaisesRegex(TypeError, "cost column"):
            design_study(_config(panel.assign(ones="a"), cost_var="ones"))

    def test_rejects_unknown_excluded_unit(self) -> None:
        with self.assertRaisesRegex(ValueError, "not in the panel"):
            design_study(_config(_panel(), excluded_units=[99]))

    def test_excluded_units_need_not_cover_the_window(self) -> None:
        panel = _panel().drop(index=5)
        late = panel.tail(1).assign(unit=99, ds=_END + pd.Timedelta(days=3))

        result = design_study(
            _config(pd.concat([panel, late], ignore_index=True), excluded_units=[0, 99])
        )

        self.assertEqual(result.assignment_status, "assigned")
        self.assertEqual(
            [(e.unit_id, e.reason) for e in result.excluded_units],
            [(0, "caller_excluded"), (99, "caller_excluded")],
        )

    def test_the_design_window_concatenates_no_empty_frame(self) -> None:
        # pd.concat fills an empty frame with a unitless NaT, which numpy 2.5 deprecates.
        real = pd.concat
        empty: list[str] = []

        def concat(objs: Any, *args: Any, **kwargs: Any) -> pd.DataFrame:
            objs = list(objs)
            if any(len(part) == 0 for part in objs):
                empty.append(sys._getframe(1).f_code.co_name)
            return real(objs, *args, **kwargs)

        with patch.object(pd, "concat", concat):
            design_study(_config(_panel()))

        self.assertNotIn("_window_rows", empty)

    def test_rejects_a_unit_with_no_rows_in_the_window(self) -> None:
        panel = _panel()
        late = panel.tail(1).assign(unit=99, ds=_END + pd.Timedelta(days=3))

        with self.assertRaisesRegex(ValueError, "1 units have missing unit-date cells"):
            design_study(_config(pd.concat([panel, late], ignore_index=True)))

    def test_zero_fill_fills_and_counts_missing_cells(self) -> None:
        panel = _panel()
        late = panel.tail(1).assign(unit=99, ds=_END + pd.Timedelta(days=3))
        sparse = pd.concat([panel.drop(index=5), late], ignore_index=True)

        result = design_study(
            _config(sparse, zero_fill=True, require_positive_cost=True)
        )

        self.assertEqual(result.assignment_status, "assigned")
        self.assertEqual(result.zero_filled_cells, 1 + 37)
        self.assertIn(
            (99, "zero_training_cost"),
            [(e.unit_id, e.reason) for e in result.excluded_units],
        )
        self.assertTrue(result.provenance["zero_fill"])
        with self.assertRaisesRegex(TypeError, "zero_fill"):
            _config(panel, zero_fill=1)

    def test_skips_a_day_missing_for_every_unit(self) -> None:
        panel = _panel()
        end = _END + pd.Timedelta(days=1)
        # A training gap keeps the test block; a test-block gap moves it back.
        for skipped, evaluation_start in (
            ("2025-01-11", "2025-02-01"),
            ("2025-02-04", "2025-01-31"),
        ):
            day = pd.Timestamp(skipped)
            gapped = panel[panel["ds"] != day]
            message = (
                f"1 period is absent for every unit and skipped, e.g. ['{skipped}']; "
                "a window that crosses one spans more calendar time than its "
                "period count."
            )
            for zero_fill in (False, True):
                with self.subTest(day=day, zero_fill=zero_fill):
                    with warnings.catch_warnings(record=True) as caught:
                        warnings.simplefilter("always")
                        result = design_study(
                            _config(gapped, evaluation_end_ds=end, zero_fill=zero_fill)
                        )
                    texts = [str(w.message) for w in caught]
                    self.assertEqual(sum(message in text for text in texts), 1)
                    self.assertFalse(any("unevenly spaced" in text for text in texts))
                    self.assertIn(message, result.validity_warnings)
                    self.assertEqual(result.window.available_periods, 37)
                    self.assertEqual(result.window.training_start, "2025-01-01")
                    self.assertEqual(result.window.evaluation_start, evaluation_start)
                    self.assertEqual(result.zero_filled_cells, 0)
        day = _START + pd.Timedelta(days=10)
        with self.assertRaisesRegex(ValueError, "absent for every unit"):
            design_study(_config(panel[panel["ds"] != day], evaluation_end_ds=day))


class HistoryTest(TestCase):
    def test_reports_insufficient_history_without_substituting(self) -> None:
        for end in (
            _START + pd.Timedelta(days=_N_DAYS + 2),
            _START + pd.Timedelta(days=30),
        ):
            with self.subTest(end=end):
                result = design_study(_config(_panel(), evaluation_end_ds=end))
                self.assertEqual(result.assignment_status, "insufficient_history")
                self.assertLess(result.window.available_periods, 37)
                self.assertEqual(result.treated_unit_ids, ())
                self.assertEqual(result.detectability.status, "not_evaluated")

    def test_window_ends_on_the_panel_last_day_by_default(self) -> None:
        result = design_study(_config(_panel(), evaluation_end_ds=None))

        self.assertEqual(result.window.evaluation_end, "2025-02-19")
        self.assertEqual(result.assignment_status, "assigned")

    def test_default_end_ignores_excluded_units(self) -> None:
        panel = _panel()
        late = panel.tail(1).assign(unit=99, ds=_END + pd.Timedelta(days=20))

        result = design_study(
            _config(
                pd.concat([panel, late], ignore_index=True),
                evaluation_end_ds=None,
                excluded_units=[99],
            )
        )

        self.assertEqual(result.window.evaluation_end, "2025-02-19")
        self.assertEqual(result.assignment_status, "assigned")

    def test_honors_a_longer_requested_window_exactly(self) -> None:
        result = design_study(_config(_panel(), training_periods=40))

        self.assertEqual(result.assignment_status, "insufficient_history")
        self.assertEqual(result.window.training_start, "2024-12-22")

        later = design_study(
            _config(
                _panel(),
                training_periods=40,
                evaluation_end_ds=_START + pd.Timedelta(days=46),
            )
        )
        self.assertEqual(later.assignment_status, "assigned")
        self.assertEqual(later.window.training_start, "2025-01-01")
        self.assertEqual(later.window.evaluation_start, "2025-02-10")
        self.assertEqual(later.window.available_periods, 47)

    def test_training_under_twice_the_test_window_warns_and_is_recorded(
        self,
    ) -> None:
        config = _config(_panel(), training_periods=13)
        message = "at least twice the test"
        call_line = sys._getframe().f_lineno + 2
        with self.assertWarnsRegex(SCMToolsWarning, message) as caught:
            result = design_study(config)

        self.assertEqual(caught.filename, __file__)
        self.assertEqual(caught.lineno, call_line)
        emitted = str(caught.warning)
        prefix = f"{_PACKAGE_TAG}: "
        self.assertTrue(emitted.startswith(prefix))
        message = emitted.removeprefix(prefix)
        self.assertEqual(result.validity_warnings, (message,))
        self.assertEqual(json.loads(result.to_json())["validity_warnings"], [message])

    def test_training_of_exactly_twice_the_test_window_does_not_warn(self) -> None:
        with warnings.catch_warnings():
            warnings.simplefilter("error", SCMToolsWarning)
            result = design_study(_config(_panel(), training_periods=14))

        self.assertEqual(result.validity_warnings, ())
        self.assertEqual(json.loads(result.to_json())["validity_warnings"], [])


class AssignmentTest(TestCase):
    def test_the_cost_arm_holds_the_share_under_either_arm(self) -> None:
        panel = _panel()
        volume = _training_volume(panel)
        for cost_arm in ("treated", "donor"):
            with self.subTest(cost_arm=cost_arm):
                result = design_study(_config(panel, cost_arm=cost_arm))
                treated, donors = (
                    set(result.treated_unit_ids),
                    set(result.donor_unit_ids),
                )
                in_arm = treated if cost_arm == "treated" else donors
                self.assertEqual(result.assignment_status, "assigned")
                self.assertEqual(result.cost_arm, cost_arm)
                self.assertFalse(treated & donors)
                self.assertEqual(treated | donors, set(range(12)))
                self.assertAlmostEqual(
                    result.realized_cost or 0.0, float(volume[list(in_arm)].sum())
                )
                self.assertGreaterEqual(result.realized_cost_share or 0.0, 0.2)
                self.assertAlmostEqual(result.total_cost or 0.0, float(volume.sum()))

    def test_zero_total_cost_with_a_share_cap_is_infeasible(self) -> None:
        panel = _panel().assign(zeros=0.0)

        with warnings.catch_warnings():
            warnings.simplefilter("error", RuntimeWarning)
            result = design_study(_config(panel, cost_var="zeros", max_unit_share=0.5))

        self.assertEqual(result.assignment_status, "infeasible")
        self.assertIn("no training cost", result.assignment_reason or "")

    def test_require_positive_cost_returns_zero_cost_units_unassigned(self) -> None:
        panel = _panel(n_units=13)
        panel.loc[panel["unit"] == 12, "conversions"] = 0.0
        volume = _training_volume(panel)

        result = design_study(
            _config(panel, excluded_units=[4], require_positive_cost=True)
        )

        self.assertEqual(
            [(e.unit_id, e.reason) for e in result.excluded_units],
            [(4, "caller_excluded"), (12, "zero_training_cost")],
        )
        assigned = set(result.treated_unit_ids) | set(result.donor_unit_ids)
        self.assertEqual(assigned, set(range(12)) - {4})
        self.assertAlmostEqual(result.excluded_cost or 0.0, float(volume[4]))
        self.assertAlmostEqual(
            result.total_cost or 0.0, float(volume.drop([4, 12]).sum())
        )

    def test_zero_cost_units_are_assigned_by_default(self) -> None:
        panel = _panel(n_units=13)
        panel.loc[panel["unit"] == 12, "conversions"] = 0.0

        result = design_study(_config(panel))

        self.assertEqual(result.assignment_status, "assigned")
        self.assertEqual(result.excluded_units, ())
        self.assertIn(12, set(result.treated_unit_ids) | set(result.donor_unit_ids))

    def test_zero_cost_units_do_not_steer_a_positive_cost_assignment(self) -> None:
        panel = _panel(n_units=13)
        panel.loc[panel["unit"] == 12, "conversions"] = 0.0
        without = panel[panel["unit"] != 12]

        for cost_arm in ("treated", "donor"):
            with self.subTest(cost_arm=cost_arm):
                self.assertEqual(
                    design_study(
                        _config(panel, cost_arm=cost_arm, require_positive_cost=True)
                    ).treated_unit_ids,
                    design_study(
                        _config(without, cost_arm=cost_arm, require_positive_cost=True)
                    ).treated_unit_ids,
                )

    def test_all_zero_costs_are_infeasible(self) -> None:
        panel = _panel(n_units=5).assign(nothing=0.0)

        result = design_study(_config(panel, cost_var="nothing"))

        self.assertEqual(result.assignment_status, "infeasible")
        self.assertIn("no training cost", result.unmet_constraints[0])

    def test_min_units_sets_the_smallest_feasible_universe(self) -> None:
        four = design_study(_config(_panel(n_units=4), min_units=5))
        five = design_study(_config(_panel(n_units=5), min_units=5))
        default = design_study(_config(_panel(n_units=4)))

        self.assertEqual(four.assignment_status, "infeasible")
        self.assertIn("at least 5 units", four.unmet_constraints[0])
        self.assertEqual(five.assignment_status, "assigned")
        self.assertEqual(default.assignment_status, "assigned")

    def test_caps_and_minimums_limit_cost_arm_candidates_only(self) -> None:
        panel = _panel()
        volume = _training_volume(panel)
        share = volume / volume.sum()
        cap = float(share.median())
        minimum = float(volume.quantile(0.25))

        result = design_study(
            _config(panel, max_unit_share=cap, min_unit_outcome=minimum, cost_share=0.1)
        )

        self.assertEqual(result.assignment_status, "assigned")
        for unit in result.treated_unit_ids:
            self.assertLess(share[unit], cap)
            self.assertGreaterEqual(volume[unit], minimum)
        reasons = {e.unit_id: e.reason for e in result.cost_arm_ineligible_units}
        self.assertTrue(set(reasons) <= set(result.donor_unit_ids))
        self.assertIn("at_or_above_max_unit_share", reasons.values())

    def test_unreachable_cap_is_infeasible_with_the_unmet_constraint(self) -> None:
        result = design_study(_config(_panel(), max_unit_share=0.02))

        self.assertEqual(result.assignment_status, "infeasible")
        self.assertIn("eligible treated-arm cost", result.unmet_constraints[0])
        self.assertEqual(len(result.cost_arm_ineligible_units), 12)

    def test_target_leaving_the_other_arm_empty_is_infeasible(self) -> None:
        result = design_study(_config(_panel(), cost_share=0.99))

        self.assertEqual(result.assignment_status, "infeasible")
        self.assertIn("smallest unit in the other arm", result.unmet_constraints[0])

    def test_a_stuck_search_is_search_failed_not_infeasible(self) -> None:
        with patch.object(selectors, "select_donor_cost_arm", return_value=None):
            result = design_study(_config(_panel(), cost_arm="donor"))

        self.assertEqual(result.assignment_status, "search_failed")
        self.assertIn("search exhausted", result.assignment_reason or "")
        self.assertEqual(result.unmet_constraints, ())

    def test_numerical_failure_is_search_failed(self) -> None:
        with patch.object(
            selectors, "fit_factors", side_effect=np.linalg.LinAlgError("singular")
        ):
            result = design_study(_config(_panel()))

        self.assertEqual(result.assignment_status, "search_failed")
        self.assertIn("LinAlgError: singular", result.assignment_reason or "")

    def test_string_ids_keep_their_type(self) -> None:
        ids = [f"dma_{i:02d}" for i in range(12)]
        result = design_study(_config(_panel(ids=ids)))

        self.assertTrue(all(isinstance(g, str) for g in result.treated_unit_ids))
        self.assertEqual(list(result.donor_unit_ids), sorted(result.donor_unit_ids))


class CostArmFloorTest(TestCase):
    def _arm(self, result: DesignResult) -> tuple[Any, ...]:
        if result.cost_arm == "treated":
            return result.treated_unit_ids
        return result.donor_unit_ids

    def test_an_unset_floor_leaves_the_assignment_and_hash_unchanged(self) -> None:
        panel = _panel()
        for cost_arm in ("treated", "donor"):
            with self.subTest(cost_arm=cost_arm):
                default = design_study(_config(panel, cost_arm=cost_arm))
                unset = design_study(
                    _config(panel, cost_arm=cost_arm, min_cost_arm_units=None)
                )
                loose = design_study(
                    _config(panel, cost_arm=cost_arm, min_cost_arm_units=1)
                )

                self.assertEqual(unset.treated_unit_ids, default.treated_unit_ids)
                self.assertEqual(
                    unset.provenance["assignment_hash"],
                    default.provenance["assignment_hash"],
                )
                self.assertIsNone(default.provenance["min_cost_arm_units"])
                self.assertEqual(loose.treated_unit_ids, default.treated_unit_ids)
                self.assertNotEqual(
                    loose.provenance["assignment_hash"],
                    default.provenance["assignment_hash"],
                )
                self.assertEqual(loose.provenance["min_cost_arm_units"], 1)

    def test_a_binding_floor_grows_the_cost_arm_past_the_target(self) -> None:
        panel = _panel()
        for cost_arm in ("treated", "donor"):
            with self.subTest(cost_arm=cost_arm):
                default = design_study(_config(panel, cost_arm=cost_arm))
                size = len(self._arm(default))
                floored = design_study(
                    _config(panel, cost_arm=cost_arm, min_cost_arm_units=size + 2)
                )

                self.assertEqual(floored.assignment_status, "assigned")
                self.assertEqual(len(self._arm(floored)), size + 2)
                self.assertGreater(
                    floored.realized_cost_share or 0.0,
                    default.realized_cost_share or 0.0,
                )

    def test_the_floor_extends_the_treated_arm_in_score_order(self) -> None:
        panel = _panel()
        default = design_study(_config(panel))
        floored = design_study(
            _config(panel, min_cost_arm_units=len(default.treated_unit_ids) + 1)
        )

        self.assertLess(set(default.treated_unit_ids), set(floored.treated_unit_ids))

    def test_a_floor_at_or_below_the_target_count_changes_nothing(self) -> None:
        panel = _panel()
        default = design_study(_config(panel))
        floored = design_study(
            _config(panel, min_cost_arm_units=len(default.treated_unit_ids))
        )

        self.assertEqual(floored.treated_unit_ids, default.treated_unit_ids)

    def test_an_unmeetable_floor_is_infeasible(self) -> None:
        panel = _panel()
        volume = _training_volume(panel)
        cap = float((volume / volume.sum()).median())
        cases = {
            "leaves the other arm empty": {"min_cost_arm_units": 12},
            "exceeds the 6 eligible treated-arm units": {
                "min_cost_arm_units": 7,
                "max_unit_share": cap,
                "cost_share": 0.05,
            },
        }
        for message, overrides in cases.items():
            with self.subTest(message):
                result = design_study(_config(panel, **overrides))

                self.assertEqual(result.assignment_status, "infeasible")
                self.assertIn(message, result.unmet_constraints[0])


class FrequencyTest(TestCase):
    def test_a_weekly_panel_uses_weekly_periods(self) -> None:
        daily = _panel(n_days=7 * 20)
        weekly = (
            daily.assign(ds=daily["ds"].dt.to_period("W-SUN").dt.start_time)
            .groupby(["unit", "ds"], as_index=False)
            .agg(conversions=("conversions", "sum"))
        )
        last = weekly["ds"].max()

        result = design_study(
            _config(
                weekly,
                frequency="W-MON",
                training_periods=12,
                test_periods=4,
                evaluation_end_ds=last,
            )
        )

        self.assertEqual(result.assignment_status, "assigned")
        self.assertEqual(result.window.evaluation_end, last.date().isoformat())
        self.assertEqual(
            pd.Timestamp(result.window.training_start),
            last - pd.Timedelta(weeks=15),
        )
        self.assertEqual(result.provenance["frequency"], "W-MON")

    def test_a_multi_day_frequency_accepts_any_start_day(self) -> None:
        daily = _panel(n_days=7 * 20)
        weekly = (
            daily.assign(ds=daily["ds"].dt.to_period("W-SUN").dt.start_time)
            .groupby(["unit", "ds"], as_index=False)
            .agg(conversions=("conversions", "sum"))
        )

        result = design_study(
            _config(
                weekly,
                frequency="7D",
                training_periods=12,
                test_periods=4,
                evaluation_end_ds=weekly["ds"].max(),
            )
        )

        self.assertEqual(result.assignment_status, "assigned")

    def test_dates_off_the_frequency_grid_raise(self) -> None:
        with self.assertRaisesRegex(ValueError, "period starts"):
            design_study(
                _config(
                    _panel(),
                    frequency="W-MON",
                    training_periods=4,
                    test_periods=1,
                    evaluation_end_ds=None,
                )
            )

    def test_an_hourly_panel_reports_timestamps(self) -> None:
        daily = _panel(n_days=40)
        hourly = daily.assign(
            ds=_START + pd.to_timedelta(daily.groupby("unit").cumcount(), unit="h")
        )

        result = design_study(
            _config(
                hourly,
                frequency="h",
                training_periods=30,
                test_periods=7,
                evaluation_end_ds=_START + pd.Timedelta(hours=36),
            )
        )

        self.assertEqual(result.assignment_status, "assigned")
        self.assertEqual(result.window.evaluation_end, "2025-01-02T12:00:00")


class ForcedAssignmentTest(TestCase):
    def test_forced_units_land_in_their_arms(self) -> None:
        for cost_arm in ("treated", "donor"):
            with self.subTest(cost_arm=cost_arm):
                result = design_study(
                    _config(
                        _panel(),
                        cost_arm=cost_arm,
                        forced_treated_units=[0],
                        forced_donor_units=[1],
                    )
                )

                self.assertEqual(result.assignment_status, "assigned")
                self.assertIn(0, result.treated_unit_ids)
                self.assertIn(1, result.donor_unit_ids)
                self.assertGreaterEqual(result.realized_cost_share or 0.0, 0.2)

    def test_forced_units_meeting_the_target_are_the_whole_cost_arm(self) -> None:
        volume = _training_volume(_panel()).sort_values(ascending=False)
        forced = list(
            volume.index[: int((volume.cumsum() < 0.2 * volume.sum()).sum()) + 1]
        )
        for cost_arm in ("treated", "donor"):
            with self.subTest(cost_arm=cost_arm):
                result = design_study(
                    _config(
                        _panel(),
                        cost_arm=cost_arm,
                        **{f"forced_{cost_arm}_units": forced},
                    )
                )
                in_arm = (
                    result.treated_unit_ids
                    if cost_arm == "treated"
                    else result.donor_unit_ids
                )

                self.assertEqual(in_arm, tuple(sorted(forced)))

    def test_forced_cost_arm_units_override_the_guardrails_with_a_warning(
        self,
    ) -> None:
        volume = _training_volume(_panel())
        big = cast(int, volume.idxmax())
        cap = float(volume.max() / volume.sum())

        config = _config(_panel(), max_unit_share=cap, forced_treated_units=[big])
        call_line = sys._getframe().f_lineno + 2
        with self.assertWarnsRegex(SCMToolsWarning, "still apply") as overridden:
            result = design_study(config)
        self.assertEqual(overridden.filename, __file__)
        self.assertEqual(overridden.lineno, call_line)
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            design_study(_config(_panel(), forced_treated_units=[big]))

        self.assertIn(big, result.treated_unit_ids)
        self.assertNotIn(big, [e.unit_id for e in result.cost_arm_ineligible_units])
        self.assertFalse([w for w in caught if "still apply" in str(w.message)])

    def test_forced_lists_are_validated(self) -> None:
        cases: list[tuple[dict[str, Any], type[Exception], str]] = [
            ({"forced_treated_units": [1, 1]}, ValueError, "duplicate"),
            (
                {"forced_treated_units": [1], "forced_donor_units": [1]},
                ValueError,
                "only one of",
            ),
            (
                {"forced_donor_units": [2], "excluded_units": [2]},
                ValueError,
                "only one of",
            ),
            ({"forced_treated_units": "1"}, TypeError, "sequence of unit IDs"),
        ]
        for overrides, error, message in cases:
            with self.subTest(overrides=overrides):
                with self.assertRaisesRegex(error, message):
                    _config(_panel(), **overrides)
        with self.assertRaisesRegex(ValueError, "not in the panel"):
            design_study(_config(_panel(), forced_donor_units=[99]))

    def test_forced_units_report_infeasible_splits(self) -> None:
        panel = _panel(n_units=13)
        panel.loc[panel["unit"] == 12, "conversions"] = 0.0
        cases: list[tuple[dict[str, Any], str]] = [
            ({"forced_treated_units": list(range(12))}, "other arm empty"),
            ({"forced_donor_units": [12]}, "no positive training cost"),
            ({"forced_donor_units": list(range(1, 12))}, "below the target"),
        ]
        for overrides, message in cases:
            with self.subTest(overrides=overrides):
                result = design_study(
                    _config(panel, require_positive_cost=True, **overrides)
                )

                self.assertEqual(result.assignment_status, "infeasible")
                self.assertIn(message, result.assignment_reason or "")

    def test_forced_lists_enter_the_hash_and_provenance(self) -> None:
        base = design_study(_config(_panel()))
        donor = base.donor_unit_ids[0]

        forced = design_study(_config(_panel(), forced_donor_units=[donor]))

        self.assertEqual(forced.treated_unit_ids, base.treated_unit_ids)
        self.assertNotEqual(
            forced.provenance["assignment_hash"], base.provenance["assignment_hash"]
        )
        self.assertEqual(forced.provenance["forced_donor_units"], (donor,))


class DeterminismAndIsolationTest(TestCase):
    def test_row_order_does_not_change_the_result(self) -> None:
        panel = _panel()
        shuffled = panel.sample(frac=1.0, random_state=3).reset_index(drop=True)

        for cost_arm in ("treated", "donor"):
            with self.subTest(cost_arm=cost_arm):
                self.assertEqual(
                    design_study(_config(panel, cost_arm=cost_arm)).to_dict(),
                    design_study(_config(shuffled, cost_arm=cost_arm)).to_dict(),
                )

    def test_reserved_block_and_post_period_cannot_move_the_assignment(self) -> None:
        panel = _panel()
        reserved = (panel["ds"] > _END - pd.Timedelta(days=7)) & (panel["ds"] <= _END)
        post = panel["ds"] > _END
        altered_reserved = panel.assign(
            conversions=np.where(
                reserved, panel["conversions"] * 3 + 7, panel["conversions"]
            )
        )
        altered_post = panel.assign(
            conversions=np.where(post, panel["conversions"] * 5, panel["conversions"])
        )
        config = {
            "cost_arm": "donor",
            "estimator": "ASC",
            "inference": [Placebo(ci_method="clt")],
        }
        base = design_study(_config(panel, **config))

        moved_reserved = design_study(_config(altered_reserved, **config))
        moved_post = design_study(_config(altered_post, **config))

        self.assertEqual(moved_reserved.treated_unit_ids, base.treated_unit_ids)
        self.assertEqual(
            moved_reserved.provenance["assignment_hash"],
            base.provenance["assignment_hash"],
        )
        self.assertNotEqual(_fit_mde(moved_reserved).att, _fit_mde(base).att)
        self.assertEqual(moved_post.to_dict(), base.to_dict())


class DetectabilityTest(TestCase):
    def test_one_treated_unit_defaults_to_sc_with_placebo(self) -> None:
        result = design_study(_config(_panel(), cost_share=0.05, inference=None))

        detectability = result.detectability
        self.assertEqual(len(result.treated_unit_ids), 1)
        self.assertEqual(detectability.status, "estimated")
        self.assertEqual(detectability.estimator, "SC")
        self.assertEqual(_fit_mde(result).inference_method, "placebo")
        self.assertEqual(detectability.inference_default[0]["name"], "placebo")
        self.assertIs(result.specification["inference_default"], True)
        self.assertGreater(_fit_mde(result).average_mde or 0.0, 0.0)
        self.assertEqual(
            result.specification["inference"], list(detectability.inference_default)
        )

    def test_multi_unit_treated_arm_defaults_to_sdid_bootstrap(self) -> None:
        result = design_study(_config(_panel(), cost_arm="donor", inference=None))

        detectability = result.detectability
        self.assertGreater(len(result.treated_unit_ids), 1)
        self.assertEqual(detectability.status, "estimated")
        self.assertEqual(detectability.estimator, "SDID")
        self.assertEqual(_fit_mde(result).inference_method, "bootstrap")
        self.assertEqual(
            list(detectability.inference_default),
            [
                {
                    "name": "bootstrap",
                    "ci_method": "clt",
                    "iterations": 100,
                    "seed": 0,
                    "freeze_regularization": True,
                }
            ],
        )
        self.assertAlmostEqual(_fit_mde(result).alpha or 0.0, 0.05)

    def test_default_estimators_replace_the_per_count_defaults(self) -> None:
        for overrides, expected in (
            ({"cost_share": 0.05}, "ASC"),
            ({"cost_arm": "donor"}, "GSDID"),
        ):
            with self.subTest(expected):
                result = design_study(
                    _config(_panel(), default_estimators=("ASC", "GSDID"), **overrides)
                )

                self.assertEqual(result.detectability.estimator, expected)
                self.assertEqual(result.specification["estimator"], expected)

    def test_defaults_never_call_the_selector(self) -> None:
        with patch.object(
            estimator_selection,
            "select_estimator",
            side_effect=AssertionError("selected"),
        ) as selector:
            single = design_study(_config(_panel(), cost_share=0.05))
            several = design_study(_config(_panel(), cost_arm="donor"))

        selector.assert_not_called()
        self.assertEqual(len(single.treated_unit_ids), 1)
        self.assertGreater(len(several.treated_unit_ids), 1)
        for result, expected in ((single, "SC"), (several, "SDID")):
            with self.subTest(expected):
                self.assertIsNone(result.selection)
                self.assertEqual(result.specification["estimator"], expected)
                self.assertIsNone(result.specification["selection"])
                self.assertTrue(result.specification["estimator_default"])

    def test_explicit_overrides_are_used_and_recorded(self) -> None:
        bootstrap = Bootstrap(iterations=20, seed=7)
        result = design_study(
            _config(
                _panel(),
                cost_arm="donor",
                estimator="SDID_noTW",
                confidence_level=0.90,
                ci_tails="lower",
                target_power=0.9,
                inference=[bootstrap],
                effect_sizes=[1.0, 5.0],
                effect_scale="average",
            )
        )

        detectability = result.detectability
        self.assertEqual(detectability.status, "estimated")
        self.assertEqual(detectability.estimator, "SDID_noTW")
        self.assertAlmostEqual(_fit_mde(result).alpha or 0.0, 0.10)
        self.assertEqual(detectability.ci_tails, "lower")
        self.assertEqual(detectability.target_power, 0.9)
        self.assertEqual([e for e, _ in detectability.power_curve], [1.0, 5.0])
        self.assertIs(result.specification["inference_default"], False)
        saved = result.specification["inference"]
        self.assertEqual([inference_from_dict(s) for s in saved], [bootstrap])
        self.assertEqual(_fit_mde(result).inference_method, "bootstrap")
        self.assertEqual(detectability.inference_notices, ())

    def test_disabled_inference_keeps_the_assignment(self) -> None:
        result = design_study(_config(_panel(), inference=[]))

        self.assertEqual(result.assignment_status, "assigned")
        self.assertEqual(result.detectability.status, "inference_disabled")
        self.assertIsNone(result.detectability.mde)

    def test_sc_family_routes_several_treated_units_to_mean_and_keeps_sum(
        self,
    ) -> None:
        panel = _panel()
        mean = design_study(
            _config(panel, cost_arm="donor", estimator="SC", inference=None)
        )
        total = design_study(
            _config(panel, cost_arm="donor", estimator="ASC", aggregation_method="sum")
        )

        self.assertGreater(len(mean.treated_unit_ids), 1)
        self.assertEqual(mean.detectability.status, "estimated")
        self.assertEqual(mean.detectability.aggregation_method, "mean")
        self.assertEqual(mean.specification["aggregation_method"], "mean")
        self.assertEqual(total.specification["aggregation_method"], "sum")
        self.assertIs(mean.specification["aggregation_default"], True)
        self.assertIs(total.specification["aggregation_default"], False)

    def test_upper_tail_tests_a_negative_effect(self) -> None:
        result = design_study(
            _config(
                _panel(),
                ci_tails="upper",
                inference=None,
                effect_sizes=[-5.0, 0.0],
                effect_scale="average",
            )
        )

        detectability = result.detectability
        self.assertEqual(detectability.status, "estimated")
        self.assertEqual(detectability.ci_tails, "upper")
        self.assertGreater(_fit_mde(result).average_mde or 0.0, 0.0)
        power = dict(detectability.power_curve)
        self.assertGreater(power[-5.0], power[0.0])


class DesignDiagnosticsTest(TestCase):
    def test_the_mde_fit_reports_weights_and_training_fit(self) -> None:
        panel = _panel()
        for overrides in ({"cost_share": 0.05}, {"cost_arm": "donor"}):
            with self.subTest(**overrides):
                with patch.object(
                    design_module,
                    "_fit_diagnostics",
                    wraps=design_module._fit_diagnostics,
                ) as diagnostics:
                    result = design_study(_config(panel, inference=None, **overrides))
                found = result.detectability
                path = diagnostics.call_args.args[0].result().effect_path
                baseline = path[path["post"].astype(bool)]["predicted"].mean()
                units = [unit for unit, _ in found.unit_weights]
                weights = [weight for _, weight in found.unit_weights]

                self.assertEqual(found.status, "estimated")
                self.assertTrue(units)
                self.assertEqual(units, sorted(units))
                self.assertLessEqual(set(units), set(result.donor_unit_ids))
                self.assertAlmostEqual(sum(weights), 1.0, places=6)
                assert found.pre_period_rmse is not None
                assert found.pre_period_relative_rmse is not None
                self.assertGreater(found.pre_period_rmse, 0.0)
                self.assertAlmostEqual(
                    found.pre_period_relative_rmse, found.pre_period_rmse / baseline
                )

    def test_the_diagnostics_change_neither_the_picks_nor_the_mde(self) -> None:
        config = _config(_panel(), cost_arm="donor", inference=None)
        with patch.object(design_module, "_fit_diagnostics", return_value={}):
            without = design_study(config)
        with_diagnostics = design_study(config)

        self.assertEqual(with_diagnostics.treated_unit_ids, without.treated_unit_ids)
        for name in ("average_mde", "relative_mde", "relative_se", "att"):
            self.assertEqual(
                getattr(_fit_mde(with_diagnostics), name),
                getattr(_fit_mde(without), name),
                name,
            )
        self.assertIsNone(without.detectability.pre_period_rmse)

    def test_training_fit_and_weights_are_read_off_the_fit(self) -> None:
        model = MagicMock()
        model.result.return_value.weights = pd.DataFrame(
            {
                "axis": ["unit", "unit", "unit", "time"],
                "key": ["x_b", "x_a", "INTERCEPT", "2025-01-01"],
                "weight": [0.3, 0.7, 5.0, 0.5],
            }
        )
        model.result.return_value.effect_path = pd.DataFrame(
            {
                "series": ["t"] * 4,
                "observed": [1.0, 2.0, 3.0, 9.0],
                "predicted": [1.0, 2.0, 4.0, 1.0],
                "post": [False, False, False, True],
            }
        )

        diagnostics = design_module._fit_diagnostics(model, ["a", "b"])

        self.assertEqual(diagnostics["unit_weights"], (("a", 0.7), ("b", 0.3)))
        self.assertAlmostEqual(diagnostics["pre_period_rmse"], (1 / 3) ** 0.5)
        # The counterfactual's mean over the one test period is 1.
        self.assertAlmostEqual(diagnostics["pre_period_relative_rmse"], (1 / 3) ** 0.5)

    def test_a_non_positive_baseline_has_no_relative_rmse(self) -> None:
        model = MagicMock()
        model.result.return_value.weights = pd.DataFrame(
            columns=["axis", "key", "weight"]
        )
        model.result.return_value.effect_path = pd.DataFrame(
            {
                "series": ["t"] * 2,
                "observed": [2.0, 3.0],
                "predicted": [1.0, -1.0],
                "post": [False, True],
            }
        )

        with warnings.catch_warnings():
            warnings.simplefilter("error", RuntimeWarning)
            diagnostics = design_module._fit_diagnostics(model, [])

        self.assertEqual(diagnostics["pre_period_rmse"], 1.0)
        self.assertIsNone(diagnostics["pre_period_relative_rmse"])
        self.assertEqual(diagnostics["unit_weights"], ())

    def test_no_fit_leaves_the_diagnostics_empty_and_json_carries_them(self) -> None:
        disabled = design_study(_config(_panel(), inference=[])).detectability
        fitted = design_study(_config(_panel(), inference=None))
        record = json.loads(fitted.to_json())["detectability"]

        self.assertIsNone(disabled.pre_period_rmse)
        self.assertIsNone(disabled.pre_period_relative_rmse)
        self.assertEqual(disabled.unit_weights, ())
        self.assertEqual(
            record["pre_period_rmse"], fitted.detectability.pre_period_rmse
        )
        self.assertEqual(
            [tuple(pair) for pair in record["unit_weights"]],
            list(fitted.detectability.unit_weights),
        )


def _mde(**fields: Any) -> MdeResult:
    defaults: dict[str, Any] = {
        "status": "fitted",
        "att": 1.0,
        "relative_att": 0.01,
        "relative_se": 0.02,
        "average_se": 2.0,
        "degrees_of_freedom": 8,
        "alpha": 0.05,
        "inference_method": "placebo",
        "ci_method": "clt",
        "ci_tails": "two",
        "estimator": "ASCModel",
        "relative_mde": 0.06,
        "average_mde": 6.0,
        "power": 0.8,
    }
    defaults.update(fields)
    return MdeResult(**defaults)


_TABLE_COLUMNS = [
    "test_periods",
    "relative_mde",
    "relative_mde_lower",
    "relative_mde_upper",
    "mde_windows_used",
    "status",
    "reason",
    "target_power",
    "ci_tails",
    "confidence_level",
]


def _lengths_table(result: DesignResult) -> pd.DataFrame:
    table = result.mde_by_test_periods
    assert table is not None
    return table


class MdeTestPeriodsTest(TestCase):
    def _config(self, **overrides: Any) -> DesignConfig:
        # The whole 50-day panel: 30 training days and a 14-day test window.
        kwargs: dict[str, Any] = {
            "cost_arm": "donor",
            "inference": None,
            "evaluation_end_ds": None,
            "test_periods": 14,
        }
        kwargs.update(overrides)
        return _config(_panel(), **kwargs)

    def test_one_assignment_is_refit_at_each_shorter_length(self) -> None:
        with (
            patch.object(
                design_module, "_detectability", wraps=design_module._detectability
            ) as detect,
            warnings.catch_warnings(record=True) as caught,
        ):
            warnings.simplefilter("always")
            config = self._config(mde_test_periods=[7, 14, 3], mde_windows=4)
            result = design_study(config)
        table = _lengths_table(result)
        notes = [
            str(w.message) for w in caught if "MDE by test length" in str(w.message)
        ]

        self.assertEqual(list(table.columns), _TABLE_COLUMNS)
        self.assertEqual(list(table["test_periods"]), [7, 14, 3])
        self.assertEqual(list(table["status"]), ["estimated"] * 3)
        self.assertEqual(
            table[["target_power", "ci_tails", "confidence_level"]]
            .drop_duplicates()
            .values.tolist(),
            [[config.target_power, config.ci_tails, config.confidence_level]],
        )
        self.assertEqual(
            table.loc[1, "relative_mde"], result.detectability.relative_mde
        )
        self.assertGreater(table.loc[0, "relative_mde"], 0.0)
        for call in detect.call_args_list:
            self.assertEqual(tuple(call.args[3]), result.treated_unit_ids)
            self.assertEqual(tuple(call.args[4]), result.donor_unit_ids)
        # The design's own fit, then 7 and 3; 14 reuses the design's MDE.
        windows = [len(call.args[2]) for call in detect.call_args_list]
        self.assertEqual(windows, [44, 37, 33])
        # 14 days fit one window, so 7 and 3 use one too.
        self.assertEqual(list(table["mde_windows_used"]), [1, 1, 1])
        self.assertEqual(len(notes), 1)
        self.assertIn("every length uses one instead of 4", notes[0])
        prefix = f"{_PACKAGE_TAG}: "
        self.assertTrue(notes[0].startswith(prefix))
        self.assertIn(notes[0].removeprefix(prefix), result.validity_warnings)

    def test_the_table_is_serialized(self) -> None:
        result = design_study(self._config(mde_test_periods=[7]))
        [row] = result.to_dict()["mde_by_test_periods"]

        self.assertEqual(list(row), _TABLE_COLUMNS)
        self.assertEqual(row["test_periods"], 7)
        self.assertEqual(row["mde_windows_used"], 1)
        json.loads(result.to_json())

    def test_a_length_above_the_design_window_is_rejected(self) -> None:
        with self.assertRaisesRegex(
            ValueError, r"test length 15 exceeds `test_periods` \(14\); set"
        ):
            self._config(mde_test_periods=[7, 15])

    def test_an_assignment_that_is_not_ok_fills_every_row(self) -> None:
        result = design_study(self._config(cost_share=0.99, mde_test_periods=[7, 14]))
        table = _lengths_table(result)

        self.assertEqual(list(table["status"]), ["infeasible", "infeasible"])
        self.assertTrue(table["relative_mde"].isna().all())
        self.assertIn("other arm", table.loc[0, "reason"])

    def test_disabled_inference_and_a_rejected_relative_scale_are_rows(self) -> None:
        disabled = _lengths_table(
            design_study(self._config(inference=[], mde_test_periods=[7]))
        )
        rejected = _lengths_table(
            design_study(self._config(min_relative_se=1.0, mde_test_periods=[7]))
        )

        self.assertEqual(disabled.loc[0, "status"], "inference_disabled")
        self.assertEqual(rejected.loc[0, "status"], "rejected")
        self.assertRegex(
            rejected.loc[0, "reason"],
            r"^relative SE 0\.0*[1-9]\d{0,3} is below the floor 1$",
        )
        self.assertTrue(rejected["relative_mde"].isna().all())

    def test_lengths_are_validated_and_none_or_empty_skips_the_table(self) -> None:
        malformed: list[Any] = [[7, 0], [7.0], [True], "7", [7, 3, 7]]
        for lengths in malformed:
            with self.subTest(lengths=lengths):
                with self.assertRaisesRegex(
                    (TypeError, ValueError), "mde_test_periods"
                ):
                    self._config(mde_test_periods=lengths)
        for lengths in (None, []):
            with self.subTest(lengths=lengths):
                result = design_study(self._config(mde_test_periods=lengths))
                self.assertIsNone(result.mde_by_test_periods)
                self.assertIsNone(result.to_dict()["mde_by_test_periods"])


class MdeWindowsTest(TestCase):
    """The design MDE from past windows of `test_periods`."""

    def _config(self, n_days: int = 80, **overrides: Any) -> DesignConfig:
        # The panel's last day ends window 1; 80 days hold 30 training days and
        # four 7-day windows.
        kwargs: dict[str, Any] = {
            "inference": None,
            "evaluation_end_ds": None,
            "mde_windows": 4,
        }
        kwargs.update(overrides)
        return _config(_panel(n_days=n_days), **kwargs)

    def _window_mdes(
        self, config: DesignConfig, result: DesignResult, windows: int
    ) -> list[MdeResult]:
        """Each window's MDE fit, newest first, refitted here from the public
        panel with the result's arms, estimator and the design's inference."""
        found = result.detectability
        frame = config.panel.rename(columns={"ds": "date", "conversions": "y"})
        dates = pd.DatetimeIndex(sorted(frame["date"].unique()))
        training, test = config.training_periods, config.test_periods
        fits = []
        for back in range(windows):
            stop = len(dates) - back * test
            span = dates[stop - training - test : stop]
            study = design_module._study(
                config,
                frame[frame["date"].isin(span)],
                result.treated_unit_ids,
                result.donor_unit_ids,
                span[training],
                found.aggregation_method,
            )
            model = build_model(
                cast(Any, found.estimator),
                inference=config.inference,
                confidence_level=config.confidence_level,
                ci_tails=config.ci_tails,
                diagnostics=False,
            )
            analysis = analyze_power(
                study, model_factory=lambda model=model: cast(Any, model)
            )
            fits.append(analysis.mde(power=config.target_power))
        return fits

    def _expected(
        self,
        windows: list[MdeResult],
        ci_tails: str = "two",
        v: float = 0.0,
        relative: bool = True,
    ) -> tuple[float, float, float]:
        """`(multi-window MDE, c x SEbar, S)` on one scale, solving
        `d - z x S = c x sqrt(SEbar^2 + v x d^2)` by hand."""
        first = windows[0]
        if relative:
            ses = [cast(float, w.relative_se) for w in windows]
            estimates = [cast(float, w.relative_att) for w in windows]
        else:
            ses = [cast(float, w.average_se) for w in windows]
            estimates = [cast(float, w.att) for w in windows]
        mean_se = sum(ses) / len(ses)
        rms = math.sqrt(sum(e * e for e in estimates) / len(estimates))
        critical = _critical_value(
            cast(float, first.alpha), first.degrees_of_freedom, cast(Any, ci_tails)
        )
        spread = max(mean_se, rms)
        z = NormalDist().inv_cdf(0.8)
        a = 1 - critical**2 * v
        mde = (
            z * spread + critical * math.sqrt(v * (z * spread) ** 2 + a * mean_se**2)
        ) / a
        return mde, critical * mean_se, spread

    def test_one_window_is_the_one_fit_mde_bit_for_bit(self) -> None:
        with (
            warnings.catch_warnings(),
            patch.object(
                design_module, "analyze_power", wraps=design_module.analyze_power
            ) as power,
            patch.object(design_module, "_se_growth") as growth,
        ):
            warnings.simplefilter("error", SCMToolsWarning)
            result = design_study(
                self._config(mde_windows=1, cost_share=0.05, cost_arm="donor")
            )
        mde = _fit_mde(result)
        delta = mde_from_se(
            1.0,
            alpha=cast(float, mde.alpha),
            power=0.8,
            degrees_of_freedom=mde.degrees_of_freedom,
        )

        self.assertEqual(result.detectability.mde_windows_used, 1)
        self.assertEqual(mde.relative_mde, delta * cast(float, mde.relative_se))
        self.assertEqual(mde.average_mde, delta * cast(float, mde.average_se))
        self.assertEqual(result.detectability.relative_mde, mde.relative_mde)
        self.assertEqual(power.call_count, 1)
        growth.assert_not_called()

    def test_a_count_that_is_not_a_positive_int_is_rejected(self) -> None:
        malformed: list[Any] = [0, -1, True, 3.0]
        for windows in malformed:
            with self.subTest(windows=windows):
                with self.assertRaisesRegex(ValueError, "`mde_windows` must be a"):
                    self._config(mde_windows=windows)

    def test_power_matches_the_mde_its_direction_and_the_curve(self) -> None:
        cases = [(w, t) for w in (1, 4) for t in ("two", "lower", "upper")]
        for windows, ci_tails in cases:
            with self.subTest(windows=windows, ci_tails=ci_tails):
                config = self._config(
                    mde_windows=windows,
                    cost_share=0.05,
                    ci_tails=ci_tails,
                    effect_sizes=[0.0, 0.05],
                    effect_scale="relative",
                )
                result = design_study(config)
                found = result.detectability
                sign = -1.0 if ci_tails == "upper" else 1.0
                mdes = {
                    "relative": cast(float, found.relative_mde),
                    "average": cast(float, _fit_mde(result).average_mde),
                }
                effects = [sign * 0.05, 0.0, -sign * 0.05]
                if ci_tails == "two":
                    effects.pop()
                powers = [p for _, p in found.power(effects, "relative")]

                self.assertEqual(found.mde_windows_used, windows)
                self.assertEqual(found.relative_status, "available")
                self.assertEqual(len(found.mde_window_terms), 2)
                for scale, mde in mdes.items():
                    [(_, power)] = found.power([sign * mde], cast(Any, scale))
                    self.assertAlmostEqual(power, config.target_power)
                self.assertGreater(powers[0], powers[1])
                if ci_tails != "two":
                    self.assertLess(powers[2], powers[1])
                self.assertEqual(
                    found.power_curve,
                    found.power(
                        cast(Any, config.effect_sizes), cast(Any, config.effect_scale)
                    ),
                )

    def test_two_sided_power_rises_with_the_effect_from_its_tail_at_zero(
        self,
    ) -> None:
        for windows in (1, 4):
            with self.subTest(windows=windows):
                found = design_study(
                    self._config(mde_windows=windows, cost_share=0.05)
                ).detectability
                mde = found.mde
                assert mde is not None
                magnitudes = [0.0, 0.01, 0.02, 0.05, 0.1, 0.2]
                rising = [p for _, p in found.power(magnitudes, "relative")]
                if windows == 1:
                    critical = _critical_value(
                        cast(float, mde.alpha), mde.degrees_of_freedom, "two"
                    )
                else:
                    terms = {t[0]: t[1:] for t in found.mde_window_terms}
                    mean_se, rms, _, _ = terms["relative"]
                    cutoff = _critical_value(
                        cast(float, mde.alpha), mde.degrees_of_freedom, "two"
                    )
                    critical = cutoff * mean_se / max(mean_se, rms)

                self.assertEqual(rising, sorted(rising))
                self.assertLess(rising[0], rising[-1])
                # One tail at zero: at most alpha / 2 at the test's cutoff, which
                # loud windows (RMS above the SE) lower to threshold / spread.
                self.assertAlmostEqual(rising[0], NormalDist().cdf(-critical))
                if windows == 1:
                    self.assertLess(rising[0], cast(float, mde.alpha) / 2)

    def test_the_mde_matches_a_hand_computation_on_the_mean_se(self) -> None:
        for windows, ci_tails in ((2, "two"), (4, "two"), (4, "lower")):
            with self.subTest(windows=windows, ci_tails=ci_tails):
                config = self._config(
                    mde_windows=windows,
                    cost_share=0.05,
                    ci_tails=ci_tails,
                    effect_sizes=[0.05],
                    effect_scale="relative",
                )
                result = design_study(config)
                found = result.detectability
                mde = _fit_mde(result)
                fits = self._window_mdes(config, result, windows)
                expected, threshold, spread = self._expected(fits, ci_tails)
                level, _, _ = self._expected(fits, ci_tails, relative=False)

                self.assertEqual(found.estimator, "SC")
                self.assertEqual(found.mde_windows_used, windows)
                self.assertEqual(mde.relative_se, fits[0].relative_se)
                self.assertAlmostEqual(cast(float, mde.relative_mde), expected)
                self.assertAlmostEqual(cast(float, mde.average_mde), level)
                self.assertEqual(found.relative_mde, mde.relative_mde)
                self.assertAlmostEqual(
                    found.power_curve[0][1],
                    NormalDist().cdf((0.05 - threshold) / spread),
                )

    def test_the_spread_is_the_larger_of_the_mean_se_and_the_windows_error(
        self,
    ) -> None:
        config = self._config(mde_windows=4, cost_share=0.05)
        one_fit = _fit_mde(design_study(replace(config, mde_windows=1)))
        relative_se = cast(float, one_fit.relative_se)
        critical = _critical_value(
            cast(float, one_fit.alpha), one_fit.degrees_of_freedom, "two"
        )
        z_power = NormalDist().inv_cdf(0.8)
        # Past windows with window 1's SE: quiet ones leave the RMS below the
        # SE, loud ones push it above.
        for scale, rms_wins in ((0.0, False), (10.0, True)):
            with self.subTest(scale=scale):
                past_effect = scale * relative_se
                past = replace(
                    one_fit,
                    att=scale * cast(float, one_fit.average_se),
                    relative_att=past_effect,
                )
                with patch.object(
                    design_module, "_past_window_mdes", return_value=([past] * 3, None)
                ):
                    mde = _fit_mde(design_study(config))
                first_effect = cast(float, one_fit.relative_att)
                relative_rms = math.sqrt((first_effect**2 + 3 * past_effect**2) / 4)

                self.assertEqual(relative_rms > relative_se, rms_wins)
                self.assertAlmostEqual(
                    cast(float, mde.relative_mde),
                    critical * relative_se + z_power * max(relative_se, relative_rms),
                )
                # Both paths count one tail, so quiet windows give the one-fit MDE.
                if rms_wins:
                    self.assertGreater(
                        cast(float, mde.relative_mde), cast(float, one_fit.relative_mde)
                    )
                else:
                    self.assertAlmostEqual(
                        cast(float, mde.relative_mde), cast(float, one_fit.relative_mde)
                    )

    def test_the_se_grows_only_for_several_native_series_without_a_placebo(
        self,
    ) -> None:
        placebo = [Placebo()]
        cases: list[tuple[dict[str, Any], bool]] = [
            ({"estimator": "SDID", "inference": placebo}, False),
            ({"estimator": "ASC", "inference": [Jackknife()]}, False),
            ({"estimator": "SDID", "inference": [Jackknife()]}, True),
        ]
        for overrides, grows in cases:
            with self.subTest(**{k: str(v) for k, v in overrides.items()}):
                with patch.object(
                    design_module, "analyze_power", wraps=design_module.analyze_power
                ) as power:
                    result = design_study(
                        self._config(cost_arm="donor", cost_share=0.5, **overrides)
                    )
                found = result.detectability
                v = {t[0]: t[3] for t in found.mde_window_terms}

                self.assertEqual(found.mde_windows_used, 4)
                self.assertGreater(len(result.treated_unit_ids), 1)
                # Window 1 and the three past windows each run inference once.
                self.assertEqual(power.call_count, 4)
                self.assertEqual(v["average"], v["relative"])
                self.assertEqual(v["average"] > 0, grows)

    def test_v_is_the_population_cv_squared_over_the_treated_series(self) -> None:
        config = self._config(
            cost_arm="donor", cost_share=0.5, estimator="SDID", inference=[Jackknife()]
        )
        result = design_study(config)
        found = result.detectability
        frame = config.panel
        dates = sorted(frame["ds"].unique())
        training = dates[-(config.training_periods + config.test_periods) : -7]
        levels = (
            frame[
                frame["unit"].isin(result.treated_unit_ids) & frame["ds"].isin(training)
            ]
            .groupby("unit")["conversions"]
            .mean()
        )
        n = len(result.treated_unit_ids)
        expected_v = (levels.std(ddof=0) / levels.mean()) ** 2 / n
        fits = self._window_mdes(config, result, 4)
        expected, _, _ = self._expected(fits, v=expected_v)

        self.assertGreater(expected_v, 0)
        self.assertAlmostEqual(found.mde_window_terms[0][3], expected_v)
        self.assertAlmostEqual(cast(float, _fit_mde(result).relative_mde), expected)
        mdes = {
            "relative": cast(float, found.relative_mde),
            "average": cast(float, _fit_mde(result).average_mde),
        }
        for scale, mde in mdes.items():
            [(_, at_mde)] = found.power([mde], cast(Any, scale))
            self.assertAlmostEqual(at_mde, config.target_power)

    def test_the_spread_ignores_how_the_window_ses_vary(self) -> None:
        config = self._config(mde_windows=4, cost_share=0.05)
        one_fit = _fit_mde(design_study(replace(config, mde_windows=1)))
        se = cast(float, one_fit.relative_se)
        past = [
            replace(one_fit, relative_se=se * k, relative_att=0.0) for k in (2, 3, 4)
        ]
        with patch.object(
            design_module, "_past_window_mdes", return_value=(past, None)
        ):
            found = design_study(config).detectability
        rms = abs(cast(float, one_fit.relative_att)) / 2
        _, mean_se, window_rms, _, _ = found.mde_window_terms[1]

        self.assertAlmostEqual(mean_se, 2.5 * se)
        self.assertAlmostEqual(window_rms, rms)

    def test_few_treated_units_warn_only_when_the_se_grows(self) -> None:
        # Moving the threshold around the design's own treated count covers
        # n < threshold and n >= threshold on one assignment.
        jackknife = {"estimator": "SDID", "inference": [Jackknife()]}
        cases: list[tuple[dict[str, Any], int, bool]] = [
            (jackknife, 100, True),
            (jackknife, 1, False),
            ({"estimator": "SDID", "inference": [Placebo()]}, 100, False),
            ({"estimator": "ASC", "inference": [Jackknife()]}, 100, False),
        ]
        for overrides, threshold, warns in cases:
            with self.subTest(estimator=overrides["estimator"], threshold=threshold):
                with (
                    patch.object(design_module, "_MIN_TREATED_SERIES", threshold),
                    warnings.catch_warnings(record=True) as caught,
                ):
                    warnings.simplefilter("always")
                    result = design_study(
                        self._config(cost_arm="donor", cost_share=0.5, **overrides)
                    )
                n = len(result.treated_unit_ids)
                expected = (
                    f"only {n} treated units: with fewer than {threshold}, the "
                    "multi-window MDE or its power curve may be optimistic."
                )

                self.assertGreater(n, 1)
                self.assertEqual(expected in result.validity_warnings, warns)
                tagged = f"{_PACKAGE_TAG}: {expected}"
                self.assertEqual(any(str(w.message) == tagged for w in caught), warns)

    def test_an_unreachable_target_reports_the_peak_and_keeps_the_curve(
        self,
    ) -> None:
        config = self._config(
            cost_arm="donor",
            cost_share=0.5,
            estimator="SDID",
            inference=[Jackknife()],
            effect_sizes=[0.05, 0.5],
            effect_scale="relative",
        )
        with patch.object(design_module, "_se_growth", return_value=1.0):
            result = design_study(config)
        found = result.detectability
        peaks = {scale: (effect, power) for scale, effect, power in found.mde_peak}
        _, mean_se, _, v, _ = found.mde_window_terms[1]
        mde = cast(MdeResult, found.mde)
        critical = _critical_value(
            cast(float, mde.alpha), mde.degrees_of_freedom, "two"
        )
        effect, power = peaks["relative"]
        nearby = [effect * 0.9, effect, effect * 1.1]
        curve = [p for _, p in found.power(nearby, "relative")]

        self.assertEqual(found.status, "unreachable")
        self.assertIn("power peaks at", cast(str, found.reason))
        self.assertIsNone(found.relative_mde)
        self.assertIsNone(_fit_mde(result).average_mde)
        self.assertAlmostEqual(effect, mean_se / math.sqrt(v * (critical**2 * v - 1)))
        self.assertAlmostEqual(curve[1], power)
        self.assertEqual(max(curve), curve[1])
        self.assertLess(power, 0.5)
        self.assertEqual(len(found.power_curve), 2)
        record = json.loads(result.to_json())["detectability"]
        self.assertEqual(record["status"], "unreachable")
        self.assertEqual(len(record["mde_peak"]), 2)

    def test_the_boundary_has_no_finite_peak(self) -> None:
        mde, peak = design_module._mde_or_peak(1.0, 0.25, 1.0, 2.0, 0.84)
        self.assertIsNone(mde)
        self.assertEqual(peak, (math.inf, 0.5))

    def test_a_short_history_uses_fewer_windows_or_one_fit_and_warns(self) -> None:
        cases = [
            (
                55,
                3,
                "holds 3 of the 4 MDE windows (58 periods needed, 55 available); "
                "the MDE uses 3.",
            ),
            (
                50,
                2,
                "holds 2 of the 4 MDE windows (58 periods needed, 50 available); "
                "the MDE uses 2.",
            ),
            (
                40,
                1,
                "holds 1 of the 4 MDE windows (58 periods needed, 40 available); "
                "the MDE falls back to the one-fit MDE.",
            ),
        ]
        for n_days, used, message in cases:
            with self.subTest(n_days=n_days):
                with self.assertWarnsRegex(SCMToolsWarning, "MDE windows"):
                    result = design_study(self._config(n_days, cost_share=0.05))

                self.assertEqual(result.detectability.mde_windows_used, used)
                self.assertTrue(
                    any(message in text for text in result.validity_warnings)
                )

    def test_every_length_uses_the_windows_the_longest_affords(self) -> None:
        # 55 days hold three 7-day windows after 30 training days, but all four
        # 3-day windows; both lengths use three.
        config = self._config(55, cost_share=0.05, mde_test_periods=[7, 3])
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            result = design_study(config)
        table = _lengths_table(result)
        short = replace(config, test_periods=3, mde_test_periods=None)
        expected, _, _ = self._expected(self._window_mdes(short, result, 3))
        messages = [
            str(w.message) for w in caught if issubclass(w.category, SCMToolsWarning)
        ]

        self.assertEqual(list(table["status"]), ["estimated", "estimated"])
        self.assertEqual(list(table["mde_windows_used"]), [3, 3])
        self.assertEqual(
            table.loc[0, "relative_mde"], result.detectability.relative_mde
        )
        self.assertAlmostEqual(table.loc[1, "relative_mde"], expected)
        # Only the design's own short history warns.
        self.assertEqual(len(messages), 1)
        self.assertIn("the MDE uses 3", messages[0])

    def test_a_failed_or_non_finite_past_window_falls_back_and_warns(self) -> None:
        config = self._config(cost_share=0.05)
        one_fit = _fit_mde(design_study(replace(config, mde_windows=1)))
        no_se = MdeResult(status="inference_unavailable", error="no engine", power=0.8)
        cases: list[tuple[str, int, Any, str]] = [
            ("non-finite estimate", 2, lambda m: replace(m, att=math.nan), "att"),
            ("failed inference", 1, lambda m: no_se, "inference_unavailable"),
        ]

        def corrupting(corrupt: Any, used: int) -> Any:
            calls: list[int] = []

            def wrap(real: Any) -> Any:
                def fit(rows: pd.DataFrame, start: pd.Timestamp) -> MdeResult:
                    calls.append(1)
                    mde = real(rows, start)
                    # Window `used + 1` is the `used`-th past-window fit.
                    return corrupt(mde) if len(calls) == used else mde

                return fit

            return wrap

        for label, used, corrupt, named in cases:
            with (
                self.subTest(label),
                _wrap_window_fits(corrupting(corrupt, used)),
                self.assertWarnsRegex(SCMToolsWarning, f"MDE window {used + 1} failed"),
            ):
                result = design_study(config)
            mde = _fit_mde(result)

            self.assertEqual(result.assignment_status, "assigned")
            self.assertEqual(result.detectability.mde_windows_used, used)
            self.assertTrue(any(named in text for text in result.validity_warnings))
            if used == 1:
                self.assertEqual(mde.relative_mde, one_fit.relative_mde)
            else:
                fits = self._window_mdes(config, result, 2)
                expected, _, _ = self._expected(fits)
                self.assertAlmostEqual(cast(float, mde.relative_mde), expected)
                self.assertTrue(math.isfinite(cast(float, mde.average_mde)))

    def test_a_raising_fit_fails_its_window_but_construction_errors_raise(
        self,
    ) -> None:
        config = self._config(cost_share=0.05)
        real_fit = SCModel.fit
        fits: list[int] = []

        def fit(self: SCModel, *args: Any, **kwargs: Any) -> Any:
            fits.append(1)
            if len(fits) == 3:
                raise np.linalg.LinAlgError("singular")
            return real_fit(self, *args, **kwargs)

        with (
            patch.object(SCModel, "fit", autospec=True, side_effect=fit),
            self.assertWarnsRegex(SCMToolsWarning, "MDE window 3 failed"),
        ):
            result = design_study(config)

        self.assertEqual(result.detectability.mde_windows_used, 2)
        self.assertTrue(
            any(
                "fit_failed: LinAlgError: singular" in text
                for text in result.validity_warnings
            )
        )

        real_study = design_module._study
        studies: list[int] = []

        def study(*args: Any, **kwargs: Any) -> Any:
            studies.append(1)
            if len(studies) == 2:
                raise ValueError("bad window panel")
            return real_study(*args, **kwargs)

        with (
            patch.object(design_module, "_study", study),
            self.assertRaisesRegex(ValueError, "bad window panel"),
        ):
            design_study(config)

    def test_a_zero_filled_past_window_is_used_whole(self) -> None:
        panel = _panel(n_days=80)
        # Window 4 alone covers days 22-58; drop three of its days for unit 0.
        gap = pd.date_range(_START, periods=80)[23:26]
        holed = panel[~((panel["unit"] == 0) & panel["ds"].isin(gap))]
        rows_seen: list[pd.DataFrame] = []

        def wrap(real: Any) -> Any:
            def fit(rows: pd.DataFrame, start: pd.Timestamp) -> MdeResult:
                rows_seen.append(rows)
                return real(rows, start)

            return fit

        kwargs: dict[str, Any] = {
            "inference": None,
            "evaluation_end_ds": None,
            "mde_windows": 4,
            "cost_share": 0.05,
        }
        with _wrap_window_fits(wrap):
            filled = design_study(_config(holed, zero_fill=True, **kwargs))
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", SCMToolsWarning)
            unfilled = design_study(_config(holed, **kwargs))
        window_4 = rows_seen[2]
        units = {*filled.treated_unit_ids, *filled.donor_unit_ids}
        gap_rows = window_4[(window_4["unit"] == 0) & window_4["date"].isin(gap)]

        self.assertEqual(filled.detectability.mde_windows_used, 4)
        self.assertEqual(unfilled.detectability.mde_windows_used, 3)
        self.assertEqual(len(window_4), len(window_4["unit"].unique()) * 37)
        self.assertLessEqual(set(window_4["unit"]), units)
        self.assertEqual(list(gap_rows["y"]), [0.0, 0.0, 0.0])

    def test_the_window_count_is_in_the_provenance(self) -> None:
        result = design_study(self._config(n_days=80, mde_windows=3))

        self.assertEqual(result.provenance["mde_windows"], 3)


class DetectabilityOutcomeTest(TestCase):
    def _run(self, mde: MdeResult, **overrides: Any) -> DesignResult:
        analysis = MagicMock()
        analysis.mde.return_value = mde

        def evaluate(study: StudyConfig, *, model_factory: Any) -> MagicMock:
            model_factory()
            return analysis

        # The mocked analysis fits no model to read diagnostics from.
        with (
            patch.object(design_module, "analyze_power", side_effect=evaluate),
            patch.object(design_module, "_fit_diagnostics", return_value={}),
        ):
            return design_study(
                _config(_panel(), cost_share=0.05, inference=None, **overrides)
            )

    def test_failed_fit_or_inference_preserves_the_assignment(self) -> None:
        for status in ("fit_failed", "no_standard_error", "inference_unavailable"):
            with self.subTest(status=status):
                result = self._run(MdeResult(status=status, error="boom"))
                self.assertEqual(result.assignment_status, "assigned")
                self.assertTrue(result.treated_unit_ids)
                self.assertEqual(result.detectability.status, status)
                self.assertEqual(result.detectability.reason, "boom")

    def test_guards_reject_only_the_relative_scale_at_exact_thresholds(self) -> None:
        cases: list[tuple[dict[str, Any], str]] = [
            ({"relative_se": 1e-6}, "available"),
            ({"relative_se": 0.99e-6}, "rejected"),
            ({"relative_att": 0.4999}, "available"),
            ({"relative_att": 0.5}, "rejected"),
            ({"relative_att": -0.5}, "rejected"),
            ({"relative_mde": None, "relative_se": None}, "unavailable"),
        ]
        guards = {"min_relative_se": 1e-6, "max_abs_relative_effect": 0.5}
        for fields, expected in cases:
            with self.subTest(fields=fields):
                result = self._run(_mde(**fields), **guards)
                detectability = result.detectability
                self.assertEqual(result.assignment_status, "assigned")
                self.assertEqual(detectability.status, "estimated")
                self.assertEqual(detectability.relative_status, expected)
                self.assertEqual(_fit_mde(result).average_mde, 6.0)
                if expected != "available":
                    self.assertIsNone(detectability.relative_mde)

    def test_unset_guards_reject_nothing_but_a_non_finite_effect(self) -> None:
        cases: list[tuple[dict[str, Any], str]] = [
            ({"relative_se": 1e-9}, "available"),
            ({"relative_att": 0.9}, "available"),
            ({"relative_att": float("inf")}, "rejected"),
        ]
        for fields, expected in cases:
            with self.subTest(fields=fields):
                result = self._run(_mde(**fields))
                self.assertEqual(result.detectability.relative_status, expected)

    def test_json_has_no_nonfinite_numbers(self) -> None:
        result = self._run(_mde(relative_att=float("nan")))

        payload = json.loads(result.to_json())
        self.assertEqual(result.detectability.relative_status, "rejected")
        self.assertIsNone(payload["detectability"]["mde"]["relative_att"])

    def test_json_marks_unbounded_apart_from_unavailable(self) -> None:
        result = replace(self._run(_mde()), excluded_cost=float("inf"))

        payload = json.loads(result.to_json())
        self.assertEqual(payload["excluded_cost"], "Infinity")
        self.assertEqual(
            payload["schema_version"], design_module.DESIGN_RESULT_SCHEMA_VERSION
        )
        self.assertEqual(
            payload["specification"]["schema_version"],
            design_module.SPECIFICATION_SCHEMA_VERSION,
        )


class DeclarationRoundTripTest(TestCase):
    def test_saved_specification_refits_the_collected_study(self) -> None:
        panel = _panel()
        result = design_study(
            _config(
                panel,
                cost_arm="donor",
                confidence_level=0.9,
                inference=[Placebo(ci_method="clt", seed=3)],
                estimator="SDID",
            )
        )
        saved = json.loads(result.to_json())
        spec = saved["specification"]
        self.assertFalse(spec["estimator_default"])

        model = cast(SDIDModel, model_from_specification(spec))
        collected = panel[panel["ds"] > _END - pd.Timedelta(days=30)].assign(
            treated=lambda df: df["unit"].isin(saved["treated_unit_ids"]).astype(int)
        )
        study = StudyConfig(
            panel=collected,
            outcome_var="conversions",
            unit_id_var="unit",
            date_var="ds",
            treatment_var="treated",
            treatment_ds=cast(pd.Timestamp, pd.Timestamp("2025-02-07")),
            aggregation_method=spec["aggregation_method"],
        )
        model.verbose = False
        model.fit(study=study)

        self.assertIsInstance(model, SDIDModel)
        deviations = {
            "confidence_level": model.confidence_level != spec["confidence_level"],
            "ci_tails": model.ci_tails != spec["ci_tails"],
            "treated": set(study.treated_units) != set(saved["treated_unit_ids"]),
        }
        self.assertFalse(any(deviations.values()), deviations)
        # Placebo is not valid for native multi-unit SDID: design and analysis
        # both fall back to the shape default, and the design says so.
        design_engine = saved["detectability"]["mde"]["inference_method"]
        self.assertEqual(design_engine, "bootstrap")
        self.assertIn("not valid", saved["detectability"]["inference_notices"][0])
        self.assertEqual(
            getattr(model.result().inference_result, "name", None), design_engine
        )

    def test_default_rule_specification_rebuilds_sc(self) -> None:
        spec = {
            "estimator": "SC",
            "aggregation_method": None,
            "confidence_level": 0.95,
            "ci_tails": "two",
            "inference": None,
        }

        self.assertIs(type(model_from_specification(spec)), SCModel)

    def test_newer_specification_schema_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "schema version 2"):
            model_from_specification({"schema_version": 2, "estimator": "ASC"})

    def test_specification_without_estimator_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "no usable estimator"):
            model_from_specification({"estimator": None})


# Rolling origin needs 56 training days: days 0-55 train, 56-62 are reserved.
_LONG_END = _START + pd.Timedelta(days=62)


def _staged(panel: pd.DataFrame, objective: str, **overrides: Any) -> DesignResult:
    kwargs: dict[str, Any] = {"cost_arm": "donor"}
    if objective == "rolling_origin":
        kwargs.update(training_periods=56, evaluation_end_ds=_LONG_END)
    kwargs.update(overrides)
    return design_study(_config(panel, selection=objective, **kwargs))


class DesignSelectionTest(TestCase):
    def test_selection_requests_are_checked(self) -> None:
        cases: list[tuple[dict[str, Any], str]] = [
            ({"selection": "full_fission", "estimator": "SDID"}, "chooses the"),
            ({"selection": "full_fission", "aggregation_method": "mean"}, "chooses"),
            ({"selection": "rolling_origin", "training_periods": 27}, "at least 28"),
        ]
        for overrides, message in cases:
            with self.subTest(overrides=overrides):
                with self.assertRaisesRegex(ValueError, message):
                    _config(_panel(), **overrides)

    def test_the_selection_flag_selects_and_saves_the_winner(self) -> None:
        result = design_study(
            _config(_panel(), cost_arm="donor", selection="full_fission")
        )

        selection = result.selection
        assert selection is not None
        spec = json.loads(result.to_json())["specification"]
        self.assertEqual(selection.status, "selected")
        self.assertIn(selection.winner, estimator_selection.MULTI_UNIT_CANDIDATES)
        self.assertEqual(spec["estimator"], selection.winner)
        self.assertEqual(spec["selection"], "design_stage")
        self.assertEqual(spec["selection_objective"], "full_fission")
        self.assertEqual(result.detectability.estimator, selection.winner)

    def test_rolling_scores_every_multi_unit_candidate_and_freezes_the_winner(
        self,
    ) -> None:
        result = _staged(_panel(n_days=70), "rolling_origin")

        selection = result.selection
        assert selection is not None
        self.assertEqual(selection.status, "selected")
        self.assertEqual(
            [c.model for c in selection.candidates],
            list(estimator_selection.MULTI_UNIT_CANDIDATES),
        )
        self.assertTrue(all(len(c.fold_mses) == 5 for c in selection.candidates))
        self.assertEqual(selection.scored_periods, 25)
        self.assertEqual(selection.score_windows[0], ("2025-01-31", "2025-02-04"))
        self.assertEqual(selection.score_windows[-1], ("2025-02-20", "2025-02-24"))
        self.assertEqual(result.specification["selection"], "design_stage")
        self.assertFalse(result.specification["estimator_default"])
        best = min(selection.candidates, key=lambda c: c.score)
        self.assertEqual(selection.winner, best.model)
        self.assertEqual(result.specification["estimator"], selection.winner)
        self.assertEqual(result.detectability.estimator, selection.winner)

    def test_rolling_folds_never_see_later_days(self) -> None:
        panel = _panel(n_days=70)
        config = _config(
            panel,
            cost_arm="donor",
            training_periods=56,
            evaluation_end_ds=_LONG_END,
        )
        design = design_study(config)
        treated = list(design.treated_unit_ids)
        donors = list(design.donor_unit_ids)
        window = pd.date_range(end=_LONG_END, periods=63, freq="D")
        frame = panel.rename(columns={"ds": "date", "conversions": "y"})
        rows = frame[frame["date"] < window[56]].sort_values(["unit", "date"])
        seen: list[tuple[pd.Timestamp, pd.Timestamp]] = []
        backdated_study = rolling_origin.backdated_study

        def record(
            study: StudyConfig, cutoff: pd.Timestamp, **kwargs: Any
        ) -> StudyConfig:
            fold = backdated_study(study, cutoff, **kwargs)
            seen.append((fold.panel[study.date_var].max(), cutoff))
            return fold

        def scores(data: pd.DataFrame) -> dict[str, tuple[float, ...]]:
            study = design_module._study(
                config, data, treated, donors, window[55], None
            )
            with patch.object(rolling_origin, "backdated_study", side_effect=record):
                result = estimator_selection.select_estimator(
                    "rolling_origin", study, len(treated)
                )
            return {c.model: c.fold_mses for c in result.candidates}

        base = scores(rows)
        last_block = rows["date"] >= window[50]
        altered = scores(rows.assign(y=np.where(last_block, rows["y"] * 3, rows["y"])))

        folds = 2 * len(estimator_selection.MULTI_UNIT_CANDIDATES) * 5
        self.assertEqual(len(seen), folds)
        self.assertTrue(all(end == start + pd.Timedelta(days=4) for end, start in seen))
        for name, folds in base.items():
            self.assertEqual(altered[name][:4], folds[:4])
            self.assertNotEqual(altered[name][4], folds[4])

    def test_reserved_and_post_days_cannot_move_selection(self) -> None:
        panel = _panel()
        late = panel["ds"] > _END - pd.Timedelta(days=7)
        altered = panel.assign(
            conversions=np.where(late, panel["conversions"] * 4, panel["conversions"])
        )

        base = _staged(panel, "full_fission")
        moved = _staged(altered, "full_fission")

        self.assertEqual(moved.treated_unit_ids, base.treated_unit_ids)
        self.assertEqual(moved.to_dict()["selection"], base.to_dict()["selection"])

    def test_fission_scores_all_but_the_anchor_day_and_is_order_invariant(
        self,
    ) -> None:
        panel = _panel()
        shuffled = panel.sample(frac=1.0, random_state=5).reset_index(drop=True)

        base = _staged(panel, "full_fission")
        again = _staged(shuffled, "full_fission")

        selection = base.selection
        assert selection is not None
        self.assertEqual(selection.scored_periods, 29)
        self.assertEqual(selection.score_windows, (("2025-01-01", "2025-01-29"),))
        self.assertEqual(selection.status, "selected")
        self.assertEqual(again.to_dict()["selection"], base.to_dict()["selection"])

    def test_single_treated_unit_scores_all_six_candidates(self) -> None:
        result = _staged(_panel(), "full_fission", cost_arm="treated", cost_share=0.05)

        selection = result.selection
        assert selection is not None
        self.assertEqual(len(result.treated_unit_ids), 1)
        self.assertEqual(
            [c.model for c in selection.candidates],
            list(estimator_selection.SINGLE_UNIT_CANDIDATES),
        )

    def test_fission_warns_on_non_counts_and_still_selects(self) -> None:
        panel = _panel()
        panel.loc[0, "conversions"] += 0.5

        with self.assertWarnsRegex(SCMToolsWarning, "suited to count outcomes"):
            result = _staged(panel, "full_fission")

        selection = result.selection
        assert selection is not None
        self.assertEqual(selection.status, "selected")

    def test_unusable_candidates_leave_the_mde_unevaluated(self) -> None:
        with patch.object(
            full_fission, "build_model", side_effect=RuntimeError("boom")
        ):
            result = _staged(_panel(), "full_fission")

        selection = result.selection
        assert selection is not None
        self.assertEqual(selection.status, "unavailable")
        self.assertIsNone(selection.winner)
        self.assertTrue(all("boom" in (c.error or "") for c in selection.candidates))
        self.assertEqual(result.assignment_status, "assigned")
        self.assertEqual(result.detectability.status, "not_evaluated")
        self.assertIn("chose no estimator", result.detectability.reason or "")
        self.assertIsNone(result.specification["estimator"])
        self.assertIsNone(result.specification["selection"])

    def test_fission_reads_counts_only_on_fitted_units(self) -> None:
        panel = _panel(n_units=13)
        idle = panel["unit"] == 12
        panel = panel.assign(
            volume=np.where(idle, 0.0, panel["conversions"]),
            conversions=np.where(idle, 0.5, panel["conversions"]),
        )

        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            result = _staged(
                panel, "full_fission", cost_var="volume", require_positive_cost=True
            )

        self.assertFalse([w for w in caught if "count outcomes" in str(w.message)])
        self.assertEqual(result.assignment_status, "assigned")
        self.assertIn(
            (12, "zero_training_cost"),
            [(e.unit_id, e.reason) for e in result.excluded_units],
        )

    def test_a_selection_failure_outside_the_folds_keeps_the_assignment(
        self,
    ) -> None:
        with patch.object(
            estimator_selection,
            "score_cv_candidate",
            side_effect=RuntimeError("split"),
        ):
            result = _staged(_panel(), "full_fission")

        selection = result.selection
        assert selection is not None
        self.assertEqual(result.assignment_status, "assigned")
        self.assertEqual(selection.status, "unavailable")
        self.assertEqual(selection.reason, "RuntimeError: split")
        self.assertEqual(selection.candidates, ())
        self.assertEqual(result.detectability.status, "not_evaluated")

    def test_early_returns_do_not_claim_design_stage_selection(self) -> None:
        result = _staged(_panel(), "full_fission", cost_share=0.99)

        self.assertEqual(result.assignment_status, "infeasible")
        self.assertIsNone(result.specification["selection"])
        self.assertIsNone(result.specification["selection_objective"])


class RandomDesignTest(TestCase):
    def test_both_arms_respect_training_cost_and_all_assignment_guards(self) -> None:
        panel = _panel(n_units=8)
        panel["budget"] = panel["unit"].map({i: float(i + 1) for i in range(8)})
        panel.loc[panel["unit"] == 7, "budget"] = 0.0
        panel.loc[panel["unit"] == 6, "conversions"] = 0.0
        for arm, budget_aware in (
            ("treated", False),
            ("donor", False),
            ("treated", True),
            ("donor", True),
        ):
            config = _config(
                panel,
                design_method="random",
                budget_aware=budget_aware,
                cost_arm=arm,
                cost_var="budget",
                forced_treated_units=[0],
                forced_donor_units=[1],
                excluded_units=[2],
                require_positive_cost=True,
                max_unit_share=0.35,
                min_unit_outcome=1,
            )
            with (
                self.subTest(arm=arm, budget_aware=budget_aware),
                patch.object(selectors, "fit_factors") as factors,
            ):
                result = design_study(config)
            factors.assert_not_called()
            self.assertEqual(result.assignment_status, "assigned")
            self.assertIn(0, result.treated_unit_ids)
            self.assertIn(1, result.donor_unit_ids)
            selected = (
                result.treated_unit_ids if arm == "treated" else result.donor_unit_ids
            )
            self.assertNotIn(6, selected)
            self.assertNotIn(7, result.treated_unit_ids + result.donor_unit_ids)
            self.assertNotIn(2, result.treated_unit_ids + result.donor_unit_ids)
            assert result.realized_cost_share is not None
            self.assertGreaterEqual(result.realized_cost_share, config.cost_share)
            self.assertEqual(result.total_cost, 30 * (1 + 2 + 4 + 5 + 6 + 7))

    def test_seeded_assignment_ignores_panel_and_forced_unit_order(self) -> None:
        panel = _panel()
        config = _config(
            panel,
            design_method="random",
            random_seed=7,
            cost_share=0.4,
            forced_treated_units=[0, 1],
        )
        first = design_study(config)
        reordered = design_study(
            replace(config, panel=panel.iloc[::-1], forced_treated_units=[1, 0])
        )
        self.assertEqual(first.treated_unit_ids, reordered.treated_unit_ids)
        self.assertEqual(
            first.provenance["assignment_hash"], reordered.provenance["assignment_hash"]
        )
        self.assertEqual(json.loads(first.to_json())["provenance"]["random_seed"], 7)
        assignments = {
            design_study(replace(config, random_seed=seed)).treated_unit_ids
            for seed in range(10)
        }
        self.assertGreater(len(assignments), 1)

    def test_invalid_method_and_seed_raise(self) -> None:
        for overrides in (
            {"design_method": "unknown"},
            {"random_seed": -1},
            {"random_seed": True},
            {"random_seed": 0.5},
        ):
            with self.subTest(overrides=overrides), self.assertRaises(ValueError):
                _config(_panel(), **overrides)


def _point_trials(estimates: list[float | None]) -> Any:
    values = iter(estimates)

    def point(*args: Any) -> tuple[dict[str, Any], None]:
        estimate = next(values)
        return {
            "treated_unit_ids": tuple(args[4]),
            "validation_att": estimate,
            "validation_relative_att": estimate,
            "point_score": None if estimate is None else abs(estimate),
            "shortlisted": False,
            "score": None,
            "status": "not_evaluated",
            "reason": "not shortlisted by absolute validation estimate",
        }, None

    return point


class BestOfNDesignTest(TestCase):
    def test_shortlist_size_is_a_positive_integer(self) -> None:
        self.assertEqual(
            _config(_panel()).n_shortlist, design_module._BEST_OF_N_SHORTLIST
        )
        config = _config(_panel(), n_shortlist=np.int64(2))
        self.assertEqual(config.n_shortlist, 2)
        self.assertIs(type(config.n_shortlist), int)
        for value in (None, True, 0, -1, 1.5, "2"):
            with (
                self.subTest(value=value),
                self.assertRaisesRegex(ValueError, "n_shortlist"),
            ):
                _config(_panel(), n_shortlist=value)

    def test_shortlist_size_controls_inference_and_caps_at_available_draws(
        self,
    ) -> None:
        validation = design_module.Detectability(
            status="estimated", relative_mde=0.1, mde=_mde()
        )
        for size, expected in ((1, (3,)), (2, (1, 3)), (20, tuple(range(6)))):
            config = _config(
                _panel(),
                design_method="best_of_n",
                n_designs=6,
                n_shortlist=size,
                inference=None,
            )
            with (
                self.subTest(size=size),
                patch.object(
                    design_module,
                    "_random_treated",
                    side_effect=[[0, 1, unit] for unit in range(2, 8)],
                ),
                patch.object(
                    design_module,
                    "_assignment_point_trial",
                    side_effect=_point_trials([0.3, -0.1, 0.4, 0.0, 0.2, -0.5]),
                ),
                patch.object(
                    design_module, "_assignment_validation", return_value=validation
                ) as infer,
                patch.object(
                    design_module, "_detectability", return_value=(validation, ())
                ),
            ):
                result = design_study(config)
                self.assertEqual(infer.call_count, len(expected))
                self.assertEqual(
                    tuple(
                        trial["draw"]
                        for trial in result.assignment_trials
                        if trial["shortlisted"]
                    ),
                    expected,
                )
                self.assertEqual(
                    result.treated_unit_ids,
                    result.assignment_trials[expected[0]]["treated_unit_ids"],
                )
                self.assertEqual(
                    json.loads(result.to_json())["provenance"]["n_shortlist"], size
                )

    def test_lowest_usable_validation_mde_wins_and_final_block_is_separate(
        self,
    ) -> None:
        config = _config(
            _panel(), design_method="best_of_n", n_designs=4, inference=None
        )
        validation = design_module.Detectability(
            status="estimated",
            relative_mde=0.2,
            mde=MdeResult(status="fitted", average_mde=2.0),
        )
        outcomes = [
            replace(validation, relative_mde=0.3),
            replace(validation, status="fit_failed", reason="failed fit"),
            validation,
            replace(validation, relative_mde=0.2),
        ]
        with (
            patch.object(
                design_module,
                "_assignment_point_trial",
                side_effect=_point_trials([0.4, 0.3, 0.2, 0.1]),
            ),
            patch.object(
                design_module,
                "_random_treated",
                side_effect=[[0, 1, 2], [0, 1, 3], [0, 1, 4], [0, 1, 5]],
            ),
            patch.object(
                design_module, "_assignment_validation", side_effect=outcomes
            ) as validate,
            patch.object(
                design_module, "_detectability", return_value=(validation, ())
            ) as final,
        ):
            result = design_study(config)
        self.assertEqual(result.assignment_status, "assigned")
        self.assertEqual(
            result.treated_unit_ids, result.assignment_trials[2]["treated_unit_ids"]
        )
        self.assertEqual(result.assignment_trials[1]["reason"], "failed fit")
        self.assertEqual(len(result.assignment_trials), 4)
        for call in validate.call_args_list:
            cfg, rows, window, *_ = call.args
            self.assertEqual(cfg.training_periods, 23)
            self.assertEqual(cfg.test_periods, 7)
            self.assertEqual(rows["date"].max(), _START + pd.Timedelta(days=29))
            self.assertEqual(window[-1], rows["date"].max())
        self.assertEqual(final.call_args.args[1]["date"].max(), _END)
        self.assertEqual(
            json.loads(result.to_json())["assignment_trials"][2]["score"], 0.2
        )

    def test_only_five_closest_to_zero_draws_run_inference(self) -> None:
        config = _config(
            _panel(),
            design_method="best_of_n",
            n_designs=8,
            inference=None,
        )
        validation = design_module.Detectability(
            status="estimated", relative_mde=0.1, mde=_mde()
        )
        with (
            patch.object(
                design_module,
                "_assignment_point_trial",
                side_effect=_point_trials(
                    [-0.05, -0.01, 0.04, 0.02, -0.03, -0.05, 0.0, 0.06]
                ),
            ),
            patch.object(
                design_module,
                "_random_treated",
                side_effect=[[0, 1, unit] for unit in range(2, 10)],
            ),
            patch.object(
                design_module,
                "_assignment_validation",
                side_effect=[
                    replace(validation, relative_mde=score)
                    for score in [0.3, 0.1, 0.2, 0.1, 0.4]
                ],
            ) as infer,
            patch.object(
                design_module, "_detectability", return_value=(validation, ())
            ),
        ):
            result = design_study(config)
        trials = result.assignment_trials
        self.assertEqual(
            [trial["draw"] for trial in trials if trial["shortlisted"]], [1, 2, 3, 4, 6]
        )
        self.assertEqual(infer.call_count, 5)
        self.assertEqual(result.treated_unit_ids, trials[2]["treated_unit_ids"])
        self.assertEqual(
            [tuple(call.args[3]) for call in infer.call_args_list],
            [trials[i]["treated_unit_ids"] for i in [1, 2, 3, 4, 6]],
        )
        self.assertEqual(trials[0]["validation_att"], -0.05)
        self.assertEqual(trials[0]["point_score"], 0.05)
        for draw in (0, 5, 7):
            self.assertIsNone(trials[draw]["score"])
            self.assertEqual(trials[draw]["status"], "not_evaluated")

    def test_point_score_ties_keep_the_first_five_draws(self) -> None:
        config = _config(
            _panel(), design_method="best_of_n", n_designs=6, inference=None
        )
        validation = design_module.Detectability(
            status="estimated", relative_mde=0.1, mde=_mde()
        )
        with (
            patch.object(
                design_module,
                "_assignment_point_trial",
                side_effect=_point_trials([-0.1, 0.1] * 3),
            ),
            patch.object(
                design_module,
                "_random_treated",
                side_effect=[[0, 1, unit] for unit in range(2, 8)],
            ),
            patch.object(
                design_module, "_assignment_validation", return_value=validation
            ) as infer,
            patch.object(
                design_module, "_detectability", return_value=(validation, ())
            ),
        ):
            result = design_study(config)
        self.assertEqual(
            [trial["shortlisted"] for trial in result.assignment_trials],
            [True] * 5 + [False],
        )
        self.assertEqual(infer.call_count, 5)
        self.assertEqual(
            result.treated_unit_ids, result.assignment_trials[0]["treated_unit_ids"]
        )

    def test_failed_inference_does_not_refill_the_shortlist(self) -> None:
        config = _config(
            _panel(), design_method="best_of_n", n_designs=6, inference=None
        )
        with (
            patch.object(
                design_module,
                "_assignment_point_trial",
                side_effect=_point_trials([0, 1, 2, 3, 4, 5]),
            ),
            patch.object(
                design_module,
                "_random_treated",
                side_effect=[[0, 1, unit] for unit in range(2, 8)],
            ),
            patch.object(
                design_module,
                "_assignment_validation",
                side_effect=np.linalg.LinAlgError("singular"),
            ) as infer,
        ):
            result = design_study(config)
        self.assertEqual(result.assignment_status, "search_failed")
        self.assertEqual(infer.call_count, 5)
        self.assertFalse(result.assignment_trials[5]["shortlisted"])
        self.assertIsNone(result.assignment_trials[5]["score"])
        self.assertEqual(result.assignment_trials[0]["reason"], "LinAlgError: singular")

    def test_real_point_fits_disable_inference_and_limit_validation_evaluations(
        self,
    ) -> None:
        config = _config(
            _panel(n_units=6),
            design_method="best_of_n",
            n_designs=8,
            cost_share=0.05,
            inference=[Placebo(ci_method="clt")],
        )
        with (
            patch.object(
                design_module, "build_model", wraps=design_module.build_model
            ) as build,
            patch.object(
                design_module,
                "_assignment_validation",
                wraps=design_module._assignment_validation,
            ) as infer,
        ):
            result = design_study(config)
        self.assertEqual(result.assignment_status, "assigned")
        self.assertEqual(
            sum(
                call.kwargs.get("prediction_only", False)
                for call in build.call_args_list
            ),
            len({trial["candidate_id"] for trial in result.assignment_trials}),
        )
        self.assertEqual(
            infer.call_count,
            min(5, len({trial["candidate_id"] for trial in result.assignment_trials})),
        )
        self.assertTrue(
            all(call.kwargs["prepared"] is not None for call in infer.call_args_list)
        )
        for trial in result.assignment_trials:
            self.assertEqual(
                trial["point_score"], abs(trial["validation_relative_att"])
            )
            if not trial["shortlisted"]:
                self.assertIsNone(trial["inference_method"])

    def test_point_fit_scale_and_unavailable_relative_estimate(self) -> None:
        panel = _panel(n_units=6)
        config = _config(panel, inference=None)
        frame, window, _ = design_module._design_window(config)
        train = frame[frame["date"] <= window[-1]]
        universe = train.groupby("unit")["cost"].sum()
        model = MagicMock()
        model.result.return_value.att = -2.0
        model.result.return_value.relative_att = math.nan
        with patch.object(design_module, "build_model", return_value=model):
            relative, _ = design_module._assignment_point_trial(
                config, train, window, universe, [0], False
            )
            average, _ = design_module._assignment_point_trial(
                replace(config, effect_scale="average", effect_sizes=[1.0]),
                train,
                window,
                universe,
                [0],
                False,
            )
        self.assertIsNone(relative["point_score"])
        self.assertIsNone(relative["validation_relative_att"])
        self.assertEqual(average["point_score"], 2.0)
        self.assertEqual(average["validation_att"], -2.0)

    def test_unusable_point_fits_never_run_validation_inference(self) -> None:
        config = _config(
            _panel(),
            design_method="best_of_n",
            n_designs=3,
            cost_share=0.01,
            inference=None,
        )
        unavailable = estimator_selection.DesignSelection(
            objective="full_fission",
            status="unavailable",
            winner=None,
            candidates=(),
            scored_periods=0,
            score_windows=(),
            reason="no estimator",
        )
        cases = [
            ("point failure", (tuple(range(12)), None), "fit_failed"),
            ("empty donors", ((), None), "fit_failed"),
            ("no selection", ((0,), unavailable), "not_evaluated"),
        ]
        for name, settings, status in cases:
            with (
                self.subTest(name=name),
                patch.object(
                    design_module, "_assignment_fit_settings", return_value=settings
                ),
                patch.object(
                    design_module,
                    "build_model",
                    side_effect=RuntimeError("point failure"),
                ),
                patch.object(design_module, "_assignment_validation") as infer,
            ):
                result = design_study(config)
                self.assertEqual(result.assignment_status, "search_failed")
                self.assertTrue(
                    all(
                        trial["point_score"] is None
                        for trial in result.assignment_trials
                    )
                )
                self.assertTrue(
                    all(trial["status"] == status for trial in result.assignment_trials)
                )
                infer.assert_not_called()
                if name != "no selection":
                    for trial in result.assignment_trials:
                        self.assertEqual(trial["estimator"], "SC")
                        self.assertIsNone(trial["aggregation_method"])

    def test_non_finite_point_estimates_are_not_shortlisted(self) -> None:
        config = _config(
            _panel(), design_method="best_of_n", n_designs=3, inference=None
        )
        validation = design_module.Detectability(
            status="estimated", relative_mde=0.1, mde=_mde()
        )
        with (
            patch.object(
                design_module,
                "_assignment_point_trial",
                side_effect=_point_trials([None, None, 0.0]),
            ),
            patch.object(
                design_module,
                "_random_treated",
                side_effect=[[0, 1, unit] for unit in range(2, 5)],
            ),
            patch.object(
                design_module, "_assignment_validation", return_value=validation
            ) as infer,
            patch.object(
                design_module, "_detectability", return_value=(validation, ())
            ),
        ):
            result = design_study(config)
        self.assertEqual(infer.call_count, 1)
        self.assertEqual(
            result.treated_unit_ids, result.assignment_trials[2]["treated_unit_ids"]
        )
        self.assertEqual(
            [trial["shortlisted"] for trial in result.assignment_trials],
            [False, False, True],
        )

    def test_duplicate_draws_reuse_point_fits_and_shortlist_evidence(self) -> None:
        config = _config(
            _panel(), design_method="best_of_n", n_designs=8, inference=None
        )
        validation = design_module.Detectability(
            status="estimated", relative_mde=0.1, mde=_mde()
        )
        with (
            patch.object(
                design_module, "_random_treated", side_effect=[[0, 1, 2], [0, 1, 3]] * 4
            ),
            patch.object(
                design_module,
                "_assignment_point_trial",
                side_effect=_point_trials([-0.1, 0.2]),
            ) as point,
            patch.object(
                design_module, "_assignment_validation", return_value=validation
            ) as infer,
            patch.object(
                design_module, "_detectability", return_value=(validation, ())
            ),
        ):
            result = design_study(config)
        self.assertEqual(point.call_count, 2)
        self.assertEqual(infer.call_count, 2)
        self.assertEqual(len(result.assignment_trials), 8)
        self.assertTrue(all(trial["shortlisted"] for trial in result.assignment_trials))
        self.assertEqual(
            [trial["validation_att"] for trial in result.assignment_trials],
            [-0.1, 0.2] * 4,
        )
        self.assertEqual(
            sum(
                trial["duplicate_of"] is not None for trial in result.assignment_trials
            ),
            6,
        )

    def test_past_mde_windows_skip_the_whole_validation_block(self) -> None:
        for periods, end_days in (
            (None, [65, 58, 51]),
            (3, [65, 58, 51]),
            (10, [58, 51, 44]),
        ):
            config = _config(
                _panel(n_units=6, n_days=80),
                design_method="best_of_n",
                n_designs=2,
                validation_periods=periods,
                evaluation_end_ds=None,
                cost_share=0.05,
                inference=[Placebo(ci_method="clt")],
                mde_windows=4,
            )
            with (
                self.subTest(validation_periods=periods),
                patch.object(
                    design_module,
                    "_past_window_rows",
                    wraps=design_module._past_window_rows,
                ) as past_rows,
            ):
                result = design_study(config)
                self.assertEqual(result.assignment_status, "assigned")
                self.assertEqual(result.detectability.mde_windows_used, 4)
                spans = [call.args[2] for call in past_rows.call_args_list]
                self.assertEqual(
                    [span[-1] for span in spans],
                    [_START + pd.Timedelta(days=day) for day in end_days],
                )
                for span in spans:
                    self.assertEqual(len(span), 37)
                    self.assertEqual(len(span[config.training_periods :]), 7)

    def test_skipping_validation_uses_fewer_windows_with_short_history(self) -> None:
        for n_days, used in ((58, 3), (44, 1)):
            config = _config(
                _panel(n_units=6, n_days=n_days),
                design_method="best_of_n",
                n_designs=2,
                evaluation_end_ds=None,
                cost_share=0.05,
                inference=[Placebo(ci_method="clt")],
                mde_windows=4,
            )
            with self.subTest(n_days=n_days):
                with self.assertWarnsRegex(
                    SCMToolsWarning, f"holds {used} of the 4 MDE windows"
                ):
                    result = design_study(config)
                self.assertEqual(result.assignment_status, "assigned")
                self.assertEqual(result.detectability.mde_windows_used, used)
                self.assertTrue(
                    any(
                        "65 periods needed" in text for text in result.validity_warnings
                    )
                )
                if used == 1:
                    one = design_study(replace(config, mde_windows=1))
                    self.assertEqual(result.detectability.mde, one.detectability.mde)

    def test_shorter_test_length_keeps_the_original_validation_cutoff(self) -> None:
        config = _config(
            _panel(n_units=6, n_days=100),
            design_method="best_of_n",
            n_designs=2,
            evaluation_end_ds=None,
            cost_share=0.05,
            test_periods=14,
            inference=[Placebo(ci_method="clt")],
            mde_windows=4,
        )
        with patch.object(
            design_module,
            "_past_window_rows",
            wraps=design_module._past_window_rows,
        ) as past_rows:
            table = _lengths_table(
                design_study(replace(config, mde_test_periods=[14, 7]))
            )
        self.assertEqual(list(table["status"]), ["estimated", "estimated"])
        self.assertEqual(list(table["mde_windows_used"]), [4, 4])
        spans = [call.args[2] for call in past_rows.call_args_list]
        self.assertEqual(
            [span[-1] for span in spans],
            [_START + pd.Timedelta(days=day) for day in [71, 57, 43, 71, 64, 57]],
        )
        self.assertEqual([len(span) for span in spans], [44] * 3 + [37] * 3)

    def test_all_failed_validation_draws_return_search_failed(self) -> None:
        config = _config(
            _panel(), design_method="best_of_n", n_designs=2, inference=None
        )
        with patch.object(
            design_module,
            "_assignment_validation",
            side_effect=np.linalg.LinAlgError("singular"),
        ):
            result = design_study(config)
        self.assertEqual(result.assignment_status, "search_failed")
        self.assertIn("validation MDE", result.assignment_reason or "")
        self.assertEqual(len(result.assignment_trials), 2)
        self.assertEqual(result.assignment_trials[0]["reason"], "LinAlgError: singular")

    def test_validation_scale_and_relative_guards(self) -> None:
        config = _config(_panel(), design_method="best_of_n", inference=None)
        rejected = design_module.Detectability(
            status="estimated",
            relative_status="rejected",
            relative_mde=None,
            mde=MdeResult(status="fitted", average_mde=2.0),
        )
        self.assertIsNone(design_module._validation_score(config, rejected))
        average = replace(config, effect_scale="average", effect_sizes=[1.0])
        self.assertEqual(design_module._validation_score(average, rejected), 2.0)
        self.assertIsNone(
            design_module._validation_score(
                average,
                replace(
                    rejected, mde=MdeResult(status="fitted", average_mde=float("nan"))
                ),
            )
        )

    def test_real_validation_for_both_cost_arms(self) -> None:
        for arm, budget_aware in (
            ("treated", False),
            ("donor", False),
            ("treated", True),
            ("donor", True),
        ):
            with self.subTest(arm=arm, budget_aware=budget_aware):
                config = _config(
                    _panel(),
                    cost_arm=arm,
                    design_method="best_of_n",
                    budget_aware=budget_aware,
                    n_designs=3,
                    inference=[Placebo(ci_method="clt")],
                    forced_treated_units=[0],
                    forced_donor_units=[1],
                    excluded_units=[2],
                )
                result = design_study(config)
                self.assertEqual(result.assignment_status, "assigned")
                assert result.realized_cost_share is not None
                self.assertGreaterEqual(result.realized_cost_share, config.cost_share)
                self.assertIn(0, result.treated_unit_ids)
                self.assertIn(1, result.donor_unit_ids)
                self.assertNotIn(2, result.treated_unit_ids + result.donor_unit_ids)
                usable = [
                    trial
                    for trial in result.assignment_trials
                    if trial["score"] is not None
                ]
                self.assertEqual(
                    result.treated_unit_ids,
                    min(usable, key=lambda trial: trial["score"])["treated_unit_ids"],
                )
                self.assertEqual(result.detectability.status, "estimated")

    def test_invalid_validation_requests(self) -> None:
        cases = (
            {"n_designs": 0},
            {"n_designs": True},
            {"validation_periods": 0},
            {"validation_periods": 29},
            {"inference": []},
            {"selection": "rolling_origin"},
        )
        for overrides in cases:
            kwargs = {"design_method": "best_of_n", "inference": None, **overrides}
            with self.subTest(overrides=overrides), self.assertRaises(ValueError):
                _config(_panel(), **kwargs)
        with self.assertRaisesRegex(ValueError, "requires"):
            _config(_panel(), validation_periods=3)

    def test_estimator_selection_uses_only_validation_fit_prefix(self) -> None:
        config = _config(
            _panel(),
            design_method="best_of_n",
            n_designs=1,
            selection="full_fission",
            inference=None,
        )
        with (
            patch.object(
                design_module, "_design_selection", return_value=None
            ) as select,
            patch.object(
                design_module,
                "_detectability",
                return_value=(
                    design_module.Detectability(
                        status="estimated",
                        relative_mde=0.2,
                        mde=MdeResult(status="fitted", average_mde=2.0),
                    ),
                    (),
                ),
            ),
        ):
            result = design_study(config)
        self.assertEqual(result.assignment_status, "assigned")
        self.assertEqual(select.call_count, 2)
        self.assertEqual(
            select.call_args_list[0].args[2]["date"].max(),
            _START + pd.Timedelta(days=22),
        )
        self.assertEqual(
            select.call_args_list[1].args[2]["date"].max(),
            _START + pd.Timedelta(days=29),
        )


class BudgetAwareDesignTest(TestCase):
    def test_invalid_budget_aware_requests(self) -> None:
        with self.assertRaisesRegex(TypeError, "budget_aware"):
            _config(_panel(), design_method="random", budget_aware=1)
        with self.assertRaisesRegex(ValueError, "requires random"):
            _config(_panel(), budget_aware=True)


class DesignCandidatesTest(TestCase):
    def test_all_sampling_methods_respect_outcome_bounds(self) -> None:
        panel = _panel(n_units=8).assign(ones=1.0)
        totals = _training_volume(panel)
        minimum = float(totals.quantile(0.25))
        maximum = float(totals.quantile(0.75))
        eligible = set(totals[(totals >= minimum) & (totals <= maximum)].index)
        config = _config(
            panel,
            cost_var="ones",
            min_unit_outcome=minimum,
            max_unit_outcome=maximum,
        )
        for arm in ("treated", "donor"):
            with self.subTest(arm=arm):
                choices = design_candidates(
                    replace(config, cost_arm=arm),
                    methods=(
                        "factor",
                        "random",
                        CandidateMethod("random", budget_aware=True),
                    ),
                    n_candidates=3,
                )
                self.assertEqual(choices.status, "complete")
                for candidate in choices.candidates:
                    design = candidate.design
                    selected = (
                        design.treated_unit_ids
                        if arm == "treated"
                        else design.donor_unit_ids
                    )
                    self.assertLessEqual(set(selected), eligible)
                with warnings.catch_warnings():
                    warnings.simplefilter("ignore", SCMToolsWarning)
                    best = design_study(
                        replace(
                            config,
                            cost_arm=arm,
                            design_method="best_of_n",
                            n_designs=3,
                            inference=[Placebo(ci_method="clt")],
                        )
                    )
                self.assertTrue(best.assignment_trials)
                for trial in best.assignment_trials:
                    treated = set(trial["treated_unit_ids"])
                    selected = (
                        treated if arm == "treated" else set(totals.index) - treated
                    )
                    self.assertLessEqual(selected, eligible)

    def test_mixed_methods_share_preparation_and_preserve_all_constraints(self) -> None:
        panel = _panel(n_units=8)
        panel["budget"] = panel["unit"].map({i: float(i + 1) for i in range(8)})
        panel.loc[panel["unit"] == 7, "budget"] = 0.0
        panel.loc[panel["unit"] == 6, "conversions"] = 0.0
        for arm in ("treated", "donor"):
            with self.subTest(arm=arm):
                config = _config(
                    panel,
                    cost_arm=arm,
                    cost_var="budget",
                    design_method="random",
                    budget_aware=True,
                    forced_treated_units=[0],
                    forced_donor_units=[1],
                    excluded_units=[2],
                    require_positive_cost=True,
                    max_unit_share=0.35,
                    min_unit_outcome=1,
                )
                with (
                    patch.object(
                        design_module,
                        "_validated_frame",
                        wraps=design_module._validated_frame,
                    ) as frame,
                    patch.object(
                        design_module,
                        "_training_costs",
                        wraps=design_module._training_costs,
                    ) as costs,
                    patch.object(
                        selectors, "fit_factors", wraps=selectors.fit_factors
                    ) as factors,
                ):
                    result = design_candidates(
                        config,
                        methods=("factor", "random"),
                        n_candidates=3,
                        max_draws=20,
                    )
                frame.assert_called_once()
                costs.assert_called_once()
                factors.assert_called_once()
                self.assertEqual(
                    list(factors.call_args.args[0].columns),
                    list(pd.date_range(_START, periods=23, freq="D")),
                )
                self.assertGreater(len(result.candidates), 0)
                self.assertEqual(
                    sum(trial["method"] == "factor" for trial in result.trials), 1
                )
                for candidate in result.candidates:
                    assigned = candidate.design
                    self.assertEqual(assigned.assignment_status, "assigned")
                    self.assertIn(0, assigned.treated_unit_ids)
                    self.assertIn(1, assigned.donor_unit_ids)
                    self.assertNotIn(
                        2, assigned.treated_unit_ids + assigned.donor_unit_ids
                    )
                    self.assertNotIn(
                        7, assigned.treated_unit_ids + assigned.donor_unit_ids
                    )
                    selected = (
                        assigned.treated_unit_ids
                        if arm == "treated"
                        else assigned.donor_unit_ids
                    )
                    self.assertNotIn(6, selected)
                    assert assigned.realized_cost_share is not None
                    self.assertGreaterEqual(
                        assigned.realized_cost_share, config.cost_share
                    )
                    self.assertEqual(assigned.detectability.status, "not_evaluated")
                    self.assertEqual(candidate.validation.status, "inference_disabled")

    def test_duplicate_assignments_merge_method_sources_and_validate_once(self) -> None:
        config = _config(_panel(), inference=None)
        validation = design_module.Detectability(
            status="estimated",
            relative_mde=0.2,
            mde=MdeResult(status="fitted", average_mde=2.0),
        )
        with (
            patch.object(design_module, "_select_treated", return_value=[0, 1, 2]),
            patch.object(design_module, "_random_treated", return_value=[0, 1, 2]),
            patch.object(
                design_module, "_assignment_validation", return_value=validation
            ) as validate,
        ):
            result = design_candidates(
                config, methods=("factor", "random"), n_candidates=3, max_draws=4
            )
        validate.assert_called_once()
        self.assertEqual(result.status, "partial")
        self.assertEqual(result.termination, "max_draws")
        self.assertEqual(result.draws, 4)
        self.assertEqual(result.duplicates, 3)
        self.assertEqual(len(result.candidates), 1)
        self.assertEqual(
            [source.method.name for source in result.candidates[0].sources],
            ["factor", "random", "random", "random"],
        )
        self.assertEqual(
            [source.draw for source in result.candidates[0].sources], [0, 0, 1, 2]
        )
        self.assertEqual(result.best, result.candidates[0])
        record = json.loads(result.to_json())
        self.assertEqual(record["schema_version"], 3)
        self.assertEqual(record["duplicates"], 3)
        self.assertEqual(
            record["candidates"][0]["sources"][0]["method"]["name"], "factor"
        )
        self.assertNotIn("panel", record)

    def test_factor_runs_once_and_exhaustion_is_explicit(self) -> None:
        with patch.object(selectors, "fit_factors", wraps=selectors.fit_factors) as fit:
            result = design_candidates(
                _config(_panel()), methods=("factor",), n_candidates=10
            )
        fit.assert_called_once()
        self.assertEqual(result.status, "partial")
        self.assertEqual(result.termination, "methods_exhausted")
        self.assertEqual(result.draws, 1)
        self.assertEqual(len(result.candidates), 1)
        self.assertIn("1 of 10", result.reason or "")

    def test_failed_factor_does_not_prevent_random_candidates(self) -> None:
        with patch.object(
            selectors, "fit_factors", side_effect=np.linalg.LinAlgError("singular")
        ):
            result = design_candidates(
                _config(_panel()), methods=("factor", "random"), n_candidates=2
            )
        self.assertEqual(result.status, "complete")
        self.assertEqual(result.trials[0]["status"], "search_failed")
        self.assertEqual(result.trials[0]["reason"], "LinAlgError: singular")
        self.assertTrue(
            all(
                source.method.name == "random"
                for candidate in result.candidates
                for source in candidate.sources
            )
        )

    def test_validation_failure_keeps_assignment_and_best_is_unavailable(self) -> None:
        with patch.object(
            design_module,
            "_assignment_validation",
            side_effect=np.linalg.LinAlgError("singular"),
        ):
            result = design_candidates(
                _config(_panel(), inference=None), n_candidates=2
            )
        self.assertEqual(result.status, "complete")
        self.assertIsNone(result.best)
        self.assertTrue(
            all(
                candidate.design.assignment_status == "assigned"
                and candidate.validation.status == "fit_failed"
                for candidate in result.candidates
            )
        )

    def test_final_block_and_panel_mutation_cannot_change_candidate_validation(
        self,
    ) -> None:
        panel = _panel()
        config = _config(panel, inference=[Placebo(ci_method="clt")])
        result = design_candidates(config, methods=("factor", "random"), n_candidates=3)
        changed = panel.copy()
        changed.loc[changed["ds"] >= _START + pd.Timedelta(days=30), "conversions"] *= (
            20
        )
        altered = design_candidates(
            replace(config, panel=changed), methods=("factor", "random"), n_candidates=3
        )
        self.assertEqual(
            [candidate.to_dict() for candidate in result.candidates],
            [candidate.to_dict() for candidate in altered.candidates],
        )
        candidate = result.candidates[0]
        original = evaluate_design_candidate(result, candidate.candidate_id)
        panel["conversions"] = 0.0
        repeated = evaluate_design_candidate(result, candidate.candidate_id)
        self.assertEqual(original.to_dict(), repeated.to_dict())
        self.assertEqual(original.detectability.status, "estimated")
        self.assertEqual(candidate.design.detectability.status, "not_evaluated")

    def test_test_lengths_survive_validation_and_fill_the_evaluated_table(
        self,
    ) -> None:
        # 30 training and 7 test days; the 7-day length exceeds the 3-day
        # validation block, which must not reject it.
        config = _config(_panel(), inference=None, mde_test_periods=[3, 7])
        result = design_candidates(config, n_candidates=2, validation_periods=3)
        evaluated = evaluate_design_candidate(result, result.candidates[0].candidate_id)
        table = evaluated.mde_by_test_periods
        assert table is not None

        self.assertEqual(result.status, "complete")
        self.assertIsNone(result.candidates[0].design.mde_by_test_periods)
        self.assertEqual(list(table["test_periods"]), [3, 7])
        self.assertEqual(list(table["status"]), ["estimated", "estimated"])
        self.assertEqual(
            table.loc[1, "relative_mde"], evaluated.detectability.relative_mde
        )

    def test_seeded_streams_ignore_panel_order_and_factor_insertion(self) -> None:
        config = _config(_panel(), random_seed=9)
        random = design_candidates(config, n_candidates=3)
        reversed_panel = design_candidates(
            replace(config, panel=config.panel.iloc[::-1]), n_candidates=3
        )
        self.assertEqual(random.to_json(), reversed_panel.to_json())
        mixed = design_candidates(config, methods=("factor", "random"), n_candidates=4)
        random_trials = [
            trial["treated_unit_ids"]
            for trial in mixed.trials
            if trial["method"] == "random"
        ]
        self.assertEqual(
            random_trials[:3],
            [trial["treated_unit_ids"] for trial in random.trials][:3],
        )

    def test_both_random_variants_can_share_one_collection(self) -> None:
        result = design_candidates(
            _config(_panel()),
            methods=(
                CandidateMethod("random"),
                CandidateMethod("random", budget_aware=True),
            ),
            n_candidates=4,
        )
        self.assertEqual(result.status, "complete")
        self.assertEqual(
            {trial["budget_aware"] for trial in result.trials}, {False, True}
        )

    def test_infeasibility_and_insufficient_history_return_without_draws(self) -> None:
        for overrides, status in (
            ({"cost_share": 0.99}, "infeasible"),
            (
                {"evaluation_end_ds": _START + pd.Timedelta(days=2)},
                "insufficient_history",
            ),
        ):
            with (
                self.subTest(status=status),
                patch.object(design_module, "_sample_assignment") as sample,
            ):
                result = design_candidates(_config(_panel(), **overrides))
            self.assertEqual(result.status, status)
            self.assertEqual(result.draws, 0)
            sample.assert_not_called()

    def test_unknown_candidate_and_invalid_method_requests_raise(self) -> None:
        result = design_candidates(
            _config(_panel()), methods=("factor",), n_candidates=1
        )
        with self.assertRaisesRegex(ValueError, "unknown design candidate"):
            evaluate_design_candidate(result, "missing")
        invalid: tuple[dict[str, Any], ...] = (
            {"methods": ()},
            {"methods": ("random", "random")},
            {"methods": ("unknown",)},
            {"n_candidates": 0},
            {"max_draws": True},
            {"validation_periods": 29},
        )
        for kwargs in invalid:
            with self.subTest(kwargs=kwargs), self.assertRaises(ValueError):
                design_candidates(_config(_panel()), **kwargs)
        with self.assertRaises(TypeError):
            design_candidates(_config(_panel()), methods="random")
        for method in ("factor", "best_of_n"):
            with (
                self.subTest(method=method),
                self.assertRaisesRegex(TypeError, "candidate_methods"),
            ):
                _config(_panel(), design_method=method, candidate_methods=("factor",))

    def test_best_candidate_can_be_selected_from_multiple_methods(self) -> None:
        choices = design_candidates(
            _config(_panel(), inference=[Placebo(ci_method="clt")]),
            methods=("factor", "random"),
            n_candidates=3,
        )
        self.assertEqual(choices.status, "complete")
        self.assertEqual(choices.trials[0]["method"], "factor")
        self.assertEqual(
            {trial["method"] for trial in choices.trials}, {"factor", "random"}
        )
        winner = min(
            (trial for trial in choices.trials if trial["score"] is not None),
            key=lambda trial: trial["score"],
        )
        best = choices.best
        assert best is not None
        self.assertEqual(best.design.treated_unit_ids, winner["treated_unit_ids"])
        result = evaluate_design_candidate(choices, best.candidate_id)
        self.assertEqual(result.assignment_status, "assigned")
        self.assertEqual(result.treated_unit_ids, winner["treated_unit_ids"])
        self.assertEqual(result.detectability.status, "estimated")
        self.assertNotIn("candidate_methods", result.provenance)


class CandidateWarningAttributionTest(TestCase):
    def test_preparation_warnings_name_the_candidate_call_site(self) -> None:
        panel = _panel()
        volume = _training_volume(panel)
        big = cast(int, volume.idxmax())
        cap = float(volume.max() / volume.sum())
        cases = (
            (
                _config(panel, max_unit_share=cap, forced_treated_units=[big]),
                "still apply",
            ),
            (_config(panel, training_periods=13), "at least twice the test"),
        )
        for config, message in cases:
            with self.subTest(message=message):
                call_line = sys._getframe().f_lineno + 2
                with self.assertWarnsRegex(SCMToolsWarning, message) as caught:
                    result = design_candidates(config, n_candidates=1)
                self.assertEqual(caught.filename, __file__)
                self.assertEqual(caught.lineno, call_line)
                self.assertEqual(result.status, "complete")


class UpdatedCandidateConstraintsTest(TestCase):
    def test_every_method_obeys_the_minimum_arm_count_after_forced_budget_is_met(
        self,
    ) -> None:
        panel = _panel(n_units=8)
        panel["budget"] = 1.0
        methods = (
            "factor",
            CandidateMethod("random"),
            CandidateMethod("random", budget_aware=True),
        )
        for arm in ("treated", "donor"):
            with self.subTest(arm=arm):
                config = _config(
                    panel,
                    cost_arm=arm,
                    cost_var="budget",
                    cost_share=0.01,
                    min_cost_arm_units=4,
                    forced_treated_units=[0],
                    forced_donor_units=[1],
                )
                result = design_candidates(config, methods=methods, n_candidates=3)
                self.assertEqual(result.status, "complete")
                for candidate in result.candidates:
                    design = candidate.design
                    in_arm = (
                        design.treated_unit_ids
                        if arm == "treated"
                        else design.donor_unit_ids
                    )
                    self.assertEqual(len(in_arm), 4)
                    self.assertIn(0, design.treated_unit_ids)
                    self.assertIn(1, design.donor_unit_ids)
                    self.assertEqual(design.realized_cost, 120.0)

    def test_validation_uses_one_block_and_final_mde_keeps_the_full_history_snapshot(
        self,
    ) -> None:
        panel = _panel(n_days=80)
        config = _config(
            panel,
            evaluation_end_ds=_START + pd.Timedelta(days=79),
            mde_windows=3,
            estimator="SC",
            aggregation_method="mean",
            inference=[Placebo(ci_method="clt")],
        )
        choices = design_candidates(config, n_candidates=1)
        candidate = choices.candidates[0]
        self.assertEqual(candidate.validation.mde_windows_used, 1)
        first = evaluate_design_candidate(choices, candidate.candidate_id)
        self.assertEqual(first.detectability.mde_windows_used, 3)
        panel["conversions"] = 0.0
        again = evaluate_design_candidate(choices, candidate.candidate_id)
        self.assertEqual(first.to_dict(), again.to_dict())
