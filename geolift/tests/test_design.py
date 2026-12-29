# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for geo experiment design."""

from __future__ import annotations

import importlib
import inspect
import json
import math
import warnings
from collections.abc import Iterable
from dataclasses import fields, replace
from datetime import datetime
from typing import Any, get_args, get_type_hints
from unittest import mock, TestCase

import pandas as pd

from .. import candidates as candidates_module, design as design_module, scmtools
from ..analysis import analyze_geo_study
from ..candidates import design_geo_candidates, evaluate_geo_design_candidate
from ..datasets import simulated_example_panel
from ..declaration import SavedSettings
from ..design import (
    _geo_text,
    AssignmentStatus,
    Columns,
    DEFAULT_ESTIMATORS,
    design_geo_study,
    GeoDesignConfig,
    GeoDesignResult,
    InferenceEngine,
    Intervention,
)
from ..scmtools import DesignResult, Placebo, SCMToolsWarning
from .design_parity_base import BASE
from .design_parity_scenarios import projection, scenarios

_SELECTION = importlib.import_module(
    f"{scmtools.StudyConfig.__module__.rpartition('.')[0]}.design._estimator_selection"
)


def _config(**overrides: Any) -> GeoDesignConfig:
    kwargs = scenarios()["arms_GO_DARK"]
    kwargs.update(overrides)
    return GeoDesignConfig(**kwargs)


class DesignParityTest(TestCase):
    """The geo design reproduces the recorded `design_study` output on every
    scenario: assignment status, treated geos, MDEs, detectability status,
    reasons and warnings."""

    def test_every_scenario_matches_its_recorded_design(self) -> None:
        cases = scenarios()
        self.assertEqual(set(cases), set(BASE))
        for name, kwargs in cases.items():
            with self.subTest(name), warnings.catch_warnings(record=True) as caught:
                warnings.simplefilter("always")
                result = design_geo_study(GeoDesignConfig(**kwargs))
                record = result.to_dict()
                expected = BASE[name]
                mde = record["detectability"]["mde"] or {}
                actual = {
                    "assignment_status": record["assignment_status"],
                    "treated_unit_ids": record["treated_geos"],
                    "detectability_status": record["detectability"]["status"],
                    "relative_mde": record["detectability"]["relative_mde"],
                    "average_mde": mde.get("average_mde"),
                    "has_reason": record["assignment_reason"] is not None,
                    "n_unmet": len(record["unmet_constraints"]),
                    "warnings": sorted(
                        {
                            w.category.__name__
                            for w in caught
                            if not issubclass(w.category, DeprecationWarning)
                        }
                    ),
                }
                self.assertEqual(projection(actual), projection(expected))


class TypesTest(TestCase):
    """The typing aliases cannot drift from the code they describe."""

    def test_columns_are_the_column_arguments(self) -> None:
        keys = set(Columns.__annotations__)
        self.assertEqual(keys, {"outcome_var", "geo_var", "date_var"})
        self.assertEqual(Columns.__required_keys__, keys)
        self.assertLessEqual(keys, set(inspect.signature(analyze_geo_study).parameters))
        self.assertLessEqual(keys, {f.name for f in fields(GeoDesignConfig)})

    def test_assignment_status_is_every_status_the_design_returns(self) -> None:
        statuses = set(get_args(AssignmentStatus))
        produced = get_type_hints(DesignResult)["assignment_status"]
        self.assertEqual(statuses, set(get_args(produced)))
        self.assertLessEqual(
            {case["assignment_status"] for case in BASE.values()}, statuses
        )

    def test_inference_engines_are_the_public_scmtools_engines(self) -> None:
        engines = get_args(InferenceEngine)
        self.assertEqual(
            {engine.__name__ for engine in engines},
            {"Bootstrap", "Conformal", "Jackknife", "Permutation", "Placebo"},
        )
        for engine in engines:
            self.assertIs(getattr(scmtools, engine.__name__), engine)


class GeoConfigTest(TestCase):
    def test_outcome_ceiling_is_mapped_and_fixed_holdout_rejects_it(self) -> None:
        for intervention in ("LAUNCH", "GO_DARK"):
            with self.subTest(intervention=intervention):
                config = _config(intervention=intervention, max_geo_outcome=0)
                result = design_geo_study(config)
                self.assertEqual(config.design.max_unit_outcome, 0)
                self.assertEqual(result.assignment_status, "infeasible")
                self.assertTrue(result.ineligible_holdout_geos)
                self.assertEqual(
                    {geo.reason for geo in result.ineligible_holdout_geos},
                    {"above_max_geo_outcome"},
                )
        with self.assertRaisesRegex(ValueError, "max_geo_outcome"):
            _config(max_geo_outcome=-1)
        with self.assertRaisesRegex(ValueError, "max_geo_outcome"):
            _config(holdout_geos=[0], holdout_share=None, max_geo_outcome=1e6)

    def test_accepts_the_intervention_as_a_string(self) -> None:
        self.assertIs(_config(intervention="LAUNCH").intervention, Intervention.LAUNCH)

    def test_share_window_and_intervention_have_no_defaults(self) -> None:
        for missing in ("training_periods", "test_periods", "intervention"):
            kwargs = scenarios()["arms_GO_DARK"]
            del kwargs[missing]
            with self.subTest(missing=missing), self.assertRaises(TypeError):
                GeoDesignConfig(**kwargs)
        with self.assertRaisesRegex(ValueError, "`holdout_share` is required unless"):
            _config(holdout_share=None)

    def test_errors_name_the_geo_settings(self) -> None:
        cases: list[tuple[dict[str, Any], type[Exception], str]] = [
            ({"holdout_share": 1.0}, ValueError, "`holdout_share`"),
            ({"volume_var": "unit"}, ValueError, "`volume_var`"),
            ({"intervention": "HOLDOUT"}, ValueError, "LAUNCH"),
            ({"forced_holdout_geos": [1, 1]}, ValueError, "`forced_holdout_geos`"),
            ({"forced_exposed_geos": "1"}, TypeError, "`forced_exposed_geos`"),
            ({"confidence_level": "0.9"}, TypeError, "`confidence_level`"),
            ({"confidence_level": True}, TypeError, "`confidence_level`"),
            (
                {"forced_holdout_geos": [1], "forced_exposed_geos": [1]},
                ValueError,
                "`forced_holdout_geos` and `forced_exposed_geos`",
            ),
        ]
        for overrides, error, message in cases:
            with self.subTest(overrides=overrides):
                with self.assertRaisesRegex(error, message):
                    _config(**overrides)

    def test_launch_holds_out_the_donors_and_go_dark_the_treated(self) -> None:
        for intervention, arm in (("LAUNCH", "donor"), ("GO_DARK", "treated")):
            with self.subTest(intervention):
                config = _config(
                    intervention=intervention,
                    forced_holdout_geos=[0],
                    forced_exposed_geos=[1],
                )
                exposed = "donor" if arm == "treated" else "treated"

                self.assertIs(config.intervention, Intervention(intervention))
                self.assertEqual(config.design.cost_arm, arm)
                self.assertEqual(getattr(config.design, f"forced_{arm}_units"), (0,))
                self.assertEqual(
                    getattr(config.design, f"forced_{exposed}_units"), (1,)
                )

    def test_volume_settings_become_the_core_cost_settings(self) -> None:
        design = _config(volume_var="conversions", holdout_share=0.3).design

        self.assertEqual(design.cost_var, "conversions")
        self.assertEqual(design.cost_share, 0.3)

    def test_the_holdout_geo_floor_becomes_the_cost_arm_floor(self) -> None:
        for intervention in Intervention:
            with self.subTest(intervention.value):
                config = _config(intervention=intervention, min_holdout_geos=2)

                self.assertEqual(config.design.min_cost_arm_units, 2)
                self.assertEqual(config.min_holdout_geos, 2)

    def test_the_window_end_must_be_a_calendar_day(self) -> None:
        end = pd.Timestamp("2025-02-06 06:00")
        with self.assertRaisesRegex(ValueError, "period start of the frequency 'D'"):
            _config(evaluation_end_ds=end)


class EstimatorTest(TestCase):
    def test_defaults_are_asc_and_gsdid_and_nothing_is_selected(self) -> None:
        with mock.patch.object(
            _SELECTION, "select_estimator", side_effect=AssertionError("selected")
        ) as selector:
            single = design_geo_study(_config(holdout_share=0.05))
            several = design_geo_study(_config(intervention="LAUNCH"))

        selector.assert_not_called()
        self.assertEqual(len(single.treated_geos), 1)
        self.assertGreater(len(several.treated_geos), 1)
        for result, expected in ((single, "ASC"), (several, "GSDID_noTW")):
            with self.subTest(expected):
                self.assertEqual(result.detectability.estimator, expected)
                self.assertEqual(result.specification["estimator"], expected)
                self.assertIsNone(result.specification["selection"])

    def test_selection_is_not_a_design_setting(self) -> None:
        with self.assertRaises(TypeError):
            _config(selection="rolling_origin")
        with self.assertRaisesRegex(
            ValueError, "cross-validation objective.*`analyze_geo_study`"
        ):
            _config(estimator="rolling_origin")


class GeoResultTest(TestCase):
    def test_holdout_and_exposed_follow_the_intervention(self) -> None:
        for intervention in Intervention:
            with self.subTest(intervention.value):
                result = design_geo_study(_config(intervention=intervention))
                holdout, exposed = (
                    (result.treated_geos, result.donor_geos)
                    if intervention is Intervention.GO_DARK
                    else (result.donor_geos, result.treated_geos)
                )

                self.assertEqual(result.holdout_geos, holdout)
                self.assertEqual(result.exposed_geos, exposed)

    def test_core_warnings_are_reworded_in_geo_terms(self) -> None:
        with self.assertWarnsRegex(
            SCMToolsWarning, r"forced geos .* join the holdout despite `max_geo_share`"
        ):
            design_geo_study(GeoDesignConfig(**scenarios()["forced_overrides_cap"]))

    def test_a_short_training_window_warns_and_is_kept_in_the_json(self) -> None:
        with self.assertWarnsRegex(
            SCMToolsWarning, "at least twice the test"
        ) as caught:
            result = design_geo_study(_config(training_periods=13, max_geo_share=1.0))

        message = str(caught.warning).removeprefix("GeoLift: ")
        self.assertIn("13 training days", message)
        self.assertNotIn("period", message)
        self.assertEqual(result.validity_warnings, (message,))
        self.assertEqual(json.loads(result.to_json())["validity_warnings"], [message])

    def test_ineligible_geos_carry_geo_reasons(self) -> None:
        result = design_geo_study(GeoDesignConfig(**scenarios()["caps_and_minimums"]))

        self.assertLessEqual(
            {geo.reason for geo in result.ineligible_holdout_geos},
            {"below_min_geo_outcome", "at_or_above_max_geo_share"},
        )
        self.assertTrue(result.ineligible_holdout_geos)

    def test_zero_volume_geos_are_reported_in_geo_terms(self) -> None:
        result = design_geo_study(
            GeoDesignConfig(**scenarios()["exclusions_and_zero_volume"])
        )

        self.assertEqual(
            [(e.geo, e.reason) for e in result.excluded_geos],
            [(4, "caller_excluded"), (12, "zero_training_volume")],
        )
        self.assertEqual(result.design.excluded_units[1].reason, "zero_training_cost")

    def test_infeasible_reasons_use_geo_words(self) -> None:
        cases = {
            "four_units": "at least 5 positive-volume geos",
            "unreachable_cap": "eligible holdout volume",
            "target_leaves_no_exposed": "smallest geo exposed",
            "forced_holdout_empties_exposed": "`forced_holdout_geos` leave",
            "forced_exposed_without_volume": "no positive training volume",
            "history_too_short": "required days",
        }
        for name, message in cases.items():
            with self.subTest(name):
                result = design_geo_study(GeoDesignConfig(**scenarios()[name]))
                self.assertIn(message, result.assignment_reason or "")

    def test_runtime_errors_name_the_geo_settings(self) -> None:
        kwargs = scenarios()["volume_var_with_signed_outcome"]
        kwargs["panel"] = kwargs["panel"].assign(ones=-1.0)

        with self.assertRaisesRegex(ValueError, "`volume_var`"):
            design_geo_study(GeoDesignConfig(**kwargs))

    def test_a_holdout_geo_floor_grows_the_holdout(self) -> None:
        for intervention in Intervention:
            with self.subTest(intervention.value):
                default = design_geo_study(_config(intervention=intervention))
                size = len(default.holdout_geos)
                floored = design_geo_study(
                    _config(intervention=intervention, min_holdout_geos=size + 1)
                )

                self.assertEqual(floored.assignment_status, "assigned")
                self.assertEqual(len(floored.holdout_geos), size + 1)
                self.assertEqual(floored.provenance["min_holdout_geos"], size + 1)
                self.assertIsNone(default.provenance["min_holdout_geos"])

    def test_an_unmeetable_holdout_geo_floor_uses_geo_words(self) -> None:
        panel = scenarios()["arms_GO_DARK"]["panel"].assign(ones=1.0)
        for intervention in Intervention:
            with self.subTest(intervention.value):
                result = design_geo_study(
                    _config(
                        panel=panel,
                        volume_var="ones",
                        intervention=intervention,
                        min_holdout_geos=12,
                    )
                )

                self.assertEqual(result.assignment_status, "infeasible")
                self.assertIn(
                    "`min_holdout_geos` (12) leaves the exposed arm empty (12 geos)",
                    result.assignment_reason or "",
                )

    def test_json_keeps_the_pre_split_shape(self) -> None:
        payload = json.loads(design_geo_study(_config()).to_json())

        self.assertEqual(payload["schema_version"], 6)
        self.assertNotIn("selection", payload)
        self.assertEqual(payload["intervention"], "GO_DARK")
        self.assertEqual(payload["specification"]["schema_version"], 1)
        self.assertLessEqual(
            {
                "schema_version",
                "assignment_status",
                "intervention",
                "requested_holdout_share",
                "window",
                "specification",
                "provenance",
                "assignment_reason",
                "unmet_constraints",
                "holdout_geos",
                "exposed_geos",
                "treated_geos",
                "donor_geos",
                "excluded_geos",
                "ineligible_holdout_geos",
                "volume_denominator",
                "excluded_volume",
                "zero_filled_cells",
                "realized_holdout_volume",
                "realized_holdout_share",
                "detectability",
            },
            set(payload),
        )


class MdeTestPeriodsTest(TestCase):
    def test_one_holdout_is_refit_at_each_shorter_length(self) -> None:
        design = design_geo_study(_config(inference=None, mde_test_periods=[7, 3]))
        table = design.mde_by_test_periods
        assert table is not None

        self.assertEqual(list(table["test_periods"]), [7, 3])
        self.assertEqual(list(table["status"]), ["estimated", "estimated"])
        self.assertEqual(
            table.loc[0, "relative_mde"], design.detectability.relative_mde
        )
        self.assertGreater(table.loc[1, "relative_mde"], 0.0)
        self.assertIsNone(table.loc[0, "reason"])
        self.assertEqual(
            [row["test_periods"] for row in design.to_dict()["mde_by_test_periods"]],
            [7, 3],
        )

    def test_weekly_lengths_by_default_and_an_empty_list_skips(self) -> None:
        cases = ((14, (7, 14)), (30, (7, 14, 21, 28, 30)), (10, (7, 10)), (5, (5,)))
        for test_periods, lengths in cases:
            with self.subTest(test_periods=test_periods):
                config = _config(test_periods=test_periods)
                self.assertIsNone(config.mde_test_periods)
                self.assertEqual(config.design.mde_test_periods, lengths)
        skipped = _config(mde_test_periods=[])

        self.assertEqual(skipped.mde_test_periods, ())
        self.assertEqual(skipped.design.mde_test_periods, ())

    def test_a_length_above_the_design_window_is_rejected_in_days(self) -> None:
        with self.assertRaisesRegex(
            ValueError,
            r"test length 8 exceeds `test_periods` \(7\); .* no day the holdout "
            "was selected on is a test day",
        ):
            _config(mde_test_periods=[3, 8])

    def test_reasons_and_errors_use_geo_words(self) -> None:
        design = design_geo_study(_config(holdout_share=0.99, mde_test_periods=[7]))
        table = design.mde_by_test_periods
        assert table is not None

        self.assertEqual(table.loc[0, "status"], "infeasible")
        self.assertIn("smallest geo exposed", table.loc[0, "reason"])
        self.assertIn(
            "smallest geo exposed", design.to_dict()["mde_by_test_periods"][0]["reason"]
        )
        malformed: list[Any] = [0, 7.0, True]
        for bad in malformed:
            with self.subTest(bad=bad):
                with self.assertRaisesRegex(ValueError, "`mde_test_periods` must hold"):
                    _config(mde_test_periods=[bad])


class PlotTest(TestCase):
    def test_draws_both_design_figures_in_the_geolift_style_and_geo_words(
        self,
    ) -> None:
        design = design_geo_study(_config(inference=None, mde_test_periods=[7, 3]))
        with mock.patch.object(
            DesignResult, "figures", autospec=True, side_effect=DesignResult.figures
        ) as figures:
            power, mde = design.figures()
            design.figures(style="classic", labels={"donor_units": "Markets"})

        first, second = figures.call_args_list
        self.assertEqual(first.kwargs["style"], "geolift")
        self.assertEqual(first.kwargs["labels"]["treated_units"], "Holdout Geos")
        self.assertEqual(second.kwargs["style"], "classic")
        self.assertEqual(second.kwargs["labels"]["donor_units"], "Markets")
        self.assertIn("Holdout Geos", power.layout.title.text)
        self.assertEqual(mde.layout.xaxis.title.text, "Test Length (Days)")

    def test_a_failed_length_is_noted_in_geo_words(self) -> None:
        design = design_geo_study(_config(holdout_share=0.99, mde_test_periods=[7]))
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", SCMToolsWarning)
            power, mde = design.figures()

        for fig in (power, mde):
            title = fig.layout.title.text.replace("<br>", " ")
            self.assertIn("smallest geo exposed", title)
            self.assertNotIn("other arm", title)


class MdeWindowsTest(TestCase):
    def test_past_windows_pass_through_and_name_the_source(self) -> None:
        # The whole 50-day panel holds 30 training days and three 5-day windows.
        config = _config(
            evaluation_end_ds=None, test_periods=5, mde_windows=3, inference=None
        )
        result = design_geo_study(config)

        self.assertEqual(config.design.mde_windows, 3)
        self.assertEqual(result.detectability.mde_windows_used, 3)
        self.assertEqual(result.provenance["mde_windows"], 3)
        self.assertEqual(result.to_dict()["provenance"]["mde_windows"], 3)
        self.assertIn(
            " two-sided · GSDID_noTW, bootstrap CI, 3 windows", result.summary()
        )

    def test_a_short_history_falls_back_to_one_fit_in_day_terms(self) -> None:
        with self.assertWarnsRegex(SCMToolsWarning, "days needed"):
            result = design_geo_study(_config(mde_windows=4, inference=None))

        self.assertEqual(result.detectability.mde_windows_used, 1)
        self.assertIn(
            "the history holds 1 of the 4 MDE windows (58 days needed, 37 "
            "available); the MDE falls back to the one-fit MDE.",
            result.validity_warnings,
        )
        self.assertIn(", 1 window\n", result.summary() + "\n")

    def test_a_count_below_one_is_rejected(self) -> None:
        with self.assertRaisesRegex(ValueError, "`mde_windows` must be a positive"):
            _config(mde_windows=0)

    def test_the_few_treated_units_warning_names_the_treated_geos(self) -> None:
        core = (
            "only 3 treated units: with fewer than 6, the multi-window MDE or its "
            "power curve may be optimistic."
        )
        for intervention, arm in (
            (Intervention.GO_DARK, "holdout"),
            (Intervention.LAUNCH, "exposed"),
        ):
            with self.subTest(intervention=intervention):
                self.assertEqual(
                    _geo_text(core, intervention),
                    f"only 3 {arm} geos: with fewer than 6, the multi-window MDE or "
                    "its power curve may be optimistic.",
                )


class FixedHoldoutTest(TestCase):
    def test_fixing_the_searched_holdout_reproduces_its_evaluation(self) -> None:
        clt = [Placebo(ci_method="clt")]
        for intervention in Intervention:
            with self.subTest(intervention.value):
                searched = design_geo_study(
                    _config(intervention=intervention, inference=clt)
                )
                fixed = design_geo_study(
                    _config(
                        intervention=intervention,
                        inference=clt,
                        holdout_share=None,
                        holdout_geos=list(reversed(searched.holdout_geos)),
                    )
                )
                record = fixed.to_dict()

                self.assertEqual(fixed.assignment_status, "assigned")
                self.assertEqual(
                    (fixed.holdout_geos, fixed.exposed_geos),
                    (searched.holdout_geos, searched.exposed_geos),
                )
                self.assertEqual(fixed.detectability.status, "estimated")
                self.assertIsNotNone(fixed.detectability.relative_mde)
                self.assertEqual(
                    record["detectability"], searched.to_dict()["detectability"]
                )
                self.assertEqual(fixed.specification, searched.specification)
                self.assertIsNone(record["requested_holdout_share"])
                self.assertEqual(
                    fixed.realized_holdout_share, searched.realized_holdout_share
                )

    def test_invalid_holdout_geos_raise(self) -> None:
        cases: list[tuple[dict[str, Any], type[Exception], str]] = [
            ({"holdout_geos": []}, ValueError, "at least one geo"),
            ({"holdout_geos": "3"}, TypeError, "list of geo IDs"),
            ({"holdout_geos": [3, 3]}, ValueError, "`holdout_geos` contains duplicate"),
            ({"holdout_geos": [3, 99]}, ValueError, r"\[99\] are not panel geos"),
            ({"holdout_geos": [3], "excluded_geos": [3]}, ValueError, "also excluded"),
            (
                {"holdout_geos": [3], "holdout_share": 0.2},
                ValueError,
                r"leave \['holdout_share'\] unset",
            ),
            (
                {"holdout_geos": [3], "forced_exposed_geos": [4]},
                ValueError,
                r"leave \['forced_exposed_geos'\] unset",
            ),
            (
                {"holdout_geos": [3], "min_holdout_geos": 4},
                ValueError,
                r"leave \['min_holdout_geos'\] unset",
            ),
        ]
        for overrides, error, message in cases:
            with self.subTest(overrides=overrides):
                with self.assertRaisesRegex(error, message):
                    _config(**{"holdout_share": None, **overrides})

    def test_a_holdout_geo_without_volume_is_infeasible_in_holdout_terms(
        self,
    ) -> None:
        kwargs = scenarios()["zero_volume_GO_DARK"]
        kwargs.update(holdout_share=None, holdout_geos=[3, 12])
        result = design_geo_study(GeoDesignConfig(**kwargs))

        self.assertEqual(result.assignment_status, "infeasible")
        self.assertIn(
            "holdout geos [12] have no positive training volume",
            result.assignment_reason or "",
        )


def _example_design(**overrides: Any) -> GeoDesignResult:
    """A GO_DARK design on the simulated example panel's history."""
    panel = overrides.pop("panel", None)
    panel = simulated_example_panel() if panel is None else panel
    overrides.setdefault("intervention", Intervention.GO_DARK)
    return design_geo_study(
        GeoDesignConfig(
            panel=panel[panel["date"] <= "2030-11-16"],
            outcome_var="conversions",
            geo_var="geo",
            date_var="date",
            training_periods=56,
            test_periods=14,
            **overrides,
        )
    )


def _geos(first: int, last: int) -> str:
    return ", ".join(f"com-{n}" for n in range(first, last + 1))


def _fallback_notes(texts: Iterable[object]) -> list[str]:
    return [str(text) for text in texts if "GO_DARK default" in str(text)]


class NumpyDeprecationTest(TestCase):
    def test_the_walkthrough_design_raises_no_deprecation_warning(self) -> None:
        with warnings.catch_warnings():
            warnings.simplefilter("error", DeprecationWarning)
            _example_design(
                holdout_share=0.20,
                forced_exposed_geos=["com-2007"],
                effect_sizes=[0.05, 0.10],
                effect_scale="relative",
            )


class CallTagTest(TestCase):
    def test_an_engine_error_reads_as_geolift_once(self) -> None:
        with self.assertRaises(ValueError) as caught:
            _config(confidence_level=1.5)

        self.assertEqual(
            str(caught.exception),
            "GeoLift: `confidence_level` must be strictly between 0 and 1; got 1.5.",
        )

    def test_only_scmtools_warnings_are_reworded(self) -> None:
        numpy_text = "The 'generic' unit for NumPy timedelta is deprecated."

        def noisy(run: Any) -> Any:
            def wrapped(*args: Any) -> Any:
                warnings.warn(numpy_text, DeprecationWarning, stacklevel=2)
                warnings.warn("2 units have no volume.", SCMToolsWarning, stacklevel=2)
                return run(*args)

            return wrapped

        choices = design_geo_candidates(_config(), methods=("factor",), n_candidates=1)
        cases = {
            "design": (
                mock.patch.object(
                    design_module, "design_study", noisy(design_module.design_study)
                ),
                lambda: design_geo_study(_config(max_geo_share=1.0)),
            ),
            "candidate": (
                mock.patch.object(
                    candidates_module,
                    "evaluate_design_candidate",
                    noisy(candidates_module.evaluate_design_candidate),
                ),
                lambda: evaluate_geo_design_candidate(
                    choices, choices.candidates[0].candidate_id
                ),
            ),
        }
        for name, (patch, run) in cases.items():
            with (
                self.subTest(name),
                patch,
                warnings.catch_warnings(record=True) as caught,
            ):
                warnings.simplefilter("always")
                run()
                seen = {(w.category, str(w.message)) for w in caught}

                self.assertIn((DeprecationWarning, numpy_text), seen)
                self.assertIn(
                    (SCMToolsWarning, "GeoLift: 2 geos have no volume."), seen
                )


class GoDarkDefaultsTest(TestCase):
    def test_a_default_design_holds_out_no_geo_at_a_fifth_of_the_share(
        self,
    ) -> None:
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            result = _example_design(holdout_share=0.20)
        panel = simulated_example_panel()
        window = result.window
        train = panel[panel["date"].between(window.training_start, window.training_end)]
        shares = train.groupby("geo")["conversions"].sum()
        shares /= shares.sum()

        self.assertEqual(result.assignment_status, "assigned")
        self.assertLess(shares[list(result.holdout_geos)].max(), 0.20 / 5)
        # So the holdout needs at least six geos to reach its share.
        self.assertGreaterEqual(len(result.holdout_geos), 6)
        self.assertIsNone(result.provenance["min_holdout_geos"])
        self.assertEqual(result.provenance["max_geo_share"], 0.20 / 5)
        self.assertEqual(_fallback_notes(w.message for w in caught), [])

    def test_an_unmeetable_default_falls_back_to_the_design_without_it(
        self,
    ) -> None:
        with self.assertWarnsRegex(
            SCMToolsWarning,
            r"dropped the GO_DARK default max_geo_share=0\.04: ",
        ) as caught:
            fallback = design_geo_study(_config())
        explicit = design_geo_study(_config(max_geo_share=1.0))
        choices = design_geo_candidates(_config(), methods=("factor",), n_candidates=1)
        evaluated = evaluate_geo_design_candidate(
            choices, choices.candidates[0].candidate_id
        )

        self.assertEqual(
            fallback.validity_warnings[-1],
            str(caught.warning).removeprefix("GeoLift: "),
        )
        self.assertEqual(fallback.holdout_geos, explicit.holdout_geos)
        self.assertEqual(
            fallback.realized_holdout_share, explicit.realized_holdout_share
        )
        self.assertIsNone(fallback.provenance["max_geo_share"])
        self.assertEqual(explicit.validity_warnings, ())
        self.assertEqual(
            choices.candidates[0].design.holdout_geos, fallback.holdout_geos
        )
        self.assertEqual(len(_fallback_notes(evaluated.validity_warnings)), 1)

    def test_a_failed_selection_never_falls_back(self) -> None:
        # One predicate for both entry points: only an infeasible search is the
        # cap's doing, so a failed selection never reruns or blames it.
        real_study = design_module.design_study
        real_candidates = candidates_module.design_candidates

        def failing(run: Any, reason: str) -> Any:
            def wrapped(design: Any, **kwargs: Any) -> Any:
                result = run(design, **kwargs)
                if hasattr(result, "assignment_status"):
                    return replace(
                        result,
                        assignment_status="search_failed",
                        assignment_reason=reason,
                    )
                return replace(
                    result, status="search_failed", reason=reason, candidates=()
                )

            return wrapped

        for reason in (
            "LinAlgError: Singular matrix",
            "best-of-n found no assignment with a usable validation MDE",
            "search exhausted: the selector stopped without a split",
        ):
            with self.subTest(reason=reason):
                with (
                    mock.patch.object(
                        design_module,
                        "design_study",
                        side_effect=failing(real_study, reason),
                    ) as study,
                    mock.patch.object(
                        candidates_module,
                        "design_candidates",
                        side_effect=failing(real_candidates, reason),
                    ) as candidates,
                    warnings.catch_warnings(record=True) as caught,
                ):
                    warnings.simplefilter("always")
                    design = design_geo_study(_config())
                    choices = design_geo_candidates(
                        _config(), methods=("factor",), n_candidates=1
                    )

                self.assertEqual(study.call_count, 1)
                self.assertEqual(candidates.call_count, 1)
                self.assertEqual(design.assignment_status, "search_failed")
                self.assertEqual(choices.status, "search_failed")
                self.assertEqual(_fallback_notes(w.message for w in caught), [])
                self.assertIsNone(choices._note)

    def test_a_forced_geo_over_the_default_cap_names_the_default(self) -> None:
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            design = _example_design(
                holdout_share=0.20, forced_holdout_geos=["com-2007"], inference=None
            )

        [guard] = [str(w.message) for w in caught if "despite" in str(w.message)]
        self.assertIn("`max_geo_share` (GO_DARK default 0.04)", guard)
        self.assertIn("com-2007", design.holdout_geos)

    def test_small_average_amounts_keep_three_significant_digits(self) -> None:
        for value, text in ((35.4712, "35.47"), (1.0, "1.00"), (0.001234, "0.00123")):
            with self.subTest(value):
                self.assertEqual(design_module._amount(value), text)

    def test_explicit_values_are_kept_and_never_fall_back(self) -> None:
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            strict = design_geo_study(_config(max_geo_share=0.04))
            floored = design_geo_study(_config(min_holdout_geos=2))

        self.assertEqual(strict.assignment_status, "infeasible")
        self.assertEqual(strict.provenance["max_geo_share"], 0.04)
        [note] = _fallback_notes(w.message for w in caught)
        self.assertIn("default max_geo_share=0.04: the search could not meet it", note)
        self.assertEqual(floored.provenance["min_holdout_geos"], 2)
        self.assertIsNone(floored.provenance["max_geo_share"])

    def test_assignment_hashes_record_the_cap_that_was_applied(self) -> None:
        # Pinned from master before the GO_DARK default cap: an unchanged hash
        # means a persisted assignment still matches.
        no_cap_at_5 = "e8092d278318c4e18cf878909edef38c120d90cf423392a5bbb65b7699c9ca83"
        no_cap_at_20 = (
            "1289ab45e66fc2821895bad007c35e65c00beaff5a2d4d32469d810b7302cf1e"
        )
        explicit = "40ac57e0e2160ffe132969385e871520dedaf28a278db26c287758911b7409fa"
        launch = "bc93c37e3f7d246953ed87357398dac8c10cb6f356564fa7d32d27cae20bbf56"
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            designs = {
                "capped": _example_design(holdout_share=0.20, inference=None),
                "fallback": _example_design(holdout_share=0.05, inference=None),
                "explicit": _example_design(
                    holdout_share=0.20, max_geo_share=1.0, inference=None
                ),
                "launch": _example_design(
                    holdout_share=0.20,
                    intervention=Intervention.LAUNCH,
                    inference=None,
                ),
            }
        hashes = {
            name: design.provenance["assignment_hash"]
            for name, design in designs.items()
        }

        self.assertEqual(designs["capped"].provenance["max_geo_share"], 0.04)
        self.assertIsNone(designs["fallback"].provenance["max_geo_share"])
        self.assertEqual(len(set(hashes.values())), 4)
        # The applied cap is in the hash, so the default cap moves a hash that
        # master recorded without one; dropping it after a fallback does not.
        self.assertNotEqual(hashes["capped"], no_cap_at_20)
        self.assertEqual(hashes["fallback"], no_cap_at_5)
        # The documented caveat: `max_geo_share=1.0` draws master's no-cap
        # holdout but records the cap, so its hash differs from master's.
        self.assertEqual(
            designs["explicit"].holdout_geos,
            ("com-2007", "com-2022", "com-2025"),
        )
        self.assertNotEqual(hashes["explicit"], no_cap_at_20)
        self.assertEqual(hashes["explicit"], explicit)
        self.assertEqual(hashes["launch"], launch)

    def test_launch_and_a_fixed_holdout_take_no_defaults(self) -> None:
        go_dark = _config()
        launch = _config(intervention="LAUNCH")
        fixed = _config(holdout_share=None, holdout_geos=[0, 2, 5])
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            result = design_geo_study(launch)

        self.assertIsNone(go_dark.design.min_cost_arm_units)
        self.assertEqual(go_dark.design.max_unit_share, 0.04)
        self.assertIsNone(go_dark.min_holdout_geos)
        self.assertIsNone(go_dark.max_geo_share)
        for config in (launch, fixed):
            self.assertIsNone(config.design.min_cost_arm_units)
            self.assertIsNone(config.design.max_unit_share)
        self.assertEqual(
            list(result.treated_geos), BASE["arms_LAUNCH"]["treated_unit_ids"]
        )
        self.assertEqual(_fallback_notes(w.message for w in caught), [])


class SmallLaunchTest(TestCase):
    """A LAUNCH that holds out most of the volume keeps large geos unexposed."""

    def _shares(self, result: GeoDesignResult) -> pd.Series:
        panel = simulated_example_panel()
        window = result.window
        train = panel[panel["date"].between(window.training_start, window.training_end)]
        shares = train.groupby("geo")["conversions"].sum()
        return shares / shares.sum()

    def test_no_exposed_geo_holds_a_fifth_of_the_exposed_share(self) -> None:
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            result = _example_design(holdout_share=0.75, intervention="LAUNCH")
            before = _example_design(
                holdout_share=0.75, intervention="LAUNCH", max_geo_share=1.0
            )
        shares = self._shares(result)

        self.assertEqual(result.assignment_status, "assigned")
        self.assertGreaterEqual(shares[list(before.exposed_geos)].max(), 0.05)
        self.assertLess(shares[list(result.exposed_geos)].max(), 0.05)
        large = result.provenance["large_geos_held_out"]
        self.assertEqual(set(large), set(shares.index[shares >= 0.05]))
        self.assertLessEqual(set(large), set(result.holdout_geos))
        self.assertAlmostEqual(result.provenance["max_exposed_geo_share"], 0.05)
        self.assertEqual(result.provenance["forced_holdout_geos"], ())
        self.assertNotIn("large_geos_held_out", before.provenance)
        self.assertEqual(_fallback_notes(w.message for w in caught), [])

    def test_a_forced_exposed_geo_stays_exposed(self) -> None:
        largest = self._shares(
            _example_design(holdout_share=0.75, intervention="LAUNCH")
        ).idxmax()
        result = _example_design(
            holdout_share=0.75, intervention="LAUNCH", forced_exposed_geos=[largest]
        )

        self.assertIn(largest, result.exposed_geos)
        self.assertNotIn(largest, result.provenance["large_geos_held_out"])

    def test_candidates_apply_the_limit_too(self) -> None:
        config = _config(intervention="LAUNCH", holdout_share=0.6, inference=[])
        choices = design_geo_candidates(config, methods=("random",), n_candidates=2)
        single = design_geo_study(config)
        for design in (single, *(c.design for c in choices.candidates)):
            self.assertEqual(
                design.provenance.get("large_geos_held_out"),
                single.provenance.get("large_geos_held_out"),
            )

    def test_saved_launch_distinguishes_large_and_forced_holdouts(self) -> None:
        panel = simulated_example_panel()
        config = GeoDesignConfig(
            panel=panel[panel["date"] <= "2030-11-16"],
            outcome_var="conversions",
            geo_var="geo",
            date_var="date",
            training_periods=56,
            test_periods=14,
            intervention=Intervention.LAUNCH,
            holdout_share=0.75,
            forced_holdout_geos=["com-2007"],
            inference=[],
        )
        single = design_geo_study(config)
        choices = design_geo_candidates(config, methods=("random",), n_candidates=2)
        self.assertTrue(choices.candidates)
        large = list(single.provenance["large_geos_held_out"])
        self.assertTrue(large)
        self.assertNotIn("com-2007", large)
        for result in (single, choices):
            record = result.to_dict()
            self.assertEqual(record, json.loads(result.to_json()))
            provenance = record["provenance"]
            self.assertEqual(provenance["forced_holdout_geos"], ["com-2007"])
            self.assertEqual(provenance["large_geos_held_out"], large)
            self.assertEqual(provenance["max_exposed_geo_share"], 0.05)
        self.assertIsNone(choices.to_dict()["provenance"]["assignment_hash"])
        restored = design_geo_study(
            replace(
                config,
                forced_holdout_geos=single.to_dict()["provenance"][
                    "forced_holdout_geos"
                ],
            )
        )
        self.assertEqual(restored.holdout_geos, single.holdout_geos)
        self.assertEqual(
            restored.provenance["assignment_hash"], single.provenance["assignment_hash"]
        )
        saved = json.loads(choices.to_json())["candidates"]
        for candidate, row in zip(choices.candidates, saved, strict=True):
            self.assertEqual(
                row["design"]["provenance"],
                json.loads(json.dumps(candidate.design.provenance)),
            )

    def test_no_assignment_does_not_claim_automatic_holdouts(self) -> None:
        panel = simulated_example_panel()
        config = GeoDesignConfig(
            panel=panel[panel["date"] <= "2030-11-16"],
            outcome_var="conversions",
            geo_var="geo",
            date_var="date",
            training_periods=300,
            test_periods=14,
            intervention=Intervention.LAUNCH,
            holdout_share=0.75,
            forced_holdout_geos=["com-2007"],
            inference=[],
        )
        single = design_geo_study(config)
        choices = design_geo_candidates(config, methods=("random",), n_candidates=2)
        self.assertFalse(single.holdout_geos)
        self.assertFalse(choices.candidates)
        for provenance in (
            single.provenance,
            json.loads(single.to_json())["provenance"],
            json.loads(choices.to_json())["provenance"],
        ):
            self.assertEqual(list(provenance["forced_holdout_geos"]), ["com-2007"])
            self.assertNotIn("large_geos_held_out", provenance)
            self.assertNotIn("max_exposed_geo_share", provenance)

    def test_a_limit_the_search_cannot_meet_is_dropped_with_a_note(self) -> None:
        # Six similar geos: each holds more than a fifth of the exposed share.
        config = _config(intervention="LAUNCH", holdout_share=0.8, inference=[])
        with self.assertWarnsRegex(
            SCMToolsWarning, "dropped the LAUNCH default that holds out geos"
        ):
            fallback = design_geo_study(config)
        explicit = design_geo_study(replace(config, max_geo_share=1.0))

        self.assertEqual(fallback.assignment_status, "assigned")
        self.assertEqual(fallback.exposed_geos, explicit.exposed_geos)
        self.assertNotIn("large_geos_held_out", fallback.provenance)
        self.assertNotIn("large_geos_held_out", fallback.to_dict()["provenance"])
        self.assertNotIn("max_exposed_geo_share", fallback.to_dict()["provenance"])
        self.assertIn("LAUNCH default", fallback.validity_warnings[-1])
        self.assertIn("above holdout_share=0.8", fallback.validity_warnings[-1])

    def test_a_launch_that_exposes_most_geos_has_no_limit(self) -> None:
        for share in (0.2, 0.5):
            with self.subTest(share=share):
                default = _example_design(holdout_share=share, intervention="LAUNCH")
                self.assertNotIn("large_geos_held_out", default.provenance)

    def test_a_ceiling_the_caller_sets_turns_the_limit_off(self) -> None:
        # The ceiling keeps large geos exposed, so the default must not hold them out.
        result = _example_design(
            holdout_share=0.75, intervention="LAUNCH", max_geo_outcome=1e12
        )
        self.assertNotIn("large_geos_held_out", result.provenance)
        self.assertEqual(result.provenance["max_geo_outcome"], 1e12)
        self.assertEqual(
            json.loads(result.to_json())["provenance"]["max_geo_outcome"], 1e12
        )

    def test_a_geo_below_the_callers_floor_is_not_held_out(self) -> None:
        # The largest geo by volume has few conversions, and the floor rules it out.
        base = _example_design(holdout_share=0.75, intervention="LAUNCH")
        largest = self._shares(base).idxmax()
        panel = simulated_example_panel()
        panel["volume"] = panel["conversions"]
        panel["conversions"] = panel["conversions"].astype(float)
        panel.loc[panel["geo"] == largest, "conversions"] /= 20
        window = base.window
        train = panel["date"].between(window.training_start, window.training_end)
        low = panel[train & (panel["geo"] == largest)]["conversions"].sum()
        result = _example_design(
            panel=panel,
            holdout_share=0.75,
            intervention="LAUNCH",
            volume_var="volume",
            min_geo_outcome=float(low) + 1,
        )

        self.assertIn(largest, result.exposed_geos)
        large = result.provenance["large_geos_held_out"]
        self.assertGreater(len(large), 0)
        self.assertNotIn(largest, large)

    def test_a_malformed_panel_still_reports_its_own_error(self) -> None:
        config = _config(intervention="LAUNCH", holdout_share=0.75)
        broken = config.panel.rename(columns={config.outcome_var: "other"})
        with self.assertRaisesRegex(ValueError, config.outcome_var):
            design_geo_study(replace(config, panel=broken))


class SummaryTest(TestCase):
    design: GeoDesignResult

    @classmethod
    def setUpClass(cls) -> None:
        cls.design = _example_design(
            holdout_share=0.20,
            forced_exposed_geos=["com-2007"],
            effect_sizes=[0.05, 0.10],
            effect_scale="relative",
            max_geo_share=1.0,
        )

    def test_a_design_reads_in_reader_words(self) -> None:
        found = self.design.detectability
        mde = found.mde
        assert mde is not None and found.relative_mde is not None
        relative, average = found.relative_mde_interval, found.average_mde_interval
        assert relative is not None and average is not None
        self.assertEqual(
            self.design.summary(),
            "Holdout search  succeeded: found a holdout that meets the constraints\n"
            "                (possible outcomes: succeeded, too little history, no feasible holdout,\n"
            "                search failed)\n"
            "Intervention    GO_DARK\n"
            "Holdout geos    4: com-2008, com-2020, com-2022, com-2025\n"
            "Donor geos      21: com-2001, com-2002, com-2003, com-2004, com-2005, "
            "com-2006,\n"
            "                com-2007, com-2009, com-2010, com-2011, com-2012, "
            "com-2013, com-2014,\n"
            "                com-2015, com-2016, com-2017, com-2018, com-2019, "
            "com-2021, com-2023,\n"
            "                com-2024\n"
            "Holdout share   26.7% of training volume\n"
            f"Estimator       {DEFAULT_ESTIMATORS[1]}, the default\n"
            "                the MDE assumes it; analysis chooses by rolling-origin "
            "cross-validation\n"
            "Training fit    RMSE 27.97 (1.59% of baseline)\n"
            "Test effect     -0.04% on the assumed-null test days\n"
            "Donor weights   com-2014 0.179, com-2009 0.146, com-2012 0.146, "
            "com-2018 0.129, com-2003 0.116, … and 16 more\n"
            f"Power analysis  succeeded: MDE {found.relative_mde:.2%} relative / "
            f"{mde.average_mde:,.2f} per geo per day · 95% interval "
            f"{relative[0]:.2%} to {relative[1]:.2%} relative / "
            f"{average[0]:,.2f} to {average[1]:,.2f} per geo per day · 80% power · "
            "95% two-sided · GSDID_noTW, bootstrap CI, 4 windows\n"
            "                (possible outcomes: succeeded, MDE out of reach, not run, fit failed,\n"
            "                no standard error, inference failed, inference turned off)\n"
            "Power           5.00% relative effect: 99.99% power · "
            "10.00% relative effect: 100% power",
        )
        self.assertEqual(repr(self.design), self.design.summary())

    def test_fit_rows_drop_unavailable_values_and_rank_weights_by_magnitude(
        self,
    ) -> None:
        found = self.design.detectability
        assert found.mde is not None
        design = replace(
            self.design,
            detectability=replace(
                found,
                pre_period_relative_rmse=None,
                mde=replace(found.mde, relative_att=None),
                unit_weights=(
                    ("com-2001", 0.0),
                    ("com-2002", 0.25),
                    ("com-2003", 0.75),
                    ("com-2004", -0.5),
                ),
            ),
        )
        lines = design.summary().splitlines()

        self.assertIn(f"Training fit    RMSE {found.pre_period_rmse:.4g}", lines)
        self.assertIn(
            "Donor weights   com-2003 0.750, com-2004 -0.500, com-2002 0.250", lines
        )
        self.assertFalse(any(line.startswith("Test effect") for line in lines))

    def test_a_long_holdout_and_a_rejected_relative_scale(self) -> None:
        found = self.design.detectability
        assert found.mde is not None
        mde = replace(
            found.mde,
            average_mde=24.0,
            power=0.8,
            alpha=0.05,
            estimator="SDIDModel",
            inference_method="bootstrap",
            ci_method="clt",
            degrees_of_freedom=24,
        )
        holdout = tuple(f"com-{2001 + i}" for i in range(32))
        design = replace(
            self.design,
            holdout_geos=holdout,
            treated_geos=holdout,
            detectability=replace(
                found,
                relative_mde=None,
                relative_mde_interval=None,
                average_mde_interval=(20.0, 30.0),
                relative_status="rejected",
                relative_reason="relative SE 1e-07 is below the floor 1e-06",
                power_curve=(),
                power_curve_reason="the relative scale is rejected",
                mde=mde,
            ),
        )
        lines = design.summary().splitlines()
        self.assertEqual(
            lines[4:9],
            [
                f"Holdout geos    32: {_geos(2001, 2006)},",
                f"                {_geos(2007, 2013)},",
                f"                {_geos(2014, 2020)},",
                f"                {_geos(2021, 2027)},",
                "                com-2028, com-2029, com-2030, … and 2 more",
            ],
        )
        self.assertLessEqual(max(len(line) for line in lines[4:9]), 88)
        self.assertEqual(
            lines[-5:],
            [
                "Power analysis  succeeded: MDE relative unavailable / 24.00 per geo "
                "per day · 95% interval 20.00 to 30.00 per geo per day · "
                "80% power · 95% two-sided · GSDID_noTW, bootstrap CI, 4 windows",
                "                (possible outcomes: succeeded, MDE out of reach, not "
                "run, fit failed,",
                "                no standard error, inference failed, inference turned "
                "off)",
                "                relative MDE not reported: relative SE 1e-07 is below "
                "the floor 1e-06",
                "Power           unavailable: the relative scale is rejected",
            ],
        )

    def test_an_unreachable_target_reads_its_peak_in_reader_words(self) -> None:
        found = replace(
            self.design.detectability,
            status="unreachable",
            relative_mde=None,
            mde_peak=(("average", 56.97, 0.222), ("relative", 0.0428, 0.222)),
        )
        tail = " · 80% power · 95% two-sided · GSDID_noTW, bootstrap CI, 4 windows"
        cases = [
            (
                found,
                "power peaks at 22% at 4.28% relative / 56.97 per geo per day" + tail,
            ),
            (
                replace(found, aggregation_method="sum"),
                "power peaks at 22% at 4.28% relative / 56.97 per day, summed over "
                "the holdout geos" + tail,
            ),
            (
                replace(found, mde_peak=(("average", math.inf, 0.5),)),
                "power only approaches 50% as the effect grows" + tail,
            ),
        ]
        for detectability, line in cases:
            with self.subTest(line=line):
                design = replace(self.design, detectability=detectability)
                self.assertIn(
                    f"\nPower analysis  MDE out of reach: {line}\n", design.summary()
                )

    def test_one_sided_tests_name_their_direction(self) -> None:
        found = self.design.detectability
        assert found.mde is not None
        for ci_tails, words in (
            ("lower", "90% one-sided, increase"),
            ("upper", "90% one-sided, decrease"),
        ):
            with self.subTest(ci_tails):
                design = replace(
                    self.design,
                    detectability=replace(
                        found, mde=replace(found.mde, ci_tails=ci_tails, alpha=0.1)
                    ),
                )
                self.assertIn(f" · 80% power · {words} · ", design.summary())

    def test_an_mde_without_an_inference_method_names_no_ci(self) -> None:
        found = self.design.detectability
        assert found.mde is not None
        design = replace(
            self.design,
            detectability=replace(found, mde=replace(found.mde, inference_method=None)),
        )
        line = next(
            line
            for line in design.summary().splitlines()
            if line.startswith("Power analysis")
        )

        self.assertTrue(line.endswith(" · 95% two-sided · GSDID_noTW, 4 windows"))
        self.assertNotIn(" CI", line)

    def test_an_unknown_window_count_is_left_out(self) -> None:
        design = replace(
            self.design,
            detectability=replace(self.design.detectability, mde_windows_used=None),
        )
        line = next(
            line
            for line in design.summary().splitlines()
            if line.startswith("Power analysis")
        )

        self.assertTrue(line.endswith(" · 95% two-sided · GSDID_noTW, bootstrap CI"))

    def test_a_chosen_estimator_reads_without_the_default_line(self) -> None:
        spec = {**self.design.specification, "estimator_default": False}
        lines = replace(self.design, specification=spec).summary().splitlines()

        self.assertIn(f"Estimator       {spec['estimator']}", lines)
        self.assertFalse(any("rolling-origin" in line for line in lines))

    def test_summed_geos_read_per_day_over_the_treated_arm(self) -> None:
        found = self.design.detectability
        for intervention, arm in (
            (Intervention.GO_DARK, "holdout"),
            (Intervention.LAUNCH, "exposed"),
        ):
            with self.subTest(intervention):
                design = replace(
                    self.design,
                    intervention=intervention,
                    detectability=replace(found, aggregation_method="sum"),
                )
                self.assertIn(
                    f" per day, summed over the {arm} geos · 80% power",
                    design.summary(),
                )

    def test_power_reads_each_effect_in_its_scale(self) -> None:
        found = self.design.detectability
        average = replace(
            found, effect_scale="average", power_curve=((10.0, 0.875), (20.0, 1.0))
        )
        cases = [
            (
                found,
                "Power           5.00% relative effect: 99.99% power · "
                "10.00% relative effect: 100% power",
            ),
            (
                average,
                "Power           10.00 per geo per day: 87.5% power · "
                "20.00 per geo per day: 100% power",
            ),
            (
                replace(average, aggregation_method="sum"),
                "Power           10.00 per day, summed over the holdout geos: 87.5% "
                "power · 20.00 per day, summed over the holdout geos: 100% power",
            ),
            (
                replace(found, power_curve=(), power_curve_reason="no effects given"),
                "Power           unavailable: no effects given",
            ),
        ]
        for detectability, line in cases:
            with self.subTest(line):
                design = replace(self.design, detectability=detectability)
                self.assertEqual(design.summary().splitlines()[-1], line)

    def test_launch_names_the_exposed_arm_and_the_donors(self) -> None:
        design = design_geo_study(_config(intervention="LAUNCH", inference=[]))
        lines = design.summary().splitlines()
        exposed = next(line for line in lines if line.startswith("Exposed geos"))
        donors = next(line for line in lines if line.startswith("Donor geos"))

        self.assertTrue(exposed.startswith("Exposed geos          "))
        self.assertTrue(donors.startswith("Donor geos (holdout)  "))
        self.assertIn(str(design.treated_geos[0]), exposed)

    def test_an_infeasible_design(self) -> None:
        design = _example_design(holdout_share=0.95, forced_exposed_geos=["com-2007"])
        reason = (
            "eligible holdout volume 1.35016e+06 is below the target 1.40226e+06 "
            "(0.95 of 1.47606e+06)"
        )
        self.assertEqual(
            design.summary(),
            f"Holdout search  no feasible holdout: {reason}\n"
            "                (possible outcomes: succeeded, too little history, no feasible holdout,\n"
            "                search failed)\n"
            "Intervention    GO_DARK\n"
            "Holdout geos    0\n"
            "Donor geos      0\n"
            "Holdout share   unavailable\n"
            "Estimator       unavailable\n"
            "Power analysis  not run: no holdout to evaluate\n"
            "                (possible outcomes: succeeded, MDE out of reach, not run, fit failed,\n"
            "                no standard error, inference failed, inference turned off)",
        )


class RandomGeoDesignTest(TestCase):
    def test_both_interventions_map_sampling_settings_and_forced_geos(self) -> None:
        for intervention in ("LAUNCH", "GO_DARK"):
            with self.subTest(intervention=intervention):
                config = _config(
                    intervention=intervention,
                    design_method="random",
                    random_seed=42,
                    budget_aware=True,
                    inference=[],
                )
                result = design_geo_study(config)
                self.assertEqual(result.assignment_status, "assigned")
                self.assertEqual(config.design.random_seed, 42)
                self.assertEqual(result.provenance["design_method"], "random")
                assert result.realized_holdout_share is not None
                assert config.holdout_share is not None
                self.assertGreaterEqual(
                    result.realized_holdout_share, config.holdout_share
                )
                self.assertEqual(
                    result.holdout_geos,
                    result.treated_geos
                    if intervention == "GO_DARK"
                    else result.donor_geos,
                )

    def test_fixed_holdout_rejects_sampling_settings(self) -> None:
        for overrides in ({"design_method": "random"}, {"n_shortlist": 2}):
            with (
                self.subTest(overrides=overrides),
                self.assertRaisesRegex(ValueError, "sampling settings"),
            ):
                _config(holdout_share=None, holdout_geos=[0], **overrides)


class BestOfNGeoDesignTest(TestCase):
    def test_default_shortlist_size_matches_core(self) -> None:
        config = _config()
        self.assertEqual(config.n_shortlist, 5)
        self.assertEqual(config.design.n_shortlist, 5)

    def test_both_interventions_validate_with_geo_presets(self) -> None:
        for intervention in ("LAUNCH", "GO_DARK"):
            with self.subTest(intervention=intervention):
                config = _config(
                    intervention=intervention,
                    design_method="best_of_n",
                    n_designs=6,
                    n_shortlist=2,
                    estimator="SC",
                    budget_aware=True,
                    inference=[Placebo(ci_method="clt")],
                )
                result = design_geo_study(config)
                self.assertEqual(result.assignment_status, "assigned")
                self.assertEqual(config.design.validation_periods, 7)
                self.assertEqual(result.provenance["n_designs"], 6)
                self.assertEqual(config.design.n_shortlist, 2)
                self.assertEqual(result.provenance["n_shortlist"], 2)
                self.assertEqual(
                    json.loads(result.to_json())["provenance"]["n_shortlist"], 2
                )
                assert result.realized_holdout_share is not None
                assert config.holdout_share is not None
                self.assertGreaterEqual(
                    result.realized_holdout_share, config.holdout_share
                )
                self.assertEqual(len(result.design.assignment_trials), 6)
                record = json.loads(result.to_json())
                self.assertNotIn("candidate_methods", record["provenance"])
                trials = record["assignment_trials"]
                self.assertEqual({trial["method"] for trial in trials}, {"random"})
                shortlisted = {
                    tuple(trial["treated_geos"])
                    for trial in trials
                    if trial["shortlisted"]
                }
                self.assertLessEqual(len(shortlisted), config.n_shortlist)
                for trial, core in zip(trials, result.design.assignment_trials):
                    for key in (
                        "validation_att",
                        "validation_relative_att",
                        "point_score",
                        "shortlisted",
                    ):
                        self.assertEqual(trial[key], core[key])
                    if not trial["shortlisted"]:
                        self.assertEqual(trial["status"], "not_evaluated")
                        self.assertIsNone(trial["score"])
                        self.assertIsNone(trial["inference_method"])
                self.assertEqual(
                    trials[0]["treated_geos"],
                    list(result.design.assignment_trials[0]["treated_unit_ids"]),
                )


class GeoDesignCandidatesTest(TestCase):
    def test_mixed_methods_preserve_both_interventions_and_geo_constraints(
        self,
    ) -> None:
        for intervention in ("LAUNCH", "GO_DARK"):
            with self.subTest(intervention=intervention):
                panel = _config().panel.copy()
                panel["unit"] = panel["unit"].map(lambda unit: f"com-{500 + unit}")
                config = _config(
                    panel=panel,
                    intervention=intervention,
                    inference=[Placebo(ci_method="clt")],
                    excluded_geos=["com-502"],
                    forced_holdout_geos=["com-500"],
                    forced_exposed_geos=["com-501"],
                    max_geo_share=0.25,
                    volume_var="conversions",
                )
                choices = design_geo_candidates(
                    config,
                    methods=(
                        "factor",
                        scmtools.CandidateMethod("random", budget_aware=True),
                    ),
                    n_candidates=3,
                )
                self.assertEqual(choices.status, "complete")
                self.assertEqual(choices.requested_candidates, 3)
                self.assertEqual(
                    sum(trial["method"] == "factor" for trial in choices.trials), 1
                )
                for candidate in choices.candidates:
                    design = candidate.design
                    self.assertIn("com-500", design.holdout_geos)
                    self.assertIn("com-501", design.exposed_geos)
                    self.assertNotIn(
                        "com-502", design.holdout_geos + design.exposed_geos
                    )
                    self.assertEqual(
                        design.treated_geos,
                        design.holdout_geos
                        if intervention == "GO_DARK"
                        else design.exposed_geos,
                    )
                    self.assertEqual(
                        candidate.candidate_id, design.provenance["assignment_hash"]
                    )
                    self.assertEqual(design.detectability.status, "not_evaluated")
                    power = next(
                        line
                        for line in design.summary().splitlines()
                        if line.startswith("Power analysis")
                    )
                    self.assertEqual(power.split(maxsplit=2)[2], "not run")
                best = choices.best
                assert best is not None
                evaluated = evaluate_geo_design_candidate(choices, best.candidate_id)
                self.assertEqual(evaluated.holdout_geos, best.design.holdout_geos)
                self.assertEqual(
                    evaluated.provenance["assignment_hash"], best.candidate_id
                )
                self.assertEqual(evaluated.detectability.status, "estimated")
                self.assertIn("candidate_sources", evaluated.provenance)
                saved = SavedSettings.from_design(
                    evaluated,
                    start_time=datetime.fromisoformat("2025-03-01T00:00:00-08:00"),
                    end_time=datetime.fromisoformat("2025-03-08T00:00:00-08:00"),
                )
                self.assertEqual(
                    saved.holdout_geos, tuple(map(str, evaluated.holdout_geos))
                )

    def test_geo_serialization_maps_candidate_and_trial_ids(self) -> None:
        choices = design_geo_candidates(
            _config(), methods=("factor", "random"), n_candidates=3
        )
        record = json.loads(choices.to_json())
        self.assertEqual(record["schema_version"], 3)
        self.assertEqual(record["status"], choices.status)
        self.assertEqual(
            record["volume_denominator"],
            choices.candidates[0].design.volume_denominator,
        )
        ids = {candidate.candidate_id for candidate in choices.candidates}
        self.assertEqual(
            {candidate["candidate_id"] for candidate in record["candidates"]}, ids
        )
        self.assertTrue(all(trial["candidate_id"] in ids for trial in record["trials"]))
        self.assertTrue(
            all(
                "treated_geos" in trial and "treated_unit_ids" not in trial
                for trial in record["trials"]
            )
        )
        self.assertNotIn("panel", record)
        self.assertIsNone(choices.best)

    def test_fixed_holdout_and_unknown_choice_do_not_generate_new_assignments(
        self,
    ) -> None:
        fixed = _config(holdout_share=None, holdout_geos=[0])
        with self.assertRaisesRegex(ValueError, "fixes one assignment"):
            design_geo_candidates(fixed)
        choices = design_geo_candidates(_config(), methods=("factor",), n_candidates=1)
        with self.assertRaisesRegex(ValueError, "unknown geo design candidate"):
            evaluate_geo_design_candidate(choices, "missing")

    def test_factor_exhaustion_and_infeasibility_use_geo_results(self) -> None:
        choices = design_geo_candidates(_config(), methods=("factor",), n_candidates=5)
        self.assertEqual(choices.status, "partial")
        self.assertEqual(choices.termination, "methods_exhausted")
        self.assertEqual(choices.draws, 1)
        impossible = design_geo_candidates(_config(holdout_share=0.99))
        self.assertEqual(impossible.status, "infeasible")
        self.assertEqual(impossible.draws, 0)
        self.assertIn("geo", impossible.reason or "")

    def test_geo_config_rejects_candidate_methods(self) -> None:
        for method in ("factor", "best_of_n"):
            with (
                self.subTest(method=method),
                self.assertRaisesRegex(TypeError, "candidate_methods"),
            ):
                _config(design_method=method, candidate_methods=("factor", "random"))
