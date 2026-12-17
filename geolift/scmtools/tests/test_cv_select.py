# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import unittest
from typing import Any, cast
from unittest import mock

import numpy as np
import pandas as pd

from ..configs import StudyConfig
from ..exceptions import SCMToolsWarning
from ..inference.config import Placebo
from ..methods import _sdid_estimation, sdid_model
from ..selection.cv import full_fission, select
from ..selection.cv._common import CVScore, ModelName
from ..selection.cv.select import select_estimator_by_cv


def _study(n_treated: int = 1) -> StudyConfig:
    rng = np.random.default_rng(20260817)
    dates = pd.date_range("2025-01-01", periods=45, freq="D")
    latent = rng.poisson(50, size=len(dates)).astype(float)
    rows: list[dict[str, object]] = []
    for index, (unit, scale) in enumerate(
        (
            ("treated", 1.05),
            ("donor_0", 0.85),
            ("donor_1", 0.95),
            ("donor_2", 1.00),
            ("donor_3", 1.10),
            ("donor_4", 1.20),
            ("donor_5", 1.30),
        )
    ):
        counts = np.rint(scale * latent + rng.poisson(5, size=len(dates)))
        for date, count in zip(dates, counts):
            rows.append(
                {
                    "market": unit,
                    "day": date,
                    "conversions": float(count),
                    "treated": int(index < n_treated),
                }
            )
    return StudyConfig(
        panel=pd.DataFrame(rows),
        outcome_var="conversions",
        unit_id_var="market",
        date_var="day",
        treatment_var="treated",
        treatment_ds=dates[40],
    )


class _FakeModel:
    def fit(self, *, study: StudyConfig) -> None:
        pass


class SelectEstimatorTest(unittest.TestCase):
    def test_default_candidates_depend_on_treated_units(self) -> None:
        single: tuple[ModelName, ...] = (
            "SC",
            "SC_noInt",
            "ASC",
            "ASC_noInt",
            "SDID",
            "SDID_noTW",
            "GSDID",
            "GSDID_noTW",
        )
        multi: tuple[ModelName, ...] = ("SDID", "SDID_noTW", "GSDID", "GSDID_noTW")
        for n_treated, expected in ((1, single), (2, multi), (5, multi)):
            with (
                self.subTest(n_treated=n_treated),
                mock.patch.object(
                    select,
                    "score_cv_candidate",
                    side_effect=lambda name, **kwargs: CVScore(name, float("inf")),
                ) as score,
            ):
                selected = select_estimator_by_cv(
                    _study(n_treated),
                    objective="rolling_origin",
                )
            self.assertEqual(tuple(row.model for row in selected.candidates), expected)
            self.assertEqual(
                tuple(call.args[0] for call in score.call_args_list), expected
            )

    def test_explicit_candidates_override_both_defaults(self) -> None:
        candidates: tuple[ModelName, ...] = ("ASC_noInt", "SC")
        for n_treated in (1, 2):
            with (
                self.subTest(n_treated=n_treated),
                mock.patch.object(
                    select,
                    "score_cv_candidate",
                    side_effect=lambda name, **kwargs: CVScore(name, float("inf")),
                ),
            ):
                selected = select_estimator_by_cv(
                    _study(n_treated),
                    candidates=candidates,
                    objective="rolling_origin",
                )
            self.assertEqual(
                tuple(row.model for row in selected.candidates),
                candidates,
            )

    def test_no_usable_candidate_returns_empty_selection(self) -> None:
        with (
            mock.patch.object(
                select,
                "score_cv_candidate",
                return_value=CVScore("SC", 1.0),
            ),
            mock.patch.object(
                select,
                "build_model",
                side_effect=ValueError("refit failed"),
            ),
            self.assertWarnsRegex(SCMToolsWarning, "Full-pre refit failed for SC"),
        ):
            selected = select_estimator_by_cv(
                _study(),
                candidates=("SC",),
                objective="rolling_origin",
            )
        self.assertIsNone(selected.estimator)
        self.assertIsNone(selected.model)
        self.assertEqual(selected.score, float("inf"))
        self.assertIn("no candidate", selected.error)
        self.assertIn("refit failed", selected.candidates[0].error)

    def test_refits_in_score_order_and_stops_at_the_first_success(self) -> None:
        with (
            mock.patch.object(
                select,
                "score_cv_candidate",
                side_effect=[
                    CVScore("SC", 3.0),
                    CVScore("ASC", 1.0),
                    CVScore("SDID", 2.0),
                ],
            ),
            mock.patch.object(
                select, "build_model", return_value=_FakeModel()
            ) as build_model,
        ):
            selected = select_estimator_by_cv(
                _study(),
                candidates=("SC", "ASC", "SDID"),
                objective="rolling_origin",
            )
        self.assertEqual(selected.estimator, "ASC")
        self.assertEqual(selected.score, 1.0)
        self.assertTrue(build_model.call_args.kwargs["diagnostics"])
        self.assertEqual([call.args[0] for call in build_model.call_args_list], ["ASC"])
        self.assertEqual([row.score for row in selected.candidates], [3.0, 1.0, 2.0])

    def test_a_failed_refit_tries_the_next_lowest_score(self) -> None:
        failing = mock.Mock()
        failing.fit.side_effect = ValueError("cannot refit")
        with (
            mock.patch.object(
                select,
                "score_cv_candidate",
                side_effect=[
                    CVScore("SC", 3.0),
                    CVScore("ASC", 1.0),
                    CVScore("SDID", 2.0),
                ],
            ),
            mock.patch.object(
                select, "build_model", side_effect=[failing, _FakeModel()]
            ) as build_model,
            self.assertWarnsRegex(SCMToolsWarning, "Full-pre refit failed for ASC"),
        ):
            selected = select_estimator_by_cv(
                _study(),
                candidates=("SC", "ASC", "SDID"),
                objective="rolling_origin",
                diagnostics=False,
                inference=cast(Any, (spec for spec in [Placebo()])),
            )
        self.assertEqual(selected.estimator, "SDID")
        self.assertEqual(
            [call.args[0] for call in build_model.call_args_list], ["ASC", "SDID"]
        )
        self.assertEqual(
            [call.kwargs["inference"] for call in build_model.call_args_list],
            [(Placebo(),), (Placebo(),)],
        )
        for call in build_model.call_args_list:
            self.assertFalse(call.kwargs["diagnostics"])
        self.assertIn("cannot refit", selected.candidates[1].error)
        self.assertEqual(selected.candidates[0].error, "")

    def test_bad_arguments_raise_before_any_scoring(self) -> None:
        cases: tuple[tuple[dict[str, Any], type[Exception]], ...] = (
            ({"candidates": (), "objective": "rolling_origin"}, ValueError),
            ({"candidates": ("SC",), "objective": "bogus"}, ValueError),
            (
                {"candidates": ("SC",), "objective": "rolling_origin", "block_size": 0},
                ValueError,
            ),
            ({"candidates": ("SC",), "objective": "full_fission", "K": 1}, ValueError),
            ({"candidates": ("SC",), "objective": "full_fission", "K": 2.5}, TypeError),
            (
                {
                    "candidates": ("SC",),
                    "objective": "rolling_origin",
                    "confidence_level": 1.5,
                },
                ValueError,
            ),
        )
        for kwargs, error in cases:
            with (
                self.subTest(**kwargs),
                mock.patch.object(select, "score_cv_candidate") as score,
                mock.patch.object(select, "build_model") as build_model,
            ):
                with self.assertRaises(error):
                    select_estimator_by_cv(_study(), **kwargs)
                score.assert_not_called()
                build_model.assert_not_called()

    def test_unscored_candidate_is_not_refit(self) -> None:
        with (
            mock.patch.object(
                select,
                "score_cv_candidate",
                side_effect=[
                    CVScore("SC", float("inf"), error="fold 0: failed"),
                    CVScore("ASC", 2.0),
                ],
            ),
            mock.patch.object(
                select, "build_model", return_value=_FakeModel()
            ) as build_model,
        ):
            selected = select_estimator_by_cv(
                _study(),
                candidates=("SC", "ASC"),
                objective="rolling_origin",
            )
        build_model.assert_called_once()
        self.assertEqual(selected.estimator, "ASC")
        self.assertEqual(selected.candidates[0].error, "fold 0: failed")

    def test_release_models_drops_winner(self) -> None:
        with (
            mock.patch.object(
                select,
                "score_cv_candidate",
                return_value=CVScore("SC", 1.0),
            ),
            mock.patch.object(
                select,
                "build_model",
                return_value=_FakeModel(),
            ),
        ):
            selected = select_estimator_by_cv(
                _study(),
                candidates=("SC",),
                objective="rolling_origin",
            )
        self.assertIsNotNone(selected.model)
        selected.release_models()
        self.assertIsNone(selected.model)

    def test_fold_reuse_matches_independent_scores_in_reverse_order(self) -> None:
        study = _study(2)
        candidates: tuple[ModelName, ...] = ("GSDID_noTW", "GSDID", "SDID_noTW", "SDID")
        for objective in ("rolling_origin", "full_fission"):
            options: dict[str, Any] = dict(
                study=study, objective=objective, n_folds=2, K=2
            )
            expected = [select.score_cv_candidate(c, **options) for c in candidates]
            with (
                self.subTest(objective=objective),
                mock.patch.object(
                    _sdid_estimation,
                    "_runCVforUnitRegularization",
                    wraps=_sdid_estimation._runCVforUnitRegularization,
                ) as penalties,
                mock.patch.object(
                    sdid_model,
                    "prep_data_for_modeling",
                    wraps=sdid_model.prep_data_for_modeling,
                ) as prepare,
                mock.patch.object(
                    full_fission,
                    "_full_fission_split",
                    wraps=full_fission._full_fission_split,
                ) as split,
            ):
                selected = select_estimator_by_cv(
                    candidates=candidates, inference=[], diagnostics=False, **options
                )
                self.assertEqual(selected.candidates, expected)
                self.assertEqual(prepare.call_count, 3)
                self.assertEqual(penalties.call_count, 3)  # two folds and final fit
                self.assertEqual(split.call_count, int(objective == "full_fission"))

    def test_matches_scoreboards_and_winners(self) -> None:
        """Pins each family's recorded score per objective; each objective's
        winner follows from them."""
        expected_by_objective: dict[
            select.CVObjective, tuple[str, dict[str, float]]
        ] = {
            "rolling_origin": (
                "GSDID_noTW",
                {
                    "SC": 8.160837155505046,
                    "ASC_noInt": 9.152514688156442,
                    "SDID": 8.334265329940314,
                    "GSDID": 8.462399513753454,
                    "GSDID_noTW": 7.835828663129108,
                },
            ),
            "full_fission": (
                "SDID",
                {
                    "SC": 10.784432949166687,
                    "ASC_noInt": 10.649197939911526,
                    "SDID": 9.960550607128063,
                    "GSDID": 9.962251098005376,
                    "GSDID_noTW": 10.360330927366581,
                },
            ),
        }
        # PyPI builds move only full_fission GSDID_noTW, by 1.25e-4 relative.
        drifts = {("full_fission", "GSDID_noTW")}
        for objective, (winner, expected) in expected_by_objective.items():
            with self.subTest(objective=objective):
                selected = select_estimator_by_cv(
                    _study(),
                    candidates=("SC", "ASC_noInt", "SDID", "GSDID", "GSDID_noTW"),
                    objective=objective,
                    inference=[],
                )
                self.assertEqual(selected.estimator, winner)
                self.assertAlmostEqual(
                    selected.score,
                    expected[winner],
                    delta=5e-3 if (objective, winner) in drifts else 5e-9,
                )
                self.assertEqual(
                    {row.model for row in selected.candidates}, set(expected)
                )
                for row in selected.candidates:
                    self.assertAlmostEqual(
                        row.score,
                        expected[row.model],
                        delta=5e-3 if (objective, row.model) in drifts else 5e-9,
                    )
                    self.assertEqual(row.error, "")
