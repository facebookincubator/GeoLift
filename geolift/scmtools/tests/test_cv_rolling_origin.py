# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import unittest
from typing import Any
from unittest import mock

import numpy as np
import pandas as pd

from ..configs import StudyConfig
from ..exceptions import SCMToolsWarning
from ..selection.cv import rolling_origin
from ..selection.cv._common import backdated_study, FoldFailure
from ..selection.cv.rolling_origin import (
    rolling_origin_fold_mses,
    rolling_origin_mse_objective,
)
from ..utils.constants import KEY_OBSERVED, KEY_PREDICTED, TREATED_COL


def _study(*, n_pre: int = 40, n_post: int = 5) -> StudyConfig:
    rng = np.random.default_rng(20260817)
    dates = pd.date_range("2025-01-01", periods=n_pre + n_post, freq="D")
    latent = rng.poisson(50, size=len(dates)).astype(float)
    rows: list[dict[str, object]] = []
    for unit, treated, scale in (
        ("treated", 1, 1.05),
        ("donor_0", 0, 0.85),
        ("donor_1", 0, 0.95),
        ("donor_2", 0, 1.00),
        ("donor_3", 0, 1.10),
        ("donor_4", 0, 1.20),
        ("donor_5", 0, 1.30),
    ):
        counts = np.rint(scale * latent + rng.poisson(5, size=len(dates)))
        for date, count in zip(dates, counts):
            rows.append(
                {
                    "market": unit,
                    "day": date,
                    "conversions": float(count),
                    "treated": treated,
                }
            )
    return StudyConfig(
        panel=pd.DataFrame(rows),
        outcome_var="conversions",
        unit_id_var="market",
        date_var="day",
        treatment_var="treated",
        treatment_ds=dates[n_pre],
    )


class _FakeModel:
    def __init__(self, dates: pd.DatetimeIndex) -> None:
        observed = pd.DataFrame(
            {TREATED_COL: np.arange(len(dates), dtype=float)}, index=dates
        )
        predicted = pd.DataFrame({TREATED_COL: np.zeros(len(dates))}, index=dates)
        self.main_results = {KEY_OBSERVED: observed, KEY_PREDICTED: predicted}

    def fit(self, *, study: StudyConfig) -> None:
        pass


class RollingOriginTest(unittest.TestCase):
    def test_constructs_folds_and_scores_only_fixed_windows(self) -> None:
        study = _study(n_pre=12, n_post=2)
        dates = pd.date_range("2025-01-01", periods=14, freq="D")
        cutoffs: list[pd.Timestamp] = []

        def record_study(
            base: StudyConfig, cutoff: pd.Timestamp, **kwargs: object
        ) -> StudyConfig:
            self.assertIsInstance(cutoff, pd.Timestamp)
            cutoffs.append(cutoff)
            return base

        with (
            mock.patch.object(
                rolling_origin,
                "backdated_study",
                side_effect=record_study,
            ),
            mock.patch.object(
                rolling_origin,
                "build_model",
                return_value=_FakeModel(dates),
            ),
        ):
            score = rolling_origin_mse_objective(
                "SC", study=study, block_size=2, n_folds=3
            )

        self.assertEqual(
            cutoffs,
            [
                pd.Timestamp("2025-01-07"),
                pd.Timestamp("2025-01-09"),
                pd.Timestamp("2025-01-11"),
            ],
        )
        expected = np.mean(
            [
                np.mean([10.0**2, 11.0**2]),
                np.mean([8.0**2, 9.0**2]),
                np.mean([6.0**2, 7.0**2]),
            ]
        )
        self.assertAlmostEqual(score, expected)

    def test_skips_fold_without_training_data(self) -> None:
        study = _study(n_pre=2, n_post=1)
        with mock.patch.object(rolling_origin, "build_model") as build:
            score = rolling_origin_mse_objective(
                "SC", study=study, block_size=2, n_folds=1
            )
        self.assertEqual(score, float("inf"))
        build.assert_not_called()

    def test_folds_see_only_periods_through_their_window(self) -> None:
        study = _study(n_pre=12, n_post=2)
        seen: list[tuple[pd.Timestamp, pd.Timestamp]] = []

        def record(
            base: StudyConfig, cutoff: pd.Timestamp, **kwargs: Any
        ) -> StudyConfig:
            fold = backdated_study(base, cutoff, **kwargs)
            seen.append((fold.panel["day"].max(), cutoff))
            return fold

        dates = pd.date_range("2025-01-01", periods=14, freq="D")
        with (
            mock.patch.object(rolling_origin, "backdated_study", side_effect=record),
            mock.patch.object(
                rolling_origin, "build_model", return_value=_FakeModel(dates)
            ),
        ):
            rolling_origin_fold_mses("SC", study=study, block_size=2, n_folds=3)

        self.assertEqual(len(seen), 3)
        self.assertEqual(
            seen, [(start + pd.Timedelta(days=1), start) for _, start in seen]
        )

    def test_one_failed_fold_fails_the_candidate(self) -> None:
        dates = pd.date_range("2025-01-01", periods=45, freq="D")

        def second_fold_fails() -> Any:
            return mock.patch.object(
                rolling_origin,
                "build_model",
                side_effect=[_FakeModel(dates), ValueError("fit failed")],
            )

        with second_fold_fails():
            with self.assertRaisesRegex(FoldFailure, "fold 1: ValueError: fit failed"):
                rolling_origin_fold_mses("SC", study=_study(), n_folds=2)
        with (
            second_fold_fails(),
            self.assertWarnsRegex(SCMToolsWarning, "Rolling-origin CV failed for SC"),
        ):
            score = rolling_origin_mse_objective("SC", study=_study(), n_folds=2)
        self.assertEqual(score, float("inf"))

    def test_all_failed_folds_return_infinity(self) -> None:
        with mock.patch.object(
            rolling_origin,
            "build_model",
            side_effect=ValueError("fit failed"),
        ):
            score = rolling_origin_mse_objective("SC", study=_study(), n_folds=2)
        self.assertEqual(score, float("inf"))

    def test_matches_experimental_golden_score(self) -> None:
        """Pins the GSDID_noTW score, which reflects the donor-only DiD form this
        objective scores, folds that end at their window, and the unpenalized
        intercept in GSDID's ridge with its exact leave-one-out CV."""
        score = rolling_origin_mse_objective("GSDID_noTW", study=_study())
        self.assertAlmostEqual(score, 7.835828663124902, places=10)


class BackdatedStudyWindowTest(unittest.TestCase):
    def test_empty_pseudo_post_window_raises(self) -> None:
        study = _study(n_pre=10, n_post=2)
        for n_post, cutoff in ((0, study.pre_periods[5]), (2, study.treatment_ds)):
            with self.subTest(n_post=n_post):
                with self.assertRaisesRegex(ValueError, "pseudo-post window is empty"):
                    backdated_study(study, cutoff, n_post=n_post)
