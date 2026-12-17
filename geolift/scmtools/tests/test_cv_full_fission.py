# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import unittest
import warnings
from collections.abc import Callable, Sequence
from dataclasses import replace
from typing import Any, cast
from unittest import mock

import numpy as np
import pandas as pd

from ..configs import StudyConfig
from ..datasets import load_abadie_et_al_2010
from ..exceptions import SCMToolsWarning
from ..selection.cv import full_fission
from ..selection.cv._common import ModelName
from ..selection.cv._multinomial import equal_multinomial
from ..selection.cv.full_fission import _full_fission_split, full_fission_mse_objective
from ..selection.cv.select import DEFAULT_CANDIDATES

_SDID_FAMILY: tuple[ModelName, ...] = ("SDID", "SDID_noTW", "GSDID", "GSDID_noTW")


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


def _treated_post(study: StudyConfig, panel: pd.DataFrame) -> pd.Series:
    return (panel["treated"] == 1) & (panel["day"] >= study.treatment_ds)


def _with_treated_post(
    study: StudyConfig, change: Callable[[pd.Series], pd.Series]
) -> StudyConfig:
    panel = study.panel.copy()
    post = _treated_post(study, panel)
    panel.loc[post, "conversions"] = change(panel.loc[post, "conversions"])
    return replace(study, panel=panel)


class FullFissionTest(unittest.TestCase):
    def _assert_scores_ignore_treated_post_outcomes(
        self, study: StudyConfig, candidates: Sequence[ModelName]
    ) -> None:
        changed = [
            _with_treated_post(study, lambda y: y * 2),
            _with_treated_post(study, lambda y: y + 1e4),
            _with_treated_post(study, lambda y: y * 0),
        ]
        for model in candidates:
            expected = full_fission.full_fission_fold_mses(model, study=study)
            for other in changed:
                with self.subTest(model=model):
                    self.assertEqual(
                        full_fission.full_fission_fold_mses(model, study=other),
                        expected,
                    )

    def test_split_conserves_counts(self) -> None:
        study = _study()
        folds = _full_fission_split(
            study.panel,
            K=5,
            rng=np.random.default_rng(0),
            outcome_var=study.outcome_var,
            date_var=study.date_var,
            treatment_var=study.treatment_var,
        )
        original = np.rint(study.panel[study.outcome_var]).astype(np.int64)
        held_out_sum = np.zeros(len(original), dtype=np.int64)
        for train in folds["train"]:
            held_out_sum += original - train[study.outcome_var].to_numpy(dtype=np.int64)
        np.testing.assert_array_equal(held_out_sum, original)

    def test_split_is_seed_deterministic(self) -> None:
        study = _study()
        kwargs = {
            "K": 3,
            "outcome_var": study.outcome_var,
            "date_var": study.date_var,
            "treatment_var": study.treatment_var,
        }
        first = _full_fission_split(
            study.panel, rng=np.random.default_rng(42), **kwargs
        )
        second = _full_fission_split(
            study.panel, rng=np.random.default_rng(42), **kwargs
        )
        for first_train, second_train in zip(first["train"], second["train"]):
            pd.testing.assert_frame_equal(first_train, second_train)

    def test_split_warns_only_on_non_count_outcomes(self) -> None:
        study = _study()
        kwargs = {
            "K": 3,
            "outcome_var": study.outcome_var,
            "date_var": study.date_var,
            "treatment_var": study.treatment_var,
        }
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            _full_fission_split(study.panel, rng=np.random.default_rng(0), **kwargs)
        revenue = study.panel.assign(conversions=study.panel["conversions"] + 0.25)
        with self.assertWarnsRegex(SCMToolsWarning, "suited to count outcomes"):
            _full_fission_split(revenue, rng=np.random.default_rng(0), **kwargs)

    def test_split_matches_standard_numpy_wheels(self) -> None:
        """Pieces recorded with `rng.multinomial` from the numpy 2.5.4 manylinux
        x86_64 wheel; this runs on fbcode's numpy 2.2.1, which draws them differently."""
        panel = load_abadie_et_al_2010()
        panel = panel[panel["year"].between(1982, 1996)].reset_index(drop=True)
        folds = _full_fission_split(
            panel,
            K=5,
            rng=np.random.default_rng(0),
            outcome_var="cigsale",
            date_var="year",
            treatment_var="california",
        )
        row = panel.index[(panel["statename"] == "Delaware") & (panel["year"] == 1986)]
        pieces = [142 - int(train.loc[row[0], "cigsale"]) for train in folds["train"]]
        self.assertEqual(pieces, [19, 28, 37, 26, 32])
        self.assertEqual(
            equal_multinomial(np.random.default_rng(4), 3622, 2).tolist(), [1910, 1712]
        )
        self.assertEqual(
            equal_multinomial(np.random.default_rng(1), 100_000, 5).tolist(),
            [19926, 19817, 20083, 20028, 20146],
        )

    def test_k_below_two_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "`K` must be at least 2"):
            full_fission_mse_objective("SC", study=_study(), K=1)

    def test_failed_fold_warns_and_scores_infinity(self) -> None:
        with (
            mock.patch.object(
                full_fission, "build_model", side_effect=ValueError("fit failed")
            ),
            self.assertWarnsRegex(SCMToolsWarning, "Full-fission CV failed for SC"),
        ):
            score = full_fission_mse_objective("SC", study=_study())
        self.assertEqual(score, float("inf"))

    def test_row_order_preserves_fold_scores(self) -> None:
        study = _study()
        shuffled = replace(study, panel=study.panel.sample(frac=1, random_state=7))
        self.assertEqual(
            full_fission.full_fission_fold_mses("SDID", study=study),
            full_fission.full_fission_fold_mses("SDID", study=shuffled),
        )

    def test_treated_post_outcomes_leave_fold_scores_unchanged(self) -> None:
        self._assert_scores_ignore_treated_post_outcomes(_study(), DEFAULT_CANDIDATES)

    def test_treated_post_outcomes_leave_native_multi_treated_scores_unchanged(
        self,
    ) -> None:
        self._assert_scores_ignore_treated_post_outcomes(
            _study(n_treated=3), _SDID_FAMILY
        )

    def test_no_candidate_reads_the_treated_post_placeholder(self) -> None:
        """The split sets treated post-period outcomes to 0; replacing that by 1e6
        in every training fold gives the same scores."""
        study = _study()
        split = full_fission._full_fission_split

        def placeholder(panel: pd.DataFrame, **kwargs: Any) -> dict[str, list]:
            folds = split(panel, **kwargs)
            for train in folds["train"]:
                train.loc[_treated_post(study, train), "conversions"] = 1e6
            return folds

        for model in DEFAULT_CANDIDATES:
            expected = full_fission.full_fission_fold_mses(model, study=study)
            with mock.patch.object(
                full_fission, "_full_fission_split", side_effect=placeholder
            ):
                got = full_fission.full_fission_fold_mses(model, study=study)
            with self.subTest(model=model):
                self.assertEqual(got, expected)

    def test_matches_golden_score(self) -> None:
        score = full_fission_mse_objective("ASC_noInt", study=_study())
        self.assertAlmostEqual(score, 10.649197939911526, places=10)

    def test_duplicated_treated_unit_does_not_rescale_score(self) -> None:
        """`KEY_PREDICTED` is the per-period treated mean, so the held-out target
        must be a mean too. Summing across treated units would inflate it by the
        treated-unit count and dominate the residual."""
        single = _study()
        duplicate = single.panel[single.panel["market"] == "treated"].copy()
        duplicate["market"] = "treated_2"
        multi = StudyConfig(
            panel=cast(
                pd.DataFrame, pd.concat([single.panel, duplicate], ignore_index=True)
            ),
            outcome_var="conversions",
            unit_id_var="market",
            date_var="day",
            treatment_var="treated",
            treatment_ds=single.treatment_ds,
        )
        single_score = full_fission_mse_objective("SDID", study=single)
        multi_score = full_fission_mse_objective("SDID", study=multi)
        self.assertLess(multi_score, 2 * single_score)
