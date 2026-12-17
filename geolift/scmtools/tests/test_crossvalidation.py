# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for `utils/crossvalidation.py` (HoldoutSplitter + CrossValidationResult)."""

from unittest import TestCase

import numpy as np
import pandas as pd

from ..utils.crossvalidation import CrossValidationResult, HoldoutSplitter


def _frame(n_rows: int = 5, n_cols: int = 3) -> tuple[pd.DataFrame, pd.Series]:
    df = pd.DataFrame(
        np.arange(n_rows * n_cols).reshape(n_rows, n_cols),
        columns=[f"x{c}" for c in range(n_cols)],
    )
    ser = pd.Series(np.arange(n_rows), name="y")
    return df, ser


class HoldoutSplitterTest(TestCase):
    def test_leave_one_out_covers_each_row_exactly_once(self) -> None:
        df, ser = _frame(n_rows=5)
        splits = list(HoldoutSplitter(df, ser, holdout_len=1))
        self.assertEqual(len(splits), 5)
        held_out = []
        for df_train, df_holdout, _ser_train, ser_holdout in splits:
            self.assertEqual(df_holdout.shape[0], 1)
            self.assertEqual(df_train.shape[0], 4)
            self.assertEqual(ser_holdout.shape[0], 1)
            # train and holdout partition the original rows.
            self.assertEqual(set(df_train.index) | set(df_holdout.index), set(df.index))
            self.assertEqual(set(df_train.index) & set(df_holdout.index), set())
            held_out.append(df_holdout.index[0])
        self.assertEqual(sorted(held_out), list(df.index))

    def test_block_holdout_count_and_size(self) -> None:
        df, ser = _frame(n_rows=5)
        splits = list(HoldoutSplitter(df, ser, holdout_len=2))
        # n_rows - holdout_len + 1 = 4 walk-forward blocks.
        self.assertEqual(len(splits), 4)
        for _, df_holdout, _, ser_holdout in splits:
            self.assertEqual(df_holdout.shape[0], 2)
            self.assertEqual(ser_holdout.shape[0], 2)

    def test_mismatched_rows_raises(self) -> None:
        df, ser = _frame(n_rows=5)
        with self.assertRaisesRegex(ValueError, "same number of rows"):
            HoldoutSplitter(df, ser.iloc[:4])

    def test_invalid_holdout_len_raises(self) -> None:
        df, ser = _frame(n_rows=5)
        with self.assertRaisesRegex(ValueError, "at least 1"):
            HoldoutSplitter(df, ser, holdout_len=0)
        with self.assertRaisesRegex(ValueError, "less than df.shape"):
            HoldoutSplitter(df, ser, holdout_len=5)

    def test_reiteration_restarts(self) -> None:
        df, ser = _frame(n_rows=4)
        splitter = HoldoutSplitter(df, ser, holdout_len=1)
        first = [s[1].index[0] for s in splitter]
        second = [s[1].index[0] for s in splitter]
        self.assertEqual(first, second)


class CrossValidationResultTest(TestCase):
    def setUp(self) -> None:
        self.lambdas = np.array([0.1, 1.0, 10.0, 100.0])
        self.errors_mean = np.array([1.0, 0.5, 0.6, 2.0])  # min at lambda=1.0
        self.errors_se = np.array([0.2, 0.2, 0.2, 0.2])
        self.cv = CrossValidationResult(
            lambdas=self.lambdas,
            errors_mean=self.errors_mean,
            errors_se=self.errors_se,
        )

    def test_min_error_lambda(self) -> None:
        self.assertEqual(self.cv.best_lambda(min_1se=False), 1.0)

    def test_one_se_rule_returns_largest_within_one_se(self) -> None:
        # threshold = 0.5 + 0.2 = 0.7 → {lambda=1.0 (0.5), lambda=10.0 (0.6)};
        # largest within 1 SE is 10.0.
        self.assertEqual(self.cv.best_lambda(min_1se=True), 10.0)

    def test_one_se_default(self) -> None:
        self.assertEqual(self.cv.best_lambda(), 10.0)
