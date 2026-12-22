# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Cross-validation utilities for penalized / augmented SC lambda selection.

`ASCModel` uses them to choose the ridge-augmentation penalty by
leave-one-period-out walk-forward CV."""

from __future__ import annotations

from collections.abc import Iterator
from dataclasses import dataclass

import numpy as np
import pandas as pd


class HoldoutSplitter:
    """Iterator over walk-forward holdout splits for cross-validation.

    Progressively removes a contiguous block of `holdout_len` rows, advancing
    the block start by one row per iteration: leave-one-period-out when
    `holdout_len=1`. Yields `(df_train, df_holdout, ser_train, ser_holdout)`
    for each split; there are `n_rows - holdout_len + 1` splits in total."""

    def __init__(self, df: pd.DataFrame, ser: pd.Series, holdout_len: int = 1) -> None:
        """
        Parameters:
            df (pd.DataFrame): rows are the time dimension to split over.
            ser (pd.Series): aligned series split alongside `df` (same rows).
            holdout_len (int): block length removed each iteration. Defaults
                to 1 (leave-one-period-out).

        Raises:
            ValueError: if `df` and `ser` differ in row count, if
                `holdout_len < 1`, or if `holdout_len >= df.shape[0]`.
        """
        if df.shape[0] != ser.shape[0]:
            raise ValueError("`df` and `ser` must have the same number of rows.")
        if holdout_len < 1:
            raise ValueError("`holdout_len` must be at least 1.")
        if holdout_len >= df.shape[0]:
            raise ValueError("`holdout_len` must be less than df.shape[0].")
        self.df = df
        self.ser = ser
        self.holdout_len = holdout_len
        self.idx = 0

    def holdout_slices(self) -> Iterator[slice]:
        """Yield the same blocks by position for callers working on arrays."""
        for start in range(len(self.df) - self.holdout_len + 1):
            yield slice(start, start + self.holdout_len)

    def __iter__(self) -> HoldoutSplitter:
        self.idx = 0
        return self

    def __next__(self) -> tuple[pd.DataFrame, pd.DataFrame, pd.Series, pd.Series]:
        if (self.idx + self.holdout_len) > self.df.shape[0]:
            raise StopIteration
        holdout = slice(self.idx, self.idx + self.holdout_len)
        df_holdout = self.df.iloc[holdout]
        ser_holdout = self.ser.iloc[holdout]
        df_train = self.df.drop(index=self.df.index[holdout])
        ser_train = self.ser.drop(index=self.ser.index[holdout])
        self.idx += 1
        return df_train, df_holdout, ser_train, ser_holdout


@dataclass
class CrossValidationResult:
    """Per-lambda CV error curve, with lambda selection.

    `lambdas`, `errors_mean`, and `errors_se` are aligned 1-D arrays (the mean
    and standard error of the CV error at each lambda)."""

    lambdas: np.ndarray
    errors_mean: np.ndarray
    errors_se: np.ndarray

    def best_lambda(self, min_1se: bool = True) -> float:
        """Return the chosen lambda.

        With `min_1se=True` (default) apply the 1-SE rule: return the largest
        lambda whose mean CV error is within one standard error of the
        minimum: the most-regularized model statistically indistinguishable
        from the best. With `min_1se=False`, return the lambda at the minimum
        mean CV error."""
        if min_1se:
            threshold = (
                self.errors_mean.min() + self.errors_se[np.argmin(self.errors_mean)]
            )
            return self.lambdas[self.errors_mean <= threshold].max().item()
        return self.lambdas[np.argmin(self.errors_mean)].item()
