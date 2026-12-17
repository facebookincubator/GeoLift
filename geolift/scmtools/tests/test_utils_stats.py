# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
from __future__ import annotations

import math
import warnings
from unittest import TestCase

import numpy as np
import pandas as pd

from ..utils.stats import get_p_value, relative_effect_denom


class TestGetPValue(TestCase):
    """Verify get_p_value() computes correct p-values from t-statistics
    for two-sided, one-sided greater, and one-sided less tests."""

    def test_two_sided_large_t_stat(self) -> None:
        """A very large t-statistic should produce a p-value near 0."""
        p = get_p_value(10.0, degrees_of_freedom=100)
        self.assertAlmostEqual(p, 0.0, places=5)

    def test_two_sided_zero_t_stat(self) -> None:
        """A t-statistic of 0 should produce a p-value of 1 (no evidence)."""
        p = get_p_value(0.0, degrees_of_freedom=100)
        self.assertAlmostEqual(p, 1.0, places=5)

    def test_one_sided_greater_positive(self) -> None:
        """One-sided greater: large positive t-stat yields p near 0."""
        p = get_p_value(10.0, degrees_of_freedom=100, test_type="one-sided greater")
        self.assertAlmostEqual(p, 0.0, places=5)

    def test_one_sided_greater_negative(self) -> None:
        """One-sided greater: large negative t-stat yields p near 1."""
        p = get_p_value(-10.0, degrees_of_freedom=100, test_type="one-sided greater")
        self.assertAlmostEqual(p, 1.0, places=5)

    def test_one_sided_less_negative(self) -> None:
        """One-sided less: large negative t-stat yields p near 0."""
        p = get_p_value(-10.0, degrees_of_freedom=100, test_type="one-sided less")
        self.assertAlmostEqual(p, 0.0, places=5)

    def test_one_sided_less_positive(self) -> None:
        """One-sided less: large positive t-stat yields p near 1."""
        p = get_p_value(10.0, degrees_of_freedom=100, test_type="one-sided less")
        self.assertAlmostEqual(p, 1.0, places=5)

    def test_invalid_test_type_raises(self) -> None:
        """An unrecognized test_type should raise ValueError."""
        with self.assertRaises(ValueError):
            get_p_value(1.0, test_type="invalid")

    def test_two_sided_symmetry(self) -> None:
        """Two-sided p-values should be symmetric around zero."""
        p_pos = get_p_value(2.0, degrees_of_freedom=100)
        p_neg = get_p_value(-2.0, degrees_of_freedom=100)
        self.assertAlmostEqual(p_pos, p_neg, places=10)


class TestRelativeEffectDenom(TestCase):
    """Positive -> identity; non-positive -> NaN + RuntimeWarning."""

    def test_scalar_positive_identity(self) -> None:
        """A positive baseline is returned unchanged, with no warning."""
        with warnings.catch_warnings(record=True) as w:
            warnings.simplefilter("always")
            self.assertEqual(relative_effect_denom(7.5), 7.5)
            self.assertEqual(len(w), 0)

    def test_scalar_zero_is_nan_and_warns(self) -> None:
        """A zero baseline -> NaN with a RuntimeWarning (undefined)."""
        with warnings.catch_warnings(record=True) as w:
            warnings.simplefilter("always")
            result = relative_effect_denom(0.0)
            self.assertTrue(math.isnan(result))
            self.assertTrue(any(issubclass(x.category, RuntimeWarning) for x in w))

    def test_scalar_negative_is_nan_and_warns(self) -> None:
        """A negative baseline -> NaN with a RuntimeWarning (undefined)."""
        with warnings.catch_warnings(record=True) as w:
            warnings.simplefilter("always")
            result = relative_effect_denom(-3.0)
            self.assertTrue(math.isnan(result))
            self.assertTrue(any(issubclass(x.category, RuntimeWarning) for x in w))

    def test_ndarray_elementwise(self) -> None:
        """ndarray: positives kept, non-positives -> NaN; warns."""
        with warnings.catch_warnings(record=True) as w:
            warnings.simplefilter("always")
            arr = np.array([2.0, 0.0, -1.0, 5.0])
            result = relative_effect_denom(arr)
            assert isinstance(result, np.ndarray)
            np.testing.assert_array_equal(np.isnan(result), [False, True, True, False])
            np.testing.assert_array_equal(result[[0, 3]], [2.0, 5.0])
            self.assertTrue(any(issubclass(x.category, RuntimeWarning) for x in w))

    def test_ndarray_all_positive_no_warn(self) -> None:
        """An all-positive ndarray is returned unchanged, with no warning."""
        with warnings.catch_warnings(record=True) as w:
            warnings.simplefilter("always")
            result = relative_effect_denom(np.array([1.0, 2.0, 3.0]))
            np.testing.assert_array_equal(result, [1.0, 2.0, 3.0])
            self.assertEqual(len(w), 0)

    def test_series_elementwise_preserves_index(self) -> None:
        """pd.Series: positives kept, non-positives -> NaN; index preserved; warns."""
        s = pd.Series([4.0, -2.0, 0.0], index=["a", "b", "c"])
        with warnings.catch_warnings(record=True) as w:
            warnings.simplefilter("always")
            result = relative_effect_denom(s)
            self.assertIsInstance(result, pd.Series)
            self.assertEqual(list(result.index), ["a", "b", "c"])
            self.assertEqual(result["a"], 4.0)
            self.assertTrue(math.isnan(result["b"]))
            self.assertTrue(math.isnan(result["c"]))
            self.assertTrue(any(issubclass(x.category, RuntimeWarning) for x in w))

    def test_extension_array_elementwise(self) -> None:
        """A nullable `Float64` array is read as floats, not by truthiness."""
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", RuntimeWarning)
            result = relative_effect_denom(pd.array([2.0, -1.0], dtype="Float64"))
        np.testing.assert_array_equal(result, [2.0, np.nan])

    def test_matches_signed_division_for_positive_baseline(self) -> None:
        """Positive baseline: equivalent to plain signed division."""
        att, baseline = 3.0, 12.0
        denom = relative_effect_denom(baseline)
        assert isinstance(denom, float)
        self.assertAlmostEqual(att / denom, att / baseline)
