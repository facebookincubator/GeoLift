# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import math
import unittest

from ..inference.result import InferenceResult


def _bounds() -> dict[str, object]:
    """A representative engine bounds dict (jackknife-shaped: core keys plus
    engine-specific extras)."""
    return {
        "value": 2.0,
        "lower_ci": 1.0,
        "upper_ci": 3.0,
        "confidence_level": 0.9,
        "method": "clt",
        "se": 0.5,
        "df": 12,
        "distribution": "t",
    }


def _empty_acceptance_bounds() -> dict[str, object]:
    """What `PlaceboInference` returns when the acceptance region is empty: the
    bounds are `None`, deliberately, so an unbounded interval does not read as a
    zero-width one."""
    return {
        "value": 2.0,
        "lower_ci": None,
        "upper_ci": None,
        "confidence_level": 0.9,
        "method": "inversion",
        "metric": "mspe_ratio",
        "n_donors": 12,
    }


class InferenceResultTest(unittest.TestCase):
    def test_fields_and_ci_property(self) -> None:
        result = InferenceResult(
            value=2.0,
            lower_ci=1.0,
            upper_ci=3.0,
            confidence_level=0.9,
            ci_method="clt",
        )
        self.assertEqual(result.ci, (1.0, 3.0))
        self.assertEqual(result.extras, {})
        # `name` (engine identity) defaults to None; it is not part of the CI.
        self.assertIsNone(result.name)

    def test_from_bounds_splits_core_and_extras(self) -> None:
        result = InferenceResult.from_bounds(_bounds())
        self.assertEqual(result.value, 2.0)
        self.assertEqual(result.ci, (1.0, 3.0))
        self.assertEqual(result.confidence_level, 0.9)
        # The bounds dict's `method` key maps to `ci_method` (the construction).
        self.assertEqual(result.ci_method, "clt")
        # Non-core keys are preserved verbatim; core keys never leak into extras.
        self.assertEqual(result.extras, {"se": 0.5, "df": 12, "distribution": "t"})
        # No `name` was supplied, and the bounds dict never carries one.
        self.assertIsNone(result.name)

    def test_from_bounds_sets_name_when_supplied(self) -> None:
        # `name` is the engine identity (spec label); it is passed in, not read
        # from the bounds dict, and never leaks into `extras`.
        result = InferenceResult.from_bounds(_bounds(), name="placebo[inversion]")
        self.assertEqual(result.name, "placebo[inversion]")
        self.assertNotIn("name", result.extras)

    def test_from_bounds_coerces_none_bounds_to_nan(self) -> None:
        result = InferenceResult.from_bounds(
            _empty_acceptance_bounds(), name="placebo[inversion]"
        )
        self.assertTrue(math.isnan(result.lower_ci))
        self.assertTrue(math.isnan(result.upper_ci))
        # Everything else survives the coercion untouched.
        self.assertEqual(result.value, 2.0)
        self.assertEqual(result.ci_method, "inversion")
        self.assertEqual(result.extras, {"metric": "mspe_ratio", "n_donors": 12})

    def test_from_bounds_missing_core_key_raises(self) -> None:
        bounds = _bounds()
        del bounds["confidence_level"]
        with self.assertRaises(KeyError):
            InferenceResult.from_bounds(bounds)

    def test_from_bounds_coerces_numeric_types(self) -> None:
        # int inputs (and numpy-like scalars via float()) normalize to float.
        result = InferenceResult.from_bounds(
            {
                "value": 2,
                "lower_ci": 1,
                "upper_ci": 3,
                "confidence_level": 1,
                "method": "clt",
            }
        )
        self.assertIsInstance(result.value, float)
        self.assertIsInstance(result.lower_ci, float)
        self.assertIsInstance(result.confidence_level, float)

    def test_frozen(self) -> None:
        result = InferenceResult(
            value=2.0,
            lower_ci=1.0,
            upper_ci=3.0,
            confidence_level=0.9,
            ci_method="clt",
        )
        with self.assertRaises(AttributeError):
            # pyrefly: ignore[read-only]: intentional frozen-write test
            result.value = 5.0


if __name__ == "__main__":
    unittest.main()
