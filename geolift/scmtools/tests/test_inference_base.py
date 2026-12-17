# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from typing import Any
from unittest import TestCase

from ..inference import BaseInference


class _MinimalInference(BaseInference):
    """Concrete `BaseInference` subclass used only to verify that supplying
    `compute_bounds` satisfies the abstract contract."""

    def compute_bounds(self, estimator: object) -> dict[str, Any]:
        return {"called_with": type(estimator).__name__}


class TestBaseInference(TestCase):
    """The `BaseInference` ABC is the base of the inference classes
    (`PlaceboInference`, `PermutationInference`, etc.). It MUST be abstract
    so callers cannot accidentally use it as a no-op strategy."""

    def test_cannot_instantiate_directly(self) -> None:
        """`BaseInference` declares `compute_bounds` abstract; direct
        instantiation must raise `TypeError` per the `abc` protocol."""
        with self.assertRaises(TypeError):
            # pyrefly: ignore [bad-instantiation]
            BaseInference()

    def test_subclass_with_compute_bounds_can_be_instantiated(self) -> None:
        """A concrete subclass that implements `compute_bounds` should
        instantiate and return whatever it produces. The base `run` wrapper
        (a one-line delegation to `compute_bounds`) is exercised end-to-end by
        every engine via `test_inference_config` and the model tests."""
        inf = _MinimalInference()
        result = inf.compute_bounds(object())
        self.assertEqual(result, {"called_with": "object"})

    def test_run_delegates_to_compute_bounds(self) -> None:
        """`run` is a one-line convenience wrapper that calls `compute_bounds`
        with its defaults. The spec layer calls `compute_bounds` directly, so
        `run` is otherwise unexercised."""
        inf = _MinimalInference()
        # `run` is typed for a fitted `SCMBase`; the stub ignores its argument.
        # pyrefly: ignore [bad-argument-type]
        self.assertEqual(inf.run(object()), {"called_with": "object"})
