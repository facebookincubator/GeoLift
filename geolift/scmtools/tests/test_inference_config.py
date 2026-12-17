# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Unit tests for the inference-config layer (specs + precedence resolver).
Pure logic: no model fits, no network."""

from typing import cast, TYPE_CHECKING
from unittest import TestCase
from unittest.mock import patch

from ..exceptions import SCMToolsWarning
from ..inference.bootstrap import BootstrapInference
from ..inference.config import (
    Bootstrap,
    Conformal,
    InferenceSpec,
    Jackknife,
    Permutation,
    Placebo,
    resolve_inference,
)
from ..inference.conformal import ConformalInference
from ..inference.jackknife import JackknifeInference
from ..inference.permutation import PermutationInference
from ..inference.placebo import PlaceboInference
from ..inference.result import InferenceResult

if TYPE_CHECKING:
    from ..methods.base import SCMBase


class InferenceSpecTest(TestCase):
    def test_run_delegates_to_engine_compute_bounds(self) -> None:
        """`spec.run(estimator)` must build the bound engine, forward the fitted
        estimator positionally + `_compute_kwargs()` as keywords to that
        engine's `compute_bounds`, and return its result. Verified without a
        real fit by patching `compute_bounds` on the *expected* engine class:
        if a spec bound the wrong engine, the patched mock would not be called.
        """
        cases: list[tuple[InferenceSpec, type]] = [
            (Placebo(ci_method="inversion", seed=3), PlaceboInference),
            (Permutation(ci_method="clt"), PermutationInference),
            (Bootstrap(iterations=10, seed=2), BootstrapInference),
            (Jackknife(), JackknifeInference),
            (Conformal(df_adjustment=True), ConformalInference),
        ]
        for spec, engine_cls in cases:
            with self.subTest(spec=type(spec).__name__):
                # Opaque stand-in for a fitted model: `compute_bounds` is
                # patched out, so the estimator is only forwarded, never used.
                estimator = cast("SCMBase", object())
                sentinel = {"value": 1.23}
                with patch.object(
                    engine_cls, "compute_bounds", return_value=sentinel
                ) as compute_bounds:
                    result = spec.run(estimator)
                self.assertIs(result, sentinel)
                compute_bounds.assert_called_once_with(
                    estimator, **spec._compute_kwargs()
                )

    def test_run_result_wraps_bounds_and_tags_engine_label(self) -> None:
        """`spec.run_result(estimator)` runs the engine and wraps its bounds
        dict as an `InferenceResult` tagged with `spec.label` (the engine
        identity, which the bounds dict does not carry). `compute_bounds` is
        patched, so no real fit is needed."""
        bounds = {
            "value": 2.0,
            "lower_ci": 1.0,
            "upper_ci": 3.0,
            "confidence_level": 0.9,
            "method": "inversion",
            "metric": "studentized_residual",
        }
        cases: list[tuple[InferenceSpec, type, str]] = [
            (Placebo(ci_method="inversion"), PlaceboInference, "placebo[inversion]"),
            (Bootstrap(), BootstrapInference, "bootstrap"),
        ]
        for spec, engine_cls, expected_label in cases:
            with self.subTest(spec=type(spec).__name__):
                estimator = cast("SCMBase", object())
                with patch.object(
                    engine_cls, "compute_bounds", return_value=dict(bounds)
                ):
                    result = spec.run_result(estimator)
                self.assertIsInstance(result, InferenceResult)
                self.assertEqual(result.name, expected_label)
                self.assertEqual(result.ci, (1.0, 3.0))
                self.assertEqual(result.confidence_level, 0.9)
                # `ci_method` stays the CI construction; `name` holds the engine.
                self.assertEqual(result.ci_method, "inversion")
                self.assertEqual(result.extras, {"metric": "studentized_residual"})

    def test_compute_kwargs_map_to_engine_signatures(self) -> None:
        self.assertEqual(
            Placebo(ci_method="inversion", seed=3)._compute_kwargs(),
            {
                "method": "inversion",
                "metric": "studentized_residual",
                "grid_resolution": 200,
                "seed": 3,
                "studentized_rmspe_floor_frac": 0.25,
            },
        )
        self.assertEqual(
            Permutation(ci_method="clt")._compute_kwargs(),
            {
                "method": "clt",
                "metric": "studentized_residual",
                "grid_resolution": 200,
                "max_total_fits": 10000,
            },
        )
        # Bootstrap exposes the friendlier `iterations`, passed to the engine unchanged.
        self.assertEqual(
            Bootstrap(ci_method="quantile", iterations=10, seed=2)._compute_kwargs(),
            {
                "method": "quantile",
                "iterations": 10,
                "seed": 2,
                "freeze_regularization": False,
            },
        )
        # `freeze_regularization` forwards to the engine (the SDID nt>1 default).
        self.assertEqual(
            Bootstrap(freeze_regularization=True)._compute_kwargs(),
            {
                "method": "clt",
                "iterations": 100,
                "seed": 0,
                "freeze_regularization": True,
            },
        )
        self.assertEqual(Jackknife()._compute_kwargs(), {"method": "clt"})
        self.assertEqual(
            Conformal(df_adjustment=True)._compute_kwargs(),
            {"grid_resolution": 200, "df_adjustment": True},
        )


class ResolveInferenceTest(TestCase):
    _DEFAULT = [Placebo()]

    def test_explicit_inference_wins_over_booleans(self) -> None:
        """Explicit `inference=` is the source of truth; booleans are ignored."""
        self.assertEqual(
            resolve_inference(
                [Bootstrap()],
                self._DEFAULT,
                do_permutation_test=True,
            ),
            [Bootstrap()],
        )

    def test_true_booleans_add_to_default(self) -> None:
        """`True` booleans ADD their engines to the default (not replace), so the
        shape-preferred default stays first and remains the headline."""
        self.assertEqual(
            resolve_inference(
                None,
                self._DEFAULT,
                do_permutation_test=True,
                do_bootstrap=True,
            ),
            [Placebo(), Permutation(), Bootstrap()],
        )

    def test_true_boolean_dedupes_against_default(self) -> None:
        """A `True` boolean for an engine already in the default is a no-op."""
        self.assertEqual(
            resolve_inference(None, [Bootstrap()], do_bootstrap=True), [Bootstrap()]
        )

    def test_default_when_nothing_requested(self) -> None:
        """No explicit list, no True/False boolean -> the model default."""
        self.assertEqual(resolve_inference(None, self._DEFAULT), [Placebo()])
        self.assertEqual(
            resolve_inference(None, self._DEFAULT, do_bootstrap=None), [Placebo()]
        )

    def test_false_suppresses_from_default(self) -> None:
        """`False` removes its engine from the default."""
        self.assertEqual(resolve_inference(None, [Bootstrap()], do_bootstrap=False), [])
        # An engine not in the default is unaffected by its `False`.
        self.assertEqual(
            resolve_inference(None, [Placebo()], do_bootstrap=False), [Placebo()]
        )

    def test_explicit_empty_list_is_respected(self) -> None:
        """An explicit empty `inference=[]` means 'no inference', distinct from
        `None` (use default)."""
        self.assertEqual(resolve_inference([], self._DEFAULT), [])


class _StubEst:
    """Minimal stand-in for a fitted estimator: `_resolve_ci_method` only reads
    `preferred_ci_method` + `effective_supported_ci_methods`, so no model or
    network is needed."""

    def __init__(
        self,
        preferred: str,
        supported: tuple[str, ...],
        ci_tails: str = "two",
    ) -> None:
        self.preferred_ci_method = preferred
        self.supported_ci_methods = supported
        self.ci_tails = ci_tails

    @property
    def effective_supported_ci_methods(self) -> tuple[str, ...]:
        """Mirrors `SCMBase.effective_supported_ci_methods` so the routing test
        exercises the same narrowing the engines see."""
        if self.ci_tails == "two":
            return self.supported_ci_methods
        return tuple(m for m in self.supported_ci_methods if m != "inversion")


class ResolveCIMethodTest(TestCase):
    """Shared `BaseInference._resolve_ci_method`: `method=None` resolves
    to the model's `preferred_ci_method`, gated to the engine's valid set;
    explicit-unsupported warns and falls back to `clt`. Applies to ALL engines."""

    def _sc(self) -> "SCMBase":
        return cast("SCMBase", _StubEst("inversion", ("clt", "quantile", "inversion")))

    def _sdid(self) -> "SCMBase":
        return cast("SCMBase", _StubEst("clt", ("clt",)))

    def test_placebo_none_resolves_to_model_preferred(self) -> None:
        self.assertEqual(
            PlaceboInference()._resolve_method(self._sc(), None), "inversion"
        )
        self.assertEqual(PlaceboInference()._resolve_method(self._sdid(), None), "clt")

    def test_permutation_none_resolves_to_model_preferred(self) -> None:
        self.assertEqual(
            PermutationInference()._resolve_method(self._sc(), None), "inversion"
        )

    def test_explicit_unsupported_warns_and_falls_back_to_clt(self) -> None:
        with self.assertWarns(SCMToolsWarning):
            resolved = PlaceboInference()._resolve_method(self._sdid(), "inversion")
        self.assertEqual(resolved, "clt")

    def test_bootstrap_jackknife_consult_preferred_gated_to_their_set(self) -> None:
        # Bootstrap valid = {clt, quantile}; SDID preferred clt -> clt.
        self.assertEqual(
            BootstrapInference()._resolve_ci_method(
                self._sdid(), None, ("clt", "quantile")
            ),
            "clt",
        )
        # Jackknife valid = {clt}; SC preferred inversion not valid -> clt (silent).
        self.assertEqual(
            JackknifeInference()._resolve_ci_method(self._sc(), None, ("clt",)),
            "clt",
        )
