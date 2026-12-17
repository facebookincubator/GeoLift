# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import unittest
from typing import Any, Callable

import numpy as np

from ..configs import ModelConfig
from ..inference.config import Bootstrap, Conformal, Placebo
from ..inference.staggered_bootstrap import StaggeredBootstrap
from ..inference.staggered_placebo import StaggeredPlacebo
from ..methods.asc_model import ASCModel
from ..methods.did_model import DIDModel
from ..methods.gsdid_model import GSDIDModel
from ..methods.mean2_model import Mean2Model
from ..methods.regularized import RegularizedSCModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..methods.staggered_did_model import StaggeredDIDModel
from ..methods.staggered_sdid_model import StaggeredGSDIDModel, StaggeredSDIDModel

_MODELS: tuple[type[Any], ...] = (
    SCModel,
    ASCModel,
    RegularizedSCModel,
    SDIDModel,
    GSDIDModel,
    DIDModel,
    Mean2Model,
    StaggeredDIDModel,
    StaggeredSDIDModel,
    StaggeredGSDIDModel,
)


class ConfidenceLevelTest(unittest.TestCase):
    def test_every_model_rejects_a_bad_level_at_construction(self) -> None:
        cases: tuple[tuple[object, type[Exception]], ...] = (
            (None, TypeError),
            ("0.9", TypeError),
            (True, TypeError),
            (np.bool_(True), TypeError),
            (0, ValueError),
            (1, ValueError),
            (1.5, ValueError),
            (float("nan"), ValueError),
        )
        for model_class in _MODELS:
            for level, error in cases:
                with self.subTest(model=model_class.__name__, level=level):
                    with self.assertRaisesRegex(error, "`confidence_level`"):
                        model_class(confidence_level=level, verbose=False)

    def test_valid_levels_still_work(self) -> None:
        for model_class in _MODELS:
            for level in (0.8, 0.95, np.float64(0.9)):
                with self.subTest(model=model_class.__name__, level=level):
                    model = model_class(confidence_level=level, verbose=False)
                    self.assertEqual(model.confidence_level, float(level))
                    self.assertIs(type(model.confidence_level), float)

    def test_model_config_rejects_a_bad_level(self) -> None:
        bad: dict[str, Any] = {"confidence_level": "0.9"}
        with self.assertRaisesRegex(TypeError, "`confidence_level`"):
            ModelConfig(**bad)
        with self.assertRaisesRegex(ValueError, "`confidence_level`"):
            ModelConfig(confidence_level=1.5)
        model = SCModel(config=ModelConfig(confidence_level=0.8), verbose=False)
        self.assertEqual(model.confidence_level, 0.8)


class DecimalsTest(unittest.TestCase):
    def test_decimals_must_be_a_non_negative_int(self) -> None:
        cases: tuple[tuple[object, type[Exception]], ...] = (
            (None, TypeError),
            (2.0, TypeError),
            (True, TypeError),
            (-1, ValueError),
        )
        for model_class in (SCModel, SDIDModel, GSDIDModel):
            for decimals, error in cases:
                with self.subTest(model=model_class.__name__, decimals=decimals):
                    bad: dict[str, Any] = {"decimals": decimals}
                    with self.assertRaisesRegex(error, "`decimals`"):
                        model_class(verbose=False, **bad)
        numpy_int: dict[str, Any] = {"decimals": np.int64(2)}
        decimals = SCModel(verbose=False, **numpy_int).decimals
        self.assertEqual(decimals, 2)
        self.assertIs(type(decimals), int)


class FlagTest(unittest.TestCase):
    def test_flags_must_be_bools(self) -> None:
        cases: tuple[tuple[Callable[..., object], str], ...] = (
            (RegularizedSCModel, "fit_intercept"),
            (RegularizedSCModel, "non_negative_weights"),
            (ASCModel, "non_negative_weights"),
            (ASCModel, "min_1se"),
            (SCModel, "normalize_data"),
            (SCModel, "sum_to_one_weights"),
            (SCModel, "remove_outliers"),
            (SCModel, "print_weights"),
            (SCModel, "do_placebo_analysis"),
            (SCModel, "do_backdating"),
            (SCModel, "verbose"),
            (SDIDModel, "use_time_weights"),
            (SDIDModel, "cv_for_regularization"),
            (SDIDModel, "fast_resample"),
            (GSDIDModel, "warm_start_inference"),
            (DIDModel, "clustered_std_errors"),
            (Mean2Model, "one_sided"),
            (StaggeredDIDModel, "do_event_study"),
            (StaggeredDIDModel, "do_bootstrap"),
            (Bootstrap, "freeze_regularization"),
            (Conformal, "df_adjustment"),
            (StaggeredBootstrap, "freeze_regularization"),
        )
        for factory, flag in cases:
            for value in (0, 1, "yes"):
                with self.subTest(factory=factory.__name__, flag=flag, value=value):
                    with self.assertRaisesRegex(TypeError, f"`{flag}` must be a bool"):
                        factory(**{flag: value})

    def test_numpy_bools_are_stored_as_bools(self) -> None:
        numpy_bool: dict[str, Any] = {"fit_intercept": np.bool_(False)}
        model = RegularizedSCModel(verbose=False, **numpy_bool)
        self.assertIs(model.fit_intercept, False)
        flag: dict[str, Any] = {"do_bootstrap": np.bool_(True)}
        self.assertIs(StaggeredDIDModel(verbose=False, **flag).do_bootstrap, True)


class CountTest(unittest.TestCase):
    def test_iterations_and_seeds_must_be_ints(self) -> None:
        cases: tuple[
            tuple[Callable[..., object], str, object, type[Exception]], ...
        ] = (
            (SDIDModel, "placebo_iterations", 10.0, TypeError),
            (GSDIDModel, "placebo_iterations", "100", TypeError),
            (StaggeredDIDModel, "bootstrap_iterations", 30.0, TypeError),
            (StaggeredDIDModel, "bootstrap_iterations", 1, ValueError),
            (SDIDModel, "placebo_iterations", 1, ValueError),
            (Bootstrap, "iterations", 50.0, TypeError),
            (Bootstrap, "iterations", True, TypeError),
            (Bootstrap, "iterations", 1, ValueError),
            (StaggeredBootstrap, "iterations", 2.5, TypeError),
            (StaggeredPlacebo, "iterations", "200", TypeError),
            (Placebo, "seed", [1, 2], TypeError),
            (Placebo, "seed", None, TypeError),
            (Placebo, "seed", -1, ValueError),
            (Bootstrap, "seed", [1, 2], TypeError),
            (Bootstrap, "seed", 1.5, TypeError),
            (StaggeredBootstrap, "seed", None, TypeError),
            (StaggeredPlacebo, "seed", [1], TypeError),
        )
        for factory, name, value, error in cases:
            with self.subTest(factory=factory.__name__, name=name, value=value):
                with self.assertRaisesRegex(error, f"`{name}`"):
                    factory(**{name: value})

    def test_numpy_ints_are_stored_as_ints(self) -> None:
        counts: dict[str, Any] = {"iterations": np.int64(50), "seed": np.int32(7)}
        spec = Bootstrap(**counts)
        self.assertEqual((spec.iterations, spec.seed), (50, 7))
        self.assertIs(type(spec.iterations), int)
        self.assertIs(type(spec.seed), int)
        numpy_ints: dict[str, Any] = {
            "placebo_iterations": np.int64(20),
            "n_jobs": np.int64(2),
        }
        model = SDIDModel(verbose=False, **numpy_ints)
        self.assertIs(type(model.placebo_iterations), int)
        self.assertIs(type(model.n_jobs), int)
