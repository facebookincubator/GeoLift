# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Deprecation warnings (`FutureWarning`) on the legacy SCMTools surfaces.

Each test asserts the warning fires for the deprecated form and (for the
defaults / the new `study=` and class-based forms) that no `FutureWarning`
is emitted. The warnings are additive (no measurement change), so these are the
only behavioral assertions needed."""

import logging
import re
import warnings
from collections.abc import Callable
from typing import Any
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd

from ..components.weights import ElasticNetWeightEstimator, LassoWeightEstimator
from ..configs import StudyConfig
from ..methods.asc_model import ASCModel
from ..methods.regularized import RegularizedSCModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..methods.staggered_did_model import StaggeredDIDModel
from ..utils import main as utils_main, sc_objectives
from ..utils.main import REPORT_LOGGER_NAME

_TREATMENT_DS = pd.Timestamp("2024-01-11")
_MESSAGE = re.compile(
    r"^\S.* is deprecated and will be removed in a future release; use \S.* instead\.$"
)


def _make_sc_panel(seed: int = 0) -> tuple[pd.DataFrame, pd.DataFrame]:
    """One treated unit (a convex mix of two donors pre-period) + donors."""
    rng = np.random.RandomState(seed)
    dates = [pd.Timestamp("2024-01-01") + pd.Timedelta(days=t) for t in range(20)]
    donor_series = {}
    donor_rows = []
    for i in range(6):
        unit_fe = rng.normal(0, 2)
        vals = [unit_fe + 0.5 * t + rng.normal(0, 0.05) for t in range(20)]
        donor_series[i] = vals
        for t, d in enumerate(dates):
            donor_rows.append({"unit_id": f"D_{i}", "ds": d, "y": vals[t]})
    treated_rows = []
    for t, d in enumerate(dates):
        y = 0.6 * donor_series[0][t] + 0.4 * donor_series[1][t]
        if t >= 10:
            y += 3.0
        treated_rows.append({"unit_id": "T_0", "ds": d, "y": y})
    return pd.DataFrame(treated_rows), pd.DataFrame(donor_rows)


def _quiet(func: Callable) -> Callable:
    return patch.object(logging.getLogger(REPORT_LOGGER_NAME), "disabled", True)(func)


class DeprecationsTest(TestCase):
    """Legacy SCMTools surfaces emit `FutureWarning`."""

    def _assert_no_deprecation(self, fn: Callable[[], Any]) -> None:
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            fn()
        offenders = [
            str(w.message) for w in caught if issubclass(w.category, FutureWarning)
        ]
        self.assertEqual(offenders, [], f"unexpected FutureWarning(s): {offenders}")

    # --- Aliases without a fit -------------------------------------------

    def test_aliases_warn_once_with_the_shared_message(self) -> None:
        cases: list[tuple[str, str, Callable[[], Any]]] = [
            ("lasso", "method='lasso'", lambda: SCModel(method="lasso", verbose=False)),
            (
                "elastic_net",
                "method='elastic_net'",
                lambda: SCModel(method="elastic_net", verbose=False),
            ),
            ("method_none", "method=None", lambda: SCModel(method=None, verbose=False)),
            (
                "restrict_weights",
                "restrict_weights",
                lambda: SCModel(restrict_weights={"mspe": False}, verbose=False),
            ),
            (
                "do_permutation_test",
                "do_permutation_test",
                lambda: SCModel(do_permutation_test=True, verbose=False),
            ),
            (
                "do_bootstrap",
                "do_bootstrap",
                lambda: SCModel(do_bootstrap=True, verbose=False),
            ),
            (
                "bootstrap_iterations",
                "bootstrap_iterations",
                lambda: SCModel(bootstrap_iterations=100, verbose=False),
            ),
            (
                "get_weights",
                "get_weights",
                lambda: SCModel(verbose=False).get_weights(),
            ),
            ("lasso_estimator", "LassoWeightEstimator", LassoWeightEstimator),
            (
                "elastic_net_estimator",
                "ElasticNetWeightEstimator",
                ElasticNetWeightEstimator,
            ),
        ]
        for name, needle, fn in cases:
            with self.subTest(name=name):
                with warnings.catch_warnings(record=True) as caught:
                    warnings.simplefilter("always")
                    fn()
                messages = [
                    str(w.message)
                    for w in caught
                    if issubclass(w.category, FutureWarning)
                ]
                self.assertEqual(len(messages), 1, messages)
                self.assertIn(needle, messages[0])
                self.assertRegex(messages[0], _MESSAGE)

    # --- Defaults and the canonical (new) forms do NOT warn --------------

    def test_default_scmodel_no_warning(self) -> None:
        self._assert_no_deprecation(lambda: SCModel(verbose=False))

    def test_default_regularized_no_warning(self) -> None:
        # Passes method="mspe" + do_permutation_test=None to super, so the
        # SCModel shim warnings do not fire for the penalized subclass.
        self._assert_no_deprecation(lambda: RegularizedSCModel(verbose=False))

    def test_default_asc_no_warning(self) -> None:
        self._assert_no_deprecation(lambda: ASCModel(verbose=False))

    def test_default_sdid_no_warning(self) -> None:
        self._assert_no_deprecation(lambda: SDIDModel(verbose=False))

    def test_do_permutation_test_false_no_warning(self) -> None:
        # `=False` is the benign "leave it off" idiom: must NOT warn (only the
        # truthy, actively-selecting use is deprecated).
        self._assert_no_deprecation(
            lambda: SCModel(do_permutation_test=False, verbose=False)
        )

    # --- Legacy positional fit() -----------------------------------------

    @_quiet
    def test_legacy_positional_fit_warns(self, *_mocks: Any) -> None:
        df_treated, df_donor = _make_sc_panel()
        model = SCModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            remove_outliers=False,
            inference=[],
        )
        with self.assertWarnsRegex(FutureWarning, _MESSAGE) as cm:
            model.fit(
                df_treated=df_treated,
                df_donor=df_donor,
                outcome_var="y",
                covariates=[],
                date_var="ds",
                unit_id_var="unit_id",
                # pyrefly: ignore [bad-argument-type]
                treatment_ds=_TREATMENT_DS,
            )
        # The warning must point at the caller's line, not at SCMTools.
        self.assertEqual(cm.filename, __file__)

    @_quiet
    def test_study_fit_no_legacy_warning(self, *_mocks: Any) -> None:
        df_treated, df_donor = _make_sc_panel()
        study = StudyConfig.from_legacy(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=_TREATMENT_DS,
            covariates=[],
        )
        model = SCModel(
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            remove_outliers=False,
            inference=[],
        )
        self._assert_no_deprecation(lambda: model.fit(study=study))


class RenamedNamesTest(TestCase):
    """The camelCase names stay as warning aliases of their snake_case names."""

    def test_old_ci_frame_name_warns_and_returns_the_new_one(self) -> None:
        model = SDIDModel(verbose=False)
        with self.assertWarnsRegex(FutureWarning, _MESSAGE) as cm:
            old = model.CIs_for_main_effects
        self.assertIs(old, model.cis_for_main_effects)
        self.assertEqual(cm.filename, __file__)

    def test_old_helper_names_warn_and_delegate(self) -> None:
        panel = pd.DataFrame({"unit": ["a", "b", "c"], "y": [1.0, 2.0, 3.0]})
        cases: list[tuple[str, Callable[..., Any], Callable[..., Any], tuple]] = [
            ("dateAdd", utils_main.dateAdd, utils_main.date_add, ("2024-01-31", 1)),
            (
                "getDefaultFilePath",
                utils_main.getDefaultFilePath,
                utils_main.get_default_file_path,
                (),
            ),
            (
                "resampleDataFrame",
                utils_main.resampleDataFrame,
                utils_main.resample_data_frame,
                (panel, "unit", 7),
            ),
            (
                "calculateErrors",
                sc_objectives.calculateErrors,
                sc_objectives.calculate_errors,
                (np.zeros(3), np.ones(3)),
            ),
        ]
        for name, old, new, args in cases:
            with self.subTest(name=name):
                with self.assertWarnsRegex(FutureWarning, new.__name__) as cm:
                    got = old(*args)
                self.assertRegex(str(cm.warning), _MESSAGE)
                self.assertEqual(old.__doc__, str(cm.warning))
                self.assertEqual(cm.filename, __file__)
                self.assertEqual(str(got), str(new(*args)))


class RemovedArgumentsTest(TestCase):
    """The removed arguments now fail with `TypeError`."""

    def test_removed_arguments_raise(self) -> None:
        cases: list[tuple[Callable[..., Any], dict[str, Any]]] = [
            (SDIDModel, {"do_jackknife": True}),
            (ASCModel, {"do_bootstrap": True}),
            (ASCModel, {"bootstrap_iterations": 5}),
            (ASCModel, {"do_permutation_test": True}),
            (ASCModel, {"error_type": "squared"}),
            (RegularizedSCModel, {"do_bootstrap": True}),
            (RegularizedSCModel, {"bootstrap_iterations": 5}),
            (RegularizedSCModel, {"do_permutation_test": True}),
            (StaggeredDIDModel, {"do_backdating": False}),
            (StaggeredDIDModel, {"backdating_test_split": 0.3}),
            (StaggeredDIDModel, {"clustered_std_errors": True}),
        ]
        for model_class, kwargs in cases:
            with self.subTest(model=model_class.__name__, kwargs=kwargs):
                with self.assertRaises(TypeError):
                    model_class(**kwargs)
