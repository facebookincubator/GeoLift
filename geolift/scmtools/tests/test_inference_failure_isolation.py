# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import dataclasses
import warnings
from itertools import islice
from typing import Any, Sequence
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd
from parameterized import parameterized

from ..configs import StudyConfig
from ..exceptions import InferenceWarning, NumericalError, SCMToolsWarning
from ..inference.config import Conformal, InferenceSpec, Jackknife, Placebo
from ..inference.placebo import PlaceboInference
from ..methods.asc_model import ASCModel
from ..methods.gsdid_model import GSDIDModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..utils.constants import AVERAGE_EFFECT, COL_SE, KEY_ESTIMATED_EFFECTS


_MODELS = [
    ("sc", SCModel),
    ("asc", ASCModel),
    ("sdid", SDIDModel),
    ("gsdid", GSDIDModel),
]


class InferenceFailureIsolationTest(TestCase):
    def setUp(self) -> None:
        rng = np.random.default_rng(7)
        dates = pd.date_range("2024-01-01", periods=12)
        donors = np.array(
            [
                20 + unit + 0.3 * np.arange(12) + rng.normal(0, 0.2, 12)
                for unit in range(6)
            ]
        )
        treated = 0.4 * donors[0] + 0.6 * donors[1] + rng.normal(0, 0.05, 12)
        treated[8:] += 3
        rows = [
            {
                "unit": f"D{unit}",
                "date": date,
                "outcome": donors[unit, period],
                "treated": 0,
            }
            for unit in range(6)
            for period, date in enumerate(dates)
        ]
        rows.extend(
            {"unit": "T", "date": date, "outcome": treated[period], "treated": 1}
            for period, date in enumerate(dates)
        )
        self.study = StudyConfig(
            panel=pd.DataFrame(rows),
            outcome_var="outcome",
            unit_id_var="unit",
            date_var="date",
            treatment_var="treated",
            treatment_ds=dates[8],
        )

    @staticmethod
    def _model(
        model_class: type[SCModel] | type[SDIDModel],
        inference: Sequence[InferenceSpec],
        *,
        sensitivity: bool = False,
    ) -> SCModel | SDIDModel:
        kwargs: dict[str, Any] = {
            "inference": inference,
            "do_backdating": False,
            "do_placebo_analysis": sensitivity,
            "verbose": False,
        }
        if issubclass(model_class, SCModel):
            kwargs["remove_outliers"] = False
        else:
            kwargs["cv_for_regularization"] = False
        if model_class is ASCModel:
            kwargs["lambda_"] = 1.0
        elif model_class is GSDIDModel:
            kwargs["ridge_alpha"] = 1.0
        return model_class(**kwargs)

    def _assert_surviving_jackknife(
        self, model: SCModel | SDIDModel, expected_att: float
    ) -> None:
        result = model.result()
        self.assertAlmostEqual(result.att, expected_att)
        self.assertTrue(np.isfinite(result.att))
        self.assertEqual(result.method, "jackknife")
        self.assertTrue(np.isfinite(result.ci).all())
        self.assertEqual(set(model.inference_comparison["method"]), {"jackknife"})
        self.assertEqual(set(model._inference_bounds), {"jackknife"})
        self.assertTrue(
            any("fell back" in notice for notice in model._inference_notices)
        )

    @parameterized.expand(
        [
            (name + "_" + field, cls, field, value)
            for name, cls in _MODELS
            for field, value in (
                ("lower_ci", "invalid_bound"),
                ("ci_tails", "invalid_tails"),
            )
        ]
    )
    def test_malformed_bounds_preserve_att_and_fallback(
        self,
        _name: str,
        model_class: type[SCModel] | type[SDIDModel],
        field: str,
        value: str,
    ) -> None:
        baseline = self._model(model_class, []).fit(study=self.study)
        bounds = {
            "value": baseline.result().att,
            "lower_ci": 1.0,
            "upper_ci": 5.0,
            "method": "clt",
            field: value,
        }
        model = self._model(model_class, [Placebo(), Jackknife()])
        with (
            warnings.catch_warnings(record=True) as caught,
            patch.object(Placebo, "run", return_value=bounds),
        ):
            warnings.simplefilter("always")
            model.fit(study=self.study)
        self._assert_surviving_jackknife(model, baseline.result().att)
        self.assertTrue(
            any(issubclass(item.category, SCMToolsWarning) for item in caught)
        )
        self.assertTrue(
            any("ValueError" in notice for notice in model._inference_notices)
        )

    @parameterized.expand(_MODELS)
    def test_malformed_jackknife_bounds_preserve_placebo_inference(
        self, _name: str, model_class: type[SCModel] | type[SDIDModel]
    ) -> None:
        baseline = self._model(model_class, [Placebo(ci_method="clt")]).fit(
            study=self.study
        )
        model = self._model(model_class, [Jackknife(), Placebo(ci_method="clt")])
        with (
            warnings.catch_warnings(record=True) as caught,
            patch.object(
                Jackknife,
                "run",
                return_value={"lower_ci": "invalid_bound", "upper_ci": 5.0},
            ) as jackknife,
        ):
            warnings.simplefilter("always")
            model.fit(study=self.study)
        jackknife.assert_called_once()
        self.assertAlmostEqual(model.result().att, baseline.result().att)
        self.assertTrue(np.isfinite(model.result().att))
        self.assertTrue(np.isfinite(model.result().ci).all())
        np.testing.assert_allclose(model.result().ci, baseline.result().ci)
        self.assertEqual(model.result().method, "placebo")
        self.assertEqual(set(model.inference_comparison["method"]), {"placebo"})
        self.assertEqual(set(model._inference_bounds), {"placebo"})
        self.assertTrue(
            any(issubclass(item.category, SCMToolsWarning) for item in caught)
        )
        self.assertTrue(
            any(
                "jackknife" in notice and "ValueError" in notice
                for notice in model._inference_notices
            )
        )

    @parameterized.expand(_MODELS)
    def test_comparison_failure_is_isolated_to_one_engine(
        self, _name: str, model_class: type[SCModel] | type[SDIDModel]
    ) -> None:
        baseline = self._model(model_class, []).fit(study=self.study)
        model = self._model(model_class, [Placebo(), Jackknife()])
        build_comparison = model._build_inference_comparison

        def fail_placebo_comparison(results: Any) -> pd.DataFrame:
            if results and results[0][0].name == "placebo":
                raise ValueError("malformed placebo comparison")
            return build_comparison(results)

        with (
            warnings.catch_warnings(),
            patch.object(
                model,
                "_build_inference_comparison",
                side_effect=fail_placebo_comparison,
            ),
        ):
            warnings.simplefilter("ignore", SCMToolsWarning)
            model.fit(study=self.study)
        self._assert_surviving_jackknife(model, baseline.result().att)
        self.assertTrue(
            any(
                "malformed placebo comparison" in notice
                for notice in model._inference_notices
            )
        )

    @parameterized.expand(_MODELS)
    def test_shared_placebo_failure_does_not_retry_or_abort_other_inference(
        self, _name: str, model_class: type[SCModel] | type[SDIDModel]
    ) -> None:
        baseline = self._model(model_class, []).fit(study=self.study)
        model = self._model(model_class, [Placebo(), Jackknife()], sensitivity=True)
        with (
            warnings.catch_warnings(),
            patch.object(
                PlaceboInference,
                "sweep",
                side_effect=RuntimeError("shared sweep failure"),
            ) as sweep,
            patch.object(Placebo, "run") as placebo,
        ):
            warnings.simplefilter("ignore", SCMToolsWarning)
            model.fit(study=self.study)
        sweep.assert_called_once()
        placebo.assert_not_called()
        self._assert_surviving_jackknife(model, baseline.result().att)
        self.assertEqual(model.placebo_results, {})
        self.assertTrue(
            any("shared sweep failure" in notice for notice in model._inference_notices)
        )

    @parameterized.expand(_MODELS)
    def test_all_inference_unavailable_preserves_point_estimate(
        self, _name: str, model_class: type[SCModel] | type[SDIDModel]
    ) -> None:
        baseline = self._model(model_class, []).fit(study=self.study)
        model = self._model(model_class, [Placebo()], sensitivity=True)
        with (
            warnings.catch_warnings(),
            patch.object(
                PlaceboInference,
                "sweep",
                side_effect=RuntimeError("shared sweep failure"),
            ),
        ):
            warnings.simplefilter("ignore", SCMToolsWarning)
            model.fit(study=self.study)
        self.assertAlmostEqual(model.result().att, baseline.result().att)
        self.assertTrue(np.isfinite(model.result().att))
        self.assertTrue(np.isnan(model.result().ci).all())
        self.assertTrue(model.cis_for_main_effects.empty)
        self.assertIsNone(model.result().inference_result)
        self.assertTrue(model.inference_comparison.empty)
        self.assertEqual(model._inference_bounds, {})

    @parameterized.expand(_MODELS)
    def test_unbounded_intervals_and_missing_statistics_remain_available(
        self, _name: str, model_class: type[SCModel] | type[SDIDModel]
    ) -> None:
        bounds = {
            "lower_ci": -np.inf,
            "upper_ci": np.inf,
            "method": "quantile",
            "se": None,
            "p_value": None,
        }
        model = self._model(model_class, [Placebo()])
        with patch.object(Placebo, "run", return_value=bounds):
            model.fit(study=self.study)
        self.assertTrue(np.isfinite(model.result().att))
        self.assertEqual(model.result().ci, (-np.inf, np.inf))
        self.assertIsNone(model.result().p_value)
        self.assertTrue(
            np.isnan(model.cis_for_main_effects.loc[AVERAGE_EFFECT, COL_SE])
        )
        self.assertEqual(set(model._inference_bounds), {"placebo"})

    @parameterized.expand(_MODELS)
    def test_point_fit_failure_still_raises(
        self, _name: str, model_class: type[SCModel] | type[SDIDModel]
    ) -> None:
        model = self._model(model_class, [Placebo()], sensitivity=True)
        method = "_runSC" if issubclass(model_class, SCModel) else "_runSDID"
        with patch.object(model, method, side_effect=ValueError("point fit failure")):
            with self.assertRaisesRegex(ValueError, "point fit failure"):
                model.fit(study=self.study)

    @parameterized.expand(
        [
            (name + "_" + engine, cls, engine)
            for name, cls in _MODELS
            for engine in ("placebo", "jackknife")
        ]
    )
    def test_a_failed_refit_drops_only_that_draw(
        self, _name: str, model_class: type[SCModel] | type[SDIDModel], engine: str
    ) -> None:
        runner, spec, label = (
            ("_iteration_run_packed", Placebo(), "x_D2")
            if engine == "placebo"
            else ("_jackknife_iteration_run_packed", Jackknife(), "minus_x_D2")
        )
        original = getattr(model_class, runner)

        def fail_one(self_: SCModel | SDIDModel, pair: Any, **kwargs: Any) -> Any:
            if pair[1] == label:
                raise NumericalError("OPTIMIZATION FAILED (LAST: SCS RETURNED STATUS")
            return original(self_, pair, **kwargs)

        with patch.object(model_class, runner, fail_one):
            model = self._model(model_class, [spec])
            model.fit(study=self.study)

        result = model.result()
        bounds = model._inference_bounds[engine]
        self.assertEqual(result.method, engine)
        self.assertTrue(np.isfinite(result.ci).all())
        self.assertEqual((bounds["attempts"], bounds["rejected_draws"]), (6, 1))
        self.assertEqual(bounds["df"], 4)
        self.assertTrue(
            any("1 of 6 inference refits" in n for n in model.inference_notices)
        )

    def test_sc_sensitivity_leaves_out_a_failed_donor(self) -> None:
        original = SCModel._iteration_run_packed

        def fail_one(self_: SCModel, pair: Any, **kwargs: Any) -> Any:
            if pair[1] == "x_D2":
                raise NumericalError("OPTIMIZATION FAILED (LAST: SCS RETURNED STATUS")
            return original(self_, pair, **kwargs)

        with patch.object(SCModel, "_iteration_run_packed", fail_one):
            model = self._model(SCModel, [Jackknife()], sensitivity=True)
            model.fit(study=self.study)

        effects = model.placebo_results[KEY_ESTIMATED_EFFECTS]
        self.assertEqual(len(effects.columns), 5)
        self.assertNotIn("x_D2", effects.columns)

    def test_a_non_numerical_refit_error_still_drops_the_interval(self) -> None:
        original = SDIDModel._iteration_run_packed

        def fail_one(self_: SDIDModel, pair: Any, **kwargs: Any) -> Any:
            if pair[1] == "x_D2":
                raise RuntimeError("unexpected bug")
            return original(self_, pair, **kwargs)

        with patch.object(SDIDModel, "_iteration_run_packed", fail_one):
            model = self._model(SDIDModel, [Placebo()])
            model.fit(study=self.study)

        self.assertFalse(np.isfinite(model.result().ci).any())
        self.assertTrue(any("unexpected bug" in n for n in model.inference_notices))

    def test_an_engine_dropped_before_running_is_recorded(self) -> None:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            model = self._model(SDIDModel, [Placebo(), Conformal()])
            model.fit(study=self.study)

        self.assertIn("not run", model.inference_failures[Conformal().label])
        self.assertNotIn(Placebo().label, model.inference_failures)

    def test_placebo_is_dropped_when_every_refit_fails(self) -> None:
        with patch.object(
            SDIDModel,
            "_iteration_run_packed",
            side_effect=NumericalError("OPTIMIZATION FAILED"),
        ):
            with warnings.catch_warnings(record=True) as caught:
                warnings.simplefilter("always")
                model = self._model(SDIDModel, [Placebo()])
                model.fit(study=self.study)

        self.assertFalse(np.isfinite(model.result().ci).any())
        self.assertTrue(
            any("all 6 inference refits" in n for n in model.inference_notices)
        )
        self.assertIn("all 6 inference refits", model.inference_failures["placebo"])
        self.assertTrue(any(w.category is InferenceWarning for w in caught))

    def test_engines_sharing_a_label_keep_separate_failures(self) -> None:
        with patch.object(
            SDIDModel,
            "_iteration_run_packed",
            side_effect=NumericalError("OPTIMIZATION FAILED"),
        ):
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                model = self._model(SDIDModel, [Placebo(), Placebo()])
                model.fit(study=self.study)

        self.assertEqual(sorted(model.inference_failures), ["placebo", "placebo#1"])

    def test_a_failed_placebo_cluster_is_redrawn(self) -> None:
        panel = self.study.panel
        second = panel[panel["unit"] == "T"].assign(
            unit="T2", outcome=lambda frame: frame["outcome"] + 1
        )
        study = dataclasses.replace(self.study, panel=pd.concat([panel, second]))
        original = SDIDModel._iteration_run_packed

        def fail_third(self_: SDIDModel, pair: Any, **kwargs: Any) -> Any:
            if pair[1] == "sample_2":
                raise NumericalError("OPTIMIZATION FAILED (LAST: SCS RETURNED STATUS")
            return original(self_, pair, **kwargs)

        model = SDIDModel(
            inference=[Placebo()],
            do_backdating=False,
            cv_for_regularization=False,
            placebo_iterations=5,
            verbose=False,
        )
        with patch.object(SDIDModel, "_iteration_run_packed", fail_third):
            model.fit(study=study)
            notices = list(model.inference_notices)
            per_iter, attempts = PlaceboInference().sweep(model)

        bounds = model._inference_bounds["placebo"]
        self.assertEqual((bounds["attempts"], bounds["rejected_draws"]), (6, 1))
        self.assertEqual(bounds["n_replicates"], 5)
        self.assertEqual(bounds["df"], model.n_donors - 1)
        self.assertTrue(any("1 of 6 inference refits" in n for n in notices))
        inf = PlaceboInference()
        kept = [
            d for d in islice(inf._cluster_stream(model, 0), 6) if d[1] != "sample_2"
        ]
        self.assertEqual(attempts, 6)
        pd.testing.assert_frame_equal(
            per_iter[KEY_ESTIMATED_EFFECTS],
            inf._dispatch(model, kept)[KEY_ESTIMATED_EFFECTS],
        )
