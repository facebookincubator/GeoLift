# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""GSDIDModel correction formulas, inference and refit contracts."""

from dataclasses import replace
from functools import partial
from typing import Any, cast, Literal, Self
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd
from parameterized import parameterized

from .. import GSDIDModel
from ..configs import StudyConfig
from ..inference import _sdid_bootstrap, _sdid_resampling
from ..inference.bootstrap import BootstrapInference, frozen_penalty_effects
from ..inference.config import Bootstrap, Jackknife, Placebo
from ..methods import _gsdid_correction as gsdid_correction, _sdid_estimation, asc_model
from ..methods.asc_model import ASCModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..utils.constants import (
    INTERCEPT,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_PSEUDO_TREATMENT_DS,
    KEY_TIME_WEIGHTS,
    KEY_UNIT_WEIGHTS,
)

_QUIET: dict[str, Any] = {
    "inference": [],
    "do_backdating": False,
    "do_placebo_analysis": False,
    "print_weights": False,
    "verbose": False,
    "n_jobs": 1,
}


def _study(
    n_treated: int = 3, *, covariates: bool = False, seed: int = 11, effect: float = 7.0
) -> StudyConfig:
    rng = np.random.default_rng(seed)
    dates = pd.date_range("2024-01-01", periods=22)
    t = np.arange(len(dates))
    rows = []
    for i in range(n_treated + 6):
        treated = i < n_treated
        y = (
            100
            + 8 * i
            + (1 + 0.2 * i) * t
            + 3 * np.sin(t / 2 + i)
            + rng.normal(0, 1, len(t))
        )
        if i == 0:
            y = 2 * y
        y[16:] += effect if treated else 0
        for j, date in enumerate(dates):
            rows.append(
                (
                    date,
                    f"T{i}" if treated else f"D{i - n_treated}",
                    y[j],
                    int(treated),
                    2 + i + 0.1 * j,
                )
            )
    return StudyConfig(
        panel=pd.DataFrame(rows, columns=["ds", "geo", "sales", "treated", "feature"]),
        outcome_var="sales",
        unit_id_var="geo",
        date_var="ds",
        treatment_var="treated",
        treatment_ds=dates[16],
        covariates=["feature"] if covariates else [],
    )


class _NonlinearBase(SCModel):
    def __init__(self) -> None:
        super().__init__(**_QUIET)
        self.predicted = pd.DataFrame()

    def _fit_from_study(self, study: StudyConfig) -> Self:
        treated = study.panel[study.panel[study.treatment_var] == 1]
        donors = study.panel[study.panel[study.treatment_var] == 0]
        feature = float(treated.loc[treated["ds"] < study.treatment_ds, "sales"].mean())
        path = donors.groupby("ds")["sales"].mean()
        self.predicted = pd.DataFrame(
            {"prediction": path + feature**2 / 1000 * np.linspace(0, 1, len(path))}
        )
        return self

    def predict(self) -> pd.DataFrame:
        return self.predicted.copy()

    def get_unit_weights(self, include_intercept: bool = True) -> pd.DataFrame | None:
        return None


class GSDIDModelTest(TestCase):
    @parameterized.expand(
        [
            ("single", 1, False),
            ("single_covariates", 1, True),
            ("multiple", 3, False),
            ("multiple_covariates", 3, True),
        ]
    )
    def test_default_augmentation_matches_ridge_formula(
        self, name: str, n_treated: int, covariates: bool
    ) -> None:
        study = _study(n_treated, covariates=covariates)
        actual = GSDIDModel(**_QUIET).fit(study=study)
        base = SDIDModel(**_QUIET).fit(study=study)
        self.assertEqual(actual.correction, "augmentation")
        self.assertTrue(actual.use_time_weights)
        assert actual.selected_alpha_ is not None
        panel = study.panel.pivot(index="ds", columns="geo", values="sales")
        panel = panel.sort_index()
        pre = panel.index < study.treatment_ds
        donor = panel[
            [unit.removeprefix("x_") for unit in actual.donor_columns]
        ].to_numpy()
        observed = panel[list(study.treated_units)].mean(axis=1).to_numpy()
        omega = base.main_results[KEY_UNIT_WEIGHTS].drop(INTERCEPT).to_numpy()
        omega = omega / omega.sum()
        lam = base.main_results[KEY_TIME_WEIGHTS].drop(INTERCEPT).to_numpy()
        lam = lam / lam.sum()
        b = donor[pre]
        centered = b - b.mean(axis=1, keepdims=True)
        delta = observed[pre] - b @ omega
        rho = centered.T @ np.linalg.solve(
            centered @ centered.T + actual.selected_alpha_ * np.eye(len(b)), delta
        )
        correction = (donor - b.T @ lam) @ rho
        assert actual.correction_by_period_ is not None
        np.testing.assert_allclose(actual.correction_by_period_, correction, atol=1e-8)
        self.assertAlmostEqual(
            actual.result().att,
            base.result().att - float(correction[~pre].mean()),
            places=8,
        )
        np.testing.assert_allclose(
            actual.predict().iloc[:, 0],
            base.predict().iloc[:, 0] + correction,
            atol=1e-8,
        )

    def assert_decomposition(self, model: GSDIDModel) -> None:
        base_effect = model.base_effect_
        assert base_effect is not None
        assert model.correction_ is not None
        self.assertAlmostEqual(
            model.result().att, base_effect - model.correction_, places=10
        )
        predicted = model.predict().iloc[:, 0]
        observed = model.main_results[KEY_OBSERVED].iloc[:, 0]
        self.assertTrue(np.isfinite(predicted).all())
        self.assertAlmostEqual(
            float(
                (observed - predicted).loc[predicted.index >= model.treatment_ds].mean()
            ),
            model.result().att,
            places=8,
        )
        weights = model.main_results[KEY_TIME_WEIGHTS].drop(INTERCEPT)
        self.assertAlmostEqual(float(weights.sum()), 1, places=8)
        self.assertAlmostEqual(
            float(weights @ (observed - predicted).reindex(weights.index)), 0, places=8
        )

    @parameterized.expand(
        [
            ("did_single", "did", 1),
            ("did_multiple", "did", 3),
            ("augmentation_single", "augmentation", 1),
            ("augmentation_multiple", "augmentation", 3),
        ]
    )
    def test_default_base_has_finite_decomposition(
        self, name: str, correction: Literal["did", "augmentation"], n_treated: int
    ) -> None:
        for time_weights in (False, True):
            for covariates in (False, True):
                for alpha in (None,) if correction == "did" else (None, 0.2):
                    with self.subTest(
                        time_weights=time_weights, covariates=covariates, alpha=alpha
                    ):
                        study = _study(n_treated, covariates=covariates)
                        kwargs: dict[str, Any] = {
                            **_QUIET,
                            "use_time_weights": time_weights,
                        }
                        if correction == "augmentation":
                            kwargs.update(ridge_alpha=alpha, n_lambda=3)
                        actual = GSDIDModel(correction=correction, **kwargs).fit(
                            study=study
                        )
                        self.assert_decomposition(actual)
                        self.assertEqual(actual.n_treated_units, n_treated)
                        if correction == "augmentation":
                            assert actual.selected_alpha_ is not None
                            self.assertTrue(np.isfinite(actual.selected_alpha_))
                            if alpha is not None:
                                self.assertEqual(actual.selected_alpha_, alpha)
                        else:
                            self.assertIsNone(actual.selected_alpha_)
                            self.assertTrue(actual.main_results[KEY_UNIT_WEIGHTS].empty)

    @parameterized.expand(
        [
            ("did_sc", "did", SCModel),
            ("did_asc", "did", ASCModel),
            ("augmentation_sc", "augmentation", SCModel),
            ("augmentation_asc", "augmentation", ASCModel),
        ]
    )
    def test_custom_base_preserves_outer_units_and_aggregates_child(
        self,
        name: str,
        correction: Literal["did", "augmentation"],
        base_type: type[SCModel],
    ) -> None:
        factory = partial(
            base_type, **_QUIET, **({"lambda_": 0.2} if base_type is ASCModel else {})
        )
        study = _study(covariates=True)
        kwargs: dict[str, Any] = {
            **_QUIET,
            "base_factory": factory,
            "use_time_weights": True,
        }
        if correction == "augmentation":
            kwargs["ridge_alpha"] = 0.2
        actual = GSDIDModel(correction=correction, **kwargs).fit(study=study)
        self.assert_decomposition(actual)
        self.assertEqual(actual.n_treated_units, 3)
        assert actual._base_learner is not None
        self.assertEqual(actual._base_learner.n_treated_units, 1)

    @parameterized.expand([("did", "did"), ("augmentation", "augmentation")])
    def test_correction_matches_independent_formula(
        self, name: str, correction: Literal["did", "augmentation"]
    ) -> None:
        study = _study()
        model = GSDIDModel(
            **_QUIET,
            correction=correction,
            base_factory=partial(SCModel, **_QUIET, fit_intercept=False),
            ridge_alpha=0.2,
        ).fit(study=study)
        panel = study.panel.pivot(
            index="ds", columns="geo", values="sales"
        ).sort_index()
        pre = panel.index < study.treatment_ds
        observed = panel[list(study.treated_units)].mean(axis=1).to_numpy()
        donor = panel[
            [unit.removeprefix("x_") for unit in model.donor_columns]
        ].to_numpy()
        base_prediction = model.base_prediction_
        assert base_prediction is not None
        base = base_prediction.iloc[:, 0].to_numpy()
        lam = model.main_results[KEY_TIME_WEIGHTS].drop(INTERCEPT).to_numpy()
        lam = lam / lam.sum()
        gap = float(lam @ (observed - base)[pre])
        path = np.full(len(panel), gap)
        if correction == "augmentation":
            omega = model.main_results[KEY_UNIT_WEIGHTS].drop(INTERCEPT).to_numpy()
            omega = omega / omega.sum()
            b = donor[pre]
            centered = b - b.mean(axis=1, keepdims=True)
            delta = observed[pre] - b @ omega
            rho = centered.T @ np.linalg.solve(
                centered @ centered.T + 0.2 * np.eye(len(b)), delta
            )
            path += (donor - b.T @ lam) @ rho
        assert model.correction_by_period_ is not None
        np.testing.assert_allclose(model.correction_by_period_, path, atol=1e-8)
        assert model.correction_ is not None
        self.assertAlmostEqual(model.correction_, float(path[~pre].mean()), places=8)
        np.testing.assert_allclose(model.predict().iloc[:, 0], base + path, atol=1e-8)
        self.assertAlmostEqual(
            float(lam @ (observed - model.predict().iloc[:, 0].to_numpy())[pre]),
            0,
            places=8,
        )

    @parameterized.expand(
        [
            ("did_placebo", "did", "placebo", 1),
            ("did_bootstrap", "did", "bootstrap", 3),
            ("did_jackknife", "did", "jackknife", 3),
            ("augmentation_placebo", "augmentation", "placebo", 1),
            ("augmentation_bootstrap", "augmentation", "bootstrap", 3),
            ("augmentation_jackknife", "augmentation", "jackknife", 3),
        ]
    )
    def test_inference_preserves_point_fit_and_returns_finite_bounds(
        self,
        name: str,
        correction: Literal["did", "augmentation"],
        engine: str,
        n_treated: int,
    ) -> None:
        specs = {
            "placebo": Placebo(),
            "bootstrap": Bootstrap(iterations=4, seed=5, freeze_regularization=True),
            "jackknife": Jackknife(),
        }
        kwargs: dict[str, Any] = {**_QUIET, "inference": [specs[engine]]}
        if correction == "augmentation":
            kwargs["ridge_alpha"] = 0.2
        study = _study(n_treated)
        actual = GSDIDModel(correction=correction, **kwargs).fit(study=study)
        point_kwargs: dict[str, Any] = {**kwargs, "inference": []}
        point = GSDIDModel(correction=correction, **point_kwargs).fit(study=study)
        self.assert_decomposition(actual)
        self.assertEqual(actual.result().method, engine)
        self.assertTrue(all(np.isfinite(actual.result().ci)))
        self.assertLessEqual(actual.result().lower_ci, actual.result().upper_ci)
        for key in (KEY_OBSERVED, KEY_PREDICTED, KEY_ESTIMATED_EFFECTS):
            pd.testing.assert_frame_equal(
                actual.main_results[key], point.main_results[key]
            )

    @parameterized.expand([("did", "did"), ("augmentation", "augmentation")])
    def test_backdating_and_repeat_fits_preserve_main_state(
        self, name: str, correction: Literal["did", "augmentation"]
    ) -> None:
        kwargs: dict[str, Any] = {**_QUIET, "do_backdating": True}
        if correction == "augmentation":
            kwargs["n_lambda"] = 3
        actual = GSDIDModel(correction=correction, **kwargs)
        snapshot = None
        saved = pd.DataFrame()
        for seed in (11, 19):
            study = _study(seed=seed)
            actual.fit(study=study)
            self.assert_decomposition(actual)
            point_kwargs: dict[str, Any] = {**kwargs, "do_backdating": False}
            point = GSDIDModel(correction=correction, **point_kwargs).fit(study=study)
            pd.testing.assert_frame_equal(actual.predict(), point.predict())
            self.assertEqual(actual.correction_, point.correction_)
            pseudo = actual.backdating_results[KEY_PSEUDO_TREATMENT_DS]
            pseudo_study = replace(
                study,
                panel=study.panel[study.panel["ds"] < study.treatment_ds],
                treatment_ds=pseudo,
            )
            backdated = GSDIDModel(correction=correction, **point_kwargs).fit(
                study=pseudo_study
            )
            for key in (KEY_OBSERVED, KEY_PREDICTED, KEY_ESTIMATED_EFFECTS):
                expected = backdated.main_results[key]
                pd.testing.assert_frame_equal(
                    actual.backdating_results[key].loc[:, expected.columns], expected
                )
            if snapshot is not None:
                pd.testing.assert_frame_equal(snapshot.effect_path, saved)
            snapshot = actual.result()
            saved = snapshot.effect_path.copy()

    @parameterized.expand([("did", "did"), ("augmentation", "augmentation")])
    def test_warm_start_skips_tuning_and_keeps_source_fit(
        self, name: str, correction: Literal["did", "augmentation"]
    ) -> None:
        kwargs: dict[str, Any] = (
            {**_QUIET, "n_lambda": 3} if correction == "augmentation" else _QUIET
        )
        study = _study()
        source = GSDIDModel(correction=correction, **kwargs).fit(study=study)
        saved = source.predict()
        receiver = GSDIDModel(correction=correction, **kwargs).warm_start_from(source)
        with (
            patch.object(
                asc_model,
                "_cross_validate_aug_lambda",
                side_effect=AssertionError("ASC CV"),
            ),
            patch.object(
                _sdid_estimation,
                "_runCVforUnitRegularization",
                side_effect=AssertionError("SDID CV"),
            ),
            patch.object(
                gsdid_correction,
                "_ridge_loo_cv_lambda",
                side_effect=AssertionError("ridge CV"),
            ),
        ):
            receiver.fit(study=study)
        self.assert_decomposition(receiver)
        pd.testing.assert_frame_equal(receiver.predict(), saved)
        self.assertEqual(receiver.correction_, source.correction_)
        self.assertEqual(receiver.selected_alpha_, source.selected_alpha_)
        pd.testing.assert_frame_equal(source.predict(), saved)

    @parameterized.expand(
        [
            ("did_frozen", "did", True),
            ("did_retuned", "did", False),
            ("augmentation_frozen", "augmentation", True),
            ("augmentation_retuned", "augmentation", False),
        ]
    )
    def test_custom_child_refit_warm_start_policy(
        self, name: str, correction: Literal["did", "augmentation"], warm: bool
    ) -> None:
        factory = partial(ASCModel, **_QUIET, n_lambda=3)
        model = GSDIDModel(
            **_QUIET,
            correction=correction,
            base_factory=factory,
            ridge_alpha=0.2,
            warm_start_inference=warm,
        ).fit(study=_study())
        saved = model.predict()
        units, donors = model.treated_columns, model.donor_columns
        with patch.object(
            asc_model,
            "_cross_validate_aug_lambda",
            wraps=asc_model._cross_validate_aug_lambda,
        ) as cv:
            result = model._refit_with_bootstrap_resample(
                [units[0], units[0], units[2], donors[0], donors[0], donors[2]]
            )
        self.assertEqual(cv.call_count, 0 if warm else 1)
        panel = (
            _study().panel.pivot(index="ds", columns="geo", values="sales").sort_index()
        )
        np.testing.assert_allclose(
            result[KEY_OBSERVED].iloc[:, 0], (2 * panel["T0"] + panel["T2"]) / 3
        )
        pd.testing.assert_frame_equal(model.predict(), saved)

    def test_did_supports_nonlinear_base(self) -> None:
        study = _study()
        kwargs: dict[str, Any] = {
            **_QUIET,
            "base_factory": _NonlinearBase,
            "use_time_weights": False,
        }
        actual = GSDIDModel(**kwargs, correction="did").fit(study=study)
        self.assert_decomposition(actual)
        panel = study.panel.pivot(
            index="ds", columns="geo", values="sales"
        ).sort_index()
        observed = cast(pd.Series, panel[list(study.treated_units)].mean(axis=1))
        pre = panel.index < study.treatment_ds
        feature = float(observed.loc[pre].mean())
        base = cast(pd.Series, panel[list(study.control_units)].mean(axis=1))
        base = base + feature**2 / 1000 * np.linspace(0, 1, len(panel))
        offset = float((observed - base).loc[pre].mean())
        np.testing.assert_allclose(actual.predict().iloc[:, 0], base + offset)
        self.assertTrue(actual.main_results[KEY_UNIT_WEIGHTS].empty)
        with self.assertRaisesRegex(ValueError, "donor weights"):
            GSDIDModel(**kwargs, correction="augmentation", ridge_alpha=0.2).fit(
                study=study
            )

    @parameterized.expand([("did", "did"), ("augmentation", "augmentation")])
    def test_parallel_trends_planted_effect_and_common_level_shift(
        self, name: str, correction: Literal["did", "augmentation"]
    ) -> None:
        study = _study()
        panel = study.panel.copy()
        time = panel["ds"].rank(method="dense").to_numpy()
        unit = panel["geo"].rank(method="dense").to_numpy()
        panel["sales"] = 100 + 2 * time + 10 * unit
        post = (panel["treated"] == 1) & (panel["ds"] >= study.treatment_ds)
        for effect in (0.0, 7.0):
            for shift in (0.0, 300.0):
                with self.subTest(effect=effect, shift=shift):
                    changed = panel.copy()
                    changed["sales"] += shift
                    changed.loc[post, "sales"] += effect
                    model = GSDIDModel(
                        **_QUIET, correction=correction, ridge_alpha=0.2
                    ).fit(study=replace(study, panel=changed))
                    self.assertAlmostEqual(model.result().att, effect, places=8)

    @parameterized.expand([("did", "did"), ("augmentation", "augmentation")])
    def test_treated_post_outcomes_and_covariates_do_not_leak_into_prediction(
        self, name: str, correction: Literal["did", "augmentation"]
    ) -> None:
        study = _study(covariates=True)
        panel = study.panel.copy()
        post = (panel["treated"] == 1) & (panel["ds"] >= study.treatment_ds)
        panel.loc[post, "sales"] += 10000
        panel.loc[post, "feature"] += 20000
        kwargs: dict[str, Any] = {**_QUIET, "use_time_weights": True}
        if correction == "augmentation":
            kwargs["n_lambda"] = 3
        original = GSDIDModel(correction=correction, **kwargs).fit(study=study)
        shifted = GSDIDModel(correction=correction, **kwargs).fit(
            study=replace(study, panel=panel)
        )
        pd.testing.assert_frame_equal(original.predict(), shifted.predict())
        self.assertEqual(original.correction_, shifted.correction_)
        self.assertAlmostEqual(
            shifted.result().att - original.result().att, 10000, places=8
        )

    def test_defaults_validation_and_unfitted_diagnostics(self) -> None:
        for correction in ("did", "augmentation"):
            model = GSDIDModel(correction=correction, **_QUIET)
            self.assertIsNone(model.base_effect_)
            self.assertIsNone(model.correction_)
            self.assertIsNone(model.base_prediction_)
            self.assertTrue(model.use_time_weights)
            self.assertEqual(model.warm_start_inference, correction == "did")
        bad: Any = "other"
        with self.assertRaisesRegex(ValueError, "correction must be"):
            GSDIDModel(correction=bad)
        with self.assertRaisesRegex(ValueError, "same correction"):
            GSDIDModel(correction="did").warm_start_from(
                GSDIDModel(correction="augmentation")
            )
        with self.assertRaisesRegex(ValueError, "fitted base"):
            GSDIDModel(correction="did").warm_start_from(GSDIDModel(correction="did"))


class FrozenPenaltyBootstrapTest(TestCase):
    @parameterized.expand([(False,), (True,)])
    def test_same_draws_as_full_refits(self, learned: bool) -> None:
        engine = BootstrapInference()
        for cls in (SDIDModel, GSDIDModel):
            model = cls(use_time_weights=learned, **_QUIET).fit(study=_study())
            with model._bootstrap_regularization(True):
                draws = engine._generate_resamples(model, 12, seed=7)
                fast = frozen_penalty_effects(model, draws)
                assert fast is not None
                model._fast_resample = False
                expected, attempts = engine._bootstrap_effects(model, 12, seed=7)
                self.assertEqual(attempts, 12)
                self.assertEqual(list(fast.index), list(expected.index))
                tolerance = 1e-7 if learned else 1e-4
                np.testing.assert_allclose(
                    fast, expected, atol=tolerance, rtol=tolerance
                )

    def test_zero_penalty_keeps_duplicate_draws_in_ridge_correction(self) -> None:
        model = GSDIDModel(use_time_weights=False, **_QUIET).fit(study=_study())
        engine = BootstrapInference()
        model._bootstrap_unit_regularization_parameter = 0.0
        draws = engine._generate_resamples(model, 8, seed=3)
        fast = frozen_penalty_effects(model, draws)
        assert fast is not None
        model._fast_resample = False
        expected, _ = engine._bootstrap_effects(model, 8, seed=3)
        np.testing.assert_allclose(fast, expected, atol=1e-4, rtol=1e-5)

    def test_unstable_solve_restarts_the_seeded_sweep(self) -> None:
        model = GSDIDModel(use_time_weights=False, **_QUIET).fit(study=_study())
        engine = BootstrapInference()
        with model._bootstrap_regularization(True):
            with patch.object(
                _sdid_bootstrap,
                "_simplex_weights",
                side_effect=np.linalg.LinAlgError,
            ) as solve:
                actual, attempts = engine._bootstrap_effects(model, 5, seed=10)
            solve.assert_called_once()
            model._fast_resample = False
            expected, count = engine._bootstrap_effects(model, 5, seed=10)
        self.assertEqual(attempts, count)
        np.testing.assert_allclose(actual, expected)


class RidgeLeaveOneOutTest(TestCase):
    def test_path_matches_independent_donor_refits(self) -> None:
        from ..components._solvers import _ridge_loo_cv_lambda

        rng = np.random.default_rng(37)
        for n, p in [(8, 30), (30, 8)]:
            X = rng.normal(size=(n, p))
            X[:, -1] = X[:, 0]
            y = rng.normal(size=n) + 7
            grid = np.array([0.01, 1.0, 100.0])
            path = _ridge_loo_cv_lambda(X, y, grid)
            for j, lam in enumerate(grid):
                errors = []
                for i in range(n):
                    keep = np.arange(n) != i
                    center = X[keep].mean(axis=0)
                    A = X[keep] - center
                    mean = y[keep].mean()
                    beta = np.linalg.solve(
                        A.T @ A + lam * np.eye(p), A.T @ (y[keep] - mean)
                    )
                    errors.append((y[i] - mean - (X[i] - center) @ beta) ** 2)
                self.assertAlmostEqual(path.errors_mean[j], np.mean(errors))
                self.assertAlmostEqual(path.errors_se[j], np.std(errors) / np.sqrt(n))


class PlaceboRefitTest(TestCase):
    def test_direct_frames_match_block_refits(self) -> None:
        for cls in (SDIDModel, GSDIDModel):
            for learned in (False, True):
                model = cls(use_time_weights=learned, **_QUIET).fit(study=_study())
                for size, penalty in [(1, None), (2, 0.0), (3, 0.2)]:
                    with self.subTest(cls=cls, learned=learned, size=size):
                        subset = model.donor_columns[:size]
                        model.placebo_unit_regularization_parameter = penalty
                        model._fast_resample = False
                        expected = model._refit_with_pseudo_treated(subset)
                        model._fast_resample = True
                        with patch.object(
                            model, "_refit_block", side_effect=AssertionError
                        ):
                            actual = model._refit_with_pseudo_treated(subset)
                        for key in (KEY_OBSERVED, KEY_PREDICTED, KEY_ESTIMATED_EFFECTS):
                            pd.testing.assert_frame_equal(
                                actual[key], expected[key], atol=1e-7, rtol=1e-7
                            )

    def test_failed_direct_solve_retries_same_subset(self) -> None:
        model = SDIDModel(**_QUIET).fit(study=_study())
        subset = model.donor_columns[:2]
        with (
            patch.object(
                _sdid_resampling, "_direct_simplex", return_value=None
            ) as solve,
            patch.object(model, "_refit_block", wraps=model._refit_block) as fallback,
        ):
            model._refit_with_pseudo_treated(subset)
        solve.assert_called_once()
        fallback.assert_called_once()
        self.assertEqual(fallback.call_args.kwargs["treated_source_units"], subset)
        self.assertEqual(
            fallback.call_args.kwargs["donor_source_units"], model.donor_columns[2:]
        )
