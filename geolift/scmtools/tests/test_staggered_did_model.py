# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from collections.abc import Callable
from typing import Any
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd
import scipy.stats

from ..configs import StaggeredStudyConfig
from ..exceptions import SCMToolsWarning
from ..methods import staggered_did_model
from ..methods.staggered_did_model import StaggeredDIDModel
from ..utils.constants import (
    ci_col,
    COL_ESTIMATE,
    COL_P_VALUE,
    COL_SE,
    KEY_BOOTSTRAP_SEED,
    KEY_ESTIMATED_EFFECTS,
)


def _make_staggered_panel(seed: int = 0, step_days: int = 1) -> pd.DataFrame:
    """Balanced panel with per-unit treatment dates (staggered adoption) and
    never-treated controls (NaT), one date every `step_days`. Treated units get
    an additive post-treatment effect so the TWFE fit is non-degenerate."""
    rng = np.random.RandomState(seed)
    # (unit, treatment period index). The treatment date column is derived
    # from the period index so the post-treatment test uses an int comparison
    # (avoids `Timestamp | NaT` comparison-typing noise, per the other panel
    # builders in this suite).
    treated_specs = [("T1", 5), ("T2", 8)]
    control_units = ["C1", "C2", "C3"]
    n_periods = 14
    rows = []
    for unit, treat_period in treated_specs:
        unit_fe = rng.normal(0, 1)
        treat_ds = pd.Timestamp("2024-01-01") + pd.Timedelta(
            days=treat_period * step_days
        )
        for t in range(n_periods):
            ds = pd.Timestamp("2024-01-01") + pd.Timedelta(days=t * step_days)
            y = unit_fe + 0.5 * t + rng.normal(0, 0.1)
            if t >= treat_period:
                y += 2.0
            rows.append({"unit": unit, "ds": ds, "treat_ds": treat_ds, "y": y})
    for unit in control_units:
        unit_fe = rng.normal(0, 1)
        for t in range(n_periods):
            ds = pd.Timestamp("2024-01-01") + pd.Timedelta(days=t * step_days)
            y = unit_fe + 0.5 * t + rng.normal(0, 0.1)
            rows.append({"unit": unit, "ds": ds, "treat_ds": pd.NaT, "y": y})
    return pd.DataFrame(rows)


_STAGGERED_PATCHES = [
    patch.object(staggered_did_model, "vprint"),
    patch.object(staggered_did_model, "print_df"),
]


def _apply_staggered_patches(func: Callable) -> Callable:
    """Stack the standard StaggeredDIDModel mocks onto *func*."""
    for p in reversed(_STAGGERED_PATCHES):
        func = p(func)
    return func


class TestStaggeredDIDModelFitFromStudy(TestCase):
    """`fit(study=...)` must reproduce the `_fit_from_frames` pipeline exactly.

    The pipeline takes a single `df` with per-unit treatment dates in
    `treatment_ds_var`, adapted from `StaggeredStudyConfig` via
    `StaggeredStudyConfig.to_legacy()`. The cluster bootstrap is required
    (it produces the SEs) but is deterministic: both paths seed it with the
    model's `seed` (0 by default), so equivalence still holds bit-for-bit with a
    small `bootstrap_iterations`."""

    def setUp(self) -> None:
        self.df = _make_staggered_panel(seed=42)

    def _make_model(self) -> StaggeredDIDModel:
        return StaggeredDIDModel(
            verbose=False,
            bootstrap_iterations=5,
            do_event_study=False,
        )

    def _make_study(self) -> StaggeredStudyConfig:
        return StaggeredStudyConfig(
            panel=self.df.copy(),
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_ds_var="treat_ds",
        )

    @_apply_staggered_patches
    def test_study_path_matches_frames(self, *_mocks) -> None:
        """The `study=` path and the frame pipeline produce identical effects."""
        frames = self._make_model()._fit_from_frames(
            df=self.df.copy(),
            outcome_var="y",
            date_var="ds",
            unit_id_var="unit",
            treatment_ds_var="treat_ds",
        )
        from_study = self._make_model().fit(study=self._make_study())
        pd.testing.assert_frame_equal(
            from_study.main_results[KEY_ESTIMATED_EFFECTS],
            frames.main_results[KEY_ESTIMATED_EFFECTS],
        )

    @_apply_staggered_patches
    def test_zero_fill_warns_that_it_is_ignored(self, *_mocks) -> None:
        study = StaggeredStudyConfig(
            panel=self.df.copy(),
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_ds_var="treat_ds",
            zero_fill=True,
        )
        with self.assertWarnsRegex(SCMToolsWarning, "ignores zero_fill"):
            self._make_model().fit(study=study)

    @_apply_staggered_patches
    def test_effects_column_order(self, *_mocks) -> None:
        """Staggered hand-builds its pre/post frame, so nothing else keeps it in
        the shared column order."""
        model = self._make_model().fit(study=self._make_study())
        self.assertEqual(
            list(model.main_results[KEY_ESTIMATED_EFFECTS].columns),
            [
                COL_ESTIMATE,
                ci_col(model.confidence_level, "Lower", model.ci_tails),
                ci_col(model.confidence_level, "Upper", model.ci_tails),
                COL_SE,
                COL_P_VALUE,
            ],
        )

    @_apply_staggered_patches
    def test_bootstrap_redraws_resamples_without_both_arms(self, *_mocks) -> None:
        resample = staggered_did_model.resample_data_frame
        seeds: list[int] = []

        def first_draw_untreated_only(
            df: pd.DataFrame, unit_id_var: str, seed: int
        ) -> pd.DataFrame:
            seeds.append(seed)
            sample = resample(df, unit_id_var=unit_id_var, seed=seed)
            return sample[sample["treat_ds"].isna()] if len(seeds) == 1 else sample

        with patch.object(
            staggered_did_model,
            "resample_data_frame",
            side_effect=first_draw_untreated_only,
        ):
            model = self._make_model().fit(study=self._make_study())

        self.assertGreater(len(seeds), 5)
        self.assertEqual(len(set(seeds)), len(seeds))
        self.assertTrue(
            np.isfinite(model.main_results[KEY_ESTIMATED_EFFECTS][COL_SE].iloc[0])
        )

    def test_neighbouring_bootstrap_seeds_share_no_resample(self) -> None:
        resample = staggered_did_model.resample_data_frame

        def seeds_used(seed: int) -> set[int]:
            seen: list[int] = []

            def record(df: pd.DataFrame, unit_id_var: str, seed: int) -> pd.DataFrame:
                seen.append(seed)
                return resample(df, unit_id_var=unit_id_var, seed=seed)

            with patch.object(
                staggered_did_model, "resample_data_frame", side_effect=record
            ):
                list(
                    staggered_did_model._bootstrap_resamples(
                        self.df, "unit", "treat_ds", 5, seed
                    )
                )
            return set(seen)

        self.assertFalse(seeds_used(0) & seeds_used(1))

    @_apply_staggered_patches
    def test_bootstrap_stops_when_no_resample_has_both_arms(self, *_mocks) -> None:
        with patch.object(
            staggered_did_model,
            "resample_data_frame",
            side_effect=lambda df, unit_id_var, seed: df[df["treat_ds"].isna()],
        ):
            with self.assertRaisesRegex(ValueError, "treated and untreated"):
                self._make_model().fit(study=self._make_study())

    @_apply_staggered_patches
    def test_event_time_counts_panel_periods_not_days(self, *_mocks) -> None:
        def event_study(step_days: int) -> pd.DataFrame:
            study = StaggeredStudyConfig(
                panel=_make_staggered_panel(seed=42, step_days=step_days),
                outcome_var="y",
                unit_id_var="unit",
                date_var="ds",
                treatment_ds_var="treat_ds",
            )
            model = StaggeredDIDModel(verbose=False, bootstrap_iterations=5)
            return model.fit(study=study).event_study_results[KEY_ESTIMATED_EFFECTS]

        pd.testing.assert_frame_equal(event_study(7), event_study(1))


class StaggeredDIDPValueTest(TestCase):
    """The two-sided p-value uses the normal, as the interval beside it does."""

    def _effects(self, panel: pd.DataFrame) -> pd.Series:
        study = StaggeredStudyConfig(
            panel=panel,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_ds_var="treat_ds",
        )
        model = StaggeredDIDModel(
            verbose=False, bootstrap_iterations=5, do_event_study=False
        )
        return model.fit(study=study).main_results[KEY_ESTIMATED_EFFECTS].iloc[0]

    def _assert_normal_p_value(self, effects: pd.Series) -> None:
        z = effects[COL_ESTIMATE] / effects[COL_SE]
        self.assertAlmostEqual(
            effects[COL_P_VALUE], 2.0 * scipy.stats.norm.sf(abs(z)), places=12
        )

    @_apply_staggered_patches
    def test_balanced_panel_p_value_is_normal(self, *_mocks) -> None:
        panel = _make_staggered_panel(seed=42)
        post = panel["ds"] >= panel["treat_ds"]
        panel.loc[post, "y"] -= 1.95
        self._assert_normal_p_value(self._effects(panel))

    @_apply_staggered_patches
    def test_unbalanced_panel_p_value_is_finite(self, *_mocks) -> None:
        panel = _make_staggered_panel(seed=42)
        panel = panel.sample(frac=0.55, random_state=0).sort_index()
        effects = self._effects(panel)
        self._assert_normal_p_value(effects)


class StaggeredDIDCovariateTest(TestCase):
    """Covariates enter the TWFE regression and leave the effect table alone."""

    def _att(self, covariate: str | None, adjust: bool = True) -> float:
        df = _make_staggered_panel(seed=42)
        rng = np.random.RandomState(1)
        covariates: tuple[str, ...] = ()
        if covariate is not None:
            df[covariate] = rng.normal(0, 1, len(df))
            df["y"] += 0.8 * df[covariate]
            covariates = (covariate,) if adjust else ()
        study = StaggeredStudyConfig(
            panel=df,
            outcome_var="y",
            unit_id_var="unit",
            date_var="ds",
            treatment_ds_var="treat_ds",
            covariates=covariates,
        )
        model = StaggeredDIDModel(
            verbose=False, bootstrap_iterations=5, do_event_study=False
        ).fit(study=study)
        return float(model.main_results[KEY_ESTIMATED_EFFECTS][COL_ESTIMATE].iloc[0])

    @_apply_staggered_patches
    def test_time_varying_covariate_adjusts_the_estimate(self, *_mocks) -> None:
        """Adjusting for the covariate added to `y` brings the ATT back toward
        the covariate-free one."""
        base = self._att(None)
        adjusted, unadjusted = self._att("cov"), self._att("cov", adjust=False)
        self.assertLess(abs(adjusted - base), abs(unadjusted - base))

    @_apply_staggered_patches
    def test_covariate_name_is_not_parsed_as_an_expression(self, *_mocks) -> None:
        self.assertAlmostEqual(self._att("x-1"), self._att("cov"), places=10)


class StaggeredDIDInputCheckTest(TestCase):
    """Column names, seeds and failed refits in `StaggeredDIDModel`."""

    def _study(self, df: pd.DataFrame, **names: str) -> StaggeredStudyConfig:
        return StaggeredStudyConfig(
            panel=df,
            outcome_var=names.get("outcome_var", "y"),
            unit_id_var=names.get("unit_id_var", "unit"),
            date_var=names.get("date_var", "ds"),
            treatment_ds_var="treat_ds",
        )

    def _model(self, seed: int = 0) -> StaggeredDIDModel:
        return StaggeredDIDModel(verbose=False, bootstrap_iterations=5, seed=seed)

    @_apply_staggered_patches
    def test_internal_column_names_do_not_collide(self, *_mocks) -> None:
        df = _make_staggered_panel(seed=42)
        expected = self._model().fit(study=self._study(df.copy()))
        for column, name in (
            ("unit", "relative_date"),
            ("unit", "cohort_x_time"),
            ("unit", "ct"),
            ("ds", "relative_date"),
            # Reserved for `StaggeredSDIDModel.residuals()` only.
            ("ds", "period"),
        ):
            with self.subTest(column=column, name=name):
                key = "unit_id_var" if column == "unit" else "date_var"
                renamed = self._model().fit(
                    study=self._study(df.rename(columns={column: name}), **{key: name})
                )
                pd.testing.assert_frame_equal(
                    renamed.main_results[KEY_ESTIMATED_EFFECTS],
                    expected.main_results[KEY_ESTIMATED_EFFECTS],
                )

    @_apply_staggered_patches
    def test_failed_refit_keeps_the_previous_fit(self, *_mocks) -> None:
        model = self._model()
        model.fit(study=self._study(_make_staggered_panel(seed=42)))
        before = model.main_results[KEY_ESTIMATED_EFFECTS].copy()
        real = StaggeredDIDModel._runStaggeredDID

        def _fail_event_study(
            self: StaggeredDIDModel, **kwargs: Any
        ) -> dict[str, pd.DataFrame]:
            if kwargs["estimator_type"] == "event_study":
                raise RuntimeError("event study failed")
            return real(self, **kwargs)

        other = _make_staggered_panel(seed=7).rename(columns={"y": "y2"})
        with patch.object(StaggeredDIDModel, "_runStaggeredDID", _fail_event_study):
            with self.assertRaisesRegex(RuntimeError, "event study failed"):
                model.fit(study=self._study(other, outcome_var="y2"))
        self.assertEqual(model.outcome_var, "y")
        pd.testing.assert_frame_equal(model.main_results[KEY_ESTIMATED_EFFECTS], before)

    @_apply_staggered_patches
    def test_seed_reaches_both_passes_and_is_recorded(self, *_mocks) -> None:
        seeds: list[int] = []
        real = StaggeredDIDModel._runStaggeredDID

        def _record(self: StaggeredDIDModel, **kwargs: Any) -> dict[str, pd.DataFrame]:
            seeds.append(kwargs["seed"])
            return real(self, **kwargs)

        study = self._study(_make_staggered_panel(seed=42))
        default = self._model().fit(study=study)
        with patch.object(StaggeredDIDModel, "_runStaggeredDID", _record):
            seeded = self._model(seed=3).fit(study=study)
        self.assertEqual(seeds, [3, 3])
        self.assertEqual(seeded.main_results[KEY_BOOTSTRAP_SEED], 3)
        self.assertEqual(default.main_results[KEY_BOOTSTRAP_SEED], 0)
        self.assertNotEqual(
            seeded.main_results[KEY_ESTIMATED_EFFECTS][COL_SE].iloc[0],
            default.main_results[KEY_ESTIMATED_EFFECTS][COL_SE].iloc[0],
        )

    @_apply_staggered_patches
    def test_bootstrap_leaves_unit_ids_alone(self, *_mocks) -> None:
        df = _make_staggered_panel(seed=42)
        df["unit"] = df["unit"].map({"T1": 1, "T2": 2, "C1": 3, "C2": 4, "C3": 5})
        dtypes: list[str] = []
        real = StaggeredDIDModel._runStaggeredDID

        def _record(self: StaggeredDIDModel, **kwargs: Any) -> dict[str, pd.DataFrame]:
            dtypes.append(str(kwargs["df"]["unit"].dtype))
            return real(self, **kwargs)

        with patch.object(StaggeredDIDModel, "_runStaggeredDID", _record):
            self._model().fit(study=self._study(df))
        self.assertEqual(dtypes, ["int64", "int64"])

    @_apply_staggered_patches
    def test_no_treated_units_message_formats(self, *_mocks) -> None:
        df = _make_staggered_panel(seed=42)
        df["treat_ds"] = pd.NaT
        with self.assertRaisesRegex(ValueError, r"N_t=0, N_c=5"):
            self._model()._fit_from_frames(
                df=df,
                outcome_var="y",
                date_var="ds",
                unit_id_var="unit",
                treatment_ds_var="treat_ds",
            )
