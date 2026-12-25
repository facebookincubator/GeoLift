# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import json
import os
import warnings
from collections import Counter
from collections.abc import Generator
from contextlib import contextmanager, redirect_stdout
from dataclasses import replace
from io import StringIO
from typing import Any, cast, Self
from unittest import TestCase
from unittest.mock import MagicMock, patch

import numpy as np
import pandas as pd
from parameterized import parameterized

from ..configs import (
    ModelConfig,
    StaggeredCellConfig,
    StaggeredCells,
    StaggeredStudyConfig,
    StudyConfig,
)
from ..exceptions import _PACKAGE_TAG, _untagged, NumericalError, SCMToolsWarning
from ..inference import _dispatch, staggered_bootstrap, staggered_placebo
from ..inference.config import Bootstrap, Placebo
from ..inference.staggered_bootstrap import StaggeredBootstrap
from ..inference.staggered_placebo import StaggeredPlacebo
from ..inference.staggered_routing import StaggeredInferenceWarning
from ..methods import staggered_sdid_model
from ..methods.fit_result import FIT_RESULT_SCHEMA_VERSION
from ..methods.sdid_model import SDIDModel
from ..methods.staggered_sdid_model import StaggeredGSDIDModel, StaggeredSDIDModel
from ..utils import parallel, plots
from ..utils.constants import (
    AVERAGE_EFFECT,
    ci_col,
    COL_EFFECT,
    COL_ESTIMATE,
    COL_LOWER,
    COL_UPPER,
    INTERCEPT,
    KEY_ESTIMATED_EFFECTS,
    TREATED_COL,
)
from ..utils.main import today
from ..utils.parallel import _SerialPool


def _ts(value: str) -> pd.Timestamp:
    return cast(pd.Timestamp, pd.Timestamp(value))


def _panel(
    assignments: dict[str, pd.Timestamp | None] | None = None,
    n_days: int = 10,
    noise: float = 0.0,
) -> pd.DataFrame:
    assignments = assignments or {
        "T1": _ts("2024-01-05"),
        "T2": _ts("2024-01-05"),
        "T3": _ts("2024-01-07"),
        "C1": None,
        "C2": None,
        "C3": None,
        "C4": None,
    }
    unit_order = {unit: index for index, unit in enumerate(assignments)}
    rng = np.random.default_rng(0)
    rows: list[dict[str, object]] = []
    for unit, treatment_ds in assignments.items():
        for offset in range(n_days):
            date = _ts("2024-01-01") + pd.Timedelta(days=offset)
            effect = (
                0.0
                if treatment_ds is None or date < treatment_ds
                else 1.0 + 0.5 * unit_order[unit]
            )
            rows.append(
                {
                    "unit": unit,
                    "ds": date,
                    "first_treat": treatment_ds,
                    "outcome": 10.0
                    + unit_order[unit]
                    + 0.25 * offset
                    + effect
                    + noise * rng.normal(),
                }
            )
    return pd.DataFrame(rows)


def _study(
    assignments: dict[str, pd.Timestamp | None] | None = None,
    n_days: int = 10,
    noise: float = 0.0,
) -> StaggeredStudyConfig:
    return StaggeredStudyConfig(
        panel=_panel(assignments, n_days, noise),
        outcome_var="outcome",
        unit_id_var="unit",
        date_var="ds",
        treatment_ds_var="first_treat",
    )


def _model(**kwargs: Any) -> StaggeredSDIDModel:
    kwargs.setdefault("inference", [])
    return StaggeredSDIDModel(
        cv_for_regularization=False,
        use_time_weights=False,
        verbose=False,
        **kwargs,
    )


def _five_donor_study() -> StaggeredStudyConfig:
    return _study(
        {
            "T1": _ts("2024-01-05"),
            "T2": _ts("2024-01-05"),
            "T3": _ts("2024-01-07"),
            "C1": None,
            "C2": None,
            "C3": None,
            "C4": None,
            "C5": None,
        },
        noise=0.05,
    )


def _distinct_placebo_cells() -> tuple[StaggeredStudyConfig, StaggeredCells]:
    study = _five_donor_study()
    return study, StaggeredCells.from_donor_pools(
        study=study,
        donor_pools={
            "T1": ("C1", "C2", "C3", "C4"),
            "T2": ("C1", "C2", "C3", "C4"),
            "T3": ("C2", "C3", "C4", "C5"),
        },
    )


def _four_cell_study_cells() -> tuple[StaggeredStudyConfig, StaggeredCells]:
    assignments: dict[str, pd.Timestamp | None] = {
        f"T{i}": _ts("2024-01-05") for i in range(8)
    }
    assignments.update({f"C{i}": None for i in range(8)})
    study = _study(assignments)
    return study, StaggeredCells.from_donor_pools(
        study=study,
        donor_pools={
            f"T{i}": tuple(f"C{(j + i // 2) % 8}" for j in range(6)) for i in range(8)
        },
    )


@contextmanager
def _pooled_dispatch() -> Generator[MagicMock, None, None]:
    with (
        patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", 0.0),
        patch.object(parallel.mp, "cpu_count", return_value=8),
        patch.object(parallel.joblib, "cpu_count", return_value=8),
        patch.object(parallel, "_available_memory_bytes", return_value=1 << 40),
        patch.object(parallel, "_cgroup_available_memory_bytes", return_value=None),
        patch.dict(os.environ, {"SCMTOOLS_MAX_WORKERS": "2"}),
        patch.object(
            _dispatch, "create_pool", wraps=_dispatch.create_pool
        ) as create_pool,
    ):
        yield create_pool


class _FailOnT7SDID(SDIDModel):
    def _fit_from_study(self, study: StudyConfig) -> Self:
        if "T7" in study.treated_units:
            raise ValueError("deliberate cell failure")
        return super()._fit_from_study(study)


class _FailOnT7Staggered(StaggeredSDIDModel):
    _cell_model_class = _FailOnT7SDID


def _long_study(
    assignments: dict[str, pd.Timestamp | None] | None = None,
) -> StaggeredStudyConfig:
    default: dict[str, pd.Timestamp | None] = {
        "T1": _ts("2024-01-11"),
        "T2": _ts("2024-01-11"),
        "T3": _ts("2024-01-14"),
    }
    default.update({f"C{i}": None for i in range(1, 6)})
    study = _study(assignments or default, n_days=20)
    panel = study.panel.copy()
    unit_index = pd.factorize(panel["unit"])[0]
    day_index = study._unique_dates.get_indexer(panel["ds"])
    panel["outcome"] += 0.1 * np.sin((unit_index + 1) * (day_index + 1))
    return replace(study, panel=panel)


_BACKDATING_POOLS: dict[str, tuple[str, ...]] = {
    "T1": ("C1", "C2", "C3", "C4"),
    "T2": ("C1", "C2", "C3", "C4"),
    "T3": ("C2", "C3", "C4", "C5"),
}


def _two_cell_backdating_cells() -> tuple[StaggeredStudyConfig, StaggeredCells]:
    study = _long_study()
    return study, StaggeredCells.from_donor_pools(
        study=study, donor_pools=_BACKDATING_POOLS
    )


class _FailOnJan9SDID(SDIDModel):
    def _fit_from_study(self, study: StudyConfig) -> Self:
        if study.treatment_ds == _ts("2024-01-09"):
            raise ValueError("deliberate cell failure")
        return super()._fit_from_study(study)


class _FailOnJan9Staggered(StaggeredSDIDModel):
    _cell_model_class = _FailOnJan9SDID


_EXPECTED_COHORT_WARNING = (
    "Cohort intervals are secondary to the aggregate ATT, and the aggregate "
    "interval is not a combination of them. They are marginal and not adjusted "
    "for multiplicity, so do not use them to pick out specific cohorts; base "
    "claims on the aggregate. Small cohorts give wide intervals, and an interval "
    "that includes zero is not evidence of no effect."
)


class StaggeredSDIDPointFitTest(TestCase):
    def test_cell_weight_intercepts_are_in_outcome_units(self) -> None:
        study = _study()
        intercepts = []
        for c in (1.0, 10.0):
            panel = study.panel.assign(outcome=study.panel["outcome"] * c)
            scaled = replace(study, panel=panel)
            model = _model().fit(
                study=scaled, cells=StaggeredCells.common_pool(study=scaled)
            )
            weights = model.result().weights
            intercepts.append(
                weights.loc[weights["key"] == INTERCEPT, "weight"].to_numpy() / c
            )
        self.assertGreater(len(intercepts[0]), 0)
        np.testing.assert_allclose(intercepts[1], intercepts[0], rtol=1e-6)

    def test_chosen_windows_do_not_warn_about_spacing(self) -> None:
        study = _study(
            {"T1": _ts("2024-01-05"), "T2": _ts("2024-01-05"), "C1": None, "C2": None}
        )
        dates = study._unique_dates
        cell = StaggeredCellConfig(
            treated_units=study.treated_units,
            donor_units=study.control_units,
            pre_dates=tuple(dates[[0, 2]]),
            post_dates=tuple(dates[[5, 8]]),
        )
        with warnings.catch_warnings():
            warnings.filterwarnings("error", ".*unevenly spaced", SCMToolsWarning)
            _model().fit(study=study, cells=StaggeredCells(cells=(cell,)))

    def test_selected_windows_reproduce_filtered_ordinary_sdid(self) -> None:
        study = _study(
            {
                "T1": _ts("2024-01-05"),
                "T2": _ts("2024-01-05"),
                "C1": None,
                "C2": None,
                "C3": None,
            }
        )
        dates = study._unique_dates
        cell = StaggeredCellConfig(
            treated_units=study.treated_units,
            donor_units=study.control_units,
            pre_dates=tuple(dates[[0, 2]]),
            post_dates=tuple(dates[[5, 8]]),
        )
        model = _model().fit(study=study, cells=StaggeredCells(cells=(cell,)))
        panel = study.panel[study.panel["ds"].isin(dates[[0, 2, 5, 8]])].copy()
        panel["treated"] = panel["unit"].isin(study.treated_units).astype(int)
        ordinary = SDIDModel(
            inference=[],
            do_backdating=False,
            do_placebo_analysis=False,
            print_weights=False,
            verbose=False,
            cv_for_regularization=False,
            use_time_weights=False,
        ).fit(
            study=StudyConfig(
                panel=panel,
                outcome_var="outcome",
                unit_id_var="unit",
                date_var="ds",
                treatment_var="treated",
                treatment_ds=_ts("2024-01-05"),
            )
        )
        pd.testing.assert_frame_equal(
            model.main_results[KEY_ESTIMATED_EFFECTS],
            ordinary.main_results[KEY_ESTIMATED_EFFECTS],
        )
        record = model.cell_fits[0]
        self.assertEqual(
            (record.n_pre_periods, record.n_post_periods, record.treated_period_mass),
            (2, 2, 4),
        )
        residuals = model.residuals()
        self.assertEqual(residuals["event_time"].tolist(), [-4, -2, 1, 4])
        self.assertEqual(residuals["ds"].tolist(), dates[[0, 2, 5, 8]].tolist())

    def test_cell_study_matches_full_panel_filter(self) -> None:
        windows_study = _study(
            {
                "T1": _ts("2024-01-05"),
                "T2": _ts("2024-01-05"),
                "C1": None,
                "C2": None,
                "C3": None,
            }
        )
        dates = windows_study._unique_dates
        windows_cells = StaggeredCells(
            cells=(
                StaggeredCellConfig(
                    treated_units=windows_study.treated_units,
                    donor_units=windows_study.control_units,
                    pre_dates=tuple(dates[[0, 2]]),
                    post_dates=tuple(dates[[5, 8]]),
                ),
            )
        )
        for name, (base, cells) in (
            ("four_cell", _four_cell_study_cells()),
            ("windows", (windows_study, windows_cells)),
        ):
            study = replace(base, panel=base.panel.sample(frac=1, random_state=0))
            for index, cell in enumerate(cells):
                with self.subTest(cells=name, cell=index):
                    pre, post = cell.resolve_dates(
                        adoption_ds=StaggeredSDIDModel._adoption_ds(study, cell),
                        dates=study._unique_dates,
                    )
                    units = set(cell.treated_units) | set(cell.donor_units)
                    expected = study.panel[
                        study.panel["unit"].isin(units)
                        & study.panel["ds"].isin(pre.append(post))
                    ].copy()
                    expected[staggered_sdid_model._CELL_TREATMENT_VAR] = (
                        expected["unit"].isin(cell.treated_units).astype(int)
                    )
                    pd.testing.assert_frame_equal(
                        StaggeredSDIDModel._cell_study(study, cell).panel,
                        expected,
                        check_exact=True,
                    )
            rows = study._rows_by_unit
            self.assertIs(study._rows_by_unit, rows)

    def test_cell_study_rebuilds_index_after_in_place_reorder(self) -> None:
        study, cells = _four_cell_study_cells()
        cell, *_ = cells
        StaggeredSDIDModel._cell_study(study, cell)
        reordered = study.panel.sort_values("ds")
        for column in reordered.columns:
            study.panel[column] = reordered[column].array
        study.panel.index = reordered.index
        units = set(cell.treated_units) | set(cell.donor_units)
        actual = StaggeredSDIDModel._cell_study(study, cell).panel
        pd.testing.assert_frame_equal(
            actual.drop(columns=staggered_sdid_model._CELL_TREATMENT_VAR),
            study.panel[study.panel["unit"].isin(units)],
            check_exact=True,
        )

    def test_one_selected_pre_period_is_rejected_before_fit(self) -> None:
        study = _study()
        cells = StaggeredCells.common_pool(
            study=study,
            pre_dates={unit: [_ts("2024-01-01")] for unit in study.treated_units},
        )
        with self.assertRaisesRegex(ValueError, "at least 2 pre-periods.*cell 0 has 1"):
            _model().fit(study=study, cells=cells)

    @parameterized.expand([("bootstrap",), ("placebo",)])
    def test_excluded_outcomes_cannot_change_joint_inference(self, method: str) -> None:
        study, _ = _distinct_placebo_cells()
        dates = study._unique_dates
        panel = study.panel.copy()
        unit_index = pd.factorize(panel["unit"])[0]
        day_index = dates.get_indexer(panel["ds"])
        panel["outcome"] += 0.1 * np.sin((unit_index + 1) * (day_index + 1))
        study = replace(study, panel=panel)
        cells = StaggeredCells(
            cells=(
                StaggeredCellConfig(
                    treated_units=("T1", "T2"),
                    donor_units=study.control_units,
                    pre_dates=tuple(dates[[0, 2]]),
                    post_dates=tuple(dates[[4, 7]]),
                ),
                StaggeredCellConfig(
                    treated_units=("T3",),
                    donor_units=study.control_units,
                    pre_dates=tuple(dates[[1, 3, 5]]),
                    post_dates=tuple(dates[[6, 9]]),
                ),
            )
        )
        changed = study.panel.copy()
        changed.loc[changed["ds"] == dates[8], "outcome"] += 1000000.0
        changed.loc[
            (changed["unit"] == "T1") & (changed["ds"] == dates[5]), "outcome"
        ] += 1000000.0
        changed.loc[
            (changed["unit"] == "T3") & (changed["ds"] == dates[2]), "outcome"
        ] += 1000000.0
        inference = (
            StaggeredBootstrap(iterations=4, seed=7)
            if method == "bootstrap"
            else StaggeredPlacebo(iterations=4, seed=7)
        )
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", StaggeredInferenceWarning)
            original = _model(inference=[inference]).fit(study=study, cells=cells)
            altered = _model(inference=[inference]).fit(
                study=replace(study, panel=changed), cells=cells
            )
        bounds = original._inference_bounds[inference.label]
        self.assertEqual(bounds["status"], "succeeded")
        self.assertGreater(float(bounds["se"]), 0.0)
        pd.testing.assert_frame_equal(
            original.cis_for_main_effects, altered.cis_for_main_effects
        )
        self.assertEqual(original.result().att, altered.result().att)
        for record, selected in zip(
            original.cell_fits, (dates[[0, 2, 4, 7]], dates[[1, 3, 5, 6, 9]])
        ):
            self.assertEqual(
                record.child.df_all_periods.index.tolist(), selected.tolist()
            )
        self.assertEqual(original.cell_effects["treated_period_mass"].tolist(), [4, 2])
        self.assertNotIn(dates[5], original.cell_fits[0].child.df_all_periods.index)
        self.assertIn(dates[5], original.cell_fits[1].child.df_all_periods.index)

    def test_one_cell_reproduces_ordinary_sdid(self) -> None:
        assignments = {
            "T1": _ts("2024-01-05"),
            "T2": _ts("2024-01-05"),
            "C1": None,
            "C2": None,
            "C3": None,
        }
        study = _study(assignments)
        cells = StaggeredCells.common_pool(study=study)
        staggered = _model().fit(study=study, cells=cells)

        ordinary_panel = study.panel.copy()
        ordinary_panel["treated"] = (
            ordinary_panel["unit"].isin(study.treated_units).astype(int)
        )
        ordinary_study = StudyConfig(
            panel=ordinary_panel,
            outcome_var=study.outcome_var,
            unit_id_var=study.unit_id_var,
            date_var=study.date_var,
            treatment_var="treated",
            treatment_ds=_ts("2024-01-05"),
        )
        ordinary = SDIDModel(
            inference=[],
            do_backdating=False,
            do_placebo_analysis=False,
            print_weights=False,
            verbose=False,
            cv_for_regularization=False,
            use_time_weights=False,
        ).fit(study=ordinary_study)

        pd.testing.assert_frame_equal(
            staggered.main_results[KEY_ESTIMATED_EFFECTS],
            ordinary.main_results[KEY_ESTIMATED_EFFECTS],
        )
        self.assertFalse(hasattr(ordinary.result(), "cell_effects"))

    def test_aggregate_uses_treated_unit_period_weights(self) -> None:
        study = _study()
        model = _model().fit(
            study=study,
            cells=StaggeredCells.common_pool(study=study),
        )
        effects = model.cell_effects
        self.assertAlmostEqual(float(effects["weight"].sum()), 1.0)
        expected_att = float((effects["weight"] * effects["att"]).sum())
        expected_counterfactual = float(
            (effects["weight"] * effects["counterfactual_mean"]).sum()
        )
        self.assertAlmostEqual(model.result().att, expected_att)
        self.assertAlmostEqual(
            model.result().relative_att, expected_att / expected_counterfactual
        )
        self.assertEqual(
            effects["treated_period_mass"].to_dict(), {"cell_0": 12, "cell_1": 4}
        )

    @parameterized.expand(
        [
            ("placebo", 1, False),
            ("bootstrap", 2, False),
            ("placebo", 1, True),
            ("bootstrap", 2, True),
        ]
    )
    def test_one_cell_cohort_inference_reproduces_ordinary_sdid(
        self, expected_method: str, n_treated: int, selected: bool
    ) -> None:
        assignments: dict[str, pd.Timestamp | None] = {
            f"T{index + 1}": _ts("2024-01-05") for index in range(n_treated)
        }
        assignments.update({"C1": None, "C2": None, "C3": None})
        study = _study(assignments, noise=0.05)
        dates = study._unique_dates
        pre_dates = (
            {unit: tuple(dates[[0, 2]]) for unit in study.treated_units}
            if selected
            else None
        )
        post_dates = (
            {unit: tuple(dates[[5, 8]]) for unit in study.treated_units}
            if selected
            else None
        )
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", StaggeredInferenceWarning)
            staggered = _model(inference=[], cohort_inference=True).fit(
                study=study,
                cells=StaggeredCells.common_pool(
                    study=study, pre_dates=pre_dates, post_dates=post_dates
                ),
            )

        ordinary_panel = study.panel.copy()
        if selected:
            ordinary_panel = ordinary_panel[
                ordinary_panel["ds"].isin(dates[[0, 2, 5, 8]])
            ].copy()
        ordinary_panel["treated"] = (
            ordinary_panel["unit"].isin(study.treated_units).astype(int)
        )
        ordinary = SDIDModel(
            do_backdating=False,
            do_placebo_analysis=False,
            print_weights=False,
            verbose=False,
            cv_for_regularization=False,
            use_time_weights=False,
        ).fit(
            study=StudyConfig(
                panel=ordinary_panel,
                outcome_var=study.outcome_var,
                unit_id_var=study.unit_id_var,
                date_var=study.date_var,
                treatment_var="treated",
                treatment_ds=_ts("2024-01-05"),
            )
        )

        cohort = staggered.cell_effects.iloc[0]
        result = ordinary.result()
        self.assertAlmostEqual(float(cohort["lower_ci"]), result.lower_ci)
        self.assertAlmostEqual(float(cohort["upper_ci"]), result.upper_ci)
        self.assertAlmostEqual(float(cohort["se"]), cast(float, result.se))
        if result.p_value is None:
            self.assertEqual(expected_method, "placebo")
            self.assertTrue(np.isnan(float(cohort["p_value"])))
        else:
            self.assertAlmostEqual(float(cohort["p_value"]), result.p_value)
        self.assertEqual(cohort["inference_status"], "succeeded")
        self.assertEqual(cohort["inference_method"], expected_method)
        self.assertEqual(cohort["inference_method"], result.method)

    def test_parallel_cohort_intervals_match_serial(self) -> None:
        study, cells = _four_cell_study_cells()
        model = _model().fit(study=study, cells=cells)
        with patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", float("inf")):
            model._run_cohort_inference()
        serial = model._cohort_inference_results.copy()
        with (
            patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", 0.0),
            patch.object(parallel.mp, "cpu_count", return_value=8),
            patch.object(parallel.joblib, "cpu_count", return_value=8),
            patch.object(parallel, "_available_memory_bytes", return_value=1 << 40),
            patch.object(parallel, "_cgroup_available_memory_bytes", return_value=None),
            patch.dict(os.environ, {"SCMTOOLS_MAX_WORKERS": "2"}),
        ):
            model._run_cohort_inference()
        self.assertEqual(len(serial), 4)
        for cell_id, expected in serial.items():
            self.assertEqual(expected["inference_method"], "bootstrap")
            self.assertEqual(expected["inference_status"], "succeeded")
            actual = model._cohort_inference_results[cell_id]
            for name in ("lower_ci", "upper_ci", "se", "p_value"):
                self.assertAlmostEqual(actual[name], expected[name], places=10)

    @parameterized.expand([("sdid",), ("gsdid",)])
    def test_pooled_cell_fits_match_serial(self, kind: str) -> None:
        study, cells = _four_cell_study_cells()

        def build() -> StaggeredSDIDModel:
            if kind == "sdid":
                return _model(inference=[StaggeredBootstrap(iterations=4, seed=7)])
            return StaggeredGSDIDModel(
                cv_for_regularization=False,
                use_time_weights=False,
                ridge_alpha=1.0,
                inference=[],
                verbose=False,
            )

        with patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", float("inf")):
            serial = build().fit(study=study, cells=cells)
        with _pooled_dispatch() as create_pool:
            pooled = build().fit(study=study, cells=cells)
        cell_pool = create_pool.call_args_list[0]
        self.assertEqual(cell_pool.args[0], 3)
        self.assertIs(
            cell_pool.kwargs["initargs"][0].func,
            staggered_sdid_model.StaggeredSDIDModel._fit_cell,
        )
        for name in ("cell_effects", "cell_diagnostics"):
            pd.testing.assert_frame_equal(
                getattr(pooled, name), getattr(serial, name), check_exact=True
            )
        pd.testing.assert_frame_equal(
            pooled.residuals(), serial.residuals(), check_exact=True
        )
        self.assertEqual(pooled.result().att, serial.result().att)
        if kind == "sdid":
            np.testing.assert_array_equal(
                pooled._inference_bounds["staggered_bootstrap"]["draws"],
                serial._inference_bounds["staggered_bootstrap"]["draws"],
            )

    def test_pooled_cell_failure_raises_serial_error(self) -> None:
        study, cells = _four_cell_study_cells()
        with (
            patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", float("inf")),
            self.assertRaisesRegex(ValueError, "deliberate cell failure"),
        ):
            _FailOnT7Staggered(
                cv_for_regularization=False,
                use_time_weights=False,
                inference=[],
                verbose=False,
            ).fit(study=study, cells=cells)
        with (
            _pooled_dispatch() as create_pool,
            self.assertRaisesRegex(ValueError, "deliberate cell failure"),
        ):
            _FailOnT7Staggered(
                cv_for_regularization=False,
                use_time_weights=False,
                inference=[],
                verbose=False,
            ).fit(study=study, cells=cells)
        create_pool.assert_called_once()

    def test_trust_constr_child_keeps_cell_fits_serial(self) -> None:
        study, cells = _four_cell_study_cells()
        with (
            patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", 0.0),
            patch.object(_dispatch, "create_pool") as create_pool,
        ):
            _model(scipy_solver="trust-constr").fit(study=study, cells=cells)
        create_pool.assert_not_called()

    def test_cohort_dispatch_failure_preserves_marginal_results(self) -> None:
        study = _study()
        model = _model().fit(study=study, cells=StaggeredCells.common_pool(study=study))
        model._run_cohort_inference()
        expected = pd.DataFrame.from_dict(
            model._cohort_inference_results, orient="index"
        )
        with (
            patch.object(
                staggered_sdid_model,
                "_dispatch_packed",
                side_effect=OSError("worker startup"),
            ),
            self.assertWarnsRegex(StaggeredInferenceWarning, "retrying serially"),
        ):
            model._run_cohort_inference()
        actual = pd.DataFrame.from_dict(model._cohort_inference_results, orient="index")
        pd.testing.assert_frame_equal(actual, expected)
        self.assertTrue(np.isfinite(model.result().att))

    def test_cohort_inference_warning_fires_once_when_enabled(self) -> None:
        study = _study()
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            _model(cohort_inference=True).fit(
                study=study,
                cells=StaggeredCells.common_pool(study=study),
            )
        cohort_warnings = [
            warning
            for warning in caught
            if issubclass(warning.category, StaggeredInferenceWarning)
            and str(warning.message) == f"{_PACKAGE_TAG}: {_EXPECTED_COHORT_WARNING}"
        ]
        self.assertEqual(len(cohort_warnings), 1)

    def test_cohort_inference_off_keeps_cell_effect_columns_unchanged(self) -> None:
        study = _study()
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            model = _model().fit(
                study=study,
                cells=StaggeredCells.common_pool(study=study),
            )
        self.assertEqual(
            model.cell_effects.columns.tolist(),
            [
                "adoption_ds",
                "post_end_ds",
                "n_treated",
                "n_donors",
                "n_pre",
                "n_post",
                "treated_period_mass",
                "weight",
                "att",
                "counterfactual_mean",
            ],
        )
        self.assertFalse(
            any(
                _untagged(str(warning.message)) == _EXPECTED_COHORT_WARNING
                for warning in caught
            )
        )

    def test_unavailable_cohort_inference_reports_reason(self) -> None:
        study = _study({"T1": _ts("2024-01-05"), "C1": None})
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", StaggeredInferenceWarning)
            model = _model(cohort_inference=True).fit(
                study=study,
                cells=StaggeredCells.common_pool(study=study),
            )
        cohort = model.cell_effects.iloc[0]
        self.assertTrue(np.isnan(float(cohort["lower_ci"])))
        self.assertTrue(np.isnan(float(cohort["upper_ci"])))
        self.assertTrue(np.isnan(float(cohort["se"])))
        self.assertTrue(np.isnan(float(cohort["p_value"])))
        self.assertEqual(cohort["inference_status"], "inference_unavailable")
        self.assertTrue(str(cohort["inference_reason"]))

    def test_missing_cohort_results_preserve_inference_schema(self) -> None:
        study = _study()
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", StaggeredInferenceWarning)
            model = _model(cohort_inference=True).fit(
                study=study,
                cells=StaggeredCells.common_pool(study=study),
            )
        model._cohort_inference_results = {}
        effects = model.cell_effects
        self.assertTrue(
            {
                "lower_ci",
                "upper_ci",
                "se",
                "p_value",
                "inference_method",
                "inference_status",
                "inference_reason",
            }.issubset(effects.columns)
        )
        self.assertTrue(effects["lower_ci"].isna().all())
        self.assertTrue(effects["upper_ci"].isna().all())
        self.assertTrue(effects["se"].isna().all())
        self.assertTrue(effects["p_value"].isna().all())
        self.assertTrue((effects["inference_status"] == "inference_unavailable").all())
        self.assertTrue(
            (effects["inference_reason"] == "missing_cohort_inference_result").all()
        )

    def test_malformed_cohort_result_does_not_drop_later_cells(self) -> None:
        study = _study()
        model = _model().fit(
            study=study,
            cells=StaggeredCells.common_pool(study=study),
        )
        model.cohort_inference = True
        malformed = pd.DataFrame.from_records(
            [
                {
                    "effect": AVERAGE_EFFECT,
                    "ci_lower": None,
                    "ci_upper": 1.0,
                    "se": 1.0,
                    "p_value": 0.5,
                }
            ]
        )
        valid = pd.DataFrame.from_records(
            [
                {
                    "effect": AVERAGE_EFFECT,
                    "ci_lower": 0.0,
                    "ci_upper": 2.0,
                    "se": 0.5,
                    "p_value": 0.25,
                }
            ]
        )
        with (
            patch.object(
                model.cell_fits[0].child,
                "_run_inference_methods",
                return_value=({}, pd.DataFrame(), malformed, {"x": {}}),
            ),
            patch.object(
                model.cell_fits[1].child,
                "_run_inference_methods",
                return_value=({}, pd.DataFrame(), valid, {"x": {}}),
            ),
        ):
            model._run_cohort_inference()
        effects = model.cell_effects
        self.assertEqual(
            effects.loc["cell_0", "inference_status"],
            "inference_unavailable",
        )
        self.assertIn("TypeError", effects.loc["cell_0", "inference_reason"])
        self.assertEqual(effects.loc["cell_1", "inference_status"], "succeeded")
        self.assertEqual(float(effects.loc["cell_1", "lower_ci"]), 0.0)

    def test_result_exposes_cell_tables_and_prediction_paths(self) -> None:
        study = _study()
        model = _model().fit(
            study=study,
            cells=StaggeredCells.common_pool(study=study),
        )
        result = model.result()
        self.assertEqual(len(result.cell_effects), 2)
        self.assertEqual(len(result.cell_diagnostics), 2)
        self.assertTrue(
            result.cell_diagnostics["gsdid_regularization_parameter"].isna().all()
        )
        self.assertTrue((result.cell_diagnostics["effective_donors"] > 0).all())
        self.assertFalse(result.event_study.empty)
        self.assertEqual(set(result.cell_weights["axis"]), {"unit", "time"})
        collated = result.to_frame()
        self.assertAlmostEqual(
            float(
                collated.loc[collated[COL_EFFECT] == AVERAGE_EFFECT, COL_ESTIMATE].iloc[
                    0
                ]
            ),
            result.att,
        )
        paths = model.predict()
        self.assertEqual(set(paths["cell_id"]), {"cell_0", "cell_1"})
        self.assertTrue(np.isfinite(paths[["observed", "predicted"]]).all().all())
        residuals = model.residuals()
        self.assertEqual(set(residuals["period"]), {"pre_fit", "post_treatment"})
        np.testing.assert_allclose(
            residuals["residual"], residuals["observed"] - residuals["predicted"]
        )
        event = model.event_study
        self.assertEqual(set(event["period"]), {"pre_fit", "post_treatment"})
        post = event[event["period"] == "post_treatment"]
        weighted = np.average(post["effect"], weights=post["n_treated"])
        self.assertAlmostEqual(float(weighted), model.result().att)

    def test_verbose_fit_prints_parent_summary(self) -> None:
        study = _study()
        output = StringIO()
        with redirect_stdout(output):
            StaggeredSDIDModel(
                inference=[],
                cv_for_regularization=False,
                use_time_weights=False,
                verbose=True,
            ).fit(study=study, cells=StaggeredCells.common_pool(study=study))
        rendered = output.getvalue()
        self.assertIn("Cell Effects", rendered)
        self.assertNotIn("Donor Weights", rendered)

    def test_plot_uses_point_event_study_and_caps_cell_paths(self) -> None:
        study = _study()
        model = _model().fit(
            study=study,
            cells=StaggeredCells.common_pool(study=study),
        )
        with (
            patch.object(plots, "plot_event_study_results") as event,
            patch.object(plots, "plot_observed_v_counterfactual") as paths,
            self.assertWarnsRegex(SCMToolsWarning, "first 1 of 2 donor cells"),
        ):
            model.plot(show_figures=False, max_cells=1)
        event.assert_called_once()
        effects = event.call_args.kwargs["effects"]
        self.assertTrue(effects[COL_LOWER].isna().all())
        self.assertTrue(effects[COL_UPPER].isna().all())
        self.assertEqual(
            event.call_args.kwargs["title"],
            "Staggered SDID: Effects by Time Since Adoption",
        )
        self.assertTrue(
            event.call_args.kwargs["subtitle"].endswith(
                " · No Covariates · Negative Times: Pre-Treatment Fit Gaps"
                " · Point Estimates Only"
            ),
            event.call_args.kwargs["subtitle"],
        )
        paths.assert_called_once()
        self.assertFalse(paths.call_args.kwargs["show_pointwise_effects"])
        self.assertEqual(
            paths.call_args.kwargs["title"],
            "Staggered SDID: Observed vs Counterfactual · 2024-01-05",
        )
        self.assertEqual(
            paths.call_args.kwargs["subtitle"],
            "2 Treated Units · Dotted Line: Adoption",
        )
        self.assertEqual(
            paths.call_args.kwargs["file_name"],
            f"2024-01-05_adoption_cohort__{today()}.png",
        )

    def test_selected_cell_plot_retains_same_adoption_disambiguation(self) -> None:
        study = _study()
        model = _model().fit(
            study=study,
            cells=StaggeredCells.from_donor_pools(
                study=study,
                donor_pools={
                    "T1": ("C1", "C2"),
                    "T2": ("C3", "C4"),
                    "T3": ("C1", "C2"),
                },
            ),
        )
        selected = model.cell_fits[0]
        selections: tuple[dict[str, Any], ...] = (
            {"max_cells": 1},
            {"cell_ids": [selected.cell_id]},
        )
        for selection in selections:
            with (
                self.subTest(selection=selection),
                warnings.catch_warnings(),
                patch.object(plots, "plot_observed_v_counterfactual") as paths,
            ):
                warnings.simplefilter("ignore", SCMToolsWarning)
                model.plot(show_figures=False, show_event_study=False, **selection)
            paths.assert_called_once()
            self.assertIn(selected.cell_id, paths.call_args.kwargs["treated_label"])
            self.assertTrue(
                paths.call_args.kwargs["file_name"].endswith(
                    f"_cell_{selected.cell_id.lower()}__{today()}.png"
                )
            )

    def test_gsdid_uses_independent_child_state_per_cell(self) -> None:
        study = _study()
        model = StaggeredGSDIDModel(
            cv_for_regularization=False,
            use_time_weights=False,
            ridge_alpha=1.0,
            verbose=False,
        ).fit(
            study=study,
            cells=StaggeredCells.common_pool(study=study),
        )
        self.assertIsNot(model.cell_fits[0].child, model.cell_fits[1].child)
        self.assertEqual(
            [record.gsdid_regularization_parameter for record in model.cell_fits],
            [1.0, 1.0],
        )
        result = model.result()
        self.assertEqual(
            result.cell_diagnostics["gsdid_regularization_parameter"].tolist(),
            [1.0, 1.0],
        )
        self.assertNotIn("asdid_regularization_parameter", result.cell_diagnostics)
        payload = json.loads(result.to_json())
        self.assertEqual(payload["schema_version"], FIT_RESULT_SCHEMA_VERSION)
        self.assertEqual(payload["estimator"], "StaggeredGSDIDModel")
        self.assertEqual(payload["provenance"]["estimator"], "StaggeredGSDIDModel")
        for row in payload["tables"]["cell_diagnostics"]:
            self.assertEqual(row["gsdid_regularization_parameter"], 1.0)
            self.assertNotIn("asdid_regularization_parameter", row)
        with (
            patch.object(plots, "plot_event_study_results") as event,
            patch.object(plots, "plot_observed_v_counterfactual"),
        ):
            model.plot(show_figures=False)
        self.assertEqual(
            event.call_args.kwargs["title"],
            "Staggered GSDID: Effects by Time Since Adoption",
        )


class StaggeredSDIDBackdatingTest(TestCase):
    def test_backdating_defaults_off_and_follows_config_precedence(self) -> None:
        self.assertIs(_model().do_backdating, False)
        self.assertIs(
            _model(config=ModelConfig(do_backdating=True)).do_backdating, True
        )
        self.assertIs(
            _model(
                do_backdating=False, config=ModelConfig(do_backdating=True)
            ).do_backdating,
            False,
        )
        study = _study()
        model = _model().fit(study=study, cells=StaggeredCells.common_pool(study=study))
        self.assertEqual(model.backdating_results, {})
        self.assertTrue(model.result().backdating.empty)

    def test_backdating_refits_fixed_cells_at_pseudo_adoption(self) -> None:
        study, cells = _two_cell_backdating_cells()
        model = _model(do_backdating=True, inference=None).fit(study=study, cells=cells)

        dates = study._unique_dates
        pseudo_study = replace(
            study,
            panel=study.panel.assign(
                first_treat=study.panel["unit"].map(
                    {
                        "T1": _ts("2024-01-09"),
                        "T2": _ts("2024-01-09"),
                        "T3": _ts("2024-01-11"),
                    }
                )
            ),
        )
        manual = StaggeredSDIDModel(
            cv_for_regularization=False, use_time_weights=False, verbose=False
        ).fit(
            study=pseudo_study,
            cells=StaggeredCells.from_donor_pools(
                study=pseudo_study,
                donor_pools=_BACKDATING_POOLS,
                pre_dates={
                    "T1": tuple(dates[:8]),
                    "T2": tuple(dates[:8]),
                    "T3": tuple(dates[:10]),
                },
                post_dates={
                    "T1": tuple(dates[8:10]),
                    "T2": tuple(dates[8:10]),
                    "T3": tuple(dates[10:13]),
                },
            ),
        )
        backdating = model.backdating_results[KEY_ESTIMATED_EFFECTS]
        pd.testing.assert_frame_equal(
            backdating,
            pd.concat(
                [
                    manual.main_results[KEY_ESTIMATED_EFFECTS],
                    manual.cis_for_main_effects,
                ],
                axis=1,
            ),
            check_exact=True,
        )
        backdating_model = model.backdating_model
        assert backdating_model is not None
        self.assertEqual(
            [
                (set(record.treated_units), set(record.donor_units))
                for record in backdating_model.cell_fits
            ],
            [
                (set(record.treated_units), set(record.donor_units))
                for record in model.cell_fits
            ],
        )
        self.assertEqual(
            [record.adoption_ds for record in backdating_model.cell_fits],
            [_ts("2024-01-09"), _ts("2024-01-11")],
        )
        self.assertEqual(
            [
                (record.n_pre_periods, record.n_post_periods)
                for record in backdating_model.cell_fits
            ],
            [(8, 2), (10, 3)],
        )
        pd.testing.assert_frame_equal(model.result().backdating, backdating)
        self.assertIn("[Backdating] Estimate", model.collate_results().columns)
        pd.testing.assert_frame_equal(
            model.main_results[KEY_ESTIMATED_EFFECTS],
            _model().fit(study=study, cells=cells).main_results[KEY_ESTIMATED_EFFECTS],
            check_exact=True,
        )

    def test_backdating_one_cell_matches_ordinary_sdid_backdating(self) -> None:
        assignments: dict[str, pd.Timestamp | None] = {
            "T1": _ts("2024-01-11"),
            "T2": _ts("2024-01-11"),
        }
        assignments.update({f"C{i}": None for i in range(1, 6)})
        study = _long_study(assignments)
        staggered = _model(do_backdating=True).fit(
            study=study, cells=StaggeredCells.common_pool(study=study)
        )
        ordinary_panel = study.panel.copy()
        ordinary_panel["treated"] = (
            ordinary_panel["unit"].isin(study.treated_units).astype(int)
        )
        ordinary = SDIDModel(
            inference=[],
            do_backdating=True,
            do_placebo_analysis=False,
            print_weights=False,
            verbose=False,
            cv_for_regularization=False,
            use_time_weights=False,
        ).fit(
            study=StudyConfig(
                panel=ordinary_panel,
                outcome_var=study.outcome_var,
                unit_id_var=study.unit_id_var,
                date_var=study.date_var,
                treatment_var="treated",
                treatment_ds=_ts("2024-01-11"),
            )
        )
        pd.testing.assert_series_equal(
            staggered.backdating_results[KEY_ESTIMATED_EFFECTS][TREATED_COL],
            ordinary.backdating_results[KEY_ESTIMATED_EFFECTS][TREATED_COL],
        )

    def test_cells_identical_after_backdating_merge(self) -> None:
        assignments: dict[str, pd.Timestamp | None] = {
            "T1": _ts("2024-01-11"),
            "T3": _ts("2024-01-14"),
        }
        assignments.update({f"C{i}": None for i in range(1, 6)})
        study = _long_study(assignments)
        dates = study._unique_dates
        cells = StaggeredCells.common_pool(
            study=study,
            pre_dates={unit: tuple(dates[:10]) for unit in study.treated_units},
        )
        self.assertEqual(len(cells), 2)
        model = _model(do_backdating=True).fit(study=study, cells=cells)
        backdating_model = model.backdating_model
        assert backdating_model is not None
        self.assertEqual(len(backdating_model.cell_fits), 1)
        self.assertEqual(backdating_model.cell_fits[0].treated_units, ("T1", "T3"))

    def test_short_pre_window_skips_backdating_with_warning(self) -> None:
        study = _study()
        cells = StaggeredCells.common_pool(study=study)
        with self.assertWarnsRegex(RuntimeWarning, "Backdating skipped"):
            model = _model(do_backdating=True).fit(study=study, cells=cells)
        self.assertEqual(model.backdating_results, {})
        self.assertIsNone(model.backdating_model)
        failure = model.backdating_failure
        assert failure is not None
        self.assertIn("2 of 2 cells", failure)
        self.assertIn("too few pre-periods", failure)
        self.assertEqual(
            model.result().att, _model().fit(study=study, cells=cells).result().att
        )

    def test_failing_backdated_cell_fails_whole_diagnostic(self) -> None:
        study, cells = _two_cell_backdating_cells()
        with self.assertWarnsRegex(RuntimeWarning, "Backdating skipped"):
            model = _FailOnJan9Staggered(
                cv_for_regularization=False,
                use_time_weights=False,
                inference=[],
                verbose=False,
                do_backdating=True,
            ).fit(study=study, cells=cells)
        self.assertEqual(model.backdating_results, {})
        failure = model.backdating_failure
        assert failure is not None
        self.assertIn("deliberate cell failure", failure)
        self.assertTrue(np.isfinite(model.result().att))

    def test_backdating_interval_failure_is_recorded(self) -> None:
        study, cells = _two_cell_backdating_cells()
        real_run = staggered_bootstrap.StaggeredBootstrap.run

        def _fail_backdating(
            spec: StaggeredBootstrap, estimator: StaggeredSDIDModel
        ) -> dict[str, Any]:
            if estimator.do_backdating:
                return real_run(spec, estimator)
            raise RuntimeError("deliberate inference failure")

        with (
            patch.object(
                staggered_bootstrap.StaggeredBootstrap,
                "run",
                autospec=True,
                side_effect=_fail_backdating,
            ),
            warnings.catch_warnings(record=True) as caught,
        ):
            warnings.simplefilter("always")
            model = _model(
                do_backdating=True,
                inference=[StaggeredBootstrap(iterations=4, seed=7)],
            ).fit(study=study, cells=cells)
        messages = [str(warning.message) for warning in caught]
        unavailable = [
            warning.category
            for warning in caught
            if "Backdating interval unavailable" in str(warning.message)
        ]
        self.assertEqual(unavailable, [StaggeredInferenceWarning])
        self.assertFalse(any("dropping this interval" in msg for msg in messages))
        self.assertEqual(
            model.backdating_results[KEY_ESTIMATED_EFFECTS].columns.tolist(),
            [TREATED_COL],
        )
        failure = model.backdating_failure
        assert failure is not None
        self.assertTrue(failure.startswith("interval unavailable"))
        self.assertIn("staggered_bootstrap", failure)
        self.assertIn("deliberate inference failure", failure)

    def test_backdating_runs_the_main_fit_inference(self) -> None:
        study, cells = _two_cell_backdating_cells()
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            warnings.simplefilter("ignore", StaggeredInferenceWarning)
            model = _model(
                do_backdating=True,
                confidence_level=0.9,
                inference=[StaggeredBootstrap(iterations=20, seed=7)],
            ).fit(study=study, cells=cells)
        self.assertEqual(model.inference_failures, {})
        backdating_model = model.backdating_model
        assert backdating_model is not None
        self.assertEqual(backdating_model.ci_tails, "two")
        self.assertEqual(backdating_model.confidence_level, 0.9)
        self.assertIs(backdating_model.do_backdating, False)
        self.assertEqual(
            [spec.label for spec in backdating_model.inference],
            ["staggered_bootstrap"],
        )
        effects = model.backdating_results[KEY_ESTIMATED_EFFECTS]
        for bound in ("Lower", "Upper"):
            self.assertTrue(
                np.isfinite(effects.loc[AVERAGE_EFFECT, ci_col(0.9, bound, "two")])
            )

    def test_gsdid_backdating_uses_gsdid_cells(self) -> None:
        study, cells = _two_cell_backdating_cells()
        model = StaggeredGSDIDModel(
            cv_for_regularization=False,
            use_time_weights=False,
            ridge_alpha=1.0,
            inference=[],
            verbose=False,
            do_backdating=True,
        ).fit(study=study, cells=cells)
        self.assertIsInstance(model.backdating_model, StaggeredGSDIDModel)


class StaggeredDonorQualityTest(TestCase):
    """Cells record their `check_donor_quality` notes and the fit reports them
    as one warning, whether cells fit serially or in a pool."""

    @staticmethod
    def _with_far_donor(
        study: StaggeredStudyConfig, donor: str
    ) -> StaggeredStudyConfig:
        panel = study.panel.copy()
        panel.loc[panel["unit"] == donor, "outcome"] *= 100.0
        return replace(study, panel=panel)

    @staticmethod
    def _donor_warnings(caught: list[warnings.WarningMessage]) -> list[str]:
        return [
            str(warning.message)
            for warning in caught
            if issubclass(warning.category, SCMToolsWarning)
            and "donor" in str(warning.message)
        ]

    def _fit(
        self,
        model: StaggeredSDIDModel,
        study: StaggeredStudyConfig,
        cells: StaggeredCells,
    ) -> tuple[StaggeredSDIDModel, list[str]]:
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            model.fit(study=study, cells=cells)
        return model, self._donor_warnings(caught)

    def test_serial_cells_report_one_warning(self) -> None:
        study = self._with_far_donor(_study(), "C3")
        cells = StaggeredCells.common_pool(study=study)
        with patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", float("inf")):
            model, messages = self._fit(_model(), study, cells)
        self.assertEqual(len(messages), 1)
        self.assertRegex(
            messages[0],
            rf"^{_PACKAGE_TAG}: 2 of 2 donor cells have donors far from the treated level "
            r"\(cell_0, cell_1\)",
        )
        for record in model.cell_fits:
            self.assertTrue(
                any(
                    "1 of 4 donors average more than 20x" in note
                    for note in record.donor_quality_notes
                )
            )

    def test_pooled_cells_report_one_warning(self) -> None:
        study, cells = _four_cell_study_cells()
        study = self._with_far_donor(study, "C4")
        with _pooled_dispatch() as create_pool:
            _, messages = self._fit(_model(), study, cells)
        self.assertIs(
            create_pool.call_args_list[0].kwargs["initargs"][0].func,
            staggered_sdid_model.StaggeredSDIDModel._fit_cell,
        )
        self.assertEqual(len(messages), 1)
        self.assertRegex(
            messages[0], f"^{_PACKAGE_TAG}: 4 of 4 donor cells have donors far"
        )

    def test_backdating_refit_does_not_repeat_the_warning(self) -> None:
        study, cells = _two_cell_backdating_cells()
        study = self._with_far_donor(study, "C3")
        model, messages = self._fit(_model(do_backdating=True), study, cells)
        self.assertIsNotNone(model.backdating_model)
        self.assertEqual(len(messages), 1)
        self.assertRegex(
            messages[0], f"^{_PACKAGE_TAG}: 2 of 2 donor cells have donors far"
        )

    def test_cells_within_thresholds_do_not_warn(self) -> None:
        study = _study()
        model, messages = self._fit(
            _model(), study, StaggeredCells.common_pool(study=study)
        )
        self.assertEqual(messages, [])
        self.assertTrue(all(not r.donor_quality_notes for r in model.cell_fits))


class StaggeredSDIDValidationTest(TestCase):
    def test_cells_follow_the_studys_zero_fill(self) -> None:
        panel = _panel()
        panel = panel[~((panel["unit"] == "C1") & (panel["ds"] == _ts("2024-01-03")))]

        def study(zero_fill: bool) -> StaggeredStudyConfig:
            return StaggeredStudyConfig(
                panel=panel,
                outcome_var="outcome",
                unit_id_var="unit",
                date_var="ds",
                treatment_ds_var="first_treat",
                zero_fill=zero_fill,
            )

        def fit(zero_fill: bool) -> StaggeredSDIDModel:
            staggered_study = study(zero_fill)
            cells = StaggeredCells.common_pool(study=staggered_study)
            return _model().fit(study=staggered_study, cells=cells)

        with self.assertRaisesRegex(ValueError, "zero_fill=True"):
            fit(zero_fill=False)
        fitted = fit(zero_fill=True)
        self.assertTrue(np.isfinite(fitted.result().att))

    def test_rejects_covariates_in_v1(self) -> None:
        panel = _panel()
        panel["covariate"] = 1.0
        study = StaggeredStudyConfig(
            panel=panel,
            outcome_var="outcome",
            unit_id_var="unit",
            date_var="ds",
            treatment_ds_var="first_treat",
            covariates=["covariate"],
        )
        with self.assertRaisesRegex(
            ValueError,
            "does not support covariates",
        ):
            _model().fit(
                study=study,
                cells=StaggeredCells.common_pool(study=study),
            )

    def test_rejects_nonfinite_cell_effect(self) -> None:
        study = _study(
            {
                "T1": _ts("2024-01-05"),
                "T2": _ts("2024-01-05"),
                "C1": None,
                "C2": None,
            }
        )
        cells = StaggeredCells.common_pool(study=study)
        fitted = _model().fit(study=study, cells=cells)
        invalid = replace(fitted.cell_fits[0], att=float("nan"))
        with (
            patch.object(
                StaggeredSDIDModel,
                "_record_from_child",
                return_value=invalid,
            ),
            self.assertRaisesRegex(ValueError, "finite effects.*cell_0"),
        ):
            fitted.fit(study=study, cells=cells)
        self.assertIsNone(fitted.study)
        self.assertIsNone(fitted.cells)
        self.assertEqual(fitted.cell_fits, ())
        with self.assertRaises(AttributeError):
            fitted.result()
        with self.assertRaises(AttributeError):
            fitted.predict()
        for name in ("cell_effects", "cell_diagnostics", "cell_weights", "event_study"):
            with self.subTest(accessor=name), self.assertRaises(AttributeError):
                getattr(fitted, name)

    def test_rejects_zero_treated_period_mass(self) -> None:
        study = _study()
        cells = StaggeredCells.common_pool(study=study)
        fitted = _model().fit(study=study, cells=cells)
        zero_mass = replace(fitted.cell_fits[0], treated_period_mass=0)
        with (
            patch.object(
                StaggeredSDIDModel,
                "_record_from_child",
                return_value=zero_mass,
            ),
            self.assertRaisesRegex(ValueError, "positive treated-period mass"),
        ):
            _model().fit(study=study, cells=cells)

    def test_rejects_cell_with_fewer_than_two_pre_periods(self) -> None:
        assignments = {
            "T1": _ts("2024-01-02"),
            "C1": None,
            "C2": None,
        }
        study = _study(assignments)
        cells = StaggeredCells.common_pool(study=study)
        with self.assertRaisesRegex(ValueError, "at least 2 pre-periods.*has 1"):
            _model().fit(study=study, cells=cells)

    def test_adoption_date_only_post_window_is_one_period(self) -> None:
        study = _study()
        cells = StaggeredCells(
            cells=(
                StaggeredCellConfig(
                    treated_units=("T1", "T2"),
                    donor_units=("C1", "C2"),
                    post_end_ds=_ts("2024-01-05"),
                ),
                StaggeredCellConfig(
                    treated_units=("T3",),
                    donor_units=("C2", "C3"),
                    post_end_ds=_ts("2024-01-07"),
                ),
            ),
        )
        model = _model().fit(study=study, cells=cells)
        self.assertEqual([record.n_post_periods for record in model.cell_fits], [1, 1])
        self.assertTrue(np.isfinite(model.result().att))

    def test_invalid_cell_kwarg_fails_at_construction(self) -> None:
        with self.assertRaisesRegex(TypeError, "unexpected_cell_option"):
            StaggeredSDIDModel(unexpected_cell_option=True)

    def test_requested_inference_is_visible_before_fit(self) -> None:
        specs = (
            StaggeredBootstrap(iterations=2, seed=7),
            StaggeredPlacebo(iterations=3, seed=9),
        )
        model = _model(inference=specs)
        self.assertEqual(model.inference, specs)

    def test_explicit_empty_inference_remains_point_only(self) -> None:
        study = _study()
        model = _model(inference=[])
        self.assertEqual(model.inference, ())
        model.fit(
            study=study,
            cells=StaggeredCells.common_pool(study=study),
        )
        self.assertEqual(model.inference, ())
        self.assertTrue(np.isfinite(model.result().att))
        self.assertTrue(model.cis_for_main_effects.empty)
        self.assertIsNone(model.result().inference_result)

    def test_default_inference_routing_matches_sdid_family(self) -> None:
        study = _study(
            {
                "T1": _ts("2024-01-05"),
                "T2": _ts("2024-01-05"),
                "C1": None,
                "C2": None,
                "C3": None,
            }
        )
        model = _model(inference=None)
        self.assertEqual(model.inference, ())
        with patch.object(model, "_run_inference", return_value=None):
            model.fit(
                study=study,
                cells=StaggeredCells.common_pool(study=study),
            )
        bootstrap = model.inference[0]
        self.assertIsInstance(bootstrap, StaggeredBootstrap)
        self.assertTrue(bootstrap.freeze_regularization)

    def test_observable_study_warnings_do_not_change_requested_engine(self) -> None:
        study = _study(
            {
                "T1": _ts("2024-01-05"),
                "T2": _ts("2024-01-05"),
                "C1": None,
                "C2": None,
                "C3": None,
            }
        )
        model = _model(inference=[StaggeredBootstrap(iterations=2)])
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            model.fit(
                study=study,
                cells=StaggeredCells.common_pool(study=study),
            )
        messages = [
            str(item.message)
            for item in caught
            if issubclass(item.category, StaggeredInferenceWarning)
        ]
        self.assertTrue(any("smallest donor pool has 3" in msg for msg in messages))
        self.assertTrue(any("2 total treated units" in msg for msg in messages))
        self.assertEqual(
            tuple(spec.label for spec in model.inference), ("staggered_bootstrap",)
        )


class StaggeredSDIDBootstrapTest(TestCase):
    class _FailingBootstrap(StaggeredBootstrap):
        def run(self, estimator: StaggeredSDIDModel) -> dict[str, Any]:
            raise ValueError("deliberate inference failure")

    def test_late_unsupported_cell_rejects_before_any_refit(self) -> None:
        study = _study()
        model = _model().fit(
            study=study,
            cells=StaggeredCells.from_donor_pools(
                study=study,
                donor_pools={
                    "T1": ("C1", "C2", "C3", "C4"),
                    "T2": ("C1", "C2", "C3", "C4"),
                    "T3": ("C1", "C2"),
                },
            ),
        )
        multiplicities = Counter({"T1": 1, "T3": 1, "C1": 1, "C3": 1})
        with patch.object(SDIDModel, "_refit_block") as refit:
            result = staggered_bootstrap._bootstrap_candidate(
                model, True, multiplicities
            )
        self.assertIsInstance(result, staggered_bootstrap._InvalidDraw)
        self.assertEqual(result.reason, "insufficient_distinct_donors")
        refit.assert_not_called()

    def test_unrepresented_cell_does_not_require_donor_support(self) -> None:
        study = _study()
        model = _model().fit(
            study=study,
            cells=StaggeredCells.from_donor_pools(
                study=study,
                donor_pools={
                    "T1": ("C1", "C2", "C3", "C4"),
                    "T2": ("C1", "C2", "C3", "C4"),
                    "T3": ("C3", "C4"),
                },
            ),
        )
        first = model.cell_fits[0]
        multiplicities = Counter({"T1": 1, "C1": 2, "C2": 1})
        actual = staggered_bootstrap._bootstrap_candidate(model, True, multiplicities)
        expected = staggered_bootstrap.StaggeredBootstrapInference._cell_draw(
            first, multiplicities, freeze_regularization=True
        )
        self.assertIsInstance(actual, staggered_bootstrap._DrawEstimate)
        self.assertIsNotNone(expected)
        self.assertAlmostEqual(actual.att, expected[1].att, places=12)
        self.assertAlmostEqual(
            actual.counterfactual_mean, expected[1].counterfactual_mean, places=12
        )

    def test_rejects_one_sided_intervals(self) -> None:
        """The engine guard holds even past the model's own check."""
        for tails in ("lower", "upper"):
            with self.subTest(ci_tails=tails):
                model = _model(inference=[])
                model.ci_tails = tails
                with self.assertRaisesRegex(
                    ValueError, "StaggeredBootstrap supports two-sided intervals only"
                ):
                    StaggeredBootstrap(iterations=2).run(model)

    def test_rejects_fewer_than_two_iterations(self) -> None:
        with self.assertRaisesRegex(ValueError, "`iterations` must be at least 2"):
            StaggeredBootstrap(iterations=1)

    def test_single_treated_bootstrap_reports_unavailable(self) -> None:
        study = _study({"T1": _ts("2024-01-05"), "C1": None, "C2": None})
        model = _model(inference=[]).fit(
            study=study, cells=StaggeredCells.common_pool(study=study)
        )
        bounds = StaggeredBootstrap(iterations=2).run(model)
        self.assertEqual(bounds["status"], "inference_unavailable")
        self.assertEqual(bounds["status_reason"], "fewer_than_two_treated_units")
        self.assertEqual(bounds["attempts"], 0)

    def test_one_cell_draws_reduce_to_ordinary_sdid_bootstrap(self) -> None:
        study = _study(
            {
                "T1": _ts("2024-01-05"),
                "T2": _ts("2024-01-05"),
                "C1": None,
                "C2": None,
                "C3": None,
            }
        )
        model = _model(
            inference=[
                StaggeredBootstrap(iterations=12, seed=4, freeze_regularization=True)
            ]
        ).fit(
            study=study,
            cells=StaggeredCells.common_pool(study=study),
        )
        bounds = model._inference_bounds["staggered_bootstrap"]
        cache: dict[tuple[int, int, bool], tuple[pd.Series, int]] = {}
        ordinary_bounds = Bootstrap(
            iterations=12, seed=4, freeze_regularization=True
        ).run(model.cell_fits[0].child, resample_cache=cache)
        np.testing.assert_allclose(
            bounds["draws"].to_numpy(),
            cache[(12, 4, True)][0].to_numpy(),
            rtol=0,
            atol=1e-10,
        )
        for key in ("value", "lower_ci", "upper_ci", "se", "df"):
            self.assertAlmostEqual(
                float(bounds[key]), float(ordinary_bounds[key]), places=10
            )

    def test_dispatch_uses_cell_model_solver_contract(self) -> None:
        study = _study(
            {
                "T1": _ts("2024-01-05"),
                "T2": _ts("2024-01-05"),
                "C1": None,
                "C2": None,
                "C3": None,
            }
        )
        with patch.object(
            staggered_bootstrap,
            "_PackedDispatcher",
            wraps=_dispatch._PackedDispatcher,
        ) as dispatch:
            _model(inference=[StaggeredBootstrap(iterations=2)]).fit(
                study=study,
                cells=StaggeredCells.common_pool(study=study),
            )
        dispatch_estimator = dispatch.call_args.args[0]
        self.assertIsInstance(dispatch_estimator, SDIDModel)
        self.assertEqual(dispatch_estimator.scipy_solver, "SLSQP")

    def test_pooled_dispatch_matches_serial_draws_and_interval(self) -> None:
        study = _study(
            {
                "T1": _ts("2024-01-05"),
                "T2": _ts("2024-01-05"),
                "C1": None,
                "C2": None,
                "C3": None,
            }
        )
        cells = StaggeredCells.common_pool(study=study)
        spec = StaggeredBootstrap(iterations=4, seed=7)
        with patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", float("inf")):
            serial = _model(inference=[spec]).fit(study=study, cells=cells)
        with (
            patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", 0.0),
            patch.object(parallel.mp, "cpu_count", return_value=8),
            patch.object(parallel.joblib, "cpu_count", return_value=8),
            patch.object(parallel, "_available_memory_bytes", return_value=1 << 40),
            patch.object(parallel, "_cgroup_available_memory_bytes", return_value=None),
            patch.dict(os.environ, {"SCMTOOLS_MAX_WORKERS": "2"}),
        ):
            pooled = _model(inference=[spec]).fit(study=study, cells=cells)
        serial_bounds = serial._inference_bounds["staggered_bootstrap"]
        pooled_bounds = pooled._inference_bounds["staggered_bootstrap"]
        np.testing.assert_array_equal(serial_bounds["draws"], pooled_bounds["draws"])
        for key in ("value", "lower_ci", "upper_ci", "se", "df"):
            self.assertEqual(serial_bounds[key], pooled_bounds[key])

    def test_all_inference_failures_preserve_point_only_result(self) -> None:
        study = _study()
        with self.assertWarnsRegex(
            StaggeredInferenceWarning, "deliberate inference failure"
        ):
            model = _model(inference=[self._FailingBootstrap(iterations=2)]).fit(
                study=study,
                cells=StaggeredCells.common_pool(study=study),
            )
        self.assertTrue(np.isfinite(model.result().att))
        self.assertTrue(model.cis_for_main_effects.empty)
        self.assertIsNone(model.result().inference_result)
        self.assertIn("staggered_bootstrap", model.inference_failures)

    def test_attempt_cap_reports_insufficient_valid_draws(self) -> None:
        study = _study()
        invalid = staggered_bootstrap._InvalidDraw("cell_refit_failed")
        with patch.object(
            staggered_bootstrap,
            "_bootstrap_candidate",
            return_value=invalid,
        ):
            model = _model(inference=[StaggeredBootstrap(iterations=2, seed=1)]).fit(
                study=study,
                cells=StaggeredCells.common_pool(study=study),
            )
        bounds = model._inference_bounds["staggered_bootstrap"]
        self.assertEqual(bounds["status"], "inference_unavailable")
        self.assertEqual(bounds["status_reason"], "insufficient_valid_draws")
        self.assertEqual(bounds["valid_draws"], 0)


class StaggeredRefitFailureTest(TestCase):
    @parameterized.expand(
        [
            (f"{engine}_{kind}", spec, error, dropped)
            for engine, spec in (
                ("bootstrap", StaggeredBootstrap(iterations=2, seed=1)),
                ("placebo", StaggeredPlacebo(iterations=2, seed=1)),
            )
            for kind, error, dropped in (
                ("numerical", NumericalError("solver did not converge"), False),
                # The type decides, not the message.
                ("other", RuntimeError("optimization failed"), True),
            )
        ]
    )
    def test_only_numerical_refit_errors_become_invalid_draws(
        self, _name: str, spec: Any, error: Exception, dropped: bool
    ) -> None:
        study = _five_donor_study()
        with (
            patch.object(SDIDModel, "_refit_block", side_effect=error),
            warnings.catch_warnings(),
        ):
            warnings.simplefilter("ignore")
            model = _model(inference=[spec]).fit(
                study=study, cells=StaggeredCells.common_pool(study=study)
            )
        self.assertEqual(spec.label in model.inference_failures, dropped)

    @staticmethod
    def _fail_placebo(*labels: str) -> Any:
        original = SDIDModel._refit_block

        def refit(self_: SDIDModel, *args: Any, **kwargs: Any) -> Any:
            prefix = kwargs.get("synthetic_unit_prefix", "")
            if any(f"_{label}_" in prefix for label in labels):
                raise NumericalError("OPTIMIZATION FAILED")
            return original(self_, *args, **kwargs)

        return patch.object(SDIDModel, "_refit_block", refit)

    def test_a_failed_placebo_refit_is_redrawn(self) -> None:
        study = _five_donor_study()
        with self._fail_placebo("placebo1"):
            model = _model(inference=[StaggeredPlacebo(iterations=4, seed=5)]).fit(
                study=study, cells=StaggeredCells.common_pool(study=study)
            )
        bounds = model._inference_bounds["staggered_placebo"]
        drawn = staggered_placebo.StaggeredPlaceboInference._common_pool_assignments(
            model, iterations=5, rng=np.random.default_rng(5)
        )
        self.assertEqual(bounds["status"], "succeeded")
        self.assertEqual(bounds["proposal"], "common_pool_direct")
        self.assertEqual((bounds["attempts"], bounds["rejected_draws"]), (5, 1))
        self.assertEqual(bounds["proposals"], 5)
        self.assertEqual(bounds["n_replicates"], 4)
        self.assertEqual(bounds["assignments"], drawn[:1] + drawn[2:])

    def test_a_failed_exact_placebo_refit_is_left_out(self) -> None:
        study = _study(
            {"T1": _ts("2024-01-05"), "C1": None, "C2": None, "C3": None}, noise=0.05
        )
        with self._fail_placebo("placebo1"):
            model = _model(inference=[StaggeredPlacebo(iterations=8)]).fit(
                study=study, cells=StaggeredCells.common_pool(study=study)
            )
        bounds = model._inference_bounds["staggered_placebo"]
        self.assertEqual(bounds["status"], "succeeded")
        self.assertEqual(bounds["proposal"], "single_cell_exact")
        self.assertEqual((bounds["attempts"], bounds["rejected_draws"]), (3, 1))
        self.assertEqual(bounds["n_replicates"], 2)
        self.assertEqual(bounds["df"], 1)

    def test_unavailable_placebo_keeps_refit_counts(self) -> None:
        study = _study(
            {"T1": _ts("2024-01-05"), "C1": None, "C2": None, "C3": None}, noise=0.05
        )
        with self._fail_placebo("placebo0", "placebo1"):
            model = _model(inference=[StaggeredPlacebo(iterations=8)]).fit(
                study=study, cells=StaggeredCells.common_pool(study=study)
            )
        bounds = model._inference_bounds["staggered_placebo"]
        self.assertEqual(bounds["status"], "inference_unavailable")
        self.assertEqual(bounds["status_reason"], "cell_refit_failed")
        self.assertEqual((bounds["attempts"], bounds["rejected_draws"]), (3, 2))


class StaggeredSDIDPlaceboTest(TestCase):
    def test_common_pool_placebo_is_finite_and_uses_t_cutoff(self) -> None:
        study = _study(
            {
                "T1": _ts("2024-01-05"),
                "T2": _ts("2024-01-05"),
                "T3": _ts("2024-01-07"),
                "C1": None,
                "C2": None,
                "C3": None,
                "C4": None,
                "C5": None,
            },
            noise=0.05,
        )
        model = _model(inference=[StaggeredPlacebo(iterations=8, seed=3)]).fit(
            study=study,
            cells=StaggeredCells.common_pool(study=study),
        )
        bounds = model._inference_bounds["staggered_placebo"]
        self.assertEqual(bounds["status"], "succeeded")
        self.assertEqual(bounds["df"], 4)
        self.assertEqual(bounds["distribution"], "t")
        self.assertEqual(bounds["proposal"], "common_pool_direct")
        self.assertEqual(len(bounds["assignments"]), 8)

    def test_single_treated_two_donor_interval_reduces_to_ordinary_sdid(self) -> None:
        study = _study(
            {
                "T1": _ts("2024-01-05"),
                "C1": None,
                "C2": None,
            },
            noise=0.05,
        )
        model = _model(inference=[StaggeredPlacebo(iterations=8, seed=3)]).fit(
            study=study,
            cells=StaggeredCells.common_pool(study=study),
        )
        staggered = model._inference_bounds["staggered_placebo"]
        ordinary = Placebo(ci_method="clt").run(model.cell_fits[0].child)
        self.assertEqual(staggered["proposal"], "single_cell_exact")
        self.assertEqual(staggered["n_replicates"], 2)
        for key in ("value", "lower_ci", "upper_ci", "se", "df"):
            self.assertAlmostEqual(
                float(staggered[key]), float(ordinary[key]), places=10
            )

    def test_distinct_pool_assignments_are_disjoint_and_pool_eligible(self) -> None:
        study, cells = _distinct_placebo_cells()
        with patch.object(staggered_placebo, "_MIN_FEASIBLE_ASSIGNMENTS", 1):
            model = _model(inference=[StaggeredPlacebo(iterations=2, seed=9)]).fit(
                study=study, cells=cells
            )
        bounds = model._inference_bounds["staggered_placebo"]
        self.assertEqual(bounds["status"], "succeeded")
        self.assertEqual(bounds["proposal"], "distinct_pool_enumeration")
        self.assertEqual(len(bounds["assignments"]), 2)
        self.assertEqual(len(bounds["assignments"]), len(set(bounds["assignments"])))
        self.assertEqual(bounds["n_replicates"], len(bounds["assignments"]))
        for assignment in bounds["assignments"]:
            assigned = [unit for cell_units in assignment for unit in cell_units]
            self.assertEqual(len(assigned), len(set(assigned)))
            for cell_units, record in zip(assignment, model.cell_fits):
                self.assertTrue(set(cell_units) <= set(record.donor_units))

    def test_small_enumerated_set_is_used_once_without_replacement(self) -> None:
        study, cells = _distinct_placebo_cells()
        with patch.object(staggered_placebo, "_MIN_FEASIBLE_ASSIGNMENTS", 1):
            model = _model(inference=[StaggeredPlacebo(iterations=20, seed=9)]).fit(
                study=study, cells=cells
            )
        bounds = model._inference_bounds["staggered_placebo"]
        assignments = bounds["assignments"]
        self.assertLess(len(assignments), 20)
        self.assertEqual(len(assignments), len(set(assignments)))
        self.assertEqual(bounds["n_replicates"], len(assignments))

    def test_placebo_dispatch_uses_cell_model_solver_contract(self) -> None:
        study = _five_donor_study()
        with patch.object(
            staggered_placebo, "redraw_refits", wraps=staggered_placebo.redraw_refits
        ) as dispatch:
            model = _model(inference=[StaggeredPlacebo(iterations=2)]).fit(
                study=study,
                cells=StaggeredCells.common_pool(study=study),
            )
        dispatch_estimator = dispatch.call_args.args[0]
        self.assertIsInstance(dispatch_estimator, SDIDModel)
        self.assertEqual(dispatch_estimator.scipy_solver, "SLSQP")
        self.assertEqual(
            model._inference_bounds["staggered_placebo"]["n_replicates"], 2
        )

    def test_pooled_placebo_dispatch_matches_serial_effects_and_interval(self) -> None:
        study = _five_donor_study()
        cells = StaggeredCells.common_pool(study=study)
        spec = StaggeredPlacebo(iterations=4, seed=11)
        with patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", float("inf")):
            serial = _model(inference=[spec]).fit(study=study, cells=cells)
        pool = _SerialPool()
        with (
            patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", 0.0),
            patch.object(_dispatch, "create_pool", return_value=pool) as create_pool,
        ):
            pooled = _model(inference=[spec]).fit(study=study, cells=cells)
        create_pool.assert_called()
        serial_bounds = serial._inference_bounds["staggered_placebo"]
        pooled_bounds = pooled._inference_bounds["staggered_placebo"]
        np.testing.assert_array_equal(
            serial_bounds["placebo_effects"], pooled_bounds["placebo_effects"]
        )
        for key in ("value", "lower_ci", "upper_ci", "se", "df"):
            self.assertEqual(serial_bounds[key], pooled_bounds[key])

    def test_trust_constr_child_forces_both_coordinators_serial(self) -> None:
        study = _study(
            {
                "T1": _ts("2024-01-05"),
                "T2": _ts("2024-01-05"),
                "C1": None,
                "C2": None,
                "C3": None,
            }
        )
        cells = StaggeredCells.common_pool(study=study)
        with (
            patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", 0.0),
            patch.object(_dispatch, "create_pool") as create_pool,
        ):
            _model(
                scipy_solver="trust-constr",
                inference=[
                    StaggeredBootstrap(iterations=2),
                    StaggeredPlacebo(iterations=2),
                ],
            ).fit(study=study, cells=cells)
        create_pool.assert_not_called()

    def test_infeasible_joint_assignment_reports_unavailable(self) -> None:
        study = _study()
        model = _model(inference=[StaggeredPlacebo(iterations=8, seed=1)]).fit(
            study=study,
            cells=StaggeredCells.common_pool(
                study=study,
                donor_units=("C1", "C2"),
            ),
        )
        bounds = model._inference_bounds["staggered_placebo"]
        self.assertEqual(bounds["status"], "inference_unavailable")
        self.assertEqual(bounds["status_reason"], "structurally_infeasible")
        self.assertEqual(bounds["valid_assignments"], 0)
        self.assertTrue(np.isnan(model.result().lower_ci))

    def test_rejection_sampler_attempt_cap_is_not_structural_infeasibility(
        self,
    ) -> None:
        study, cells = _distinct_placebo_cells()
        with (
            patch.object(staggered_placebo, "_ENUMERATION_LIMIT", 1),
            patch.object(staggered_placebo, "_MAX_ATTEMPT_MULTIPLIER", 1),
        ):
            model = _model(inference=[StaggeredPlacebo(iterations=8, seed=2)]).fit(
                study=study, cells=cells
            )
        bounds = model._inference_bounds["staggered_placebo"]
        self.assertEqual(bounds["status"], "inference_unavailable")
        self.assertEqual(bounds["status_reason"], "sampler_attempt_cap")
        self.assertEqual((bounds["proposals"], bounds["attempts"]), (8, 0))


class StaggeredPlaceboScaleAndExactFitTest(TestCase):
    def _placebo(self, study: StaggeredStudyConfig) -> StaggeredSDIDModel:
        return _model(inference=[StaggeredPlacebo(iterations=8, seed=3)]).fit(
            study=study, cells=StaggeredCells.common_pool(study=study)
        )

    def test_small_outcome_scale_is_not_floored(self) -> None:
        cells = [
            MagicMock(pre_rmspe=2e-6, treated_period_mass=3),
            MagicMock(pre_rmspe=4e-6, treated_period_mass=1),
        ]
        draws = [(1e-6, 1e-5), (2e-6, 2e-5), (-3e-6, 3e-5)]
        rmspe = [(1e-5, 2e-5), (2e-5, 1e-5), (4e-5, 3e-5)]
        fits = [
            tuple(
                staggered_placebo._CellPlaceboFit(effect=effect, pre_rmspe=scale)
                for effect, scale in zip(effects, scales)
            )
            for effects, scales in zip(draws, rmspe)
        ]
        effects = staggered_placebo.StaggeredPlaceboInference._studentized_effects(
            cast(StaggeredSDIDModel, MagicMock(cell_fits=cells)),
            fits,
            floor_frac=0.25,
        )
        expected = [
            0.75 * e0 * 2e-6 / r0 + 0.25 * e1 * 4e-6 / r1
            for (e0, e1), (r0, r1) in zip(draws, rmspe)
        ]
        np.testing.assert_allclose(effects.to_numpy(), expected, rtol=1e-12)

    def test_exact_treated_pre_fit_drops_with_warning(self) -> None:
        study = _study(
            {
                "T1": _ts("2024-01-05"),
                "T2": _ts("2024-01-05"),
                "T3": _ts("2024-01-07"),
                "C1": None,
                "C2": None,
                "C3": None,
                "C4": None,
                "C5": None,
            }
        )
        with self.assertWarnsRegex(
            StaggeredInferenceWarning, "pre-period fit is exact"
        ):
            model = self._placebo(study)
        self.assertIn(
            "pre-period fit is exact", model.inference_failures["staggered_placebo"]
        )
        self.assertTrue(model.cis_for_main_effects.empty)


class StaggeredMixedUnitIdTest(TestCase):
    """Numeric and string IDs mixed in one panel give the same inference as the
    all-string relabelling."""

    def _study(self, donor_ids: list[Any]) -> StaggeredStudyConfig:
        study = _five_donor_study()
        labels: dict[Any, Any] = {"T1": "t0", "T2": "t1", "T3": "t2"}
        labels.update(zip(["C1", "C2", "C3", "C4", "C5"], donor_ids))
        panel = study.panel.copy()
        panel["unit"] = panel["unit"].map(labels).astype(object)
        return replace(study, panel=panel)

    @parameterized.expand(
        [
            ("placebo", StaggeredPlacebo(iterations=8, seed=3)),
            ("bootstrap", StaggeredBootstrap(iterations=4, seed=7)),
        ]
    )
    def test_numeric_donor_ids_match_string_ids(
        self, _name: str, spec: StaggeredBootstrap | StaggeredPlacebo
    ) -> None:
        results = []
        for donor_ids in ([0, 1, 2, "c0", "c1"], ["0", "1", "2", "c0", "c1"]):
            study = self._study(donor_ids)
            model = _model(inference=[spec]).fit(
                study=study, cells=StaggeredCells.common_pool(study=study)
            )
            self.assertEqual(model.inference_failures, {})
            results.append(model._inference_bounds[spec.label])
        mixed, strings = results
        self.assertEqual(mixed["status"], "succeeded")
        for key in ("se", "lower_ci", "upper_ci"):
            self.assertAlmostEqual(mixed[key], strings[key], places=12)


class StaggeredInputCrashTest(TestCase):
    """Inputs that used to crash a staggered fit, or fail late without naming
    the cause."""

    def test_gsdid_did_correction_fits(self) -> None:
        """A cell base that records no SDID unit penalty still fits."""
        study = _study()
        model = StaggeredGSDIDModel(
            correction="did",
            cv_for_regularization=False,
            verbose=False,
            inference=[],
        ).fit(study=study, cells=StaggeredCells.common_pool(study=study))
        self.assertTrue(np.isfinite(model.result().att))
        self.assertTrue(
            all(r.unit_regularization_parameter is None for r in model.cell_fits)
        )

    def test_cell_pre_periods_count_the_cells_own_dates(self) -> None:
        """A cell whose units start late has fewer pre-periods than the study."""
        assignments: dict[str, pd.Timestamp | None] = {
            "T1": _ts("2024-01-05"),
            "C1": None,
            "C2": None,
            "T3": _ts("2024-01-07"),
            "C3": None,
            "C4": None,
        }
        panel = _panel(assignments)
        late = panel["unit"].isin(["T3", "C3", "C4"]) & (
            panel["ds"] < _ts("2024-01-06")
        )
        study = StaggeredStudyConfig(
            panel=panel[~late].reset_index(drop=True),
            outcome_var="outcome",
            unit_id_var="unit",
            date_var="ds",
            treatment_ds_var="first_treat",
        )
        cells = StaggeredCells.from_donor_pools(
            study=study, donor_pools={"T1": ("C1", "C2"), "T3": ("C3", "C4")}
        )
        with self.assertRaisesRegex(ValueError, r"cell 1 has 1\b"):
            _model().fit(study=study, cells=cells)

    def test_duplicate_unit_dates_raise(self) -> None:
        panel = _panel()
        with self.assertRaisesRegex(ValueError, r"duplicate.*'T1'"):
            StaggeredStudyConfig(
                panel=pd.concat([panel, panel.iloc[[0]]], ignore_index=True),
                outcome_var="outcome",
                unit_id_var="unit",
                date_var="ds",
                treatment_ds_var="first_treat",
            )

    def test_float_unit_ids_named_by_int_value_get_an_interval(self) -> None:
        panel = _panel(
            cast(
                Any,
                {
                    1.0: _ts("2024-01-05"),
                    2.0: _ts("2024-01-05"),
                    3.0: None,
                    4.0: None,
                    5.0: None,
                    6.0: None,
                },
            )
        )
        study = StaggeredStudyConfig(
            panel=panel,
            outcome_var="outcome",
            unit_id_var="unit",
            date_var="ds",
            treatment_ds_var="first_treat",
        )
        cells = StaggeredCells(
            cells=[
                StaggeredCellConfig(
                    treated_units=cast(Any, [1, 2]), donor_units=cast(Any, [3, 4, 5, 6])
                )
            ]
        )
        model = _model(inference=[StaggeredBootstrap(iterations=20, seed=7)]).fit(
            study=study, cells=cells
        )
        self.assertEqual(model.inference_failures, {})
        lower, upper = model.result().ci
        self.assertTrue(np.isfinite(lower) and np.isfinite(upper))


class StaggeredInputCheckTest(TestCase):
    """Inputs the staggered SDID model must reject up front, or handle the same
    way whatever their layout."""

    def test_date_column_named_effect_fits(self) -> None:
        panel = _panel().rename(columns={"ds": "effect"})
        study = StaggeredStudyConfig(
            panel=panel,
            outcome_var="outcome",
            unit_id_var="unit",
            date_var="effect",
            treatment_ds_var="first_treat",
        )
        model = _model().fit(study=study, cells=StaggeredCells.common_pool(study=study))
        event_study = model.event_study
        self.assertEqual(
            list(event_study.columns),
            ["event_time", "n_treated", "n_cells", "period", "effect"],
        )
        self.assertTrue(np.isfinite(event_study["effect"]).all())

    def test_date_column_named_after_a_residuals_column_is_rejected(self) -> None:
        study = StaggeredStudyConfig(
            panel=_panel().rename(columns={"ds": "residual"}),
            outcome_var="outcome",
            unit_id_var="unit",
            date_var="residual",
            treatment_ds_var="first_treat",
        )
        with self.assertRaisesRegex(ValueError, "cannot be named 'residual'"):
            _model().fit(study=study, cells=StaggeredCells.common_pool(study=study))

    def test_one_sided_interval_is_rejected_at_construction(self) -> None:
        with self.assertRaisesRegex(ValueError, "ci_tails='two' only"):
            _model(ci_tails="upper")

    def test_placebo_checks_the_feasible_set_before_subsampling(self) -> None:
        """Fewer iterations than the feasibility floor still form an interval
        when enough assignments are feasible."""
        study, cells = _distinct_placebo_cells()
        with patch.object(staggered_placebo, "_MIN_FEASIBLE_ASSIGNMENTS", 3):
            model = _model(inference=[StaggeredPlacebo(iterations=2, seed=9)]).fit(
                study=study, cells=cells
            )
        bounds = model._inference_bounds["staggered_placebo"]
        self.assertEqual(bounds["status"], "succeeded")
        self.assertEqual(bounds["n_replicates"], 2)

    def test_headline_skips_an_unavailable_engine(self) -> None:
        study, cells = _distinct_placebo_cells()
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            model = _model(
                inference=[
                    StaggeredPlacebo(iterations=2, seed=9),
                    StaggeredBootstrap(iterations=10, seed=7),
                ]
            ).fit(study=study, cells=cells)
        self.assertEqual(
            model._inference_bounds["staggered_placebo"]["status"],
            "inference_unavailable",
        )
        result = model.result().inference_result
        assert result is not None
        self.assertEqual(result.name, "staggered_bootstrap")
        self.assertEqual(model.result().method, "staggered_bootstrap")
        lower, upper = model.result().ci
        self.assertTrue(np.isfinite(lower) and np.isfinite(upper))

    def test_panel_row_order_does_not_change_the_interval(self) -> None:
        intervals = []
        for panel in (_panel(), _panel().iloc[::-1].reset_index(drop=True)):
            study = StaggeredStudyConfig(
                panel=panel,
                outcome_var="outcome",
                unit_id_var="unit",
                date_var="ds",
                treatment_ds_var="first_treat",
            )
            model = _model(inference=[StaggeredBootstrap(iterations=10, seed=7)]).fit(
                study=study, cells=StaggeredCells.common_pool(study=study)
            )
            intervals.append(model.result().ci)
        self.assertEqual(intervals[0], intervals[1])

    def test_backdating_runs_the_requested_inference(self) -> None:
        study, cells = _two_cell_backdating_cells()
        model = _model(do_backdating=True, inference=[]).fit(study=study, cells=cells)
        backdating_model = model.backdating_model
        assert backdating_model is not None
        self.assertEqual(backdating_model._inference_bounds, {})
        self.assertEqual(backdating_model.inference_failures, {})
