# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import time
import warnings
from collections.abc import Mapping
from dataclasses import dataclass, replace
from functools import partial
from typing import Any, cast, ClassVar, Self, Sequence

import numpy as np
import pandas as pd

from ..configs import (
    _MODEL_DEFAULT,
    _PLOT_DEFAULT,
    default,
    ModelConfig,
    PlotConfig,
    PlotStyle,
    resolve_plot_config,
    StaggeredCellConfig,
    StaggeredCells,
    StaggeredStudyConfig,
    StudyConfig,
)
from ..exceptions import _boundary, _untagged, SCMToolsWarning
from ..inference._dispatch import _dispatch_packed
from ..inference.staggered_bootstrap import StaggeredBootstrap
from ..inference.staggered_placebo import StaggeredPlacebo
from ..inference.staggered_routing import (
    resolve_staggered_inference,
    staggered_inference_notices,
    StaggeredInferenceSpec,
    StaggeredInferenceWarning,
)
from ..utils import plot_text
from ..utils.constants import (
    AVERAGE_EFFECT,
    ci_col,
    CITails,
    COL_ESTIMATE,
    COL_LOWER,
    COL_NO_DONORS,
    COL_NO_TREATED,
    COL_NOBS,
    COL_P_VALUE,
    COL_POINT_EST,
    COL_RELATIVE_DATE,
    COL_SE,
    COL_TREATED_UNITS,
    COL_UPPER,
    DONOR_COL_PREFIX,
    INTERCEPT,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_TIME_WEIGHTS,
    KEY_UNIT_REG_PARAM,
    KEY_UNIT_WEIGHTS,
    RELATIVE_EFFECT,
    TREATED_COL,
    validate_bool,
)
from ..utils.data_prep import DONOR_QUALITY_MESSAGE
from ..utils.main import print_df, today, vprint, warn_caller
from ..utils.parallel import single_threaded_blas
from ..utils.stats import relative_effect_denom
from ._model_base import own_model, plot_module
from .base import _CollateSpec, SCMToolsModel
from .fit_result import StaggeredFitResult
from .gsdid_model import GSDIDModel
from .sdid_model import SDIDModel


# Off by default: backdating refits every cell and runs default inference.
_BACKDATING_OFF: bool = default(False)
_CELL_TREATMENT_VAR = "__scmtools_cell_treated__"
_COHORT_INFERENCE_WARNING = (
    "Cohort intervals are secondary to the aggregate ATT, and the aggregate "
    "interval is not a combination of them. They are marginal and not adjusted "
    "for multiplicity, so do not use them to pick out specific cohorts; base "
    "claims on the aggregate. Small cohorts give wide intervals, and an interval "
    "that includes zero is not evidence of no effect."
)
_COHORT_INFERENCE_COLUMNS = (
    "lower_ci",
    "upper_ci",
    "se",
    "p_value",
    "inference_method",
    "inference_status",
    "inference_reason",
)


def _effective_donors(unit_weights: pd.Series) -> float:
    sum_sq = float(
        np.square(unit_weights.drop(labels=[INTERCEPT], errors="ignore")).sum()
    )
    return 1.0 / sum_sq if sum_sq > 0 else float("nan")


@dataclass(frozen=True)
class CellFitRecord:
    """Point-estimation output for one canonical staggered donor cell.

    Attributes:
        cell_id: "cell_<index>", by position in `cells`.
        adoption_ds: The cell's adoption date.
        post_end_ds: Last date of the cell's panel.
        treated_units: Treated unit IDs.
        donor_units: Donor unit IDs.
        treated_source_units: Treated columns in the cell model's wide frames.
        donor_source_units: Donor columns in the cell model's wide frames.
        n_pre_periods: Pre-period dates the cell uses.
        n_post_periods: Post-period dates the cell uses.
        treated_period_mass: Treated units times post periods; the cell's
            aggregation weight before normalization.
        att: The cell's average effect.
        counterfactual_mean: Mean post-period counterfactual.
        pre_rmspe: Pre-period RMSPE of observed against counterfactual.
        unit_regularization_parameter: The cell's SDID unit penalty; None
            for a cell base that records none, such as `correction="did"`.
        gsdid_regularization_parameter: The cell's GSDID ridge penalty; None
            for SDID cells.
        child: The fitted cell model.
        donor_quality_notes: The `check_donor_quality` warnings the cell fit
            raised, which the parent fit reports as one warning.
    """

    cell_id: str
    adoption_ds: pd.Timestamp
    post_end_ds: pd.Timestamp
    treated_units: tuple[str, ...]
    donor_units: tuple[str, ...]
    treated_source_units: tuple[str, ...]
    donor_source_units: tuple[str, ...]
    n_pre_periods: int
    n_post_periods: int
    treated_period_mass: int
    att: float
    counterfactual_mean: float
    pre_rmspe: float
    unit_regularization_parameter: float | None
    gsdid_regularization_parameter: float | None
    child: SDIDModel
    donor_quality_notes: tuple[str, ...] = ()


# Columns `StaggeredSDIDModel.predict()` / `residuals()` add beside the date.
_RESERVED_DATE_NAMES = frozenset(
    {
        "adoption_ds",
        "cell_id",
        "event_time",
        "n_treated",
        "observed",
        "period",
        "predicted",
        "residual",
    }
)


@_boundary
class StaggeredSDIDModel(SCMToolsModel):
    """Experimental staggered orchestrator over independent SDID-family donor cells.

    Not validated for production inference. As an experimental name it is
    outside the package deprecation policy and can change or be removed in any
    release.

    Args:
        inference: `StaggeredBootstrap` / `StaggeredPlacebo` specs with unique
            labels; the first that forms an interval (status "succeeded") supplies
            the headline CI, else the first that returns. None uses
            `StaggeredPlacebo()` for one treated unit, else
            `StaggeredBootstrap(freeze_regularization=True)`; `[]` runs no
            inference.
        confidence_level: Level of every interval and test. Defaults to 0.95.
        ci_tails: Must be "two": the staggered engines build two-sided
            intervals only.
        do_backdating: Split each cell's pre-period at `backdating_test_split`
            and refit the cells at the pseudo adoption dates with the same
            donors. Defaults to False, unlike the other models.
        backdating_test_split: Final fraction of each cell's pre-period dates
            used as the backdating post-period. Defaults to 0.3.
        decimals: Rounding of printed tables. Defaults to 4.
        verbose: Print progress and results. Defaults to True.
        config: Shared base arguments. An explicit argument wins over `config`,
            which wins over the default.
        cohort_inference: Also compute a marginal interval per cell with the
            cell model's default inference, shown in `cell_effects`; the
            intervals are not adjusted for multiplicity.
        **cell_kwargs: Other arguments of each cell model (`SDIDModel`, or
            `GSDIDModel` in `StaggeredGSDIDModel`), including `n_jobs`, which
            also caps the pools that fit cells and run staggered inference.
            Those this model sets itself (level, tails, decimals, verbosity,
            backdating, placebo, jackknife, inference, weight printing) are
            rejected.

    Raises:
        TypeError: `cohort_inference` is not a bool, or `inference` holds
            another spec type.
        ValueError: `inference` labels repeat, or `ci_tails` is not "two".
    """

    _estimator_label: ClassVar[str] = "Staggered SDID"
    _cell_model_class: ClassVar[type[SDIDModel]] = SDIDModel
    _COLLATE_SPEC: ClassVar[_CollateSpec] = _CollateSpec(
        rename_main_to_estimate=True,
        include_main_cis=True,
        optional_summary_sources=(),
        leading_scalar_cols=(
            (COL_NO_TREATED, "n_treated_units"),
            (COL_NO_DONORS, "n_donors"),
        ),
        treated_label_col=COL_TREATED_UNITS,
    )

    def __init__(
        self,
        *,
        inference: Sequence[StaggeredBootstrap | StaggeredPlacebo] | None = None,
        confidence_level: float = _MODEL_DEFAULT["confidence_level"],
        ci_tails: CITails = _MODEL_DEFAULT["ci_tails"],
        do_backdating: bool = _BACKDATING_OFF,
        backdating_test_split: float = _MODEL_DEFAULT["backdating_test_split"],
        decimals: int = _MODEL_DEFAULT["decimals"],
        verbose: bool = _MODEL_DEFAULT["verbose"],
        config: ModelConfig | None = None,
        cohort_inference: bool = False,
        **cell_kwargs: Any,
    ) -> None:
        super().__init__(
            confidence_level=confidence_level,
            ci_tails=ci_tails,
            do_backdating=do_backdating,
            backdating_test_split=backdating_test_split,
            decimals=decimals,
            verbose=verbose,
            config=config,
        )
        if self.ci_tails != "two":
            raise ValueError(
                f"{type(self).__name__} supports ci_tails='two' only; its "
                f"inference engines cannot build a one-sided interval (got "
                f"{self.ci_tails!r})."
            )
        self.cohort_inference = validate_bool("cohort_inference", cohort_inference)
        self._cell_kwargs = dict(cell_kwargs)
        self._requested_inference = None if inference is None else tuple(inference)
        if any(
            not isinstance(spec, (StaggeredBootstrap, StaggeredPlacebo))
            for spec in self._requested_inference or ()
        ):
            raise TypeError(
                "`inference` accepts StaggeredBootstrap and StaggeredPlacebo "
                "specs only."
            )
        labels = [spec.label for spec in self._requested_inference or ()]
        duplicate_labels = sorted(
            {label for label in labels if labels.count(label) > 1}
        )
        if duplicate_labels:
            raise ValueError(
                "`inference` labels must be unique; duplicate labels: "
                f"{duplicate_labels}. Fit same-construction sensitivity runs "
                "separately."
            )
        self.study: StaggeredStudyConfig | None = None
        self.cells: StaggeredCells | None = None
        self.cell_fits: tuple[CellFitRecord, ...] = ()
        self.inference_comparison = pd.DataFrame()
        self._inference_bounds: dict[str, dict[str, Any]] = {}
        self.inference_failures: dict[str, str] = {}
        self._resolved_inference: tuple[StaggeredInferenceSpec, ...] = ()
        self.inference_notices: tuple[str, ...] = ()
        self._cohort_inference_results: dict[str, dict[str, Any]] = {}
        self.backdating_model: StaggeredSDIDModel | None = None
        self.backdating_failure: str | None = None
        self._new_child()  # fail fast on unsupported cell-model kwargs

    @property
    def inference(self) -> tuple[StaggeredInferenceSpec, ...]:
        """The requested inference specs, else those the last fit resolved."""
        if self._requested_inference is not None:
            return self._requested_inference
        return self._resolved_inference

    def _new_child(self) -> SDIDModel:
        return own_model(
            self._cell_model_class,
            **self._cell_kwargs,
            confidence_level=self.confidence_level,
            ci_tails=self.ci_tails,
            decimals=self.decimals,
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            inference=[],
            print_weights=False,
        )

    @staticmethod
    def _adoption_ds(
        study: StaggeredStudyConfig,
        cell: StaggeredCellConfig,
    ) -> pd.Timestamp:
        return cast(pd.Timestamp, study.unit_treatment_dates[cell.treated_units[0]])

    @staticmethod
    def _validate_sdid_cell(
        study: StaggeredStudyConfig,
        cell: StaggeredCellConfig,
        *,
        index: int,
    ) -> None:
        adoption_ds = StaggeredSDIDModel._adoption_ds(study, cell)
        pre, _post = cell.resolve_dates(
            adoption_ds=adoption_ds, dates=study._unique_dates
        )
        # Count the dates the cell's own units are observed on; a cell of
        # late-starting units has fewer pre-periods than the study.
        units = (*cell.treated_units, *cell.donor_units)
        rows = np.concatenate([study._rows_by_unit[unit] for unit in units])
        n_pre = int(pre.isin(study.panel[study.date_var].iloc[rows]).sum())
        if n_pre < 2:
            raise ValueError(
                f"StaggeredSDIDModel requires at least 2 pre-periods per cell; "
                f"cell {index} has {n_pre}."
            )

    @staticmethod
    def _cell_study(
        study: StaggeredStudyConfig,
        cell: StaggeredCellConfig,
    ) -> StudyConfig:
        adoption_ds = StaggeredSDIDModel._adoption_ds(study, cell)
        pre, post = cell.resolve_dates(
            adoption_ds=adoption_ds, dates=study._unique_dates
        )
        units = set(cell.treated_units) | set(cell.donor_units)
        rows = np.sort(np.concatenate([study._rows_by_unit[unit] for unit in units]))
        sub = study.panel.iloc[rows]
        panel = sub[sub[study.date_var].isin(pre.append(post))].copy()
        treatment_var = _CELL_TREATMENT_VAR
        while treatment_var in panel.columns:
            treatment_var = f"{treatment_var}_"
        panel[treatment_var] = (
            panel[study.unit_id_var].isin(cell.treated_units).astype(int)
        )
        with warnings.catch_warnings():
            # Chosen pre/post windows leave gaps on the date axis by design.
            warnings.filterwarnings("ignore", ".*unevenly spaced", SCMToolsWarning)
            return StudyConfig(
                panel=panel,
                outcome_var=study.outcome_var,
                unit_id_var=study.unit_id_var,
                date_var=study.date_var,
                covariates=study.covariates,
                treatment_var=treatment_var,
                treatment_ds=adoption_ds,
                zero_fill=study.zero_fill,
            )

    @staticmethod
    def _record_from_child(
        *,
        cell_id: str,
        cell: StaggeredCellConfig,
        cell_study: StudyConfig,
        child: SDIDModel,
    ) -> CellFitRecord:
        results = child.main_results
        adoption_ds = cell_study.treatment_ds
        observed = results[KEY_OBSERVED].iloc[:, 0]
        predicted = results[KEY_PREDICTED].iloc[:, 0]
        pre_residual = (
            observed.loc[observed.index < adoption_ds]
            - predicted.loc[predicted.index < adoption_ds]
        )
        post_predicted = predicted.loc[predicted.index >= adoption_ds]
        att = float(results[KEY_ESTIMATED_EFFECTS].loc[AVERAGE_EFFECT].iloc[0])
        gsdid_penalty = getattr(child, "selected_alpha_", None)
        unit_penalty = results.get(KEY_UNIT_REG_PARAM)
        treated_sources = tuple(
            TREATED_COL if len(cell.treated_units) == 1 else f"{TREATED_COL}_{unit}"
            for unit in cell.treated_units
        )
        donor_sources = tuple(f"{DONOR_COL_PREFIX}{unit}" for unit in cell.donor_units)
        return CellFitRecord(
            cell_id=cell_id,
            adoption_ds=adoption_ds,
            post_end_ds=cell_study.panel_end_ds,
            treated_units=tuple(cell.treated_units),
            donor_units=tuple(cell.donor_units),
            treated_source_units=treated_sources,
            donor_source_units=donor_sources,
            n_pre_periods=len(cell_study.pre_periods),
            n_post_periods=len(cell_study.post_periods),
            treated_period_mass=len(cell.treated_units) * len(cell_study.post_periods),
            att=att,
            counterfactual_mean=float(post_predicted.mean()),
            pre_rmspe=float(np.sqrt(np.mean(np.square(pre_residual.to_numpy())))),
            unit_regularization_parameter=(
                None if unit_penalty is None else float(unit_penalty)
            ),
            gsdid_regularization_parameter=(
                None if gsdid_penalty is None else float(gsdid_penalty)
            ),
            child=child,
        )

    @staticmethod
    def _fit_cell(
        study: StaggeredStudyConfig,
        task: tuple[int, StaggeredCellConfig, SDIDModel],
    ) -> CellFitRecord:
        index, cell, child = task
        cell_study = StaggeredSDIDModel._cell_study(study, cell)
        # Recorded rather than raised so a pooled worker returns them too.
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            child.fit(study=cell_study)
        notes = []
        for warning in caught:
            message = _untagged(str(warning.message))
            if issubclass(
                warning.category, SCMToolsWarning
            ) and DONOR_QUALITY_MESSAGE.match(message):
                notes.append(message)
            else:
                warnings.warn_explicit(
                    warning.message, warning.category, warning.filename, warning.lineno
                )
        record = StaggeredSDIDModel._record_from_child(
            cell_id=f"cell_{index}",
            cell=cell,
            cell_study=cell_study,
            child=child,
        )
        return replace(record, donor_quality_notes=tuple(notes))

    @staticmethod
    def _warn_donor_quality(records: Sequence[CellFitRecord]) -> None:
        """Reports the cells' donor-quality notes as one warning."""
        flagged = [record.cell_id for record in records if record.donor_quality_notes]
        if not flagged:
            return
        shown = ", ".join(flagged[:10])
        if len(flagged) > 10:
            shown += f", and {len(flagged) - 10} more"
        warn_caller(
            f"{len(flagged)} of {len(records)} donor cells have donors far from "
            f"the treated level ({shown}); such donors widen intervals without "
            "improving the fit. Each cell's notes are in "
            "`cell_fits[i].donor_quality_notes`."
        )

    def _backdating_inputs(
        self,
        study: StaggeredStudyConfig,
        cells: StaggeredCells,
    ) -> tuple[StaggeredStudyConfig, StaggeredCells]:
        """Split each cell's pre window into a pseudo study with the same donors."""
        split = self.backdating_test_split
        adoption: dict[str, pd.Timestamp] = {}
        donor_pools: dict[str, Sequence[str]] = {}
        pre_dates: dict[str, tuple[pd.Timestamp, ...]] = {}
        post_dates: dict[str, tuple[pd.Timestamp, ...]] = {}
        short: list[int] = []
        for cell in cells:
            pre, _ = cell.resolve_dates(
                adoption_ds=self._adoption_ds(study, cell), dates=study._unique_dates
            )
            cut = int(np.floor((1 - split) * len(pre))) + 1  # SDIDModel's rule
            if cut < 2 or len(pre) - cut < 2:
                short.append(len(pre))
                continue
            for unit in cell.treated_units:
                adoption[unit] = pre[cut]
                donor_pools[unit] = cell.donor_units
                pre_dates[unit] = tuple(pre[:cut])
                post_dates[unit] = tuple(pre[cut:])
        if short:
            raise ValueError(
                f"{len(short)} of {len(cells)} cells have too few "
                f"pre-periods to split at backdating_test_split={split}; need at "
                "least 2 pseudo-pre and 2 pseudo-post periods (shortest pre "
                f"window: {min(short)})"
            )
        pseudo = replace(
            study,
            panel=study.panel.assign(
                **{study.treatment_ds_var: study.panel[study.unit_id_var].map(adoption)}
            ),
        )
        return pseudo, StaggeredCells.from_donor_pools(
            study=pseudo,
            donor_pools=donor_pools,
            pre_dates=pre_dates,
            post_dates=post_dates,
        )

    def _run_backdating(
        self,
        study: StaggeredStudyConfig,
        cells: StaggeredCells,
    ) -> None:
        try:
            pseudo_study, pseudo_cells = self._backdating_inputs(study, cells)
            model = own_model(
                type(self),
                inference=self._requested_inference,
                confidence_level=self.confidence_level,
                ci_tails="two",
                decimals=self.decimals,
                verbose=False,
                **self._cell_kwargs,
            )
            with warnings.catch_warnings():
                # Main-fit notices would repeat; an interval failure is reported below.
                warnings.simplefilter("ignore", StaggeredInferenceWarning)
                warnings.filterwarnings(
                    "ignore", r"\d+ of \d+ donor cells have donors far", SCMToolsWarning
                )
                model.fit(study=pseudo_study, cells=pseudo_cells)
        except Exception as error:
            # A diagnostic must not discard a finished main fit.
            self.backdating_failure = f"{type(error).__name__}: {error}"
            warnings.warn(
                f"Backdating skipped ({self.backdating_failure}); the main fit "
                "is unchanged.",
                RuntimeWarning,
                stacklevel=3,
            )
            return
        self.backdating_model = model
        self.backdating_results = {
            KEY_ESTIMATED_EFFECTS: pd.concat(
                [model.main_results[KEY_ESTIMATED_EFFECTS], model.cis_for_main_effects],
                axis=1,
            )
        }
        if model.inference_failures:
            self.backdating_failure = "interval unavailable: " + "; ".join(
                f"{label}: {reason}"
                for label, reason in model.inference_failures.items()
            )
            warnings.warn(
                "Backdating interval unavailable (see `backdating_failure`); the "
                "backdating point estimate is kept.",
                StaggeredInferenceWarning,
                stacklevel=3,
            )

    @staticmethod
    def _total_treated_period_mass(records: Sequence[CellFitRecord]) -> int:
        total_mass = sum(record.treated_period_mass for record in records)
        if total_mass <= 0:
            raise ValueError(
                "StaggeredSDIDModel requires positive treated-period mass."
            )
        return total_mass

    def fit(
        self,
        *,
        study: StaggeredStudyConfig,
        cells: StaggeredCells,
    ) -> Self:
        """Fits each donor cell and averages the cell ATTs by treated unit-periods.

        Args:
            study: The staggered study; covariates are not supported.
            cells: The donor cells, validated against `study`.

        Returns:
            This model, fitted.

        Raises:
            ValueError: `study` has covariates, its date column has a name
                `predict()` and `residuals()` use for their own columns, or a
                cell's effect or counterfactual mean is not finite.
        """
        if study.date_var in _RESERVED_DATE_NAMES:
            raise ValueError(
                f"`date_var` cannot be named {study.date_var!r}: StaggeredSDIDModel "
                "uses that name for its own column in `predict()` and "
                f"`residuals()`; rename it. Reserved: {sorted(_RESERVED_DATE_NAMES)}."
            )
        fit_started = time.time()
        self.main_results = {}
        self.cell_fits = ()
        self.study = None
        self.cells = None
        self.cis_for_main_effects = pd.DataFrame()
        self.inference_comparison = pd.DataFrame()
        self._inference_bounds = {}
        self.inference_failures = {}
        self._resolved_inference = ()
        self.inference_notices = ()
        self._cohort_inference_results = {}
        self.backdating_results = {}
        self.backdating_model = None
        self.backdating_failure = None
        if study.covariates:
            raise ValueError(
                "StaggeredSDIDModel does not support covariates: SDID "
                "covariate stacking has not been validated for staggered studies."
            )
        cells = cells.validate_for(study)
        for index, cell in enumerate(cells):
            self._validate_sdid_cell(study, cell, index=index)
        n_treated_units = len(study.treated_units)
        self._resolved_inference = resolve_staggered_inference(
            self._requested_inference,
            n_treated_units=n_treated_units,
        )
        self.inference_notices = staggered_inference_notices(
            cells,
            n_treated_units=n_treated_units,
            inference=self._resolved_inference,
        )
        for notice in self.inference_notices:
            warnings.warn(notice, StaggeredInferenceWarning, stacklevel=2)

        donor_pool_sizes = [len(cell.donor_units) for cell in cells]
        donor_universe = {unit for cell in cells for unit in cell.donor_units}
        donor_pool_range = (
            f"{min(donor_pool_sizes):,} to {max(donor_pool_sizes):,}"
            if donor_pool_sizes
            else "n/a"
        )
        vprint("GETTING STAGGERED SDID RESULTS...\n", verbose=self.verbose)
        vprint(
            f"{'*' * 4} Sample sizes {'*' * 4}\n"
            f"Number of treated units: {n_treated_units:,}\n"
            f"Number of donor units: {len(donor_universe):,}\n"
            f"Number of donor cells: {len(cells):,}\n"
            f"Donor pool size range: {donor_pool_range}",
            verbose=self.verbose,
        )
        # Build cell models here, not in workers, so construction-time logging
        # runs once in this process.
        tasks = [(index, cell, self._new_child()) for index, cell in enumerate(cells)]
        with single_threaded_blas():
            records = _dispatch_packed(
                self._new_child(), tasks, partial(self._fit_cell, study)
            )
            self._warn_donor_quality(records)

            total_mass = self._total_treated_period_mass(records)
            invalid_records = [
                record.cell_id
                for record in records
                if not np.isfinite(record.att)
                or not np.isfinite(record.counterfactual_mean)
            ]
            if invalid_records:
                raise ValueError(
                    "StaggeredSDIDModel cell fits must have finite effects and "
                    f"counterfactual means; invalid cells: {invalid_records}."
                )
            att = (
                sum(record.treated_period_mass * record.att for record in records)
                / total_mass
            )
            counterfactual_mean = (
                sum(
                    record.treated_period_mass * record.counterfactual_mean
                    for record in records
                )
                / total_mass
            )
            relative_att = att / float(relative_effect_denom(counterfactual_mean))
            self.study = study
            self.cells = cells
            self.cell_fits = tuple(records)
            self.outcome_var = study.outcome_var
            self.covariates = list(study.covariates)
            self.date_var = study.date_var
            self.unit_id_var = study.unit_id_var
            self.treatment_ds_var = study.treatment_ds_var
            self.n_treated_units = n_treated_units
            self.n_donors = len({unit for cell in cells for unit in cell.donor_units})

            self.main_results = {
                KEY_ESTIMATED_EFFECTS: pd.DataFrame(
                    {TREATED_COL: [att, relative_att]},
                    index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
                )
            }
            self._run_inference()
            if self.cohort_inference:
                warnings.warn(
                    _COHORT_INFERENCE_WARNING,
                    StaggeredInferenceWarning,
                    stacklevel=2,
                )
                self._run_cohort_inference()
            if self.do_backdating:
                self._run_backdating(study, cells)
        print_df(
            self.main_results[KEY_ESTIMATED_EFFECTS].rename(
                columns={TREATED_COL: COL_ESTIMATE}
            ),
            text="Estimated Effects",
            decimals=self.decimals,
            verbose=self.verbose,
        )
        if self.backdating_results:
            print_df(
                self.backdating_results[KEY_ESTIMATED_EFFECTS].rename(
                    columns={TREATED_COL: COL_ESTIMATE}
                ),
                text="Backdating Effects",
                decimals=self.decimals,
                verbose=self.verbose,
            )
        if self.verbose:
            cell_effects_for_display = (
                self.cell_effects.reset_index()
                .rename(
                    columns={
                        "cell_id": "Cell",
                        "adoption_ds": "Adoption Date",
                        "post_end_ds": "Post End Date",
                        "n_treated": "Treated Units",
                        "n_donors": "Donors",
                        "n_pre": "Pre Periods",
                        "n_post": "Post Periods",
                        "weight": "Aggregation Weight",
                        "att": "ATT",
                    }
                )
                .sort_values(["Adoption Date", "Cell"])
                .set_index("Cell")
            )
            print_df(
                cell_effects_for_display[
                    [
                        "Adoption Date",
                        "Post End Date",
                        "Treated Units",
                        "Donors",
                        "Pre Periods",
                        "Post Periods",
                        "Aggregation Weight",
                        "ATT",
                    ]
                ],
                text="Cell Effects",
                decimals=self.decimals,
                verbose=True,
            )
        vprint(
            f"\nHeadline Inference: {self.result().summary()}",
            verbose=self.verbose,
        )
        vprint(
            "\nAggregate Runtime: ",
            f"{(time.time() - fit_started) / 60:,.2f}",
            "minutes",
            verbose=self.verbose,
        )
        return self

    def result(self) -> StaggeredFitResult:
        """Returns the typed result of the fit.

        Returns:
            A `StaggeredFitResult` over this model.

        Raises:
            AttributeError: The model is not fitted.
        """
        if not self.main_results:
            raise AttributeError(f"result(): {self._NOT_FITTED_MSG}")
        return StaggeredFitResult(self)

    @staticmethod
    def _bounds_value(bounds: Mapping[str, Any], key: str) -> float:
        value = bounds.get(key, float("nan"))
        return float("nan") if value is None or pd.isna(value) else float(value)

    def _bounds_to_frame(self, bounds: Mapping[str, Any]) -> pd.DataFrame:
        lower = ci_col(self.confidence_level, "Lower", self.ci_tails)
        upper = ci_col(self.confidence_level, "Upper", self.ci_tails)
        return pd.DataFrame(
            {
                lower: [
                    self._bounds_value(bounds, "lower_ci"),
                    self._bounds_value(bounds, "relative_lower_ci"),
                ],
                upper: [
                    self._bounds_value(bounds, "upper_ci"),
                    self._bounds_value(bounds, "relative_upper_ci"),
                ],
                COL_SE: [
                    self._bounds_value(bounds, "se"),
                    self._bounds_value(bounds, "relative_se"),
                ],
                COL_P_VALUE: [
                    self._bounds_value(bounds, "p_value"),
                    self._bounds_value(bounds, "relative_p_value"),
                ],
            },
            index=pd.Index([AVERAGE_EFFECT, RELATIVE_EFFECT]),
        )

    def _run_inference(self) -> None:
        frames: list[pd.DataFrame] = []
        statuses: list[str] = []
        rows: list[dict[str, Any]] = []
        for spec in self._resolved_inference:
            try:
                bounds = spec.run(self)
            except Exception as error:
                reason = f"{type(error).__name__}: {error}"
                self.inference_failures[spec.label] = reason
                warnings.warn(
                    f"{spec.label!r} inference failed ({reason}); preserving the "
                    "point estimate and dropping this interval.",
                    StaggeredInferenceWarning,
                    stacklevel=3,
                )
                continue
            self._inference_bounds[spec.label] = bounds
            frame = self._bounds_to_frame(bounds)
            frames.append(frame)
            statuses.append(str(bounds.get("status", "succeeded")))
            for effect in (AVERAGE_EFFECT, RELATIVE_EFFECT):
                rows.append(
                    {
                        "method": spec.label,
                        "effect": effect,
                        "estimate": float(
                            self.main_results[KEY_ESTIMATED_EFFECTS].loc[effect].iloc[0]
                        ),
                        "ci_lower": float(frame.loc[effect].iloc[0]),
                        "ci_upper": float(frame.loc[effect].iloc[1]),
                        "se": float(frame.loc[effect, COL_SE]),
                        "p_value": float(frame.loc[effect, COL_P_VALUE]),
                        "ci_method": str(bounds.get("method", "")),
                        "ci_tails": str(bounds.get("ci_tails", "two")),
                    }
                )
        # The headline is the first engine that formed an interval, as in
        # `FitResult`, else the first that returned.
        headline = next((i for i, s in enumerate(statuses) if s == "succeeded"), 0)
        self.cis_for_main_effects = frames[headline] if frames else pd.DataFrame()
        self.inference_comparison = pd.DataFrame.from_records(rows)

    def _run_cohort_inference(self) -> None:
        records = list(self._require_cell_fits())
        try:
            results = _dispatch_packed(self._new_child(), records, self._cohort_bounds)
        except Exception as error:
            warnings.warn(
                f"Cohort inference dispatch failed ({type(error).__name__}: {error}); "
                "retrying serially.",
                StaggeredInferenceWarning,
                stacklevel=2,
            )
            results = [self._cohort_bounds(record) for record in records]
        self._cohort_inference_results = {
            record.cell_id: bounds for record, bounds in zip(records, results)
        }

    @staticmethod
    def _cohort_bounds(record: CellFitRecord) -> dict[str, Any]:
        child = record.child
        method = "unknown"
        try:
            specs = child.default_inference_specs(
                child.n_treated_units,
                child.n_donors,
            )
            if not specs:
                raise ValueError("no_inference_specs")
            method = specs[0].label
            _, _, comparison, bounds = child._run_inference_methods(
                inference_specs=specs,
                do_placebo_analysis=False,
                verbose=False,
            )
            raw_bounds = next(iter(bounds.values()), {})
            effect_rows = comparison[comparison["effect"] == AVERAGE_EFFECT]
            if effect_rows.empty:
                notices = getattr(child, "_inference_notices", [])
                return StaggeredSDIDModel._unavailable_cohort_inference(
                    method,
                    "; ".join(notices) or "inference_unavailable",
                )
            row = effect_rows.iloc[0]
            resolved_method = str(row.get("method", method)) or method
            status = str(raw_bounds.get("status", "succeeded"))
            reason = str(raw_bounds.get("status_reason", ""))
            if status != "succeeded" and not reason:
                reason = "inference_unavailable"
            return {
                "lower_ci": float(row["ci_lower"]),
                "upper_ci": float(row["ci_upper"]),
                "se": float(row["se"]),
                "p_value": float(row["p_value"]),
                "inference_method": resolved_method,
                "inference_status": status,
                "inference_reason": reason,
            }
        except Exception as error:
            return StaggeredSDIDModel._unavailable_cohort_inference(
                method,
                f"{type(error).__name__}: {error}",
            )

    @staticmethod
    def _unavailable_cohort_inference(
        method: str,
        reason: str,
    ) -> dict[str, Any]:
        return {
            "lower_ci": float("nan"),
            "upper_ci": float("nan"),
            "se": float("nan"),
            "p_value": float("nan"),
            "inference_method": method,
            "inference_status": "inference_unavailable",
            "inference_reason": reason,
        }

    def _require_cell_fits(self) -> tuple[CellFitRecord, ...]:
        if not self.cell_fits:
            raise AttributeError(f"cell results: {self._NOT_FITTED_MSG}")
        return self.cell_fits

    @property
    def cell_effects(self) -> pd.DataFrame:
        """Per-cell ATT, sizes and weight by `cell_id`; cohort intervals if enabled."""
        records = self._require_cell_fits()
        total_mass = self._total_treated_period_mass(records)
        effects = pd.DataFrame.from_records(
            [
                {
                    "cell_id": record.cell_id,
                    "adoption_ds": record.adoption_ds,
                    "post_end_ds": record.post_end_ds,
                    "n_treated": len(record.treated_units),
                    "n_donors": len(record.donor_units),
                    "n_pre": record.n_pre_periods,
                    "n_post": record.n_post_periods,
                    "treated_period_mass": record.treated_period_mass,
                    "weight": record.treated_period_mass / total_mass,
                    "att": record.att,
                    "counterfactual_mean": record.counterfactual_mean,
                }
                for record in records
            ]
        ).set_index("cell_id")
        if not self.cohort_inference:
            return effects
        inference = pd.DataFrame.from_dict(
            self._cohort_inference_results,
            orient="index",
        ).reindex(index=effects.index, columns=_COHORT_INFERENCE_COLUMNS)
        inference.index.name = "cell_id"
        for column, fill in (
            ("inference_method", ""),
            ("inference_status", "inference_unavailable"),
            ("inference_reason", "missing_cohort_inference_result"),
        ):
            values = inference[column]
            if pd.api.types.is_float_dtype(values):
                values = values.astype(object)
            inference[column] = values.fillna(fill)
        return effects.join(inference)

    @property
    def cell_diagnostics(self) -> pd.DataFrame:
        """Per-cell pre-period RMSPE, penalties and effective donors by `cell_id`;
        effective donors is NaN for a cell base that records no donor weights."""
        return pd.DataFrame.from_records(
            [
                {
                    "cell_id": record.cell_id,
                    "pre_rmspe": record.pre_rmspe,
                    "unit_regularization_parameter": record.unit_regularization_parameter,
                    "gsdid_regularization_parameter": record.gsdid_regularization_parameter,
                    "effective_donors": _effective_donors(
                        record.child.main_results[KEY_UNIT_WEIGHTS]
                    ),
                }
                for record in self._require_cell_fits()
            ]
        ).set_index("cell_id")

    @property
    def cell_weights(self) -> pd.DataFrame:
        """Every cell's unit and time weights: `cell_id`, `axis`, `key`, `weight`;
        intercepts in outcome units."""
        rows: list[dict[str, Any]] = []
        for record in self._require_cell_fits():
            scale = record.child._outcome_scale()
            for axis, weights in (
                ("unit", record.child.main_results[KEY_UNIT_WEIGHTS]),
                ("time", record.child.main_results[KEY_TIME_WEIGHTS]),
            ):
                rows.extend(
                    {
                        "cell_id": record.cell_id,
                        "axis": axis,
                        "key": key,
                        "weight": float(value) * (scale if key == INTERCEPT else 1.0),
                    }
                    for key, value in weights.items()
                )
        return pd.DataFrame.from_records(rows)

    @property
    def event_study(self) -> pd.DataFrame:
        """Support-aware pre-fit gaps and post-treatment event-time effects."""
        raw = self.residuals()
        raw["weighted_effect"] = raw["residual"] * raw["n_treated"]
        grouped = raw.groupby("event_time", as_index=False).agg(
            weighted_effect=("weighted_effect", "sum"),
            n_treated=("n_treated", "sum"),
            n_cells=("cell_id", "nunique"),
            period=("period", "first"),
        )
        grouped["effect"] = grouped["weighted_effect"] / grouped["n_treated"]
        return grouped.drop(columns="weighted_effect")

    def predict(self) -> pd.DataFrame:
        """Returns observed and counterfactual outcomes by cell and date.

        Returns:
            Long frame with `cell_id`, the date column, `observed` and
            `predicted`.
        """
        rows: list[pd.DataFrame] = []
        for record in self._require_cell_fits():
            observed = record.child.main_results[KEY_OBSERVED].iloc[:, 0]
            predicted = record.child.main_results[KEY_PREDICTED].iloc[:, 0]
            rows.append(
                pd.DataFrame(
                    {
                        "cell_id": record.cell_id,
                        self.date_var: observed.index,
                        "observed": observed.to_numpy(),
                        "predicted": predicted.to_numpy(),
                    }
                )
            )
        return pd.concat(rows, ignore_index=True)

    def residuals(self) -> pd.DataFrame:
        """Returns observed-minus-counterfactual gaps by cell and date.

        Negative event times are in-sample pre-fit gaps, not causal lead
        estimates. Non-negative event times are post-treatment effects under
        the fitted cell weights. Event time uses the original panel date axis,
        preserving gaps from excluded observations.

        Returns:
            Long frame with `cell_id`, the date column, `adoption_ds`,
            `event_time`, `period` ("pre_fit" or "post_treatment"),
            `observed`, `predicted`, `residual` and `n_treated`.
        """
        rows: list[pd.DataFrame] = []
        records = self._require_cell_fits()
        dates = cast(StaggeredStudyConfig, self.study)._unique_dates
        for record in records:
            observed = record.child.main_results[KEY_OBSERVED].iloc[:, 0]
            predicted = record.child.main_results[KEY_PREDICTED].iloc[:, 0]
            event_time = dates.get_indexer(observed.index) - int(
                (dates < record.adoption_ds).sum()
            )
            rows.append(
                pd.DataFrame(
                    {
                        "cell_id": record.cell_id,
                        self.date_var: observed.index,
                        "adoption_ds": record.adoption_ds,
                        "event_time": event_time,
                        "period": np.where(event_time < 0, "pre_fit", "post_treatment"),
                        "observed": observed.to_numpy(),
                        "predicted": predicted.to_numpy(),
                        "residual": (observed - predicted).to_numpy(),
                        "n_treated": len(record.treated_units),
                    }
                )
            )
        return pd.concat(rows, ignore_index=True)

    def plot(
        self,
        date_cadence: str = _PLOT_DEFAULT["date_cadence"],
        outcome_label: str | None = _PLOT_DEFAULT["outcome_label"],
        date_label: str | None = _PLOT_DEFAULT["date_label"],
        treatment_date_label: str | None = _PLOT_DEFAULT["treatment_date_label"],
        treated_label: str | None = _PLOT_DEFAULT["treated_label"],
        show_figures: bool = _PLOT_DEFAULT["show_figures"],
        save_figures: bool = _PLOT_DEFAULT["save_figures"],
        file_path: str | None = _PLOT_DEFAULT["file_path"],
        width: int = _PLOT_DEFAULT["width"],
        height: int = _PLOT_DEFAULT["height"],
        date_tick: str | None = _PLOT_DEFAULT["date_tick"],
        date_tickformat: str | None = _PLOT_DEFAULT["date_tickformat"],
        universal_font_size: int = _PLOT_DEFAULT["universal_font_size"],
        decimals: int = _PLOT_DEFAULT["decimals"],
        config: PlotConfig | None = None,
        *,
        show_event_study: bool = True,
        show_cell_paths: bool = True,
        max_cells: int = 6,
        cell_ids: Sequence[str] | None = None,
        event_time_label: str | None = None,
        style: PlotStyle = _PLOT_DEFAULT["style"],
        labels: Mapping[str, str] | None = _PLOT_DEFAULT["labels"],
    ) -> None:
        """Plots point-only event-time effects and bounded donor-cell paths.

        Negative event times are in-sample pre-fit gaps. The headline interval
        covers only the scalar aggregate ATT, not the dynamic path.

        Args:
            date_cadence: "Year", "Month", "Week" or "Day"; sets the default
                ticks of the cell paths. Defaults to "Day".
            outcome_label: Outcome label, shown as given; defaults to
                `outcome_var` with underscores as spaces, each word capitalized.
            date_label: Date axis label of the cell paths, shown as given;
                defaults to `date_var` the same way.
            treatment_date_label: Adoption marker label, shown as given; classic
                defaults to "Adoption", GeoLift draws none.
            treated_label: No effect: each cell path is labeled by its cohort
                and the event-study file name is fixed. Accepted with the other
                shared plot arguments.
            show_figures: Display the figures. Defaults to True.
            save_figures: Save the figures as PNG files. Defaults to False.
            file_path: Directory for saved figures; defaults to a dated
                `scm_output_` folder in the working directory.
            width: Figure width in pixels. Defaults to 1000.
            height: Figure height in pixels. Defaults to 600.
            date_tick: Plotly `dtick` of the cell-path date axes; None picks the
                spacing from the plotted dates.
            date_tickformat: strftime format of cell-path date ticks; None picks
                it from the plotted dates.
            universal_font_size: Font size of all text. Defaults to 13.
            decimals: Precision of plotted values. Defaults to 2, independent
                of the model's `decimals`.
            config: Shared plot arguments. An explicit argument wins over
                `config`, which wins over the default.
            show_event_study: Plot the effects by event time.
            show_cell_paths: Plot observed against synthetic outcomes per cell.
            max_cells: Most cell paths plotted, earliest adoption first, when
                `cell_ids` is None.
            cell_ids: Cells whose paths are plotted, overriding `max_cells`.
            event_time_label: Event-time axis label, shown as given; defaults to
                "Time Relative to Treatment".
            style: "classic" (the default) or "geolift", the GeoLift look.
            labels: Wording overrides for this call, keyed like
                `utils.plot_text.LABELS`; unknown keys raise.

        Raises:
            ValueError: `max_cells` is below 1, `cell_ids` names an unknown
                cell, or `style` is unknown.
        """
        if max_cells < 1:
            raise ValueError("`max_cells` must be positive.")
        records = list(self._require_cell_fits())
        adoption_counts = pd.Series(
            [record.adoption_ds for record in records]
        ).value_counts()
        by_id = {record.cell_id: record for record in records}
        if cell_ids is not None:
            unknown = sorted(set(cell_ids) - set(by_id))
            if unknown:
                raise ValueError(f"Unknown `cell_ids`: {unknown}.")
            records = [by_id[cell_id] for cell_id in cell_ids]
        records.sort(key=lambda record: (record.adoption_ds, record.cell_id))
        if cell_ids is None and len(records) > max_cells:
            warnings.warn(
                f"Plotting the first {max_cells} of {len(records)} donor cells; "
                "pass `cell_ids` or increase `max_cells` to change the selection.",
                SCMToolsWarning,
                stacklevel=2,
            )
            records = records[:max_cells]

        pc = resolve_plot_config(
            config,
            date_cadence=date_cadence,
            outcome_label=outcome_label,
            date_label=date_label,
            treatment_date_label=treatment_date_label,
            treated_label=treated_label,
            show_figures=show_figures,
            save_figures=save_figures,
            file_path=file_path,
            width=width,
            height=height,
            date_tick=date_tick,
            date_tickformat=date_tickformat,
            universal_font_size=universal_font_size,
            decimals=decimals,
            style=style,
            labels=labels,
        )
        plots = plot_module(pc["style"])
        p = self._resolve_plot_args(
            date_cadence=pc["date_cadence"],
            outcome_label=pc["outcome_label"],
            date_label=pc["date_label"],
            treatment_date_label=pc["treatment_date_label"],
            treated_label=pc["treated_label"],
            date_tick=pc["date_tick"],
            date_tickformat=pc["date_tickformat"],
            labels=pc["labels"],
        )
        w = plot_text.words(p["labels"])
        outcome = p["outcome_label"]
        name = self._estimator_label
        # The classic style marks adoption with a label; GeoLift draws one only
        # when the caller passed it.
        adoption = p["treatment_date_label"]
        if adoption is None and pc["style"] == "classic":
            adoption = w["adoption"]

        if show_event_study:
            effects = self.event_study.rename(
                columns={
                    "event_time": COL_RELATIVE_DATE,
                    "effect": COL_POINT_EST,
                    "n_treated": COL_NOBS,
                }
            )
            effects[COL_LOWER] = np.nan
            effects[COL_UPPER] = np.nan
            if effects.empty:
                warnings.warn(
                    "No event-time effects are available to plot.",
                    SCMToolsWarning,
                    stacklevel=2,
                )
            else:
                _, detail = plot_text.split_method(p["method"])
                plots.plot_event_study_results(
                    effects=effects,
                    treatment_ds=0,
                    method=p["method"],
                    confidence_level=None,
                    outcome_label=outcome,
                    date_label=(
                        w["time_relative"]
                        if event_time_label is None
                        else event_time_label
                    ),
                    date_var=COL_RELATIVE_DATE,
                    treatment_date_label=adoption,
                    show_figure=pc["show_figures"],
                    save_figure=pc["save_figures"],
                    file_path=pc["file_path"],
                    width=pc["width"],
                    height=pc["height"],
                    date_tick=None,
                    tickformat=None,
                    universal_font_size=pc["universal_font_size"],
                    decimals=pc["decimals"],
                    title=plot_text.head("", name, w["effects_since_adoption"]),
                    # Negative event times are in-sample fit gaps, not effects.
                    subtitle=plot_text.join(
                        detail, w["negative_times"], w["point_estimates_only"]
                    ),
                    file_name="staggered_event_study.png",
                    labels=p["labels"],
                )

        if show_cell_paths:
            for record in records:
                duplicate_date = adoption_counts.loc[record.adoption_ds] > 1
                day = f"{record.adoption_ds:%Y-%m-%d}"
                cell = record.cell_id if duplicate_date else ""
                # The saved name predates the plot wording; keep it stable.
                stem = f"{day}_cell_{cell}" if cell else f"{day}_adoption_cohort"
                treated_count = len(record.treated_units)
                unit = w["treated_unit" if treated_count == 1 else "treated_units"]
                plots.plot_observed_v_counterfactual(
                    observed=record.child.main_results[KEY_OBSERVED],
                    predicted_counterfactual=record.child.main_results[KEY_PREDICTED],
                    treatment_ds=record.adoption_ds,
                    date_cadence=pc["date_cadence"],
                    method=name,
                    outcome_label=outcome,
                    date_label=p["date_label"],
                    treatment_date_label=adoption,
                    treated_label=" ".join(filter(None, (day, w["cohort"], cell))),
                    show_figure=pc["show_figures"],
                    save_figure=pc["save_figures"],
                    file_path=pc["file_path"],
                    width=pc["width"],
                    height=pc["height"],
                    date_tick=p["date_tick"],
                    tickformat=p["date_tickformat"],
                    universal_font_size=pc["universal_font_size"],
                    decimals=pc["decimals"],
                    show_pointwise_effects=False,
                    title=plot_text.join(
                        plot_text.head(
                            "", name, f"{w['observed']} {w['vs']} {w['counterfactual']}"
                        ),
                        day,
                        cell,
                    ),
                    subtitle=plot_text.join(
                        f"{treated_count:,} {unit}",
                        f"{w['dotted_line']}: {w['adoption']}",
                    ),
                    labels=p["labels"],
                    file_name=f"{stem}__{today()}.png".lower(),
                )

    def collate_results(
        self,
        treated_label: str | None = None,
    ) -> pd.DataFrame:
        """Returns the aggregate results as one wide DataFrame.

        Main effects with the headline CI, `[Backdating] ` columns when
        backdating ran, and leading treated and donor counts.

        Args:
            treated_label: Value of a leading treated-units column; omitted
                when None.

        Returns:
            One row per effect (average and relative).
        """
        return self._collate_results_from_spec(treated_label)


@_boundary
class StaggeredGSDIDModel(StaggeredSDIDModel):
    """Experimental staggered GSDID with independent GSDIDModel cell estimators.

    Not validated for production inference. As an experimental name it is
    outside the package deprecation policy and can change or be removed in any
    release.

    Takes the `StaggeredSDIDModel` arguments; `**cell_kwargs` go to each
    `GSDIDModel`.
    """

    _estimator_label: ClassVar[str] = "Staggered GSDID"
    _cell_model_class: ClassVar[type[SDIDModel]] = GSDIDModel


__all__ = ["CellFitRecord", "StaggeredGSDIDModel", "StaggeredSDIDModel"]
