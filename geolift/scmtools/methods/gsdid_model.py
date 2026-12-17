# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Generalized SDiD as a base effect minus a correction."""

from contextlib import contextmanager
from copy import deepcopy
from dataclasses import dataclass
from typing import Any, Callable, ClassVar, Generator, Literal, Self, Sequence

import numpy as np
import pandas as pd

from ..configs import _MODEL_DEFAULT, ModelConfig
from ..exceptions import _boundary, NumericalError
from ..inference.config import Bootstrap, InferenceSpec, Placebo
from ..utils.constants import (
    AVERAGE_EFFECT,
    CITails,
    INTERCEPT,
    KEY_ESTIMATED_EFFECTS,
    KEY_OBSERVED,
    KEY_PREDICTED,
    KEY_TIME_REG_PARAM,
    KEY_TIME_WEIGHTS,
    KEY_UNIT_WEIGHTS,
    NORM_MEAN,
    NORM_STD,
    RELATIVE_EFFECT,
    TREATED_COL,
    validate_bool,
)
from ..utils.main import vprint
from ..utils.sc_objectives import compute_treatment_effects, reverse_normalization
from ..utils.stats import relative_effect_denom
from ._base_prediction import _BasePredictionMixin
from ._gsdid_correction import _learner_weights, _ridge_correction
from ._model_base import own_model
from ._sdid_estimation import _get_sdid_regularization_parameter
from .asc_model import ASCModel
from .base import SCMBase, SCMToolsModel
from .sdid_model import SDIDModel

_KEY_BASE_PREDICTED = "base_predicted"
_KEY_PRE_GAP = "pre_gap"
_KEY_BASE_EFFECT = "base_effect"


def _default_asc_factory() -> ASCModel:
    return own_model(
        ASCModel,
        inference=[],
        do_placebo_analysis=False,
        do_backdating=False,
        verbose=False,
        n_jobs=1,
    )


@dataclass(frozen=True)
class _Correction:
    value: float
    by_period: np.ndarray
    pre_gap: float
    ridge_lambda: float | None = None
    delta_norm: float | None = None


def _pre_gap(results: dict[str, Any], treatment_ds: pd.Timestamp) -> float:
    observed = results[KEY_OBSERVED]
    dates = observed.index[observed.index < treatment_ds]
    weights = results[KEY_TIME_WEIGHTS].drop(INTERCEPT).reindex(dates)
    total = float(weights.sum())
    if (
        not np.isfinite(weights.to_numpy()).all()
        or not np.isfinite(total)
        or abs(total) < 1e-12
    ):
        raise NumericalError(
            "GSDIDModel requires finite time weights with nonzero total weight."
        )
    weights = weights / total
    results[KEY_TIME_WEIGHTS].loc[dates] = weights.to_numpy()
    gap = (observed - results[KEY_PREDICTED]).loc[dates, TREATED_COL]
    return float(weights.to_numpy() @ gap.to_numpy())


@_boundary
class GSDIDModel(_BasePredictionMixin, SDIDModel):
    """A base treatment effect with a DiD or ridge-augmentation correction.

    By default, ridge augmentation corrects native SDID with fitted time
    weights. Inference and backdating use native SDID's policies.

    ``correction="did"`` subtracts the time-weighted pre-treatment gap from
    the base's post-treatment gap. Its default base is ASC.
    ``correction="augmentation"`` uses a ridge model of donor time-differenced
    outcomes to correct the base's pre-treatment imbalance. Its default base
    is native SDID. Custom bases also receive a pre-gap calibration.

    Both modes report ``base_effect_ - correction_`` and add
    ``correction_by_period_`` to the base prediction path. In DiD mode, this
    path correction is the same pre-treatment gap in every period. Ridge
    augmentation uses the donor time-differenced prediction path.

    A custom child's study contains mean treated outcomes and covariates;
    the outer study preserves unit identities and bootstrap multiplicities.
    Child factories should disable inference and diagnostics. Augmentation
    requires normalized donor weights and a prediction equal to their donor
    path plus a constant intercept.

    Args:
        correction: ``"augmentation"`` (default) or ``"did"``.
        base_factory: Construct a fresh ``SCMBase`` with ``fit(study=...)``.
            None selects the mode's default base described above.
        ridge_alpha: Pin the ridge penalty; None selects it by donor-LOO CV.
            It applies only to augmentation.
        n_lambda, lambda_min_ratio, min_1se: Ridge grid size; the grid's
            smallest penalty, `lambda_max * lambda_min_ratio ** ((n_lambda - 1) /
            n_lambda)`; and whether to select within one SE of the minimum.
        warm_start_inference: Reuse main-fit child tuning parameters. None
            selects the mode's policy: True for DiD, False for
            augmentation. Bootstrap with ``freeze_regularization=False``
            retunes custom children. Native SDID uses its bootstrap policy.
        use_time_weights: Fit donor-only SDID time weights when True. False
            uses uniform pre-period weights; defaults to True in both modes.
        cv_for_regularization: Tune the native SDID base's unit penalty.
            Custom bases configure their regularization through the factory.
        Other arguments: Shared fitting and inference controls of ``SDIDModel``.

    Attributes:
        base_effect_: The base effect before this class's correction.
        correction_: Total scalar subtracted from that base effect.
        correction_by_period_: Total path added to the base prediction.
        selected_alpha_, delta_norm_: Ridge diagnostics; None in DiD mode.

    Generic-base inference remains experimental. Calibration does not establish
    predictive fit or interval coverage.

    Examples:
        >>> import pandas as pd
        >>> from geolift.scmtools import GSDIDModel, StudyConfig
        >>> from geolift.scmtools.datasets import load_abadie_et_al_2010
        >>> panel = load_abadie_et_al_2010()
        >>> panel["year"] = pd.to_datetime(panel["year"], format="%Y")
        >>> panel["treated"] = panel["california"].astype(int)
        >>> study = StudyConfig(
        ...     panel=panel,
        ...     outcome_var="cigsale",
        ...     unit_id_var="statename",
        ...     date_var="year",
        ...     treatment_var="treated",
        ...     treatment_ds="1989-01-01",
        ... )
        >>> model = GSDIDModel(do_backdating=False, inference=[], verbose=False)
        >>> round(model.fit(study=study).result().att, 1)
        -16.5
    """

    _estimator_label: ClassVar[str] = "GSDID"

    def __init__(
        self,
        *,
        correction: Literal["augmentation", "did"] = "augmentation",
        base_factory: Callable[[], SCMBase] | None = None,
        ridge_alpha: float | None = None,
        n_lambda: int = 20,
        lambda_min_ratio: float = 1e-8,
        min_1se: bool = True,
        print_weights: bool = True,
        do_backdating: bool = _MODEL_DEFAULT["do_backdating"],
        backdating_test_split: float = _MODEL_DEFAULT["backdating_test_split"],
        do_placebo_analysis: bool | None = None,
        placebo_iterations: int = 100,
        confidence_level: float = _MODEL_DEFAULT["confidence_level"],
        ci_tails: CITails = _MODEL_DEFAULT["ci_tails"],
        decimals: int = _MODEL_DEFAULT["decimals"],
        optimization_library: str = "cvxpy",
        scipy_solver: str = "SLSQP",
        cv_for_regularization: bool = True,
        verbose: bool = _MODEL_DEFAULT["verbose"],
        inference: Sequence[InferenceSpec] | None = None,
        config: ModelConfig | None = None,
        fast_resample: bool = True,
        use_time_weights: bool = True,
        warm_start_inference: bool | None = None,
        n_jobs: int | None = None,
    ) -> None:
        if correction not in ("augmentation", "did"):
            raise ValueError("correction must be 'augmentation' or 'did'.")
        if base_factory is not None and not callable(base_factory):
            raise TypeError(
                "base_factory must construct a fresh synthetic-control learner."
            )
        self.correction = correction
        self._base_factory = base_factory
        if correction == "did" and base_factory is None:
            self._base_factory = _default_asc_factory
        self.warm_start_inference = (
            correction == "did"
            if warm_start_inference is None
            else validate_bool("warm_start_inference", warm_start_inference)
        )
        self.jackknife_is_paper_default = self._base_factory is None
        self._user_ridge_alpha = ridge_alpha
        self._n_lambda = n_lambda
        self._lambda_min_ratio = lambda_min_ratio
        self._min_1se = validate_bool("min_1se", min_1se)
        self._reset_correction_state()
        super().__init__(
            print_weights=print_weights,
            do_backdating=do_backdating,
            backdating_test_split=backdating_test_split,
            do_placebo_analysis=do_placebo_analysis,
            placebo_iterations=placebo_iterations,
            confidence_level=confidence_level,
            ci_tails=ci_tails,
            decimals=decimals,
            optimization_library=optimization_library,
            scipy_solver=scipy_solver,
            cv_for_regularization=cv_for_regularization,
            verbose=verbose,
            inference=inference,
            config=config,
            fast_resample=fast_resample,
            use_time_weights=use_time_weights,
            n_jobs=n_jobs,
        )

    @property
    def base_prediction_(self) -> pd.DataFrame | None:
        """Base prediction path as a detached copy; None before fitting."""
        predicted = self.main_results.get(_KEY_BASE_PREDICTED)
        return None if predicted is None else predicted.copy()

    @property
    def pre_gap_(self) -> float | None:
        """Weighted pre-treatment gap added to the base prediction."""
        return self.main_results.get(_KEY_PRE_GAP)

    @property
    def base_effect_(self) -> float | None:
        return self.main_results.get(_KEY_BASE_EFFECT)

    def _reset_correction_state(self) -> None:
        self._ridge_lambda = self._user_ridge_alpha
        self.correction_: float | None = None
        self.correction_by_period_: np.ndarray | None = None
        self.selected_alpha_: float | None = None
        self.delta_norm_: float | None = None

    def warm_start_from(self, other: SCMToolsModel) -> Self:
        SCMToolsModel.warm_start_from(self, other)
        assert isinstance(other, GSDIDModel)
        if self.correction != other.correction or (self._base_factory is None) != (
            other._base_factory is None
        ):
            raise ValueError(
                "warm_start_from requires the same correction and base mode."
            )
        if self.correction == "augmentation" and other.selected_alpha_ is None:
            raise ValueError(
                "warm_start_from requires a resolved augmentation penalty."
            )
        if self._base_factory is None:
            SDIDModel.warm_start_from(self, other)
        else:
            if other._base_learner is None:
                raise ValueError("warm_start_from requires a fitted base learner.")
            self._warm_start_base_source = deepcopy(other._base_learner)
        if self.correction == "augmentation":
            self._user_ridge_alpha = other.selected_alpha_
            self._ridge_lambda = other.selected_alpha_
        return self

    def _fit_from_frames(
        self,
        df_treated: pd.DataFrame,
        df_donor: pd.DataFrame,
        outcome_var: str,
        covariates: list[str],
        date_var: str,
        unit_id_var: str,
        treatment_ds_var: str | None = None,
        treatment_ds: pd.Timestamp | None = None,
    ) -> Self:
        self._reset_correction_state()
        self._base_learner = None
        return super()._fit_from_frames(
            df_treated,
            df_donor,
            outcome_var,
            covariates,
            date_var,
            unit_id_var,
            treatment_ds_var=treatment_ds_var,
            treatment_ds=treatment_ds,
        )

    def _run_backdating(
        self,
        df_treated: pd.DataFrame,
        df_donor: pd.DataFrame,
        backdating_test_split: float = 0.3,
    ) -> dict[str, Any]:
        main_state = (
            self._ridge_lambda,
            self.correction_,
            self.correction_by_period_,
            self.selected_alpha_,
            self.delta_norm_,
        )
        main_learner = self._base_learner
        self._base_learner = None
        self._reset_correction_state()
        try:
            return super()._run_backdating(df_treated, df_donor, backdating_test_split)
        finally:
            self._base_learner = main_learner
            (
                self._ridge_lambda,
                self.correction_,
                self.correction_by_period_,
                self.selected_alpha_,
                self.delta_norm_,
            ) = main_state

    def default_inference_specs(
        self, n_treated: int, n_donors: int
    ) -> list[InferenceSpec]:
        if self._base_factory is None:
            return SDIDModel.default_inference_specs(self, n_treated, n_donors)
        return (
            [Placebo()]
            if n_treated == 1
            else [Bootstrap(freeze_regularization=self.warm_start_inference)]
        )

    def _emit_weight_summary(
        self, weights: pd.Series, weight_type: Literal["Donor", "Time"]
    ) -> None:
        if self.correction == "did" and weight_type == "Donor":
            vprint(
                "Donor weights are unavailable for the generic prediction path.",
                verbose=self.verbose,
            )
            return
        SDIDModel._emit_weight_summary(self, weights, weight_type)

    @contextmanager
    def _bootstrap_regularization(self, freeze: bool) -> Generator[None, None, None]:
        if self._base_factory is None:
            with super()._bootstrap_regularization(freeze):
                yield
            return
        prior = self.warm_start_inference
        self.warm_start_inference = freeze and prior
        try:
            yield
        finally:
            self.warm_start_inference = prior

    def _time_weight_results(
        self,
        wide: pd.DataFrame,
        pre: pd.DataFrame,
        donor_columns: list[str],
        treatment_ds: pd.Timestamp,
        print_weights: bool,
    ) -> dict[str, Any]:
        dates = wide.index[wide.index < treatment_ds]
        if not self.use_time_weights:
            return {
                KEY_TIME_WEIGHTS: pd.Series(
                    [0.0, *([1.0 / len(dates)] * len(dates))],
                    index=pd.Index([INTERCEPT, *dates]),
                )
            }
        penalty = _get_sdid_regularization_parameter(
            df_pre_period=pre.iloc[: len(dates)],
            donor_columns=donor_columns,
            n_treated_units=1e-12,
            t_treatment_periods=1e-12,
        )
        X = wide.loc[dates, donor_columns].T
        pre_mean = X.mean(axis=1)
        weights = self._build_weight_estimator(
            weight_type="Time", print_weights=print_weights
        ).fit(
            y=wide.loc[wide.index >= treatment_ds, donor_columns].T.mean(axis=1)
            - pre_mean,
            X=X.sub(pre_mean, axis=0),
            regularization_parameter=X.shape[0] * penalty**2,
        )
        return {KEY_TIME_WEIGHTS: weights, KEY_TIME_REG_PARAM: penalty}

    def _prediction_and_weights(
        self,
        raw: pd.DataFrame,
        raw_long: pd.DataFrame,
        pre: pd.DataFrame,
        treated_columns: list[str],
        donor_columns: list[str],
        treatment_ds: pd.Timestamp,
    ) -> tuple[pd.DataFrame, pd.Series]:
        if self.correction == "did":
            return self._base_prediction(
                raw_long,
                pre,
                treated_columns,
                donor_columns,
                treatment_ds,
                raw.index,
            ), pd.Series(dtype=float)
        learner, prediction = next(
            self._iter_base_predictions(
                raw_long,
                pre,
                treated_columns,
                donor_columns,
                treatment_ds,
                raw.index,
            )
        )
        weights = _learner_weights(learner, prediction, raw, donor_columns)
        return pd.DataFrame({TREATED_COL: prediction}), pd.Series(
            [0.0, *weights.to_numpy(dtype=float)],
            index=pd.Index([INTERCEPT, *donor_columns]),
        )

    def _generic_base_results(
        self,
        df_all_periods: pd.DataFrame,
        df_pre_period: pd.DataFrame,
        df_all_periods_long: pd.DataFrame,
        treated_columns: list[str],
        donor_columns: list[str],
        normalization_parameters: pd.Series,
        treatment_ds: pd.Timestamp,
        print_weights: bool,
    ) -> dict[str, Any]:
        raw = reverse_normalization(
            df_all_periods,
            normalization_parameters[NORM_MEAN],
            normalization_parameters[NORM_STD],
        )
        observed = pd.DataFrame({TREATED_COL: raw[treated_columns].mean(axis=1)})
        if not np.isfinite(raw[treated_columns].to_numpy()).all():
            raise NumericalError(
                "GSDIDModel observed outcomes contain a NaN or infinite value."
            )
        predicted, weights = self._prediction_and_weights(
            raw,
            df_all_periods_long,
            df_pre_period,
            treated_columns,
            donor_columns,
            treatment_ds,
        )
        return {
            **self._time_weight_results(
                df_all_periods,
                df_pre_period,
                donor_columns,
                treatment_ds,
                print_weights,
            ),
            KEY_OBSERVED: observed,
            KEY_PREDICTED: predicted,
            KEY_ESTIMATED_EFFECTS: compute_treatment_effects(
                observed, predicted, treatment_ds
            ),
            KEY_UNIT_WEIGHTS: weights,
        }

    def _correction_result(
        self,
        results: dict[str, Any],
        df_all_periods: pd.DataFrame,
        treated_columns: list[str],
        donor_columns: list[str],
        treatment_ds: pd.Timestamp,
        normalization_parameters: pd.Series,
    ) -> _Correction:
        gap = 0.0 if self._base_factory is None else _pre_gap(results, treatment_ds)
        if self.correction == "did":
            return _Correction(gap, np.full(len(df_all_periods), gap), gap)
        ridge = _ridge_correction(
            df_all_periods=df_all_periods,
            treated_columns=treated_columns,
            donor_columns=donor_columns,
            treatment_ds=treatment_ds,
            normalization_parameters=normalization_parameters,
            unit_weights=results[KEY_UNIT_WEIGHTS],
            time_weights=results[KEY_TIME_WEIGHTS],
            ridge_lambda=self._ridge_lambda,
            n_lambda=self._n_lambda,
            lambda_min_ratio=self._lambda_min_ratio,
            min_1se=self._min_1se,
        )
        return _Correction(
            gap + ridge.c,
            gap + ridge.by_period,
            gap,
            ridge.ridge_lambda,
            ridge.delta_norm,
        )

    def _apply_correction(
        self,
        results: dict[str, Any],
        correction: _Correction,
        treatment_ds: pd.Timestamp,
    ) -> dict[str, Any]:
        base = results[KEY_PREDICTED]
        predicted = base.copy()
        predicted[TREATED_COL] = (
            base[TREATED_COL].to_numpy(dtype=float) + correction.by_period
        )
        if not np.isfinite(predicted.to_numpy()).all() or not np.isfinite(
            correction.value
        ):
            raise NumericalError(
                "GSDIDModel correction produced a nonfinite prediction or effect."
            )
        effects = results[KEY_ESTIMATED_EFFECTS].copy()
        base_effect = float(effects.loc[AVERAGE_EFFECT, TREATED_COL])
        effect = base_effect - correction.value
        effects.loc[AVERAGE_EFFECT, TREATED_COL] = effect
        if RELATIVE_EFFECT in effects.index:
            observed = results[KEY_OBSERVED]
            observed_post = float(
                observed.loc[observed.index >= treatment_ds, TREATED_COL].mean()
            )
            effects.loc[RELATIVE_EFFECT, TREATED_COL] = effect / float(
                relative_effect_denom(observed_post - effect)
            )
        results.update(
            {
                KEY_PREDICTED: predicted,
                KEY_ESTIMATED_EFFECTS: effects,
                _KEY_BASE_PREDICTED: base,
                _KEY_BASE_EFFECT: base_effect,
                _KEY_PRE_GAP: correction.pre_gap,
            }
        )
        if self.correction_ is None:
            self.correction_ = correction.value
            self.correction_by_period_ = correction.by_period
            self.selected_alpha_ = correction.ridge_lambda
            self.delta_norm_ = correction.delta_norm
            self._ridge_lambda = correction.ridge_lambda
        return results

    def _runSDID(
        self,
        df_all_periods: pd.DataFrame,
        df_pre_period: pd.DataFrame,
        df_all_periods_long: pd.DataFrame,
        treated_columns: list[str],
        donor_columns: list[str],
        normalization_parameters: pd.Series,
        treatment_ds: pd.Timestamp,
        unit_weights: pd.Series | None = None,
        time_weights: pd.Series | None = None,
        unit_regularization_parameter: float | None = None,
        print_weights: bool = False,
        verbose: bool = True,
    ) -> dict[str, Any]:
        if (
            not (df_all_periods.index < treatment_ds).any()
            or not (df_all_periods.index >= treatment_ds).any()
        ):
            raise ValueError(
                "GSDIDModel requires pre- and post-treatment outcome dates."
            )
        if self._base_factory is None:
            results = SDIDModel._runSDID(
                self,
                df_all_periods,
                df_pre_period,
                df_all_periods_long,
                treated_columns,
                donor_columns,
                normalization_parameters,
                treatment_ds,
                unit_weights=unit_weights,
                time_weights=time_weights,
                unit_regularization_parameter=unit_regularization_parameter,
                print_weights=print_weights,
                verbose=verbose,
            )
            if unit_weights is not None:
                results[KEY_UNIT_WEIGHTS] = unit_weights
            if time_weights is not None:
                results[KEY_TIME_WEIGHTS] = time_weights
        else:
            if (
                unit_weights is not None
                or time_weights is not None
                or unit_regularization_parameter is not None
            ):
                raise ValueError(
                    "Custom-base refits cannot use frozen SDID weights or penalties."
                )
            results = self._generic_base_results(
                df_all_periods,
                df_pre_period,
                df_all_periods_long,
                treated_columns,
                donor_columns,
                normalization_parameters,
                treatment_ds,
                print_weights,
            )
        correction = self._correction_result(
            results,
            df_all_periods,
            treated_columns,
            donor_columns,
            treatment_ds,
            normalization_parameters,
        )
        return self._apply_correction(results, correction, treatment_ds)

    def _refit_with_jackknife_loo(self, unit_to_drop: str) -> dict[str, Any]:
        if self._base_factory is None:
            return SDIDModel._refit_with_jackknife_loo(self, unit_to_drop)
        return self._refit_block(
            treated_source_units=[
                unit for unit in self.treated_columns if unit != unit_to_drop
            ],
            donor_source_units=[
                unit for unit in self.donor_columns if unit != unit_to_drop
            ],
        )


__all__ = ["GSDIDModel"]
