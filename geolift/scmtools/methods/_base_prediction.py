# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Child prediction fitting, independent of residual calibration."""

from typing import Callable, cast, Iterator

import numpy as np
import pandas as pd

from ..configs import StudyConfig
from ..exceptions import NumericalError
from ..utils.constants import COL_TREATED, TREATED_COL
from .base import _StudyFitMixin, SCMBase


def _prediction_series(predicted: pd.DataFrame, dates: pd.Index) -> pd.Series:
    if not isinstance(predicted, pd.DataFrame) or predicted.shape[1] != 1:
        raise ValueError("The base prediction must be a one-column DataFrame.")
    if not isinstance(predicted.index, pd.DatetimeIndex):
        raise ValueError("The base prediction must have a DatetimeIndex.")
    if not predicted.index.is_unique:
        raise ValueError("The base prediction must have unique dates.")
    if not dates.isin(predicted.index).all():
        raise ValueError("The base prediction must cover every pre/post outcome date.")
    values = predicted.iloc[:, 0].reindex(dates).astype(float)
    if not np.isfinite(values.to_numpy()).all():
        raise NumericalError("The base prediction contains a NaN or infinite value.")
    return values


class _BasePredictionMixin(SCMBase):
    """Fit one fresh base learner on the mean treated outcome and covariates.

    Aggregation applies only to the child study. Children supply predictions only,
    so their inference and diagnostics should be disabled by the factory.
    """

    _base_factory: Callable[[], SCMBase] | None
    _base_learner: SCMBase | None = None
    _warm_start_base_source: SCMBase | None = None
    warm_start_inference: bool = False

    def _base_study(
        self,
        raw_long: pd.DataFrame,
        pre: pd.DataFrame,
        treated_columns: list[str],
        donor_columns: list[str],
        treatment_ds: pd.Timestamp,
        dates: pd.Index,
    ) -> StudyConfig:
        units = [*treated_columns, *donor_columns]
        child = raw_long.loc[raw_long[self.unit_id_var].isin(units)].copy()
        child[COL_TREATED] = child[self.unit_id_var].isin(treated_columns).astype(int)
        pre_dates = dates[dates < treatment_ds]
        for i, covariate in enumerate(self.covariates):
            # Covariates live in scaled pre-frame blocks, not the long frame,
            # each divided by its own power-of-ten factor.
            covariate_wide = (
                pre.iloc[(i + 1) * len(pre_dates) : (i + 2) * len(pre_dates)]
                .loc[:, units]
                .mul(self._scale_factors[covariate])
            )
            covariate_wide.index = pre_dates
            covariate_long = (
                covariate_wide.rename_axis(self.date_var)
                .reset_index()
                .melt(
                    id_vars=self.date_var,
                    var_name=self.unit_id_var,
                    value_name=covariate,
                )
            )
            child = child.merge(
                covariate_long,
                on=[self.date_var, self.unit_id_var],
                how="left",
                validate="one_to_one",
            )
            child.loc[child[self.date_var] >= treatment_ds, covariate] = 0.0
        post_treated = (child[COL_TREATED] == 1) & (
            child[self.date_var] >= treatment_ds
        )
        # Base fitting must not consume the treated post-treatment block.
        child.loc[post_treated, [self.outcome_var, *self.covariates]] = 0.0
        return StudyConfig(
            panel=child,
            outcome_var=self.outcome_var,
            unit_id_var=self.unit_id_var,
            date_var=self.date_var,
            treatment_var=COL_TREATED,
            treatment_ds=treatment_ds,
            covariates=self.covariates,
            aggregation_method="mean",
        )

    def _iter_base_predictions(
        self,
        raw_long: pd.DataFrame,
        pre: pd.DataFrame,
        treated_columns: list[str],
        donor_columns: list[str],
        treatment_ds: pd.Timestamp,
        dates: pd.Index,
    ) -> Iterator[tuple[SCMBase, pd.Series]]:
        factory = self._base_factory
        assert factory is not None
        learner = factory()
        if not isinstance(learner, SCMBase) or not isinstance(learner, _StudyFitMixin):
            raise TypeError(
                "base_factory must return a SCMBase estimator with fit(study=...) support."
            )
        source = self._warm_start_base_source
        if source is None and self.warm_start_inference:
            source = self._base_learner
        if learner is self._base_learner or learner is source:
            raise ValueError("base_factory must return a fresh learner for each fit.")
        if source is not None:
            learner.warm_start_from(source)
        cast(_StudyFitMixin, learner).fit(
            study=self._base_study(
                raw_long,
                pre,
                treated_columns,
                donor_columns,
                treatment_ds,
                dates,
            )
        )
        prediction = _prediction_series(learner.predict(), dates)
        if self._base_learner is None:
            self._base_learner = learner
        yield learner, prediction

    def _base_prediction(
        self,
        raw_long: pd.DataFrame,
        pre: pd.DataFrame,
        treated_columns: list[str],
        donor_columns: list[str],
        treatment_ds: pd.Timestamp,
        dates: pd.Index,
    ) -> pd.DataFrame:
        _, prediction = next(
            self._iter_base_predictions(
                raw_long,
                pre,
                treated_columns,
                donor_columns,
                treatment_ds,
                dates,
            )
        )
        return pd.DataFrame({TREATED_COL: prediction})
