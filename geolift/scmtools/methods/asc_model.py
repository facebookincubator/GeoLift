# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Augmented synthetic control (`ASCModel`).

Implements the ridge-augmented SC of Ben-Michael, Feller & Rothstein (2021):
classic simplex SC weights `W_sc` plus a closed-form ridge correction
`W_ridge = (X̃1 - X̃0·W_sc)ᵀ (X̃0 X̃0ᵀ + λ I)⁻¹ X̃0`, summed, where `X̃0` and `X̃1` are
the donor matrix and treated vector with each pre-period's donor mean subtracted
(the ridge outcome model's unpenalized intercept). `λ` is chosen by
leave-one-period-out cross-validation unless supplied.

`ASCModel` reuses `SCModel`'s single-treated pipeline and replaces only the weight
estimator. At the same SC weights and penalty its ridge step equals the final
step of R `augsynth`; a pinned `lambda_` is in units of SCMTools' scaled
outcomes. The augmented weights drop the non-negativity constraint (the intended
extrapolation beyond the convex hull) but keep the anchor's sum to one,
because the centered ridge correction sums to zero, so adding a constant to every
outcome leaves the effect unchanged. By default, like `SCModel`, it fits a unit
intercept (R augsynth's `fixedeff=TRUE`): each unit's pre-period outcome mean is
removed from its outcome rows before the anchor and the ridge step, so a level gap
between the treated unit and its donors is absorbed, while stacked covariate rows
keep their levels; the penalty CV removes each fold's training-period means
instead. `fit_intercept=False` is augsynth's default `fixedeff=FALSE`."""

from typing import ClassVar, Self, Sequence

import pandas as pd

from ..components import AugSCWeightEstimator, BaseWeightsEstimator
from ..components._solvers import (
    _cross_validate_aug_lambda,
    _demean_outcome_rows,
    _generate_aug_lambdas,
    start_weight_record,
)
from ..configs import _MODEL_DEFAULT, ModelConfig
from ..exceptions import _boundary
from ..inference.config import InferenceSpec
from ..utils.constants import CITails, validate_bool
from ._model_base import SCMToolsModel
from .sc_model import SCModel


@_boundary
class ASCModel(SCModel):
    """Augmented (ridge-debiased) synthetic control for a single treated unit.

    See the module docstring for the method. Capability flags are inherited
    from `SCModel`, since only the weight estimator differs.

    Args:
        lambda_: Ridge augmentation penalty. None selects it by
            leave-one-period-out CV on the main fit and reuses it for every
            later refit.
        non_negative_weights: Constrain the classic SC anchor weights to be
            non-negative; they always sum to one, and the ridge correction is
            unconstrained.
        fit_intercept: Add unit fixed effects (R augsynth's `fixedeff=TRUE`):
            each unit's pre-period mean is removed before fitting and the
            treated unit's is added back, absorbing a level gap between the
            treated unit and its donors. The effect can be unstable when
            cross-validation selects a very small penalty, so check the fitted
            `lambda_` and the pre-period fit. It applies to the outcome rows
            only, so covariates are matched in levels. Defaults to True.
        min_1se: Select the largest lambda within one SE of the minimum CV
            error; False takes the minimum.
        holdout_len: Periods in each CV holdout block.
        n_lambda: Number of lambdas in the CV grid.
        lambda_min_ratio: Sets the grid's lower end relative to its largest
            value, the top eigenvalue of the donor-centered Gram matrix.
        normalize_data: Z-score each series on its pre-period mean and SD. When
            False, the outcome and each covariate are instead divided by their
            own power of ten, which puts their pre-period level in [10, 100),
            and the fit runs `check_donor_quality`, which warns about donors
            far from the treated level.
        print_weights: With `verbose`, print the full weight table (True) or a
            one-line count (False).
        do_backdating: Refit at a pseudo treatment date inside the pre-period
            as a falsification check. Defaults to True.
        backdating_test_split: Final fraction of pre-period dates used as the
            backdating post-period. Defaults to 0.3.
        do_placebo_analysis: Run the donor placebo sweep for the sensitivity
            summary in `placebo_results`; it does not choose the headline CI.
        remove_outliers: Before the main fit, drop donors whose placebo fits
            their own pre-period unusually poorly: the donor's pre-period
            RMSPE over the mean absolute value of its pre-period outcome is
            above the donors' mean plus two SDs. Post-period outcomes are not
            read. Inference treats the pruned donor pool as fixed, so the
            interval does not reflect this selection. Dropped donors are in
            `result().provenance["dropped_donors"]`. Off by default, as the
            augmented SC method has no outlier step.
        confidence_level: Level of every interval and test. Defaults to 0.95.
        ci_tails: "two", or the finite bound of a one-sided interval ("lower"
            tests a positive effect). Defaults to "two".
        decimals: Rounding of printed tables. Defaults to 4.
        verbose: Print progress and results; correctness notices print
            regardless. Defaults to True.
        inference: Inference specs, all reported in `inference_comparison`.
            The headline CI comes from the first that succeeds, after the
            default engine, if listed, moves to the front. None uses
            `default_inference_specs`; `[]` runs no inference.
        config: Shared base arguments. An explicit argument wins over `config`,
            which wins over the default.
        n_jobs: Most inference worker processes; None sizes the pool
            automatically and 1 runs inference in this process. See `SCMBase`.

    References:
        Ben-Michael, E., Feller, A. and Rothstein, J. (2021). The Augmented
        Synthetic Control Method. Journal of the American Statistical
        Association, 116(536), 1789-1803.

    Examples:
        >>> import pandas as pd
        >>> from geolift.scmtools import ASCModel, StudyConfig
        >>> from geolift.scmtools.datasets import load_abadie_et_al_2010
        >>> df = load_abadie_et_al_2010()
        >>> df["year"] = pd.to_datetime(df["year"].astype(str), format="%Y")
        >>> df["treated"] = df["california"].astype(int)
        >>> study = StudyConfig(
        ...     panel=df,
        ...     outcome_var="cigsale",
        ...     unit_id_var="statename",
        ...     date_var="year",
        ...     treatment_var="treated",
        ...     treatment_ds="1989-01-01",
        ... )
        >>> model = ASCModel(do_backdating=False, inference=[], verbose=False)
        >>> round(model.fit(study=study).result().att, 1)
        -11.0
        >>> model.lambda_ is not None
        True
    """

    _estimator_label: ClassVar[str] = "ASC"

    def __init__(
        self,
        *,
        lambda_: float | None = None,
        non_negative_weights: bool = True,
        fit_intercept: bool = True,
        min_1se: bool = True,
        holdout_len: int = 1,
        n_lambda: int = 20,
        lambda_min_ratio: float = 1e-8,
        normalize_data: bool = False,
        print_weights: bool = True,
        do_backdating: bool = _MODEL_DEFAULT["do_backdating"],
        backdating_test_split: float = _MODEL_DEFAULT["backdating_test_split"],
        do_placebo_analysis: bool = True,
        remove_outliers: bool = False,
        confidence_level: float = _MODEL_DEFAULT["confidence_level"],
        ci_tails: CITails = _MODEL_DEFAULT["ci_tails"],
        decimals: int = _MODEL_DEFAULT["decimals"],
        verbose: bool = _MODEL_DEFAULT["verbose"],
        inference: Sequence[InferenceSpec] | None = None,
        config: ModelConfig | None = None,
        n_jobs: int | None = None,
    ) -> None:
        super().__init__(
            # `method` is meaningless here; pass a valid placeholder so
            # `SCModel.__init__` succeeds. `_build_weight_estimator` ignores it.
            method="mspe",
            normalize_data=normalize_data,
            fit_intercept=fit_intercept,
            print_weights=print_weights,
            do_backdating=do_backdating,
            backdating_test_split=backdating_test_split,
            do_placebo_analysis=do_placebo_analysis,
            remove_outliers=remove_outliers,
            confidence_level=confidence_level,
            ci_tails=ci_tails,
            decimals=decimals,
            verbose=verbose,
            inference=inference,
            config=config,
            n_jobs=n_jobs,
        )
        self.method = "asc"
        self.do_cv = False
        # `_user_lambda` is the caller's choice; `lambda_` is the working value
        # (resolved by CV on the main fit when the user left it None). `fit()`
        # resets `lambda_` to `_user_lambda` so each fit re-resolves.
        self._user_lambda = lambda_
        self.lambda_ = lambda_
        self.non_negative_weights = validate_bool(
            "non_negative_weights", non_negative_weights
        )
        self.min_1se = validate_bool("min_1se", min_1se)
        self.holdout_len = holdout_len
        self.n_lambda = n_lambda
        self.lambda_min_ratio = lambda_min_ratio

    def warm_start_from(self, other: SCMToolsModel) -> Self:
        """Pins the ridge penalty to a fitted model's `lambda_`, skipping CV.

        Useful for inference loops (e.g. conformal) that refit many times under
        one penalty.

        Args:
            other: A fitted `ASCModel` whose `lambda_` is copied.

        Returns:
            This model.
        """
        super().warm_start_from(other)
        assert isinstance(other, ASCModel)
        if other.lambda_ is None:
            raise ValueError("warm_start_from requires a resolved ASC ridge penalty.")
        self._user_lambda = other.lambda_
        self.lambda_ = other.lambda_
        return self

    def _build_weight_estimator(self, *, print_weights: bool) -> BaseWeightsEstimator:
        """Always return the augmented-SC estimator. The ridge penalty is
        `self.lambda_` (resolved once on the main fit by `_runSC` when the user
        left it None)."""
        return AugSCWeightEstimator(
            lambda_=self.lambda_,
            non_negative_weights=self.non_negative_weights,
            min_1se=self.min_1se,
            holdout_len=self.holdout_len,
            n_lambda=self.n_lambda,
            lambda_min_ratio=self.lambda_min_ratio,
            fit_intercept=self.fit_intercept,
            print_weights=print_weights,
            decimals=self.decimals,
        )

    def _validate_method(self) -> None:
        """No method to validate: ASC has no `method` flag (the penalty is
        `lambda_`)."""
        return None

    def _check_and_set_scipy_solver(self, df_pre_period: pd.DataFrame) -> None:
        """No-op: the classic SC anchor is solved via cvxpy, not the scipy
        MSPE solver, so there is no SLSQP / trust-constr warm-up to run."""
        return None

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
    ) -> "ASCModel":
        # Re-resolve lambda each fit unless the user pinned it. Call
        # `super()._fit_from_frames`, not `super().fit`, to avoid dispatching back
        # into this method.
        self.lambda_ = self._user_lambda
        super()._fit_from_frames(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var=outcome_var,
            covariates=covariates,
            date_var=date_var,
            unit_id_var=unit_id_var,
            treatment_ds_var=treatment_ds_var,
            treatment_ds=treatment_ds,
        )
        return self

    def _runSC(
        self,
        df_all_periods: pd.DataFrame,
        df_pre_period: pd.DataFrame,
        treated_column: str,
        normalization_parameters: pd.Series,
        treatment_ds: pd.Timestamp,
        print_weights: bool = False,
    ) -> dict:
        """Resolve the ridge penalty once, on the main fit, and cache it on
        `self.lambda_`, so every later refit (placebo, permutation, backdating)
        reuses the same penalty instead of re-running CV."""
        if self.lambda_ is None:
            y = df_pre_period[treated_column]
            X = df_pre_period.drop(columns=treated_column)
            # Covariate blocks are stacked below the pre-period outcome rows.
            n_out = int((df_all_periods.index < treatment_ds).sum())
            n_outcome_rows = n_out if self.fit_intercept and n_out < len(y) else None
            if n_outcome_rows is not None:
                y, X, _, _ = _demean_outcome_rows(y, X, n_outcome_rows)
            elif self.fit_intercept:
                y, X = y - y.mean(), X - X.mean()
            lambdas = _generate_aug_lambdas(X, self.lambda_min_ratio, self.n_lambda)
            self.lambda_ = _cross_validate_aug_lambda(
                y,
                X,
                lambdas,
                self.non_negative_weights,
                self.min_1se,
                self.holdout_len,
                demean_folds=self.fit_intercept,
                n_outcome_rows=n_outcome_rows,
                min_norm_ties=self.fit_intercept and self.non_negative_weights,
            )
            # The penalty CV's solves are not the main fit's weights.
            start_weight_record()
        return super()._runSC(
            df_all_periods=df_all_periods,
            df_pre_period=df_pre_period,
            treated_column=treated_column,
            normalization_parameters=normalization_parameters,
            treatment_ds=treatment_ds,
            print_weights=print_weights,
        )
