# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Penalized synthetic control (`RegularizedSCModel`).

Fits donor weights with the sklearn elastic-net family: `alpha` is the penalty
strength and `l1_ratio` the mix (`1.0` = lasso, `0` = ridge, between = elastic
net), each CV-selected when left as `None`.

`RegularizedSCModel` reuses `SCModel`'s single-treated pipeline (data prep,
counterfactual build, inference, backdating) and replaces only the weight
estimator. The sklearn backend cannot express a sum-to-one constraint, so there
is no `sum_to_one_weights` knob; use `SCModel` for constrained
(Doudchenko-Imbens) weights."""

from typing import ClassVar, Self, Sequence

import pandas as pd

from ..components import BaseWeightsEstimator, RegularizedSCWeightEstimator
from ..configs import _MODEL_DEFAULT, ModelConfig
from ..exceptions import _boundary
from ..inference.config import InferenceSpec
from ..utils.constants import CITails, validate_bool
from ._model_base import SCMToolsModel
from .sc_model import SCModel


@_boundary
class RegularizedSCModel(SCModel):
    """Penalized synthetic control over the sklearn elastic-net family.

    See the module docstring for the relationship to `SCModel`. Capability
    flags (`supported_ci_methods`, `clt_studentizes`, `supports_conformal`,
    `supports_controls_only_jackknife`) are inherited from `SCModel`, since
    only the weight estimator differs.

    Args:
        alpha: Penalty strength, in the units of the scaled data the solver
            sees (see `normalize_data`). None selects it by 5-fold CV over
            `logspace(-4, 4, 25)` times the donor matrix's largest squared
            singular value over its row count, so without covariates the
            choice does not depend on the outcome's scale.
        l1_ratio: Penalty mix: 1.0 lasso, 0 ridge, between elastic net. None
            selects it by CV over `linspace(0.1, 1, 5)`. With both `alpha` and
            `l1_ratio` given, no CV runs. CV-selected values are reused by
            later refits of the same fit.
        non_negative_weights: Constrain donor weights to be non-negative.
        fit_intercept: Fit an intercept alongside the donor weights.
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
            `result().provenance["dropped_donors"]`. Defaults to False.
        confidence_level: Level of every interval and test. Defaults to 0.95.
        ci_tails: "two", or the finite bound of a one-sided interval ("lower"
            tests a positive effect). Defaults to "two".
        decimals: Rounding of printed tables. Defaults to 4.
        error_type: Loss scoring the penalty CV: "squared", "absolute" or
            "mean".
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
        Doudchenko, N. and Imbens, G. W. (2016). Balancing, Regression,
        Difference-in-Differences and Synthetic Control Methods: A Synthesis.
        NBER Working Paper 22791.

    Examples:
        A lasso fit; `alpha` is cross-validated because it is left unset:

        >>> import pandas as pd
        >>> from geolift.scmtools import RegularizedSCModel, StudyConfig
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
        >>> model = RegularizedSCModel(
        ...     l1_ratio=1.0,
        ...     remove_outliers=False,
        ...     do_backdating=False,
        ...     inference=[],
        ...     verbose=False,
        ... )
        >>> round(model.fit(study=study).result().att, 1)
        -12.3
    """

    # Penalized SC: sklearn backend, no simplex constraint.
    is_penalized: bool = True

    _estimator_label: ClassVar[str] = "Regularized SC"

    def __init__(
        self,
        *,
        alpha: float | None = None,
        l1_ratio: float | None = None,
        non_negative_weights: bool = True,
        fit_intercept: bool = True,
        normalize_data: bool = False,
        print_weights: bool = True,
        do_backdating: bool = _MODEL_DEFAULT["do_backdating"],
        backdating_test_split: float = _MODEL_DEFAULT["backdating_test_split"],
        do_placebo_analysis: bool = True,
        remove_outliers: bool = False,
        confidence_level: float = _MODEL_DEFAULT["confidence_level"],
        ci_tails: CITails = _MODEL_DEFAULT["ci_tails"],
        decimals: int = _MODEL_DEFAULT["decimals"],
        error_type: str = "squared",
        verbose: bool = _MODEL_DEFAULT["verbose"],
        inference: Sequence[InferenceSpec] | None = None,
        config: ModelConfig | None = None,
        n_jobs: int | None = None,
    ) -> None:
        super().__init__(
            # `method` is meaningless for the penalized family; pass a valid
            # placeholder so `SCModel.__init__` succeeds, then neutralize the
            # method machinery below. `_build_weight_estimator` ignores it.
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
            error_type=error_type,
            verbose=verbose,
            inference=inference,
            config=config,
            n_jobs=n_jobs,
        )
        # Descriptive sentinel for the fit log; the penalty is set by
        # (alpha, l1_ratio), and method-selection CV is off. Plot titles read
        # `_estimator_label`, not this.
        self.method = "regularized"
        self.do_cv = False
        # `_user_*` is the caller's choice; `alpha`/`l1_ratio` are the working
        # values. When the user leaves a knob None, the main fit CV-selects it
        # and caches it here (warm-start), so every inference refit reuses the
        # same penalty instead of re-running CV (mirrors `ASCModel.lambda_`);
        # `_fit_from_frames` resets the working values to `_user_*` each fit.
        self._user_alpha = alpha
        self._user_l1_ratio = l1_ratio
        self.alpha = alpha
        self.l1_ratio = l1_ratio
        self.non_negative_weights = validate_bool(
            "non_negative_weights", non_negative_weights
        )
        # Most recent estimator built by `_build_weight_estimator`, read back by
        # `_runSC` to harvest the CV-selected penalty for the warm-start cache.
        self._last_weight_estimator: RegularizedSCWeightEstimator | None = None

    def _build_weight_estimator(self, *, print_weights: bool) -> BaseWeightsEstimator:
        """Return the penalized estimator, whose penalty is set by `alpha` /
        `l1_ratio`. The instance is kept so `_runSC` can read back the
        CV-selected penalty for the warm-start cache."""
        estimator = RegularizedSCWeightEstimator(
            alpha=self.alpha,
            l1_ratio=self.l1_ratio,
            fit_intercept=self.fit_intercept,
            non_negative_weights=self.non_negative_weights,
            error_type=self.error_type,
            print_weights=print_weights,
            decimals=self.decimals,
        )
        self._last_weight_estimator = estimator
        return estimator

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
    ) -> "RegularizedSCModel":
        """Reset the working penalty to the caller's choice before each fit so a
        re-fit on new data re-resolves (re-runs CV) rather than reusing a stale
        cached penalty; the main fit then re-populates the cache via `_runSC`.
        Both `fit(...)` and `fit(study=...)` route here through `SCModel.fit`."""
        self.alpha = self._user_alpha
        self.l1_ratio = self._user_l1_ratio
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
        """Run the penalized SC fit, then warm-start: on the first call where a
        penalty knob is still None (the main fit, or outlier detection when
        enabled, matching `ASCModel`), cache the estimator's CV-selected
        `alpha` / `l1_ratio` so later inference refits reuse them instead of
        re-running the elastic-net CV (avoids nested-CV blowup in conformal /
        permutation-inversion loops)."""
        results = super()._runSC(
            df_all_periods=df_all_periods,
            df_pre_period=df_pre_period,
            treated_column=treated_column,
            normalization_parameters=normalization_parameters,
            treatment_ds=treatment_ds,
            print_weights=print_weights,
        )
        if (self.alpha is None or self.l1_ratio is None) and (
            self._last_weight_estimator is not None
            and self._last_weight_estimator.selected_alpha_ is not None
        ):
            self.alpha = self._last_weight_estimator.selected_alpha_
            self.l1_ratio = self._last_weight_estimator.selected_l1_ratio_
        return results

    def warm_start_from(self, other: SCMToolsModel) -> Self:
        """Pins the penalty to another model's `alpha` and `l1_ratio`, skipping CV.

        Useful for inference loops that refit many times under one penalty.

        Args:
            other: Model whose `alpha` and `l1_ratio` are copied; it must have
                been fitted or have both pinned at construction.

        Returns:
            This model.

        Raises:
            ValueError: `other.alpha` or `other.l1_ratio` is None, which would
                leave CV running on the next fit.
        """
        super().warm_start_from(other)
        assert isinstance(other, RegularizedSCModel)
        if other.alpha is None or other.l1_ratio is None:
            raise ValueError(
                "warm_start_from(other) requires `other` to have a fully "
                "resolved penalty (both `alpha` and `l1_ratio` non-None): fit it "
                f"first, or pin both. Got alpha={other.alpha}, "
                f"l1_ratio={other.l1_ratio}; a None knob would re-run CV, "
                "contradicting the skip-CV contract."
            )
        self._user_alpha = other.alpha
        self._user_l1_ratio = other.l1_ratio
        self.alpha = other.alpha
        self.l1_ratio = other.l1_ratio
        return self

    def _validate_method(self) -> None:
        """No method to validate: the penalized family has no `method` flag
        (the penalty is `alpha` / `l1_ratio`)."""
        return None

    def _check_and_set_scipy_solver(self, df_pre_period: pd.DataFrame) -> None:
        """No-op: the penalized backend is sklearn, not the scipy MSPE
        solver, so there is no SLSQP / trust-constr warm-up to run."""
        return None
