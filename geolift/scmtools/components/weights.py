# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Weight estimators for SC-family models.

`BaseWeightsEstimator` is axis-blind: the caller hands in `(y, X)` for
whichever axis (unit or time) it wants weights on, and the estimator
returns an intercept-first `pd.Series` indexed by `X.columns` (or just
`X.columns` when `fit_intercept=False`).

Concrete classes:
- `MSPEWeightEstimator`: simplex-constrained least squares with optional
  L2 ridge. `regularization_parameter=None` → vanilla SC
  (Abadie/Diamond/Hainmueller). `regularization_parameter>0` → L2-penalized
  SC (Arkhangelsky et al. 2021 SDID).
- `RegularizedSCWeightEstimator`: penalized SC from the sklearn
  elastic-net family (`alpha` strength, `l1_ratio` mix: 1.0 lasso, 0 ridge,
  between elastic net), with optional partial CV.
- `LassoWeightEstimator` / `ElasticNetWeightEstimator`: deprecated presets of
  `RegularizedSCWeightEstimator`.
- `AugSCWeightEstimator`: ridge-augmented SC (Ben-Michael/Feller/Rothstein
  2021) with leave-one-period-out CV lambda selection. Used by `ASCModel`."""

import copy
import warnings
from abc import ABC, abstractmethod
from typing import Literal, Sequence

import numpy as np
import pandas as pd

from ..exceptions import NumericalError, SCMToolsWarning
from ._solvers import (
    _demean_outcome_rows,
    _format_weights_series,
    _min_norm_among_ties,
    _print_weights,
    _solve_augmented_sc,
    _solve_elastic_net,
    _solve_mspe_cvxpy,
    _solve_mspe_cvxpy_path,
    _solve_mspe_regularized_scipy,
    _solve_mspe_scipy,
)


_VALID_OPTIMIZATION_LIBRARIES = ("cvxpy", "scipy")
_VALID_SCIPY_SOLVERS = ("SLSQP", "trust-constr")


def _require_finite(y: pd.Series, X: pd.DataFrame) -> None:
    """Raise `NumericalError` on a NaN or infinity in `y` or `X`; the cvxpy
    solvers can turn a NaN into all-NaN weights with an "optimal" status."""
    for name, values in (("y", y), ("X", X)):
        if not np.isfinite(np.asarray(values, dtype=float)).all():
            raise NumericalError(
                f"Cannot fit weights: `{name}` has a NaN or infinite value."
            )


class BaseWeightsEstimator(ABC):
    """Axis-blind weights estimator.

    Subclasses implement `_solve(y, X, regularization_parameter)` returning a
    raw weight vector; the base class wraps that into a `pd.Series` with the
    intercept-first index convention that `CounterfactualBuilder` consumes.

    The estimator stores no fitted state (each `fit()` call is independent)
    so a single instance can be reused across many inference iterations:
    placebo / permutation / bootstrap loops just call `fit` per donor swap.
    For loops that need to suppress the per-fit print side effect, construct
    a fresh estimator with `print_weights=False`."""

    def __init__(
        self,
        *,
        fit_intercept: bool = True,
        print_weights: bool = False,
        decimals: int = 4,
        weight_type: Literal["Donor", "Time"] = "Donor",
    ) -> None:
        self.fit_intercept = fit_intercept
        self.print_weights = print_weights
        self.decimals = decimals
        self.weight_type = weight_type

    def fit(
        self,
        *,
        y: pd.Series,
        X: pd.DataFrame,
        regularization_parameter: float | None = None,
        n_outcome_rows: int | None = None,
    ) -> pd.Series:
        """Return a weight series indexed by `X.columns` (with `INTERCEPT`
        prepended when `fit_intercept=True`).

        `n_outcome_rows` marks the first rows of `y` and `X` as outcome periods
        and the rest as stacked covariate rows. With `fit_intercept=True` the
        intercept then applies to the outcome rows only, so covariates are
        matched in levels.

        When `print_weights=True`, prints donor or time-period weights with
        absolute value above `10 ** -decimals`, sorted by magnitude. The
        `weight_type` constructor knob selects the table header ("Donor units"
        vs "Time periods"); SDIDModel passes "Time" for the time-weights call.

        Subclasses that don't accept regularization (Lasso, ElasticNet) emit
        a warning when `regularization_parameter` is non-`None`. Raises
        `NumericalError` when `y` or `X` has a NaN or infinite value."""
        _require_finite(y, X)
        if (
            self.fit_intercept
            and n_outcome_rows is not None
            and n_outcome_rows < len(y)
        ):
            raw = self._solve_outcome_intercept(
                y, X, regularization_parameter, n_outcome_rows
            )
        else:
            raw = self._solve(y, X, regularization_parameter)
        weights = _format_weights_series(
            raw=raw, columns=list(X.columns), fit_intercept=self.fit_intercept
        )
        if self.print_weights:
            donor_weights = (
                weights.iloc[1:] if self.fit_intercept else weights
            ).to_numpy()
            _print_weights(
                weights=donor_weights,
                columns=list(X.columns),
                weight_type=self.weight_type,
                decimals=self.decimals,
            )
        return weights

    @abstractmethod
    def _solve(
        self,
        y: pd.Series,
        X: pd.DataFrame,
        regularization_parameter: float | None,
    ) -> np.ndarray:
        """Algorithm-specific weight optimization. Returns a numpy vector of
        length `X.shape[1] + (1 if fit_intercept else 0)`."""

    def _solve_outcome_intercept(
        self,
        y: pd.Series,
        X: pd.DataFrame,
        regularization_parameter: float | None,
        n_outcome_rows: int,
    ) -> np.ndarray:
        """Intercept-first weights with the intercept on the first
        `n_outcome_rows` rows only. Minimizing over that intercept sets it to
        `mean(y_out) - mean(X_out) @ w`, so the outcome rows lose their means
        and the solve runs without an intercept."""
        y_c, X_c, y_mean, x_mean = _demean_outcome_rows(y, X, n_outcome_rows)
        solver = copy.copy(self)
        solver.fit_intercept = False
        w = solver._solve(y_c, X_c, regularization_parameter)
        # Keep what the solve fitted, such as RegSC's selected penalty.
        vars(self).update(
            {k: v for k, v in vars(solver).items() if k != "fit_intercept"}
        )
        return np.concatenate([[y_mean - x_mean @ w], w])


class MSPEWeightEstimator(BaseWeightsEstimator):
    """Simplex-constrained least squares (vanilla SC) with optional L2 ridge
    (SDID).

    `regularization_parameter=None` or `0` → vanilla SC weights (Abadie,
    Diamond, Hainmueller 2010). `regularization_parameter>0` → L2-penalized
    weights (Arkhangelsky, Athey, Hirshberg, Imbens, Wager 2021 SDID). The
    caller is responsible for any algorithm-specific scaling of the
    regularization parameter (e.g. SDID uses `X.shape[0] * zeta**2`).

    `optimization_library` selects the cvxpy or scipy solver.

    Constraint knobs scope:
    - cvxpy: `non_negative_weights` and `sum_to_one_weights` are honored for
      both unregularized and regularized formulations.
    - scipy: honored on the unregularized path only. The regularized scipy
      solver always imposes sum-to-one and non-negative weights; passing other
      flag values with `regularization_parameter > 0` warns and the flags are
      ignored.

    `optimization_library='scipy'` with `regularization_parameter > 0` also
    requires `fit_intercept=True`, because the regularized scipy solver always
    prepends an intercept slot, and rejects `n_outcome_rows`, because that
    intercept applies to every row. Raises `ValueError` at fit time otherwise.

    `min_norm_ties=True` returns the minimum-norm weights among the exact fits
    when the solver's weights fit exactly and are not the only exact fit
    (`_min_norm_among_ties`). When `X` has more columns than rows many weight
    vectors can fit exactly, and which one a solver returns depends on its
    path; this makes the answer unique. Any other fit comes back unchanged.
    Requires the intercept and simplex constraints (raises `ValueError`
    otherwise)."""

    def __init__(
        self,
        *,
        optimization_library: Literal["cvxpy", "scipy"] = "cvxpy",
        scipy_solver: Literal["SLSQP", "trust-constr"] = "SLSQP",
        fit_intercept: bool = True,
        non_negative_weights: bool = True,
        sum_to_one_weights: bool = True,
        min_norm_ties: bool = False,
        tol: float = 1e-5,
        n_initial_guesses: int = 3,
        print_weights: bool = False,
        decimals: int = 4,
        weight_type: Literal["Donor", "Time"] = "Donor",
    ) -> None:
        if min_norm_ties and not (
            fit_intercept and non_negative_weights and sum_to_one_weights
        ):
            raise ValueError(
                "min_norm_ties=True requires fit_intercept, non_negative_weights "
                "and sum_to_one_weights."
            )
        if optimization_library not in _VALID_OPTIMIZATION_LIBRARIES:
            raise ValueError(
                f"'{optimization_library}' is not a valid optimization library. "
                f"Valid options are: {list(_VALID_OPTIMIZATION_LIBRARIES)}."
            )
        if scipy_solver not in _VALID_SCIPY_SOLVERS:
            raise ValueError(
                f"'{scipy_solver}' is not a valid scipy solver. "
                f"Valid options are: {list(_VALID_SCIPY_SOLVERS)}."
            )
        super().__init__(
            fit_intercept=fit_intercept,
            print_weights=print_weights,
            decimals=decimals,
            weight_type=weight_type,
        )
        self.optimization_library = optimization_library
        self.scipy_solver = scipy_solver
        self.non_negative_weights = non_negative_weights
        self.sum_to_one_weights = sum_to_one_weights
        self.min_norm_ties = min_norm_ties
        self.tol = tol
        self.n_initial_guesses = n_initial_guesses

    def _solve(
        self,
        y: pd.Series,
        X: pd.DataFrame,
        regularization_parameter: float | None,
    ) -> np.ndarray:
        weights = self._solve_once(y, X, regularization_parameter)
        if not self.min_norm_ties:
            return weights
        return _min_norm_among_ties(
            y=y, X=X, weights=weights, fit_intercept=self.fit_intercept
        )

    def _solve_outcome_intercept(
        self,
        y: pd.Series,
        X: pd.DataFrame,
        regularization_parameter: float | None,
        n_outcome_rows: int,
    ) -> np.ndarray:
        if self.optimization_library == "scipy" and (regularization_parameter or 0) > 0:
            raise ValueError(
                "MSPEWeightEstimator with optimization_library='scipy' and "
                "regularization_parameter>0 cannot fit the intercept on the "
                "outcome rows only (`n_outcome_rows`): the regularized scipy "
                "solver fits it on every row. Use optimization_library='cvxpy'."
            )
        return super()._solve_outcome_intercept(
            y, X, regularization_parameter, n_outcome_rows
        )

    def _solve_once(
        self,
        y: pd.Series,
        X: pd.DataFrame,
        regularization_parameter: float | None,
    ) -> np.ndarray:
        if self.optimization_library == "cvxpy":
            return _solve_mspe_cvxpy(
                y=y,
                X=X,
                fit_intercept=self.fit_intercept,
                non_negative_weights=self.non_negative_weights,
                sum_to_one_weights=self.sum_to_one_weights,
                regularization_parameter=regularization_parameter or 0.0,
            )
        # scipy
        regularized = (
            regularization_parameter is not None and regularization_parameter > 0
        )
        if regularized:
            if not self.fit_intercept:
                raise ValueError(
                    "MSPEWeightEstimator with optimization_library='scipy' "
                    "and regularization_parameter>0 requires fit_intercept="
                    "True. The underlying regularized scipy solver always "
                    "prepends an intercept slot, so the returned weight "
                    "vector has length `X.shape[1] + 1`, which mismatches "
                    "the no-intercept index expected by "
                    "`_format_weights_series`. Use optimization_library="
                    "'cvxpy' to fit a regularized model without an "
                    "intercept."
                )
            if not self.non_negative_weights or not self.sum_to_one_weights:
                warnings.warn(
                    "MSPEWeightEstimator with optimization_library='scipy' "
                    "and regularization_parameter>0 ignores non-default "
                    "`non_negative_weights` / `sum_to_one_weights` flags: "
                    "the underlying regularized scipy solver hardcodes "
                    "sum-to-one + non-negative. Use optimization_library="
                    "'cvxpy' to honor these flags with regularization.",
                    SCMToolsWarning,
                    stacklevel=2,
                )
            return _solve_mspe_regularized_scipy(
                y=y,
                X=X,
                regularization_parameter=regularization_parameter or 0.0,
                scipy_solver=self.scipy_solver,
                tol=self.tol,
                n_initial_guesses=self.n_initial_guesses,
            )
        weights, _ = _solve_mspe_scipy(
            y=y,
            X=X,
            fit_intercept=self.fit_intercept,
            non_negative_weights=self.non_negative_weights,
            sum_to_one_weights=self.sum_to_one_weights,
            initial_scipy_solver=self.scipy_solver,
        )
        return weights

    def fit_path(
        self,
        *,
        y: pd.Series,
        X: pd.DataFrame,
        regularization_parameters: Sequence[float],
    ) -> list[np.ndarray]:
        """Solve the weight problem for a GRID of `regularization_parameters` on
        a FIXED `(y, X)`, returning one raw intercept-first weight vector per grid
        point, in input order.

        Speed path for penalty cross-validation (e.g. SDID's
        `_runCVforUnitRegularization`): the design is fixed and only the scalar
        penalty varies. cvxpy canonicalizes once via `_solve_mspe_cvxpy_path`
        (DPP), matching per-point `fit()` to solver tolerance; scipy has no
        canonicalization to reuse, so it loops `_solve` per point. Returns raw
        vectors (not a `pd.Series`) and never prints. Rejects a non-finite `y`
        or `X` as `fit` does."""
        _require_finite(y, X)
        if self.optimization_library == "cvxpy":
            path = _solve_mspe_cvxpy_path(
                y=y,
                X=X,
                regularization_parameters=regularization_parameters,
                fit_intercept=self.fit_intercept,
                non_negative_weights=self.non_negative_weights,
                sum_to_one_weights=self.sum_to_one_weights,
            )
            if self.min_norm_ties:
                return [_min_norm_among_ties(y=y, X=X, weights=w) for w in path]
            return path
        return [self._solve(y, X, float(reg)) for reg in regularization_parameters]


class RegularizedSCWeightEstimator(BaseWeightsEstimator):
    """Penalized SC weights from the sklearn elastic-net family.

    `alpha` is the penalty strength and `l1_ratio` the penalty mix
    (`1.0` = lasso, `0` = ridge, `0 < l1_ratio < 1` = elastic net). A knob
    left as `None` is chosen by `n_folds`-fold KFold CV: both `None` → full
    `(alpha, l1_ratio)` grid; exactly one given → CV the other; both given →
    no CV. Ignores `regularization_parameter`: the penalty is controlled by
    `alpha` / `l1_ratio`. `sum_to_one_weights` is not offered: the sklearn
    backend cannot express a simplex constraint (use `MSPEWeightEstimator`)."""

    def __init__(
        self,
        *,
        alpha: float | None = None,
        l1_ratio: float | None = None,
        fit_intercept: bool = True,
        non_negative_weights: bool = True,
        error_type: str = "squared",
        n_folds: int = 5,
        print_weights: bool = False,
        decimals: int = 4,
        weight_type: Literal["Donor", "Time"] = "Donor",
    ) -> None:
        super().__init__(
            fit_intercept=fit_intercept,
            print_weights=print_weights,
            decimals=decimals,
            weight_type=weight_type,
        )
        self.alpha = alpha
        self.l1_ratio = l1_ratio
        self.non_negative_weights = non_negative_weights
        self.error_type = error_type
        self.n_folds = n_folds
        # Populated by `_solve` with the resolved (CV-selected or echoed)
        # penalty, so the composing model can warm-start later refits.
        self.selected_alpha_: float | None = None
        self.selected_l1_ratio_: float | None = None

    def _solve(
        self,
        y: pd.Series,
        X: pd.DataFrame,
        regularization_parameter: float | None,
    ) -> np.ndarray:
        if regularization_parameter is not None:
            warnings.warn(
                f"{type(self).__name__} ignores `regularization_parameter`; "
                "the penalty is set by `alpha` / `l1_ratio` (CV-selected when "
                "left as None).",
                SCMToolsWarning,
                stacklevel=2,
            )
        selected: dict[str, float] = {}
        weights = _solve_elastic_net(
            y=y,
            X=X,
            alpha=self.alpha,
            l1_ratio=self.l1_ratio,
            fit_intercept=self.fit_intercept,
            non_negative_weights=self.non_negative_weights,
            error_type=self.error_type,
            n_folds=self.n_folds,
            selected=selected,
        )
        self.selected_alpha_ = selected["alpha"]
        self.selected_l1_ratio_ = selected["l1_ratio"]
        return weights


class LassoWeightEstimator(RegularizedSCWeightEstimator):
    """LassoWeightEstimator is deprecated and will be removed in a future
    release; use RegularizedSCWeightEstimator(l1_ratio=1.0) instead."""

    def __init__(
        self,
        *,
        fit_intercept: bool = True,
        non_negative_weights: bool = True,
        error_type: str = "squared",
        n_folds: int = 5,
        print_weights: bool = False,
        decimals: int = 4,
        weight_type: Literal["Donor", "Time"] = "Donor",
    ) -> None:
        warnings.warn(
            "LassoWeightEstimator is deprecated and will be removed in a future "
            "release; use RegularizedSCWeightEstimator(l1_ratio=1.0) instead.",
            FutureWarning,
            stacklevel=2,
        )
        super().__init__(
            alpha=None,
            l1_ratio=1.0,
            fit_intercept=fit_intercept,
            non_negative_weights=non_negative_weights,
            error_type=error_type,
            n_folds=n_folds,
            print_weights=print_weights,
            decimals=decimals,
            weight_type=weight_type,
        )


class ElasticNetWeightEstimator(RegularizedSCWeightEstimator):
    """ElasticNetWeightEstimator is deprecated and will be removed in a future
    release; use RegularizedSCWeightEstimator instead."""

    def __init__(
        self,
        *,
        fit_intercept: bool = True,
        non_negative_weights: bool = True,
        error_type: str = "squared",
        n_folds: int = 5,
        print_weights: bool = False,
        decimals: int = 4,
        weight_type: Literal["Donor", "Time"] = "Donor",
    ) -> None:
        warnings.warn(
            "ElasticNetWeightEstimator is deprecated and will be removed in a "
            "future release; use RegularizedSCWeightEstimator instead.",
            FutureWarning,
            stacklevel=2,
        )
        super().__init__(
            alpha=None,
            l1_ratio=None,
            fit_intercept=fit_intercept,
            non_negative_weights=non_negative_weights,
            error_type=error_type,
            n_folds=n_folds,
            print_weights=print_weights,
            decimals=decimals,
            weight_type=weight_type,
        )


class AugSCWeightEstimator(BaseWeightsEstimator):
    """Ridge-augmented SC weights (Ben-Michael, Feller, Rothstein 2021).

    Two-step: classic simplex SC weights plus a closed-form ridge de-biasing
    correction (`_solve_augmented_sc`). `lambda_` is the ridge penalty;
    `None` selects it by leave-one-period-out CV. The augmented weights need
    not be non-negative, which is the intended extrapolation beyond the convex
    hull; they sum to one, as the ridge correction sums to zero.
    `fit_intercept=True` adds unit fixed effects (R augsynth's `fixedeff=TRUE`):
    `y` and every column of `X` lose their mean before the solve (each CV fold
    uses its training-period means), and the intercept `mean(y) - mean(X) @ w`
    comes first; with `n_outcome_rows` in `fit`, only the outcome rows lose
    their means. Ignores `regularization_parameter` (the ridge penalty is
    `lambda_`)."""

    def __init__(
        self,
        *,
        lambda_: float | None = None,
        non_negative_weights: bool = True,
        min_1se: bool = True,
        holdout_len: int = 1,
        n_lambda: int = 20,
        lambda_min_ratio: float = 1e-8,
        fit_intercept: bool = False,
        print_weights: bool = False,
        decimals: int = 4,
        weight_type: Literal["Donor", "Time"] = "Donor",
    ) -> None:
        super().__init__(
            fit_intercept=fit_intercept,
            print_weights=print_weights,
            decimals=decimals,
            weight_type=weight_type,
        )
        self.lambda_ = lambda_
        self.non_negative_weights = non_negative_weights
        self.min_1se = min_1se
        self.holdout_len = holdout_len
        self.n_lambda = n_lambda
        self.lambda_min_ratio = lambda_min_ratio

    def _solve(
        self,
        y: pd.Series,
        X: pd.DataFrame,
        regularization_parameter: float | None,
    ) -> np.ndarray:
        self._warn_regularization_ignored(regularization_parameter)
        y_mean, x_mean = (y.mean(), X.mean()) if self.fit_intercept else (0.0, 0.0)
        w = self._augmented_weights(y - y_mean, X - x_mean, None)
        if not self.fit_intercept:
            return w
        return np.concatenate([[y_mean - np.asarray(x_mean) @ w], w])

    def _solve_outcome_intercept(
        self,
        y: pd.Series,
        X: pd.DataFrame,
        regularization_parameter: float | None,
        n_outcome_rows: int,
    ) -> np.ndarray:
        """Unit fixed effects on the outcome rows only: those rows lose each
        unit's outcome mean (each penalty-CV fold its training outcome rows'),
        and stacked covariate rows keep their levels."""
        self._warn_regularization_ignored(regularization_parameter)
        y_c, X_c, y_mean, x_mean = _demean_outcome_rows(y, X, n_outcome_rows)
        w = self._augmented_weights(y_c, X_c, n_outcome_rows)
        return np.concatenate([[y_mean - x_mean @ w], w])

    def _augmented_weights(
        self, y: pd.Series, X: pd.DataFrame, n_outcome_rows: int | None
    ) -> np.ndarray:
        return _solve_augmented_sc(
            y=y,
            X=X,
            lambda_=self.lambda_,
            non_negative_weights=self.non_negative_weights,
            min_1se=self.min_1se,
            holdout_len=self.holdout_len,
            n_lambda=self.n_lambda,
            lambda_min_ratio=self.lambda_min_ratio,
            demean_folds=self.fit_intercept,
            n_outcome_rows=n_outcome_rows,
            # Demeaning is the intercept, so these are SCModel's tie-break terms.
            min_norm_ties=self.fit_intercept and self.non_negative_weights,
        )

    def _warn_regularization_ignored(
        self, regularization_parameter: float | None
    ) -> None:
        if regularization_parameter is not None:
            warnings.warn(
                f"{type(self).__name__} ignores `regularization_parameter`; "
                "the ridge penalty is `lambda_` (CV-selected when None).",
                SCMToolsWarning,
                stacklevel=3,
            )
