# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Tests for `SCMTools.components.weights`.

The main-fit suites (`test_sc_model.py`, `test_sdid_model.py`) exercise the
solver primitives in `components/_solvers.py` end to end. This file covers the
weight-estimator classes layered on top of them (ABC abstractness, output shape,
regularization-parameter routing, kwarg validation) and the solver edge cases
the main fits do not reach."""

import io
from contextlib import redirect_stdout
from functools import partial
from typing import Any, Literal
from unittest import TestCase
from unittest.mock import patch

import cvxpy as cp
import numpy as np
import pandas as pd
from scipy.optimize import OptimizeResult

from ..components import (
    _solvers as components__solvers,
    AugSCWeightEstimator,
    BaseWeightsEstimator,
    MSPEWeightEstimator,
    RegularizedSCWeightEstimator,
    weights as components_weights,
)
from ..components.weights import ElasticNetWeightEstimator, LassoWeightEstimator
from ..exceptions import NumericalError, SCMToolsWarning
from ..utils.constants import INTERCEPT


def _make_pre_period(
    seed: int = 0, n_donors: int = 4, n_periods: int = 10
) -> tuple[pd.Series, pd.DataFrame]:
    rng = np.random.RandomState(seed)
    X = pd.DataFrame({f"x_C_{i}": rng.normal(size=n_periods) for i in range(n_donors)})
    # pyrefly: ignore [missing-attribute]
    y = pd.Series(X.mean(axis=1).values + rng.normal(0, 0.01, n_periods), name="y")
    return y, X


def _stacked_with_level_gap(
    gap: float,
) -> tuple[pd.Series, pd.DataFrame, np.ndarray, int]:
    """Outcome rows where the treated series is `gap` plus an exact donor mix,
    above stacked covariate rows that the same mix matches in levels."""
    rng = np.random.RandomState(7)
    w = np.array([0.5, 0.3, 0.2])
    n_out, n_cov = 12, 6
    X = pd.DataFrame(rng.normal(size=(n_out + n_cov, 3)), columns=["a", "b", "c"])
    y = pd.Series(X.to_numpy() @ w, name="y")
    y.iloc[:n_out] += gap
    return y, X, w, n_out


class OutcomeRowInterceptTest(TestCase):
    """With stacked covariate rows (`n_outcome_rows`), the intercept fits the
    outcome rows only."""

    def test_intercept_absorbs_the_outcome_gap_and_covariates_match_in_levels(
        self,
    ) -> None:
        y, X, w, n_out = _stacked_with_level_gap(gap=2.5)
        estimators: dict[str, BaseWeightsEstimator] = {
            "mspe": MSPEWeightEstimator(),
            "asc_fixed_lambda": AugSCWeightEstimator(lambda_=1.0, fit_intercept=True),
            "asc_cv_lambda": AugSCWeightEstimator(fit_intercept=True),
        }
        for name, estimator in estimators.items():
            with self.subTest(estimator=name):
                weights = estimator.fit(y=y, X=X, n_outcome_rows=n_out)
                self.assertAlmostEqual(float(weights[INTERCEPT]), 2.5, places=4)
                np.testing.assert_allclose(
                    weights.drop(INTERCEPT).to_numpy(), w, atol=1e-4
                )

    def test_an_intercept_on_every_row_cannot_absorb_the_gap(self) -> None:
        y, X, _, _ = _stacked_with_level_gap(gap=2.5)
        weights = MSPEWeightEstimator().fit(y=y, X=X)
        self.assertGreater(abs(float(weights[INTERCEPT]) - 2.5), 0.1)

    def test_regularized_scipy_rejects_covariate_rows(self) -> None:
        y, X, _, n_out = _stacked_with_level_gap(gap=2.5)
        with self.assertRaisesRegex(ValueError, "outcome rows only"):
            MSPEWeightEstimator(optimization_library="scipy").fit(
                y=y, X=X, regularization_parameter=0.5, n_outcome_rows=n_out
            )

    def test_penalty_cv_holds_out_outcome_periods_only(self) -> None:
        y, X, _, n_out = _stacked_with_level_gap(gap=2.5)
        with patch.object(
            components__solvers,
            "_solve_mspe_cvxpy",
            wraps=components__solvers._solve_mspe_cvxpy,
        ) as solve:
            AugSCWeightEstimator(fit_intercept=True).fit(y=y, X=X, n_outcome_rows=n_out)
        held_out_fits = [c for c in solve.call_args_list if len(c.kwargs["y"]) < len(y)]
        self.assertEqual(len(held_out_fits), n_out)

    def test_penalty_cv_needs_an_outcome_row_left_to_train_on(self) -> None:
        y, X, _, n_out = _stacked_with_level_gap(gap=2.5)
        for holdout_len in (n_out, n_out + 1):
            with self.subTest(holdout_len=holdout_len):
                with self.assertRaisesRegex(ValueError, "`n_outcome_rows`"):
                    AugSCWeightEstimator(
                        fit_intercept=True, holdout_len=holdout_len
                    ).fit(y=y, X=X, n_outcome_rows=n_out)

    def test_the_estimator_keeps_its_fitted_state(self) -> None:
        y, X, _, n_out = _stacked_with_level_gap(gap=2.5)
        estimator = RegularizedSCWeightEstimator()
        estimator.fit(y=y, X=X, n_outcome_rows=n_out)
        self.assertTrue(estimator.fit_intercept)
        self.assertIsNotNone(estimator.selected_alpha_)

    def test_without_covariate_rows_the_fit_is_unchanged(self) -> None:
        y, X = _make_pre_period()
        for estimator_type in (MSPEWeightEstimator, AugSCWeightEstimator):
            with self.subTest(estimator=estimator_type.__name__):
                pd.testing.assert_series_equal(
                    estimator_type(fit_intercept=True).fit(
                        y=y, X=X, n_outcome_rows=len(y)
                    ),
                    estimator_type(fit_intercept=True).fit(y=y, X=X),
                )


class BaseWeightsEstimatorTest(TestCase):
    def test_cannot_instantiate_directly(self) -> None:
        with self.assertRaises(TypeError):
            # pyrefly: ignore [bad-instantiation]
            BaseWeightsEstimator()  # type: ignore[abstract]

    def test_print_weights_fires_when_enabled(self) -> None:
        """`fit()` with `print_weights=True` prints the weights table; the
        default (`print_weights=False`) stays silent. Use any concrete subclass
        to exercise the BaseWeightsEstimator-level behavior."""

        y, X = _make_pre_period(seed=0)
        loud = MSPEWeightEstimator(
            optimization_library="cvxpy", fit_intercept=True, print_weights=True
        )
        buf = io.StringIO()
        with redirect_stdout(buf):
            loud.fit(y=y, X=X)
        self.assertIn("Donor units", buf.getvalue())

        quiet = MSPEWeightEstimator(optimization_library="cvxpy", fit_intercept=True)
        buf = io.StringIO()
        with redirect_stdout(buf):
            quiet.fit(y=y, X=X)
        self.assertEqual(buf.getvalue(), "")

    def test_weight_type_is_forwarded_to_print_weights(self) -> None:
        """`weight_type="Time"` must reach `_print_weights` so SDIDModel's
        time-weights call prints a "Time periods" table instead of "Donor
        units". Default `"Donor"` is exercised by the existing print test
        above."""
        from unittest.mock import patch

        y, X = _make_pre_period(seed=0)
        loud = MSPEWeightEstimator(
            optimization_library="cvxpy",
            fit_intercept=True,
            print_weights=True,
            weight_type="Time",
        )
        with patch.object(components_weights, "_print_weights") as mocked_print_weights:
            loud.fit(y=y, X=X)
        self.assertEqual(mocked_print_weights.call_count, 1)
        self.assertEqual(mocked_print_weights.call_args.kwargs["weight_type"], "Time")


class MSPEWeightEstimatorTest(TestCase):
    def setUp(self) -> None:
        self.y, self.X = _make_pre_period(seed=42)

    def test_invalid_optimization_library_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "is not a valid optimization library"):
            # pyrefly: ignore [bad-argument-type]
            MSPEWeightEstimator(optimization_library="numpy")

    def test_invalid_scipy_solver_raises(self) -> None:
        with self.assertRaisesRegex(ValueError, "is not a valid scipy solver"):
            # pyrefly: ignore [bad-argument-type]
            MSPEWeightEstimator(scipy_solver="BFGS")

    def test_cvxpy_unregularized_returns_intercept_first_series(self) -> None:
        uwe = MSPEWeightEstimator(optimization_library="cvxpy", fit_intercept=True)
        w = uwe.fit(y=self.y, X=self.X)
        self.assertIsInstance(w, pd.Series)
        self.assertEqual(w.index[0], INTERCEPT)
        self.assertEqual(list(w.index[1:]), list(self.X.columns))
        # simplex constraint on the donor weights
        self.assertAlmostEqual(w.iloc[1:].sum(), 1.0, places=6)

    def test_cvxpy_regularized_returns_intercept_first_series(self) -> None:
        uwe = MSPEWeightEstimator(optimization_library="cvxpy", fit_intercept=True)
        w = uwe.fit(y=self.y, X=self.X, regularization_parameter=0.5)
        self.assertEqual(w.index[0], INTERCEPT)
        self.assertEqual(list(w.index[1:]), list(self.X.columns))
        self.assertAlmostEqual(w.iloc[1:].sum(), 1.0, places=6)

    def test_scipy_unregularized_returns_intercept_first_series(self) -> None:
        uwe = MSPEWeightEstimator(optimization_library="scipy", fit_intercept=True)
        w = uwe.fit(y=self.y, X=self.X)
        self.assertEqual(w.index[0], INTERCEPT)
        self.assertEqual(list(w.index[1:]), list(self.X.columns))

    def test_scipy_regularized_returns_intercept_first_series(self) -> None:
        uwe = MSPEWeightEstimator(optimization_library="scipy", fit_intercept=True)
        # Multi-treated y collapse done by caller, not by estimator.
        w = uwe.fit(y=self.y, X=self.X, regularization_parameter=0.5)
        self.assertEqual(w.index[0], INTERCEPT)
        self.assertEqual(list(w.index[1:]), list(self.X.columns))

    def test_scipy_unregularized_empty_X_raises(self) -> None:
        """`_solve_mspe_scipy` divides by `W_length` when sizing the initial
        guess; an empty X must surface a clear `ValueError` rather than a
        `ZeroDivisionError`."""
        uwe = MSPEWeightEstimator(optimization_library="scipy", fit_intercept=True)
        empty_X = pd.DataFrame(index=self.y.index)
        with self.assertRaisesRegex(ValueError, "at least one donor column"):
            uwe.fit(y=self.y, X=empty_X)

    def test_scipy_regularized_without_intercept_raises(self) -> None:
        """`_solve_mspe_regularized_scipy` always prepends an intercept slot,
        so a `fit_intercept=False` caller would get a length-mismatched raw
        vector and `_format_weights_series` would crash. Guard at the
        estimator boundary with a clear error rather than letting the
        downstream ValueError surface."""
        uwe = MSPEWeightEstimator(
            optimization_library="scipy",
            fit_intercept=False,
        )
        with self.assertRaisesRegex(ValueError, "requires fit_intercept=True"):
            uwe.fit(y=self.y, X=self.X, regularization_parameter=0.5)

    def test_scipy_regularized_warns_on_nondefault_constraint_flags(self) -> None:
        """`_solve_mspe_regularized_scipy` hardcodes sum-to-one + non-negative;
        passing non-default flags together with `optimization_library='scipy'`
        and `regularization_parameter > 0` must surface an `SCMToolsWarning` rather
        than silently ignore them."""
        uwe = MSPEWeightEstimator(
            optimization_library="scipy",
            fit_intercept=True,
            non_negative_weights=False,
        )
        with self.assertWarnsRegex(SCMToolsWarning, "ignores non-default"):
            uwe.fit(y=self.y, X=self.X, regularization_parameter=0.5)

    def test_scipy_regularized_does_not_warn_on_default_flags(self) -> None:
        uwe = MSPEWeightEstimator(optimization_library="scipy", fit_intercept=True)
        import warnings as _warnings

        with _warnings.catch_warnings(record=True) as recorded:
            _warnings.simplefilter("always")
            uwe.fit(y=self.y, X=self.X, regularization_parameter=0.5)
        constraint_warnings = [
            w for w in recorded if "ignores non-default" in str(w.message)
        ]
        self.assertEqual(constraint_warnings, [])

    def test_zero_regularization_dispatches_to_unregularized_path(self) -> None:
        """`regularization_parameter=0` should be equivalent to `None`
        (vanilla SC). Both route through `_solve_mspe_cvxpy` without the L2
        penalty term, so the outputs must be identical."""
        uwe = MSPEWeightEstimator(optimization_library="cvxpy", fit_intercept=True)
        w_none = uwe.fit(y=self.y, X=self.X, regularization_parameter=None)
        w_zero = uwe.fit(y=self.y, X=self.X, regularization_parameter=0.0)
        pd.testing.assert_series_equal(w_none, w_zero, rtol=1e-9, atol=1e-9)

    def test_non_finite_y_or_X_raises_numerical_error(self) -> None:
        """A NaN in `y` makes OSQP report "optimal" with all-NaN weights, so
        `fit` and `fit_path` reject a NaN or infinite `y` or `X` up front."""
        y_nan = self.y.copy()
        y_nan.iloc[0] = np.nan
        X_inf = self.X.copy()
        X_inf.iloc[0, 0] = np.inf
        uwe = MSPEWeightEstimator()
        for name, (y, X) in {
            "nan_y": (y_nan, self.X),
            "inf_X": (self.y, X_inf),
        }.items():
            with self.subTest(input=name):
                with self.assertRaisesRegex(NumericalError, "NaN or infinite"):
                    uwe.fit(y=y, X=X)
                with self.assertRaisesRegex(NumericalError, "NaN or infinite"):
                    uwe.fit_path(y=y, X=X, regularization_parameters=[0.1])


class MSPEWeightEstimatorFitPathTest(TestCase):
    """`fit_path` solves a fixed `(y, X)` over a grid of regularization
    parameters. On cvxpy it canonicalizes once via `_solve_mspe_cvxpy_path`
    (DPP); on scipy it loops `_solve`. Either way each grid point must match the
    per-point `fit()` weights to solver tolerance, and the return must be raw
    intercept-first vectors (not `pd.Series`) in input order."""

    def setUp(self) -> None:
        self.y, self.X = _make_pre_period(seed=42)
        # Includes 0.0 (unpenalized first grid point, as SDID's CV grid starts).
        self.regs: list[float] = [0.0, 0.1, 0.5, 1.0, 5.0]

    def test_direct_simplex_grid_matches_cvxpy_including_zero_penalty(self) -> None:
        solvers = components__solvers
        for intercept in (True, False):
            with self.subTest(intercept=intercept):
                grid = [0.0, 1e-5, 0.25, 10.0]
                actual = solvers._direct_simplex(
                    self.y.to_numpy(),
                    self.X.to_numpy(),
                    intercept=intercept,
                    path=grid,
                )
                self.assertIsNotNone(actual)
                with patch.object(solvers, "_direct_simplex", return_value=None):
                    expected = solvers._solve_mspe_cvxpy_path(
                        self.y, self.X, grid, fit_intercept=intercept
                    )
                np.testing.assert_allclose(actual, expected, atol=1e-7)

    def test_direct_solver_failure_uses_cvxpy(self) -> None:
        import clarabel

        with (
            patch.object(clarabel, "DefaultSolver", side_effect=RuntimeError("failed")),
            patch.object(
                cp.Problem, "solve", side_effect=cp.error.SolverError("fallback")
            ),
            self.assertRaisesRegex(NumericalError, "FALLBACK"),
        ):
            components__solvers._solve_mspe_cvxpy(self.y, self.X, fit_intercept=False)

    def test_cvxpy_fit_path_matches_per_point_fit(self) -> None:
        est = MSPEWeightEstimator(optimization_library="cvxpy", fit_intercept=True)
        per_point = [
            est.fit(y=self.y, X=self.X, regularization_parameter=r).to_numpy()
            for r in self.regs
        ]
        batched = est.fit_path(y=self.y, X=self.X, regularization_parameters=self.regs)
        self.assertEqual(len(batched), len(self.regs))
        for expected, got in zip(per_point, batched):
            self.assertIsInstance(got, np.ndarray)
            self.assertEqual(got.shape, (self.X.shape[1] + 1,))
            np.testing.assert_allclose(got, expected, atol=1e-6)

    def test_scipy_fit_path_matches_per_point_fit(self) -> None:
        est = MSPEWeightEstimator(optimization_library="scipy", fit_intercept=True)
        per_point = [
            est.fit(y=self.y, X=self.X, regularization_parameter=r).to_numpy()
            for r in self.regs
        ]
        batched = est.fit_path(y=self.y, X=self.X, regularization_parameters=self.regs)
        self.assertEqual(len(batched), len(self.regs))
        for expected, got in zip(per_point, batched):
            self.assertIsInstance(got, np.ndarray)
            np.testing.assert_allclose(got, expected, atol=1e-6)

    def test_fit_path_empty_grid_returns_empty(self) -> None:
        """An empty penalty grid yields an empty result list (no solves)."""
        est = MSPEWeightEstimator(optimization_library="cvxpy", fit_intercept=True)
        self.assertEqual(
            est.fit_path(y=self.y, X=self.X, regularization_parameters=[]), []
        )

    # The `_solve_mspe_cvxpy_path` DPP-guard fallback (`is_dcp(dpp=True)` False →
    # per-point `_solve_mspe_cvxpy`) is intentionally NOT unit-tested: forcing it
    # requires globally mocking `cvxpy.Problem.is_dcp`, which cvxpy's own
    # `solve()` calls internally, corrupting any test running concurrently in the
    # same process. The parametrized problem is DPP by construction
    # (`sum_squares(param * affine)`), so the guard is defensive insurance only.


class MSPEWeightEstimatorMinNormTiesTest(TestCase):
    """`min_norm_ties=True` returns the minimum-norm weights among several
    exact fits, and leaves any other fit untouched."""

    def test_tied_fit_does_not_depend_on_column_order(self) -> None:
        """Twelve columns and four rows, with `y` an exact convex fit: many
        weight vectors fit exactly, and permuting the columns returns the same
        weights."""
        rng = np.random.default_rng(3)
        X = pd.DataFrame(rng.normal(size=(4, 12)), columns=[f"t{i}" for i in range(12)])
        y = pd.Series(0.3 + X.to_numpy() @ rng.dirichlet(np.ones(12)))
        est = MSPEWeightEstimator(min_norm_ties=True)
        base = est.fit(y=y, X=X, regularization_parameter=1e-12)
        perm = list(X.columns[rng.permutation(X.shape[1])])
        permuted = est.fit(y=y, X=X[perm], regularization_parameter=1e-12)
        pd.testing.assert_series_equal(
            permuted.reindex(base.index), base, rtol=0, atol=1e-7
        )
        (path,) = est.fit_path(y=y, X=X, regularization_parameters=[1e-12])
        np.testing.assert_allclose(path, base.to_numpy(), rtol=0, atol=1e-7)

    def test_ties_are_broken_with_the_intercept_on_outcome_rows_only(self) -> None:
        """Four outcome rows above two covariate rows, twelve columns: the
        weights are the minimum-norm exact fit with the intercept on the outcome
        rows only."""
        rng = np.random.default_rng(5)
        X = pd.DataFrame(rng.normal(size=(6, 12)), columns=[f"t{i}" for i in range(12)])
        y = pd.Series(X.to_numpy() @ rng.dirichlet(np.ones(12)))
        y.iloc[:4] += 0.3
        weights = MSPEWeightEstimator(min_norm_ties=True).fit(
            y=y, X=X, regularization_parameter=1e-12, n_outcome_rows=4
        )
        b, w = cp.Variable(), cp.Variable(12)
        exact_fit: list[Any] = [
            b + X.to_numpy()[:4] @ w == y.to_numpy()[:4],
            X.to_numpy()[4:] @ w == y.to_numpy()[4:],
            cp.sum(w) == 1,
            w >= 0,
        ]
        cp.Problem(cp.Minimize(cp.sum_squares(w)), exact_fit).solve(solver="CLARABEL")
        assert b.value is not None and w.value is not None
        np.testing.assert_allclose(
            weights.to_numpy(), np.append(b.value, w.value), atol=1e-6
        )

    def test_ties_are_broken_without_an_intercept(self) -> None:
        """Four rows, twelve columns and no intercept, with `y` an exact convex
        fit: the weights are the minimum-norm exact fit."""
        rng = np.random.default_rng(6)
        X = pd.DataFrame(rng.normal(size=(4, 12)), columns=[f"t{i}" for i in range(12)])
        start = rng.dirichlet(np.ones(12))
        y = pd.Series(X.to_numpy() @ start)
        weights = components__solvers._min_norm_among_ties(
            y=y, X=X, weights=start, fit_intercept=False
        )
        w = cp.Variable(12)
        exact_fit: list[Any] = [
            X.to_numpy() @ w == y.to_numpy(),
            cp.sum(w) == 1,
            w >= 0,
        ]
        cp.Problem(cp.Minimize(cp.sum_squares(w)), exact_fit).solve(solver="CLARABEL")
        assert w.value is not None
        np.testing.assert_allclose(weights, np.asarray(w.value), atol=1e-6)

    def test_round_off_scale_singular_value_does_not_count_toward_rank(self) -> None:
        """A row equal to a constant times all-ones duplicates the weight-sum row;
        perturbing it by 1e-12 adds a singular value far below `s0 * sqrt(eps)`,
        which must not change the tie-broken weights."""
        rng = np.random.default_rng(7)
        X = rng.normal(size=(4, 12))
        X[0] = 3.0
        start = rng.dirichlet(np.ones(12))
        X_p = X.copy()
        X_p[0] += 1e-12 * rng.normal(size=12)
        base, perturbed = (
            components__solvers._min_norm_among_ties(
                y=pd.Series(x @ start),
                X=pd.DataFrame(x),
                weights=start,
                fit_intercept=False,
            )
            for x in (X, X_p)
        )
        np.testing.assert_allclose(perturbed, base, rtol=0, atol=1e-8)

    def test_fits_without_ties_are_unchanged(self) -> None:
        """A unique fit (more rows than columns) and an inexact fit (more
        columns than rows) both come back bit-identical."""
        wide = pd.DataFrame(np.random.default_rng(4).normal(size=(4, 12)))
        cases = [
            _make_pre_period(seed=0),
            (pd.Series([10.0, -10.0, 10.0, -10.0]), wide),
        ]
        for y, X in cases:
            for reg in (None, 1e-12, 0.5):
                pd.testing.assert_series_equal(
                    MSPEWeightEstimator(min_norm_ties=True).fit(
                        y=y, X=X, regularization_parameter=reg
                    ),
                    MSPEWeightEstimator().fit(y=y, X=X, regularization_parameter=reg),
                    check_exact=True,
                )

    def test_requires_an_intercept_and_simplex_weights(self) -> None:
        with self.assertRaisesRegex(ValueError, "min_norm_ties"):
            MSPEWeightEstimator(min_norm_ties=True, fit_intercept=False)


class LassoWeightEstimatorTest(TestCase):
    def setUp(self) -> None:
        self.y, self.X = _make_pre_period(seed=42)

    def test_fit_returns_intercept_first_series_when_fit_intercept(self) -> None:
        uwe = LassoWeightEstimator(fit_intercept=True)
        w = uwe.fit(y=self.y, X=self.X)
        self.assertEqual(w.index[0], INTERCEPT)
        self.assertEqual(list(w.index[1:]), list(self.X.columns))

    def test_fit_returns_donor_only_series_when_no_intercept(self) -> None:
        uwe = LassoWeightEstimator(fit_intercept=False)
        w = uwe.fit(y=self.y, X=self.X)
        self.assertEqual(list(w.index), list(self.X.columns))

    def test_warns_when_regularization_parameter_passed(self) -> None:
        uwe = LassoWeightEstimator()
        with self.assertWarnsRegex(
            SCMToolsWarning, "ignores `regularization_parameter`"
        ):
            uwe.fit(y=self.y, X=self.X, regularization_parameter=0.5)

    def test_n_folds_forwarded_to_kfold_splitter(self) -> None:
        """`n_folds` constructor arg should propagate through to the underlying
        `KFold(n_splits=...)` call. Patch `KFold` at the solvers module to
        capture the kwarg without depending on solver determinism."""
        from unittest.mock import patch

        from sklearn.model_selection import KFold as _RealKFold

        captured: dict = {}

        def _capture(*args: Any, **kwargs: Any) -> _RealKFold:
            captured.update(kwargs)
            return _RealKFold(*args, **kwargs)

        with patch.object(
            components__solvers,
            "KFold",
            side_effect=_capture,
        ):
            LassoWeightEstimator(fit_intercept=True, n_folds=3).fit(y=self.y, X=self.X)
        self.assertEqual(captured.get("n_splits"), 3)


class ElasticNetWeightEstimatorTest(TestCase):
    def setUp(self) -> None:
        self.y, self.X = _make_pre_period(seed=42)

    def test_fit_returns_intercept_first_series_when_fit_intercept(self) -> None:
        uwe = ElasticNetWeightEstimator(fit_intercept=True)
        w = uwe.fit(y=self.y, X=self.X)
        self.assertEqual(w.index[0], INTERCEPT)
        self.assertEqual(list(w.index[1:]), list(self.X.columns))

    def test_warns_when_regularization_parameter_passed(self) -> None:
        uwe = ElasticNetWeightEstimator()
        with self.assertWarnsRegex(
            SCMToolsWarning, "ignores `regularization_parameter`"
        ):
            uwe.fit(y=self.y, X=self.X, regularization_parameter=0.5)

    def test_n_folds_forwarded_to_kfold_splitter(self) -> None:
        """Same as the LassoWeightEstimator counterpart: `n_folds` reaches
        `KFold(n_splits=...)` inside `_solve_elastic_net`."""
        from unittest.mock import patch

        from sklearn.model_selection import KFold as _RealKFold

        captured: dict = {}

        def _capture(*args: Any, **kwargs: Any) -> _RealKFold:
            captured.update(kwargs)
            return _RealKFold(*args, **kwargs)

        with patch.object(
            components__solvers,
            "KFold",
            side_effect=_capture,
        ):
            ElasticNetWeightEstimator(fit_intercept=True, n_folds=3).fit(
                y=self.y, X=self.X
            )
        self.assertEqual(captured.get("n_splits"), 3)


class RegularizedSCWeightEstimatorTest(TestCase):
    """The unified estimator behind the Lasso/ElasticNet aliases. Exercises
    the explicit-penalty (no-CV) path and the partial-CV knobs."""

    def setUp(self) -> None:
        self.y, self.X = _make_pre_period(seed=42)

    def test_explicit_penalties_return_intercept_first_series(self) -> None:
        uwe = RegularizedSCWeightEstimator(alpha=0.1, l1_ratio=0.5, fit_intercept=True)
        w = uwe.fit(y=self.y, X=self.X)
        self.assertEqual(w.index[0], INTERCEPT)
        self.assertEqual(list(w.index[1:]), list(self.X.columns))

    def test_explicit_penalties_are_honored_not_ignored(self) -> None:
        """A large explicit `alpha` shrinks donor coefficients toward zero,
        proving the passed penalty is used rather than CV-selected."""
        small = RegularizedSCWeightEstimator(
            alpha=1e-4, l1_ratio=1.0, fit_intercept=True
        ).fit(y=self.y, X=self.X)
        large = RegularizedSCWeightEstimator(
            alpha=1e3, l1_ratio=1.0, fit_intercept=True
        ).fit(y=self.y, X=self.X)

        def donor_norm(w: pd.Series) -> float:
            return float(np.abs(w.iloc[1:].to_numpy()).sum())

        self.assertLess(donor_norm(large), donor_norm(small))

    def test_warns_when_regularization_parameter_passed(self) -> None:
        uwe = RegularizedSCWeightEstimator(alpha=0.1, l1_ratio=1.0)
        with self.assertWarnsRegex(
            SCMToolsWarning, "ignores `regularization_parameter`"
        ):
            uwe.fit(y=self.y, X=self.X, regularization_parameter=0.5)


# ---------------------------------------------------------------------------
# Direct tests of the `_solvers.py` primitives. The MSPE + penalized
# (elastic-net family) solver functions are exercised end-to-end via
# `MSPEWeightEstimator.fit()` / `RegularizedSCWeightEstimator.fit()` (and the
# Lasso/ElasticNet aliases) above and via SCModel / SDIDModel main-fit suites,
# but several edge-case and helper code paths aren't reached that way. This
# block adds focused unit tests against the primitives directly.
# ---------------------------------------------------------------------------


class SolverPrimitivesTest(TestCase):
    """Direct tests of solver primitives + output helpers in `_solvers.py`.
    Covers the trivial `W_length == 1` early-return in
    `_solve_mspe_regularized_scipy`, the intercept-first vs no-intercept
    branches of `_format_weights_series`, and both `weight_type` branches of
    `_print_weights`: none of which are reached by the `BaseWeightsEstimator`
    paths above."""

    def setUp(self) -> None:
        self.y, self.X = _make_pre_period(seed=7, n_donors=4, n_periods=12)

    def test_regularized_scipy_trivial_single_donor_returns_one(self) -> None:
        """`_solve_mspe_regularized_scipy` short-circuits when `X.shape[1] == 1`
        to avoid a divide-by-zero in the initial-guess construction. The single
        donor trivially gets weight 1.0."""
        from ..components._solvers import _solve_mspe_regularized_scipy

        single_donor_X = self.X.iloc[:, :1]  # shape (n, 1)
        weights = _solve_mspe_regularized_scipy(
            y=self.y, X=single_donor_X, regularization_parameter=0.1
        )
        np.testing.assert_array_equal(weights, np.array([1]))

    def test_regularized_scipy_trust_constr_matches_slsqp(self) -> None:
        """Every multi-start guess counts trust-constr's convergence (status 1
        or 2) as a success."""
        slsqp = components__solvers._solve_mspe_regularized_scipy(
            y=self.y, X=self.X, regularization_parameter=0.1
        )
        trust = components__solvers._solve_mspe_regularized_scipy(
            y=self.y,
            X=self.X,
            regularization_parameter=0.1,
            scipy_solver="trust-constr",
        )
        np.testing.assert_allclose(trust, slsqp, atol=1e-3)

    def test_clarabel_runs_on_one_thread(self) -> None:
        """Both cvxpy cascades pin CLARABEL to one thread, so large problems give
        the same weights on every host."""
        import cvxpy as cp

        from ..components._solvers import _solve_mspe_cvxpy, _solve_mspe_cvxpy_path

        original = cp.Problem.solve
        calls: list[dict[str, Any]] = []

        def solve(problem: cp.Problem, *args: Any, **kwargs: Any) -> Any:
            calls.append(kwargs)
            return original(problem, *args, **kwargs)

        with patch.object(cp.Problem, "solve", solve):
            _solve_mspe_cvxpy(y=self.y, X=self.X, regularization_parameter=0.1)
            _solve_mspe_cvxpy_path(y=self.y, X=self.X, regularization_parameters=[0.1])

        clarabel = [call for call in calls if call.get("solver") == "CLARABEL"]
        self.assertEqual(len(clarabel), 2)
        self.assertTrue(all(call["max_threads"] == 1 for call in clarabel))

    def test_osqp_fallback_uses_a_fixed_rho_interval(self) -> None:
        """Both cvxpy cascades fall back to OSQP with the fixed rho schedule
        that makes the fallback reproducible."""
        import cvxpy as cp

        from ..components._solvers import _solve_mspe_cvxpy, _solve_mspe_cvxpy_path

        original = cp.Problem.solve
        calls: list[dict[str, Any]] = []

        def solve(problem: cp.Problem, *args: Any, **kwargs: Any) -> Any:
            calls.append(kwargs)
            if kwargs.get("solver") == "CLARABEL":
                raise cp.error.SolverError("forced")
            return original(problem, *args, **kwargs)

        with patch.object(cp.Problem, "solve", solve):
            single = _solve_mspe_cvxpy(y=self.y, X=self.X, regularization_parameter=0.1)
            path = _solve_mspe_cvxpy_path(
                y=self.y, X=self.X, regularization_parameters=[0.1]
            )[0]

        osqp = [call for call in calls if call.get("solver") == "OSQP"]
        self.assertEqual(len(osqp), 2)
        self.assertTrue(all(call["adaptive_rho_interval"] == 25 for call in osqp))
        for weights in (single, path):
            self.assertAlmostEqual(float(weights[1:].sum()), 1.0, places=3)

    def test_format_weights_series_intercept_first(self) -> None:
        """`_format_weights_series` prepends `INTERCEPT` to the index when
        `fit_intercept=True`. With `fit_intercept=False` it just uses
        `columns` verbatim."""
        from ..components._solvers import _format_weights_series

        raw_with = np.array([1.5, 0.4, 0.3, 0.3])
        series_with = _format_weights_series(
            raw=raw_with, columns=["a", "b", "c"], fit_intercept=True
        )
        self.assertEqual(list(series_with.index), [INTERCEPT, "a", "b", "c"])
        np.testing.assert_array_equal(series_with.values, raw_with)

        raw_without = np.array([0.4, 0.3, 0.3])
        series_without = _format_weights_series(
            raw=raw_without, columns=["a", "b", "c"], fit_intercept=False
        )
        self.assertEqual(list(series_without.index), ["a", "b", "c"])
        np.testing.assert_array_equal(series_without.values, raw_without)

    def test_print_weights_donor_branch(self) -> None:
        """`weight_type="Donor"` strips the `x_` prefix and labels the table
        `Donor units`."""
        from ..components._solvers import _print_weights

        weights = np.array([0.5, 0.3, 0.2])
        columns = ["x_A", "x_B", "x_C"]
        buf = io.StringIO()
        with redirect_stdout(buf):
            _print_weights(
                weights=weights, columns=columns, weight_type="Donor", decimals=4
            )
        rendered = buf.getvalue()
        self.assertIn("Donor units", rendered)
        # x_ prefix stripped in the output
        self.assertIn(" A", rendered)
        self.assertNotIn("x_A", rendered)

    def test_print_weights_time_branch(self) -> None:
        """`weight_type="Time"` keeps the column labels as-is (no `x_` strip)
        and labels the table `Time periods`."""
        from ..components._solvers import _print_weights

        weights = np.array([0.6, 0.4])
        columns = [pd.Timestamp("2024-01-01"), pd.Timestamp("2024-01-02")]
        buf = io.StringIO()
        with redirect_stdout(buf):
            _print_weights(
                weights=weights,
                columns=columns,
                weight_type="Time",
                decimals=4,
            )
        self.assertIn("Time periods", buf.getvalue())

    def test_print_weights_filters_below_threshold(self) -> None:
        """Weights with `|w| < 10 ** -decimals` are dropped before printing."""
        from ..components._solvers import _print_weights

        weights = np.array([0.5, 1e-9, 0.5])
        columns = ["x_A", "x_B", "x_C"]
        buf = io.StringIO()
        with redirect_stdout(buf):
            _print_weights(
                weights=weights, columns=columns, weight_type="Donor", decimals=4
            )
        # Header should say "(2)": the third weight is below threshold.
        self.assertIn("(2)", buf.getvalue())

    def test_print_weights_full_table_stdout_is_exact(self) -> None:
        """Golden-byte characterization of the full table. Substring
        assertions cannot prove byte identity; this can."""
        from ..components._solvers import _print_weights

        buf = io.StringIO()
        with redirect_stdout(buf):
            _print_weights(
                weights=np.array([0.5, 0.3, 0.2]),
                columns=["x_A", "x_B", "x_C"],
                weight_type="Donor",
                decimals=4,
            )
        # The leading space on the header row is `print`'s argument separator.
        expected = (
            "\nDonor units (3) with absolute donor weight >= 1e-4: \n"
            " unit  weight\n"
            "   A     0.5\n"
            "   B     0.3\n"
            "   C     0.2\n"
        )
        self.maxDiff = None
        self.assertEqual(buf.getvalue(), expected)

    def _summary_stdout(
        self,
        weights: np.ndarray,
        columns: list[Any],
        weight_type: Literal["Donor", "Time"] = "Donor",
        decimals: int = 4,
    ) -> str:
        from ..components._solvers import _print_weights_summary

        buf = io.StringIO()
        with redirect_stdout(buf):
            _print_weights_summary(
                weights=weights,
                weight_type=weight_type,
                columns=columns,
                decimals=decimals,
            )
        return buf.getvalue()

    def test_print_weights_summary_donor_wording(self) -> None:
        """The count line reuses the table's threshold text."""
        rendered = self._summary_stdout(np.array([0.5, 0.3]), ["x_A", "x_B"])
        self.assertEqual(
            rendered, "\nThere are 2 donor units with absolute donor weight >= 1e-4.\n"
        )

    def test_print_weights_summary_time_wording(self) -> None:
        """`weight_type="Time"` switches both the noun and the threshold word."""
        rendered = self._summary_stdout(
            np.array([0.6, 0.4]),
            [pd.Timestamp("2024-01-01"), pd.Timestamp("2024-01-02")],
            weight_type="Time",
        )
        self.assertEqual(
            rendered, "\nThere are 2 time periods with absolute time weight >= 1e-4.\n"
        )

    def test_print_weights_summary_is_singular_at_one(self) -> None:
        """One surviving weight reads "There is 1 donor unit"."""
        rendered = self._summary_stdout(np.array([1.0]), ["x_A"])
        self.assertEqual(
            rendered, "\nThere is 1 donor unit with absolute donor weight >= 1e-4.\n"
        )

    def test_print_weights_summary_respects_threshold(self) -> None:
        """The cut applies to unrounded magnitudes and tracks `decimals`."""
        rendered = self._summary_stdout(np.array([0.5, 1e-9, -0.5]), ["a", "b", "c"])
        self.assertIn("There are 2 donor units", rendered)

        coarse = self._summary_stdout(
            np.array([0.5, 1e-9, -0.5]), ["a", "b", "c"], decimals=12
        )
        self.assertIn("There are 3 donor units", coarse)
        self.assertIn(">= 1e-12.", coarse)

    def test_solve_elastic_net_direct_returns_expected_shape(self) -> None:
        """`_solve_elastic_net` returns a length-`X.shape[1]` ndarray when
        `fit_intercept=False`, and `X.shape[1] + 1` when `fit_intercept=True`
        (full-CV default and lasso mode `l1_ratio=1.0`)."""
        from ..components._solvers import _solve_elastic_net

        no_intercept = _solve_elastic_net(y=self.y, X=self.X, fit_intercept=False)
        self.assertEqual(no_intercept.shape, (self.X.shape[1],))

        with_intercept = _solve_elastic_net(y=self.y, X=self.X, fit_intercept=True)
        self.assertEqual(with_intercept.shape, (self.X.shape[1] + 1,))

        # Lasso mode is just `l1_ratio=1.0`.
        lasso_like = _solve_elastic_net(
            y=self.y, X=self.X, l1_ratio=1.0, fit_intercept=True
        )
        self.assertEqual(lasso_like.shape, (self.X.shape[1] + 1,))

    def test_solve_elastic_net_ridge_mode_routes_to_ridge(self) -> None:
        """`l1_ratio=0` routes to sklearn `Ridge` (not `ElasticNet(l1_ratio=0)`,
        which sklearn warns against)."""
        from unittest.mock import patch

        from ..components import _solvers

        with patch.object(_solvers, "Ridge", wraps=_solvers.Ridge) as ridge:
            w = _solvers._solve_elastic_net(
                y=self.y, X=self.X, alpha=1.0, l1_ratio=0.0, fit_intercept=True
            )
        self.assertTrue(ridge.called)
        self.assertEqual(w.shape, (self.X.shape[1] + 1,))

    def test_solve_elastic_net_both_penalties_skip_cv(self) -> None:
        """When both `alpha` and `l1_ratio` are given, no CV runs: `KFold`
        must not be constructed."""
        from unittest.mock import patch

        from ..components import _solvers

        with patch.object(_solvers, "KFold") as kfold:
            _solvers._solve_elastic_net(
                y=self.y, X=self.X, alpha=0.1, l1_ratio=0.5, fit_intercept=True
            )
        kfold.assert_not_called()

    def test_solve_elastic_net_partial_cv_uses_kfold(self) -> None:
        """When only one penalty is given, CV runs over the other: `KFold`
        is constructed."""
        from unittest.mock import patch

        from sklearn.model_selection import KFold as _RealKFold

        from ..components import _solvers

        with patch.object(_solvers, "KFold", wraps=_RealKFold) as kfold:
            _solvers._solve_elastic_net(
                y=self.y, X=self.X, l1_ratio=0.5, fit_intercept=True
            )
        self.assertTrue(kfold.called)


class SolverErrorPathsTest(TestCase):
    """Defensive error paths in `_solve_mspe_cvxpy` and `_solve_mspe_scipy`
    that the main-fit suites don't reach because the synthetic panels in
    those tests are well-conditioned. Covers the per-solver ``last_solver_error``
    tracking + the SLSQP → trust-constr fallback. Mocks the solver call so the
    path triggers deterministically
    without needing an actually-infeasible panel."""

    def setUp(self) -> None:
        self.y, self.X = _make_pre_period(seed=11, n_donors=3, n_periods=10)

    def test_cvxpy_non_optimal_status_carries_into_error_message(self) -> None:
        """When every cvxpy solver returns a non-OPTIMAL status without
        raising, the all-fail ``RuntimeError`` must carry the most recent
        ``status`` in its ``last_solver_error`` slot. Without this tracking
        the message would read ``Optimization failed (last: status: None)``
        which is useless for debugging."""
        from unittest.mock import patch, PropertyMock

        import cvxpy as cp

        from ..components._solvers import _solve_mspe_cvxpy

        # `Problem.solve` runs (no exception) but never sets OPTIMAL; we
        # patch the read-only `status` property to return a non-OPTIMAL
        # sentinel on every access. The body of `solve` is a no-op.
        with (
            patch("cvxpy.Problem.solve", lambda self_problem, **_kw: None),
            patch(
                "cvxpy.Problem.status",
                new_callable=PropertyMock,
                return_value="infeasible",
            ),
        ):
            with self.assertRaisesRegex(
                NumericalError, r"OPTIMIZATION FAILED.*INFEASIBLE"
            ):
                _solve_mspe_cvxpy(
                    y=self.y,
                    X=self.X,
                    fit_intercept=True,
                    non_negative_weights=True,
                    sum_to_one_weights=True,
                    regularization_parameter=0.0,
                )
        # Sanity: cp is still usable post-patch.
        self.assertTrue(hasattr(cp, "Problem"))

    def test_cvxpy_solver_error_carries_into_error_message(self) -> None:
        """When a cvxpy solver raises ``SolverError``, the loop catches and
        continues. When all 3 raise, the ``RuntimeError`` carries the most
        recent solver name + exception message."""
        from unittest.mock import patch

        import cvxpy as cp

        from ..components._solvers import _solve_mspe_cvxpy

        def _raising_solve(self_problem: cp.Problem, **_kw: Any) -> None:
            raise cp.error.SolverError("simulated solver failure")

        with patch("cvxpy.Problem.solve", _raising_solve):
            with self.assertRaisesRegex(
                NumericalError, r"OPTIMIZATION FAILED.*SOLVERERROR"
            ):
                _solve_mspe_cvxpy(
                    y=self.y,
                    X=self.X,
                    fit_intercept=True,
                    non_negative_weights=True,
                    sum_to_one_weights=True,
                    regularization_parameter=0.0,
                )

    def test_a_solver_value_error_counts_as_that_solver_failing(self) -> None:
        """A NaN donor value makes SCS raise a bare `ValueError` ("ScsWork
        allocation error!") after CLARABEL and OSQP fail; every cvxpy cascade
        counts it as SCS failing and raises `NumericalError`."""
        from ..components._solvers import (
            _min_norm_among_ties,
            _solve_mspe_cvxpy,
            _solve_mspe_cvxpy_path,
        )

        X = self.X.copy()
        X.iloc[0, 0] = np.nan
        with self.assertRaisesRegex(NumericalError, "SCS RAISED VALUEERROR"):
            _solve_mspe_cvxpy(y=self.y, X=X)
        with self.assertRaisesRegex(NumericalError, "SCS RAISED VALUEERROR"):
            _solve_mspe_cvxpy_path(y=self.y, X=X, regularization_parameters=[0.1])

        # The tie-break's own problem, on a tied exact fit, with every solver
        # raising the same error.
        rng = np.random.default_rng(6)
        X_wide = pd.DataFrame(rng.normal(size=(4, 12)))
        start = rng.dirichlet(np.ones(12))

        def _raising_solve(self_problem: cp.Problem, **_kw: Any) -> None:
            raise ValueError("ScsWork allocation error!")

        with patch("cvxpy.Problem.solve", _raising_solve):
            with self.assertRaisesRegex(NumericalError, "SCS raised ValueError"):
                _min_norm_among_ties(
                    y=pd.Series(X_wide.to_numpy() @ start),
                    X=X_wide,
                    weights=start,
                    fit_intercept=False,
                )

    def test_scipy_both_solvers_fail_raises_runtime_error(self) -> None:
        """When SLSQP fails AND trust-constr also fails, the combined-failure
        ``RuntimeError`` fires with the user-facing remediation hint."""
        from unittest.mock import patch

        from ..components._solvers import _solve_mspe_scipy

        class _FakeResult:
            __slots__ = ("message", "status", "success", "x")

            def __init__(self, status: int, message: str = "fail") -> None:
                self.status = status
                self.success = False
                self.x = np.zeros(4)
                self.message = message

        def _fake_minimize(*_args: Any, **kwargs: Any) -> _FakeResult:
            # trust-constr's status 0 is its evaluation limit, not convergence.
            return _FakeResult(status=0 if kwargs["method"] == "trust-constr" else 9)

        with patch.object(
            components__solvers,
            "minimize",
            _fake_minimize,
        ):
            with self.assertRaisesRegex(
                NumericalError, r"BOTH SLSQP AND TRUST-CONSTR.*FAILED"
            ):
                _solve_mspe_scipy(
                    y=self.y,
                    X=self.X,
                    fit_intercept=True,
                    initial_scipy_solver="SLSQP",
                )

    def test_scipy_non_slsqp_initial_solver_no_fallback_raises(self) -> None:
        """When the initial solver is NOT SLSQP (e.g. ``trust-constr`` from
        the start), there's no fallback to attempt: a failed solve raises
        directly with the per-solver remediation hint. trust-constr's status 0
        is its evaluation limit, a failure."""
        from unittest.mock import patch

        from ..components._solvers import _solve_mspe_scipy

        class _FakeResult:
            __slots__ = ("message", "status", "success", "x")

            def __init__(self) -> None:
                self.status = 0
                self.success = False
                self.x = np.zeros(4)
                self.message = "The maximum number of function evaluations is exceeded."

        with patch.object(
            components__solvers,
            "minimize",
            return_value=_FakeResult(),
        ):
            with self.assertRaisesRegex(NumericalError, r"MSPE W/ TRUST-CONSTR FAILED"):
                _solve_mspe_scipy(
                    y=self.y,
                    X=self.X,
                    fit_intercept=True,
                    initial_scipy_solver="trust-constr",
                )

    def test_slsqp_failure_falls_back_to_a_converging_trust_constr(self) -> None:
        """A real trust-constr solve after a failed SLSQP is accepted and
        matches the SLSQP weights."""
        real_minimize = components__solvers.minimize

        def _slsqp_fails(*args: Any, **kwargs: Any) -> OptimizeResult:
            if kwargs["method"] == "SLSQP":
                return OptimizeResult(
                    x=kwargs["x0"],
                    status=9,
                    success=False,
                    message="Iteration limit reached",
                )
            return real_minimize(*args, **kwargs)

        reference, _ = components__solvers._solve_mspe_scipy(y=self.y, X=self.X)
        with (
            patch.object(components__solvers, "minimize", _slsqp_fails),
            self.assertWarnsRegex(SCMToolsWarning, "SLSQP did not converge"),
        ):
            weights, final_solver = components__solvers._solve_mspe_scipy(
                y=self.y, X=self.X
            )
        self.assertEqual(final_solver, "trust-constr")
        np.testing.assert_allclose(weights, reference, atol=1e-3)


class ScipyMatchesCvxpyTest(TestCase):
    def test_non_negative_weights_are_capped_at_one(self) -> None:
        """Without sum-to-one, scipy caps a non-negative weight at 1 as cvxpy
        does; the treated series here wants 2 on the first donor."""
        _, X = _make_pre_period(seed=42)
        kwargs: dict[str, Any] = {
            "y": 2.0 * X.iloc[:, 0],
            "X": X,
            "fit_intercept": False,
            "sum_to_one_weights": False,
        }
        scipy_w, _ = components__solvers._solve_mspe_scipy(**kwargs)
        cvxpy_w = components__solvers._solve_mspe_cvxpy(**kwargs)
        np.testing.assert_allclose(scipy_w, cvxpy_w, atol=1e-4)


class AugmentedAndRegularizedFallbacksTest(TestCase):
    """Defensive numeric fallbacks in `_solvers.py` that well-conditioned
    fixtures never reach: the regularized-scipy all-guesses-failed path and the
    augmented-SC ridge / lambda-grid fallbacks. Reached with crafted singular
    inputs and mocked `numpy.linalg` / `scipy.optimize.minimize`."""

    def setUp(self) -> None:
        self.y, self.X = _make_pre_period(seed=3, n_donors=3, n_periods=12)

    # --- _solve_mspe_regularized_scipy: all guesses fail ---------------------

    def test_regularized_scipy_all_guesses_failing_raises(self) -> None:
        """Every multistart guess failing leaves no result, so the all-failed
        `NumericalError` fires (covers the per-guess `last_failure_reason`
        assignment and the final raise)."""
        from ..components._solvers import _solve_mspe_regularized_scipy

        class _FailResult:
            status = 9
            success = False
            message = "Iteration limit reached"
            x = np.zeros(3)
            fun = 1.0

        with patch.object(
            components__solvers,
            "minimize",
            return_value=_FailResult(),
        ):
            with self.assertRaisesRegex(NumericalError, "FAILED TO CONVERGE"):
                _solve_mspe_regularized_scipy(
                    y=self.y, X=self.X, regularization_parameter=0.5
                )

    def test_regularized_scipy_all_guesses_raise_is_caught(self) -> None:
        """An exception from `minimize` is caught per-guess; once all guesses
        raise, the all-failed `RuntimeError` fires."""
        from ..components._solvers import _solve_mspe_regularized_scipy

        with patch.object(
            components__solvers,
            "minimize",
            side_effect=ValueError("boom"),
        ):
            with self.assertRaisesRegex(NumericalError, "FAILED TO CONVERGE"):
                _solve_mspe_regularized_scipy(
                    y=self.y, X=self.X, regularization_parameter=0.5
                )

    # --- _solve_ridge_augmentation -------------------------------------------

    def test_ridge_augmentation_non_finite_inputs_raise(self) -> None:
        from ..components._solvers import _solve_ridge_augmentation

        with self.assertRaisesRegex(
            NumericalError, "Non-finite values in ridge system"
        ):
            _solve_ridge_augmentation(
                np.array([np.inf, 1.0]), np.eye(2), np.array([0.0, 0.0]), lambda_=1.0
            )

    def test_ridge_augmentation_singular_solve_falls_back_to_lstsq(self) -> None:
        """A singular ridge system (`lambda_=0`, all-zero donor matrix) makes
        the direct solve raise, so the `lstsq` branch runs."""
        from ..components._solvers import _solve_ridge_augmentation

        result = _solve_ridge_augmentation(
            np.array([1.0, 2.0]), np.zeros((2, 2)), np.array([0.5, 0.5]), lambda_=0.0
        )
        self.assertEqual(result.shape, (2,))
        self.assertTrue(np.all(np.isfinite(result)))

    def test_ridge_path_matches_direct_solves_and_handles_svd_failure(self) -> None:
        from ..components import _solvers

        rng = np.random.default_rng(42)
        for rows, donors in ((35, 6), (8, 14)):
            X = rng.normal(size=(rows, donors))
            X[:, 0] = X[:, 1]
            y = rng.normal(size=rows)
            w = np.full(donors, 1 / donors)
            grid = np.geomspace(0.01, 100, 20)
            B = X - X.mean(axis=1, keepdims=True)
            expected = [
                (y - X @ w) @ np.linalg.solve(B @ B.T + lam * np.eye(rows), B)
                for lam in grid
            ]
            np.testing.assert_allclose(_solvers._ridge_path(y, X, w, grid), expected)
            with patch.object(np.linalg, "svd", side_effect=np.linalg.LinAlgError):
                np.testing.assert_allclose(
                    _solvers._ridge_path(y, X, w, grid), expected
                )

    def test_ridge_augmentation_non_finite_result_raises(self) -> None:
        """A non-finite ridge solution is rejected even when inputs were finite."""
        from ..components import _solvers

        with patch.object(_solvers.np.linalg, "solve", return_value=np.full(2, np.inf)):
            with self.assertRaisesRegex(
                NumericalError, "Non-finite values in ridge solution"
            ):
                _solvers._solve_ridge_augmentation(
                    np.array([1.0, 2.0]), np.eye(2), np.array([0.0, 0.0]), lambda_=1.0
                )

    def test_augmented_sc_equals_sc_plus_intercept_ridge(self) -> None:
        """At a fixed lambda the final weights are `W_sc` plus the weight form of
        a ridge with an explicit, unpenalized intercept column; the correction
        sums to zero and the final weights to one."""
        from ..components._solvers import _solve_augmented_sc, _solve_mspe_cvxpy

        rng = np.random.default_rng(5)
        n_pre, n_donors = 12, 6
        B = rng.normal(100.0, 10.0, (n_pre, n_donors)) + np.arange(n_pre)[:, None]
        A = B @ rng.dirichlet(np.ones(n_donors)) + rng.normal(5.0, 3.0, n_pre)
        y, X, lam = pd.Series(A), pd.DataFrame(B), 50.0
        w_sc = _solve_mspe_cvxpy(
            y=y,
            X=X,
            fit_intercept=False,
            non_negative_weights=True,
            sum_to_one_weights=True,
            regularization_parameter=0.0,
        )
        w = _solve_augmented_sc(y=y, X=X, lambda_=lam)
        design = np.column_stack([np.ones(n_donors), B.T])
        penalty = np.diag([0.0] + [np.sqrt(lam)] * n_pre)
        # (Z'Z + diag(0, lambda I))^-1 Z', one column per donor.
        hat_map = np.linalg.lstsq(
            np.vstack([design, penalty]),
            np.vstack([np.eye(n_donors), np.zeros((n_pre + 1, n_donors))]),
            rcond=None,
        )[0]
        contrast = np.concatenate([[1.0 - w_sc.sum()], A - B @ w_sc])
        np.testing.assert_allclose(w, w_sc + contrast @ hat_map, atol=1e-8)
        self.assertAlmostEqual(float((w - w_sc).sum()), 0.0, places=10)
        self.assertAlmostEqual(float(w.sum()), 1.0, places=8)

    # --- _generate_aug_lambdas -----------------------------------------------

    def test_generate_aug_lambdas_invalid_n_lambda_raises(self) -> None:
        from ..components._solvers import _generate_aug_lambdas

        with self.assertRaisesRegex(ValueError, "n_lambda"):
            _generate_aug_lambdas(self.X, n_lambda=0)

    def test_generate_aug_lambdas_svd_failure_uses_eigvalsh(self) -> None:
        from ..components import _solvers

        with patch.object(_solvers.np.linalg, "svd", side_effect=np.linalg.LinAlgError):
            lambdas = _solvers._generate_aug_lambdas(self.X, n_lambda=5)
        self.assertEqual(lambdas.shape, (5,))
        self.assertTrue(np.all(np.isfinite(lambdas)))

    def test_generate_aug_lambdas_svd_and_eig_failure_uses_frobenius(self) -> None:
        from ..components import _solvers

        with (
            patch.object(_solvers.np.linalg, "svd", side_effect=np.linalg.LinAlgError),
            patch.object(
                _solvers.np.linalg, "eigvalsh", side_effect=np.linalg.LinAlgError
            ),
        ):
            lambdas = _solvers._generate_aug_lambdas(self.X, n_lambda=5)
        self.assertEqual(lambdas.shape, (5,))
        self.assertTrue(np.all(np.isfinite(lambdas)))

    def test_generate_aug_lambdas_zero_matrix_floors_lambda_max(self) -> None:
        """An all-zero donor matrix collapses `lambda_max` to 0, exercising the
        non-positive fallback that floors it at 1.0."""
        from ..components._solvers import _generate_aug_lambdas

        lambdas = _generate_aug_lambdas(pd.DataFrame(np.zeros((4, 3))), n_lambda=5)
        self.assertEqual(lambdas.shape, (5,))
        self.assertTrue(np.all(lambdas > 0))

    def test_generate_aug_lambdas_round_off_centered_donors_floor_lambda_max(
        self,
    ) -> None:
        """Donors that differ only at round-off once centered would anchor the
        grid at round-off; it is floored at 1.0 like the all-zero case."""
        from ..components._solvers import _generate_aug_lambdas

        base = np.linspace(-2.0, 3.0, 6)
        X = pd.DataFrame(np.column_stack([base, base, base + 1e-15]))
        lambdas = _generate_aug_lambdas(X, n_lambda=5)
        self.assertEqual(float(lambdas[0]), 1.0)

    # --- _solve_augmented_sc CV branch ---------------------------------------

    def test_solve_augmented_sc_cv_selects_lambda(self) -> None:
        """`lambda_=None` triggers the lambda-grid + leave-one-period-out CV
        selection path."""
        from ..components._solvers import _solve_augmented_sc

        w = _solve_augmented_sc(y=self.y, X=self.X, lambda_=None, n_lambda=4)
        self.assertEqual(w.shape, (self.X.shape[1],))
        self.assertTrue(np.all(np.isfinite(w)))

    def test_cv_demean_folds_keeps_holdout_out_of_unit_means(self) -> None:
        """With at least as many donors as pre-periods, full-sample demeaning
        makes each held-out row minus the sum of the training rows, so a
        near-interpolating ridge scores it perfectly and CV picks the grid
        floor. Demeaning on each fold's training rows does not."""
        from ..components._solvers import (
            _cross_validate_aug_lambda,
            _generate_aug_lambdas,
        )

        rng = np.random.default_rng(0)
        n_pre, n_donors = 10, 15
        X = pd.DataFrame(rng.normal(100.0, 10.0, (n_pre, n_donors)))
        y = pd.Series(X.iloc[:, :3].mean(axis=1) + rng.normal(0.0, 5.0, n_pre))
        y, X = y - y.mean(), X - X.mean()
        lambdas = _generate_aug_lambdas(X)

        def select(demean_folds: bool) -> float:
            return _cross_validate_aug_lambda(
                y, X, lambdas, True, True, 1, demean_folds=demean_folds
            )

        self.assertEqual(select(False), lambdas.min())
        self.assertGreater(select(True), lambdas.min())


class FlatTimeWeightProblemTest(TestCase):
    def test_flat_problem_gets_simplex_weights(self) -> None:
        """Ten donors over 90 random-walk pre-periods with a tiny ridge, SDID's
        time-weight shape: simplex weights, whichever attempt reaches `OPTIMAL`."""
        from ..components._solvers import _solve_mspe_cvxpy

        rng = np.random.default_rng(376)
        base = np.cumsum(rng.normal(0, 10, (10, 90)), axis=1) + rng.normal(
            0, 50, (10, 1)
        )
        y = pd.Series(base[:, -10:].mean(axis=1) + rng.normal(0, 5, 10))
        w = _solve_mspe_cvxpy(
            y=y, X=pd.DataFrame(base), regularization_parameter=1.5e-8
        )
        # The solvers' 1e-9 feasibility tolerance is relative to their scaled
        # problem, so the weights can miss the simplex by slightly more than 1e-9;
        # 1e-6 still rejects any weights that are not a simplex.
        self.assertLess(abs(float(w[1:].sum()) - 1.0), 1e-6)
        self.assertGreaterEqual(float(w[1:].min()), -1e-6)

    def test_unregularized_clarabel_runs_after_every_other_attempt_fails(
        self,
    ) -> None:
        """The fourth attempt is CLARABEL at the repo tolerances without static
        regularization, and its `OPTIMAL` weights are returned."""
        from ..components._solvers import (
            _solve_mspe_cvxpy,
            final_solver,
            start_weight_record,
        )

        y, X = _make_pre_period(seed=11, n_donors=3, n_periods=10)
        original = cp.Problem.solve
        calls: list[dict[str, Any]] = []
        solved: list[np.ndarray] = []

        def solve(problem: cp.Problem, *args: Any, **kwargs: Any) -> Any:
            calls.append(kwargs)
            if len(calls) < 4:
                raise cp.error.SolverError("forced")
            result = original(problem, *args, **kwargs)
            if problem.status == cp.OPTIMAL:
                solved.append(np.array(problem.variables()[0].value))
            return result

        start_weight_record()
        with patch.object(cp.Problem, "solve", solve):
            w = _solve_mspe_cvxpy(y=y, X=X, regularization_parameter=0.1)

        self.assertEqual(
            [call["solver"] for call in calls], ["CLARABEL", "OSQP", "SCS", "CLARABEL"]
        )
        self.assertEqual(
            calls[3],
            {
                "verbose": False,
                "solver": "CLARABEL",
                "tol_gap_abs": 1e-9,
                "tol_gap_rel": 1e-9,
                "tol_feas": 1e-9,
                "max_threads": 1,
                "static_regularization_enable": False,
            },
        )
        self.assertEqual(len(solved), 1)
        np.testing.assert_array_equal(w, solved[0])
        self.assertEqual(final_solver(), "CLARABEL_UNREGULARIZED")

    def test_every_attempt_failing_raises_naming_each_attempt(self) -> None:
        """When all four attempts fail, `NumericalError` names each one."""
        from ..components._solvers import _solve_mspe_cvxpy

        y, X = _make_pre_period(seed=11, n_donors=3, n_periods=10)

        def solve(problem: cp.Problem, *args: Any, **kwargs: Any) -> Any:
            raise cp.error.SolverError("forced")

        with patch.object(cp.Problem, "solve", solve):
            with self.assertRaises(NumericalError) as raised:
                _solve_mspe_cvxpy(y=y, X=X, regularization_parameter=0.1)
        for attempt in ("CLARABEL", "OSQP", "SCS", "CLARABEL_UNREGULARIZED"):
            self.assertIn(
                f"{attempt} RAISED SOLVERERROR: FORCED", str(raised.exception)
            )


class ASCHoldoutTest(TestCase):
    def test_anchor_restores_missing_donors_and_declines_ties(self) -> None:
        X = np.eye(5)
        y = np.array([0.4, 0.6, -1.0, 0.2, -0.1])
        support = np.array([False, False, True, False, False])
        actual = components__solvers._asc_anchor(y, X, support)
        self.assertIsNotNone(actual)
        np.testing.assert_allclose(actual, [1 / 3, 8 / 15, 0, 2 / 15, 0], atol=1e-12)
        X[:, 1] = X[:, 0]
        self.assertIsNone(components__solvers._asc_anchor(y, X, support))

    def test_penalty_matches_general_solver_on_stacked_panels(self) -> None:
        rng = np.random.default_rng(21)
        X = pd.DataFrame(rng.normal(size=(32, 6)))
        y = pd.Series(rng.normal(size=32))
        grid = components__solvers._generate_aug_lambdas(X)
        for demean in (True, False):
            for length in (1, 3):
                select = partial(
                    components__solvers._cross_validate_aug_lambda,
                    y,
                    X,
                    grid,
                    non_negative_weights=True,
                    min_1se=False,
                    holdout_len=length,
                    demean_folds=demean,
                    n_outcome_rows=28,
                    min_norm_ties=True,
                )
                selected = select()
                with patch.object(
                    components__solvers, "_asc_anchor", return_value=None
                ):
                    reference = select()
                self.assertEqual(selected, reference)


class ConstraintTemplateTest(TestCase):
    def test_solver_updates_do_not_leak_into_the_next_fit(self) -> None:
        rng = np.random.default_rng(20)
        for intercept, ridge, tie in [
            (True, 0, True),
            (True, 4, False),
            (False, 0, False),
            (True, 0, False),
        ]:
            for draw in range(3):
                block = rng.integers(-2, 3, size=(9, 4 + int(intercept))).astype(float)
                expected = components__solvers._constraint_matrix(
                    block, intercept, ridge, tie
                )
                actual = components__solvers._constraints(
                    block, intercept, ridge, tie=tie
                )
                with self.subTest(intercept=intercept, ridge=ridge, tie=tie, draw=draw):
                    np.testing.assert_array_equal(actual.toarray(), expected.toarray())
                    self.assertEqual(actual.nnz, expected.nnz)
                actual.data[:] = 99
