# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Solver primitives used by `BaseWeightsEstimator` subclasses.

Three MSPE solver primitives:
- `_solve_mspe_cvxpy`: the vanilla SC and L2-penalized SDID formulations
  (`regularization_parameter=0` selects vanilla; >0 adds the L2 penalty).
- `_solve_mspe_scipy`: SC-style single-shot SLSQP with trust-constr
  fallback. Unregularized only.
- `_solve_mspe_regularized_scipy`: SDID-style multi-start SLSQP with
  post-hoc intercept re-tune.

`_min_norm_among_ties` takes an exact-fit solution from any of them and returns
the minimum-norm weights among the exact fits.

`MSPEWeightEstimator` in `weights.py` dispatches to the right primitive
based on `regularization_parameter` and `optimization_library`."""

import re
from contextvars import ContextVar
from functools import lru_cache
from typing import Any, List, Literal, Sequence, Tuple

import numpy as np
import pandas as pd
from scipy import sparse
from scipy.optimize import minimize
from sklearn.linear_model import ElasticNet, Ridge
from sklearn.model_selection import KFold

from ..exceptions import NumericalError
from ..utils.constants import COL_UNIT, COL_WEIGHT, EPSILON, INTERCEPT
from ..utils.crossvalidation import CrossValidationResult, HoldoutSplitter
from ..utils.main import vprint, warn_caller
from ..utils.sc_objectives import (
    calculate_errors,
    compute_mspe,
    compute_mspe_for_intercept,
    compute_mspe_for_intercept_jac,
    compute_mspe_jac,
    compute_mspe_jac_sum_to_one,
    compute_mspe_jac_w_regularization,
    compute_mspe_sum_to_one,
    compute_mspe_w_regularization,
)

# The solver behind the main fit's weights and whether it fell back (left CLARABEL in
# cvxpy's cascade, or refit SLSQP with trust-constr); a later solve in the same main
# fit keeps an earlier fallback. The main fit calls `start_weight_record` right before
# it solves, so cross-validation and backdating solves before it do not count, and
# reads `final_solver` right after.
_FINAL_SOLVER: ContextVar[tuple[str, bool] | None] = ContextVar(
    "final_solver", default=None
)


def start_weight_record() -> None:
    """Clears the weight-solver record at the start of a fit."""
    _FINAL_SOLVER.set(None)


def final_solver() -> str | None:
    """The solver that produced the fit's weights since `start_weight_record`, or
    None when no weights were solved."""
    record = _FINAL_SOLVER.get()
    return None if record is None else record[0]


def _record_solver(solver: str, fell_back: bool) -> None:
    record = _FINAL_SOLVER.get()
    if record is None or not record[1]:
        _FINAL_SOLVER.set((solver, fell_back))


# CLARABEL's default 1e-8 gap and feasibility tolerances stop a weakly
# penalized weight problem at a point that moves with the outcome's scale by
# about 3e-7 of the ATT; 1e-9 holds it under 1e-8 (of 1e-8, 1e-9 and 1e-14 tried).
# On large problems CLARABEL factors with faer's parallel supernodal LDL, whose
# digits depend on the thread count; one thread gives the same weights on every host.
# OSQP's default automatic rho schedule let identical fallback solves stop at
# different iterations; a fixed interval makes the fallback reproducible.
_SOLVER_OPTIONS: dict[str, dict[str, float]] = {
    "CLARABEL": {
        "tol_gap_abs": 1e-9,
        "tol_gap_rel": 1e-9,
        "tol_feas": 1e-9,
        "max_threads": 1,
    },
    "OSQP": {"adaptive_rho_interval": 25},
}

# The last attempt: CLARABEL at the same tolerances without its static
# regularization of the KKT system. On a nearly flat weight problem, such as SDID's
# time weights over many more pre-periods than donors with a tiny ridge, that
# regularization stops CLARABEL short of the tolerances: it returns
# OPTIMAL_INACCURATE, and OSQP and SCS end inaccurate too. Without it CLARABEL
# reaches OPTIMAL there, at the weights it also reaches with equilibration off
# instead. It runs only after every other attempt fails, so no solve that
# succeeds earlier changes.
_CLARABEL_UNREGULARIZED = "CLARABEL_UNREGULARIZED"
_CVXPY_ATTEMPTS: tuple[str, ...] = ("CLARABEL", "OSQP", "SCS", _CLARABEL_UNREGULARIZED)


def _attempt_settings(attempt: str) -> tuple[str, dict[str, Any]]:
    """The cvxpy solver and settings for one entry of `_CVXPY_ATTEMPTS`."""
    if attempt == _CLARABEL_UNREGULARIZED:
        return "CLARABEL", {
            **_SOLVER_OPTIONS["CLARABEL"],
            "static_regularization_enable": False,
        }
    return attempt, _SOLVER_OPTIONS.get(attempt, {})


# Only trust-constr reads these; SLSQP ignores them with an `OptimizeWarning`.
_TRUST_CONSTR_ONLY_OPTIONS: frozenset[str] = frozenset({"gtol", "barrier_tol", "xtol"})


def _scipy_options(method: str, options: dict[str, Any]) -> dict[str, Any]:
    if method == "trust-constr":
        return options
    return {k: v for k, v in options.items() if k not in _TRUST_CONSTR_ONLY_OPTIONS}


# ---------------------------------------------------------------------------
# Unregularized MSPE: SC-style (single-shot SLSQP with trust-constr fallback)
# ---------------------------------------------------------------------------


def _solve_mspe_scipy(
    y: pd.Series,
    X: pd.DataFrame,
    fit_intercept: bool = True,
    non_negative_weights: bool = True,
    sum_to_one_weights: bool = True,
    initial_scipy_solver: str = "SLSQP",
) -> Tuple[np.ndarray, str]:
    """SLSQP MSPE solver with `trust-constr` fallback. Returns
    `(weights, final_solver)`."""

    W_length = X.shape[1]
    if W_length == 0:
        raise ValueError("X must have at least one donor column; got an empty frame.")
    w0 = np.full(
        shape=((W_length - 1) if sum_to_one_weights else W_length)
        + (1 if fit_intercept else 0),
        fill_value=1 / W_length,
    )
    if fit_intercept:
        w0[0] = np.mean(y)

    # With sum-to-one the last donor's weight is `1 - sum(free)`, so its sign
    # constraint becomes the cap and the inequality below.
    simplex = sum_to_one_weights and non_negative_weights
    # Non-negative weights are capped at 1, as in `_solve_mspe_cvxpy`.
    bounds = [(0, 1) if non_negative_weights else (-np.inf, np.inf)] * (
        (W_length - 1) if sum_to_one_weights else W_length
    )
    if fit_intercept:
        bounds = [(-np.inf, np.inf)] + bounds

    constraints = []
    if simplex:
        constraints.append(
            {
                "type": "ineq",
                "fun": lambda x: 1.0 - x[1:].sum() if fit_intercept else 1.0 - x.sum(),
            }
        )
    final_scipy_solver = initial_scipy_solver
    options = {
        "maxiter": 10000,
        "gtol": 1e-7,
        "barrier_tol": 1e-5,
        "xtol": 1e-5,
        "disp": False,
    }

    # The analytic jacobians use ndarray-only slicing (`X[:, :-1]`), so pass
    # arrays.
    args = (y.to_numpy(), X.to_numpy(), fit_intercept)
    fun = compute_mspe_sum_to_one if sum_to_one_weights else compute_mspe
    jac = compute_mspe_jac_sum_to_one if sum_to_one_weights else compute_mspe_jac

    results = minimize(
        fun=fun,
        x0=w0,
        args=args,
        bounds=bounds,
        constraints=constraints,
        method=initial_scipy_solver,
        jac=jac,
        options=_scipy_options(initial_scipy_solver, options),
    )
    # `success`, not `status`: trust-constr converges with status 1 or 2 and
    # gives up with 0, the reverse of SLSQP.
    if not results.success:
        if initial_scipy_solver == "SLSQP":
            warn_caller(
                f"SLSQP did not converge ({results.message}); refitting the "
                "donor weights with trust-constr."
            )
            vprint(
                f"SLSQP solver failed: {results.message}. Switching to trust-constr.".upper()
            )
            final_scipy_solver = "trust-constr"
            results = minimize(
                fun=fun,
                x0=w0,
                args=args,
                bounds=bounds,
                constraints=constraints,
                method="trust-constr",
                jac=jac,
                options=options,
            )
            if results.success:
                vprint("trust-constr solver succeeded.".upper())
            else:
                raise NumericalError(
                    "Both SLSQP and trust-constr methods failed to converge. Consider setting optimization_library = 'cvxpy', try normalizing your data or try a regression-based sc instead.".upper()
                )
        else:
            raise NumericalError(
                f"""MSPE w/ {initial_scipy_solver} failed to converge: {results.message} Consider setting optimization_library = 'cvxpy', try normalizing your data or try a regression-based sc instead.""".upper()
            )

    free = results.x[1:] if fit_intercept else results.x
    donor_w = np.append(free, 1 - np.sum(free)) if sum_to_one_weights else free
    if not fit_intercept:
        _record_solver(final_scipy_solver, final_scipy_solver != initial_scipy_solver)
        return donor_w, final_scipy_solver
    intercept = np.mean(y - X.dot(donor_w))
    _record_solver(final_scipy_solver, final_scipy_solver != initial_scipy_solver)
    return np.append(intercept, donor_w), final_scipy_solver


def _import_clarabel() -> Any:
    """The `clarabel` module, typed `Any`: its compiled classes have no stubs."""
    import clarabel

    return clarabel


def _clarabel_settings(clarabel: Any) -> Any:
    settings = clarabel.DefaultSettings()
    settings.verbose = False
    for name, value in _SOLVER_OPTIONS["CLARABEL"].items():
        setattr(settings, name, value)
    return settings


def _constraint_matrix(
    block: np.ndarray, intercept: bool, ridge: int, tie: bool
) -> sparse.csc_matrix:
    """Assemble the sparse constraints for a simplex fit or its tie-break."""
    m, width = block.shape
    n = width - int(intercept)
    selector = sparse.eye(n, width, k=int(intercept), format="csc")
    if tie:
        return sparse.bmat(
            [
                [-sparse.eye(n), selector],
                [None, sparse.csc_matrix(block)],
                [None, -selector],
            ],
            format="csc",
        )

    rows = [sparse.csc_matrix(block)]
    if ridge:
        rows.append(selector)
    rows.extend([sparse.csc_matrix(selector.sum(axis=0)), -selector, selector])
    residuals = m + ridge
    return sparse.hstack(
        [-sparse.eye(residuals + 1 + 2 * n, residuals), sparse.vstack(rows)],
        format="csc",
    )


_MAX_CACHED_DESIGN_ENTRIES = 16_384


@lru_cache(maxsize=32)
def _constraint_template(
    m: int, width: int, intercept: bool, ridge: int, tie: bool
) -> tuple[sparse.csc_matrix, np.ndarray]:
    """Cache only the structure. No panel values or solver state are shared."""
    # A distinct marker locates the dense design block among the 0/+1/-1
    # coefficients. CSC stores its entries in column-major order.
    marker = 2.0
    block = np.full((m, width), marker)
    template = _constraint_matrix(block, intercept, ridge, tie)
    template.sort_indices()
    return template, np.flatnonzero(template.data == marker)


def _constraints(
    block: np.ndarray, intercept: bool, ridge: int, *, tie: bool
) -> sparse.csc_matrix:
    # Limit retained memory and preserve sparsity for large panels.
    if block.size > _MAX_CACHED_DESIGN_ENTRIES:
        return _constraint_matrix(block, intercept, ridge, tie)
    template, slots = _constraint_template(*block.shape, intercept, ridge, tie)
    constraints = template.copy()
    constraints.data[slots] = block.ravel(order="F")
    constraints.eliminate_zeros()
    return constraints


def _quadratic_diagonal(values: np.ndarray, unpenalized: int) -> sparse.csc_matrix:
    """CSC diagonal with trailing zero columns for unpenalized variables."""
    size = len(values) + unpenalized
    indices = np.arange(len(values), dtype=np.int32)
    indptr = np.minimum(np.arange(size + 1, dtype=np.int32), len(values))
    return sparse.csc_matrix((values, indices, indptr), shape=(size, size))


def _direct_simplex(
    y: np.ndarray,
    X: np.ndarray,
    *,
    intercept: bool,
    penalty: float = 0.0,
    path: Sequence[float] | None = None,
) -> list[np.ndarray] | None:
    """Solve repeated simplex fits with CLARABEL, declining on solver failure.

    Preserve CVXPY's residual form instead of forming X.T @ X, especially
    for nearly unregularized time weights. Variables are residuals, optional
    ridge residuals, then the intercept (if any) and weights. For a grid,
    only the diagonal mapping weights to ridge residuals changes.
    """
    try:
        clarabel = _import_clarabel()
    except ImportError:
        return None

    m, n = X.shape
    design = np.column_stack((np.ones(m), X)) if intercept else X
    width = design.shape[1]
    ridge = n if path is not None or penalty > 0 else 0
    constraints = _constraints(-design, intercept, ridge, tie=False)
    rhs = np.concatenate((-y, np.zeros(ridge), [1.0], np.zeros(n), np.ones(n)))
    diagonal = np.concatenate(
        (
            np.full(m, 2.0),
            np.full(ridge, 2.0 if path is not None else 2 * penalty),
        )
    )
    P = _quadratic_diagonal(diagonal, width)
    q = np.zeros(len(diagonal) + width)
    cones = [clarabel.ZeroConeT(m + ridge + 1), clarabel.NonnegativeConeT(2 * n)]
    settings = _clarabel_settings(clarabel)
    results = []
    ridge_rows = (constraints.indices >= m) & (constraints.indices < m + ridge)
    # Only update weight columns. The residual coefficients stay at -1.
    ridge_rows[: constraints.indptr[m + ridge]] = False
    for strength in path if path is not None else (1.0,):
        if path is not None:
            constraints.data[ridge_rows] = np.sqrt(strength)
        try:
            solver = clarabel.DefaultSolver(P, q, constraints, rhs, cones, settings)
            solution = solver.solve()
        except (ValueError, RuntimeError):
            return None
        if solution.status != clarabel.SolverStatus.Solved:
            return None
        weights = np.asarray(solution.x[-width:])
        if not np.isfinite(weights).all():
            return None
        results.append(weights)
    _record_solver("CLARABEL", False)
    return results


def _solve_mspe_cvxpy(
    y: pd.Series,
    X: pd.DataFrame,
    fit_intercept: bool = True,
    non_negative_weights: bool = True,
    sum_to_one_weights: bool = True,
    regularization_parameter: float = 0.0,
    verbose: bool = False,
) -> np.ndarray:
    """CVXPY MSPE solver, parametrized over the vanilla SC and L2-penalized
    SDID formulations.

    `regularization_parameter=0` (default) → vanilla SC objective; >0 → adds
    `reg * ||w_non_intercept||^2` to the objective. The penalty is applied to
    the same indices the constraints act on (intercept excluded when
    `fit_intercept=True`).

    Iterates `_CVXPY_ATTEMPTS`: CLARABEL, OSQP, SCS, then CLARABEL without static
    regularization. CLARABEL is interior-point and deterministic; each later attempt
    runs only when every earlier one is not `OPTIMAL`. They take their settings
    from `_SOLVER_OPTIONS`.

    SDID calls it with `(fit_intercept=True, non_negative_weights=True,
    sum_to_one_weights=True, regularization_parameter>0)`."""

    if (
        not fit_intercept
        and non_negative_weights
        and sum_to_one_weights
        and not verbose
    ):
        direct = _direct_simplex(
            y.to_numpy(),
            X.to_numpy(),
            intercept=False,
            penalty=regularization_parameter,
        )
        if direct is not None:
            return direct[0]

    import cvxpy as cp

    if fit_intercept:
        # pyrefly: ignore [bad-argument-type]
        X_augmented = np.hstack((np.ones((X.shape[0], 1)), X))
    else:
        X_augmented = np.asarray(X)
    w_length = X_augmented.shape[1]

    w = cp.Variable(w_length)
    # The same slice that's constrained is the slice the L2 penalty acts on;
    # the intercept is left unconstrained and unpenalized.
    weights_to_constrain = w[1:] if fit_intercept else w

    obj = cp.sum_squares(y.values - X_augmented @ w)
    if regularization_parameter > 0:
        obj = obj + regularization_parameter * cp.sum_squares(weights_to_constrain)
    objective = cp.Minimize(obj)

    constraints = []
    if non_negative_weights:
        constraints.extend([0 <= weights_to_constrain, weights_to_constrain <= 1])
    if sum_to_one_weights:
        constraints.append(cp.sum(weights_to_constrain) == 1)

    problem = cp.Problem(objective, constraints)

    # Kept across attempts so the error can report a failure even when every
    # solver raised before setting `problem.status`.
    failures: list[str] = []
    for attempt in _CVXPY_ATTEMPTS:
        solver, settings = _attempt_settings(attempt)
        try:
            problem.solve(verbose=verbose, solver=solver, **settings)
        # A backend can fail with a bare `ValueError`, e.g. SCS's "ScsWork
        # allocation error!" on a NaN donor value.
        except (cp.error.SolverError, ValueError) as e:
            failures.append(f"{attempt} raised {type(e).__name__}: {e}")
            continue
        if problem.status == cp.OPTIMAL:
            _record_solver(attempt, attempt != "CLARABEL")
            return np.array(w.value)
        failures.append(f"{attempt} returned status {problem.status}")
    raise NumericalError(
        f"""Optimization failed ({"; ".join(failures)}). Consider setting optimization_library = 'scipy', try normalizing your data or try a regression-based sc instead.""".upper()
    )


# A fit whose residual sum of squares is at most this fraction of the total sum
# of squares counts as exact: solver round-off leaves exact fits many orders of
# magnitude below it, and inexact ones sit orders of magnitude above.
_EXACT_FIT_RTOL = 1e-6


def _is_exact_fit(y: np.ndarray, residual: np.ndarray) -> bool:
    """Whether a fit of `y` leaving `residual` is exact: its residual sum of
    squares is at most `_EXACT_FIT_RTOL` times the sum of squares of `y` around
    its mean."""
    spread = y - y.mean()
    return bool(residual @ residual <= _EXACT_FIT_RTOL * (spread @ spread))


def _direct_min_norm(rows: np.ndarray, weights: np.ndarray) -> np.ndarray | None:
    """CLARABEL form of the intercept-first tie-break for bootstrap draws.

    As in CVXPY, auxiliary variables copy just the non-intercept weights
    for the quadratic objective. Hold each independent fitted direction fixed.
    """
    clarabel = _import_clarabel()

    rank, width = rows.shape
    n = width - 1
    constraints = _constraints(rows, intercept=True, ridge=0, tie=True)
    rhs = np.concatenate((np.zeros(n), rows @ weights, np.zeros(n)))
    P = _quadratic_diagonal(np.full(n, 2.0), width)
    cones = [clarabel.ZeroConeT(n + rank), clarabel.NonnegativeConeT(n)]
    try:
        solution = clarabel.DefaultSolver(
            P,
            np.zeros(n + width),
            constraints,
            rhs,
            cones,
            _clarabel_settings(clarabel),
        ).solve()
    except (ValueError, RuntimeError):
        return None
    if solution.status != clarabel.SolverStatus.Solved:
        return None
    result = np.asarray(solution.x[-width:])
    return result if np.isfinite(result).all() else None


def _min_norm_among_ties(
    y: pd.Series | np.ndarray,
    X: pd.DataFrame | np.ndarray,
    weights: np.ndarray,
    fit_intercept: bool = True,
    *,
    direct: bool = False,
) -> np.ndarray:
    """The minimum-norm weights among the exact fits, when `weights` is one of
    several.

    `weights` is a non-negative, sum-to-one solution of the MSPE problem on
    `(y, X)`, intercept-first when `fit_intercept`. When it fits `y` exactly
    (`_EXACT_FIT_RTOL`) and the weights, and any intercept, can move without
    changing any fitted value or the weight sum (always when they outnumber the
    fitted values plus the sum), every such move that keeps the weights
    non-negative is another exact fit. This returns the one whose weights have
    the smallest Euclidean norm, with the fitted values held fixed; otherwise
    `weights` comes back unchanged.

    Raises:
        NumericalError: every solver fails."""
    import cvxpy as cp

    y_arr, X_arr = np.asarray(y, dtype=float), np.asarray(X, dtype=float)
    if fit_intercept:
        residual = y_arr - weights[0] - X_arr @ weights[1:]
    else:
        residual = y_arr - X_arr @ weights
    # Only exact fits are tie-broken; a tie at an inexact optimum (duplicated or
    # affinely dependent columns) keeps the solver's pick.
    if not _is_exact_fit(y_arr, residual):
        return weights
    n_rows, n_cols = X_arr.shape
    first = int(fit_intercept)
    # Rows: any intercept plus weighted columns for each fitted value, then the
    # sum.
    fit_and_sum = np.ones((n_rows + 1, n_cols + first))
    fit_and_sum[:n_rows, first:] = X_arr
    if fit_intercept:
        fit_and_sum[n_rows, 0] = 0.0
    _, singular, rows = np.linalg.svd(fit_and_sum, full_matrices=False)
    # numpy's matrix_rank cut (max(shape) * eps) can keep a round-off singular value,
    # whose direction then differs between BLAS builds; sqrt(eps) leaves a wide margin.
    tol = singular[0] * np.sqrt(np.finfo(float).eps)
    rank = int((singular > tol).sum())
    if rank == n_cols + first:
        return weights
    if direct and fit_intercept:
        result = _direct_min_norm(rows[:rank], weights)
        if result is not None:
            _record_solver("CLARABEL", False)
            return result
    w = cp.Variable(n_cols + first)
    problem = cp.Problem(
        cp.Minimize(cp.sum_squares(w[first:])),
        [rows[:rank] @ w == rows[:rank] @ weights, w[first:] >= 0],
    )
    failures: list[str] = []
    for attempt in _CVXPY_ATTEMPTS:
        solver, settings = _attempt_settings(attempt)
        try:
            problem.solve(solver=solver, **settings)
        except (cp.error.SolverError, ValueError) as e:
            failures.append(f"{attempt} raised {type(e).__name__}: {e}")
            continue
        if problem.status == cp.OPTIMAL:
            _record_solver(attempt, attempt != "CLARABEL")
            return np.array(w.value)
        failures.append(f"{attempt} returned status {problem.status}")
    raise NumericalError(f"Minimum-norm tie-break failed ({'; '.join(failures)}).")


def _solve_mspe_cvxpy_path(
    y: pd.Series,
    X: pd.DataFrame,
    regularization_parameters: Sequence[float],
    fit_intercept: bool = True,
    non_negative_weights: bool = True,
    sum_to_one_weights: bool = True,
    verbose: bool = False,
) -> list[np.ndarray]:
    """Solve the L2-penalized MSPE weight problem over a GRID of regularization
    strengths on a FIXED design. Simplex grids use the direct CLARABEL
    form first. Otherwise canonicalize the CVXPY problem only once.

    Equivalent to calling `_solve_mspe_cvxpy` per grid entry. The ridge
    coefficient enters through a `cp.Parameter` (`sqrt_lambda`,
    `sqrt_lambda**2 == reg`) in the DPP form
    `sum_squares(sqrt_lambda * weights_to_constrain)`, so cvxpy compiles the cone
    program once and re-maps only the parameter per point. Returns one
    intercept-first weight vector per grid point, in input order. Falls back to
    per-point solves if the problem is not DPP."""

    if (
        len(regularization_parameters) > 1
        and non_negative_weights
        and sum_to_one_weights
        and not verbose
        and all(reg >= 0 for reg in regularization_parameters)
    ):
        direct = _direct_simplex(
            y.to_numpy(),
            X.to_numpy(),
            intercept=fit_intercept,
            path=regularization_parameters,
        )
        if direct is not None:
            return direct

    import cvxpy as cp

    if fit_intercept:
        # pyrefly: ignore [bad-argument-type]
        X_augmented = np.hstack((np.ones((X.shape[0], 1)), X))
    else:
        X_augmented = np.asarray(X)

    w = cp.Variable(X_augmented.shape[1])
    weights_to_constrain = w[1:] if fit_intercept else w

    # `sqrt_lambda` is a `Parameter` so cvxpy caches the canonicalization across
    # solves that change only its value; `sqrt_lambda == 0` is the unpenalized fit.
    sqrt_lambda = cp.Parameter(nonneg=True)
    obj = cp.sum_squares(y.values - X_augmented @ w) + cp.sum_squares(
        sqrt_lambda * weights_to_constrain
    )

    constraints = []
    if non_negative_weights:
        constraints.extend([0 <= weights_to_constrain, weights_to_constrain <= 1])
    if sum_to_one_weights:
        constraints.append(cp.sum(weights_to_constrain) == 1)

    problem = cp.Problem(cp.Minimize(obj), constraints)

    # Solve per point if the parametrized form is not DPP. `dpp=` is a valid
    # runtime kwarg that the type stubs omit.
    if not problem.is_dcp(dpp=True):  # type: ignore[call-arg]
        return [
            _solve_mspe_cvxpy(
                y=y,
                X=X,
                fit_intercept=fit_intercept,
                non_negative_weights=non_negative_weights,
                sum_to_one_weights=sum_to_one_weights,
                regularization_parameter=float(reg),
                verbose=verbose,
            )
            for reg in regularization_parameters
        ]

    results: list[np.ndarray] = []
    for reg in regularization_parameters:
        sqrt_lambda.value = float(np.sqrt(max(float(reg), 0.0)))
        failures: list[str] = []
        for attempt in _CVXPY_ATTEMPTS:
            solver, settings = _attempt_settings(attempt)
            try:
                problem.solve(verbose=verbose, solver=solver, **settings)
            except (cp.error.SolverError, ValueError) as e:
                failures.append(f"{attempt} raised {type(e).__name__}: {e}")
                continue
            if problem.status == cp.OPTIMAL:
                _record_solver(attempt, attempt != "CLARABEL")
                results.append(np.array(w.value))
                break
            failures.append(f"{attempt} returned status {problem.status}")
        else:
            raise NumericalError(
                f"""Optimization failed ({"; ".join(failures)}). Consider setting optimization_library = 'scipy', try normalizing your data or try a regression-based sc instead.""".upper()
            )
    return results


# ---------------------------------------------------------------------------
# Regularized MSPE: SDID-style scipy variant (multi-start SLSQP + intercept
# re-tune)
# ---------------------------------------------------------------------------


def _solve_mspe_regularized_scipy(
    y: pd.Series,
    X: pd.DataFrame,
    regularization_parameter: float = 0.0,
    scipy_solver: str = "SLSQP",
    tol: float = 1e-5,
    n_initial_guesses: int = 3,
    verbose: bool = False,
    random_seed: int = 2025,
) -> np.ndarray:
    """Multi-start SLSQP with L2-regularized MSPE + post-hoc intercept re-tune."""

    W_length = X.shape[1]
    if W_length == 1:
        # catch trivial case of one unit and avoid divide-by-zero
        return np.array([1])

    l_w0 = []
    w0 = np.full(shape=W_length, fill_value=1 / (W_length - 1) * 0.99)
    w0[0] = np.mean(y)
    l_w0.append(w0)

    rng = np.random.default_rng(seed=random_seed)
    for _ in range(n_initial_guesses):
        w0 = rng.random(W_length)
        w0 /= w0[1:].sum()
        w0[0] = np.mean(y)
        l_w0.append(w0)

    constraints = [
        {
            "type": "ineq",
            "fun": lambda x: 1.0 - x[1:].sum(),
        }
    ]
    bounds = [(-np.inf, np.inf)] + [(0, 1)] * (W_length - 1)
    options = {
        "maxiter": 10000,
        "gtol": tol,
        "barrier_tol": tol,
        "xtol": tol,
        "disp": verbose,
    }
    args = (y.to_numpy(), X.to_numpy(), regularization_parameter)
    fun = compute_mspe_w_regularization
    jac = compute_mspe_jac_w_regularization

    d_results = {}
    # Track the last failure reason so the all-fail RuntimeError below has
    # something to report when every minimize() call raised before
    # `results` was assigned.
    last_failure_reason: str = "no minimize() call returned a result"
    for i in range(len(l_w0)):
        try:
            results = minimize(
                fun=fun,
                x0=l_w0[i],
                args=args,
                bounds=bounds,
                constraints=constraints,
                method=scipy_solver,
                jac=jac,
                tol=tol,
                options=_scipy_options(scipy_solver, options),
            )
            if results.success:
                d_results[i] = (
                    results.fun,
                    results.x.copy(),
                )
            else:
                last_failure_reason = results.message
        except Exception as e:
            last_failure_reason = str(e)
            continue

    if len(d_results) == 0:
        raise NumericalError(
            f"""Failed to converge for weights (all {len(l_w0)} guesses failed) with {last_failure_reason}. Consider setting optimization_library = 'cvxpy', try normalizing your data or try a regression-based sc instead.""".upper()
        )

    best_w = min(d_results.values(), key=lambda x: x[0])[1]

    results_intercept = minimize(
        fun=compute_mspe_for_intercept,
        x0=best_w[0],
        args=(y.to_numpy(), best_w[1:], X.to_numpy()),
        method="SLSQP",
        jac=compute_mspe_for_intercept_jac,
        tol=tol,
        options=_scipy_options("SLSQP", options),
    )
    if results_intercept.status == 0:
        best_w[0] = results_intercept.x.item()

    _record_solver(scipy_solver, False)
    return np.append(best_w, 1 - np.sum(best_w[1:]))


# ---------------------------------------------------------------------------
# Penalized SC weights (elastic-net family: lasso / ridge / elastic net)
# ---------------------------------------------------------------------------


def _penalized_estimator(
    alpha: float,
    l1_ratio: float,
    fit_intercept: bool,
    non_negative_weights: bool,
) -> ElasticNet | Ridge:
    """Unfitted sklearn estimator for one `(alpha, l1_ratio)` pair.

    `l1_ratio == 0` is pure L2: routed to sklearn `Ridge` rather than
    `ElasticNet(l1_ratio=0)`, which sklearn warns against (coordinate descent
    is ill-conditioned at the pure-ridge limit). `0 < l1_ratio <= 1` uses
    `ElasticNet`; lasso is the `l1_ratio == 1.0` limit."""
    if l1_ratio == 0:
        return Ridge(
            alpha=alpha, fit_intercept=fit_intercept, positive=non_negative_weights
        )
    # At sklearn's default `tol=1e-4` coordinate descent stops at a point that
    # depends on the donor column order, so renaming units moved the ATT; the
    # tighter tolerance needs more iterations on weakly penalized fits.
    return ElasticNet(
        alpha=alpha,
        l1_ratio=l1_ratio,
        fit_intercept=fit_intercept,
        positive=non_negative_weights,
        max_iter=200_000,
        tol=1e-10,
    )


def _cv_select_penalty(
    y: pd.Series,
    X: pd.DataFrame,
    alpha_grid: np.ndarray,
    l1_ratio_grid: np.ndarray,
    fit_intercept: bool,
    non_negative_weights: bool,
    error_type: str,
    n_folds: int,
) -> Tuple[float, float]:
    """K-fold CV (`shuffle=True, random_state=42`, scored by `calculate_errors`)
    over the `(alpha, l1_ratio)` grid; return the lowest-error pair."""
    kf = KFold(n_splits=n_folds, shuffle=True, random_state=42)
    errors = {}
    for alpha in alpha_grid:
        for l1_ratio in l1_ratio_grid:
            fold_errors = []
            for train_index, val_index in kf.split(X):
                X_train, X_val = X.iloc[train_index], X.iloc[val_index]
                y_train, y_val = y[train_index], y[val_index]
                model = _penalized_estimator(
                    alpha, l1_ratio, fit_intercept, non_negative_weights
                ).fit(X_train, y_train)
                y_pred = model.predict(X_val)
                fold_errors.append(calculate_errors(y_val, y_pred, error_type))
            errors[(alpha, l1_ratio)] = np.mean(fold_errors)
    return min(errors, key=errors.__getitem__)


def _alpha_scale(X: pd.DataFrame, fit_intercept: bool) -> float:
    """Anchor of the CV `alpha` grid: the largest squared singular value of the
    donor matrix (column-centered when `fit_intercept`) over its row count, so the
    grid moves with the data's scale; 1 when that is zero or non-finite."""
    X_arr = X.to_numpy(dtype=float)
    if fit_intercept:
        X_arr = X_arr - X_arr.mean(axis=0)
    if not np.all(np.isfinite(X_arr)):
        return 1.0
    scale = float(np.linalg.norm(X_arr, 2) ** 2 / X_arr.shape[0])
    return scale if np.isfinite(scale) and scale > 0 else 1.0


def _solve_elastic_net(
    y: pd.Series,
    X: pd.DataFrame,
    alpha: float | None = None,
    l1_ratio: float | None = None,
    fit_intercept: bool = True,
    non_negative_weights: bool = True,
    error_type: str = "squared",
    n_folds: int = 5,
    selected: dict[str, float] | None = None,
) -> np.ndarray:
    """Penalized (elastic-net family) SC weights with optional partial CV.

    `l1_ratio` is the penalty mix (`1.0` = lasso, `0` = ridge, between =
    elastic net); `alpha` is the penalty strength. A knob left as `None` is
    selected by `n_folds`-fold CV: both `None` → full `(alpha, l1_ratio)`
    grid (`alpha` over `_alpha_scale(X) * logspace(-4, 4, 25)`, `l1_ratio` over
    `linspace(0.1, 1, 5)`); exactly one given → CV only the other; both given
    → no CV (direct fit). Returns an intercept-first weight vector (length
    `X.shape[1] + 1`) when `fit_intercept`, else length `X.shape[1]`.

    `selected`, if a dict is passed, receives the resolved `{"alpha", "l1_ratio"}`
    (CV-selected or echoed from the args): lets callers warm-start later refits
    on the same penalty instead of re-running CV (see `RegularizedSCModel`)."""
    if alpha is not None and l1_ratio is not None:
        best_alpha, best_l1_ratio = alpha, l1_ratio
    else:
        alpha_grid = (
            np.array([alpha])
            if alpha is not None
            else _alpha_scale(X, fit_intercept) * np.logspace(-4, 4, 25)
        )
        l1_ratio_grid = (
            np.array([l1_ratio]) if l1_ratio is not None else np.linspace(0.1, 1, 5)
        )
        best_alpha, best_l1_ratio = _cv_select_penalty(
            y=y,
            X=X,
            alpha_grid=alpha_grid,
            l1_ratio_grid=l1_ratio_grid,
            fit_intercept=fit_intercept,
            non_negative_weights=non_negative_weights,
            error_type=error_type,
            n_folds=n_folds,
        )
    if selected is not None:
        selected["alpha"] = float(best_alpha)
        selected["l1_ratio"] = float(best_l1_ratio)
    model = _penalized_estimator(
        best_alpha, best_l1_ratio, fit_intercept, non_negative_weights
    ).fit(X, y)
    _record_solver(type(model).__name__, False)
    return np.append(model.intercept_, model.coef_) if fit_intercept else model.coef_


# ---------------------------------------------------------------------------
# Augmented SC (ridge augmentation, Ben-Michael/Feller/Rothstein 2021)
# ---------------------------------------------------------------------------


def _center_across_donors(B: np.ndarray) -> np.ndarray:
    """`B` (rows = pre-periods or covariates, columns = donors) with each row's
    mean across donors subtracted. A row whose donors agree to within the
    rounding of that mean is set to exactly zero: it carries no cross-donor
    signal, and its rounding residue would otherwise set the scale of the ridge
    lambda grid."""
    Bc = B - B.mean(axis=1, keepdims=True)
    tol = B.shape[1] * np.finfo(float).eps * np.abs(B).max(axis=1)
    Bc[np.abs(Bc).max(axis=1) <= tol, :] = 0.0
    return Bc


def _solve_ridge_augmentation(
    A: np.ndarray, B: np.ndarray, W: np.ndarray, lambda_: float
) -> np.ndarray:
    """Closed-form ridge augmentation to classic SC weights `W`.

    Returns `W_ridge = Mc @ (Bc @ Bc.T + lambda * I)^-1 @ Bc`, the additive
    de-biasing correction (Ben-Michael, Feller, Rothstein 2021). `A` is the
    treated pre-period vector, `B` the donor pre-period matrix (rows =
    pre-periods, possibly covariate-stacked), `Bc` is
    `_center_across_donors(B)` and `Mc = (A - B.mean(axis=1)) - Bc @ W` is the
    centered residual. This is R `augsynth`'s `fit_ridgeaug_formatted`, whose
    centering is the closed form of the ridge outcome model's unpenalized
    intercept: `W_ridge` sums to zero, so `W + W_ridge` keeps the sum of `W`.
    `Mc` equals `A - B @ W` when `W` sums to one.
    For a positive penalty solve the smaller of the donor and time systems.
    Keep the time system for the unregularized least-squares fallback."""
    Bc = _center_across_donors(B)
    M = (A - B.mean(axis=1)) - Bc @ W
    donor_space = lambda_ > 0 and B.shape[1] < B.shape[0]
    C = Bc.T @ Bc if donor_space else Bc @ Bc.T
    C += lambda_ * np.eye(len(C))
    rhs = Bc.T @ M if donor_space else M
    if not np.all(np.isfinite(C)) or not np.all(np.isfinite(rhs)):
        raise NumericalError(
            "Non-finite values in ridge system inputs; cannot compute the "
            "ridge augmentation. Check input data for NaN/Inf."
        )
    try:
        sol = np.linalg.solve(C, rhs)
    except np.linalg.LinAlgError:
        sol = np.linalg.lstsq(C, rhs, rcond=None)[0]
    result = sol if donor_space else sol @ Bc
    if not np.all(np.isfinite(result)):
        raise NumericalError(
            "Non-finite values in ridge solution; the augmentation is "
            "statistically invalid. Check input data and the lambda value."
        )
    return result


def _ridge_path(
    y: np.ndarray, X: np.ndarray, weights: np.ndarray, lambdas: np.ndarray
) -> np.ndarray:
    """One augmentation per penalty, sharing the fold's thin SVD."""
    if np.all(lambdas > 0):
        centered = _center_across_donors(X)
        residual = y - X.mean(axis=1) - centered @ weights
        try:
            u, singular, vt = np.linalg.svd(centered, full_matrices=False)
        except np.linalg.LinAlgError:
            pass  # Fall back to the individual solves below.
        else:
            factors = singular / (singular**2 + lambdas[:, None])
            path = (factors * (residual @ u)) @ vt
            if np.isfinite(path).all():
                return path
    return np.stack(
        [_solve_ridge_augmentation(y, X, weights, float(lam)) for lam in lambdas]
    )


def _generate_aug_lambdas(
    X: pd.DataFrame, lambda_min_ratio: float = 1e-8, n_lambda: int = 20
) -> np.ndarray:
    """Geometric ridge-lambda grid anchored at `lambda_max` = the largest
    squared singular value of `_center_across_donors` of the donor matrix, the
    matrix `_solve_ridge_augmentation` solves on, with fallbacks for non-finite,
    ill-conditioned or degenerate input. A `lambda_max` at round-off relative to
    the donor matrix (donors that coincide once centered, as unit-demeaned donors
    do on an exact panel) counts as degenerate, since a grid anchored there lets
    the ridge correction amplify the round-off."""
    if n_lambda < 1:
        raise ValueError(f"n_lambda must be >= 1, got {n_lambda}.")
    X_raw = X.to_numpy(dtype=float)
    X_arr = _center_across_donors(X_raw)
    round_off = np.finfo(float).eps * float(np.sum(X_raw[np.isfinite(X_raw)] ** 2))
    lambda_max: float = float("nan")
    if np.all(np.isfinite(X_arr)):
        try:
            sing = np.linalg.svd(X_arr.T, compute_uv=False)
            lambda_max = sing[0].item() ** 2.0
        except np.linalg.LinAlgError:
            try:
                eigs = np.linalg.eigvalsh(X_arr.T @ X_arr)
                lambda_max = float(max(eigs.max(), 0.0))
            except np.linalg.LinAlgError:
                lambda_max = float(np.linalg.norm(X_arr, "fro") ** 2.0)
    if not np.isfinite(lambda_max) or lambda_max <= round_off:
        finite_mask = np.isfinite(X_arr)
        if finite_mask.any():
            lambda_max = float(np.sum(X_arr[finite_mask] ** 2))
        if not np.isfinite(lambda_max) or lambda_max <= round_off:
            lambda_max = 1.0
    scaler = lambda_min_ratio ** (1 / n_lambda)
    return lambda_max * (scaler ** np.array(range(n_lambda)))


def _active_simplex(
    gram: np.ndarray, rhs: np.ndarray, support: np.ndarray | None = None
) -> np.ndarray | None:
    """Solve a strictly convex simplex QP, or decline an unsafe solution.

    On each support solve for the equality multiplier, remove negative
    weights and restore excluded coordinates with negative reduced gradient.
    Accept only a feasible point satisfying the KKT conditions. A warm start
    changes the first support only.
    """
    if np.linalg.cond(gram) > 1e10:
        return None
    active = np.ones(len(rhs), dtype=bool) if support is None else support.copy()
    tolerance = 1e-10 * max(np.max(np.abs(gram)), np.max(np.abs(rhs)))
    for _ in range(12):
        system = gram[active][:, active]
        targets = np.column_stack((rhs[active], np.ones(len(system))))
        z = np.linalg.solve(system, targets)
        multiplier = (z[:, 0].sum() - 1) / z[:, 1].sum()
        weights = np.zeros(len(rhs))
        weights[active] = z[:, 0] - multiplier * z[:, 1]
        if not np.isfinite(weights).all() or abs(weights.sum() - 1) > 1e-10:
            return None
        if weights.min() < 0:
            active[weights < 0] = False
            continue
        gradient = gram @ weights - rhs + multiplier
        if np.max(np.abs(gradient[active])) > tolerance:
            return None
        if np.any(gradient < -tolerance):
            active[gradient < -tolerance] = True
            continue
        return weights
    return None


def _asc_anchor(
    y: np.ndarray, X: np.ndarray, support: np.ndarray | None
) -> np.ndarray | None:
    """Use the sum constraint to subtract y before forming the Gram matrix."""
    if X.shape[0] < X.shape[1]:
        return None
    residuals = X - y[:, None]
    try:
        weights = _active_simplex(
            residuals.T @ residuals, np.zeros(X.shape[1]), support
        )
    except np.linalg.LinAlgError:
        return None
    if weights is None or _is_exact_fit(y, y - X @ weights):
        return None
    return weights


def _cross_validate_aug_lambda(
    y: pd.Series,
    X: pd.DataFrame,
    lambdas: np.ndarray,
    non_negative_weights: bool,
    min_1se: bool,
    holdout_len: int,
    demean_folds: bool = False,
    n_outcome_rows: int | None = None,
    min_norm_ties: bool = False,
) -> float:
    """Select the ridge penalty by holding out contiguous outcome periods.

    Each fold fits synthetic control weights on the training rows and scores
    the ridge adjustments on the holdout. When demeaning, use training outcome
    means for both sets. Stacked covariates always stay in training at their
    original levels. With `min_1se`, apply the one-standard-error rule.
    """
    if n_outcome_rows is not None and holdout_len >= n_outcome_rows:
        raise ValueError(
            f"`holdout_len` ({holdout_len}) must be less than `n_outcome_rows` "
            f"({n_outcome_rows}): CV holds out outcome periods only."
        )
    splits = HoldoutSplitter(X, y, holdout_len=holdout_len)
    outcomes = len(y) if n_outcome_rows is None else n_outcome_rows
    training_outcomes = slice(0, outcomes - holdout_len)
    design = X.to_numpy(dtype=float)
    target = y.to_numpy(dtype=float)
    support = None
    fold_errors = []
    for held in splits.holdout_slices():
        if held.stop > outcomes:
            break
        keep = np.ones(len(y), dtype=bool)
        keep[held] = False
        X_train, X_holdout = design[keep], design[held]
        y_train, y_holdout = target[keep], target[held]
        if demean_folds:
            x_mean = X_train[training_outcomes].mean(axis=0)
            y_mean = y_train[training_outcomes].mean()
            X_train[training_outcomes] -= x_mean
            y_train[training_outcomes] -= y_mean
            X_holdout = X_holdout - x_mean
            y_holdout = y_holdout - y_mean

        w_sc = _asc_anchor(y_train, X_train, support) if non_negative_weights else None
        if w_sc is None:
            support = None
            series, frame = pd.Series(y_train), pd.DataFrame(X_train)
            w_sc = _solve_mspe_cvxpy(
                y=series,
                X=frame,
                fit_intercept=False,
                non_negative_weights=non_negative_weights,
                sum_to_one_weights=True,
                regularization_parameter=0.0,
            )
            if min_norm_ties:
                w_sc = _min_norm_among_ties(series, frame, w_sc, fit_intercept=False)
        else:
            support = w_sc > 0

        weights = w_sc + _ridge_path(y_train, X_train, w_sc, lambdas)
        errors = y_holdout[:, None] - X_holdout @ weights.T
        fold_errors.append((errors**2).sum(axis=0))
    losses = np.array(fold_errors)
    return CrossValidationResult(
        lambdas=lambdas,
        errors_mean=losses.mean(axis=0),
        errors_se=losses.std(axis=0) / np.sqrt(len(fold_errors)),
    ).best_lambda(min_1se)


def _demean_outcome_rows(
    y: pd.Series, X: pd.DataFrame, n_outcome_rows: int
) -> tuple[pd.Series, pd.DataFrame, float, np.ndarray]:
    """`y` and `X` less their means over the first `n_outcome_rows` rows (the
    outcome periods, above any stacked covariate rows), subtracted from those
    rows only, plus the means. Covariate rows keep their levels."""
    y_mean = float(y.iloc[:n_outcome_rows].mean())
    x_mean = X.iloc[:n_outcome_rows].mean().to_numpy()
    y_c, X_c = y.astype(float), X.astype(float)
    y_c.iloc[:n_outcome_rows] -= y_mean
    X_c.iloc[:n_outcome_rows] -= x_mean
    return y_c, X_c, y_mean, x_mean


def _solve_augmented_sc(
    y: pd.Series,
    X: pd.DataFrame,
    lambda_: float | None = None,
    non_negative_weights: bool = True,
    min_1se: bool = True,
    holdout_len: int = 1,
    n_lambda: int = 20,
    lambda_min_ratio: float = 1e-8,
    demean_folds: bool = False,
    n_outcome_rows: int | None = None,
    min_norm_ties: bool = False,
) -> np.ndarray:
    """Two-step ridge-augmented SC weights: classic simplex weights `W_sc`
    plus the closed-form ridge correction. `lambda_` is the ridge penalty;
    `None` selects it by leave-one-period-out CV, demeaning each fold on its
    training periods when `demean_folds` (outcome rows only when
    `n_outcome_rows` marks stacked covariate rows below them). Returns donor weights of
    length `X.shape[1]` (no intercept). The augmented weights need not be
    non-negative, which is the intended extrapolation, and sum to one because
    the ridge correction sums to zero. `min_norm_ties` takes the minimum-norm
    `W_sc`, here and in each CV fold, when several fit exactly."""
    w_sc = _solve_mspe_cvxpy(
        y=y,
        X=X,
        fit_intercept=False,
        non_negative_weights=non_negative_weights,
        sum_to_one_weights=True,
        regularization_parameter=0.0,
    )
    if min_norm_ties:
        w_sc = _min_norm_among_ties(y, X, w_sc, fit_intercept=False)
    if lambda_ is None:
        lambdas = _generate_aug_lambdas(X, lambda_min_ratio, n_lambda)
        lambda_ = _cross_validate_aug_lambda(
            y,
            X,
            lambdas,
            non_negative_weights,
            min_1se,
            holdout_len,
            demean_folds,
            n_outcome_rows,
            min_norm_ties,
        )
    w_ridge = _solve_ridge_augmentation(
        y.to_numpy(), X.to_numpy(), w_sc, float(lambda_)
    )
    return w_sc + w_ridge


def _ridge_loo_cv_lambda(
    X: np.ndarray,
    y: np.ndarray,
    lambdas: np.ndarray,
) -> CrossValidationResult:
    """Exact leave-one-row-out CV errors of a ridge of `y` on `X` with an
    unpenalized intercept, at every candidate penalty.

    `X` is `(n_obs, n_features)` with each row one observation and `y` the
    length-`n_obs` target. The intercept's closed form centers each column of
    `X` across rows (the `_center_across_donors` rounding rule) and centers
    `y`; the leave-one-out residual is then exactly
    `e_i = r_i / (1 - h_ii - 1 / n_obs)`, where `h_ii` is the centered ridge
    leverage. One SVD gives fitted values and leverages for the whole grid. The
    caller picks a penalty with `.best_lambda(min_1se)`.

    Used by the GSDID ridge correction, which regresses the SDiD-adjusted
    outcome `g` on the donor pre-profiles (each DONOR is one observation). The
    centered system is the one `_solve_ridge_augmentation` and
    `_generate_aug_lambdas` use, so the selected penalty is consistent with the
    BFR weight-form correction."""
    n_obs, n_features = X.shape
    X = _center_across_donors(X.T).T
    y = y - y.mean()
    svd = None
    if np.all(lambdas > 0):
        try:
            svd = np.linalg.svd(X, full_matrices=False)
        except np.linalg.LinAlgError:
            pass
    # Each penalty's residuals and leverages, or None where its solve failed.
    fits: list[tuple[np.ndarray, np.ndarray] | None] = []
    if svd is not None:
        u, singular, _ = svd
        squared = singular**2
        projected = u.T @ y
        leverage_basis = u**2
        for lam in lambdas:
            shrinkage = squared / (squared + lam)
            resid = y - u @ (shrinkage * projected)
            fits.append((resid, leverage_basis @ shrinkage + 1.0 / n_obs))
    else:
        gram = X.T @ X
        xty = X.T @ y
        eye = np.eye(n_features)
        for lam in lambdas:
            try:
                inv = np.linalg.inv(gram + lam * eye)
            except np.linalg.LinAlgError:
                fits.append(None)
                continue
            resid = y - X @ (inv @ xty)
            fits.append((resid, np.einsum("ij,jk,ik->i", X, inv, X) + 1.0 / n_obs))
    means: List[float] = []
    ses: List[float] = []
    for fit in fits:
        if fit is None:
            means.append(float("inf"))
            ses.append(float("inf"))
            continue
        resid, hii = fit
        # Drop near-interpolating rows (h_ii ~ 1; e.g. a rank-deficient / wide
        # donor design). A lambda with no usable rows is scored `inf` so
        # `best_lambda` skips it -- never a NaN, which `best_lambda` cannot handle.
        denom = 1.0 - hii
        valid = np.abs(denom) >= EPSILON
        errs = (resid[valid] / denom[valid]) ** 2
        errs = errs[np.isfinite(errs)]
        if errs.size:
            means.append(float(errs.mean()))
            ses.append(float(errs.std() / np.sqrt(errs.size)))
        else:
            means.append(float("inf"))
            ses.append(float("inf"))
    return CrossValidationResult(
        lambdas=lambdas,
        errors_mean=np.array(means),
        errors_se=np.array(ses),
    )


# ---------------------------------------------------------------------------
# Output helpers
# ---------------------------------------------------------------------------


def _format_weights_series(
    raw: np.ndarray, columns: List[str], fit_intercept: bool
) -> pd.Series:
    """Wrap a raw weight vector as a `pd.Series` with the intercept-first index
    convention that `compute_sc_counterfactual` consumes."""
    index = [INTERCEPT] + list(columns) if fit_intercept else list(columns)
    return pd.Series(raw, index=index)


def _weights_output_frame(
    weights: np.ndarray,
    columns: List[Any],
    weight_type: Literal["Donor", "Time"],
    decimals: int,
) -> Tuple[pd.DataFrame, str, str, str]:
    """Label metadata and threshold filter shared by both weight-output modes.

    Returns `(kept, label, singular_label, threshold_text)`. Filters BEFORE
    rounding, so the cut applies to unrounded magnitudes."""
    if weight_type == "Time":
        weights_df = pd.DataFrame(
            {
                "Time": [str(c) for c in columns],
                COL_WEIGHT: weights,
            }
        )
        label = "Time periods"
        singular_label = "Time period"
        footer_word = "time"
    else:
        weights_df = pd.DataFrame(
            {
                COL_UNIT: [re.sub("x_", "", str(c)) for c in columns],
                COL_WEIGHT: weights,
            }
        )
        label = "Donor units"
        singular_label = "Donor unit"
        footer_word = "donor"

    kept = weights_df[np.abs(weights_df[COL_WEIGHT]) >= 10**-decimals]
    threshold_text = f"absolute {footer_word} weight >= 1e-{decimals}"
    return kept, label, singular_label, threshold_text


def _print_weights(
    weights: np.ndarray,
    columns: List[Any],
    weight_type: Literal["Donor", "Time"],
    decimals: int,
) -> None:
    """Print the weights above the threshold as a table.

    Output bytes are pinned by `test_print_weights_full_table_stdout_is_exact`;
    notably the two-argument `print`, whose separator supplies the space before
    the frame."""
    kept, label, _singular_label, threshold_text = _weights_output_frame(
        weights=weights,
        columns=columns,
        weight_type=weight_type,
        decimals=decimals,
    )
    kept = (
        kept.sort_values(COL_WEIGHT, key=abs, ascending=False)
        .reset_index(drop=True)
        .round(decimals=decimals)
    )

    vprint(
        f"\n{label} ({len(kept)}) with {threshold_text}: \n",
        kept.to_string(index=False),
    )


def _print_weights_summary(
    weights: np.ndarray,
    columns: List[Any],
    weight_type: Literal["Donor", "Time"],
    decimals: int,
) -> None:
    """Count-only counterpart to `_print_weights`, for tables too long to read.
    Reuses its threshold text so the two modes cannot describe different cuts."""
    kept, label, singular_label, threshold_text = _weights_output_frame(
        weights=weights,
        columns=columns,
        weight_type=weight_type,
        decimals=decimals,
    )
    n_kept = len(kept)
    noun = (singular_label if n_kept == 1 else label).lower()
    verb = "is" if n_kept == 1 else "are"
    vprint(f"\nThere {verb} {n_kept} {noun} with {threshold_text}.")
