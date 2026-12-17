# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Cost-aware inference dispatch with reusable worker state."""

from __future__ import annotations

import time
from contextlib import ExitStack
from dataclasses import dataclass
from functools import partial
from itertools import islice
from typing import Any, Callable, Generic, Iterable, List, Tuple, TYPE_CHECKING, TypeVar

import pandas as pd

from ..exceptions import NumericalError
from ..utils.constants import KEY_ESTIMATED_EFFECTS, KEY_OBSERVED, KEY_PREDICTED
from ..utils.parallel import _PoolContext, _SerialPool, create_pool
from ._staggered import MAX_ATTEMPT_MULTIPLIER

if TYPE_CHECKING:
    from ..methods.base import SCMBase


# Pool only when projected serial compute clears process-startup overhead.
_PARALLEL_MIN_SERIAL_SECONDS: float = 5.0
_T = TypeVar("_T")
_R = TypeVar("_R")
_worker_runner: Callable[[Any], Any] | None = None


def _init_runner(runner: Callable[[Any], Any]) -> None:
    global _worker_runner
    _worker_runner = runner


def _run_packed(pair: _T) -> Any:
    if _worker_runner is None:
        raise RuntimeError("Inference worker has no runner.")
    return _worker_runner(pair)


class _PackedDispatcher(Generic[_T, _R]):
    """Reuse one lazily created pool across an engine's batches."""

    def __init__(self, est: "SCMBase", runner: Callable[[_T], _R]) -> None:
        self._serial = _force_serial(est)
        self._max_workers = max_workers(est)
        self._runner = runner
        self._stack = ExitStack()
        self._pool: _PoolContext | None = None

    def __enter__(self) -> "_PackedDispatcher[_T, _R]":
        return self

    def __exit__(self, *exc: Any) -> None:
        self._stack.__exit__(*exc)

    def map(self, pairs: List[_T]) -> List[_R]:
        if not pairs:
            return []
        if self._serial:
            return [self._runner(pair) for pair in pairs]
        if self._pool is not None:
            runner = (
                self._runner if isinstance(self._pool, _SerialPool) else _run_packed
            )
            return list(self._pool.imap(runner, pairs))
        start = time.perf_counter()
        first = self._runner(pairs[0])
        cost = time.perf_counter() - start
        rest = pairs[1:]
        if len(pairs) <= 1 or cost * len(pairs) < _PARALLEL_MIN_SERIAL_SECONDS:
            return [first, *(self._runner(pair) for pair in rest)]
        self._pool = self._stack.enter_context(
            create_pool(
                len(rest),
                max_workers=self._max_workers,
                initializer=_init_runner,
                initargs=(self._runner,),
            )
        )
        return [first, *self.map(rest)]


def _force_serial(est: "SCMBase") -> bool:
    """Keep MSPE ``trust-constr`` fits in process."""
    scipy_solver = getattr(est, "scipy_solver", None)
    method = getattr(est, "method", None)
    return scipy_solver == "trust-constr" and (method is None or method == "mspe")


def max_workers(est: "SCMBase") -> int | None:
    """The estimator's `n_jobs` cap for `create_pool`; None leaves it auto-sized."""
    return getattr(est, "n_jobs", None)


@dataclass(frozen=True)
class FailedRefit:
    """A refit that failed numerically; its draw is redrawn or left out."""

    label: str
    reason: str

    def __str__(self) -> str:
        return f"{self.label}: {self.reason}"


def _guarded(
    runner: Callable[[Any], dict], pair: Tuple[Any, str]
) -> dict | FailedRefit:
    """Run one refit. A `NumericalError` becomes a `FailedRefit` instead of
    aborting the sweep; any other error raises."""
    try:
        return runner(pair)
    except NumericalError as error:
        return FailedRefit(pair[1], str(error))


def _split(results: List[Any]) -> Tuple[List[dict], List[FailedRefit]]:
    failed = [r for r in results if isinstance(r, FailedRefit)]
    return [r for r in results if not isinstance(r, FailedRefit)], failed


def _stack_valid(est: "SCMBase", results: List[Any]) -> dict[str, pd.DataFrame]:
    """Stack the refits that succeeded, noting any left out; all failing raises."""
    valid, failed = _split(results)
    if failed and not valid:
        raise RuntimeError(
            f"all {len(failed)} inference refits failed numerically (first: {failed[0]})."
        )
    if failed:
        est._emit_inference_notice(
            f"{len(failed)} of {len(results)} inference refits failed numerically "
            f"and were left out (first: {failed[0]})."
        )
    return _stack(valid)


def _stack(results: List[dict]) -> dict[str, pd.DataFrame]:
    """Stack the per-iteration frames consumed by inference strategies."""
    return {
        KEY_OBSERVED: pd.concat([r[KEY_OBSERVED] for r in results], axis=1),
        KEY_PREDICTED: pd.concat([r[KEY_PREDICTED] for r in results], axis=1),
        KEY_ESTIMATED_EFFECTS: pd.concat(
            [r[KEY_ESTIMATED_EFFECTS] for r in results], axis=1
        ),
    }


def _dispatch_packed(
    est: "SCMBase",
    pairs: List[_T],
    runner: Callable[[_T], _R],
) -> List[_R]:
    """Run packed iterations in order, using a first-draw cost probe."""
    with _PackedDispatcher(est, runner) as dispatch:
        return dispatch.map(pairs)


def run_iterations(
    est: "SCMBase",
    pairs: List[Tuple[List[str], str]],
    *,
    include_treated_as_donor: bool = False,
) -> dict[str, pd.DataFrame]:
    """Run column-swap iterations and stack their result frames."""
    runner = partial(
        est._iteration_run_packed, include_treated_as_donor=include_treated_as_donor
    )
    return _stack_valid(est, _dispatch_packed(est, pairs, partial(_guarded, runner)))


def redraw_refits(
    est: "SCMBase",
    draws: Iterable[Tuple[Any, str]],
    n: int,
    runner: Callable[[Any], Any],
) -> Tuple[List[Any], List[FailedRefit], int]:
    """Refit `draws` in order until `n` succeed, replacing each numerical
    failure with the next draw. Stops early when `draws` runs out or `10 * n`
    are taken, so a finite `draws` of length `n` leaves failures out.

    Returns:
        The successful results in draw order, the failures, and the draws taken.
    """
    draws = iter(draws)
    valid: List[Any] = []
    failed: List[FailedRefit] = []
    attempts = 0
    with _PackedDispatcher(est, partial(_guarded, runner)) as dispatch:
        while len(valid) < n:
            size = n - len(valid)
            within_cap = attempts + size <= n * MAX_ATTEMPT_MULTIPLIER
            batch = list(islice(draws, size)) if within_cap else []
            if not batch:
                break
            ok, bad = _split(dispatch.map(batch))
            attempts += len(batch)
            valid += ok
            failed += bad
    return valid, failed, attempts


def run_redrawn_iterations(
    est: "SCMBase",
    draws: Iterable[Tuple[Any, str]],
    n: int,
    runner: Callable[[Any], dict],
) -> Tuple[dict[str, pd.DataFrame], int]:
    """`redraw_refits`, stacked: the frames of `n` successful refits and the
    draws taken.

    Raises:
        RuntimeError: Fewer than `n` refits succeed within `10 * n` draws, or
            before `draws` runs out.
    """
    valid, failed, attempts = redraw_refits(est, draws, n, runner)
    if len(valid) < n:
        first = f" (first failure: {failed[0]})" if failed else ""
        raise RuntimeError(
            f"only {len(valid)} of {attempts} inference refits succeeded; "
            f"{n} are needed{first}."
        )
    if failed:
        est._emit_inference_notice(
            f"{len(failed)} of {attempts} inference refits failed numerically "
            f"and were redrawn (first: {failed[0]})."
        )
    return _stack(valid), attempts


def run_jackknife_iterations(
    est: "SCMBase",
    pairs: List[Tuple[str, str]],
) -> dict[str, pd.DataFrame]:
    """Run leave-one-unit-out iterations and stack their result frames."""
    runner = partial(_guarded, est._jackknife_iteration_run_packed)
    return _stack_valid(est, _dispatch_packed(est, pairs, runner))


def refit_counts(attempts: int, refits: int) -> dict[str, Any]:
    """Bounds-dict counts of the refits attempted and of those that failed
    numerically. The keys match the staggered bootstrap's, where a draw can
    also be rejected before any refit."""
    rejected = attempts - refits
    return {
        "attempts": attempts,
        "rejected_draws": rejected,
        "invalid_draw_rate": rejected / attempts if attempts else 0.0,
    }


__all__ = [
    "FailedRefit",
    "refit_counts",
    "run_iterations",
    "redraw_refits",
    "run_redrawn_iterations",
    "run_jackknife_iterations",
]
