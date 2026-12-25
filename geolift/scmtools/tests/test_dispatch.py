# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Inference dispatch ordering, gating, and worker-state reuse."""

from __future__ import annotations

import os
from types import SimpleNamespace
from typing import Any, cast
from unittest import TestCase
from unittest.mock import MagicMock, patch

from ..inference import _dispatch
from ..inference._dispatch import _dispatch_packed, _PackedDispatcher
from ..methods.sdid_model import SDIDModel
from ..methods.staggered_sdid_model import StaggeredSDIDModel
from ..utils import parallel
from ..utils.parallel import _SerialPool


def _est(
    scipy_solver: object = None, method: object = "mspe", n_jobs: int | None = None
) -> Any:
    """Minimal stand-in carrying only what `_force_serial` and `max_workers` read."""
    return cast(
        Any, SimpleNamespace(scipy_solver=scipy_solver, method=method, n_jobs=n_jobs)
    )


def _runner(pair: int) -> dict:
    return {"x": pair}


class _CountingRunner:
    def __init__(self) -> None:
        self.calls = 0

    def __call__(self, value: int) -> tuple[int, int, int]:
        self.calls += 1
        return value * 2, os.getpid(), self.calls


class DispatchPackedTest(TestCase):
    def test_cheap_sweep_stays_serial(self) -> None:
        # A fast runner over a few pairs projects well under the budget -> no pool.
        with patch.object(_dispatch, "create_pool") as create_pool:
            out = _dispatch_packed(_est(), [1, 2, 3, 4, 5], _runner)
        create_pool.assert_not_called()
        self.assertEqual([o["x"] for o in out], [1, 2, 3, 4, 5])

    def test_expensive_sweep_uses_pool(self) -> None:
        # Threshold 0 -> any positive projection clears it -> pool branch, which
        # runs over the REMAINING pairs (the first was probed in-process).
        with (
            patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", 0.0),
            patch.object(
                _dispatch, "create_pool", return_value=_SerialPool()
            ) as create_pool,
        ):
            out = _dispatch_packed(_est(), [1, 2, 3], _runner)
        create_pool.assert_called_once_with(
            2, max_workers=None, initializer=_dispatch._init_runner, initargs=(_runner,)
        )
        self.assertEqual([o["x"] for o in out], [1, 2, 3])

    def test_n_jobs_caps_the_pool(self) -> None:
        with (
            patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", 0.0),
            patch.object(
                _dispatch, "create_pool", return_value=_SerialPool()
            ) as create_pool,
        ):
            _dispatch_packed(_est(n_jobs=3), [1, 2, 3], _runner)
        self.assertEqual(create_pool.call_args.kwargs["max_workers"], 3)

    def test_trust_constr_forces_serial(self) -> None:
        # MSPE trust-constr never spawns, even with the threshold at 0.
        with (
            patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", 0.0),
            patch.object(_dispatch, "create_pool") as create_pool,
        ):
            out = _dispatch_packed(
                _est(scipy_solver="trust-constr"), [1, 2, 3], _runner
            )
        create_pool.assert_not_called()
        self.assertEqual([o["x"] for o in out], [1, 2, 3])

    def test_single_pair_never_pools(self) -> None:
        with (
            patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", 0.0),
            patch.object(_dispatch, "create_pool") as create_pool,
        ):
            out = _dispatch_packed(_est(), [42], _runner)
        create_pool.assert_not_called()
        self.assertEqual(out, [{"x": 42}])

    def test_real_workers_reuse_runner_across_batches(self) -> None:
        runner = _CountingRunner()
        parent_pid = os.getpid()
        with (
            patch.object(_dispatch, "_PARALLEL_MIN_SERIAL_SECONDS", 0.0),
            patch.object(parallel.mp, "cpu_count", return_value=8),
            patch.object(parallel.joblib, "cpu_count", return_value=8),
            patch.object(parallel, "_available_memory_bytes", return_value=1 << 40),
            patch.object(parallel, "_cgroup_available_memory_bytes", return_value=None),
            patch.dict(os.environ, {"SCMTOOLS_MAX_WORKERS": "2"}),
            _PackedDispatcher(_est(), runner) as dispatch,
        ):
            first = dispatch.map(list(range(12)))
            second = dispatch.map(list(range(12, 24)))
        self.assertEqual(
            [value for value, _, _ in first + second],
            [value * 2 for value in range(24)],
        )
        first_workers = {pid for _, pid, _ in first if pid != parent_pid}
        second_workers = {pid for _, pid, _ in second}
        self.assertTrue(first_workers)
        self.assertTrue(first_workers & second_workers)
        self.assertLessEqual(len(first_workers | second_workers), 2)
        for pid in second_workers:
            calls = [count for _, worker, count in first + second if worker == pid]
            self.assertEqual(calls, list(range(2, 2 + len(calls))))
        self.assertEqual(runner.calls, 1)

    def test_empty_batch_does_not_call_runner(self) -> None:
        runner = MagicMock()
        with _PackedDispatcher(_est(), runner) as dispatch:
            self.assertEqual(dispatch.map([]), [])
        runner.assert_not_called()


class NJobsTest(TestCase):
    def test_rejects_values_other_than_none_or_a_positive_int(self) -> None:
        for bad, error in (
            (0, ValueError),
            (-1, ValueError),
            (1.5, TypeError),
            (True, TypeError),
        ):
            with self.subTest(n_jobs=bad), self.assertRaises(error):
                SDIDModel(verbose=False, n_jobs=cast(Any, bad))

    def test_staggered_cells_inherit_n_jobs(self) -> None:
        model = StaggeredSDIDModel(verbose=False, n_jobs=2)
        self.assertEqual(model._new_child().n_jobs, 2)
