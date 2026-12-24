# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
from __future__ import annotations

import contextlib
import io
import os
import sys
from unittest import TestCase
from unittest.mock import MagicMock, mock_open, patch

import threadpoolctl

from ..utils import parallel
from ..utils.parallel import (
    _cgroup_available_memory_bytes,
    _ChunkedPool,
    _pool_worker_count,
    _SERIAL_POOL_THRESHOLD,
    _SerialPool,
    _WORKER_MEM_RESERVE_BYTES,
    create_pool,
    map_pinned,
    single_threaded_blas,
)


def _double(x: int) -> int:
    """Module-level (picklable) task for the real-pool imap test."""
    return x * 2


def _nested_pool_result(x: int) -> tuple[bool, list[int]]:
    with (
        patch.dict("os.environ", {"SCMTOOLS_MAX_WORKERS": "2"}),
        create_pool(20) as pool,
    ):
        return isinstance(pool, _SerialPool), list(pool.imap(_double, [x]))


def _fake_fs_open(files: dict[str, str]) -> object:
    """A `builtins.open` replacement serving `files` (path -> contents) and raising
    FileNotFoundError otherwise: used to fake the cgroup sysfs reads."""

    def _open(path: str, *args: object, **kwargs: object) -> object:
        if path in files:
            return mock_open(read_data=files[path])()
        raise FileNotFoundError(path)

    return _open


class TestCreatePool(TestCase):
    """`create_pool` hardening: memory-aware worker bound, serial short-circuit,
    chunked imap."""

    def setUp(self) -> None:
        # Keeps worker counts independent of the test host's usable CPUs.
        patcher = patch.object(parallel.joblib, "cpu_count", return_value=1024)
        patcher.start()
        self.addCleanup(patcher.stop)

    def test_does_not_modify_the_callers_environment(self) -> None:
        seen: list[dict[str, str | None]] = []

        def fake_pool(**kwargs: object) -> MagicMock:
            seen.append(
                {var: os.environ.get(var) for var in parallel._THREAD_LIMIT_VARS}
            )
            return MagicMock()

        with (
            patch.object(parallel.mp, "cpu_count", return_value=16),
            patch.object(parallel, "_available_memory_bytes", return_value=1 << 40),
            patch.object(parallel, "_env_max_workers", return_value=None),
            patch.object(parallel, "_cgroup_available_memory_bytes", return_value=None),
            patch.object(parallel.mp, "Pool", side_effect=fake_pool),
            patch.dict("os.environ", {"OMP_NUM_THREADS": "4"}) as env,
        ):
            for var in parallel._THREAD_LIMIT_VARS[1:]:
                env.pop(var, None)
            before = dict(os.environ)
            create_pool(8)
            after = dict(os.environ)
        expected: dict[str, str | None] = dict.fromkeys(parallel._THREAD_LIMIT_VARS)
        expected["OMP_NUM_THREADS"] = "4"
        self.assertEqual(seen, [expected])
        self.assertEqual(after, before)

    def test_initialized_state_increases_memory_reserve(self) -> None:
        with (
            patch.object(parallel.mp, "cpu_count", return_value=16),
            patch.object(
                parallel,
                "_available_memory_bytes",
                return_value=2 * _WORKER_MEM_RESERVE_BYTES,
            ),
            patch.object(parallel, "_env_max_workers", return_value=None),
            patch.object(parallel, "_cgroup_available_memory_bytes", return_value=None),
        ):
            with create_pool(20) as pool:
                self.assertIsInstance(pool, _ChunkedPool)
                self.assertEqual(list(pool.imap(_double, [1, 2])), [2, 4])
            with create_pool(
                20, initializer=parallel._init_worker, initargs=(None,)
            ) as pool:
                self.assertIsInstance(pool, _SerialPool)
                self.assertEqual(list(pool.imap(_double, [1, 2])), [2, 4])

    def test_outer_workers_keep_nested_pools_serial(self) -> None:
        with (
            patch.object(parallel.mp, "cpu_count", return_value=8),
            patch.object(parallel, "_available_memory_bytes", return_value=1 << 40),
            patch.object(parallel, "_cgroup_available_memory_bytes", return_value=None),
            patch.dict("os.environ", {"SCMTOOLS_MAX_WORKERS": "2"}),
            create_pool(4) as pool,
        ):
            self.assertIsInstance(pool, _ChunkedPool)
            self.assertEqual(
                list(pool.imap(_nested_pool_result, range(4))),
                [(True, [0]), (True, [2]), (True, [4]), (True, [6])],
            )

    def test_worker_count_bounded_by_task_count(self) -> None:
        # Fewer tasks than cpu/memory allow -> worker count is the task count.
        # Patch cpu and memory high so neither bound binds (otherwise a host
        # with < 3 vCPUs would make the cpu bound the binding constraint),
        # neutralize the env cap (tests run with SCMTOOLS_MAX_WORKERS=1), and the
        # cgroup bound (the test container may report a real memory limit).
        with (
            patch.object(parallel.mp, "cpu_count", return_value=16),
            patch.object(parallel, "_available_memory_bytes", return_value=1 << 50),
            patch.object(parallel, "_env_max_workers", return_value=None),
            patch.object(parallel, "_cgroup_available_memory_bytes", return_value=None),
        ):
            self.assertEqual(_pool_worker_count(3, 1.0, None), 3)

    def test_worker_count_at_least_one(self) -> None:
        self.assertEqual(_pool_worker_count(0, 0.5, None), 1)

    def test_memory_bound_caps_workers(self) -> None:
        # Available memory is the binding constraint: 4 * reserve -> 4 workers,
        # regardless of cores / task count. Patch cpu high so the cpu bound
        # never undercuts the asserted memory bound on low-vCPU hosts.
        with (
            patch.object(parallel.mp, "cpu_count", return_value=16),
            patch.object(
                parallel,
                "_available_memory_bytes",
                return_value=4 * _WORKER_MEM_RESERVE_BYTES,
            ),
            patch.object(parallel, "_env_max_workers", return_value=None),
            patch.object(parallel, "_cgroup_available_memory_bytes", return_value=None),
        ):
            self.assertEqual(_pool_worker_count(100_000, 1.0, None), 4)

    def test_explicit_max_workers_override(self) -> None:
        # An explicit max_workers caps below the cpu/memory bounds. Patch cpu
        # high so the cpu bound doesn't undercut max_workers on low-vCPU hosts,
        # and neutralize the env + cgroup caps (tests run with
        # SCMTOOLS_MAX_WORKERS=1 and may sit under a container memory limit).
        with (
            patch.object(parallel.mp, "cpu_count", return_value=16),
            patch.object(parallel, "_available_memory_bytes", return_value=1 << 50),
            patch.object(parallel, "_env_max_workers", return_value=None),
            patch.object(parallel, "_cgroup_available_memory_bytes", return_value=None),
        ):
            self.assertEqual(_pool_worker_count(100_000, 1.0, 4), 4)

    def test_serial_for_tiny_task_count(self) -> None:
        # At/below the threshold, no pool is spawned: a serial stand-in is used.
        self.assertLessEqual(_SERIAL_POOL_THRESHOLD, 2)
        with create_pool(_SERIAL_POOL_THRESHOLD) as pool:
            self.assertIsInstance(pool, _SerialPool)
            self.assertEqual(list(pool.imap(_double, [1, 2, 3])), [2, 4, 6])

    def test_real_pool_above_threshold(self) -> None:
        # Above the threshold, with >1 resolved workers, a real (chunked) pool is
        # used; imap is correct. Neutralize the env cap (tests run with
        # SCMTOOLS_MAX_WORKERS=1, which would otherwise force the serial path).
        with (
            patch.object(parallel.mp, "cpu_count", return_value=16),
            patch.object(parallel, "_available_memory_bytes", return_value=1 << 50),
            patch.object(parallel, "_env_max_workers", return_value=None),
            patch.object(parallel, "_cgroup_available_memory_bytes", return_value=None),
        ):
            with create_pool(_SERIAL_POOL_THRESHOLD + 2) as pool:
                self.assertIsInstance(pool, _ChunkedPool)
                self.assertEqual(list(pool.imap(_double, [1, 2, 3, 4])), [2, 4, 6, 8])

    def test_env_cap_bounds_worker_count(self) -> None:
        # SCMTOOLS_MAX_WORKERS caps workers on top of the cpu / memory / task
        # bounds. Override the ambient test value (1) with 2 to exercise the cap.
        with (
            patch.object(parallel.mp, "cpu_count", return_value=16),
            patch.object(parallel, "_available_memory_bytes", return_value=1 << 50),
            patch.object(parallel, "_cgroup_available_memory_bytes", return_value=None),
            patch.dict("os.environ", {"SCMTOOLS_MAX_WORKERS": "2"}),
        ):
            self.assertEqual(_pool_worker_count(100_000, 1.0, None), 2)

    def test_env_cap_one_forces_serial(self) -> None:
        # SCMTOOLS_MAX_WORKERS=1 collapses to a single worker, so create_pool runs
        # in-process (no spawn) even above the tiny-task threshold; this is what
        # keeps the parallel test suite free of pool contention. Patch cpu,
        # memory, and the cgroup bound high so ONLY the env cap forces the serial
        # path (otherwise a low-vCPU host or a memory-capped container would reach
        # _SerialPool via those bounds regardless).
        with (
            patch.object(parallel.mp, "cpu_count", return_value=16),
            patch.object(parallel, "_available_memory_bytes", return_value=1 << 50),
            patch.object(parallel, "_cgroup_available_memory_bytes", return_value=None),
            patch.dict("os.environ", {"SCMTOOLS_MAX_WORKERS": "1"}),
        ):
            with create_pool(_SERIAL_POOL_THRESHOLD + 5) as pool:
                self.assertIsInstance(pool, _SerialPool)
                self.assertEqual(list(pool.imap(_double, [1, 2, 3])), [2, 4, 6])

    def test_cgroup_bound_caps_worker_count(self) -> None:
        # A cgroup memory limit binds below the host cpu / MemAvailable bounds:
        # 4 * reserve of headroom -> 4 workers, even though cpu and host memory
        # would allow far more. This is the container-OOM guard: `/proc/meminfo`
        # sees the host, the cgroup bound sees the container.
        with (
            patch.object(parallel.mp, "cpu_count", return_value=16),
            patch.object(parallel, "_available_memory_bytes", return_value=1 << 50),
            patch.object(parallel, "_env_max_workers", return_value=None),
            patch.object(
                parallel,
                "_cgroup_available_memory_bytes",
                return_value=4 * _WORKER_MEM_RESERVE_BYTES,
            ),
        ):
            self.assertEqual(_pool_worker_count(100_000, 1.0, None), 4)

    def test_usable_cpus_cap_worker_count(self) -> None:
        # Half of a 64-core host is 32; a 4-CPU container limit caps that at 4,
        # and a limit above half leaves it alone.
        for usable, expected in ((4, 4), (48, 32), (64, 32)):
            with (
                self.subTest(usable=usable),
                patch.object(parallel.mp, "cpu_count", return_value=64),
                patch.object(parallel.joblib, "cpu_count", return_value=usable),
                patch.object(parallel, "_available_memory_bytes", return_value=1 << 50),
                patch.object(parallel, "_env_max_workers", return_value=None),
                patch.object(
                    parallel, "_cgroup_available_memory_bytes", return_value=None
                ),
            ):
                self.assertEqual(_pool_worker_count(100_000, 0.5, None), expected)

    def test_cgroup_unlimited_is_noop(self) -> None:
        # No cgroup limit (None) -> the host MemAvailable bound applies unchanged,
        # so worker sizing falls back to the task count here.
        with (
            patch.object(parallel.mp, "cpu_count", return_value=16),
            patch.object(parallel, "_available_memory_bytes", return_value=1 << 50),
            patch.object(parallel, "_env_max_workers", return_value=None),
            patch.object(parallel, "_cgroup_available_memory_bytes", return_value=None),
        ):
            self.assertEqual(_pool_worker_count(3, 1.0, None), 3)

    def test_cgroup_available_memory_parses_hierarchy(self) -> None:
        # Fakes the cgroup-v2 reads: the tightest ancestor's headroom
        # (memory.max - memory.current) binds. Leaf has 19000 free, its parent
        # only 7000, the root is unlimited -> the parent's 7000 wins.
        files = {
            "/proc/self/cgroup": "0::/a/b\n",
            "/sys/fs/cgroup/a/b/memory.max": "20000\n",
            "/sys/fs/cgroup/a/b/memory.current": "1000\n",
            "/sys/fs/cgroup/a/memory.max": "10000\n",
            "/sys/fs/cgroup/a/memory.current": "3000\n",
            "/sys/fs/cgroup/memory.max": "max\n",
        }
        with patch("builtins.open", _fake_fs_open(files)):
            self.assertEqual(_cgroup_available_memory_bytes(), 7000)

    def test_cgroup_unlimited_returns_none(self) -> None:
        # Every level reports `memory.max = max` (no limit) -> None, so the caller
        # cleanly falls back to the host bound.
        files = {
            "/proc/self/cgroup": "0::/a\n",
            "/sys/fs/cgroup/a/memory.max": "max\n",
            "/sys/fs/cgroup/memory.max": "max\n",
        }
        with patch("builtins.open", _fake_fs_open(files)):
            self.assertIsNone(_cgroup_available_memory_bytes())

    def test_cgroup_parses_v2_line_amid_v1_lines(self) -> None:
        # Hybrid /proc/self/cgroup: v1 controller lines are skipped and the `0::`
        # unified line drives the lookup (5000 - 1000 = 4000 headroom).
        files = {
            "/proc/self/cgroup": "3:cpu:/legacy\n0::/a\n",
            "/sys/fs/cgroup/a/memory.max": "5000\n",
            "/sys/fs/cgroup/a/memory.current": "1000\n",
            "/sys/fs/cgroup/memory.max": "max\n",
        }
        with patch("builtins.open", _fake_fs_open(files)):
            self.assertEqual(_cgroup_available_memory_bytes(), 4000)


def _thread_counts() -> list[int]:
    return [lib["num_threads"] for lib in threadpoolctl.threadpool_info()]


class InitWorkerTest(TestCase):
    def test_caps_the_blas_libraries_already_loaded(self) -> None:
        # A worker the pool restarts has numpy loaded before this runs, so the
        # env pin alone comes too late.
        with (
            patch.dict("os.environ", clear=False),
            patch.object(threadpoolctl, "threadpool_limits") as limits,
        ):
            parallel._init_worker()
        limits.assert_called_once_with(limits=1)

    def test_logs_when_threadpoolctl_fails(self) -> None:
        with (
            patch.dict("os.environ", clear=False),
            patch.object(
                threadpoolctl,
                "threadpool_limits",
                side_effect=AttributeError("cannot introspect this BLAS"),
            ),
            self.assertLogs(parallel.__name__, level="DEBUG") as logs,
        ):
            parallel._init_worker()
        self.assertIn("cannot introspect this BLAS", logs.output[0])


class SingleThreadedBlasTest(TestCase):
    def test_limits_threads_only_during_the_call(self) -> None:
        before = _thread_counts()
        self.assertTrue(before, "threadpoolctl found no BLAS/OpenMP library")
        with patch.dict("os.environ", clear=False) as env:
            env.pop("OMP_NUM_THREADS", None)
            with single_threaded_blas():
                during = _thread_counts()
        self.assertEqual(during, [1] * len(before))
        self.assertEqual(_thread_counts(), before)

    def test_respects_caller_omp_num_threads(self) -> None:
        before = _thread_counts()
        with patch.dict("os.environ", {"OMP_NUM_THREADS": "3"}):
            with single_threaded_blas():
                during = _thread_counts()
        self.assertEqual(during, before)

    def test_overlapping_blocks_restore_once_at_the_last_exit(self) -> None:
        """Fits in two threads can exit out of order; the first to exit must not
        restore the thread count under the other."""
        state = {"threads": 8, "limits": 0}

        class FakeLimits:
            """A process-wide thread count, set on creation and restored later."""

            def __init__(self, limits: int) -> None:
                state["limits"] += 1
                self._saved = state["threads"]
                state["threads"] = limits

            def restore_original_limits(self) -> None:
                state["threads"] = self._saved

            def __enter__(self) -> "FakeLimits":
                return self

            def __exit__(self, *exc: object) -> None:
                self.restore_original_limits()

        first, second = single_threaded_blas(), single_threaded_blas()
        with (
            patch.dict("os.environ", clear=False) as env,
            patch.object(threadpoolctl, "threadpool_limits", FakeLimits),
        ):
            env.pop("OMP_NUM_THREADS", None)
            first.__enter__()
            second.__enter__()
            first.__exit__(None, None, None)
            self.assertEqual(state["threads"], 1)
            second.__exit__(None, None, None)
        self.assertEqual(state, {"threads": 8, "limits": 1})

    def test_runs_unlimited_when_threadpoolctl_fails(self) -> None:
        ran = False
        with (
            patch.dict("os.environ", clear=False) as env,
            patch.object(
                threadpoolctl,
                "threadpool_limits",
                side_effect=AttributeError("cannot introspect this BLAS"),
            ),
            self.assertLogs(parallel.__name__, level="DEBUG") as logs,
        ):
            env.pop("OMP_NUM_THREADS", None)
            with single_threaded_blas():
                ran = True
        self.assertTrue(ran)
        self.assertIn("cannot introspect this BLAS", logs.output[0])


class _RaisesOnDelete:
    def __del__(self) -> None:
        raise RuntimeError("an unrelated unraisable error")


class QuietLibraryScanTest(TestCase):
    def test_a_library_that_cannot_be_reopened_is_logged_not_printed(self) -> None:
        """A library threadpoolctl can't re-open never prints. Before 3.8 the
        OSError comes from a C callback, where it could only surface as
        "Exception ignored" on stderr; from 3.8 on Linux it reaches the caller's
        except. Either way it goes to the debug log."""

        def blas_block() -> None:
            with single_threaded_blas():
                pass

        for name, run in (
            ("single_threaded_blas", blas_block),
            ("_init_worker", parallel._init_worker),
        ):
            stderr = io.StringIO()
            with (
                self.subTest(name),
                patch.dict("os.environ", clear=False) as env,
                patch.object(
                    threadpoolctl.ThreadpoolController,
                    "_make_controller_from_path",
                    side_effect=OSError("dlopen() error"),
                ) as reopen,
                contextlib.redirect_stderr(stderr),
                self.assertLogs(parallel.logger, level="DEBUG") as logs,
            ):
                env.pop("OMP_NUM_THREADS", None)
                run()
            self.assertTrue(reopen.called)
            self.assertNotIn("Exception ignored", stderr.getvalue())
            self.assertIn("dlopen() error", "\n".join(logs.output))

    def test_restores_the_previous_hook_on_exit_and_on_error(self) -> None:
        original = sys.unraisablehook
        with parallel._quiet_library_scan():
            self.assertIsNot(sys.unraisablehook, original)
        self.assertIs(sys.unraisablehook, original)
        with self.assertRaises(RuntimeError), parallel._quiet_library_scan():
            raise RuntimeError("an error inside the block")
        self.assertIs(sys.unraisablehook, original)

    def test_other_unraisable_errors_still_reach_the_previous_hook(self) -> None:
        seen: list[BaseException | None] = []
        with patch.object(sys, "unraisablehook", lambda u: seen.append(u.exc_value)):
            with parallel._quiet_library_scan():
                doomed = _RaisesOnDelete()
                del doomed
        self.assertEqual([type(error) for error in seen], [RuntimeError])


def _read_pinned_workers(_: object) -> str | None:
    return os.environ.get("SCMTOOLS_MAX_WORKERS")


class MapPinnedTest(TestCase):
    """With `SCMTOOLS_MAX_WORKERS=1` set, as the suite expects, `map_pinned` runs
    the in-process serial stand-in and still exercises the pin and its restore."""

    def test_maps_worker_over_items_in_order(self) -> None:
        self.assertEqual(map_pinned(_double, [1, 2, 3, 4]), [2, 4, 6, 8])

    def test_empty_items_returns_empty(self) -> None:
        self.assertEqual(map_pinned(_double, []), [])

    def test_pins_workers_serial_inside_the_task(self) -> None:
        self.assertEqual(map_pinned(_read_pinned_workers, [0, 0, 0]), ["1", "1", "1"])

    def test_restores_ambient_env_after_running(self) -> None:
        prev = os.environ.get("SCMTOOLS_MAX_WORKERS")
        map_pinned(_read_pinned_workers, [0, 0, 0])
        self.assertEqual(os.environ.get("SCMTOOLS_MAX_WORKERS"), prev)

    def test_max_workers_caps_the_pool(self) -> None:
        with patch.object(parallel, "create_pool", wraps=create_pool) as pool:
            map_pinned(_double, [1, 2, 3], max_workers=2)
        pool.assert_called_once_with(3, max_workers=2)
