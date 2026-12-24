# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Process pools and BLAS thread limits."""

from __future__ import annotations

import contextlib
import logging
import multiprocessing
import os
import sys
import threading
from multiprocessing.pool import Pool
from multiprocessing.reduction import ForkingPickler
from types import TracebackType
from typing import (
    Any,
    Callable,
    Generator,
    Iterable,
    List,
    Optional,
    Protocol,
    Sequence,
    Type,
    TypeVar,
)

import joblib
import threadpoolctl


logger: logging.Logger = logging.getLogger(__name__)

_T = TypeVar("_T")
_R = TypeVar("_R")

mp = multiprocessing.get_context("spawn")

_blas_lock = threading.Lock()
_blas_depth = 0
_blas_limits: threadpoolctl.threadpool_limits | None = None


def _from_library_scan(tb: TracebackType | None) -> bool:
    while tb is not None:
        code = tb.tb_frame.f_code
        if (
            code.co_name == "match_library_callback"
            and code.co_filename == threadpoolctl.__file__
        ):
            return True
        tb = tb.tb_next
    return False


@contextlib.contextmanager
def _quiet_library_scan() -> Generator[None, None, None]:
    """Drops threadpoolctl's library re-open errors for the block.

    Before 3.8, threadpoolctl re-opens each loaded BLAS/OpenMP library on
    Linux from a C callback, so an `OSError` there can't propagate: Python
    prints it as "Exception ignored" and threadpoolctl skips that library. From
    3.8 it re-opens them from Python, and the error reaches the caller instead.
    Other unraisable errors still reach the previous hook."""
    previous = sys.unraisablehook

    def hook(unraisable: sys.UnraisableHookArgs) -> None:
        if isinstance(unraisable.exc_value, OSError) and _from_library_scan(
            unraisable.exc_traceback
        ):
            logger.debug("threadpoolctl skipped a library: %s", unraisable.exc_value)
            return
        previous(unraisable)

    sys.unraisablehook = hook
    try:
        yield
    finally:
        sys.unraisablehook = previous


@contextlib.contextmanager
def single_threaded_blas() -> Generator[None, None, None]:
    """Limits BLAS and OpenMP to one thread for the block, unless the caller set
    `OMP_NUM_THREADS`.

    SCMTools parallelizes across processes, so threads within one only
    oversubscribe the cores. Pool workers cap themselves at one thread in
    `_init_worker`, so a serial fit matches a pooled one only at one thread too.
    The limit is process-wide, so blocks overlapping in several threads share it
    and the last to exit restores the caller's thread counts."""
    global _blas_depth, _blas_limits
    with _blas_lock:
        if _blas_depth == 0 and "OMP_NUM_THREADS" not in os.environ:
            try:
                with _quiet_library_scan():
                    _blas_limits = threadpoolctl.threadpool_limits(limits=1)
            except Exception:
                # Some BLAS builds can't be introspected; fit without the limit.
                logger.debug("threadpoolctl could not limit BLAS", exc_info=True)
                _blas_limits = None
        _blas_depth += 1
    try:
        yield
    finally:
        with _blas_lock:
            _blas_depth -= 1
            if _blas_depth == 0 and _blas_limits is not None:
                _blas_limits.restore_original_limits()
                _blas_limits = None


# Baseline scientific-Python worker reserve, before serialized task state.
_WORKER_MEM_RESERVE_BYTES: int = 2 * 1024**3

_SERIAL_POOL_THRESHOLD: int = 2

_MAX_WORKERS_ENV: str = "SCMTOOLS_MAX_WORKERS"


def _env_max_workers() -> Optional[int]:
    """The `SCMTOOLS_MAX_WORKERS` worker cap if set to a valid positive int, else
    `None` (unset / unparseable -> no env cap). Values below 1 clamp to 1."""
    raw = os.environ.get(_MAX_WORKERS_ENV)
    if raw is None:
        return None
    try:
        return max(1, int(raw))
    except ValueError:
        return None


# BLAS / OpenMP thread-limit env vars, pinned to "1" inside each pool worker so
# that N workers don't each run ~cpu_count BLAS threads (oversubscription).
_THREAD_LIMIT_VARS: tuple[str, ...] = (
    "OMP_NUM_THREADS",
    "OPENBLAS_NUM_THREADS",
    "MKL_NUM_THREADS",
    "NUMEXPR_NUM_THREADS",
)


class _PoolContext(Protocol):
    """Ordered mapping and lifecycle shared by serial and spawned pools."""

    def imap(
        self, func: Callable[[Any], Any], iterable: Iterable[Any]
    ) -> Iterable[Any]: ...

    def __enter__(self) -> "_PoolContext": ...

    def __exit__(
        self,
        exc_type: Optional[Type[BaseException]],
        exc_val: Optional[BaseException],
        exc_tb: Optional[TracebackType],
    ) -> None: ...


class _SerialPool:
    """Eager mapping in the caller's process."""

    def __enter__(self) -> "_SerialPool":
        return self

    def __exit__(
        self,
        exc_type: Optional[Type[BaseException]],
        exc_val: Optional[BaseException],
        exc_tb: Optional[TracebackType],
    ) -> None:
        return None

    def imap(self, func: Callable[[Any], Any], iterable: Iterable[Any]) -> List[Any]:
        return [func(x) for x in iterable]

    map = imap


class _ChunkedPool:
    """Pool adapter with a default chunk size."""

    def __init__(self, pool: Pool, chunksize: int) -> None:
        self._pool = pool
        self._chunksize = chunksize

    def __enter__(self) -> "_ChunkedPool":
        self._pool.__enter__()
        return self

    def __exit__(
        self,
        exc_type: Optional[Type[BaseException]],
        exc_val: Optional[BaseException],
        exc_tb: Optional[TracebackType],
    ) -> None:
        self._pool.__exit__(exc_type, exc_val, exc_tb)

    def imap(
        self,
        func: Callable[[Any], Any],
        iterable: Iterable[Any],
        chunksize: Optional[int] = None,
    ) -> Iterable[Any]:
        return self._pool.imap(func, iterable, chunksize or self._chunksize)

    def __getattr__(self, name: str) -> Any:
        return getattr(self._pool, name)


def _init_worker(
    initializer: Callable[..., None] | None = None,
    initargs: tuple[Any, ...] = (),
) -> None:
    """Pin worker threads and nested inference, then initialize task state.

    Writes the worker's own environment only; the parent's is never changed."""
    for var in _THREAD_LIMIT_VARS:
        os.environ[var] = "1"
    # A spawned worker imports numpy when it loads this module, before this
    # runs, so the env pin is too late for the libraries already loaded; cap
    # them directly.
    try:
        with _quiet_library_scan():
            threadpoolctl.threadpool_limits(limits=1)
    except Exception:
        # Some BLAS builds can't be introspected; the env pin still covers the rest.
        logger.debug("threadpoolctl could not limit BLAS", exc_info=True)
    os.environ[_MAX_WORKERS_ENV] = "1"
    if initializer is not None:
        initializer(*initargs)


def _available_memory_bytes() -> int:
    """Best-effort available system memory (Linux, ``/proc/meminfo`` MemAvailable).
    Falls back to an effectively-unbounded value if it can't be read, so the
    memory cap simply no-ops rather than over-throttling."""
    try:
        with open("/proc/meminfo") as f:
            for line in f:
                if line.startswith("MemAvailable:"):
                    return int(line.split()[1]) * 1024  # kB -> bytes
    except OSError:
        pass
    return 1 << 60


# Root of the cgroup-v2 unified hierarchy.
_CGROUP_ROOT: str = "/sys/fs/cgroup"


def _cgroup_available_memory_bytes() -> Optional[int]:
    """Free memory headroom (bytes) under the process's cgroup-v2 memory limit: the
    min of ``memory.max - memory.current`` over the process's cgroup and its
    ancestors, or ``None`` when unlimited / unreadable / not cgroup-v2.

    ``_available_memory_bytes`` (``/proc/meminfo``) reports the HOST and is blind to
    a cgroup limit, so inside a memory-capped container on a many-core host the pool
    can be sized to the host and OOM-killed. Subtracting ``memory.current``
    (headroom, not the raw ceiling) accounts for the parent's resident RSS."""
    try:
        with open("/proc/self/cgroup") as f:
            # cgroup-v2 unified line is `0::/<path>`; skip any v1 controller lines.
            rel = next((ln[3:].strip() for ln in f if ln.startswith("0::")), None)
    except OSError:
        return None
    if rel is None:
        return None
    headroom: Optional[int] = None
    d = os.path.normpath(os.path.join(_CGROUP_ROOT, rel.lstrip("/")))
    while True:
        try:
            with open(os.path.join(d, "memory.max")) as f:
                raw = f.read().strip()
            if raw != "max":
                with open(os.path.join(d, "memory.current")) as f:
                    current = int(f.read().strip())
                free = max(0, int(raw) - current)
                headroom = free if headroom is None else min(headroom, free)
        except (OSError, ValueError):
            pass
        parent = os.path.dirname(d)
        if d == _CGROUP_ROOT or parent == d:
            break
        d = parent
    return headroom


def _pool_worker_count(
    num_tasks: int,
    cpu_fraction: float,
    max_workers: Optional[int],
    worker_memory_bytes: int = _WORKER_MEM_RESERVE_BYTES,
) -> int:
    """Bound workers by tasks, CPU, memory headroom, and caller caps."""
    # `mp.cpu_count` reports the host; joblib's also honors CPU affinity and a
    # container's CPU limit.
    by_cpu = min(round(mp.cpu_count() * cpu_fraction), joblib.cpu_count())
    avail_mem = _available_memory_bytes()
    cgroup_mem = _cgroup_available_memory_bytes()
    if cgroup_mem is not None:
        avail_mem = min(avail_mem, cgroup_mem)
    by_mem = max(1, avail_mem // max(_WORKER_MEM_RESERVE_BYTES, worker_memory_bytes))
    n = min(by_cpu, num_tasks, by_mem)
    env_cap = _env_max_workers()
    if env_cap is not None:
        n = min(n, env_cap)
    if max_workers is not None:
        n = min(n, max_workers)
    return max(1, n)


def create_pool(
    num_tasks: int,
    cpu_fraction: float = 0.50,
    max_workers: Optional[int] = None,
    *,
    initializer: Callable[..., None] | None = None,
    initargs: tuple[Any, ...] = (),
) -> _PoolContext:
    """Create a bounded pool; child processes and tiny jobs stay serial.

    Workers are bounded by tasks, `cpu_fraction` of the cores, the CPUs this
    process may use (`joblib.cpu_count`), host and cgroup memory headroom,
    `SCMTOOLS_MAX_WORKERS` and `max_workers`, whichever is smallest. Initializer
    state increases the memory estimate, not an RSS guarantee. Initializers run in
    workers only, with BLAS and nested inference capped at one. The caller's
    `os.environ` is not modified.
    """
    if (
        num_tasks <= _SERIAL_POOL_THRESHOLD
        or multiprocessing.current_process().name != "MainProcess"
    ):
        return _SerialPool()

    workers = _pool_worker_count(num_tasks, cpu_fraction, max_workers)
    if workers <= 1:
        return _SerialPool()
    if initargs:
        state_bytes = len(ForkingPickler.dumps(initargs))
        workers = _pool_worker_count(
            num_tasks,
            cpu_fraction,
            max_workers,
            _WORKER_MEM_RESERVE_BYTES + state_bytes,
        )
        if workers <= 1:
            return _SerialPool()
    pool = mp.Pool(
        processes=workers,
        initializer=_init_worker,
        initargs=(initializer, initargs),
        maxtasksperchild=100,
    )
    chunksize = max(1, num_tasks // (workers * 4))
    return _ChunkedPool(pool, chunksize)


def _pinned_call(packed: tuple[Callable[[_T], _R], _T]) -> _R:
    """Runs one `map_pinned` task with `SCMTOOLS_MAX_WORKERS=1`, so the task's own
    inference pool degrades to its serial stand-in and no nested pool is spawned.

    Restores the prior value afterwards. In a pool subprocess that is a no-op, but
    when `create_pool` returns its serial stand-in this body runs in the parent,
    and a leaked pin would cap every later `create_pool` in the process at one
    worker."""
    worker, item = packed
    prev = os.environ.get(_MAX_WORKERS_ENV)
    os.environ[_MAX_WORKERS_ENV] = "1"
    try:
        return worker(item)
    finally:
        if prev is None:
            os.environ.pop(_MAX_WORKERS_ENV, None)
        else:
            os.environ[_MAX_WORKERS_ENV] = prev


def map_pinned(
    worker: Callable[[_T], _R],
    items: Sequence[_T],
    max_workers: Optional[int] = None,
) -> list[_R]:
    """Maps `worker` over independent `items` across a pool whose tasks each run
    their own inference serially.

    The pool parallelizes the outer loop (for example, benchmark replications)
    instead of the donors within one fit. It is sized by
    `create_pool`, so tiny task counts and `SCMTOOLS_MAX_WORKERS=1` run in
    process with no spawn.

    Args:
        worker: Must be importable (module-level, picklable) and take a single
            picklable argument, because the pool spawns worker processes.
        items: The task arguments. Tasks must be independent and deterministic
            given their argument: each spawned worker has its own global RNG, so a
            task drawing unseeded global randomness would differ from a serial run.
        max_workers: Caps the pool on top of `create_pool`'s own bounds.

    Returns:
        The results, in `items` order.
    """
    items = list(items)
    if not items:
        return []
    packed = [(worker, item) for item in items]
    with create_pool(len(items), max_workers=max_workers) as pool:
        return list(pool.imap(_pinned_call, packed))
