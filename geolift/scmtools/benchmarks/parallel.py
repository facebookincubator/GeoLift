# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Runner-level replication parallelism for the benchmark harnesses."""

from __future__ import annotations

from typing import Callable, Sequence, TypeVar

from ..utils.parallel import map_pinned

_T = TypeVar("_T")
_R = TypeVar("_R")


def parallel_reps(
    items: Sequence[_T], worker: Callable[[_T], _R], workers: int
) -> list[_R]:
    """Map `worker` over `items` (one independent replication each), returning
    results in `items` order.

    `workers <= 1` runs serially in-process (each fit uses SCMTools' own per-fit
    pool). `workers > 1` runs a runner pool over reps with each fit pinned
    serial-internal -- the efficient layout for the full sweep. Reps are
    independent, so the two paths are numerically identical. `worker` must be
    importable (module-level, picklable) for the pooled path.
    """
    if workers <= 1 or not items:
        return [worker(item) for item in items]
    return map_pinned(worker, items, max_workers=workers)
