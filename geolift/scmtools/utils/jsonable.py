# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Plain JSON values for SCMTools result objects.

One convention covers every value a JSON number cannot carry, so a reader can
tell an interval that is open from one that was never computed:

* `null` is unavailable: `None`, `NaN`, `pd.NA` and `NaT`. The record that
  holds the value carries the reason where one is known (an inference engine's
  `reason`, a design's `relative_reason`).
* The strings `"Infinity"` and `"-Infinity"` are unbounded: a one-sided
  interval's open side, or a rank-test interval that cannot reject at any
  effect. These are the strings Protocol Buffers' canonical JSON uses; Python's
  `float`, JavaScript's `Number` and Java's `Double.parseDouble` all read them.

`json.dumps(..., allow_nan=False)` on the output therefore never fails on a
number, and never writes a bare `NaN` or `Infinity` number.
"""

from __future__ import annotations

import datetime
import math
from collections.abc import Mapping
from typing import Any

import numpy as np
import pandas as pd

POSITIVE_INFINITY = "Infinity"
NEGATIVE_INFINITY = "-Infinity"


def _number(value: float) -> float | str | None:
    if math.isnan(value):
        return None
    if math.isinf(value):
        return POSITIVE_INFINITY if value > 0 else NEGATIVE_INFINITY
    return value


def frame_records(frame: pd.DataFrame) -> list[dict[str, Any]]:
    """Returns one JSON object per row, the index included as columns.

    A default `RangeIndex` is dropped; any other index becomes leading columns,
    named `index` when unnamed.
    """
    if not isinstance(frame.index, pd.RangeIndex) or frame.index.name is not None:
        frame = frame.reset_index()
    columns = [str(column) for column in frame.columns]
    return [
        {column: jsonable(value) for column, value in zip(columns, row)}
        for row in frame.itertuples(index=False, name=None)
    ]


def jsonable(value: object) -> Any:
    """Converts a value to plain JSON types under the module's convention.

    Args:
        value: Nested mappings, sequences, frames, series, scalars and dates.

    Returns:
        The value as dicts, lists, strings, numbers, booleans and `None`.

    Raises:
        TypeError: The value, or something nested in it, has no JSON form.
    """
    if value is None or value is pd.NA or value is pd.NaT:
        return None
    if isinstance(value, pd.DataFrame):
        return frame_records(value)
    if isinstance(value, pd.Series):
        return {str(key): jsonable(val) for key, val in value.items()}
    if isinstance(value, Mapping):
        return {str(key): jsonable(val) for key, val in value.items()}
    if isinstance(value, (list, tuple, np.ndarray)):
        return [jsonable(val) for val in value]
    if isinstance(value, (bool, np.bool_)):
        return bool(value)
    if isinstance(value, (int, np.integer)):
        return int(value)
    if isinstance(value, (float, np.floating)):
        return _number(float(value))
    if isinstance(value, str):
        return value
    if isinstance(value, (datetime.date, np.datetime64)):
        stamp = pd.Timestamp(value)
        return stamp.isoformat() if isinstance(stamp, pd.Timestamp) else None
    raise TypeError(f"cannot serialize {type(value).__name__} {value!r}.")


__all__ = ["NEGATIVE_INFINITY", "POSITIVE_INFINITY", "frame_records", "jsonable"]
