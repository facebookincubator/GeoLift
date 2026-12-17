# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Helpers that are neither pools nor statistics: dates, resampling, report
output and renamed-name shims."""

from __future__ import annotations

import functools
import logging
import math
import os
import sys
import threading
import warnings
from datetime import date, datetime, timedelta
from typing import Callable, Optional, ParamSpec, TypeVar, Union

import numpy as np
import pandas as pd
from pandas import ArrowDtype

from ..exceptions import SCMToolsWarning


_P = ParamSpec("_P")
_R = TypeVar("_R")


def _renamed(func: Callable[_P, _R], old_name: str) -> Callable[_P, _R]:
    """`func` under its old camelCase name, warning `FutureWarning` on each call."""
    message = (
        f"{old_name} is deprecated and will be removed in a future release; "
        f"use {func.__name__} instead."
    )

    @functools.wraps(func)
    def alias(*args: _P.args, **kwargs: _P.kwargs) -> _R:
        warnings.warn(message, FutureWarning, stacklevel=2)
        return func(*args, **kwargs)

    alias.__doc__ = message
    return alias


def sign(x: Union[int, float]) -> str:
    if x > 0:
        return "+"
    elif x < 0:
        return "-"
    else:
        return ""


def date_add(ds: str, days_difference: int) -> str:
    return datetime.strftime(
        datetime.strptime(ds, "%Y-%m-%d") + timedelta(days=days_difference),
        "%Y-%m-%d",
    )


dateAdd = _renamed(date_add, "dateAdd")


def today(n: int = 0) -> str:
    # pyrefly: ignore [bad-argument-type]
    return date_add(datetime.strftime(date.today(), "%Y-%m-%d"), n)


def format_ci_interval(
    lower: float,
    upper: float,
    fmt: str = ".4f",
    open_ends: tuple[str, str] = ("-inf", "inf"),
) -> str:
    """`[lo, hi]`, with a ROUND bracket and `open_ends` (`-inf` / `inf`) on an open
    side.

    A one-sided interval is half-open, so rendering it inside square brackets
    reads as a two-sided interval that merely happens to be very wide. `fmt` is
    the format spec applied to the FINITE side only (`",.2f"`, `".4%"`, ...), so
    the same helper serves an absolute and a percentage readout.

    `NaN` is not treated as open: it means the engine could not localize that
    bound, which differs from an intentionally open side.
    """
    open_lower, open_upper = math.isinf(lower), math.isinf(upper)
    low = open_ends[0] if open_lower else format(lower, fmt)
    high = open_ends[1] if open_upper else format(upper, fmt)
    return f"{'(' if open_lower else '['}{low}, {high}{')' if open_upper else ']'}"


def resample_data_frame(
    df: pd.DataFrame,
    unit_id_var: Optional[str] = None,
    seed: int = 1984,
) -> pd.DataFrame:
    """Resample a dataframe by unit_id_var (with replacement) for bootstrap.

    Draws from a private `RandomState(seed)`, so numpy's global RNG is left as
    the caller set it.
    """
    rng = np.random.RandomState(seed)

    if unit_id_var:
        if unit_id_var not in df.columns:
            raise ValueError(
                f"Variable {unit_id_var} is not in dataframe. Resampling failed."
            )
        dids = pd.DataFrame(
            {
                unit_id_var: rng.choice(
                    df[unit_id_var].unique(),
                    size=df[unit_id_var].nunique(),
                    replace=True,
                )
            }
        )
        # Re-name to ensure each unit is uniquely named; private column names
        # cannot collide with the frame's own.
        copy = dids.groupby(unit_id_var).cumcount()
        dids["_scmtools_new_id"] = dids[unit_id_var] + "_" + copy.astype(str)

        return (
            pd.merge(df, dids, on=[unit_id_var])
            .drop(columns=[unit_id_var])
            .rename(columns={"_scmtools_new_id": unit_id_var})
        ).reset_index(drop=True)

    return df.sample(n=len(df), replace=True, random_state=rng)


resampleDataFrame = _renamed(resample_data_frame, "resampleDataFrame")


def get_default_file_path() -> str:
    """Returns the folder figures are saved to by default: a dated `scm_output_`
    folder in the current working directory."""
    return os.path.join(os.getcwd(), f"scm_output_{today()}")


getDefaultFilePath = _renamed(get_default_file_path, "getDefaultFilePath")


def arrow_to_numpy(df: pd.DataFrame) -> pd.DataFrame:
    for col in df.columns:
        if isinstance(df[col].dtype, ArrowDtype):
            df[col] = df[col].to_numpy()
    return df


REPORT_LOGGER_NAME: str = f"{__name__.rsplit('.', 2)[0]}.report"

_report_lock = threading.Lock()


class _StdoutHandler(logging.StreamHandler):
    """Writes to the `sys.stdout` current at emit time, so `redirect_stdout` and
    notebook capture see report output where they saw `print` output."""

    # Checked by attribute rather than `isinstance`, so a reloaded module (notebook
    # autoreload) recognizes the handler it attached before and adds no second one.
    is_scmtools_report: bool = True

    def emit(self, record: logging.LogRecord) -> None:
        self.stream = sys.stdout
        super().emit(record)


def _report_logger() -> logging.Logger:
    """The `REPORT_LOGGER_NAME` logger, given its stdout handler on first use.

    It does not propagate, so a caller who also configures the root logger does
    not see each line twice. A level the caller set before first use is kept."""
    logger = logging.getLogger(REPORT_LOGGER_NAME)
    with _report_lock:
        if not any(getattr(h, "is_scmtools_report", False) for h in logger.handlers):
            handler = _StdoutHandler()
            handler.setFormatter(logging.Formatter("%(message)s"))
            logger.addHandler(handler)
            logger.propagate = False
            if logger.level == logging.NOTSET:
                logger.setLevel(logging.INFO)
    return logger


def vprint(*args: object, verbose: bool = True) -> None:
    """Reports `args`, joined by spaces as `print` joins them, when `verbose`.

    The line goes to stdout through the `REPORT_LOGGER_NAME` logger at INFO, so a
    caller can silence it with `logging.getLogger(REPORT_LOGGER_NAME).setLevel(
    logging.WARNING)` or capture it with a handler of their own."""
    if verbose:
        _report_logger().info(" ".join(map(str, args)))


_PACKAGE_DIR: str = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
_CALLER_DIRS: tuple[str, ...] = tuple(
    os.path.join(_PACKAGE_DIR, name) + os.sep for name in ("tests", "benchmarks")
)


def _inside_package(filename: str) -> bool:
    path = os.path.abspath(filename)
    return path.startswith(_PACKAGE_DIR + os.sep) and not path.startswith(_CALLER_DIRS)


def warn_caller(message: str, category: type[Warning] = SCMToolsWarning) -> None:
    """Warns `message` at the first stack frame outside the package, so the
    warning names the caller's line however deep inside SCMTools it was raised.

    The package's `tests/` and `benchmarks/` count as callers. Python 3.12's
    `warnings.warn(skip_file_prefixes=...)` does the same, but the release
    supports 3.11."""
    frame = sys._getframe(1)
    stacklevel = 2
    while frame.f_back is not None and _inside_package(frame.f_code.co_filename):
        frame = frame.f_back
        stacklevel += 1
    warnings.warn(message, category, stacklevel=stacklevel)


def print_df(
    df: pd.DataFrame, text: str, decimals: int = 2, verbose: bool = True
) -> None:
    numeric = df.select_dtypes("number").columns
    vprint(
        f"\n{text}: \n",
        df.round({column: decimals for column in numeric}).to_string(index=True),
        verbose=verbose,
    )
