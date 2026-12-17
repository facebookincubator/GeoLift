# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
from __future__ import annotations

import importlib
import io
import logging
import os
import sys
import warnings
from contextlib import redirect_stdout
from unittest import TestCase

import numpy as np
import pandas as pd
import plotly.io as pio
import threadpoolctl

from ..exceptions import _PACKAGE_TAG, InferenceWarning, SCMToolsWarning
from ..utils import main, parallel, plots
from ..utils.main import (
    arrow_to_numpy,
    date_add,
    REPORT_LOGGER_NAME,
    resample_data_frame,
    sign,
    vprint,
    warn_caller,
)
from ..utils.sc_objectives import calculate_errors


def _thread_counts() -> list[int]:
    return [lib["num_threads"] for lib in threadpoolctl.threadpool_info()]


class TestWarnCaller(TestCase):
    """`warn_caller` attributes the warning to the first frame outside the
    package, so a warning raised deep in SCMTools names the caller's line."""

    def test_skips_package_frames(self) -> None:
        with self.assertWarnsRegex(SCMToolsWarning, "using squared error") as cm:
            calculate_errors(np.zeros(2), np.ones(2), "bogus")
        self.assertEqual(cm.filename, __file__)

    def test_direct_call_names_the_caller_and_takes_a_category(self) -> None:
        with self.assertWarns(InferenceWarning) as cm:
            warn_caller("note", InferenceWarning)
        self.assertEqual(cm.filename, __file__)
        self.assertEqual(str(cm.warning), f"{_PACKAGE_TAG}: note")

    def test_shows_under_a_filter_that_ignores_user_warnings(self) -> None:
        # Some notebook kernels install this filter at startup.
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("default")
            warnings.filterwarnings("ignore", category=UserWarning)
            warn_caller("note")
        self.assertEqual([str(w.message) for w in caught], [f"{_PACKAGE_TAG}: note"])


class TestSign(TestCase):
    """Verify sign() returns the correct prefix string for numeric values."""

    def test_positive(self) -> None:
        """Positive numbers should return '+'."""
        self.assertEqual(sign(5), "+")

    def test_negative(self) -> None:
        """Negative numbers should return '-'."""
        self.assertEqual(sign(-3), "-")

    def test_zero(self) -> None:
        """Zero should return an empty string (no sign prefix)."""
        self.assertEqual(sign(0), "")


class TestDateAdd(TestCase):
    """Verify date_add() correctly adds/subtracts days from a date string."""

    def test_add_days(self) -> None:
        """Adding a positive number of days advances the date."""
        self.assertEqual(date_add("2024-01-01", 10), "2024-01-11")

    def test_subtract_days(self) -> None:
        """Adding a negative number of days moves the date backwards."""
        self.assertEqual(date_add("2024-01-15", -5), "2024-01-10")

    def test_cross_month_boundary(self) -> None:
        """Date arithmetic should correctly cross month boundaries."""
        self.assertEqual(date_add("2024-01-31", 1), "2024-02-01")

    def test_zero_days(self) -> None:
        """Adding zero days returns the same date unchanged."""
        self.assertEqual(date_add("2024-06-15", 0), "2024-06-15")


def _global_seed_resample(
    df: pd.DataFrame, unit_id_var: str | None, seed: int
) -> pd.DataFrame:
    """Reference resample drawn from numpy's global RNG; `resample_data_frame`
    must reproduce its draws without touching that RNG."""
    np.random.seed(seed)
    if unit_id_var is None:
        return df.sample(n=len(df), replace=True)
    units = df[unit_id_var].unique()
    dids = pd.DataFrame(
        {unit_id_var: np.random.choice(units, size=len(units), replace=True)}
    )
    dids["ct"] = dids.groupby(unit_id_var).cumcount()
    dids["new_id"] = dids[unit_id_var] + "_" + dids["ct"].astype(str)
    return (
        pd.merge(df, dids.drop(columns=["ct"]), on=[unit_id_var])
        .drop(columns=[unit_id_var])
        .rename(columns={"new_id": unit_id_var})
    ).reset_index(drop=True)


class TestResampleDataFrame(TestCase):
    """Verify resample_data_frame() performs bootstrap resampling correctly,
    both row-level and unit-level (block bootstrap)."""

    def test_resample_without_unit(self) -> None:
        """Row-level resampling should preserve the number of rows."""
        df = pd.DataFrame({"a": range(100), "b": range(100)})
        result = resample_data_frame(df, seed=42)
        self.assertEqual(len(result), len(df))

    def test_resample_with_unit(self) -> None:
        """Unit-level resampling should resample whole units and preserve
        the total number of unit-date rows."""
        df = pd.DataFrame(
            {
                "unit": ["A", "A", "B", "B", "C", "C"],
                "ds": [1, 2, 1, 2, 1, 2],
                "value": [10, 20, 30, 40, 50, 60],
            }
        )
        result = resample_data_frame(df, unit_id_var="unit", seed=42)
        # Should have same total number of unit-date combinations
        # (3 unique units * 2 dates each = 6 rows)
        self.assertEqual(len(result), 6)
        # unit column should still exist
        self.assertIn("unit", result.columns)

    def test_resample_missing_unit_column_raises(self) -> None:
        """Referencing a non-existent unit column should raise ValueError."""
        df = pd.DataFrame({"a": [1, 2, 3]})
        with self.assertRaises(ValueError):
            resample_data_frame(df, unit_id_var="nonexistent")

    def test_resample_reproducible(self) -> None:
        """The same seed should produce identical resampled DataFrames."""
        df = pd.DataFrame({"a": range(50)})
        r1 = resample_data_frame(df, seed=99)
        r2 = resample_data_frame(df, seed=99)
        pd.testing.assert_frame_equal(r1, r2)

    def test_leaves_global_rng_alone_and_keeps_the_draws(self) -> None:
        df = pd.DataFrame(
            {"unit": [f"u{i}" for i in range(8) for _ in range(2)], "v": range(16)}
        )
        np.random.seed(7)
        global_state = np.random.get_state(legacy=False)["state"]["key"].copy()
        by_unit = resample_data_frame(df, unit_id_var="unit", seed=3)
        by_row = resample_data_frame(df, seed=3)
        np.testing.assert_array_equal(
            np.random.get_state(legacy=False)["state"]["key"], global_state
        )
        pd.testing.assert_frame_equal(by_unit, _global_seed_resample(df, "unit", 3))
        pd.testing.assert_frame_equal(by_row, _global_seed_resample(df, None, 3))


class TestArrowToNumpy(TestCase):
    """Verify arrow_to_numpy() converts Arrow-backed dtypes to NumPy-backed dtypes."""

    def test_regular_df_unchanged(self) -> None:
        """A DataFrame already using NumPy dtypes should pass through unchanged."""
        df = pd.DataFrame({"a": [1, 2, 3], "b": [4.0, 5.0, 6.0]})
        result = arrow_to_numpy(df)
        pd.testing.assert_frame_equal(result, df)


class TestVprint(TestCase):
    """`vprint` writes what `print` wrote, to stdout, through the report logger."""

    def _report(self, *args: object, verbose: bool = True) -> str:
        buf = io.StringIO()
        with redirect_stdout(buf):
            vprint(*args, verbose=verbose)
        return buf.getvalue()

    def test_verbose_writes_the_print_line_to_stdout(self) -> None:
        self.assertEqual(self._report("a", 1, "b"), "a 1 b\n")
        self.assertEqual(self._report(), "\n")

    def test_not_verbose_writes_nothing(self) -> None:
        self.assertEqual(self._report("hello", verbose=False), "")

    def test_report_logger_level_silences_it(self) -> None:
        logger = logging.getLogger(REPORT_LOGGER_NAME)
        level = logger.level
        logger.setLevel(logging.WARNING)
        try:
            self.assertEqual(self._report("hello"), "")
        finally:
            logger.setLevel(level)

    def test_records_reach_a_caller_handler_without_propagating(self) -> None:
        self.assertFalse(main._report_logger().propagate)
        with (
            self.assertLogs(REPORT_LOGGER_NAME, level="INFO") as logs,
            redirect_stdout(io.StringIO()),
        ):
            vprint("captured")
        self.assertEqual(logs.records[0].getMessage(), "captured")


class ImportSideEffectsTest(TestCase):
    """Importing SCMTools must leave warning filters, BLAS threads and plotly's
    default template as the caller set them."""

    def test_reimport_changes_no_global_state(self) -> None:
        modules = [main.__name__, parallel.__name__, plots.__name__]
        saved = {name: sys.modules[name] for name in modules}
        filters = list(warnings.filters)
        threads = _thread_counts()
        template = pio.templates.default
        pio.templates.default = "simple_white"
        try:
            for name in modules:
                sys.modules.pop(name)
            for name in modules:
                importlib.import_module(name)
            self.assertEqual(warnings.filters, filters)
            self.assertEqual(_thread_counts(), threads)
            self.assertEqual(pio.templates.default, "simple_white")
        finally:
            sys.modules.update(saved)
            pio.templates.default = template


class LazyOptionalImportsTest(TestCase):
    def test_models_import_without_plotting_or_linearmodels(self) -> None:
        package = main.__name__.rsplit(".", 2)[0]
        optional = {"plotly", "kaleido", "linearmodels"}

        def tracked(name: str) -> bool:
            return name.startswith(f"{package}.") or name.split(".")[0] in optional

        saved = {name: module for name, module in sys.modules.items() if tracked(name)}
        try:
            for name in saved:
                del sys.modules[name]
            for module in (
                "methods.sc_model",
                "methods.sdid_model",
                "methods.did_model",
                "methods.staggered_did_model",
                "methods.staggered_sdid_model",
            ):
                importlib.import_module(f"{package}.{module}")
            loaded = {name.split(".")[0] for name in sys.modules} & optional
            self.assertEqual(loaded, set())
        finally:
            for name in [name for name in sys.modules if tracked(name)]:
                del sys.modules[name]
            sys.modules.update(saved)


class DefaultFilePathTest(TestCase):
    def test_is_a_dated_folder_in_the_working_directory(self) -> None:
        path = main.get_default_file_path()
        self.assertEqual(os.path.dirname(path), os.getcwd())
        self.assertEqual(os.path.basename(path), f"scm_output_{main.today()}")
