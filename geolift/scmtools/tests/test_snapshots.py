# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Golden-snapshot regression tests.

Fits each scenario in `snapshot_scenarios` and compares the result frames
against committed golden CSVs in `tests/snapshots/`, so a refactor can be shown
to preserve behavior. One test method per scenario keeps each fit inside its own
timeout (the multi-treated SDID placebo refits are slow).

Tolerance is `rtol=1e-5, atol=1e-5` for most frames. Solver output drifts ~1e-7
(absolute) across machines / BLAS builds; on the near-zero placebo summary/quantile
stats that absolute floor dominates any relative bound, so `atol` absorbs it.
The SDID CI/SE frames (`*__cis_main`, `*__inference_comparison`,
`*__placebo_summary`) use the looser `_SDID_CI_RTOL` / `_SDID_CI_ATOL` band, while
the τ̂ point estimate stays pinned at 1e-5 via `*__estimated_effects`. Structural
regressions (sign flips, formula changes) are still caught.

Skipped under `SCMTOOLS_SKIP_ACADEMIC=1` (fits real datasets; slow). Regenerate
the goldens after an intended behavior change with `gen_snapshots.py`.
"""

import os
from pathlib import Path
from unittest import skipIf, skipUnless, TestCase

import pandas as pd

from . import snapshot_scenarios

_SNAP_DIR: Path = Path(__file__).resolve().parent / "snapshots"
_SKIP_ACADEMIC: bool = os.environ.get("SCMTOOLS_SKIP_ACADEMIC") == "1"
_NO_INTERNAL_DATA = "dataset not distributed with the public package"
_SKIP_REASON: str = (
    "SCMTOOLS_SKIP_ACADEMIC=1; skipping golden-snapshot tests for fast iteration"
)
_RTOL: float = 1e-5
_ATOL: float = 1e-5

# Looser band for the studentized SDID placebo CI/SE frames, kept until they are
# shown to hold at 1e-5 across build machines. The point estimate stays pinned at
# 1e-5 via the `*__estimated_effects` frames.
_SDID_CI_RTOL: float = 5e-2
_SDID_CI_ATOL: float = 1e-2
_SDID_CI_SUFFIXES: tuple[str, ...] = (
    "cis_main",
    "inference_comparison",
    "placebo_summary",
)


def _tol_for(name: str) -> tuple[float, float]:
    """Per-snapshot (rtol, atol): looser for the build-sensitive SDID CI/SE frames."""
    if name.startswith("sdid_") and name.endswith(_SDID_CI_SUFFIXES):
        return _SDID_CI_RTOL, _SDID_CI_ATOL
    return _RTOL, _ATOL


@skipIf(_SKIP_ACADEMIC, _SKIP_REASON)
class GoldenSnapshotTest(TestCase):
    """Compare freshly-fit result frames against committed goldens, one scenario
    per test method."""

    def _check(self, frames: dict[str, pd.DataFrame]) -> None:
        missing: list[str] = []
        for name, actual in frames.items():
            path = _SNAP_DIR / f"{name}.csv"
            if not path.exists():
                missing.append(name)
                continue
            with self.subTest(snapshot=name):
                golden = pd.read_csv(path, index_col=0)
                got = actual.copy()
                # CSV round-trips column labels as strings; align so the compare
                # is on values, not label dtype.
                got.columns = got.columns.astype(str)
                rtol, atol = _tol_for(name)
                pd.testing.assert_frame_equal(
                    got,
                    golden,
                    rtol=rtol,
                    atol=atol,
                    check_dtype=False,
                    check_names=False,
                )
        self.assertEqual(
            missing,
            [],
            f"missing golden files (regenerate via the gen_snapshots binary): {missing}",
        )

    def test_sc_abadie_et_al_2010(self) -> None:
        self._check(snapshot_scenarios.sc_abadie_et_al_2010())

    def test_sdid_abadie_et_al_2010(self) -> None:
        """n_treated = 1: placebo headline, jackknife skipped."""
        self._check(snapshot_scenarios.sdid_abadie_et_al_2010())

    @skipUnless(snapshot_scenarios._INTERNAL_DATA_DIR.is_dir(), _NO_INTERNAL_DATA)
    def test_sdid_cheng_hoekstra_2013_cohort2007(self) -> None:
        """n_treated = 4: placebo headline, jackknife runs but is discarded."""
        self._check(snapshot_scenarios.sdid_cheng_hoekstra_2013_cohort2007())

    @skipUnless(snapshot_scenarios._INTERNAL_DATA_DIR.is_dir(), _NO_INTERNAL_DATA)
    def test_sdid_cheng_hoekstra_2013_cohort2006(self) -> None:
        """n_treated = 11: jackknife headline, placebo is sensitivity-only."""
        self._check(snapshot_scenarios.sdid_cheng_hoekstra_2013_cohort2006())

    @skipUnless(snapshot_scenarios._INTERNAL_DATA_DIR.is_dir(), _NO_INTERNAL_DATA)
    def test_sdid_cheng_hoekstra_2013_cohort2006_bootstrap(self) -> None:
        self._check(snapshot_scenarios.sdid_cheng_hoekstra_2013_cohort2006_bootstrap())

    @skipUnless(snapshot_scenarios._INTERNAL_DATA_DIR.is_dir(), _NO_INTERNAL_DATA)
    def test_asdid_cheng_hoekstra_2013_cohort2006_bootstrap(self) -> None:
        self._check(snapshot_scenarios.asdid_cheng_hoekstra_2013_cohort2006_bootstrap())
