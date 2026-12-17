# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Regenerate the golden snapshots.

Run this module with the source `tests/snapshots/` directory as its only
argument. Frames are written with full float precision (`to_csv` default
repr); `test_snapshots.py` reads them back and sets the comparison tolerances.
"""

import sys
from pathlib import Path

from .snapshot_scenarios import collect_snapshots


def main() -> None:
    if len(sys.argv) != 2:
        raise SystemExit(
            "usage: gen_snapshots <output_dir>  (e.g. .../SCMTools/tests/snapshots)"
        )
    out_dir = Path(sys.argv[1]).resolve()
    out_dir.mkdir(parents=True, exist_ok=True)
    snapshots = collect_snapshots()
    for name, frame in snapshots.items():
        frame.to_csv(out_dir / f"{name}.csv")
        print(f"wrote {name}.csv ({frame.shape[0]}x{frame.shape[1]})")
    print(f"\n{len(snapshots)} snapshot(s) written to {out_dir}")


if __name__ == "__main__":
    main()
