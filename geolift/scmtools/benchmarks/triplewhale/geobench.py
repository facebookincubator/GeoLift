# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""GeoBench by Triple Whale (version 3): the released shops, their panels and the neutral holdouts.

Triple Whale's 1,000 simulated shops come from the GeoLift GitHub release `triplewhale-geobench-v3`.
Each shop gets one planning date and one target holdout share; its holdout is the neutral rule's
states (no design library chose them), read on test windows 0, 28 and 56 days after that date.
"""

from __future__ import annotations

import hashlib
import io
import os
import shutil
import tempfile
import urllib.request

import numpy as np
import pandas as pd

RELEASE_URL = "https://github.com/facebookincubator/GeoLift/releases/download/triplewhale-geobench-v3"
SHA256 = {
    "shops.parquet": "cd185b986b8e287b5883c2c05f72fb4886b0d315a575188a87351867781ddfac",
    "shops.csv": "0577d97908523729dedc165b29a670bfa3cb47caae5ce6dedb5095e51384cef5",
}
CACHE_DIR = os.path.join(
    os.path.expanduser("~"), ".cache", "geolift", "triplewhale-geobench-v3"
)
OUTAGE = "__outage__"
PRE, DUR = 365, 21
TEST_OFFSETS = (0, 28, 56)
BEFORE, AFTER = PRE + 4 * DUR, TEST_OFFSETS[-1] + DUR
SHARE_LO, SHARE_HI, SHARE_TOL = 0.10, 0.45, 0.025
SEED = 20261207
FIRST_SLOTS = 288  # slots drawn from SEED; the other shops' slots come from SEED + 1
HOLDOUT_COLUMNS = [
    "shop",
    "cutoff",
    "target_share",
    "share",
    "n_treated",
    "states",
    "assignment_hash",
]


def _sha256(path: str) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for block in iter(lambda: f.read(1 << 20), b""):
            h.update(block)
    return h.hexdigest()


def _check(path: str, name: str, source: str) -> None:
    digest = _sha256(path)
    if digest != SHA256[name]:
        raise ValueError(
            f"{source} has sha256 {digest}, not the release's {SHA256[name]}"
        )


def fetch(
    name: str = "shops.parquet", path: str | None = None, cache_dir: str = CACHE_DIR
) -> str:
    """Path to a checked copy of a release file (`shops.parquet` or `shops.csv`).

    Uses `path` when given, else the cached copy, else downloads it into `cache_dir`;
    only a download whose sha256 is the release's is cached. Raises ValueError when the
    file's sha256 is not the release's.
    """
    if path is not None:
        _check(path, name, path)
        return path
    path = os.path.join(cache_dir, name)
    if not os.path.exists(path):
        os.makedirs(cache_dir, exist_ok=True)
        url = f"{RELEASE_URL}/{name}"
        tmp = tempfile.NamedTemporaryFile(dir=cache_dir, delete=False)
        try:
            with tmp, urllib.request.urlopen(url, timeout=60) as response:
                shutil.copyfileobj(response, tmp)
            _check(tmp.name, name, url)
        except BaseException:
            os.unlink(tmp.name)
            raise
        os.replace(tmp.name, path)
    _check(path, name, path)
    return path


def load_panels(path: str) -> dict[str, pd.DataFrame]:
    """Per-shop date x state revenue with `__outage__` (1.0 on days with no orders in any state)."""
    df = pd.read_parquet(path)
    df["date"] = pd.to_datetime(df["date"])
    df["state"] = df["state"].astype(str)
    panels = {}
    for shop, g in df.groupby("shop", observed=True):
        rev = g.pivot(index="date", columns="state", values="revenue").astype(float)
        orders = g.pivot(index="date", columns="state", values="orders").astype(float)
        rev[OUTAGE] = (orders.sum(axis=1) == 0).to_numpy().astype(float)
        rev.index.name = "date"
        panels[str(shop)] = rev
    return panels


def valid_dates(wide: pd.DataFrame) -> list[pd.Timestamp]:
    """Planning dates with the history and test windows they need and no outage from 84 days
    before to 77 after."""
    bad = np.concatenate([[0], np.cumsum(wide[OUTAGE].astype(bool).to_numpy())])
    return [
        ts
        for cut, ts in enumerate(wide.index)
        if cut >= BEFORE
        and cut + AFTER <= len(wide)
        and bad[cut + AFTER] - bad[cut - 4 * DUR] == 0
    ]


def _slot(
    rng: np.random.Generator, shop: str, dates: list[pd.Timestamp], order: int
) -> dict:
    return {
        "shop": shop,
        "n_valid_dates": len(dates),
        "planning_date": dates[rng.integers(len(dates))].date().isoformat(),
        "target_share": float(rng.uniform(SHARE_LO, SHARE_HI)),
        "order": int(order),
    }


def _via_csv(df: pd.DataFrame) -> pd.DataFrame:
    # Slots are their CSV form read back with pandas' default parser, which can move a
    # share by one ulp; the holdouts are drawn from those values.
    text = io.StringIO(df.to_csv(index=False))
    return pd.read_csv(text, dtype={"shop": str, "planning_date": str})


def slots(panels: dict[str, pd.DataFrame]) -> pd.DataFrame:
    """One slot per shop with a valid date (shop, planning_date, target_share, order), in run order."""
    dates = {shop: valid_dates(wide) for shop, wide in panels.items()}
    eligible = [(shop, v) for shop, v in dates.items() if v]
    rng = np.random.default_rng(SEED)
    pick = rng.choice(len(eligible), FIRST_SLOTS, replace=False)
    order = rng.permutation(FIRST_SLOTS)
    first = _via_csv(
        pd.DataFrame(
            [
                _slot(rng, eligible[i][0], eligible[i][1], order[j])
                for j, i in enumerate(pick)
            ]
        ).sort_values("order")
    )
    rng = np.random.default_rng(SEED + 1)
    rest = sorted(set(dates) - set(first.shop))
    order = len(first) + rng.permutation(len(rest))
    added = [
        _slot(rng, shop, dates[shop], order[j])
        for j, shop in enumerate(rest)
        if dates[shop]
    ]
    return _via_csv(
        pd.concat([first, pd.DataFrame(added)], ignore_index=True).sort_values("order")
    ).sort_values("order")


def shares(wide: pd.DataFrame, cut: int) -> pd.Series:
    """Each state's share of the shop's revenue over the PRE days before `cut`."""
    t = wide.drop(columns=OUTAGE).iloc[cut - PRE : cut].sum()
    return t / t.sum()


def neutral_holdout(
    s: pd.Series, target: float, rng: np.random.Generator, tol: float = SHARE_TOL
) -> list[str]:
    """States in random order, skipping any that would push the share above target + tol, until
    the share reaches target - tol."""
    units, total = [], 0.0
    for name in rng.permutation(s.index[s > 0].to_numpy()):
        if total + s[name] <= target + tol:
            units.append(str(name))
            total += float(s[name])
        if total >= target - tol:
            return units
    raise ValueError(f"no random holdout reaches share {target:.3f} +/- {tol}")


def holdouts(panels: dict[str, pd.DataFrame], slot_rows: pd.DataFrame) -> pd.DataFrame:
    """Each slot's neutral holdout: its states, target and realized share, and their sha256."""
    rows = []
    for slot in slot_rows.to_dict("records"):
        wide = panels[slot["shop"]]
        s = shares(wide, int(wide.index.get_loc(pd.Timestamp(slot["planning_date"]))))
        target = float(slot["target_share"])
        units = neutral_holdout(
            s, target, np.random.default_rng([SEED, int(slot["order"]), 7])
        )
        key = ", ".join(sorted(units))
        rows.append(
            {
                "shop": slot["shop"],
                "cutoff": str(slot["planning_date"]),
                "target_share": target,
                "share": float(s[units].sum()),
                "n_treated": len(units),
                "states": key,
                "assignment_hash": hashlib.sha256(key.encode()).hexdigest(),
            }
        )
    return pd.DataFrame(rows, columns=HOLDOUT_COLUMNS)
