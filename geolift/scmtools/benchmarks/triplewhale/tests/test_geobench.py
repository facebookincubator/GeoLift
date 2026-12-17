# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import datetime
import hashlib
import io
import os
import tempfile
import unittest
from importlib.util import find_spec
from unittest.mock import patch

import numpy as np
import pandas as pd

from .. import geobench


def synthetic_panels(
    n_shops: int, n_days: int = 600, n_states: int = 40
) -> dict[str, pd.DataFrame]:
    rng = np.random.default_rng(0)
    index = pd.date_range("2024-01-01", periods=n_days, name="date")
    panels = {}
    for i in range(n_shops):
        wide = pd.DataFrame(
            rng.gamma(2.0, 50.0, (n_days, n_states)),
            index=index,
            columns=[f"state_{j:02d}" for j in range(n_states)],
        )
        wide[geobench.OUTAGE] = 0.0
        panels[f"sim_{i:04d}"] = wide
    return panels


class FetchTest(unittest.TestCase):
    def test_local_path_must_match_the_release_checksum(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "shops.csv")
            with open(path, "wb") as f:
                f.write(b"shop,aov\nsim_0000,1.0\n")
            digest = hashlib.sha256(b"shop,aov\nsim_0000,1.0\n").hexdigest()
            with patch.dict(geobench.SHA256, {"shops.csv": digest}):
                self.assertEqual(geobench.fetch("shops.csv", path), path)
            with self.assertRaisesRegex(ValueError, "not the release's"):
                geobench.fetch("shops.csv", path)

    def test_download_is_cached(self) -> None:
        data = b"shop,aov\n"
        with (
            tempfile.TemporaryDirectory() as tmp,
            patch.dict(
                geobench.SHA256, {"shops.csv": hashlib.sha256(data).hexdigest()}
            ),
            patch.object(
                geobench.urllib.request,
                "urlopen",
                side_effect=lambda url, timeout: io.BytesIO(data),
            ) as urlopen,
        ):
            first = geobench.fetch("shops.csv", cache_dir=tmp)
            second = geobench.fetch("shops.csv", cache_dir=tmp)
            with open(first, "rb") as f:
                self.assertEqual(f.read(), data)
        self.assertEqual(first, second)
        urlopen.assert_called_once_with(f"{geobench.RELEASE_URL}/shops.csv", timeout=60)

    def test_a_bad_or_failed_download_leaves_nothing_in_the_cache(self) -> None:
        with (
            tempfile.TemporaryDirectory() as tmp,
            patch.object(
                geobench.urllib.request,
                "urlopen",
                side_effect=lambda url, timeout: io.BytesIO(b"not the release"),
            ),
        ):
            with self.assertRaisesRegex(ValueError, "not the release's"):
                geobench.fetch("shops.csv", cache_dir=tmp)
            self.assertEqual(os.listdir(tmp), [])
            with (
                patch.object(
                    geobench.urllib.request, "urlopen", side_effect=OSError("offline")
                ),
                self.assertRaisesRegex(OSError, "offline"),
            ):
                geobench.fetch("shops.csv", cache_dir=tmp)
            self.assertEqual(os.listdir(tmp), [])


@unittest.skipUnless(
    find_spec("pyarrow") is not None, "needs the geolift[benchmarks] extra (pyarrow)"
)
class PanelsTest(unittest.TestCase):
    def test_outage_is_a_day_without_orders_in_any_state(self) -> None:
        dates = [datetime.date(2025, 1, d) for d in (1, 2, 3)]
        long = pd.DataFrame(
            {
                "shop": "sim_0000",
                "date": np.repeat(np.array(dates), 2),
                "state": ["texas", "ohio"] * 3,
                "orders": [1, 2, 0, 0, 0, 3],
                "revenue": [10, 20, 0, 0, 0, 30],
            }
        )
        long["shop"] = long["shop"].astype("category")
        with tempfile.TemporaryDirectory() as tmp:
            long.to_parquet(f"{tmp}/shops.parquet")
            wide = geobench.load_panels(f"{tmp}/shops.parquet")["sim_0000"]
        self.assertEqual(list(wide.columns), ["ohio", "texas", geobench.OUTAGE])
        self.assertEqual(wide[geobench.OUTAGE].tolist(), [0.0, 1.0, 0.0])
        self.assertEqual(wide["ohio"].tolist(), [20.0, 0.0, 30.0])


class HoldoutTest(unittest.TestCase):
    def test_neutral_holdout_lands_in_the_share_band(self) -> None:
        s = pd.Series(np.full(20, 0.05), index=[f"s{i}" for i in range(20)])
        units = geobench.neutral_holdout(s, 0.31, np.random.default_rng(1))
        self.assertTrue(
            0.31 - geobench.SHARE_TOL <= s[units].sum() <= 0.31 + geobench.SHARE_TOL
        )
        self.assertEqual(
            units, geobench.neutral_holdout(s, 0.31, np.random.default_rng(1))
        )
        with self.assertRaisesRegex(ValueError, "no random holdout"):
            geobench.neutral_holdout(
                pd.Series([0.5, 0.5], index=["a", "b"]), 0.2, np.random.default_rng(1)
            )

    def test_every_shop_gets_one_slot_and_a_holdout_at_its_target(self) -> None:
        panels = synthetic_panels(geobench.FIRST_SLOTS + 12)
        panels = {
            f"{int(k[4:]):04d}": v for k, v in panels.items()
        }  # numeric-looking IDs
        slots = geobench.slots(panels)
        self.assertEqual(sorted(slots.shop), sorted(panels))
        self.assertEqual(slots.order.tolist(), list(range(len(panels))))
        self.assertTrue(
            slots.target_share.between(geobench.SHARE_LO, geobench.SHARE_HI).all()
        )
        for slot in slots.to_dict("records"):
            self.assertIn(
                pd.Timestamp(slot["planning_date"]),
                geobench.valid_dates(panels[slot["shop"]]),
            )
        h = geobench.holdouts(panels, slots)
        self.assertEqual(list(h.columns), geobench.HOLDOUT_COLUMNS)
        self.assertTrue(((h.share - h.target_share).abs() <= geobench.SHARE_TOL).all())
        self.assertEqual(h.n_treated.tolist(), [len(k.split(", ")) for k in h.states])
        self.assertEqual(
            h.assignment_hash[0], hashlib.sha256(h.states[0].encode()).hexdigest()
        )
