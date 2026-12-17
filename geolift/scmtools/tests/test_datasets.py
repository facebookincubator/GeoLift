# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import unittest

from ..datasets import load_abadie_et_al_2010


class LoadAbadieEtAl2010Test(unittest.TestCase):
    def test_returns_the_bundled_panel_unchanged(self) -> None:
        df = load_abadie_et_al_2010()
        self.assertEqual(df.shape, (1209, 10))
        self.assertEqual(df.columns[:3].tolist(), ["state", "year", "cigsale"])
        self.assertEqual((df["year"].min(), df["year"].max()), (1970, 2000))
        self.assertEqual(
            df.loc[df["california"], "statename"].unique().tolist(), ["California"]
        )
