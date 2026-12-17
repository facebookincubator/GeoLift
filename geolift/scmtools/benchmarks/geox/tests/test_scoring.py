# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import unittest

import pandas as pd

from ...canonical.contract import Estimate
from ..scoring import EVAL_COLUMNS, MethodReplication, score_replications


class GeoXScoringTest(unittest.TestCase):
    def test_missing_null_preserves_effect_metrics_and_leaves_size_unset(self) -> None:
        scored = score_replications(
            [
                MethodReplication(
                    "factor",
                    0.1,
                    "SC",
                    Estimate(tau_hat=0.1, lo=0.0, hi=0.2),
                    0.1,
                )
            ],
            design_attempts={"factor": 2},
        )

        row = scored.iloc[0]
        self.assertEqual(row["rmse"], 0.0)
        self.assertAlmostEqual(row["interval_score"], 0.2)
        self.assertTrue(pd.isna(row["size"]))
        self.assertEqual(row["n_design_attempts"], 2)
        self.assertEqual(row["n_design_success"], 1)
        self.assertEqual(row["n_point"], 1)
        self.assertEqual(row["n_interval"], 1)

    def test_reuses_primary_metric_order_and_null_size(self) -> None:
        replications = [
            MethodReplication(
                "factor",
                0.0,
                "SC",
                Estimate(tau_hat=0.0, lo=-0.1, hi=0.1),
                0.0,
            ),
            MethodReplication(
                "factor",
                0.0,
                "SC",
                Estimate(tau_hat=0.2, lo=0.1, hi=0.3),
                0.0,
            ),
            MethodReplication(
                "factor",
                0.1,
                "SC",
                Estimate(tau_hat=0.1, lo=0.0, hi=0.2),
                0.1,
            ),
            MethodReplication(
                "factor",
                0.1,
                "SC",
                Estimate(tau_hat=0.2, lo=0.1, hi=0.3),
                0.1,
            ),
        ]
        scored = score_replications(
            replications,
            design_attempts={"factor": 3},
        )

        self.assertEqual(EVAL_COLUMNS[:3], ["scenario", "effect", "method"])
        self.assertEqual(EVAL_COLUMNS[3:6], ["rmse", "interval_score", "size"])
        effect = scored.loc[scored["effect"] == 0.1].iloc[0]
        self.assertAlmostEqual(effect["rmse"], 0.1 / 2**0.5)
        self.assertEqual(effect["size"], 0.5)
        self.assertEqual(effect["n_design_attempts"], 3)
        self.assertEqual(effect["n_design_success"], 2)

    def test_native_point_only_output_contributes_to_rmse(self) -> None:
        replications = [
            MethodReplication(
                "factor",
                0.0,
                "MeridianGeoX",
                Estimate(tau_hat=0.2, lo=0.1, hi=0.3),
                0.0,
            ),
            MethodReplication(
                "factor",
                0.0,
                "MeridianGeoX",
                Estimate(tau_hat=0.0),
                0.0,
            ),
            MethodReplication(
                "factor",
                0.1,
                "MeridianGeoX",
                Estimate(tau_hat=0.2),
                0.1,
            ),
        ]
        scored = score_replications(
            replications,
            design_attempts={"factor": 1},
        )

        effect = scored.loc[scored["effect"] == 0.1].iloc[0]
        self.assertAlmostEqual(effect["rmse"], 0.1)
        self.assertEqual(effect["size"], 0.5)
        self.assertEqual(effect["n_point"], 1)
        self.assertEqual(effect["n_interval"], 0)
        self.assertEqual(effect["interval_output_rate"], 0.0)
        self.assertEqual(effect["coverage_over_designs"], 0.0)
