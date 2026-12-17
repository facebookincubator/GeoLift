# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import unittest

import numpy as np

from ..timeseries import ar_process


class ArProcessTest(unittest.TestCase):
    def test_shape(self) -> None:
        e = ar_process(np.random.default_rng(0), 5, 20, 0.3, 0.5)
        self.assertEqual(e.shape, (5, 20))

    def test_ar1_stationary_variance(self) -> None:
        # AR(1) stationary variance is sd^2 / (1 - rho^2).
        e = ar_process(np.random.default_rng(0), 3000, 400, 0.5, 0.5)
        self.assertAlmostEqual(float(e.var()), 0.5**2 / (1.0 - 0.5**2), delta=0.02)

    def test_scalar_and_length1_tuple_agree(self) -> None:
        # A scalar coefficient and its length-1 tuple take the same (closed-form) path.
        a = ar_process(np.random.default_rng(1), 4, 30, 0.4, 0.2)
        b = ar_process(np.random.default_rng(1), 4, 30, (0.4,), 0.2)
        np.testing.assert_allclose(a, b)

    def test_arp_shape(self) -> None:
        e = ar_process(np.random.default_rng(0), 4, 30, (0.6, 0.25, 0.1), 0.08)
        self.assertEqual(e.shape, (4, 30))

    def test_rejects_nonstationary_ar1(self) -> None:
        with self.assertRaises(ValueError):
            ar_process(np.random.default_rng(0), 3, 10, 1.2, 0.08)

    def test_rejects_nonstationary_arp(self) -> None:
        with self.assertRaises(ValueError):
            ar_process(np.random.default_rng(0), 3, 10, (1.0, 0.5), 0.08)
