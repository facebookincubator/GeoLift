# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import math
import unittest

import scipy.stats as stats

from ..power.mde import _power_from_se, mde_from_se

# A conventional alpha/power pair, and the corner of the closed-form parity check.
_ALPHA = 0.10
_POWER = 0.80


def _closed_form_mde(se: float, *, alpha: float, power: float, df: int) -> float:
    """`(t_{1-alpha/2,nu} + z_power) * se`, the textbook two-sided MDE."""
    return float(stats.t.ppf(1 - alpha / 2, df) + stats.norm.ppf(power)) * se


def _power_at_zero(alpha: float, df: int | None) -> float:
    """Two-sided `pi(0) = Phi(-c)`, derived independently of `_power_from_se`."""
    critical = (
        stats.norm.ppf(1 - alpha / 2) if df is None else stats.t.ppf(1 - alpha / 2, df)
    )
    return float(stats.norm.sf(critical))


class PowerFromSeTest(unittest.TestCase):
    def test_monotone_increasing_in_effect(self) -> None:
        powers = [
            _power_from_se(effect, 2.0, alpha=_ALPHA, degrees_of_freedom=9)
            for effect in (0.0, 1.0, 2.0, 4.0, 8.0, 16.0)
        ]
        self.assertEqual(powers, sorted(powers))
        self.assertLess(powers[0], powers[-1])
        self.assertAlmostEqual(powers[-1], 1.0, places=6)

    def test_symmetric_in_sign(self) -> None:
        # A two-sided rule cannot tell the direction apart.
        self.assertAlmostEqual(
            _power_from_se(3.0, 2.0, alpha=_ALPHA, degrees_of_freedom=9),
            _power_from_se(-3.0, 2.0, alpha=_ALPHA, degrees_of_freedom=9),
            places=15,
        )

    def test_at_zero_is_phi_minus_t_below_half_alpha(self) -> None:
        # One tail at the two-sided t cutoff, strictly below alpha / 2 at
        # finite df.
        for df, expected in ((9, 0.0334), (99, 0.0484)):
            with self.subTest(df=df):
                at_zero = _power_from_se(0.0, 4.0, alpha=_ALPHA, degrees_of_freedom=df)
                self.assertAlmostEqual(at_zero, _power_at_zero(_ALPHA, df), places=12)
                self.assertAlmostEqual(at_zero, expected, places=4)
                self.assertLess(at_zero, _ALPHA / 2)

    def test_at_zero_reaches_half_alpha_only_without_df(self) -> None:
        at_zero = _power_from_se(0.0, 4.0, alpha=_ALPHA, degrees_of_freedom=None)
        self.assertAlmostEqual(at_zero, _ALPHA / 2, places=12)

    def test_invalid_inputs_raise(self) -> None:
        for kwargs in (
            {"effect": float("nan"), "se": 1.0, "alpha": _ALPHA},
            {"effect": 1.0, "se": 0.0, "alpha": _ALPHA},
            {"effect": 1.0, "se": float("inf"), "alpha": _ALPHA},
            {"effect": 1.0, "se": 1.0, "alpha": 0.0},
            {"effect": 1.0, "se": 1.0, "alpha": 1.0},
        ):
            with self.subTest(**kwargs):
                with self.assertRaises(ValueError):
                    # pyrefly: ignore [bad-argument-type]
                    _power_from_se(**kwargs)


class MdeFromSeTest(unittest.TestCase):
    def test_scales_exactly_with_se(self) -> None:
        # `pi` sees the effect only through `effect / se`, so the MDE is the
        # scale-free closed form times `se`, exactly. `FitResult.mde` relies on
        # it to solve once and report both scales.
        unit = mde_from_se(1.0, alpha=_ALPHA, power=_POWER, degrees_of_freedom=9)
        for se in (1e-14, 1e-10, 1e-6, 0.5, 2.0, 137.0, 1e6, 1e100):
            with self.subTest(se=se):
                self.assertEqual(
                    mde_from_se(se, alpha=_ALPHA, power=_POWER, degrees_of_freedom=9),
                    unit * se,
                )

    def test_round_trip_holds_at_a_tiny_se(self) -> None:
        se = 1e-14
        mde = mde_from_se(se, alpha=_ALPHA, power=_POWER, degrees_of_freedom=99)
        attained = _power_from_se(mde, se, alpha=_ALPHA, degrees_of_freedom=99)
        self.assertLess(abs(attained - _POWER), 1e-9)

    def test_an_mde_that_overflows_float64_raises(self) -> None:
        # The standardized root is finite but `root * se` is not. Raise rather
        # than return `inf` from a function documented to return an effect.
        with self.assertRaisesRegex(ValueError, "overflows float64"):
            mde_from_se(1e308, alpha=_ALPHA, power=_POWER, degrees_of_freedom=99)

    def test_smaller_df_gives_a_larger_mde(self) -> None:
        mdes = [
            mde_from_se(2.0, alpha=_ALPHA, power=_POWER, degrees_of_freedom=df)
            for df in (2, 3, 5, 9, 19, 99, 199)
        ]
        self.assertEqual(mdes, sorted(mdes, reverse=True))
        # The normal size term is the nu -> infinity limit, so it is the floor.
        normal = mde_from_se(2.0, alpha=_ALPHA, power=_POWER, degrees_of_freedom=None)
        self.assertLess(normal, mdes[-1])

    def test_normal_size_term_only_when_df_is_none(self) -> None:
        normal = mde_from_se(2.0, alpha=_ALPHA, power=_POWER, degrees_of_freedom=None)
        expected = 2.0 * float(stats.norm.ppf(1 - _ALPHA / 2) + stats.norm.ppf(_POWER))
        self.assertAlmostEqual(normal, expected, places=12)
        with self.assertRaisesRegex(ValueError, "degrees_of_freedom must be >= 1"):
            mde_from_se(2.0, alpha=_ALPHA, power=_POWER, degrees_of_freedom=0)

    def test_inversion_round_trip_above_the_null_branch(self) -> None:
        for se in (0.25, 4.0):
            for df in (None, 2, 9, 99):
                for alpha in (0.01, 0.10, 0.30):
                    for power in (0.50, 0.80, 0.95):
                        if power <= _power_at_zero(alpha, df):
                            continue
                        with self.subTest(se=se, df=df, alpha=alpha, power=power):
                            mde = mde_from_se(
                                se, alpha=alpha, power=power, degrees_of_freedom=df
                            )
                            self.assertGreater(mde, 0.0)
                            attained = _power_from_se(
                                mde, se, alpha=alpha, degrees_of_freedom=df
                            )
                            self.assertLess(abs(attained - power), 1e-9)

    def test_generalized_inverse_at_or_below_the_null_branch(self) -> None:
        # At or below `pi(0)` the smallest non-negative effect attaining the
        # target is 0.0, and the attained power then *exceeds* the target. An
        # unconditional round-trip assertion would fail here by construction.
        df, alpha, power = 9, 0.10, 0.02
        floor = _power_at_zero(alpha, df)
        self.assertGreater(floor, power)
        mde = mde_from_se(3.0, alpha=alpha, power=power, degrees_of_freedom=df)
        self.assertEqual(mde, 0.0)
        self.assertGreaterEqual(
            _power_from_se(0.0, 3.0, alpha=alpha, degrees_of_freedom=df), power
        )

    def test_is_the_textbook_closed_form(self) -> None:
        se = 3.7
        for df in (2, 3, 5, 9, 19, 29, 99, 199):
            for alpha, power in ((_ALPHA, _POWER), (0.30, 0.60)):
                with self.subTest(df=df, alpha=alpha, power=power):
                    self.assertAlmostEqual(
                        mde_from_se(
                            se, alpha=alpha, power=power, degrees_of_freedom=df
                        ),
                        _closed_form_mde(se, alpha=alpha, power=power, df=df),
                        places=12,
                    )

    def test_inverts_at_a_large_cutoff(self) -> None:
        # `c = 9.92` at (alpha=0.01, nu=2) and `118.4` at (alpha=1e-15, nu=9).
        for alpha, df in ((0.01, 2), (1e-15, 9)):
            with self.subTest(alpha=alpha, df=df):
                mde = mde_from_se(2.0, alpha=alpha, power=_POWER, degrees_of_freedom=df)
                self.assertTrue(math.isfinite(mde))
                self.assertGreater(mde, 0.0)
                self.assertLess(
                    abs(
                        _power_from_se(mde, 2.0, alpha=alpha, degrees_of_freedom=df)
                        - _POWER
                    ),
                    1e-9,
                )

    def test_tiny_alpha_raises_rather_than_returning_inf(self) -> None:
        # `1 - alpha/2` rounds to exactly 1.0 at alpha <= 1e-16, and ppf(1.0)
        # is inf.
        with self.assertRaisesRegex(ValueError, "not finite"):
            mde_from_se(1.0, alpha=1e-17, power=_POWER, degrees_of_freedom=9)
        # One order of magnitude up it is still representable.
        self.assertTrue(
            math.isfinite(
                mde_from_se(1.0, alpha=1e-15, power=_POWER, degrees_of_freedom=9)
            )
        )

    def test_caller_errors_raise(self) -> None:
        for kwargs in (
            {"se": 0.0, "alpha": _ALPHA, "power": _POWER},
            {"se": -1.0, "alpha": _ALPHA, "power": _POWER},
            {"se": float("nan"), "alpha": _ALPHA, "power": _POWER},
            {"se": float("inf"), "alpha": _ALPHA, "power": _POWER},
            {"se": 1.0, "alpha": 0.0, "power": _POWER},
            {"se": 1.0, "alpha": 1.0, "power": _POWER},
            {"se": 1.0, "alpha": float("nan"), "power": _POWER},
            {"se": 1.0, "alpha": _ALPHA, "power": 0.0},
            {"se": 1.0, "alpha": _ALPHA, "power": 1.0},
        ):
            with self.subTest(**kwargs):
                with self.assertRaises(ValueError):
                    # pyrefly: ignore [bad-argument-type]
                    mde_from_se(**kwargs)


class OneSidedPowerTest(unittest.TestCase):
    """The three rejection formulas, each computed independently from `scipy`
    rather than by asserting one production helper against another."""

    def _cutoffs(self, alpha: float, df: int) -> tuple[float, float]:
        return (
            float(stats.t.ppf(1 - alpha / 2, df)),
            float(stats.t.ppf(1 - alpha, df)),
        )

    def test_rejection_formulas_match_scipy(self) -> None:
        alpha, df, se = 0.10, 9, 2.5
        c_two, c_one = self._cutoffs(alpha, df)
        for effect in (-4.0, -1.0, 0.0, 1.0, 4.0):
            d = effect / se
            with self.subTest(effect=effect):
                self.assertAlmostEqual(
                    _power_from_se(
                        effect, se, alpha=alpha, degrees_of_freedom=df, ci_tails="two"
                    ),
                    float(stats.norm.cdf(abs(d) - c_two)),
                    places=12,
                )
                self.assertAlmostEqual(
                    _power_from_se(
                        effect, se, alpha=alpha, degrees_of_freedom=df, ci_tails="lower"
                    ),
                    float(stats.norm.cdf(d - c_one)),
                    places=12,
                )
                self.assertAlmostEqual(
                    _power_from_se(
                        effect, se, alpha=alpha, degrees_of_freedom=df, ci_tails="upper"
                    ),
                    float(stats.norm.cdf(-c_one - d)),
                    places=12,
                )

    def test_null_floors_differ_by_cutoff(self) -> None:
        """Both sidednesses count one tail, at different cutoffs, so the
        one-sided floor sits above the two-sided one and neither is alpha."""
        alpha, df, se = 0.10, 9, 3.0
        pi_two = _power_from_se(
            0.0, se, alpha=alpha, degrees_of_freedom=df, ci_tails="two"
        )
        pi_one = _power_from_se(
            0.0, se, alpha=alpha, degrees_of_freedom=df, ci_tails="lower"
        )
        c_two, c_one = self._cutoffs(alpha, df)
        self.assertAlmostEqual(pi_two, float(stats.norm.cdf(-c_two)), places=12)
        self.assertAlmostEqual(pi_one, float(stats.norm.cdf(-c_one)), places=12)
        self.assertAlmostEqual(pi_two, 0.0333929, places=7)
        self.assertAlmostEqual(pi_one, 0.0833280, places=7)
        self.assertGreater(pi_one, pi_two)

    def test_normal_cutoff_floors(self) -> None:
        """`alpha / 2` two-sided and `alpha` one-sided."""
        alpha, se = 0.10, 1.5
        for tails, floor in (("two", alpha / 2), ("lower", alpha), ("upper", alpha)):
            with self.subTest(ci_tails=tails):
                self.assertAlmostEqual(
                    _power_from_se(
                        0.0, se, alpha=alpha, degrees_of_freedom=None, ci_tails=tails
                    ),
                    floor,
                    places=12,
                )

    def test_directional_mirror(self) -> None:
        alpha, df, se = 0.05, 20, 4.0
        for effect in (-3.0, 0.0, 3.0):
            with self.subTest(effect=effect):
                self.assertEqual(
                    _power_from_se(
                        effect, se, alpha=alpha, degrees_of_freedom=df, ci_tails="lower"
                    ),
                    _power_from_se(
                        -effect,
                        se,
                        alpha=alpha,
                        degrees_of_freedom=df,
                        ci_tails="upper",
                    ),
                )

    def test_direction_is_configured_not_inferred(self) -> None:
        """Power must not flip to the other tail when the effect's sign
        disagrees with `ci_tails`. Under `"lower"` a negative effect falls
        BELOW the null floor; it does not get scored as the mirrored rule."""
        alpha, df, se = 0.10, 9, 2.0
        floor = _power_from_se(
            0.0, se, alpha=alpha, degrees_of_freedom=df, ci_tails="lower"
        )
        rising = [
            _power_from_se(e, se, alpha=alpha, degrees_of_freedom=df, ci_tails="lower")
            for e in (0.5, 1.0, 2.0, 4.0)
        ]
        self.assertEqual(rising, sorted(rising))
        self.assertLess(
            _power_from_se(
                -2.0, se, alpha=alpha, degrees_of_freedom=df, ci_tails="lower"
            ),
            floor,
        )
        self.assertLess(
            _power_from_se(
                2.0, se, alpha=alpha, degrees_of_freedom=df, ci_tails="upper"
            ),
            floor,
        )


class OneSidedMdeTest(unittest.TestCase):
    def test_matches_the_exact_closed_form(self) -> None:
        """`max(0, c_one + z_power) * se`, computed independently."""
        alpha, df, se = 0.10, 9, 7.5
        c_one = float(stats.t.ppf(1 - alpha, df))
        expected = max(0.0, c_one + float(stats.norm.ppf(_POWER))) * se
        for tails in ("lower", "upper"):
            with self.subTest(ci_tails=tails):
                self.assertAlmostEqual(
                    mde_from_se(
                        se,
                        alpha=alpha,
                        power=_POWER,
                        degrees_of_freedom=df,
                        ci_tails=tails,
                    ),
                    expected,
                    places=9,
                )

    def test_is_a_non_negative_magnitude_under_upper(self) -> None:
        """`"upper"` returns the MAGNITUDE of the smallest detectable negative
        effect, and the inversion evaluates it at a NEGATIVE signed effect. A
        positive-only search would walk into the untested direction, where power
        falls, and never reach the target."""
        alpha, df, se = 0.10, 9, 3.0
        mde = mde_from_se(
            se, alpha=alpha, power=_POWER, degrees_of_freedom=df, ci_tails="upper"
        )
        self.assertGreater(mde, 0.0)
        self.assertAlmostEqual(
            _power_from_se(
                -mde, se, alpha=alpha, degrees_of_freedom=df, ci_tails="upper"
            ),
            _POWER,
            places=6,
        )

    def test_round_trips_to_target_power(self) -> None:
        alpha, df, se = 0.05, 30, 12.0
        for tails, sign in (("two", 1.0), ("lower", 1.0), ("upper", -1.0)):
            with self.subTest(ci_tails=tails):
                mde = mde_from_se(
                    se,
                    alpha=alpha,
                    power=_POWER,
                    degrees_of_freedom=df,
                    ci_tails=tails,
                )
                self.assertAlmostEqual(
                    _power_from_se(
                        sign * mde,
                        se,
                        alpha=alpha,
                        degrees_of_freedom=df,
                        ci_tails=tails,
                    ),
                    _POWER,
                    places=6,
                )

    def test_zero_below_the_configured_floor(self) -> None:
        """The generalized-inverse branch compares against the CONFIGURED
        rule's floor, not alpha or half the two-sided floor."""
        alpha, df, se = 0.10, 9, 3.0
        floor = _power_from_se(
            0.0, se, alpha=alpha, degrees_of_freedom=df, ci_tails="lower"
        )
        target = floor * 0.5
        mde = mde_from_se(
            se, alpha=alpha, power=target, degrees_of_freedom=df, ci_tails="lower"
        )
        self.assertEqual(mde, 0.0)
        self.assertGreaterEqual(
            _power_from_se(
                0.0, se, alpha=alpha, degrees_of_freedom=df, ci_tails="lower"
            ),
            target,
        )

    def test_one_sided_is_tighter_than_two_sided(self) -> None:
        alpha, df, se = 0.10, 9, 5.0
        two = mde_from_se(
            se, alpha=alpha, power=_POWER, degrees_of_freedom=df, ci_tails="two"
        )
        one = mde_from_se(
            se, alpha=alpha, power=_POWER, degrees_of_freedom=df, ci_tails="lower"
        )
        self.assertLess(one, two)


class InvalidSidednessTest(unittest.TestCase):
    """An unrecognized `ci_tails` must RAISE rather than score a hybrid rule.

    `_critical_value` treats anything that is not `"two"` as one-sided, while
    `_power_at` falls through to the TWO-SIDED expression, so without the guard
    the pair evaluates a rule that is neither and returns it silently. `mde_from_se` is a public export of
    `power/`, so the `Literal` annotation alone does not cover a dynamic
    caller."""

    def test_power_rejects_an_unknown_value(self) -> None:
        with self.assertRaisesRegex(ValueError, "ci_tails"):
            # pyrefly: ignore [bad-argument-type]
            _power_from_se(1.0, 2.0, alpha=0.1, degrees_of_freedom=9, ci_tails="both")

    def test_mde_rejects_an_unknown_value(self) -> None:
        with self.assertRaisesRegex(ValueError, "ci_tails"):
            mde_from_se(
                2.0,
                alpha=0.1,
                power=0.8,
                degrees_of_freedom=9,
                # pyrefly: ignore [bad-argument-type]
                ci_tails="both",
            )


if __name__ == "__main__":
    unittest.main()
