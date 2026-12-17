# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""numpy 2.5.4's `random_multinomial` for equal probabilities, drawn from `rng.random()`.

numpy's compiled sampler gives different draws on builds that fuse multiply-adds
(fbcode's, macOS arm64 wheels), so SCMTools carries its own to give the same split
on every install, equal to the standard numpy wheels.
"""

from __future__ import annotations

import math

import numpy as np


def _inversion(rng: np.random.Generator, n: int, p: float) -> int:
    q = 1.0 - p
    qn = math.exp(n * math.log1p(-p))
    np_ = n * p
    bound = int(min(n, np_ + 10.0 * math.sqrt(np_ * q + 1)))
    x = 0
    px = qn
    u = rng.random()
    while u > px:
        x += 1
        if x > bound:
            x = 0
            px = qn
            u = rng.random()
        else:
            u -= px
            px = ((n - x + 1) * p * px) / (x * q)
    return x


def _mode_ratio(n: int, r: float, q: float, m: int, y: int) -> float:
    """BTPE step 50: the binomial pmf ratio f(y) / f(m), as a running product."""
    s = r / q
    a = s * (n + 1)
    f = 1.0
    if m < y:
        for i in range(m + 1, y + 1):
            f *= a / i - s
    elif m > y:
        for i in range(y + 1, m + 1):
            f /= a / i - s
    return f


def _btpe(rng: np.random.Generator, n: int, p: float) -> int:  # noqa: C901
    """Kachitvichyanukul and Schmeiser's BTPE, line by line as in numpy 2.5.4, which
    subtracts the third and fourth Stirling terms the 1988 paper adds."""
    r = min(p, 1.0 - p)
    q = 1.0 - r
    fm = n * r + r
    m = math.floor(fm)
    p1 = math.floor(2.195 * math.sqrt(n * r * q) - 4.6 * q) + 0.5
    xm = m + 0.5
    xl = xm - p1
    xr = xm + p1
    c = 0.134 + 20.5 / (15.3 + m)
    a = (fm - xl) / (fm - xl * r)
    laml = a * (1.0 + a / 2.0)
    a = (xr - fm) / (xr * q)
    lamr = a * (1.0 + a / 2.0)
    p2 = p1 * (1.0 + 2.0 * c)
    p3 = p2 + c / laml
    p4 = p3 + c / lamr
    while True:
        nrq = n * r * q
        u = rng.random() * p4
        v = rng.random()
        if u <= p1:
            y = math.floor(xm - p1 * v + u)
            break
        if u <= p2:
            x = xl + (u - p1) / c
            v = v * c + 1.0 - abs(m - x + 0.5) / p1
            if v > 1.0:
                continue
            y = math.floor(x)
        elif u <= p3:
            if v == 0.0:
                continue
            y = math.floor(xl + math.log(v) / laml)
            if y < 0:
                continue
            v = v * (u - p2) * laml
        else:
            if v == 0.0:
                continue
            y = math.floor(xr - math.log(v) / lamr)
            if y > n:
                continue
            v = v * (u - p3) * lamr
        k = abs(y - m)
        if not (k > 20 and k < nrq / 2.0 - 1):
            if v > _mode_ratio(n, r, q, m, y):
                continue
            break
        rho = (k / nrq) * ((k * (k / 3.0 + 0.625) + 0.16666666666666666) / nrq + 0.5)
        t = -k * k / (2 * nrq)
        log_v = math.log(v) if v > 0.0 else -math.inf
        if log_v < t - rho:
            break
        if log_v > t + rho:
            continue
        x1 = y + 1.0
        f1 = m + 1.0
        z = n + 1.0 - m
        w = n - y + 1.0
        x2, f2, z2, w2 = x1 * x1, f1 * f1, z * z, w * w
        if log_v > (
            xm * math.log(f1 / x1)
            + (n - m + 0.5) * math.log(z / w)
            + (y - m) * math.log(w * r / (x1 * q))
            + (13860.0 - (462.0 - (132.0 - (99.0 - 140.0 / f2) / f2) / f2) / f2)
            / f1
            / 166320.0
            + (13860.0 - (462.0 - (132.0 - (99.0 - 140.0 / z2) / z2) / z2) / z2)
            / z
            / 166320.0
            - (13860.0 - (462.0 - (132.0 - (99.0 - 140.0 / x2) / x2) / x2) / x2)
            / x1
            / 166320.0
            - (13860.0 - (462.0 - (132.0 - (99.0 - 140.0 / w2) / w2) / w2) / w2)
            / w
            / 166320.0
        ):
            continue
        break
    return y


def _binomial(rng: np.random.Generator, p: float, n: int) -> int:
    if n == 0 or p == 0.0:
        return 0
    if p <= 0.5:
        return _inversion(rng, n, p) if p * n <= 30.0 else _btpe(rng, n, p)
    q = 1.0 - p
    return n - (_inversion(rng, n, q) if q * n <= 30.0 else _btpe(rng, n, q))


def equal_multinomial(rng: np.random.Generator, n: int, k: int) -> np.ndarray:
    """`rng.multinomial(n, np.full(k, 1.0 / k))` as the standard numpy 2.5.4 wheels
    draw it."""
    p = 1.0 / k
    pieces = [0] * k
    remaining_p = 1.0
    for j in range(k - 1):
        pieces[j] = _binomial(rng, p / remaining_p, n)
        n -= pieces[j]
        if n <= 0:
            break
        remaining_p -= p
    if n > 0:
        pieces[k - 1] = n
    return np.array(pieces, dtype=np.int64)
