"""Legacy free-free higher-mode frequencies (#4274 item 18).

Euler-Bernoulli free-free beam: with u = A(cosh bx + cos bx) + B(sinh bx + sin bx)
(x = xi L), u''(0) = u'''(0) = 0 hold, and u''(L) = u'''(L) = 0 reduce to the
characteristic equation cosh(beta) cos(beta) = 1. Each elastic root lies
next to (n + 1/2) pi; it is solved here by bisection, independently of the
production code. Frequencies are f_n = beta_n**2 / (2 pi L**2) sqrt(E I g / w),
so mode ratios are beta_n**2 / beta_1**2.
"""

from __future__ import annotations

import math

import pandas as pd
import pytest

from digitalmodel.subsea.viv_analysis.viv_tubular_members import (
    VIVTubularMembers,
    g_inch_per_second_squared,
)


def _root(n: int) -> float:
    centre = (n + 0.5) * math.pi
    lo, hi = centre - 0.5, centre + 0.5
    f = lambda b: math.cosh(b) * math.cos(b) - 1.0  # noqa: E731
    assert f(lo) * f(hi) < 0
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if (f(mid) > 0) == (f(hi) > 0):
            hi = mid
        else:
            lo = mid
    return 0.5 * (lo + hi)


BETA = [_root(n) for n in (1, 2, 3)]


def test_independent_roots():
    # The first root is the legacy 22.373 coefficient to its rounding.
    assert BETA[0] ** 2 == pytest.approx(22.373, abs=5e-4)
    for beta in BETA:
        assert math.cosh(beta) * math.cos(beta) == pytest.approx(1.0, abs=1e-6)


def test_free_free_modes_follow_elastic_roots():
    E, I, length = 30e6, 361.5439319, 720.0
    w_empty, w_flooded = 10.0, 14.0
    df = pd.DataFrame(columns=[
        "span_length", "boundary_condition", "internal_fluid",
        "mode 1", "mode 2", "mode 3",
    ])
    VIVTubularMembers().get_free_free_modes(E, I, w_empty, w_flooded, df, length)
    for row, weight in ((0, w_empty), (1, w_flooded)):
        root = math.sqrt(E * I / (weight / g_inch_per_second_squared))
        for mode, beta in enumerate(BETA, start=1):
            expected = beta**2 / (2 * math.pi * length**2) * root
            assert df.loc[row, f"mode {mode}"] == pytest.approx(expected, rel=1e-9)
        ratios = [df.loc[row, f"mode {m}"] / df.loc[row, "mode 1"] for m in (1, 2, 3)]
        assert ratios == pytest.approx([1.0, 2.7565, 5.4039], abs=1e-4)
