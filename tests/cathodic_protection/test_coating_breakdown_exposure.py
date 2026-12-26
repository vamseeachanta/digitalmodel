"""Integrated coating-breakdown exposure, kept apart from the design mean (#4276 U4).

Hand oracle: f(t) = min(a + b*t, 1). Before the cap, integral(f dt) over
[0, T] is a*T + b*T**2/2. With the cap reached at c = (1 - a)/b inside the
life, it is a*c + b*c**2/2 + (T - c). All inputs are synthetic.
"""

from __future__ import annotations

import datetime as dt
import math
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.cathodic_protection import _kernels as kernel


@pytest.mark.parametrize(
    "a,b,life,expected",
    [
        # Audit case U4: cap at (1-0.2)/0.2 = 4 yr; 0.2*4 + 0.2*16/2 + 4 = 6.4.
        pytest.param(0.2, 0.2, 8.0, 6.4, id="audit-crossed-cap"),
        # Uncapped: 0.1*8 + 0.05*64/2 = 2.4.
        pytest.param(0.1, 0.05, 8.0, 2.4, id="uncapped"),
        # Bare steel: integral(1 dt) = 8.
        pytest.param(1.0, 0.0, 8.0, 8.0, id="bare"),
        # Intact coating: zero exposure.
        pytest.param(0.0, 0.0, 8.0, 0.0, id="intact"),
        # Zero life: zero exposure.
        pytest.param(0.2, 0.2, 0.0, 0.0, id="zero-life"),
        # Cap at installation (a = 1, b > 0): integral = T = 5.
        pytest.param(1.0, 0.3, 5.0, 5.0, id="bare-at-start"),
    ],
)
def test_exposure_matches_hand_integral(a, b, life, expected):
    assert kernel.coating_breakdown_exposure(a, b, life) == pytest.approx(
        expected, rel=1e-12, abs=1e-12
    )


def test_design_mean_and_exposure_are_separate_quantities():
    """U4: the design mean stays the capped midpoint 1.0; exposure/T is 0.8."""
    assert kernel.coating_breakdown_mean(0.2, 0.2, 8.0) == 1.0
    assert kernel.coating_breakdown_exposure(0.2, 0.2, 8.0) / 8.0 == pytest.approx(0.8)


@pytest.mark.parametrize("steps", [10, 25])
def test_cap_reached_exactly_at_end_of_life(steps):
    """a + b*T = 1 on the edge, with T built from 0.1-year steps."""
    life = math.fsum([0.1] * steps)  # 1.0 or 2.5 yr
    a = 0.3
    b = (1.0 - a) / life
    # On the edge the ramp ends at T: a*T + (1 - a)*T/2 = (1 + a)*T/2.
    assert kernel.coating_breakdown_exposure(a, b, life) == pytest.approx(
        (1.0 + a) * life / 2.0, rel=1e-9
    )


def test_cap_edge_from_decimal_inputs():
    """a = 0.2, b = 0.1, T = 8 lands on a + b*T = 1 in decimal; exposure 4.8."""
    assert kernel.coating_breakdown_exposure(0.2, 0.1, 8.0) == pytest.approx(4.8, rel=1e-12)


def test_numpy_scalar_types_accepted():
    value = kernel.coating_breakdown_exposure(np.float32(0.2), np.float64(0.2), np.int32(8))
    assert value == pytest.approx(6.4, rel=1e-6)
    assert isinstance(value, float)


def test_decimal_accepted():
    assert kernel.coating_breakdown_exposure(
        Decimal("0.2"), Decimal("0.2"), Decimal("8")
    ) == pytest.approx(6.4, rel=1e-12)


BAD_VALUES = [
    pytest.param(True, TypeError, id="bool"),
    pytest.param(np.bool_(False), TypeError, id="numpy-bool"),
    pytest.param(None, TypeError, id="none"),
    pytest.param(float("nan"), ValueError, id="nan"),
    pytest.param(float("inf"), ValueError, id="inf"),
    pytest.param(1 + 0j, TypeError, id="complex"),
    pytest.param("0.2", TypeError, id="text"),
    pytest.param(dt.timedelta(days=1), TypeError, id="timedelta"),
    pytest.param(dt.datetime(2026, 1, 1), TypeError, id="datetime"),
    pytest.param(np.ma.masked, (TypeError, ValueError), id="masked"),
    pytest.param(-0.1, ValueError, id="negative"),
]


@pytest.mark.parametrize("position", [0, 1, 2])
@pytest.mark.parametrize("bad,error", BAD_VALUES)
def test_every_input_refuses_bad_values(position, bad, error):
    args = [0.2, 0.2, 8.0]
    args[position] = bad
    with pytest.raises(error):
        kernel.coating_breakdown_exposure(*args)


@pytest.mark.parametrize("a", [1.0 + 1e-6, 2.0])
def test_initial_factor_above_one_refused(a):
    with pytest.raises(ValueError, match="a"):
        kernel.coating_breakdown_exposure(a, 0.1, 8.0)


def test_initial_factor_one_on_edge_accepted():
    """a = 1 is on the bare-steel limit and counts as in range."""
    assert kernel.coating_breakdown_exposure(1.0, 0.0, 2.0) == pytest.approx(2.0)


def test_exposure_never_exceeds_design_charge_basis():
    """Exposure / T never exceeds the capped-midpoint design mean."""
    for a in (0.0, 0.05, 0.2, 0.6, 1.0):
        for b in (0.0, 0.01, 0.2, 0.9):
            for life in (0.5, 4.0, 8.0, 40.0):
                mean = kernel.coating_breakdown_mean(a, b, life)
                exposure = kernel.coating_breakdown_exposure(a, b, life)
                assert exposure / life <= mean + 1e-12


@pytest.mark.parametrize(
    "a,b,expected",
    [
        (0.0, 0.0, 0.0),  # 1e200 * 0 = 0
        (0.2, 1e-300, 2e199),  # cap at 8e299 yr, past the life: 1e200 * (0.2 + 5e-101)
    ],
)
def test_huge_life_does_not_overflow(a, b, expected):
    """ramp_end**2 overflowed above about 1.3e154 yr; the factored form does not."""
    assert kernel.coating_breakdown_exposure(a, b, 1e200) == pytest.approx(expected)
