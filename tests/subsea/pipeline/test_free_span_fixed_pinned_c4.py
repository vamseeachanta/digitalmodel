"""#5805 second read, point 1: fixed-pinned VIV stress uses a beam-theory C4.

DNV-RP-F105 (Feb 2006) Table 6-1 gives C4 for pinned-pinned (4.93) and
fixed-fixed (14.1) only. With C4 = 1.8 pi**2/2 = 8.88 and the D (D - t)
unit stress, an in-air fixed-pinned span fell from 43.10 MPa to 40.99 MPa,
under the 41.52 MPa class F in-air cutoff, and reported infinite life.

First mode, zero axial force, x from the pin, z = qx/L:
phi(z) = sin z - (sin q / sinh q) sinh z, tan q = tanh q.
C4 = (L**2 kappa_max / y_max) / 2 = q**2 |sin q| / max phi = 10.21597659.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue, PipeSpanInput
from digitalmodel.subsea.pipeline.free_span.models import (
    BoundaryConditionF105,
    EnvironmentType,
)
from digitalmodel.subsea.pipeline.free_span.span_viv_response import _C4_TABLE_6_1


def _bisect(f, a: float, b: float) -> float:
    fa = f(a)
    for _ in range(200):
        m = 0.5 * (a + b)
        fm = f(m)
        if (fm > 0) == (fa > 0):
            a, fa = m, fm
        else:
            b = m
    return 0.5 * (a + b)


def _golden_max(f, a: float, b: float) -> float:
    g = (math.sqrt(5.0) - 1.0) / 2.0
    for _ in range(200):
        c, d = b - g * (b - a), a + g * (b - a)
        if f(c) > f(d):
            b = d
        else:
            a = c
    return f(0.5 * (a + b))


def test_fixed_pinned_c4_matches_independent_beam_theory():
    q = _bisect(lambda x: math.tan(x) - math.tanh(x), 3.5, 4.5)
    r = math.sin(q) / math.sinh(q)
    phi_max = _golden_max(lambda z: math.sin(z) - r * math.sinh(z), 0.0, q)
    c4 = q**2 * abs(math.sin(q)) / phi_max
    assert q == pytest.approx(3.92660231, abs=1e-8)
    assert c4 == pytest.approx(10.21597659, rel=1e-8)
    assert _C4_TABLE_6_1[BoundaryConditionF105.FIXED_PINNED] == pytest.approx(
        c4, rel=1e-8,
    )


def test_fixed_pinned_in_air_above_class_f_cutoff_has_finite_life():
    span = PipeSpanInput(
        od_m=0.3239, wt_m=0.0159, span_length_m=30.0,
        current_velocity_ms=0.64, bc=BoundaryConditionF105.FIXED_PINNED,
        environment=EnvironmentType.IN_AIR,
    )
    r = FreespanVIVFatigue(span, submerged_weight_N_m=850.0).assess()
    assert r.cf_stress_mpa == 0.0
    assert r.il_A_over_D == pytest.approx(0.10054995, rel=1e-6)
    assert r.fn_IL_hz == pytest.approx(1.02970912, rel=1e-6)
    # 2 x 10.21597659 x 0.3239 x 0.3080 x E / 30**2 x 0.10054995
    assert r.il_stress_mpa == pytest.approx(47.13910, rel=1e-5)
    # Above the 41.52 MPa in-air cutoff: 1.0297 x 31,557,600 x S**3 / 10**11.855
    assert r.damage_per_year == pytest.approx(4.75294, rel=1e-5)
    assert math.isfinite(r.fatigue_life_years)
