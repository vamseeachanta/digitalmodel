"""Midship deflection of a floating hull girder from still-water bending (#9477).

Euler-Bernoulli bending only, one second moment of area along the length,
deflection measured from the straight line through the two ends.
"""

import math

import numpy as np
import pytest

from digitalmodel.naval_architecture.hull_girder_deflection import hull_girder_deflection
from digitalmodel.naval_architecture.hull_girder_screening import (
    G_M_S2,
    LoadStrip,
    still_water_from_strips,
    still_water_sf_bm,
)


def _sagging_barge():
    # 100 m barge, buoyancy 10 t/m; weight 6, 14, 6 t/m over 25, 50, 25 m.
    return still_water_from_strips(
        [LoadStrip(25.0, 6.0, 10.0), LoadStrip(75.0, 14.0, 10.0), LoadStrip(100.0, 6.0, 10.0)]
    )


def test_three_strip_barge_matches_moment_area_hand_check():
    """Moment-area hand check of the symmetric three-strip barge.

    M(x) = -2 x^2 t m on 0-25 m and -1250 - 100 s + 2 s^2 (s = x - 25) on
    25-50 m, so M(50) = -2500 t m (sagging). The slope is zero at midship,
    so midship sits below the ends by integral_0^50 x M dx / EI:
    -195 312.5 - 2 018 229.167 = -2 213 541.667 t m^3 = -6 640 625/3 t m^3.
    """
    sw = _sagging_barge()
    e_pa, i_m4 = 2.0e11, 1.0
    out = hull_girder_deflection(sw, youngs_modulus_pa=e_pa, second_moment_m4=i_m4)
    expected = -6_640_625 / 3 * G_M_S2 * 1e3 / (e_pa * i_m4)
    assert out.midship_x_m == 50.0
    assert out.midship_deflection_m == pytest.approx(expected, rel=1e-12)
    assert out.midship_deflection_m < 0  # sagging: midship below the ends
    assert out.max_deflection_m == pytest.approx(expected, rel=1e-12)
    assert out.x_max_deflection_m == pytest.approx(50.0)
    assert out.deflection_m[0] == 0.0 and out.deflection_m[-1] == pytest.approx(0.0, abs=1e-15)


def test_cosine_load_matches_closed_form():
    """q = q0 cos(2 pi x / L) gives M = q0 L^2 (1 - cos(2 pi x / L)) / (4 pi^2),
    a hog. With w'' = -M / EI, midship rises above the end chord by
    q0 L^4 (1/8 + 1/(2 pi^2)) / (4 pi^2 EI)."""
    length, q0 = 120.0, 3.0
    x = np.linspace(0.0, length, 2001)
    weight = 10.0 + q0 * np.cos(2 * math.pi * x / length)
    sw = still_water_sf_bm(x, weight, np.full_like(x, 10.0), closure_correction=False)
    ei = 2.06e11 * 2.5
    out = hull_girder_deflection(sw, youngs_modulus_pa=2.06e11, second_moment_m4=2.5)
    m_scale = q0 * length**2 / (4 * math.pi**2) * G_M_S2 * 1e3
    expected = m_scale * length**2 * (1 / 8 + 1 / (2 * math.pi**2)) / ei
    assert out.midship_deflection_m == pytest.approx(expected, rel=1e-5)
    assert out.midship_deflection_m > 0  # hogging: midship above the ends


def test_stiffness_scales_inversely_and_is_required():
    sw = _sagging_barge()
    a = hull_girder_deflection(sw, youngs_modulus_pa=2.0e11, second_moment_m4=1.0)
    b = hull_girder_deflection(sw, youngs_modulus_pa=2.0e11, second_moment_m4=4.0)
    assert b.midship_deflection_m == pytest.approx(a.midship_deflection_m / 4, rel=1e-12)
    for bad in (0.0, -1.0, math.nan, math.inf):
        with pytest.raises(ValueError):
            hull_girder_deflection(sw, youngs_modulus_pa=bad, second_moment_m4=1.0)
        with pytest.raises(ValueError):
            hull_girder_deflection(sw, youngs_modulus_pa=2.0e11, second_moment_m4=bad)


def test_midship_between_stations_equals_split_strip():
    """An asymmetric balanced barge whose midship is not a station gives the
    same midship deflection as the same load with a strip boundary there."""
    w2 = 12.0
    w3 = (23_000 - 200 * 20) / 2250  # force and moment balance, buoyancy 10 t/m
    w1 = 20 - 1.5 * w3
    plain = [LoadStrip(20.0, w1, 10.0), LoadStrip(70.0, w2, 10.0), LoadStrip(100.0, w3, 10.0)]
    split = [plain[0], LoadStrip(50.0, w2, 10.0), *plain[1:]]
    sw_plain = still_water_from_strips(plain)
    assert 50.0 not in sw_plain.x_m
    kwargs = dict(youngs_modulus_pa=2.0e11, second_moment_m4=1.5)
    a = hull_girder_deflection(sw_plain, **kwargs)
    b = hull_girder_deflection(still_water_from_strips(split), **kwargs)
    assert a.midship_deflection_m == pytest.approx(b.midship_deflection_m, rel=1e-12)
    assert a.midship_deflection_m != 0.0


def _asymmetric_strips(n_split=1):
    # Website #815 review case: net load 14, -28/3, 2/3 t/m over 0-10, 10-30,
    # 30-100 m (weight minus buoyancy; buoyancy 10 t/m). Force and moment balance.
    spans = [(0.0, 10.0, 14.0), (10.0, 30.0, -28 / 3), (30.0, 100.0, 2 / 3)]
    strips = []
    for x0, x1, net in spans:
        for k in range(1, n_split + 1):
            strips.append(LoadStrip(x0 + (x1 - x0) * k / n_split, 10.0 + net, 10.0))
    return still_water_from_strips(strips)


def test_max_deflection_between_stations_matches_subdivided_strips():
    """The largest deflection lies inside a segment, not at a station.

    The same loading split into 100 sub-strips per strip samples the curve
    finely; the true maximum of the coarse model must agree with it and lie
    at a point of zero slope relative to the end chord (website #815 review:
    station sampling gave the 50 m value, over 5 % below the 39.8 m value).
    """
    kwargs = dict(youngs_modulus_pa=2.0e11, second_moment_m4=1.0)
    coarse = hull_girder_deflection(_asymmetric_strips(), **kwargs)
    fine = hull_girder_deflection(_asymmetric_strips(100), **kwargs)
    assert coarse.midship_deflection_m == pytest.approx(fine.midship_deflection_m, rel=1e-10)
    assert abs(fine.max_deflection_m) > 1.05 * abs(coarse.midship_deflection_m)
    assert coarse.max_deflection_m == pytest.approx(fine.max_deflection_m, rel=1e-6)
    assert coarse.x_max_deflection_m == pytest.approx(fine.x_max_deflection_m, abs=0.5)
    assert coarse.x_max_deflection_m not in coarse.x_m
    # Every station value stays within the reported maximum.
    assert max(abs(d) for d in fine.deflection_m) <= abs(coarse.max_deflection_m) * (1 + 1e-12)
