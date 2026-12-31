# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""#7292 slice: hydropneumatic tensioner tension against stroke.

Comparators are the polytropic gas law ``p V^n = constant`` worked by hand
with ``math``: Boyle's law for ``n = 1`` (isothermal) and ``n = 1.4`` as a
second exponent. Tensioner inputs are synthetic screening values (assumed),
not catalogue rows or a vendor tensioner.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.subsea.riser.ttr_tensioner import (
    screen_tensioner_stroke,
    tensioner_stiffness_n_per_m,
    tensioner_tension_n,
)

# Synthetic: 2 MN at 10 MPa gives an effective piston area of 0.2 m^2.
T0, P0, V0 = 2.0e6, 10.0e6, 2.0
GAS = {"nominal_tension_n": T0, "nominal_gas_pressure_pa": P0, "gas_volume_m3": V0}


def test_isothermal_compression_follows_boyle():
    # 1 m of stroke sweeps 0.2 m^3: V = 1.8 m^3, T = 2e6 * 2 / 1.8.
    t = tensioner_tension_n(1.0, polytropic_exponent=1.0, **GAS)
    assert t == pytest.approx(2.0e6 * 2.0 / 1.8, rel=1e-12)
    assert t == pytest.approx(2.222222e6, rel=1e-6)


def test_polytropic_expansion_drops_tension():
    t = tensioner_tension_n(-1.0, polytropic_exponent=1.4, **GAS)
    assert t == pytest.approx(2.0e6 * (2.0 / 2.2) ** 1.4, rel=1e-12)
    assert t == pytest.approx(1.750170e6, rel=1e-6)


def test_nominal_stroke_returns_nominal_tension():
    assert tensioner_tension_n(0.0, polytropic_exponent=1.3, **GAS) == pytest.approx(T0, rel=1e-15)


def test_stiffness_matches_derivative():
    # Analytic k = n T A / V; at nominal, 1.4 * 2e6 * 0.2 / 2 = 280 kN/m.
    k0 = tensioner_stiffness_n_per_m(0.0, polytropic_exponent=1.4, **GAS)
    assert k0 == pytest.approx(2.8e5, rel=1e-12)
    h = 1e-4
    up = tensioner_tension_n(0.5 + h, polytropic_exponent=1.4, **GAS)
    dn = tensioner_tension_n(0.5 - h, polytropic_exponent=1.4, **GAS)
    k = tensioner_stiffness_n_per_m(0.5, polytropic_exponent=1.4, **GAS)
    assert k == pytest.approx((up - dn) / (2 * h), rel=1e-7)


def test_stroke_screen_reports_band_and_ratio():
    r = screen_tensioner_stroke(stroke_down_m=-1.0, stroke_up_m=1.0, polytropic_exponent=1.0, **GAS)
    assert r.effective_piston_area_m2 == pytest.approx(0.2, rel=1e-15)
    assert r.tension_min_n == pytest.approx(2.0e6 * 2.0 / 2.2, rel=1e-12)
    assert r.tension_max_n == pytest.approx(2.0e6 * 2.0 / 1.8, rel=1e-12)
    assert r.tension_ratio == pytest.approx(2.2 / 1.8, rel=1e-12)
    assert r.stiffness_nominal_n_per_m == pytest.approx(2.0e5, rel=1e-12)
    assert any("not established" in s for s in r.not_established)


def test_stroke_that_empties_the_gas_volume_is_refused():
    # 10 m sweeps 2 m^3: the gas volume reaches zero.
    with pytest.raises(ValueError, match="gas volume"):
        tensioner_tension_n(10.0, polytropic_exponent=1.0, **GAS)


@pytest.mark.parametrize("bad", [0.0, -1.0, math.nan, math.inf, True, "1"])
def test_bad_inputs_are_refused(bad):
    with pytest.raises(ValueError):
        tensioner_tension_n(0.0, polytropic_exponent=bad, **GAS)
    with pytest.raises(ValueError):
        tensioner_tension_n(0.0, polytropic_exponent=1.0, nominal_tension_n=bad,
                            nominal_gas_pressure_pa=P0, gas_volume_m3=V0)


def test_band_must_bracket_nominal():
    with pytest.raises(ValueError, match="stroke_down_m"):
        screen_tensioner_stroke(stroke_down_m=0.5, stroke_up_m=1.0, polytropic_exponent=1.0, **GAS)


@pytest.mark.parametrize("response", [tensioner_tension_n, tensioner_stiffness_n_per_m])
def test_exact_swept_volume_despite_roundoff(response):
    # A s = 1.5/20 x 3 = 0.225 m³.
    with pytest.raises(ValueError, match="gas volume"):
        response(3, nominal_tension_n=1.5e6, nominal_gas_pressure_pa=20e6,
                 gas_volume_m3=0.225, polytropic_exponent=1)
