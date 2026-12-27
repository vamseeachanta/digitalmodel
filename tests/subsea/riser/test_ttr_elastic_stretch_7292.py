# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""#7292 slice: elastic stretch change coupled into the TTR tensioner stroke.

Comparators are worked by hand with ``math`` and do not call the code under test:

* isothermal gas (``n = 1``): ``T(d) = T0 V0 / (V0 - A d)``, so the coupled
  stroke ``d = d_r - (T(d) - T0) c`` with ``c = L / (E A_s)`` is the smaller
  root of the quadratic ``A d^2 - (V0 + A d_r + T0 A c) d + d_r V0 = 0``;
* small strokes: gas spring ``k0 = n T0 A / V0`` and riser ``1 / c`` in
  series, ``d ~ d_r / (1 + k0 c)``, the first-order limit for any ``n``;
* a riser of infinite axial stiffness gives the rigid-riser stroke.

All riser and tensioner inputs are synthetic screening values (assumed), the
same generic 10.75 in casing class as test_ttr_tensioner_wiring_7292.py; they
are not catalogue rows or a vendor tensioner.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.subsea.riser import ttr_cases
from digitalmodel.subsea.riser.ttr_screening import (
    TENSIONER_NOT_ESTABLISHED,
    screen_ttr_with_tensioner,
)

G = 9.80665
OD, WT = 0.27305, 0.020244
TUBING = ((0.1143, 0.00688),)
E = 207.0e9
P0, V0 = 10.0e6, 2.0
L, X = 1020.0, 60.0
RISER = {
    "outer_diameter_m": OD, "wall_thickness_m": WT, "inner_strings": TUBING,
    "steel_density_kg_m3": 7850.0, "youngs_modulus_pa": E,
    "contents_density_kg_m3": 800.0,
}
CRITERIA = {"minimum_tension_factor": 1.3, "stroke_capacity_m": 7.5}
BASIS = "synthetic generic 10.75 in casing with 4.5 in tubing; assumed values, not a design"
TENSIONER = {"arrangement": "push_up", "nominal_gas_pressure_pa": P0,
             "gas_volume_m3": V0, "polytropic_exponent": 1.0}


def _ann(d: float, t: float) -> float:
    return math.pi / 4 * (d**2 - (d - 2 * t) ** 2)


def _w() -> float:
    steel = _ann(OD, WT) + _ann(*TUBING[0])
    contents = math.pi / 4 * (OD - 2 * WT) ** 2 - _ann(*TUBING[0])
    return G * (7850 * steel + 800 * contents - 1025 * math.pi / 4 * OD**2)


def _screen(**kw):
    args = dict(length_m=L, outer_diameter_m=OD, wall_thickness_m=WT, inner_strings=TUBING,
                steel_density_kg_m3=7850.0, youngs_modulus_pa=E,
                contents_density_kg_m3=800.0, seawater_density_kg_m3=1025.0,
                top_offset_m=X, current_load_n_per_m=0.0, minimum_tension_factor=1.3,
                stroke_capacity_m=7.5, nominal_tension_factor=1.5, host_set_down_m=0.0,
                elastic_stretch=True, **TENSIONER)
    args.update(kw)
    return screen_ttr_with_tensioner(**args)


def _isothermal_hand(set_down: float, youngs: float = E, dry=0) -> tuple[float, float, float]:
    """(stroke, tension, stretch) from the closed-form quadratic, n = 1."""
    t0 = 1.5 * (_w() * L + 1025 * G * math.pi * OD**2 / 4 * dry)
    a = t0 / P0
    c = L / (youngs * _ann(OD, WT))
    d_r = (math.hypot(L, X) - L) - set_down
    b = V0 + a * d_r + t0 * a * c
    # Smaller root, written to avoid cancellation: 2 d_r V0 / (b + sqrt(b^2 - 4 a d_r V0)).
    d = 2.0 * d_r * V0 / (b + math.sqrt(b * b - 4.0 * a * d_r * V0))
    t = t0 * V0 / (V0 - a * d)
    return d, t, (t - t0) * c


def test_isothermal_stroke_matches_the_closed_form_quadratic():
    r = _screen()
    d, t, e = _isothermal_hand(0.0)
    assert r.elastic_stretch_included is True
    assert r.tensioner_stroke_m == pytest.approx(d, rel=1e-9)
    assert r.screen.top_tension_n == pytest.approx(t, rel=1e-9)
    assert r.elastic_stretch_change_m == pytest.approx(e, rel=1e-7)
    # The stretch takes up part of the rigid stroke, so both stroke and tension fall.
    rigid = _screen(elastic_stretch=False)
    assert 0.0 < r.tensioner_stroke_m < rigid.tensioner_stroke_m
    assert r.screen.top_tension_n < rigid.screen.top_tension_n
    # Stroke plus stretch is the rigid travel (geometric component less set-down).
    assert r.tensioner_stroke_m + r.elastic_stretch_change_m == pytest.approx(
        rigid.tensioner_stroke_m, rel=1e-9)


def test_set_down_lift_shortens_the_riser_and_matches_the_quadratic():
    r = _screen(host_set_down_m=3.0)
    d, t, e = _isothermal_hand(3.0)
    assert d < 0.0 and e < 0.0
    assert r.tensioner_stroke_m == pytest.approx(d, rel=1e-9)
    assert r.screen.top_tension_n == pytest.approx(t, rel=1e-9)
    assert r.elastic_stretch_change_m == pytest.approx(e, rel=1e-7)
    rigid = _screen(host_set_down_m=3.0, elastic_stretch=False)
    assert rigid.tensioner_stroke_m < r.tensioner_stroke_m < 0.0


@pytest.mark.parametrize("n", [1.0, 1.4])
def test_small_offset_is_the_series_spring_limit(n):
    x = 5.0
    r = _screen(top_offset_m=x, polytropic_exponent=n)
    t0 = 1.5 * _w() * L
    a = t0 / P0
    k0 = n * t0 * a / V0
    c = L / (E * _ann(OD, WT))
    d_r = x * x / (math.hypot(L, x) + L)
    # First-order limit; the gas spring stiffens over the stroke, hence 1e-4.
    assert r.tensioner_stroke_m == pytest.approx(d_r / (1.0 + k0 * c), rel=1e-4)


def test_very_stiff_riser_recovers_the_rigid_stroke():
    stiff = _screen(youngs_modulus_pa=E * 1e9)
    rigid = _screen(elastic_stretch=False)
    assert stiff.tensioner_stroke_m == pytest.approx(rigid.tensioner_stroke_m, rel=1e-8)
    assert abs(stiff.elastic_stretch_change_m) < 1e-8


def test_soft_riser_quadratic_check_at_low_modulus():
    # A tenth of the steel modulus makes the stretch term large; the closed form still holds.
    r = _screen(youngs_modulus_pa=E / 10.0)
    d, t, _ = _isothermal_hand(0.0, youngs=E / 10.0)
    assert r.tensioner_stroke_m == pytest.approx(d, rel=1e-9)
    assert r.screen.top_tension_n == pytest.approx(t, rel=1e-9)


def test_zero_travel_stays_zero():
    r = _screen(top_offset_m=0.0)
    assert r.tensioner_stroke_m == 0.0
    assert r.elastic_stretch_change_m == 0.0


def test_gaps_name_the_stretch_model_instead_of_the_rigid_riser():
    with_stretch = _screen()
    without = _screen(elastic_stretch=False)
    assert without.not_established == TENSIONER_NOT_ESTABLISHED
    assert without.elastic_stretch_included is False
    assert without.elastic_stretch_change_m == 0.0
    assert with_stretch.not_established[0].startswith("Elastic stretch counts the outer casing only")
    assert with_stretch.not_established[1:] == TENSIONER_NOT_ESTABLISHED[1:]


def test_inner_string_gap_is_an_assumption_with_its_bias_named():
    # Follow-up to #7591: an inner string fixed downhole and hung from the tree
    # shares the tension change, so "inner strings carry no tension change" is a
    # modelling assumption, not a fact; the gap line must say so and name the bias.
    line = _screen().not_established[0]
    assert "carry no tension change)" not in line
    assert "inner strings are assumed to carry no tension change" in line
    # Equal strain increases EA by the tubing contribution in the hand quadratic.
    shared_e = E * (1 + _ann(*TUBING[0]) / _ann(OD, WT))
    assert _screen().screen.top_tension_n < _isothermal_hand(0.0, shared_e)[1]
    lift = _screen(host_set_down_m=3.59).screen
    shared_tf = _isothermal_hand(3.59, shared_e)[1] / (_w() * L)
    assert lift.tension_factor == pytest.approx(1.300404)
    assert shared_tf == pytest.approx(1.299544)
    assert shared_tf < lift.minimum_tension_factor < lift.tension_factor
    assert "understates top tension during gas compression" in line
    assert "overstates it during expansion" in line


def test_bad_inputs_are_refused():
    with pytest.raises(ValueError, match="elastic_stretch"):
        _screen(elastic_stretch=1)
    with pytest.raises(ValueError, match="youngs_modulus_pa"):
        _screen(youngs_modulus_pa=0.0)


def _case(**kw):
    args = dict(host_type="tlp", water_depth_m=1000.0, top_elevation_m=20.0,
                seawater_density_kg_m3=1025.0, tension_factor=1.5, top_offset_m=X,
                current_load_n_per_m=0.0, riser=RISER, criteria=CRITERIA, basis=BASIS,
                tensioner=TENSIONER, host_set_down_m=0.0, elastic_stretch=True)
    args.update(kw)
    return ttr_cases.ttr_case(**args)


def test_case_spec_carries_the_switch_and_runs_through_the_coupled_stroke():
    case = _case()
    assert case["load_case"]["elastic_stretch"] is True
    out = ttr_cases.run_ttr_case(case)
    d, t, e = _isothermal_hand(0.0, dry=20)
    assert out["elastic_stretch_included"] is True
    assert out["tensioner_stroke_m"] == pytest.approx(d, rel=1e-9)
    assert out["top_tension_n"] == pytest.approx(t, rel=1e-9)
    assert out["elastic_stretch_change_m"] == pytest.approx(e, rel=1e-7)


def test_case_default_keeps_the_rigid_stroke_and_plain_case_refuses_the_switch():
    out = ttr_cases.run_ttr_case(_case(elastic_stretch=False))
    assert out["elastic_stretch_included"] is False
    assert out["elastic_stretch_change_m"] == 0.0
    with pytest.raises(ValueError, match="elastic_stretch needs a tensioner"):
        _case(tensioner=None, host_set_down_m=None)
