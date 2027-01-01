# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""#7292 slice: the hydropneumatic tensioner wired into the TTR screen and cases.

Comparators are worked by hand with ``math``:

* riser-top travel down relative to the host ``d = (L - sqrt(L^2 - X^2)) - s_d``
  (geometric stroke component less the host set-down ``s_d``);
* tensioner tension ``T(d) = T0 (V0 / (V0 - A d))^n`` with ``A = T0 / p0``
  and ``T0 = TF_nominal w L``.

All riser and tensioner inputs are synthetic screening values (assumed), the
same generic 10.75 in casing class as tests/subsea/riser/test_ttr_cases_7292.py;
they are not catalogue rows or a vendor tensioner.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.subsea.riser import ttr_cases
from digitalmodel.subsea.riser.ttr_screening import screen_ttr, screen_ttr_with_tensioner

G = 9.80665
OD, WT = 0.27305, 0.020244
TUBING = ((0.1143, 0.00688),)
RISER = {
    "outer_diameter_m": OD, "wall_thickness_m": WT, "inner_strings": TUBING,
    "steel_density_kg_m3": 7850.0, "youngs_modulus_pa": 207.0e9,
    "contents_density_kg_m3": 800.0,
}
CRITERIA = {"minimum_tension_factor": 1.3, "stroke_capacity_m": 7.5}
BASIS = "synthetic generic 10.75 in casing with 4.5 in tubing; assumed values, not a design"
# Synthetic gas charge: 10 MPa nominal, 2 m^3 total gas, isothermal.
TENSIONER = {"arrangement": "push_up", "nominal_gas_pressure_pa": 10.0e6,
             "gas_volume_m3": 2.0, "polytropic_exponent": 1.0}
L, X = 1020.0, 60.0


def _w() -> float:
    def ann(d, t):
        return math.pi / 4 * (d**2 - (d - 2 * t) ** 2)
    steel = ann(OD, WT) + ann(*TUBING[0])
    contents = math.pi / 4 * (OD - 2 * WT) ** 2 - ann(*TUBING[0])
    return G * (7850 * steel + 800 * contents - 1025 * math.pi / 4 * OD**2)


def _hand(tf: float, set_down: float, n: float = 1.0, dry=0) -> tuple[float, float]:
    t0 = tf * (_w() * L + 1025 * G * math.pi * OD**2 / 4 * dry)
    area = t0 / TENSIONER["nominal_gas_pressure_pa"]
    d = (L - math.sqrt(L**2 - X**2)) - set_down
    return d, t0 * (2.0 / (2.0 - area * d)) ** n


def _screen(**kw):
    args = dict(length_m=L, outer_diameter_m=OD, wall_thickness_m=WT, inner_strings=TUBING,
                steel_density_kg_m3=7850.0, youngs_modulus_pa=207.0e9,
                contents_density_kg_m3=800.0, seawater_density_kg_m3=1025.0,
                top_offset_m=X, current_load_n_per_m=0.0, minimum_tension_factor=1.3,
                stroke_capacity_m=7.5, nominal_tension_factor=1.5, host_set_down_m=0.0,
                **{k: v for k, v in TENSIONER.items()})
    args.update(kw)
    return screen_ttr_with_tensioner(**args)


def test_offset_strokes_the_riser_down_and_raises_tension():
    r = _screen()
    d, t = _hand(1.5, 0.0)
    assert r.tensioner_stroke_m == pytest.approx(d, rel=1e-12)
    assert r.tensioner_stroke_m > 0.0
    assert r.nominal_top_tension_n == pytest.approx(1.5 * _w() * L, rel=1e-12)
    assert r.screen.top_tension_n == pytest.approx(t, rel=1e-12)
    assert r.screen.top_tension_n > r.nominal_top_tension_n
    assert r.screen.tension_factor == pytest.approx(t / (_w() * L), rel=1e-12)
    assert r.tensioner_stroke_ratio == pytest.approx(d / 7.5, rel=1e-12)


def test_set_down_larger_than_geometric_stroke_lifts_the_riser_and_drops_tension():
    r = _screen(host_set_down_m=3.0, polytropic_exponent=1.4)
    d, t = _hand(1.5, 3.0, n=1.4)
    assert d < 0.0
    assert r.tensioner_stroke_m == pytest.approx(d, rel=1e-12)
    assert r.screen.top_tension_n == pytest.approx(t, rel=1e-12)
    assert r.screen.top_tension_n < r.nominal_top_tension_n
    assert r.tensioner_stroke_ratio == pytest.approx(abs(d) / 7.5, rel=1e-12)


def test_arrangement_sets_rod_motion_not_tension():
    push = _screen(arrangement="push_up")
    pull = _screen(arrangement="pull_up")
    assert push.rod_motion == "retract"
    assert pull.rod_motion == "extend"
    assert push.screen.top_tension_n == pull.screen.top_tension_n
    with pytest.raises(ValueError, match="arrangement"):
        _screen(arrangement="ram")


def test_zero_travel_gives_the_untensioned_screen():
    r = _screen(top_offset_m=0.0)
    plain = screen_ttr(length_m=L, outer_diameter_m=OD, wall_thickness_m=WT, inner_strings=TUBING,
                       steel_density_kg_m3=7850.0, youngs_modulus_pa=207.0e9,
                       contents_density_kg_m3=800.0, seawater_density_kg_m3=1025.0,
                       top_offset_m=0.0, current_load_n_per_m=0.0, minimum_tension_factor=1.3,
                       stroke_capacity_m=7.5, tension_factor=1.5)
    assert r.tensioner_stroke_m == 0.0
    assert r.screen.top_tension_n == pytest.approx(plain.top_tension_n, rel=1e-15)


def _case(**kw):
    args = dict(host_type="tlp", water_depth_m=1000.0, top_elevation_m=20.0,
                seawater_density_kg_m3=1025.0, tension_factor=1.5, top_offset_m=X,
                current_load_n_per_m=0.0, riser=RISER, criteria=CRITERIA, basis=BASIS,
                tensioner=TENSIONER, host_set_down_m=1.0)
    args.update(kw)
    return ttr_cases.ttr_case(**args)


def test_case_with_tensioner_runs_through_the_tensioner():
    case = _case()
    assert case["structure"]["tensioner"] == TENSIONER
    assert case["load_case"]["host_set_down_m"] == 1.0
    out = ttr_cases.run_ttr_case(case)
    d, t = _hand(1.5, 1.0, dry=20)
    assert out["tensioner_stroke_m"] == pytest.approx(d, rel=1e-12)
    assert out["top_tension_n"] == pytest.approx(t, rel=1e-12)
    assert out["nominal_tension_factor"] == 1.5
    assert out["tension_factor"] == pytest.approx(t / (_w() * L + 1025 * G * math.pi * OD**2 / 4 * 20), rel=1e-12)
    assert out["rod_motion"] == "retract"


def test_case_tensioner_inputs_are_refused_rather_than_defaulted():
    with pytest.raises(ValueError, match="tensioner"):
        _case(tensioner={k: v for k, v in TENSIONER.items() if k != "gas_volume_m3"})
    with pytest.raises(ValueError, match="host_set_down_m"):
        _case(host_set_down_m=None)
    with pytest.raises(ValueError, match="host_set_down_m"):
        ttr_cases.ttr_case(host_type="tlp", water_depth_m=1000.0, top_elevation_m=20.0,
                           seawater_density_kg_m3=1025.0, tension_factor=1.5, top_offset_m=X,
                           current_load_n_per_m=0.0, riser=RISER, criteria=CRITERIA,
                           basis=BASIS, host_set_down_m=1.0)


def test_case_without_tensioner_keeps_the_old_output():
    out = ttr_cases.run_ttr_case(_case(tensioner=None, host_set_down_m=None))
    assert "tensioner_stroke_m" not in out
    assert out["tension_factor"] == pytest.approx(1.5)


def test_worked_matrix_with_tensioner_has_twelve_cases():
    cases = ttr_cases.expand_ttr_matrix(
        water_depths_m=[500.0, 1000.0, 1500.0], tension_factors=[1.3, 1.6],
        top_offsets_m=[0.0, 50.0], host_type="tlp", top_elevation_m=20.0,
        seawater_density_kg_m3=1025.0, current_load_n_per_m=0.0,
        riser=RISER, criteria=CRITERIA, basis=BASIS, tensioner=TENSIONER, host_set_down_m=0.5)
    assert len(cases) == 12
    results = [ttr_cases.run_ttr_case(c) for c in cases]
    zero = [r for c, r in zip(cases, results) if c["load_case"]["top_offset_m"] == 0.0]
    # At zero offset the set-down alone lifts the riser: stroke -0.5 m, tension below nominal.
    assert all(r["tensioner_stroke_m"] == pytest.approx(-0.5) for r in zero)
    assert all(r["tension_factor"] < r["nominal_tension_factor"] for r in zero)


def test_vertical_shortening_exceeds_two_metre_capacity():
    result = _screen(length_m=1000, top_offset_m=100, host_set_down_m=3,
                     stroke_capacity_m=2, nominal_gas_pressure_pa=20e6)
    assert result.tensioner_stroke_m == pytest.approx(997 - math.sqrt(1000**2 - 100**2))
    assert not result.tensioner_stroke_within_capacity


@pytest.mark.parametrize("arrangement, motion", [("push_up", "extend"), ("pull_up", "retract")])
def test_relative_rise_reverses_rod_motion(arrangement, motion):
    assert _screen(top_offset_m=0, host_set_down_m=1, arrangement=arrangement).rod_motion == motion
    assert _screen(top_offset_m=0, arrangement=arrangement).rod_motion == "stationary"
