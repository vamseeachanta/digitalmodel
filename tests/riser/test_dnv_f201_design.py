"""Hand-worked checks of the DNV-OS-F201 riser design steps."""
import math

import pytest

from digitalmodel.riser import dnv_f201_design as D


def test_walls_and_diameter():
    assert D.material_strength_factor(True) == 1.0
    assert D.material_strength_factor(False) == 0.96
    assert D.outer_diameter_from_bore(200.0, 20.0) == 240.0
    assert D.wall_thickness_t1(20.0, 0.125, 3.0, tolerance_is_fraction=True) == pytest.approx(14.5)
    assert D.wall_thickness_t1(20.0, 1.0, 3.0, tolerance_is_fraction=False) == pytest.approx(16.0)
    assert D.wall_thickness_t2(20.0, 3.0) == pytest.approx(17.0)


def test_derating_and_pressures():
    temps, ders = [50.0, 100.0, 200.0], [0.0, 30.0, 70.0]
    assert D.derating_from_curve(20.0, temps, ders) == 0.0
    assert D.derating_from_curve(75.0, temps, ders) == pytest.approx(15.0)
    assert D.derating_from_curve(250.0, temps, ders) == pytest.approx(90.0)  # last segment extended
    # 10 MPa at 0 m, 20 MPa at -1000 m: 15 MPa at -500 m
    assert D.interpolated_pressure(-500.0, 0.0, 10.0, -1000.0, 20.0) == pytest.approx(15.0)
    assert D.hydrostatic_pressure(1025.0, 9.81, 1000.0) == pytest.approx(10055250.0)


def test_utilisations():
    assert D.pressure_containment_utilisation(30.0, 50.0, 1.14, 1.15) == pytest.approx(30 * 1.14 * 1.15 / 50)
    assert D.system_collapse_utilisation(10.0, 30.0, 1.04, 1.15) == pytest.approx(10 * 1.15 * 1.04 / 30)
    assert D.propagating_buckle_utilisation(10.0, 20.0, 1.04, 1.15) == pytest.approx(10 * 1.15 * 1.04 / 20)


def test_collapse_cubic_root_satisfies_the_collapse_equation():
    pel, pp, f0, dt = 40.0, 60.0, 0.005, 20.0
    s = D.collapse_cubic_solution(pel, pp, f0, dt)
    pc = s.collapse_pressure if hasattr(s, "collapse_pressure") else s[-1]
    # (pc - pel)(pc^2 - pp^2) = pc pel pp f0 D/t
    assert (pc - pel) * (pc**2 - pp**2) == pytest.approx(pc * pel * pp * f0 * dt, rel=1e-9)
    assert 0.0 < pc < min(pel, pp)


def test_flow_stress_terms():
    assert D.flow_stress_beta(10.0, 0.1) == pytest.approx(0.5)
    assert D.flow_stress_beta(30.0, 0.1) == pytest.approx(0.5 * 30 / 45)
    assert D.flow_stress_beta(70.0, 0.1) == 0.0
    a = D.capped_flow_stress_coefficient(0.3, 0.02, 450e6, 535e6, 0.0, 0.0, 1.0e8)
    assert 1.0 <= a <= D.FLOW_STRESS_COEFFICIENT_CAP


def test_design_load_effect():
    assert D.design_load_effect(100.0, 50.0, 0.0, 1.1, 1.3, 1.0) == pytest.approx(175.0)
    assert D.design_load_effect(100.0, 50.0, 0.0, 1.1, 1.3, 1.0, 0.8) == pytest.approx(140.0)
