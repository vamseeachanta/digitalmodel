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
    # independent substitution in the cubic gives the physical root 36.204396 MPa
    assert pc == pytest.approx(36.204396, abs=1e-6)


@pytest.mark.parametrize("pel, pp", [(40.0, 40.0), (40.0, 60.0), (60.0, 40.0), (25.0, 25.0 * (1 + 1e-15))])
def test_collapse_cubic_zero_ovality_and_repeated_root(pel, pp):
    # f0 = 0: (p - p_el)(p^2 - p_p^2) = 0, so p_c = min(p_el, p_p); equal pressures give a repeated root
    s = D.collapse_cubic_solution(pel, pp, 0.0, 20.0)
    assert s.collapse_pressure == pytest.approx(min(pel, pp), rel=1e-12)


def test_collapse_cubic_tiny_ovality_near_repeated_root():
    # round-off next to the repeated root must not leave the acos domain
    s = D.collapse_cubic_solution(40.0, 40.0, 1e-12, 20.0)
    assert s.collapse_pressure == pytest.approx(40.0, rel=1e-4)
    assert s.collapse_pressure <= 40.0


def test_flow_stress_terms():
    assert D.flow_stress_beta(10.0, 0.1) == pytest.approx(0.5)
    assert D.flow_stress_beta(30.0, 0.1) == pytest.approx(0.5 * 30 / 45)
    assert D.flow_stress_beta(70.0, 0.1) == 0.0
    a = D.capped_flow_stress_coefficient(0.3, 0.02, 450e6, 535e6, 0.0, 0.0, 1.0e8)
    assert 1.0 <= a <= D.FLOW_STRESS_COEFFICIENT_CAP
    # D/t2 = 10, no pressure: beta = 0.4, alpha_c = 0.6 + 0.4 * 500/300 = 1.267 -> capped at 1.20
    assert D.capped_flow_stress_coefficient(0.3, 0.03, 300e6, 500e6, 0.0, 0.0, 1.0e8) == pytest.approx(1.2)
    assert D.capped_flow_stress_coefficient(0.3, 0.03, 300e6, 500e6, 0.0, 0.0, 1.0e8, cap=2.0) == pytest.approx(0.6 + 0.4 * 5 / 3)


def test_design_load_effect():
    assert D.design_load_effect(100.0, 50.0, 0.0, 1.1, 1.3, 1.0) == pytest.approx(175.0)
    assert D.design_load_effect(100.0, 50.0, 0.0, 1.1, 1.3, 1.0, 0.8) == pytest.approx(140.0)


def test_supplementary_flag_requires_boolean():
    with pytest.raises(ValueError, match="supplementary"):
        D.material_strength_factor("False")


def test_propagation_condition_factors():
    with pytest.raises(ValueError, match="gamma_c"):
        D.propagating_buckle_utilisation(36, 40, 1.14, 1.1, 0.5)
    assert D.propagating_buckle_utilisation(36, 40, 1.14, 1.1, 0.9) == pytest.approx(1.01574)
