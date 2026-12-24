"""Independent comparator for touchdown_state (#5944): a static beam with bending stiffness.

``touchdown_state`` uses the natural catenary: no bending stiffness, tangent to a frictionless
stinger. ``ils.model.SlayModel`` solves the same lay as a large-rotation beam with EI,
continuous stinger contact and an elastic seabed (a different estimator, not the same formula).
The case is the hand check of docs/domains/installation/as-laid.md: stinger radius 200 m from
sea level, water depth 140 m, submerged weight 1 kN/m, 500 kN at lift-off (540 kN at the
firing line), steel pipe OD 0.300 m, wall 15 mm, E 200 GPa (EI 27.347 MN m2).

The catenary gives H = 400 kN, sagbend curvature 1/a = 0.0025 1/m and lift-off angle
acos(0.8) = 36.870 deg. The beam keeps H and lowers the peak sagbend curvature by about
lambda/a (lambda = sqrt(EI/H) = 8.27 m, a = 400 m): about 1.4 %. With EI divided by 100 the
beam moves toward the catenary, which shows that the two solutions share the EI -> 0 limit.
"""

import math

import numpy as np
import pytest

from digitalmodel.installation.pipelay.as_laid import touchdown_state
from digitalmodel.installation.pipelay.ils.model import SlayCase, SlayModel
from digitalmodel.installation.pipelay.ils.section import PipeSection

LAY = dict(tip_tension_N=500e3, stinger_radius_m=200.0, water_depth_m=140.0,
           lay_weight_N_m=1000.0, tension_retained=1.0, curvature_retained=1.0)


def _beam(youngs_modulus_pa):
    section = PipeSection(0.300, 0.015, 450e6, youngs_modulus_pa, hardening_exponent=None)
    case = SlayCase(section, 1000.0, 140.0, 0.0, 200.0, 540e3, seabed_stiffness_n_per_m2=1.0e7)
    model = SlayModel(case)
    _, state = model.solve()
    curvature = section.curvature(np.concatenate([state.moment_start, state.moment_end[-1:]]))
    seabed_h = float(state.axial[-5] * math.cos(state.theta[-5]))
    return float(curvature.max()), model._lift_off_deg(state), seabed_h


@pytest.fixture(scope="module")
def catenary():
    return touchdown_state(**LAY)


@pytest.fixture(scope="module")
def steel():
    return _beam(200e9)


@pytest.fixture(scope="module")
def soft():
    return _beam(2e9)  # EI / 100


def test_catenary_hand_values(catenary):
    line = catenary.line
    assert line.horizontal_tension_n == pytest.approx(400e3, rel=1e-12)
    assert 1 / line.catenary_parameter_m == pytest.approx(0.0025, rel=1e-12)
    assert math.degrees(line.lift_off_angle_rad) == pytest.approx(36.869898, rel=1e-7)
    assert catenary.residual_curvature_per_m == pytest.approx(0.0025, rel=1e-12)


def test_beam_keeps_horizontal_tension(catenary, steel):
    _, _, seabed_h = steel
    assert seabed_h == pytest.approx(catenary.line.horizontal_tension_n, rel=2e-4)


def test_bending_stiffness_lowers_peak_sagbend_curvature(catenary, steel):
    k_beam, _, _ = steel
    k_cat = catenary.residual_curvature_per_m
    lam_over_a = math.sqrt(27.347466e6 / 400e3) / 400.0  # 0.0207
    assert k_beam == pytest.approx(0.0024663, rel=1e-3)
    assert k_beam < k_cat
    assert 1 - k_beam / k_cat < lam_over_a  # 1.35 % < 2.07 %


def test_beam_lifts_off_before_the_catenary_tangent(catenary, steel):
    _, lift_off, _ = steel
    assert lift_off == pytest.approx(34.878, abs=0.01)
    assert lift_off < math.degrees(catenary.line.lift_off_angle_rad)


def test_beam_tends_to_the_catenary_as_ei_falls(catenary, steel, soft):
    k_cat = catenary.residual_curvature_per_m
    angle_cat = math.degrees(catenary.line.lift_off_angle_rad)
    assert abs(soft[0] / k_cat - 1) < abs(steel[0] / k_cat - 1)
    assert abs(soft[1] - angle_cat) < abs(steel[1] - angle_cat)
    assert soft[0] == pytest.approx(0.0024842, rel=1e-3)
    assert soft[1] == pytest.approx(36.388, abs=0.01)
