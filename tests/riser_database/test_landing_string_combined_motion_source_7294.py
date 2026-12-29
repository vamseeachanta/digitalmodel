"""Combined motion (rotating while tripping): the published velocity split (#7294).

Tikhonov, Giers, Yakhimovich, Shemyakinsky and Ring (2012), "Multi-component
friction testing of full-scale drill pipe specimen", WIT Transactions on
Engineering Sciences 76 (Tribology and Design II), doi:10.2495/TD120061,
p. 67, eqs (2) and (3), after Samuel (2010) IADC/SPE 128059: the friction
force acts opposite the resultant of the hoop velocity v_phi = 0.5 omega d
and the axial velocity v, and its components are

    f_theta = k_theta0 v_phi / (v_phi**2 + v**2)**0.5      (2)
    f_a     = k_a0     v     / (v_phi**2 + v**2)**0.5      (3)

The screen takes k_theta0 = k_a0 = mu (isotropic friction) and d = 2 r at the
tool joint. The same page notes that for v_phi >> v, f_theta -> k_theta0 and
f_a -> k_a0 v / v_phi.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.riser_database import landing_string_joints as lsj


def _paper(mu, trip_speed, rpm, radius):
    omega = rpm * 2.0 * math.pi / 60.0
    v_phi = 0.5 * omega * (2.0 * radius)
    root = (v_phi**2 + trip_speed**2) ** 0.5
    return mu * trip_speed / root, mu * v_phi / root  # eq (3), eq (2)


@pytest.mark.parametrize(
    ("mu", "speed", "rpm", "radius"),
    [(0.25, 0.3, 40.0, 0.10795), (0.3, 0.05, 120.0, 0.0635), (0.2, 1.0, 5.0, 0.0889)],
)
def test_split_matches_tikhonov_2012_eqs_2_and_3(mu, speed, rpm, radius):
    axial, hoop = lsj._friction_components(mu, speed, rpm, radius)
    paper_axial, paper_hoop = _paper(mu, speed, rpm, radius)
    assert axial == pytest.approx(paper_axial, rel=1e-12)
    assert hoop == pytest.approx(paper_hoop, rel=1e-12)


def test_hand_case_three_four_five():
    # Rim speed 0.4 m/s at r = 0.1 m: omega = 4 rad/s, rpm = 120 / pi.
    # v = 0.3 m/s, root = 0.5 m/s: f_a = 0.25 x 0.6 = 0.15, f_theta = 0.25 x 0.8 = 0.20.
    axial, hoop = lsj._friction_components(0.25, 0.3, 120.0 / math.pi, 0.1)
    assert axial == pytest.approx(0.15, rel=1e-12)
    assert hoop == pytest.approx(0.20, rel=1e-12)


def test_fast_rotation_limit_stated_on_p67():
    # v_phi = 1000 v: f_theta -> mu and f_a -> mu v / v_phi to O((v/v_phi)**2).
    axial, hoop = lsj._friction_components(0.25, 0.001, 60.0 / (2.0 * math.pi), 1.0)
    assert hoop == pytest.approx(0.25, rel=1e-6)
    assert axial == pytest.approx(0.25 * 0.001, rel=1e-6)


def test_method_text_cites_the_published_split():
    # The combined-motion example of test_landing_string_drag_7294.py (MOTION).
    from tests.riser_database.test_landing_string_drag_7294 import MOTION, _screen

    result = _screen(MOTION, torque_lbf_ft=40000.0)
    method = result["wall_contact"]["method"]
    assert "doi:10.2495/TD120061" in method
    assert "eqs (2) and (3)" in method
    assert "isotropic" in method
