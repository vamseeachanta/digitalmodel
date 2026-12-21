"""#4277 item 36: the M-T charts are in wall (true) tension, not effective tension.

The report's key points use T_y = A x SMYS and its stress is T/A, so its tension
axis is wall tension T_w = T_eff + p_i A_i - p_e A_o. Before this change the axes
said "Effective Tension"; an effective tension read against them misses the
closed-end thrust.

Hand calculation (audit case): OD 0.5 m, wall 10 mm, p_i 4 MPa, p_e 0, M 0,
T_eff 4.618141 MN, allowable 288 MPa.
  d_i = 0.48 m; A = pi/4 (0.5^2 - 0.48^2) = 0.0153938 m^2
  p_i A_i = 4e6 x pi/4 x 0.48^2 = 723,823 N
  T_w = 5,341,964 N; axial = 347.02 MPa; hoop = 96 MPa
  von Mises = sqrt(347.02^2 - 347.02 x 96 + 96^2) = 310.35 MPa -> 1.0776 (FAIL)
  reading T_eff on the wall axis: axial 300.00 MPa -> 0.9214 (the former PASS)
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    PipeGeometry,
    PipeMaterial,
)
from digitalmodel.structural.analysis.wall_thickness_mt_report import (
    _von_mises_util_single,
    end_thrust,
    generate_mt_report,
    wall_tension,
)

D, T_WALL, PI = 0.5, 0.010, 4.0e6
D_I = D - 2 * T_WALL
A = math.pi / 4 * (D**2 - D_I**2)
Z = math.pi / 64 * (D**4 - D_I**4) / (D / 2)
SIGMA_H = PI * D_I / (2 * T_WALL)
T_EFF = 4.618141e6


def test_end_thrust_and_wall_tension():
    assert end_thrust(D, D_I, PI, 0.0) == pytest.approx(723_823.0, abs=1.0)
    assert end_thrust(D, D_I, 0.0, 1e6) == pytest.approx(-math.pi / 4 * D**2 * 1e6, rel=1e-12)
    assert wall_tension(T_EFF, D, D_I, PI, 0.0) == pytest.approx(5_341_964.0, abs=1.0)


def test_audit_case_fails_once_converted_to_wall_tension():
    t_w = wall_tension(T_EFF, D, D_I, PI, 0.0)
    assert t_w / A == pytest.approx(347.02e6, rel=1e-4)
    assert _von_mises_util_single(t_w, 0.0, A, Z, SIGMA_H, 288e6) == pytest.approx(1.0776, abs=5e-4)
    assert _von_mises_util_single(T_EFF, 0.0, A, Z, SIGMA_H, 288e6) == pytest.approx(0.9214, abs=5e-4)


def test_report_axes_say_wall_tension_and_give_the_conversion():
    html = generate_mt_report(
        geometry=PipeGeometry(outer_diameter=D, wall_thickness=T_WALL),
        material=PipeMaterial(grade="test", smys=400e6, smts=500e6),
        internal_pressure=PI, external_pressure=0.0, code=DesignCode.API_RP_1111,
    )
    assert "Effective Tension" not in html
    assert "Wall tension T_w (kN)" in html
    assert "Closed-end thrust" in html and "<td>723.8 kN</td>" in html
    assert "T<sub>w</sub> = T<sub>eff</sub> + P<sub>i</sub>A<sub>i</sub>" in html
