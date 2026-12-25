# ABOUTME: Hand-worked DNV-OS-F101 (2013) burst and combined-loading values set
# ABOUTME: beside the simplified screens, to show how far the screens sit from the code.
"""Simplified pipeline screens against DNV-OS-F101 (October 2013), Sec. 5.

assetutilities #192 asks for hand-worked cases that tell the simplified
arithmetic in ``simplified_checks`` apart from the standard's method, with
non-unity factors. Locators were read from the October 2013 edition:

- D202, Eq. 5.8: p_b = 2 t / (D - t) * f_cb * 2 / sqrt(3); Eq. 5.9 sets
  f_cb = min(f_y, f_u / 1.15). No fabrication factor enters.
- D605, Eq. 5.19: load-controlled combined loading, internal overpressure,
  for 15 <= D/t2 <= 45, p_i > p_e and |S_Sd| / S_p < 0.4. S_p and M_p are the
  plastic capacities f_y pi (D - t) t and f_y (D - t)^2 t, alpha_c is the flow
  stress parameter (Eq. 5.22) and alpha_p the pressure factor, with
  beta = (60 - D/t2) / 90.

The inputs are synthetic round numbers, not material data, and no result is an
acceptance limit. Every expected value is worked by hand in the comments; the
qualified functions are called only as a cross-check of the hand value.
"""

import math

import pytest

from digitalmodel.code_checks.dnv_os_f101 import (
    local_buckling_lcc,
    plastic_axial_capacity,
    plastic_moment_capacity,
    pressure_containment_resistance,
)
from digitalmodel.subsea.pipeline.simplified_checks import (
    burst_pressure_capacity,
    local_buckling_combined_loading,
)

EXACT = {"rel": 1e-12, "abs": 0}

# D = 0.5 m, t = 0.02 m: D/t = 25, inside 15 <= D/t <= 45.
D, T = 0.5, 0.02


def test_burst_eq_5_8_hand_value():
    # f_y = 450 * 0.96 = 432 MPa, f_u = 535 * 0.96 = 513.6 MPa,
    # f_cb = min(432, 513.6 / 1.15 = 446.6) = 432 MPa.
    # p_b = 2 * 0.02 / 0.48 * 432 * 2 / sqrt(3) = 36 * 2 / sqrt(3) = 24 sqrt(3) MPa
    #     = 41.569 MPa.
    expected = 24 * math.sqrt(3) * 1e6
    assert pressure_containment_resistance(D, T, 432e6, 513.6e6) == pytest.approx(
        expected, **EXACT
    )


def test_simplified_burst_differs_from_eq_5_8_by_closed_form_factor():
    # Simplified: 2 t / D * f_cb * alpha_fab = 0.08 * 432 * 0.85 = 29.376 MPa.
    # Ratio to Eq. 5.8: alpha_fab * (D - t) / D * sqrt(3) / 2
    #     = 0.85 * 0.96 * 0.8660 = 0.70668.
    simplified = burst_pressure_capacity(
        D, T, f_y=450e6, f_u=535e6, alpha_U=0.96, alpha_fab=0.85
    )
    standard = 24 * math.sqrt(3) * 1e6
    assert simplified == pytest.approx(29.376e6, **EXACT)
    assert simplified / standard == pytest.approx(
        0.85 * (D - T) / D * math.sqrt(3) / 2, **EXACT
    )
    # With alpha_fab = 1 the screen still differs, by (D - t) / D * sqrt(3) / 2.
    unit_fab = burst_pressure_capacity(
        D, T, f_y=450e6, f_u=535e6, alpha_U=0.96, alpha_fab=1.0
    )
    assert unit_fab / standard == pytest.approx(0.96 * math.sqrt(3) / 2, **EXACT)


# Combined loading case: f_y = 400 MPa, f_u = 500 MPa (design values),
# M = 1.0 MN.m, S = 1.0 MN, p_i - p_e = 5 MPa, gamma_m = 1.15, gamma_SC = 1.138.
FY, FU = 400e6, 500e6
M_SD, S_SD, DP = 1.0e6, 1.0e6, 5e6
GAMMA_M, GAMMA_SC = 1.15, 1.138


def _eq_5_19_hand():
    g = GAMMA_M * GAMMA_SC  # 1.3087
    s_p = FY * math.pi * (D - T) * T  # 400e6 * pi * 0.48 * 0.02 = 12.064 MN
    m_p = FY * (D - T) ** 2 * T  # 400e6 * 0.2304 * 0.02 = 1.8432 MN.m
    beta = (60 - D / T) / 90  # 35 / 90 = 0.38889
    alpha_c = (1 - beta) + beta * FU / FY  # 0.61111 + 0.38889 * 1.25 = 1.09722
    # f_cb = min(400, 500 / 1.15 = 434.8) = 400 MPa;
    # p_b = 2 * 0.02 / 0.48 * 400 * 2 / sqrt(3) = 38.490 MPa.
    p_b = 2 * T / (D - T) * FY * 2 / math.sqrt(3)
    # (p_i - p_e) / p_b = 0.1299 < 2/3, so alpha_p = 1 - beta = 0.61111.
    assert DP / p_b < 2 / 3
    alpha_p = 1 - beta
    # |S_Sd| / S_p = 0.0829 < 0.4: inside the clause's axial limit.
    assert abs(S_SD) / s_p < 0.4
    group = (g * abs(M_SD) / (alpha_c * m_p) + (g * S_SD / (alpha_c * s_p)) ** 2) ** 2
    pressure = (alpha_p * DP / (alpha_c * p_b)) ** 2
    return group + pressure, s_p, m_p, alpha_c, alpha_p, p_b


def test_eq_5_19_hand_value_and_cross_check():
    lhs, s_p, m_p, alpha_c, alpha_p, p_b = _eq_5_19_hand()
    assert lhs == pytest.approx(0.436723082132387, rel=1e-12)
    # The code_checks implementation takes alpha_c and alpha_p through the
    # capacities (its docstring); it must reproduce the hand value.
    assert plastic_axial_capacity(D, T, FY) == pytest.approx(s_p, **EXACT)
    assert plastic_moment_capacity(D, T, FY) == pytest.approx(m_p, **EXACT)
    result = local_buckling_lcc(
        design_moment=M_SD,
        design_effective_tension=S_SD,
        pressure_internal=DP,
        pressure_external=0.0,
        moment_capacity=alpha_c * m_p,
        axial_capacity=alpha_c * s_p,
        pressure_capacity=alpha_c * p_b / alpha_p,
        gamma_m=GAMMA_M,
        gamma_sc=GAMMA_SC,
    )
    assert result.utilisation == pytest.approx(lhs, **EXACT)


def test_simplified_combined_loading_differs_from_eq_5_19():
    # Simplified resistances: r = 0.02 * 400e6 / 1.3087 = 6.1129 MPa.m;
    # S_c = pi * 0.5 * r, M_c = S_c * 0.5 / 4, p_c = 2 r / 0.5.
    # U = (M / M_c)^2 + dp / p_c + |S| / S_c = 0.6941 + 0.2045 + 0.1041 = 1.0028.
    r = T * FY / (GAMMA_M * GAMMA_SC)
    s_c = math.pi * D * r
    m_c = s_c * D / 4
    p_c = 2 * r / D
    expected = (M_SD / m_c) ** 2 + DP / p_c + abs(S_SD) / s_c
    simplified = local_buckling_combined_loading(
        D, T, FY, M_SD, S_SD, DP, gamma_m=GAMMA_M, gamma_SC=GAMMA_SC
    )
    assert simplified == pytest.approx(expected, **EXACT)
    assert simplified == pytest.approx(1.0027568301319032, rel=1e-12)
    # The screen reports 1.003 where Eq. 5.19 gives 0.437 for the same loads.
    lhs = _eq_5_19_hand()[0]
    assert simplified > 1.0 > lhs
    assert simplified / lhs == pytest.approx(2.2961, rel=1e-4)
