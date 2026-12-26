"""#6740: check_combined_loading can apply the EN 1993-1-1 6.3.3 interaction.

With interaction="annex_b" (and both buckling curves) the utilization is the
maximum of the axial and cross-section checks and Eqs. 6.61 and 6.62
with the Annex B Table B.1 factors for members not
susceptible to torsional deformation (chi_LT = 1), class 1 and 2 sections.
Clause, equation and table numbers are assumed (not checked against a
published copy of the standard).
"""

import math
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.structural.structural_analysis.capacity import (
    COMBINED_CURVE_REFERENCE,
    COMBINED_INTERACTION_REFERENCE,
    MemberCapacityChecker,
)
from digitalmodel.structural.structural_analysis.models import STEEL_S355

FY = 355.0
AREA, WY, WZ = 6000.0, 5.0e5, 2.0e5


def _check(n=1.0e6, m_y=40.0e6, m_z=10.0e6, n_cr_y=8.0e6, n_cr_z=3.0e6, **kw):
    kw.setdefault("buckling_curve_y", "a")
    kw.setdefault("buckling_curve_z", "b")
    kw.setdefault("interaction", "annex_b")
    return MemberCapacityChecker(STEEL_S355).check_combined_loading(
        N=n, M_y=m_y, M_z=m_z, area=AREA, W_pl_y=WY, W_pl_z=WZ,
        N_cr_y=n_cr_y, N_cr_z=n_cr_z, **kw)


def _chi(lam, alpha):
    phi = 0.5 * (1 + alpha * (lam - 0.2) + lam**2)
    return min(1.0 / (phi + math.sqrt(phi**2 - lam**2)), 1.0)


def _hand(n, m_y, m_z, n_cr_y, n_cr_z, cmy=1.0, cmz=1.0, section="I"):
    n_rk = AREA * FY
    ly, lz = math.sqrt(n_rk / n_cr_y), math.sqrt(n_rk / n_cr_z)
    cy, cz = _chi(ly, 0.21), _chi(lz, 0.34)
    ny, nz = n / (cy * n_rk), n / (cz * n_rk)
    kyy = cmy * (1 + min(ly - 0.2, 0.8) * ny)
    if section == "I":
        kzz = cmz * (1 + min(2 * lz - 0.6, 1.4) * nz)
    else:
        kzz = cmz * (1 + min(lz - 0.2, 0.8) * nz)
    my, mz = abs(m_y) / (WY * FY), abs(m_z) / (WZ * FY)
    e61 = ny + kyy * my + 0.6 * kzz * mz
    e62 = nz + 0.6 * kyy * my + kzz * mz
    return e61, e62


def test_annex_b_matches_hand_working_and_exceeds_linear_sum():
    # Hand: N_Rk 2.13e6; lam_y 0.515994, chi_y (a) 0.919234; lam_z 0.842615,
    # chi_z (b) 0.697818; k_yy 1.161389, k_zz 1.730130; Eq. 6.61 0.918663,
    # Eq. 6.62 1.073501 (governs); linear sum 1.038985.
    r = _check()
    e61, e62 = _hand(1.0e6, 40.0e6, 10.0e6, 8.0e6, 3.0e6)
    assert r.details["eq_6_61"] == pytest.approx(e61, rel=1e-12)
    assert r.details["eq_6_62"] == pytest.approx(e62, rel=1e-12)
    assert r.utilization == pytest.approx(max(e61, e62), rel=1e-12)
    assert r.governing_mode == "eq_6_62"
    assert r.utilization == pytest.approx(1.073501, rel=1e-6) and not r.passes
    linear = _check(interaction=None)
    assert linear.code_reference == COMBINED_CURVE_REFERENCE
    assert r.utilization > linear.utilization
    assert r.code_reference == COMBINED_INTERACTION_REFERENCE
    assert "6.3.3" in r.code_reference and "Annex B" in r.code_reference


def test_rhs_kzz_and_cm_factors():
    r = _check(section="RHS", C_my=0.6, C_mz=0.4)
    e61, e62 = _hand(1.0e6, 40.0e6, 10.0e6, 8.0e6, 3.0e6, 0.6, 0.4, "RHS")
    assert r.utilization == pytest.approx(max(e61, e62), rel=1e-12)


def test_k_caps_apply_at_high_slenderness():
    # lam_y = sqrt(2.13e6 / 1.0e6) = 1.459 > 1.0, so kyy uses the 0.8 cap;
    # 2 lam_z - 0.6 > 1.4, so kzz uses the 1.4 cap.
    r = _check(n=0.3e6, n_cr_y=1.0e6, n_cr_z=1.0e6)
    e61, e62 = _hand(0.3e6, 40.0e6, 10.0e6, 1.0e6, 1.0e6)
    assert r.utilization == pytest.approx(max(e61, e62), rel=1e-12)


def test_cap_edge_lambda_exactly_one():
    # lam_y = 1.0 exactly when N_cr_y = N_Rk: both kyy branches agree.
    n_rk = 6000 * 355.0
    r = _check(n_cr_y=n_rk)
    e61, e62 = _hand(1.0e6, 40.0e6, 10.0e6, n_rk, 3.0e6)
    assert r.utilization == pytest.approx(max(e61, e62), rel=1e-12)


def test_cm_range_edges_and_refusals():
    _check(C_my=0.4, C_mz=1.0)
    _check(C_my=0.1 * 4, C_mz=np.float32(1.0))
    for bad in (0.39, 1.01, float("nan"), None, True, np.bool_(True), 1j, "1"):
        with pytest.raises((TypeError, ValueError)):
            _check(C_my=bad)
        with pytest.raises((TypeError, ValueError)):
            _check(C_mz=bad)


def test_numpy_integer_inputs():
    r = _check(n=np.int32(1000000), m_y=np.int64(40000000))
    e61, e62 = _hand(1.0e6, 40.0e6, 10.0e6, 8.0e6, 3.0e6)
    assert r.utilization == pytest.approx(max(e61, e62), rel=1e-12)


def test_pure_bending_and_negative_moment():
    r = _check(n=0, m_y=-40.0e6)
    e61, e62 = _hand(0.0, 40.0e6, 10.0e6, 8.0e6, 3.0e6)
    assert r.details["eq_6_61"] == pytest.approx(e61, rel=1e-12)
    assert r.details["eq_6_62"] == pytest.approx(e62, rel=1e-12)
    # N = 0: Eq. 6.61 0.225352 + 0.6 * 0.140845 = 0.309859 is below the
    # 6.2 sum 0.225352 + 0.140845 = 0.366197, which governs.
    assert r.utilization == pytest.approx(40 / 177.5 + 10 / 71, rel=1e-12)
    assert r.governing_mode == "cross_section_6_2"


def test_interaction_needs_curves_and_valid_options():
    with pytest.raises(ValueError, match="buckling curves"):
        _check(buckling_curve_y=None, buckling_curve_z=None)
    for bad in ("annex_a", "", "ANNEX_B"):
        with pytest.raises(ValueError, match="interaction"):
            _check(interaction=bad)
    for bad in (True, 1, np.bool_(False)):
        with pytest.raises(TypeError, match="interaction"):
            _check(interaction=bad)
    for bad in ("H", "", True, None):
        with pytest.raises((TypeError, ValueError), match="section"):
            _check(section=bad)


def test_default_route_unchanged():
    r = MemberCapacityChecker(STEEL_S355).check_combined_loading(
        N=1.5e6, M_y=0.0, M_z=0.0, area=AREA, W_pl_y=WY, W_pl_z=WZ,
        N_cr_y=3.0e6, N_cr_z=3.0e6)
    assert r.utilization == pytest.approx(1.5 / 2.13, rel=1e-12)


# Review round 2, point 1: with C_my < 1 Eqs. 6.61/6.62 fall below |M|/M_Rd,
# so annex_b passed a member at 2.4 M_pl. The 6.2.1(7) linear sum with
# gamma_M0 (N/N_pl + |M_y|/M_pl,y + |M_z|/M_pl,z) is now part of the result.
M_PL_Y = WY * FY  # 177.5e6 N mm


@pytest.mark.parametrize("ratio", [1.0, 2.0, 2.4, 2.5])
def test_cross_section_check_stops_false_pass(ratio):
    r = _check(n=0.0, m_y=ratio * M_PL_Y, m_z=0.0, C_my=0.4)
    # Eq. 6.61: k_yy = 0.4 (n_y = 0), so 0.4 * ratio; the 6.2 sum is ratio.
    assert r.details["eq_6_61"] == pytest.approx(0.4 * ratio, rel=1e-12)
    assert r.details["cross_section_6_2"] == pytest.approx(ratio, rel=1e-12)
    assert r.utilization == pytest.approx(ratio, rel=1e-12)
    assert r.governing_mode == "cross_section_6_2"
    assert r.passes is (ratio <= 1.0)
    assert "not_evaluated" not in r.details


def test_cross_section_gamma_m0_and_hand_case_unchanged():
    # Hand case: 6.2 sum 1e6/2.13e6 + 40e6/177.5e6 + 10e6/71e6 = 0.835681
    # (0.469484 + 0.225352 + 0.140845) < Eq. 6.62 1.073501, which still governs.
    r = _check()
    assert r.details["cross_section_6_2"] == pytest.approx(0.835681, rel=1e-6)
    assert r.governing_mode == "eq_6_62"
    r = _check(gamma_m0=1.1)
    assert r.details["cross_section_6_2"] == pytest.approx(1.1 * 0.835681, rel=1e-6)
    for bad in (0.0, -1.0, float("nan"), float("inf"), None, True,
                np.bool_(True), 1j, "1", np.timedelta64(1, "s")):
        with pytest.raises((TypeError, ValueError)):
            _check(gamma_m0=bad)


def test_annex_b_options_refused_on_other_routes():
    # Review note 4: section, C_my, C_mz and gamma_m0 act only on annex_b.
    for kw in ({"C_my": 0.4}, {"C_mz": 0.5}, {"section": "RHS"}, {"gamma_m0": 1.1}):
        with pytest.raises(ValueError, match="annex_b"):
            _check(interaction=None, **kw)
    _check(interaction=None, C_my=1.0, section="I")  # defaults stay accepted


def test_negative_interaction_term_cannot_hide_axial_overload():
    # Synthetic stress test of the allowed factors, not design values.
    # Both slendernesses 0.05 give chi = 1. N/N_b,Rd = 5, M_z/M_z,Rd = 5.
    # k_zz = 1 + (0.1 - 0.6) * 5 = -1.5, so the equations give 0.5
    # and -2.5. The cross-section sum is 1, but axial buckling fails.
    r = _check(n=1.065e6, m_y=0, m_z=35.5e6, n_cr_y=852e6, n_cr_z=852e6, gamma_m1=10)
    assert r.details["cross_section_6_2"] == pytest.approx(1)
    assert r.utilization == pytest.approx(5)
    assert r.governing_mode == "axial_buckling"
    assert not r.passes


def test_tension_cannot_underflow_to_pure_bending():
    with pytest.raises(ValueError, match="tension"):
        _check(n=Decimal("-1e-400"))


@pytest.mark.parametrize("inputs", [
    {"n_cr_y": 1e-200},  # overflow in the curve calculation
    {"gamma_m1": 1e308},  # overflow in the interaction products
    {"n": 1e308, "gamma_m1": 1e308, "m_y": 0, "m_z": 0},  # inf times zero
    {"gamma_m0": 1e308, "n": 1e308},  # cross-section ratio
])
def test_nonfinite_derived_quantities_are_refused(inputs):
    with pytest.raises(ValueError):
        _check(**inputs)


def test_both_axis_resistances_must_be_finite():
    # The smaller z resistance is finite, but 2.13e6 / 1e-302 overflows on y.
    with pytest.raises(ValueError, match="resistance"):
        MemberCapacityChecker(STEEL_S355).check_combined_loading(
            0, 0, 0, AREA, 1, 1, 1e8, 3e4, gamma_m1=1e-302,
            buckling_curve_y="a", buckling_curve_z="b", interaction="annex_b")


@pytest.mark.parametrize("factor", ["gamma_m0", "gamma_m1"])
@pytest.mark.parametrize("axial", [False, True])
def test_subnormal_resistance_cannot_round_an_overload_down_to_one(factor, axial):
    # 355 * 1e-18 / 1e308 = 3.55e-324. The smallest float is
    # 4.940656e-324, so the actual ratio is 1.392, not 1.
    tiny = math.ulp(0.0)
    with pytest.raises(ValueError, match="resistance"):
        MemberCapacityChecker(STEEL_S355).check_combined_loading(
            tiny if axial else 0, 0 if axial else tiny, 0,
            1e-18 if axial else AREA, WY if axial else 1e-18, WZ, 8e6, 3e6,
            buckling_curve_y="a", buckling_curve_z="b", interaction="annex_b",
            **{factor: 1e308})
