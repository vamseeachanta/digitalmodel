"""#6564 item 2: the combined member check is a simplified screen, not EN 1993-1-1.

check_combined_loading takes chi = min(N_cr / N_Rk, 1) and sums the three
ratios linearly. EN 1993-1-1 (2005) uses the buckling curves of 6.3.1.2 and
the interaction factors of 6.3.3, so the result must not carry the bare
EN 1993-1-1 label. The tension check is unchanged and keeps it.
"""

import math

import pytest

from digitalmodel import codes
from digitalmodel.structural.structural_analysis.capacity import (
    COMBINED_SCREEN_REFERENCE,
    MemberCapacityChecker,
)
from digitalmodel.structural.structural_analysis.models import STEEL_S355

# Synthetic S355 member: N_Rk = 6000 mm2 x 355 MPa = 2.13 MN.
AREA = 6000.0
N_RK = AREA * 355.0
LAMBDA_BAR = 1.8134  # relative slenderness used in #6564
N_CR = N_RK / LAMBDA_BAR**2


def _combined(n_cr=N_CR):
    return MemberCapacityChecker(STEEL_S355).check_combined_loading(
        N=2.0e5, M_y=0.0, M_z=0.0, area=AREA, W_pl_y=5.0e5, W_pl_z=5.0e5,
        N_cr_y=n_cr, N_cr_z=n_cr)


def test_combined_result_is_labelled_a_simplified_screen():
    r = _combined()
    assert r.code_reference == COMBINED_SCREEN_REFERENCE
    assert r.code_reference != codes.EUROCODE_3.label
    assert r.code_reference.startswith("Simplified screen")
    assert "6.3.1.2" in r.code_reference and "6.3.3" in r.code_reference


def test_screen_chi_is_euler_ratio_not_curve_b():
    # Hand values at lambda_bar = 1.8134: Euler 1/lambda^2 = 0.304097;
    # EN 1993-1-1 curve b (alpha 0.34) gives 0.248837. The screen uses the first.
    chi = _combined().details["chi"]
    assert chi == pytest.approx(1.0 / LAMBDA_BAR**2, rel=1e-12)
    assert chi == pytest.approx(0.304097449, rel=1e-8)
    phi = 0.5 * (1 + 0.34 * (LAMBDA_BAR - 0.2) + LAMBDA_BAR**2)
    chi_b = 1.0 / (phi + math.sqrt(phi**2 - LAMBDA_BAR**2))
    assert chi_b == pytest.approx(0.248836990, rel=1e-8)
    assert chi > chi_b  # the screen is not conservative against curve b here


def test_tension_check_keeps_the_ec3_label():
    r = MemberCapacityChecker(STEEL_S355).check_tension_member(
        axial_force=1.0e5, area_gross=5000.0, area_net=4500.0)
    assert r.code_reference == codes.EUROCODE_3.label
