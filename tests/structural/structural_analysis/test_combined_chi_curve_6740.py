"""#6740: check_combined_loading can take chi from the EN 1993-1-1 6.3.1.2 curves.

With buckling_curve_y and buckling_curve_z given, chi is the 6.3.1.2 reduction
(Eq. 6.49 with lambda_bar = sqrt(A f_y / N_cr) and the Table 6.1
imperfection factor) per axis, and the
smaller one governs. Without them the Euler-ratio screen is unchanged. The sum
stays linear: the 6.3.3 interaction factors are not applied.
"""

import math

import numpy as np
import pytest

from digitalmodel.structural.structural_analysis.capacity import (
    COMBINED_CURVE_REFERENCE,
    COMBINED_SCREEN_REFERENCE,
    MemberCapacityChecker,
)
from digitalmodel.structural.structural_analysis.models import STEEL_S355

AREA = 6000.0  # mm2; N_Rk = 6000 x 355 = 2.13e6 N
N_RK = AREA * 355.0


def _check(n=1.5e6, n_cr_y=3.0e6, n_cr_z=3.0e6, **kw):
    return MemberCapacityChecker(STEEL_S355).check_combined_loading(
        N=n, M_y=0.0, M_z=0.0, area=AREA, W_pl_y=5.0e5, W_pl_z=5.0e5,
        N_cr_y=n_cr_y, N_cr_z=n_cr_z, **kw)


def _chi_hand(lam, alpha):
    phi = 0.5 * (1 + alpha * (lam - 0.2) + lam**2)
    return min(1.0 / (phi + math.sqrt(phi**2 - lam**2)), 1.0)


def test_issue_counterexample_curve_b_fails_where_screen_passes():
    # Hand: lambda^2 = 0.71, lambda = 0.842615; curve b phi = 0.964245,
    # chi = 1 / (0.964245 + 0.468794) = 0.697818; util = 1.5 / (0.697818 x 2.13) = 1.00918.
    screen = _check()
    assert screen.details["chi"] == 1.0
    assert screen.utilization == pytest.approx(1.5 / 2.13, rel=1e-12)
    assert screen.passes and screen.code_reference == COMBINED_SCREEN_REFERENCE
    r = _check(buckling_curve_y="b", buckling_curve_z="b")
    assert r.details["chi"] == pytest.approx(0.697818, rel=1e-5)
    assert r.utilization == pytest.approx(1.00918, rel=1e-5)
    assert not r.passes
    assert r.code_reference == COMBINED_CURVE_REFERENCE
    assert "6.3.1.2" in r.code_reference and "not" in r.code_reference


def test_each_axis_uses_its_own_curve_and_the_smaller_chi_governs():
    r = _check(n=1.0e6, n_cr_y=8.0e6, n_cr_z=2.5e6,
               buckling_curve_y="a", buckling_curve_z="c")
    lam_y, lam_z = math.sqrt(N_RK / 8.0e6), math.sqrt(N_RK / 2.5e6)
    chi_y, chi_z = _chi_hand(lam_y, 0.21), _chi_hand(lam_z, 0.49)
    assert r.details["chi_y"] == pytest.approx(chi_y, rel=1e-12)
    assert r.details["chi_z"] == pytest.approx(chi_z, rel=1e-12)
    assert r.details["chi"] == pytest.approx(min(chi_y, chi_z), rel=1e-12)
    assert r.details["lambda_bar_z"] == pytest.approx(lam_z, rel=1e-12)


def test_slenderness_exactly_0_2_gives_chi_one():
    # lambda = 0.2 when N_cr = 25 N_Rk, built the way a caller would.
    n_cr = 25 * (6000 * 355.0)
    r = _check(n_cr_y=n_cr, n_cr_z=n_cr, buckling_curve_y="d", buckling_curve_z="a0")
    assert math.isclose(r.details["chi"], 1.0, rel_tol=1e-9)


def test_numpy_scalars_accepted():
    r = _check(n=np.int32(1500000), n_cr_y=np.float32(3.0e6), n_cr_z=np.int64(3000000),
               buckling_curve_y=np.str_("b"), buckling_curve_z="b")
    assert r.details["chi"] == pytest.approx(0.697818, rel=1e-5)


def test_one_curve_without_the_other_is_refused():
    with pytest.raises(ValueError, match="both"):
        _check(buckling_curve_y="b")
    with pytest.raises(ValueError, match="both"):
        _check(buckling_curve_z="b")


@pytest.mark.parametrize("bad", ["e", "B", "", " b"])
def test_unknown_curve_text_refused(bad):
    with pytest.raises(ValueError, match="buckling_curve"):
        _check(buckling_curve_y=bad, buckling_curve_z="b")


@pytest.mark.parametrize("bad", [True, np.bool_(False), 0.34, float("nan"), 1, b"b", ["b"]])
def test_non_text_curve_refused(bad):
    with pytest.raises(TypeError, match="buckling_curve_z"):
        _check(buckling_curve_y="b", buckling_curve_z=bad)


def test_nan_force_still_refused_with_curves():
    with pytest.raises(ValueError):
        _check(n=float("nan"), buckling_curve_y="b", buckling_curve_z="b")


@pytest.mark.parametrize("bad", [True, np.bool_(True), float("nan"), 1, b"b"])
def test_non_text_curve_is_type_error_even_when_other_curve_is_none(bad):
    # Round 2 nit: the pairing check used to run first and raise ValueError.
    with pytest.raises(TypeError, match="buckling_curve_y"):
        _check(buckling_curve_y=bad)
    with pytest.raises(TypeError, match="buckling_curve_z"):
        _check(buckling_curve_z=bad)
