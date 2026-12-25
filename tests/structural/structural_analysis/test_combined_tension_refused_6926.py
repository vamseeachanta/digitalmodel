"""#6926: check_combined_loading dropped the axial term for tension (N < 0).

The combined screen covers compression only (util_N = N / (chi N_Rk / gamma_M1)
for N > 0). A tension load returned util_N = 0 and could pass for a member far
above yield. It is now refused, pointing the caller to check_tension_member.
Inputs that made a design resistance zero or infinite (N_cr or gamma_M1 of
1e-320) are refused too.

Synthetic member: S355, A 6000 mm^2, W_pl,y 5e5 mm^3, W_pl,z 2e5 mm^3,
N_cr,y 5000 kN, N_cr,z 4000 kN, gamma_M1 1.0.
"""
import datetime

import numpy as np
import pytest

from digitalmodel.structural.structural_analysis import STEEL_S355, MemberCapacityChecker

BASE = dict(N=2.0e6, M_y=-1.0e8, M_z=0.0, area=6000.0, W_pl_y=5e5, W_pl_z=2e5,
            N_cr_y=5e6, N_cr_z=4e6, gamma_m1=1.0)


def _check(**over):
    return MemberCapacityChecker(STEEL_S355).check_combined_loading(**{**BASE, **over})


@pytest.mark.parametrize("n", [-1.0e9, -2.0e6, -1e-300, np.int32(-5), np.float32(-1.0)])
def test_tension_is_refused(n):
    with pytest.raises(ValueError, match="check_tension_member"):
        _check(N=n)


def test_compression_value_unchanged():
    # chi = min(4e6 / 2.13e6, 1) = 1; 2e6 / 2.13e6 + 1e8 / 1.775e8
    # = 0.938967 + 0.563380 = 1.502347 (issue table, compression row).
    result = _check()
    assert result.utilization == pytest.approx(2e6 / 2.13e6 + 1e8 / 1.775e8, rel=1e-12)
    assert result.utilization == pytest.approx(1.502347, abs=1e-6)
    assert result.passes is False


def test_zero_axial_force_is_pure_bending():
    # N = 0 is not tension: the moment term alone, 1e8 / 1.775e8 = 0.563380.
    result = _check(N=np.int32(0))
    assert result.details["util_N"] == 0.0
    assert result.utilization == pytest.approx(1e8 / 1.775e8, rel=1e-12)


@pytest.mark.parametrize("name", ["N_cr_y", "N_cr_z", "gamma_m1"])
def test_vanishing_resistance_is_refused(name):
    # 1e-320 is positive, but chi = 1e-320 / 2.13e6 underflows to 0 (division
    # by zero) and N_Rk / 1e-320 overflows to inf (utilization 0, PASS).
    with pytest.raises(ValueError, match="resistance"):
        _check(**{name: 1e-320})


@pytest.mark.parametrize("name", list(BASE))
@pytest.mark.parametrize("bad", [None, True, np.bool_(False), "1.0", 1 + 0j,
                                 datetime.timedelta(1), np.ma.masked])
def test_non_real_inputs_are_refused(name, bad):
    with pytest.raises(TypeError):
        _check(**{name: bad})


@pytest.mark.parametrize("name", list(BASE))
@pytest.mark.parametrize("bad", [float("nan"), float("inf")])
def test_non_finite_inputs_are_refused(name, bad):
    with pytest.raises(ValueError):
        _check(**{name: bad})


@pytest.mark.parametrize("name", ["area", "W_pl_y", "W_pl_z", "N_cr_y", "N_cr_z", "gamma_m1"])
@pytest.mark.parametrize("bad", [0.0, -1.0])
def test_section_and_factor_inputs_must_be_positive(name, bad):
    with pytest.raises(ValueError, match=name):
        _check(**{name: bad})
