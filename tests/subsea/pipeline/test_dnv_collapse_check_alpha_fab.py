"""External collapse check passes the fabrication factor to p_c (#6383).

DNV-OS-F101 (October 2013), Sec. 5 C307, Table 5-5 maximum alpha_fab: 1.00
seamless, 0.93 UO, TRB and ERW, 0.85 UOE (public PDF, rules.dnv.com, p. 70).
Before #6383 the check had no alpha_fab input and solved p_c with 1.0, so a
welded pipe was checked as seamless.

Case from the issue: D 0.3239 m, D/t 20 (t 0.016195 m), SMYS 450 MPa,
f_0 0.005, E 207 GPa, nu 0.3, 1000 m, normal class.
"""

import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.pipeline_pressure import PipeMaterial
from digitalmodel.subsea.pipeline.pipeline_pressure_dnv import (
    dnv_collapse_pressure,
    dnv_external_collapse_check,
)

D = 0.3239
T = D / 20.0
MAT = PipeMaterial("X65", SMYS=450.0, SMTS=535.0)
P_C_SEAMLESS = 37.3599  # MPa, alpha_fab 1.00 (issue #6383)
P_C_UOE = 32.6595  # MPa, alpha_fab 0.85 (issue #6383)


def _cubic_root(alpha_fab, f_0=0.005):
    # Hand check, written out: p_el = 2 E (t/D)^3 / (1 - nu^2),
    # p_p = 0.96 SMYS alpha_fab 2 t / D, smallest root of
    # (p - p_el)(p^2 - p_p^2) = p p_el p_p f_0 D/t by bisection.
    p_el = 2.0 * 207000.0 / 20.0**3 / (1.0 - 0.3**2)
    p_p = 0.96 * 450.0 * alpha_fab * 2.0 / 20.0
    lo, hi = 0.0, min(p_el, p_p)
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if (mid - p_el) * (mid * mid - p_p * p_p) - mid * p_el * p_p * f_0 * 20.0 > 0.0:
            lo = mid
        else:
            hi = mid
    return 0.5 * (lo + hi)


def test_hand_values_reproduce():
    assert _cubic_root(1.0) == pytest.approx(P_C_SEAMLESS, abs=5e-5)
    assert _cubic_root(0.85) == pytest.approx(P_C_UOE, abs=5e-5)


@pytest.mark.parametrize("alpha_fab, p_c", [(1.0, P_C_SEAMLESS), (0.93, None), (0.85, P_C_UOE)])
def test_check_uses_alpha_fab(alpha_fab, p_c):
    result = dnv_external_collapse_check(1000.0, D, T, MAT, alpha_fab=alpha_fab)
    expected = _cubic_root(alpha_fab) if p_c is None else p_c
    assert result["p_c"] == pytest.approx(expected, abs=5e-5)
    assert result["p_c"] == pytest.approx(
        dnv_collapse_pressure(D, T, MAT, f_0=0.005, alpha_fab=alpha_fab), rel=1e-12
    )
    assert result["p_allowable"] == pytest.approx(expected / (1.15 * 1.14), abs=5e-5)
    assert result["alpha_fab"] == alpha_fab


def test_default_is_seamless_and_unchanged():
    result = dnv_external_collapse_check(1000.0, D, T, MAT)
    assert result["alpha_fab"] == 1.0
    assert result["p_c"] == pytest.approx(P_C_SEAMLESS, abs=5e-5)


def test_uoe_pass_flips_to_fail():
    # 2600 m: p_water = 1025 x 9.81 x 2600 / 1e6 = 26.14365 MPa. Allowables
    # 37.3599 / (1.15 x 1.14) = 28.4972 MPa seamless (U 0.9174, pass) and
    # 32.6595 / 1.311 = 24.9119 MPa UOE (U 1.0494, fail).
    seamless = dnv_external_collapse_check(2600.0, D, T, MAT)
    uoe = dnv_external_collapse_check(2600.0, D, T, MAT, alpha_fab=0.85)
    assert seamless["pass"] is True
    assert seamless["utilization"] == pytest.approx(0.9174, abs=5e-5)
    assert uoe["pass"] is False
    assert uoe["utilization"] == pytest.approx(1.0494, abs=5e-5)


@pytest.mark.parametrize("alpha_fab", [np.float64(0.85), np.float32(0.85), np.int32(1), 1])
def test_numpy_and_int_scalars_accepted(alpha_fab):
    result = dnv_external_collapse_check(1000.0, D, T, MAT, alpha_fab=alpha_fab)
    assert type(result["alpha_fab"]) is float
    assert result["p_c"] == pytest.approx(_cubic_root(float(alpha_fab)), abs=5e-5)


@pytest.mark.parametrize(
    "alpha_fab",
    [0.0, -0.5, 1.0000001, math.nan, math.inf, None, True, False, np.bool_(True), "0.85", "x"],
)
def test_invalid_alpha_fab_refused(alpha_fab):
    with pytest.raises(ValueError, match="alpha_fab"):
        dnv_external_collapse_check(1000.0, D, T, MAT, alpha_fab=alpha_fab)
