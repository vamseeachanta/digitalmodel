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


@pytest.mark.parametrize("alpha_fab, p_c", [(1.0, P_C_SEAMLESS), (0.93, None), (0.85, P_C_UOE)])
def test_check_uses_alpha_fab(alpha_fab, p_c):
    result = dnv_external_collapse_check(1000.0, D, T, MAT, alpha_fab=alpha_fab)
    expected = _cubic_root(alpha_fab) if p_c is None else p_c
    assert _cubic_root(alpha_fab) == pytest.approx(expected, abs=5e-5)  # hand check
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


@pytest.mark.parametrize("alpha_fab", [np.int64(1), np.uint8(1), np.float64(math.nan), -math.inf, np.array(0.85)])
def test_more_unusual_alpha_fab(alpha_fab):
    # np.int64(1) and np.uint8(1) are the included upper bound; NaN, -inf and a 0-d array are refused.
    if isinstance(alpha_fab, np.integer):
        result = dnv_external_collapse_check(1000.0, D, T, MAT, alpha_fab=alpha_fab)
        assert result["alpha_fab"] == 1.0 and type(result["alpha_fab"]) is float
        assert result["p_c"] == pytest.approx(P_C_SEAMLESS, abs=5e-5)
    else:
        with pytest.raises(ValueError, match="alpha_fab"):
            dnv_external_collapse_check(1000.0, D, T, MAT, alpha_fab=alpha_fab)


def _doc(func):
    return " ".join(func.__doc__.split())


def test_docstrings_cite_eq_5_13_for_p_p():
    # Official DNV-OS-F101 (October 2013) PDF, rules.dnv.com, Sec. 1 symbol list:
    # "pel Elastic collapse pressure, see Eq. 5.12"; "pp Plastic collapse
    # pressure, see Eq. 5.13". Sec. 5 D402 numbers 5.11 cubic, 5.12 p_el,
    # 5.13 p_p = f_y alpha_fab 2t/D, 5.14 f_0. #6541 cited Eq. 5.12 for p_p.
    pressure, check = _doc(dnv_collapse_pressure), _doc(dnv_external_collapse_check)
    assert "alpha_fab (Sec. 5 D402, Eq. 5.13;" in pressure
    assert "p_p = f_y * alpha_fab * 2 * t / D (Eq. 5.13)" in pressure
    assert "p_el = 2 * E * (t/D)^3 / (1 - nu^2) (Eq. 5.12)" in pressure
    assert "(p_p, Sec. 5 D402, Eq. 5.13;" in check
    for doc in (pressure, check):
        assert "alpha_fab (Eq. 5.12" not in doc
        assert "p_p, Eq. 5.12" not in doc
        assert "assumed pending verification" not in doc


def test_check_docstring_maps_hfw_and_saw_to_table_5_5_rows():
    # Official DNV-OS-F101 (October 2013) PDF, rules.dnv.com. Table 5-5 rows
    # are forming routes: "Seamless 1.00 / UO & TRB & ERW 0.93 / UOE 0.85".
    # Sec. 7 A401: HFW pipe is welded "by electric-resistance welding", so it
    # takes the ERW row; SAWL pipe takes the row of its forming route (UO, TRB
    # or UOE); SAWH is not named. C307 allows a documented increase.
    doc = _doc(dnv_external_collapse_check)
    assert "Table 5-5 rows are forming routes" in doc
    assert "HFW pipe is electric-resistance welded, so the ERW row (0.93) applies" in doc
    assert "SAWL pipe takes the row of its forming route (UO or TRB 0.93, UOE 0.85)" in doc
    assert "SAWH is not named" in doc
    assert "Sec. 7 A401" in doc
    assert "Table 5-5 has no row for HFW" not in doc
    assert "is the user's choice" not in doc


def test_uoe_factor_fails_where_seamless_default_would_pass():
    # Review repro: D 0.3239 m, t 0.0159 m, X65 (SMYS 450 MPa), normal class.
    # f_y = 450 * 0.96 = 432 MPa; p_el = 2*207000*(0.0159/0.3239)^3/0.91
    # = 53.81675 MPa; p_p = 2*432*0.0159/0.3239 = 42.41309 MPa; p_c (cubic,
    # f_0 0.005) = 36.29466 MPa; limit p_c/(1.15*1.14) = 27.68471 MPa, which is
    # rho g h at h = 27.68471e6/(1025*9.81) = 2753.259 m. At that depth the
    # seamless factor gives U = 1 (pass), while UOE (0.85) gives p_p 36.05113,
    # p_c 31.83525 MPa and U = 36.29466/31.83525 = 1.14008 (fail).
    depth = 2753.25927
    seamless = dnv_external_collapse_check(depth, D, 0.0159, MAT, "normal", alpha_fab=1.0)
    uoe = dnv_external_collapse_check(depth, D, 0.0159, MAT, "normal", alpha_fab=0.85)
    assert seamless["pass"] is True
    assert seamless["utilization"] == pytest.approx(1.0, abs=1e-5)
    assert uoe["pass"] is False
    assert uoe["utilization"] == pytest.approx(1.14008, abs=1e-5)
