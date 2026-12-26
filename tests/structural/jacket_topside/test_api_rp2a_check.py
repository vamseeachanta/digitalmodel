"""api_rp2a_check: forces and moments to stresses, then every member check (#1643).

Hand-worked case (no source spreadsheet; it is not public), D = 24 in,
t = 0.5 in, Fy = 50 ksi, E = 29,000 ksi:
A = pi/4 (24^2 - 23^2) = 36.9137 in^2, I = pi/64 (24^4 - 23^4) = 2549.353 in^4,
S = I / 12 = 212.446 in^3.
P = +600 kips: fa = 16.2541 ksi, Ft = 0.6 Fy = 30 ksi, UC 0.54180 (Eq. 3.2.1-1).
M = 3000 kip-in: fb = 14.1212 ksi; D/t = 48 lies in (1500/Fy, 3000/Fy] = (30, 60],
Fb = (0.84 - 1.74 * 50 * 48 / 29000) * 50 = 34.8 ksi, UC 0.40578 (Eq. 3.2.3-1b).
Tension + bending, Eq. 3.3.1-2: 0.54180 + 0.40578 = 0.94759.
V = 100 kips: fv = V / (0.5 A) = 5.4180 ksi, Fv = 20 ksi, UC 0.27090.
Mt = 1000 kip-in: fvt = Mt (D/2) / (2 I) = 2.3535 ksi, UC 0.11768.
"""

import math
from datetime import datetime, timedelta
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.structural.jacket_topside.api_rp2a_check import api_rp2a_check

CASE = dict(D=24.0, t=0.5, Fy=50.0, P=600.0, M=3000.0, V=100.0, Mt=1000.0,
            hydrostatic_pressure=0.0)


def test_hand_worked_tension_case():
    r = api_rp2a_check(**CASE)
    assert r["axial_tension"].unity_check == pytest.approx(0.541804, rel=1e-5)
    assert r["bending"].allowable_stress == pytest.approx(34.8, rel=1e-12)
    assert r["bending"].unity_check == pytest.approx(0.405782, rel=1e-5)
    assert r["combined"].unity_check == pytest.approx(0.947586, rel=1e-5)
    assert r["beam_shear"].unity_check == pytest.approx(0.270902, rel=1e-5)
    assert r["torsional_shear"].unity_check == pytest.approx(0.117677, rel=1e-5)
    assert r["governing"] is r["combined"]
    assert r["governing"].status == "PASS"


def test_negative_force_is_compression():
    r = api_rp2a_check(**{**CASE, "P": -600.0})
    assert "axial_compression" in r and "axial_tension" not in r
    assert r["axial_compression"].applied_stress == pytest.approx(16.25412, rel=1e-6)


def test_zero_force_runs_compression_checks():
    r = api_rp2a_check(**{**CASE, "P": 0.0})
    assert r["axial_compression"].unity_check == 0.0


def test_force_exactly_at_tension_allowable_passes():
    # P = 0.6 Fy A built from decimal inputs; UC is 1 within rounding.
    A = math.pi * 0.5 * (24.0 - 0.5)
    r = api_rp2a_check(**{**CASE, "P": 0.6 * 50.0 * A, "M": 0.0, "V": 0.0, "Mt": 0.0})
    assert r["axial_tension"].unity_check == pytest.approx(1.0, rel=1e-12)
    assert r["axial_tension"].passes
    over = api_rp2a_check(**{**CASE, "P": 0.6 * 50.0 * A * 1.000001, "M": 0.0})
    assert not over["axial_tension"].passes


def test_shear_failure_governs():
    r = api_rp2a_check(**{**CASE, "V": 400.0})
    assert not r["beam_shear"].passes
    assert r["governing"] is r["beam_shear"]


def test_missing_pressure_cannot_pass():
    r = api_rp2a_check(**{k: v for k, v in CASE.items() if k != "hydrostatic_pressure"})
    assert r["governing"].status == "NOT_EVALUATED"


def test_numpy_int32_and_decimal_inputs():
    # int32 D = 240: D^4 overflows int32; the wrapper works in floats.
    r = api_rp2a_check(D=np.int32(240), t=np.int32(5), Fy=Decimal("50"), P=np.int32(600),
                       M=np.float32(3000), hydrostatic_pressure=np.int64(0))
    ref = api_rp2a_check(D=240.0, t=5.0, Fy=50.0, P=600.0, M=3000.0, hydrostatic_pressure=0.0)
    assert r["combined"].unity_check == pytest.approx(ref["combined"].unity_check, rel=1e-12)


BAD = [True, np.bool_(False), float("nan"), float("inf"), None, 1 + 2j, "24",
       np.ma.masked, timedelta(1), datetime(2026, 1, 1)]


@pytest.mark.parametrize("name", ["D", "t", "Fy", "P", "M", "V", "Mt", "E",
                                  "effective_length", "Cm", "hydrostatic_pressure"])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_refuses_non_real_inputs(name, bad):
    if name == "hydrostatic_pressure" and bad is None:
        return  # None means not stated (NOT_EVALUATED), tested above
    with pytest.raises((TypeError, ValueError)):
        api_rp2a_check(**{**CASE, name: bad})


@pytest.mark.parametrize("name", ["D", "t", "Fy", "E"])
def test_refuses_zero_and_negative_geometry(name):
    for bad in (0.0, -1.0):
        with pytest.raises(ValueError):
            api_rp2a_check(**{**CASE, name: bad})


@pytest.mark.parametrize("name", ["M", "V", "Mt", "effective_length", "Cm"])
def test_refuses_negative_magnitudes(name):
    with pytest.raises(ValueError):
        api_rp2a_check(**{**CASE, name: -1.0})


def test_refuses_non_bool_flag():
    with pytest.raises(TypeError):
        api_rp2a_check(**CASE, one_third_increase=1)


# --- API 5L grade -> Fy (ksi), item (3) of #1643 ------------------------------
# X65 = L450: SMYS 450 MPa (registry, API 5L 46th ed. Table 6/7, SI).
# 450 MPa * 145.0377 psi/MPa / 1000 = 65.266965 ksi.

from digitalmodel.structural.jacket_topside.api_rp2a_check import api_5l_fy_ksi


def test_x65_fy_from_si_minimum():
    assert api_5l_fy_ksi("X65") == pytest.approx(65.266965, rel=1e-9)


def test_iso_name_and_case_give_same_fy():
    assert api_5l_fy_ksi("L450") == api_5l_fy_ksi("x65") == api_5l_fy_ksi("X65")


@pytest.mark.parametrize("grade, mpa", [("B", 245.0), ("X52", 360.0), ("X120", 830.0)])
def test_first_mid_last_api_5l_grades(grade, mpa):
    assert api_5l_fy_ksi(grade) == pytest.approx(mpa * 0.1450377, rel=1e-9)


def test_x65_fy_feeds_the_member_check():
    r = api_rp2a_check(**{**CASE, "Fy": api_5l_fy_ksi("X65")})
    assert r["axial_tension"].allowable_stress == pytest.approx(0.6 * 65.266965, rel=1e-9)


@pytest.mark.parametrize("bad", ["S355", "DH36", "TP316L"])
def test_non_api_5l_grade_refused(bad):
    with pytest.raises(ValueError, match="API 5L"):
        api_5l_fy_ksi(bad)


@pytest.mark.parametrize("bad", ["", "  ", "X65X", "65", "X 65"])
def test_malformed_grade_text_refused(bad):
    with pytest.raises(ValueError):
        api_5l_fy_ksi(bad)


@pytest.mark.parametrize("bad", [None, True, np.bool_(True), 65, np.int32(65), 65.0,
                                 float("nan"), complex(65, 0), b"X65",
                                 timedelta(1), datetime(2026, 1, 1),
                                 np.ma.masked])
def test_non_text_grade_refused(bad):
    with pytest.raises(TypeError):
        api_5l_fy_ksi(bad)
