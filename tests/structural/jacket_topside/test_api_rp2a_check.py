"""api_rp2a_check: forces and moments to stresses, then every member check (#1643).

Hand-worked case 1 (no source spreadsheet; it is not public; cases 2 and 3
are below), D = 24 in,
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


# --- Hand-worked cases 2 and 3, item (1) of #1643 ------------------------------
# Public replacements for the spreadsheet vectors (the spreadsheet is client
# data).  Worked from the API RP 2A-WSD equations named in the module, not
# from the module.  E = 29,000 ksi.
#
# Case 2, compression with pressure: D = 36 in, t = 1.0 in, Fy = 50 ksi,
# kL = 600 in, P = -800 kips, M = 4000 kip-in, Cm = 0.85, p = 0.1 ksi
# (225 ft head at 64 lb/ft3), L = 240 in, SFx = 1.83.
# A = pi (1)(35) = 109.9557 in^2, I = pi/64 (36^4 - 34^4) = 16850.72 in^4,
# S = 936.151 in^3, r = 12.3794 in, kL/r = 48.4675, Cc = 106.9988.
# AISC ASD (1989) Eq. E2-1 denominator, with x = (kL/r)/Cc = 0.452973:
# 5/3 + (3x - x^3)/8 = 1.824914. Case 2 rounds SFx up to 1.83.
# Using this factor as the API RP 2A-WSD Sec. 3.3.5 minimum is assumed.
# API Errata and Supplement 3 (October 2007), p. 1, identifies the 21st
# edition (December 2000) but omits Sec. 3.3.5. The licensed text is unverified.
# fa = 7.27565 ksi; Eq. 3.2.2-1 Fa = 24.58768 ksi, UC 0.295907.
# fb = 4.27282 ksi; D/t = 36 in (30, 60]: Fb = 36.6 ksi (3.2.3-1b), UC 0.116744.
# F'e = 63.5695 ksi; fa/Fa > 0.15: Eq. 3.3.1-1 = 0.407964, Eq. 3.3.1-2 = 0.359265.
# M = (240/36) sqrt(72) = 56.5685 in [0.825 D/t, 1.6 D/t) = [29.7, 57.6):
# Ch = 0.44/36 + 0.21 (36^3)/M^4 = 0.013179, Fhe = 21.23289 ksi <= 0.55 Fy,
# Fhc = Fhe; fh = pD/2t = 1.8 ksi; Eq. 3.2.5-1 UC = 1.8 x 2.0 / Fhc = 0.169548.
# fb < fa + 0.5 fh, so Sec. 3.3.3 does not run.  Sec. 3.3.4 (Fxc = Fy,
# Fxe = 483.333 ksi, SFb = Fy/Fb): Eq. 3.3.4-1 = 0.415973, -2 = 0.169548,
# fx = 12.44847 > 0.5 Fha = 5.30822, so Eq. 3.3.4-3 = 0.056336.
# Axial pressure governs at 0.415973 < 1.0 (PASS).
#
# Case 3, X65 tension joint with pressure: D = 16 in, t = 0.75 in,
# Fy = 450 MPa = 65.266965 ksi, P = +500 kips, M = 1500 kip-in, p = 0.2 ksi,
# L = 480 in.  A = 35.9320 in^2, S = 130.885 in^3.
# fa = 13.91519 ksi, Ft = 39.16018 ksi, UC 0.355340.
# D/t = 21.333 <= 1500/Fy = 22.98: Fb = 0.75 Fy = 48.95022 ksi, fb = 11.46044, UC 0.234124.
# Eq. 3.3.1-2 (Sec. 3.3.2): 0.589465.
# M = 30 sqrt(42.667) = 195.959 >= 1.6 D/t: Ch = 0.44/(D/t) = 0.020625,
# Fhe = 56.07422 ksi in (0.55 Fy, 1.6 Fy]: Fhc = 0.45 Fy + 0.18 Fhe = 39.46349 ksi.
# fh = 2.133333 ksi, Eq. 3.2.5-1 UC 0.108117.
# Eq. 3.3.3-1: A = (fa + fb - 0.5 fh)/Fy x 1.67 = 0.621999, B = fh/Fhc x 2.0
# = 0.108117, A^2 + B^2 + 0.6 |A| B = 0.438921.  The compressive fibre
# -fa + fb + 0.5 fh = -1.388 ksi < 0, so Sec. 3.3.4 does not run.

CASE2 = dict(D=36.0, t=1.0, Fy=50.0, P=-800.0, M=4000.0, effective_length=600.0,
             hydrostatic_pressure=0.1, unstiffened_length=240.0,
             sf_axial_compression=1.83)
CASE3 = dict(D=16.0, t=0.75, Fy=api_5l_fy_ksi("X65"), P=500.0, M=1500.0,
             hydrostatic_pressure=0.2, unstiffened_length=480.0)


def test_hand_worked_compression_with_pressure_case():
    # AISC ASD (1989) E2, using the hand-calculated slenderness and Cc above.
    x = 48.46754 / 106.99879
    assert CASE2["sf_axial_compression"] >= 5 / 3 + (3 * x - x**3) / 8
    r = api_rp2a_check(**CASE2)
    c = r["axial_compression"]
    assert c.details["equation"] == "3.2.2-1"
    assert c.allowable_stress == pytest.approx(24.58768, rel=1e-6)
    assert c.unity_check == pytest.approx(0.295907, rel=1e-5)
    assert r["bending"].allowable_stress == pytest.approx(36.6, rel=1e-12)
    assert r["bending"].unity_check == pytest.approx(0.116744, rel=1e-5)
    comb = r["combined"].details
    assert comb["uc_eq1"] == pytest.approx(0.407964, rel=1e-5)
    assert comb["uc_eq2"] == pytest.approx(0.359265, rel=1e-5)
    assert comb["governing_equation"] == "3.3.1-1"
    h = r["hydrostatic_collapse"]
    assert h.details["Ch"] == pytest.approx(0.013179, rel=1e-4)
    assert h.details["Fhc"] == pytest.approx(21.23289, rel=1e-6)
    assert h.unity_check == pytest.approx(0.169548, rel=1e-5)
    ap = r["axial_pressure"].details
    assert "3.3.3-1" not in ap
    assert ap["3.3.4"]["uc_eq_3_3_4_1"] == pytest.approx(0.415973, rel=1e-5)
    assert ap["3.3.4"]["uc_eq_3_3_4_2"] == pytest.approx(0.169548, rel=1e-5)
    assert ap["3.3.4"]["uc_eq_3_3_4_3"] == pytest.approx(0.056336, rel=1e-4)
    assert r["axial_pressure"].unity_check == pytest.approx(0.415973, rel=1e-5)
    assert r["governing"] is r["axial_pressure"]
    assert r["governing"].status == "PASS"


def test_hand_worked_x65_tension_with_pressure_case():
    r = api_rp2a_check(**CASE3)
    assert r["axial_tension"].allowable_stress == pytest.approx(39.16018, rel=1e-6)
    assert r["axial_tension"].unity_check == pytest.approx(0.355340, rel=1e-5)
    assert r["bending"].allowable_stress == pytest.approx(48.95022, rel=1e-6)
    assert r["bending"].unity_check == pytest.approx(0.234124, rel=1e-5)
    assert r["combined"].unity_check == pytest.approx(0.589465, rel=1e-5)
    h = r["hydrostatic_collapse"]
    assert h.details["Fhe"] == pytest.approx(56.07422, rel=1e-6)
    assert h.details["Fhc"] == pytest.approx(39.46349, rel=1e-6)
    assert h.unity_check == pytest.approx(0.108117, rel=1e-5)
    ap = r["axial_pressure"]
    assert set(ap.details) >= {"3.3.3-1"} and "3.3.4" not in ap.details
    assert ap.details["3.3.3-1"]["A"] == pytest.approx(0.621999, rel=1e-5)
    assert ap.unity_check == pytest.approx(0.438921, rel=1e-5)
    assert r["governing"] is r["combined"]
    assert r["governing"].status == "PASS"


def test_case3_pressure_either_side_of_compressive_fibre():
    # The compressive fibre -fa + fb + 0.5 fh turns compressive at
    # fh = 2 (fa - fb) = 4.90950 ksi, p = 0.46027 ksi.
    # p = 0.4 ksi: fh = 4.26667, A = 0.594706, B = 0.216234,
    # A^2 + B^2 + 0.6 A B = 0.477589; fibre -0.321 ksi, Sec. 3.3.4 not run.
    r = api_rp2a_check(**{**CASE3, "hydrostatic_pressure": 0.4})
    assert r["axial_pressure"].unity_check == pytest.approx(0.477589, rel=1e-5)
    assert "3.3.4" not in r["axial_pressure"].details
    # p = 0.5 ksi: fibre +0.21 ksi, Sec. 3.3.4 needs SFx, which is not stated.
    r = api_rp2a_check(**{**CASE3, "hydrostatic_pressure": 0.5})
    assert r["axial_pressure"].status == "NOT_EVALUATED"
    assert r["governing"] is r["axial_pressure"]
