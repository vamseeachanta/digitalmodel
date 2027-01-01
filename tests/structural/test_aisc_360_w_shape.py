"""AISC 360-22 W-shape member checks (#5945).

Comparator class: closed-form. Every pinned value below was worked by hand
from the specification equations named in the test, outside the module, for
the W14x90 row of ``data/aisc_shapes.yaml`` (AISC Shapes Database v15.0) at
Fy = 50 ksi and E = 29,000 ksi. The remaining tests assert continuity at the
limit-state boundaries, which does not depend on the pinned numbers. A
published AISC Design Examples comparison is not established (the examples
were not reachable from the session that wrote these tests).
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.structural.aisc_360_w_shape import (
    WShape,
    combined_interaction,
    compression_strength,
    strong_axis_flexure,
    weak_axis_flexure,
)

# W14x90, data/aisc_shapes.yaml (in, in^2, in^3, in^4, in^6).
W14X90 = dict(d=14.0, bf=14.520, tf=0.710, tw=0.440, k_des=1.310, A=26.5,
              Ix=999.0, Iy=362.0, Sx=143.0, Zx=157.0, J=4.06, Cw=16000.0)  # fmt: skip
FY = 50.0
REL = 1e-6


@pytest.fixture
def w14():
    return WShape(**W14X90)


def test_derived_constants(w14):
    # ry = sqrt(362/26.5); ho = 14.0 - 0.71; rts**2 = sqrt(362*16000)/143 (F2-7).
    assert w14.ry == pytest.approx(3.695995, rel=REL)
    assert w14.rx == pytest.approx(6.139879, rel=REL)
    assert w14.ho == pytest.approx(13.29, rel=REL)
    assert w14.rts == pytest.approx(4.102411, rel=REL)
    assert w14.flange_ratio == pytest.approx(10.225352, rel=REL)
    assert w14.web_ratio == pytest.approx((14.0 - 2.62) / 0.44, rel=REL)


def test_compression_inelastic_e3_2(w14):
    # Lc = 240 in both axes: Lc/ry = 64.935, Fe = pi^2 E / 64.935^2 = 67.8794 ksi
    # (E3-4); torsional Fe (E4-2) = (pi^2 E Cw/240^2 + G J)/(Ix + Iy) = 91.8274.
    # Fy/Fe = 0.7366 <= 2.25, Fcr = 0.658^0.7366 * 50 = 36.7346 ksi (E3-2).
    r = compression_strength(w14, FY, 240.0, 240.0, 240.0)
    assert r["governing_mode"] == "flexural_y"
    assert r["equation"] == "E3-2"
    assert r["Fe"] == pytest.approx(67.879394, rel=REL)
    assert r["Fe_by_mode"]["torsional"] == pytest.approx(91.827441, rel=REL)
    assert r["Fcr"] == pytest.approx(36.734581, rel=REL)
    assert r["Pn"] == pytest.approx(973.466406, rel=REL)
    assert r["available"] == pytest.approx(876.119765, rel=REL)
    asd = compression_strength(w14, FY, 240.0, 240.0, 240.0, method="ASD")
    assert asd["available"] == pytest.approx(582.914016, rel=REL)


def test_compression_elastic_e3_3(w14):
    # Lc = 600 in: Fe = 10.8607 ksi, Fy/Fe = 4.6038 > 2.25, Fcr = 0.877 Fe.
    r = compression_strength(w14, FY, 600.0, 600.0, 600.0)
    assert r["equation"] == "E3-3"
    assert r["Fcr"] == pytest.approx(9.524837, rel=REL)
    assert r["warnings"] == []


def test_compression_e3_branches_meet_at_fy_over_fe_2_25(w14):
    # At Fy/Fe = 2.25 the two branches differ only by the rounding of 0.658
    # and 0.877 in the specification: 0.658**2.25 = 0.38948 against 0.877/2.25
    # = 0.38978, 0.08 % apart.
    ry = w14.ry
    lc = ry * math.pi * math.sqrt(29_000.0 * 2.25 / FY)
    below = compression_strength(w14, FY, 1.0, lc * (1 - 1e-9), 1.0)
    above = compression_strength(w14, FY, 1.0, lc * (1 + 1e-9), 1.0)
    assert below["equation"] == "E3-2" and above["equation"] == "E3-3"
    assert above["Fcr"] == pytest.approx(below["Fcr"], rel=1e-3)


def test_compression_torsional_mode_can_govern(w14):
    # Strong and weak axis braced short, twisting unbraced over a long length.
    r = compression_strength(w14, FY, 60.0, 60.0, 1200.0)
    assert r["governing_mode"] == "torsional"


def test_compression_default_lcz_is_stated(w14):
    r = compression_strength(w14, FY, 240.0, 120.0)
    assert r["Lcz"] == 240.0
    assert any("Lcz not given" in w for w in r["warnings"])


def test_compression_refuses_slender_flange():
    shape = WShape(**{**W14X90, "bf": 2 * 0.71 * 14.0})  # b/t 14.0 > 13.487
    with pytest.raises(ValueError, match="E7"):
        compression_strength(shape, FY, 240.0, 240.0, 240.0)


def test_flexure_noncompact_flange_f3(w14):
    # lambda = 10.2254 between 0.38 sqrt(E/Fy) = 9.1516 and sqrt(E/Fy) =
    # 24.0832: Mn = 7850 - (7850 - 0.7*50*143)(10.2254 - 9.1516)/(24.0832 -
    # 9.1516) = 7645.414 kip-in (F3-1), with Lb = 0.
    r = strong_axis_flexure(w14, FY, 0.0)
    assert r["section"] == "F3" and r["flange"] == "noncompact"
    assert r["Mp"] == pytest.approx(7850.0, rel=REL)
    assert r["governing_limit_state"] == "flange_local_buckling"
    assert r["Mn"] == pytest.approx(7645.414047, rel=REL)
    assert r["available"] == pytest.approx(0.9 * 7645.414047, rel=REL)


def test_flexure_lp_lr(w14):
    # Lp = 1.76 ry sqrt(E/Fy) = 156.660 in (F2-5); Lr (F2-6) = 510.528 in.
    r = strong_axis_flexure(w14, FY, 0.0)
    assert r["Lp"] == pytest.approx(156.659961, rel=REL)
    assert r["Lr"] == pytest.approx(510.528209, rel=REL)


def test_flexure_inelastic_ltb_f2_2(w14):
    # Lb = 240 in: 7850 - (7850 - 5005)(240 - 156.660)/(510.528 - 156.660)
    # = 7179.970 kip-in with Cb = 1; it governs over F3-1.
    r = strong_axis_flexure(w14, FY, 240.0)
    assert r["ltb_equation"] == "F2-2"
    assert r["governing_limit_state"] == "lateral_torsional_buckling"
    assert r["Mn"] == pytest.approx(7179.969804, rel=REL)


def test_flexure_elastic_ltb_f2_3(w14):
    # Lb = 600 in: Fcr = pi^2 E/(600/4.1024)^2 sqrt(1 + 0.078 J/(Sx ho)
    # (600/4.1024)^2) = 28.5867 ksi (F2-4); Mn = Fcr Sx = 4087.901 kip-in.
    r = strong_axis_flexure(w14, FY, 600.0)
    assert r["ltb_equation"] == "F2-3"
    assert r["Mn"] == pytest.approx(4087.901001, rel=REL)


def test_flexure_ltb_continuous_at_lp_and_lr(w14):
    base = strong_axis_flexure(w14, FY, 0.0)
    lp, lr, mp = base["Lp"], base["Lr"], base["Mp"]
    at_lp = strong_axis_flexure(w14, FY, lp * (1 + 1e-12))
    assert at_lp["limit_states"]["lateral_torsional_buckling"] == pytest.approx(mp)
    below = strong_axis_flexure(w14, FY, lr * (1 - 1e-12))
    above = strong_axis_flexure(w14, FY, lr * (1 + 1e-12))
    # F2-2 ends exactly at 0.7 Fy Sx = 5005 kip-in. F2-3 at Lr gives
    # 5000.93 kip-in: Eq. F2-6 inverts F2-4 with the rounded coefficients
    # 0.078 and 6.76, so the branches differ by 0.08 % in the specification
    # itself. The bound below is that gap, fixed before the run.
    assert below["limit_states"]["lateral_torsional_buckling"] == pytest.approx(
        0.7 * FY * 143.0, rel=1e-9
    )
    assert above["limit_states"]["lateral_torsional_buckling"] == pytest.approx(
        0.7 * FY * 143.0, rel=1e-3
    )


def test_flexure_cb_capped_at_mp(w14):
    r = strong_axis_flexure(w14, FY, 240.0, Cb=1.67)
    assert r["limit_states"]["lateral_torsional_buckling"] == pytest.approx(7850.0)
    with pytest.raises(ValueError, match="Cb"):
        strong_axis_flexure(w14, FY, 240.0, Cb=0.9)


def test_flexure_compact_flange_uses_f2():
    shape = WShape(**{**W14X90, "bf": 2 * 0.71 * 9.0})  # b/t 9.0 <= 9.1516
    r = strong_axis_flexure(shape, FY, 0.0)
    assert r["section"] == "F2"
    assert r["Mn"] == pytest.approx(FY * 157.0)


def test_flexure_refuses_slender_flange_and_noncompact_web():
    with pytest.raises(ValueError, match="F3-2"):
        strong_axis_flexure(WShape(**{**W14X90, "bf": 2 * 0.71 * 25.0}), FY, 0.0)
    with pytest.raises(ValueError, match="F4"):
        strong_axis_flexure(WShape(**{**W14X90, "tw": 0.12}), FY, 0.0)


def test_weak_axis_f6():
    # Zy and Sy are illustrative numbers, not catalogue values. Mp = min(50 *
    # 75, 1.6 * 50 * 49.9) = 3750; F6-2 with lambda 10.2254: 3750 - (3750 -
    # 0.7 * 50 * 49.9)(10.2254 - 9.1516)/(24.0832 - 9.1516) = 3606.805.
    shape = WShape(**W14X90, Zy=75.0, Sy=49.9)
    r = weak_axis_flexure(shape, FY)
    assert r["limit_states"]["yielding"] == pytest.approx(3750.0)
    assert r["governing_limit_state"] == "flange_local_buckling"
    expected = 3750.0 - (3750.0 - 1746.5) * (10.225352112676 - 9.151611879882) / (
        24.083189157585 - 9.151611879882
    )
    assert r["Mn"] == pytest.approx(expected, rel=1e-9)
    with pytest.raises(ValueError, match="Zy"):
        weak_axis_flexure(WShape(**W14X90), FY)


def test_h1_1_branches():
    # Pr/Pc = 0.5 >= 0.2: 0.5 + 8/9 (0.3 + 0.1) = 0.855556 (H1-1a).
    a = combined_interaction(500.0, 1000.0, 300.0, 1000.0, 50.0, 500.0)
    assert a["equation"] == "H1-1a"
    assert a["unity_check"] == pytest.approx(0.5 + 8 / 9 * 0.4, rel=1e-12)
    # Pr/Pc = 0.1 < 0.2: 0.05 + 0.9 = 0.95 (H1-1b).
    b = combined_interaction(100.0, 1000.0, 900.0, 1000.0)
    assert b["equation"] == "H1-1b"
    assert b["unity_check"] == pytest.approx(0.95, rel=1e-12)
    assert b["passes"] is True
    with pytest.raises(ValueError, match="Mcy"):
        combined_interaction(100.0, 1000.0, 0.0, 1000.0, 10.0)


def test_h1_1_continuous_at_0_2():
    # At Pr/Pc = 0.2 with M ratio m: H1-1a gives 0.2 + 8/9 m and H1-1b gives
    # 0.1 + m; they meet at m = 0.9 (both 1.0), the design boundary.
    a = combined_interaction(200.0, 1000.0, 900.0, 1000.0)
    b = combined_interaction(199.999999, 1000.0, 900.0, 1000.0)
    assert a["unity_check"] == pytest.approx(1.0, rel=1e-12)
    assert b["unity_check"] == pytest.approx(1.0, rel=1e-6)


@pytest.mark.parametrize("bad", [0.0, -1.0, float("nan"), float("inf"), True, "1"])
def test_refuses_bad_inputs(w14, bad):
    with pytest.raises((ValueError, TypeError)):
        compression_strength(w14, bad, 240.0, 240.0)
    with pytest.raises((ValueError, TypeError)):
        WShape(**{**W14X90, "A": bad})


def test_refuses_unknown_method(w14):
    with pytest.raises(ValueError, match="method"):
        strong_axis_flexure(w14, FY, 0.0, method="WSD")


def test_results_state_edition_and_unverified_clauses(w14):
    for r in (compression_strength(w14, FY, 240.0, 240.0, 240.0),
              strong_axis_flexure(w14, FY, 0.0),
              combined_interaction(1.0, 2.0, 1.0, 2.0)):  # fmt: skip
        assert r["reference"].startswith("AISC 360-22")
        assert r["clauses_verified"] is False
