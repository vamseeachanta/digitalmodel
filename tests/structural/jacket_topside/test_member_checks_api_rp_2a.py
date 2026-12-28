"""Member allowables pinned to API RP 2A-WSD, 21st edition (#5139).

Comparator class: closed-form.  Expected values are the code formulas
evaluated by hand and tabulated in issue #5139:

- Sec. 3.2.2.a, Eq. 3.2.2-1 and -2 (column buckling allowable Fa);
- Sec. 3.2.2.b, Eq. 3.2.2-3 and -4 (local buckling, Fy replaced for D/t > 60);
- Sec. 3.2.3, Eq. 3.2.3-1a to -1c (bending allowable Fb);
- Sec. 3.3.1.a, Eq. 3.3.1-1 to -3, and Sec. 3.3.2 (interaction).

Clause text read from the 2005 printing (Errata and Supplement 2).  The module
works in ksi; the SI cases below are converted at 1 ksi = 6.894757 MPa and
1 in = 25.4 mm, and compared in MPa.
"""

import math

import pytest

from digitalmodel.structural.jacket_topside.member_checks import (
    MemberLoads,
    TubularSection,
    axial_compression_uc,
    bending_uc,
    combined_axial_bending_uc,
    member_checks,
)

KSI = 6.894757  # MPa per ksi
INCH = 25.4  # mm per inch
E_MPA = 200_000.0


def _section(D_mm: float, t_mm: float, Fy_mpa: float, kl_over_r: float = 0.0,
             kl_m: float = 0.0) -> TubularSection:
    sec = TubularSection(
        outer_diameter=D_mm / INCH,
        wall_thickness=t_mm / INCH,
        yield_strength=Fy_mpa / KSI,
        elastic_modulus=E_MPA / KSI,
        effective_length=0.0,
    )
    if kl_over_r:
        sec.effective_length = kl_over_r * sec.radius_of_gyration
    if kl_m:
        sec.effective_length = kl_m * 1000.0 / INCH
    return sec


# 800 mm x 25 mm (D/t = 32), Fy = 345 MPa, E = 200 GPa; Cc = 107.
# Code Fa column of the #5139 table (MPa).
FA_TABLE = [
    (20, 195.3),
    (40, 178.2),
    (60, 156.7),
    (80, 131.2),
    (100, 101.4),
    (120, 71.5),
]


@pytest.mark.parametrize("kl_over_r, fa_code_mpa", FA_TABLE)
def test_column_allowable_matches_eq_3_2_2(kl_over_r, fa_code_mpa):
    result = axial_compression_uc(_section(800, 25, 345, kl_over_r), fa=1.0)
    assert result.allowable_stress * KSI == pytest.approx(fa_code_mpa, abs=0.06)
    expected_eq = "3.2.2-1" if kl_over_r < 107 else "3.2.2-2"
    assert result.details["equation"] == expected_eq


def test_zero_slenderness_allowable_is_0_6_fy():
    """Eq. 3.2.2-1 at Kl/r = 0 gives Fy / (5/3) = 0.6 Fy, not Fy."""
    result = axial_compression_uc(_section(800, 25, 345), fa=1.0)
    assert result.allowable_stress * KSI == pytest.approx(0.6 * 345, rel=1e-9)


def test_column_allowable_continuous_at_cc():
    """Eq. 3.2.2-1 meets Eq. 3.2.2-2 at Kl/r = Cc; the former form jumped."""
    sec = _section(800, 25, 345)
    cc = axial_compression_uc(sec, fa=1.0).details["Cc"]
    below = axial_compression_uc(_section(800, 25, 345, cc * (1 - 1e-6)), 1.0)
    above = axial_compression_uc(_section(800, 25, 345, cc * (1 + 1e-6)), 1.0)
    assert below.allowable_stress == pytest.approx(above.allowable_stress, rel=1e-4)


def test_local_buckling_replaces_fy_above_dt_60():
    """800 x 10 mm (D/t = 80), Kl/r = 20, Fy = 345 MPa.

    Fxe = 2(0.3)E t/D = 1500 MPa; Fxc = 345[1.64 - 0.23(80)^0.25] = 328.5 MPa
    (Eq. 3.2.2-3, -4).  Fa with Fxc for Fy (Sec. 3.2.2.a) = 186.3 MPa.  The
    former module returned 333.4 MPa, 1.79 times this value.
    """
    result = axial_compression_uc(_section(800, 10, 345, 20), fa=1.0)
    assert result.details["Fxe"] * KSI == pytest.approx(1500.0, rel=1e-9)
    assert result.details["Fxc"] * KSI == pytest.approx(328.5, abs=0.05)
    assert result.details["Fy_eff"] == result.details["Fxc"]
    assert result.allowable_stress * KSI == pytest.approx(186.3, abs=0.05)


@pytest.mark.parametrize(
    "D_mm, t_mm, fb_code_mpa, eq",
    [
        (800, 40, 0.75 * 345, "1a"),  # D/t = 20 <= 10,340/345 = 30.0
        # D/t = 40: [0.84 - 1.74(345)(40)/200000]345 = 248.4 MPa
        (800, 20, (0.84 - 1.74 * 345 * 40 / E_MPA) * 345, "1b"),
        # D/t = 80: [0.72 - 0.58(345)(80)/200000]345 = 220.8 MPa
        (800, 10, 220.8, "1c"),
    ],
)
def test_bending_allowable_matches_eq_3_2_3(D_mm, t_mm, fb_code_mpa, eq):
    result = bending_uc(_section(D_mm, t_mm, 345), fb=1.0)
    # The ksi limits 1500/Fy and 3000/Fy and the MPa limits 10,340/Fy and
    # 20,680/Fy differ by 0.02 %; none of these cases sits near a limit.
    assert result.allowable_stress * KSI == pytest.approx(fb_code_mpa, abs=0.05)


def test_dt_above_300_is_refused():
    sec = _section(1000, 3, 345, 20)  # D/t = 333
    with pytest.raises(ValueError, match="Bulletin 2U"):
        axial_compression_uc(sec, fa=1.0)
    with pytest.raises(ValueError, match="Bulletin 2U"):
        bending_uc(sec, fb=1.0)


def test_verdict_example_fails_eq_3_3_1_1():
    """#5139 verdict example: 800 x 25 mm, Kl = 16 m, 7.0 MN, 0.9 MN m.

    Code interaction Eq. 3.3.1-1 = 1.15 (fail); the former module gave 0.88.
    """
    A = math.pi / 4 * (0.8**2 - 0.75**2)
    S = math.pi / 64 * (0.8**4 - 0.75**4) / 0.4
    fa = 7.0 / A / KSI  # MN/m^2 = MPa -> ksi
    fb = 0.9 / S / KSI
    result = combined_axial_bending_uc(
        _section(800, 25, 345, kl_m=16.0), MemberLoads(fa=fa, fb=fb, Cm=0.85)
    )
    assert result.unity_check == pytest.approx(1.15, abs=0.005)
    assert result.details["governing_equation"] == "3.3.1-1"
    assert result.passes is False


def test_fa_at_or_above_euler_is_refused():
    sec = _section(800, 25, 345, 120)  # Fa = F'e = 71.5 MPa (elastic range)
    fe = axial_compression_uc(sec, fa=1.0).details["Fe"]
    with pytest.raises(ValueError, match="F'e"):
        combined_axial_bending_uc(sec, MemberLoads(fa=fe * 1.01, fb=1.0))


def test_tension_uses_eq_3_3_1_2_only():
    """Sec. 3.3.2: tension plus bending satisfies Eq. 3.3.1-2 alone."""
    sec = _section(800, 25, 345, 60)
    loads = MemberLoads(fa=10.0, fb=3.0, is_tension=True)
    result = combined_axial_bending_uc(sec, loads)
    Fy = sec.yield_strength
    Fb = bending_uc(sec, fb=1.0).allowable_stress
    assert result.unity_check == pytest.approx(10.0 / (0.6 * Fy) + 3.0 / Fb)
    assert result.details["uc_eq1"] is None
    assert "axial_compression" not in member_checks(sec, loads)
