"""API RP 2A-WSD (21st ed., Supplement 3, October 2007) Sec. 3.2.5, 3.3.3, 3.3.4.

Issue #5169: an empty 2000 mm x 25.000 mm tubular at z = 150 m passed the
member check with UC 0.000 although Eq. 3.2.5-1 gives 0.81 (rings at 4 m)
and 4.07 (no rings, 20 m).
"""

import math

import pytest

from digitalmodel.structural.jacket_topside import hydrostatic_checks as hc
from digitalmodel.structural.jacket_topside.member_checks import (
    NOT_EVALUATED,
    MemberLoads,
    TubularSection,
    member_checks,
)
from digitalmodel.structural.jacket_topside.workflow import JacketChecksWorkflow

KSI = 6.894757  # MPa per ksi
D_IN = 2000 / 25.4
T_IN = 25.0 / 25.4
FY = 345 / KSI
E = 2.0e5 / KSI
# Sec. 3.2.5.a: p = gamma Hz, gamma = 0.01005 MN/m3, Hz = z = 150 m (no wave)
P_KSI = 0.01005 * 150.0 / KSI


def _section():
    return TubularSection(D_IN, T_IN, FY, E, 0.8 * 20000 / 25.4)


@pytest.mark.parametrize(
    "length_mm, M, fhe_mpa, uc",
    [
        (4000, 25.30, 149.2, 0.808),  # ring frames at 4 m
        (20000, 126.5, 29.6, 4.074),  # no rings
    ],
)
def test_issue_5169_hoop_buckling_eq_3_2_5_1(length_mm, M, fhe_mpa, uc):
    r = member_checks(
        _section(),
        MemberLoads(
            hydrostatic_pressure=P_KSI,
            unstiffened_length=length_mm / 25.4,
            sf_axial_compression=2.0,
        ),
    )
    hoop = r["hydrostatic_collapse"]
    assert hoop.details["M"] == pytest.approx(M, abs=0.01)
    assert hoop.details["Fhe"] * KSI == pytest.approx(fhe_mpa, abs=0.05)
    assert hoop.details["Fhc"] == pytest.approx(hoop.details["Fhe"])  # Fhe < 0.55 Fy
    assert hoop.applied_stress * KSI == pytest.approx(60.30, abs=0.005)
    assert hoop.details["SFh"] == 2.0
    assert hoop.unity_check == pytest.approx(uc, abs=0.0005)
    assert r["governing"].unity_check >= uc
    assert r["governing"].passes is (uc <= 1.0)


def test_one_third_increase_uses_sfh_1_5():
    r = member_checks(
        _section(),
        MemberLoads(
            hydrostatic_pressure=P_KSI,
            unstiffened_length=4000 / 25.4,
            one_third_increase=True,
            sf_axial_compression=1.5,
        ),
    )
    assert r["hydrostatic_collapse"].details["SFh"] == 1.5
    assert r["hydrostatic_collapse"].unity_check == pytest.approx(0.808 * 0.75, abs=0.001)


def test_no_pressure_input_is_not_evaluated_not_pass():
    r = member_checks(_section(), MemberLoads(fa=0.0, fb=0.0))
    assert r["hydrostatic_collapse"].status == NOT_EVALUATED
    assert r["governing"].status == NOT_EVALUATED
    assert r["governing"].passes is False


def test_zero_pressure_is_stated_and_passes():
    r = member_checks(_section(), MemberLoads(fa=0.0, fb=0.0, hydrostatic_pressure=0.0))
    assert r["governing"].status == "PASS"


def test_pressure_without_unstiffened_length_is_refused():
    with pytest.raises(ValueError, match="unstiffened_length"):
        member_checks(_section(), MemberLoads(hydrostatic_pressure=P_KSI))


def test_compression_without_safety_factor_is_not_evaluated():
    r = member_checks(
        _section(),
        MemberLoads(hydrostatic_pressure=P_KSI, unstiffened_length=4000 / 25.4),
    )
    assert r["hydrostatic_collapse"].status == "PASS"
    assert r["axial_pressure"].status == NOT_EVALUATED
    assert r["governing"].status == NOT_EVALUATED


def test_compression_safety_factor_outside_table_range_is_refused():
    with pytest.raises(ValueError, match="Sec. 3.3.5"):
        member_checks(
            _section(),
            MemberLoads(
                hydrostatic_pressure=P_KSI,
                unstiffened_length=4000 / 25.4,
                sf_axial_compression=1.2,
            ),
        )


def test_eq_3_3_4_hand_values():
    """Eq. 3.3.4-1 and -3 for fa = 100 MPa, fb = 0, rings at 4 m, SFx = 2.0."""
    fa = 100 / KSI
    r = member_checks(
        _section(),
        MemberLoads(
            fa=fa,
            hydrostatic_pressure=P_KSI,
            unstiffened_length=4000 / 25.4,
            sf_axial_compression=2.0,
        ),
    )
    part = r["axial_pressure"].details["3.3.4"]
    # Eq. 3.2.2-3: Fxe = 2 x 0.3 x E / 80 = 1500 MPa
    # Eq. 3.2.2-4: Fxc = 345 [1.64 - 0.23 x 80^0.25] = 328.48 MPa
    fxc = 345 * (1.64 - 0.23 * 80 ** 0.25)
    assert part["Fxc"] * KSI == pytest.approx(fxc, rel=1e-6)
    fh = 0.01005 * 150 * 80 / 2
    assert part["uc_eq_3_3_4_1"] == pytest.approx((100 + 0.5 * fh) / fxc * 2.0, rel=1e-6)
    fhe = r["hydrostatic_collapse"].details["Fhe"] * KSI
    fha, faa, fx = fhe / 2.0, 1500 / 2.0, 100 + 0.5 * fh
    assert fx > 0.5 * fha
    expected3 = (fx - 0.5 * fha) / (faa - 0.5 * fha) + (fh / fha) ** 2
    assert part["uc_eq_3_3_4_3"] == pytest.approx(expected3, rel=1e-5)


def test_eq_3_3_3_1_tension():
    fa = 150 / KSI
    r = member_checks(
        _section(),
        MemberLoads(
            fa=fa,
            is_tension=True,
            hydrostatic_pressure=P_KSI,
            unstiffened_length=4000 / 25.4,
        ),
    )
    part = r["axial_pressure"].details["3.3.3-1"]
    fh = 0.01005 * 150 * 80 / 2
    fhc = r["hydrostatic_collapse"].details["Fhc"] * KSI
    A = (150 - 0.5 * fh) / 345 * 1.67
    B = fh / fhc * 2.0
    assert part["unity_check"] == pytest.approx(A**2 + B**2 + 0.6 * abs(A) * B, rel=1e-5)


def test_critical_hoop_stress_ranges():
    fy = 50.0
    assert hc.critical_hoop_stress(0.5 * fy, fy) == 0.5 * fy
    assert hc.critical_hoop_stress(fy, fy) == pytest.approx(0.45 * fy + 0.18 * fy)
    assert hc.critical_hoop_stress(3 * fy, fy) == pytest.approx(1.31 * fy / (1.15 + 1 / 3))
    assert hc.critical_hoop_stress(7 * fy, fy) == fy


def test_design_head_eq_3_2_5_3():
    k = 2 * math.pi / 400
    hz = hc.design_head(150, 24, 400, 200)
    assert hz == pytest.approx(150 + 12 * math.cosh(k * 50) / math.cosh(k * 200))
    assert hz == pytest.approx(151.37, abs=0.005)


def test_workflow_carries_not_evaluated_to_overall_status():
    member = {
        "id": "M1",
        "section": {
            "outer_diameter": D_IN,
            "wall_thickness": T_IN,
            "yield_strength": FY,
            "elastic_modulus": E,
            "effective_length": 600.0,
        },
        "loads": {"fa": 0.0, "fb": 0.0},
    }
    cfg = JacketChecksWorkflow().router({"jacket_checks": {"members": [member]}})
    assert cfg["jacket_checks"]["members"][0]["status"] == NOT_EVALUATED
    assert cfg["jacket_checks"]["overall_status"] == NOT_EVALUATED

    member["loads"].update(
        hydrostatic_pressure=P_KSI, unstiffened_length=20000 / 25.4, sf_axial_compression=2.0
    )
    cfg = JacketChecksWorkflow().router({"jacket_checks": {"members": [member]}})
    assert cfg["jacket_checks"]["overall_status"] == "FAIL"


def test_bent_tension_member_checks_its_compressive_fibre_sec_3_3_4():
    """Sec. 3.3.4 applies wherever longitudinal and hoop compression coexist.

    Tension fa = 0.5 ksi, fb = 4 ksi, fh = 10.71 ksi: the compressive fibre
    carries -0.5 + 4 + 5.355 = 8.855 ksi, so Eq. 3.3.4-3 runs (fx > 0.5 Fha).
    """
    s = TubularSection(80.0, 1.0, 50.0, 29000.0, 0.0)
    r = member_checks(
        s,
        MemberLoads(
            fa=0.5,
            fb=4.0,
            is_tension=True,
            hydrostatic_pressure=0.2677496047,
            unstiffened_length=160.0,
            sf_axial_compression=2.0,
        ),
    )
    part = r["axial_pressure"].details["3.3.4"]
    assert part["fx"] == pytest.approx(-0.5 + 4.0 + 0.5 * 0.2677496047 * 40.0)
    assert part["uc_eq_3_3_4_3"] == pytest.approx(1.0134, abs=1e-4)
    assert r["governing"].status == "FAIL"


def test_eq_3_3_3_1_uses_maximum_tensile_combination_for_compression_member():
    """A = (fb - fa - 0.5 fh)/Fy x SFx for a compression member (fa = 5 ksi)."""
    s = TubularSection(80.0, 1.0, 50.0, 29000.0, 0.0)
    p = 0.2434087316
    r = member_checks(
        s,
        MemberLoads(
            fa=5.0,
            fb=14.0,
            hydrostatic_pressure=p,
            unstiffened_length=160.0,
            sf_axial_compression=2.0,
        ),
    )
    fh = p * 40.0
    part = r["axial_pressure"].details["3.3.3-1"]
    assert part["A"] == pytest.approx((14.0 - 5.0 - 0.5 * fh) / 50.0 * 1.67)
    assert part["unity_check"] == pytest.approx(0.9036, abs=1e-4)
    assert r["axial_pressure"].unity_check == pytest.approx(0.9886, abs=1e-4)
    assert r["axial_pressure"].passes is True
