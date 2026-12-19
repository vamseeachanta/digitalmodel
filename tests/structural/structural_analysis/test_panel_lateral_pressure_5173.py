"""DNV-RP-C201 (October 2010) Sec. 7.7.1 with lateral pressure (issue #5173).

Reference case: plate 700 x 14.000 mm, tee web 250 x 12.000 mm, flange
150 x 16.000 mm, fy 355 MPa, E 210 GPa, continuous stiffener, tripping
brackets at 1400 mm. Design axial stress 1.3 x 120 = 156 MPa, design pressure
1.3 x service, gamma_M = 1.15, z* = 0, beta = 1.0 (Sec. 7.5.2).
Main returned 0.71 (PASS) for every span and pressure.
"""

import pytest

from digitalmodel.structural.structural_analysis.models import MaterialProperties
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelBucklingAnalyzer,
    StiffenedPanelGeometry,
    StiffenerGeometry,
)

MAT = MaterialProperties(
    yield_strength=355.0,
    ultimate_strength=470.0,
    youngs_modulus=210000.0,
    poissons_ratio=0.3,
    density=7850.0,
)
STIFF = StiffenerGeometry(
    web_height=250.0,
    web_thickness=12.0,
    flange_width=150.0,
    flange_thickness=16.0,
    spacing=700.0,
    section_type="tee",
)


def _panel(span):
    return StiffenedPanelGeometry(
        plate_length=span,
        plate_thickness=14.0,
        stiffener=STIFF,
        torsional_restraint_spacing=1400.0,
    )


def _check(span, service_kpa, side="plate"):
    return StiffenedPanelBucklingAnalyzer(MAT).check_panel(
        _panel(span),
        sigma_x=1.3 * 120.0,
        gamma_m=1.15,
        lateral_pressure=1.3 * service_kpa / 1000.0,
        pressure_side=side,
    )


def test_issue_5173_l4400_60kpa_fails_at_1_09():
    r = _check(4400.0, 60.0)
    assert r.utilization == pytest.approx(1.086, abs=0.001)
    assert r.passes is False
    assert r.governing_mode == "column"
    assert r.details["column_result"].details["governing_equation"] == "7.50"


@pytest.mark.parametrize(
    "span, kpa, expected",
    [
        (2800.0, 30.0, 0.724),
        (2800.0, 100.0, 0.891),
        (3600.0, 100.0, 1.082),
        (5200.0, 100.0, 1.558),
        (5200.0, 0.0, 0.783),
    ],
)
def test_issue_5173_table(span, kpa, expected):
    assert _check(span, kpa).column_utilization == pytest.approx(expected, abs=0.001)


def test_reference_case_intermediate_values():
    """Hand values on the llm-wiki stiffened plate buckling page."""
    d = _check(2800.0, 30.0).details["column_result"].details
    assert d["lambda_p"] == pytest.approx(1.079, abs=0.001)  # Eq. 7.15
    assert d["s_e"] == pytest.approx(516.4, abs=0.1)  # Eq. 7.13, 7.14
    assert d["A_e"] == pytest.approx(12629.0, abs=1.0)
    assert d["i_e"] == pytest.approx(109.8, abs=0.1)
    assert d["l_k"] == pytest.approx(2698.0, abs=1.0)  # Eq. 7.74
    assert d["stiffener_side"]["fk"] == pytest.approx(333.5, abs=0.1)  # Eq. 7.22, 7.26
    assert d["plate_side"]["fk"] == pytest.approx(336.9, abs=0.1)  # Eq. 7.25
    assert d["N_E"] / 1e6 == pytest.approx(43.35, abs=0.01)  # Eq. 7.72
    assert d["N_ks_Rd"] / 1e6 == pytest.approx(3.662, abs=0.001)  # Eq. 7.66
    assert d["M_s1_Rd"] / 1e6 == pytest.approx(245.7, abs=0.1)  # Eq. 7.68
    assert d["M1_Sd"] / 1e6 == pytest.approx(17.84, abs=0.01)
    assert d["fr_Nks"]["lambda_T"] == pytest.approx(0.481, abs=0.001)


def test_pressure_raises_utilisation_monotonically():
    u = [_check(4400.0, p).utilization for p in (0.0, 30.0, 60.0, 100.0)]
    assert u == sorted(u)
    assert u[-1] > u[0]


def test_stiffener_side_pressure_uses_eq_7_54_to_7_57():
    d = _check(4400.0, 60.0, side="stiffener").details["column_result"].details
    assert set(d["equations"]) == {"7.54", "7.55", "7.56", "7.57"}


def test_sigma_y_without_method_statement_is_refused():
    with pytest.raises(ValueError, match="Cys"):
        StiffenedPanelBucklingAnalyzer(MAT).check_panel(
            _panel(2800.0), sigma_x=100.0, sigma_y=50.0
        )


def test_bad_pressure_side_is_refused():
    with pytest.raises(ValueError, match="pressure_side"):
        _check(2800.0, 30.0, side="both")


def test_critical_stress_is_on_the_full_area_where_the_check_reaches_unity():
    """critical_stress = min(Nks,Rd, Nkp,Rd) / (As + s t), the basis of sigma_x."""
    a = StiffenedPanelBucklingAnalyzer(MAT)
    r = a.stiffener_interaction(_panel(4400.0), 100.0)
    assert r.critical_stress == pytest.approx(213.44, abs=0.01)
    assert a.stiffener_interaction(_panel(4400.0), r.critical_stress).utilization == pytest.approx(1.0)


def test_critical_stress_does_not_grow_with_the_probe_above_euler():
    a = StiffenedPanelBucklingAnalyzer(MAT)
    low = a.stiffener_interaction(_panel(10000.0), 100.0)
    high = a.stiffener_interaction(_panel(10000.0), 355.0)
    assert high.utilization == float("inf") and high.passes is False
    assert high.critical_stress == pytest.approx(low.critical_stress)
