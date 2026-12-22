"""Fail-open audit, 22 December 2026: invalid buckling inputs are refused, not passed.

Each case reported a pass on main. See docs/audits/fail-open-subsea-structural-2026-12-22.md (F6).
"""

import pytest

from digitalmodel.structural.structural_analysis.buckling import (
    ColumnBucklingAnalyzer,
    PlateBucklingAnalyzer,
)
from digitalmodel.structural.structural_analysis.grillage_buckling import (
    GrillageBucklingAnalyzer,
    GrillageGeometry,
)
from digitalmodel.structural.structural_analysis.models import (
    STEEL_AH36,
    STEEL_S355,
    PlateGeometry,
)
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelBucklingAnalyzer,
    StiffenedPanelGeometry,
    StiffenerGeometry,
)

BAD_GAMMA = [-1.15, 0.0, float("nan"), float("inf")]


def _panel():
    stiffener = StiffenerGeometry(
        web_height=300, web_thickness=12, flange_width=100, flange_thickness=15, spacing=800
    )
    return StiffenedPanelGeometry(plate_length=2400, plate_thickness=12, stiffener=stiffener)


def _grillage():
    return GrillageGeometry(
        length_x=9600, width_y=3600, plate_thickness=10,
        longitudinal=StiffenerGeometry(web_height=150, web_thickness=10, flange_width=0,
                                       flange_thickness=0, spacing=600, section_type="flatbar"),
        transverse=StiffenerGeometry(web_height=250, web_thickness=12, flange_width=0,
                                     flange_thickness=0, spacing=2400, section_type="flatbar"),
    )


@pytest.mark.parametrize("gamma_m", BAD_GAMMA)
def test_plate_refuses_invalid_gamma_m(gamma_m):
    """gamma_m = -1.15 gave util -2.02 and passes=True for sigma_x = 300 MPa."""
    with pytest.raises(ValueError, match="gamma_m"):
        PlateBucklingAnalyzer(STEEL_S355).check_plate_buckling(
            PlateGeometry(2400, 800, 12), sigma_x=300.0, gamma_m=gamma_m)


def test_plate_refuses_bool_gamma_m():
    with pytest.raises(TypeError, match="gamma_m"):
        PlateBucklingAnalyzer(STEEL_S355).check_plate_buckling(
            PlateGeometry(2400, 800, 12), sigma_x=300.0, gamma_m=True)


@pytest.mark.parametrize("gamma_m", BAD_GAMMA)
def test_panel_refuses_invalid_gamma_m(gamma_m):
    """gamma_m = -1.15 turned a column FAIL at 1.597 into a PASS at 0.865."""
    with pytest.raises(ValueError, match="gamma_m"):
        StiffenedPanelBucklingAnalyzer(STEEL_S355).check_panel(
            _panel(), sigma_x=200.0, gamma_m=gamma_m)


def test_panel_valid_gamma_m_still_fails():
    res = StiffenedPanelBucklingAnalyzer(STEEL_S355).check_panel(_panel(), sigma_x=300.0)
    assert res.passes is False


@pytest.mark.parametrize("changes", [
    {"gamma_m": 0.0}, {"gamma_m": -1.0}, {"gamma_m": True},
    {"L_eff": -3000.0}, {"area": 0.0}, {"area": -5000.0},
    {"I_min": 0.0}, {"I_min": float("nan")},
])
def test_column_refuses_invalid_inputs(changes):
    """gamma_m = 0 with N = 1e9 gave util 0.0; L_eff = -3000 gave PASS 0.755 vs FAIL 1.301."""
    args = dict(axial_force=5e5, area=5000.0, I_min=2e6, L_eff=3000.0, gamma_m=1.0)
    with pytest.raises((ValueError, TypeError)):
        ColumnBucklingAnalyzer(STEEL_S355).check_column_buckling(**{**args, **changes})


def test_column_zero_length_is_still_the_squash_check():
    res = ColumnBucklingAnalyzer(STEEL_S355).check_column_buckling(
        axial_force=5e5, area=5000.0, I_min=2e6, L_eff=0.0)
    assert res.critical_stress == pytest.approx(STEEL_S355.yield_strength)


@pytest.mark.parametrize("curve", ["D", "x", "", "B"])
def test_unknown_buckling_curve_is_refused(curve):
    """An unknown curve used to fall back to curve b (PASS 0.964 vs FAIL 1.022 on d)."""
    with pytest.raises(ValueError, match="buckling_curve"):
        ColumnBucklingAnalyzer(STEEL_S355).reduction_factor(1.0, curve)


@pytest.mark.parametrize("stresses", [
    {"sigma_x": 100.0, "sigma_y": float("nan")},
    {"sigma_x": float("nan")},
    {"sigma_x": 100.0, "tau": float("nan")},
    {"sigma_x": 100.0, "sigma_y": float("inf")},
])
def test_grillage_refuses_non_finite_stress(stresses):
    """sigma_y = NaN gave utilization 0.798 and passes=True; sigma_y = 100 gives FAIL 1.364."""
    with pytest.raises(ValueError):
        GrillageBucklingAnalyzer(STEEL_AH36).check_grillage(_grillage(), **stresses)


@pytest.mark.parametrize("gamma_m", BAD_GAMMA)
def test_grillage_refuses_invalid_gamma_m(gamma_m):
    with pytest.raises(ValueError, match="gamma_m"):
        GrillageBucklingAnalyzer(STEEL_AH36).check_grillage(_grillage(), 100.0, gamma_m=gamma_m)
