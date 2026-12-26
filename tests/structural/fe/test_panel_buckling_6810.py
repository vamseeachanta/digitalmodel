"""FE panel stresses to the ABS (2024) 3-2-A4 panel check (#6810).

The panels and stresses are synthetic fixtures, not project data. The panel is
the gradient-tee of test_abs_buckling_workflow.py (Grade A, 3000 mm bay, 10 mm
plate, 180x9 web, 80x12 flange, 720 mm spacing). FE stresses use the usual
sign convention (tension positive), so sigma_x = -100 MPa is 100 MPa of
compression along the stiffeners.
"""

import math

import pytest

from digitalmodel.structural.fe.panel_buckling import (
    ABS_MODES,
    PanelBucklingCriterion,
    PanelDefinition,
    assess_panel_buckling,
)
from digitalmodel.structural.structural_analysis.abs_buckling_workflow import (
    abs_panel_check,
)
from digitalmodel.structural.structural_analysis.models import STEEL_GRADE_A
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelGeometry,
    StiffenerGeometry,
)

TEE = StiffenerGeometry(180, 9, 80, 12, 720)
GEOMETRY = StiffenedPanelGeometry(3000, 10, TEE)
# Q = 1.0 for ordinary strength steel (Grade A), ABS 3-2-A4/7.1 and 3-2-1/5.3.
PANELS = {
    "P1": PanelDefinition(GEOMETRY, STEEL_GRADE_A, stress_ratio=0.5, q_factor=1.0,
                          as_built_flange_thickness=12)
}
CRITERIA = [
    PanelBucklingCriterion(
        panel="P1",
        standard="ABS Rules for Building and Classing Marine Vessels",
        clause="Part 3, Chapter 2, Appendix 4, 9.1",
        edition="2024",
    )
]


def _stress(**kw):
    row = {"panel": "P1", "sigma_x": -100.0, "sigma_y": 0.0, "tau": 50.0, "unit": "MPa"}
    row.update(kw)
    return row


def test_mapped_utilisation_equals_direct_abs_call():
    out = assess_panel_buckling([_stress()], PANELS, CRITERIA)
    direct = abs_panel_check(
        GEOMETRY, STEEL_GRADE_A, compression_mpa=100.0, shear_mpa=50.0, stress_ratio=0.5
    )
    rows = {r["mode"]: r for r in out["rows"] if r["mode"] in ABS_MODES}
    assert tuple(rows) == ABS_MODES == tuple(m.mode for m in direct.modes)
    for m in direct.modes:
        assert rows[m.mode]["utilisation"] == pytest.approx(m.utilisation, rel=1e-12)
        assert rows[m.mode]["working_mpa"] == pytest.approx(m.working_mpa)
        assert rows[m.mode]["mode_clause"] == m.clause
        assert rows[m.mode]["location"] == "P1"
        assert rows[m.mode]["criterion"]["edition"] == "2024"
    # Hand value pinned in test_abs_buckling_workflow.py: 100 / 161.468793.
    assert rows["plate compression"]["utilisation"] == pytest.approx(
        100 / 161.468793, rel=1e-6
    )
    assert out["status"] == "PASS"


def test_negative_shear_uses_magnitude_and_tension_takes_the_7_1_minimum():
    # Tension is no compression, raised to the 3-2-A4/7.1 minimum 30/Q = 30 MPa.
    out = assess_panel_buckling([_stress(sigma_x=40.0, tau=-50.0)], PANELS, CRITERIA)
    rows = {r["mode"]: r for r in out["rows"]}
    assert rows["plate compression"]["working_mpa"] == 30.0
    assert rows["plate compression"]["minimum_working_mpa"] == 30.0
    assert rows["plate shear"]["working_mpa"] == 50.0


def test_overstressed_panel_fails():
    out = assess_panel_buckling([_stress(sigma_x=-250.0)], PANELS, CRITERIA)
    assert out["status"] == "FAIL"
    assert any(r["status"] == "FAIL" for r in out["rows"])


@pytest.mark.parametrize(
    "bad",
    [
        {"sigma_x": None},
        {"sigma_x": math.nan},
        {"tau": math.inf},
        {"sigma_y": "12"},
        {"unit": "psi"},
        {"unit": None},
    ],
)
def test_missing_nan_or_non_mpa_stress_is_refused(bad):
    with pytest.raises((ValueError, TypeError)):
        assess_panel_buckling([_stress(**bad)], PANELS, CRITERIA)


def test_missing_key_is_refused():
    row = _stress()
    del row["tau"]
    with pytest.raises(ValueError, match="tau"):
        assess_panel_buckling([row], PANELS, CRITERIA)


def test_panel_without_criterion_is_not_evaluated():
    out = assess_panel_buckling(
        [_stress(panel="P2")], {**PANELS, "P2": PANELS["P1"]}, CRITERIA
    )
    assert out["status"] == "NOT_EVALUATED"
    assert out["rows"]
    assert all(r["status"] == "NOT_EVALUATED" for r in out["rows"])
    assert all(r["utilisation"] is None for r in out["rows"])


def test_transverse_compression_is_not_evaluated_not_passed():
    out = assess_panel_buckling([_stress(sigma_y=-30.0)], PANELS, CRITERIA)
    row = next(r for r in out["rows"] if r["mode"] == "plate transverse compression")
    assert row["status"] == "NOT_EVALUATED"
    assert row["working_mpa"] == 30.0
    assert out["status"] == "NOT_EVALUATED"


def test_panel_with_criterion_but_no_definition_is_refused():
    criteria = CRITERIA + [PanelBucklingCriterion("P9", "ABS", "3-2-A4/9.1", "2024")]
    with pytest.raises(ValueError, match="P9"):
        assess_panel_buckling([_stress(panel="P9")], PANELS, criteria)


def test_empty_stress_table_is_refused():
    with pytest.raises(ValueError, match="empty"):
        assess_panel_buckling([], PANELS, CRITERIA)


def test_duplicate_criterion_rows_for_one_panel_are_refused():
    with pytest.raises(ValueError, match="P1"):
        assess_panel_buckling([_stress()], PANELS, CRITERIA * 2)
