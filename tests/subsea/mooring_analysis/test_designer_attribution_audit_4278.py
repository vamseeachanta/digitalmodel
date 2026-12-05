"""Line-strength attribution for digitalmodel issue 4278, item 15."""

from dataclasses import replace
from pathlib import Path

import pytest

from digitalmodel.citations.registry import MooringCondition, get_mooring_safety_factor
from digitalmodel.subsea.mooring_analysis import designer as designer_module
from digitalmodel.subsea.mooring_analysis.designer import MooringDesigner
from digitalmodel.subsea.mooring_analysis.models import (
    AnchorProperties, CHAIN_R3_84MM, ConditionType, DesignLoadCase,
    EnvironmentalConditions, MooringLine, MooringSystem, MooringType, VesselParticulars,
)


@pytest.fixture
def designer():
    line = MooringLine("L1", [CHAIN_R3_84MM], AnchorProperties("pile", 4000, (0, 0, -100)),
                       (0, 0, 0))
    vessel = VesselParticulars("test", 20, 10, 5, 1000, 500)
    return MooringDesigner(MooringSystem(MooringType.SPREAD, 100,
                                         [line, replace(line, line_id="L2")], vessel))


def analyze(designer, condition):
    case = DesignLoadCase(condition.value, condition, EnvironmentalConditions(0, 10, 0, 0, 0, 0, 0),
                          damaged_line_id="L2" if condition == ConditionType.DAMAGED else None)
    return designer.analyze_all_conditions([case])


@pytest.mark.parametrize("pretension,environmental", [(800, 200), (200, 800)])
def test_intact_splits_use_abs_scalar_factor(designer, monkeypatch, pretension, environmental):
    """The scalar check receives total tension in kN for either split."""
    for line in designer.system.lines:
        line.pretension = pretension
    monkeypatch.setattr(designer, "analyze_line_tension", lambda line, *args: line.pretension + environmental)
    result, _ = analyze(designer, ConditionType.INTACT)
    assert result.min_mbl_required == pytest.approx(1670)
    assert_abs_basis(designer, result, MooringCondition.INTACT_DYNAMIC)


def test_damaged_result_uses_abs_scalar_factor(designer, monkeypatch):
    monkeypatch.setattr(designer, "analyze_line_tension", lambda *args: 500)
    result, = analyze(designer, ConditionType.DAMAGED)
    assert_abs_basis(designer, result, MooringCondition.DAMAGED_DYNAMIC)


def assert_abs_basis(designer, result, condition):
    fixture_root = Path(__file__).resolve().parents[2] / "citations" / "fixtures"
    cited = get_mooring_safety_factor(condition, repo_root=fixture_root)
    assert result.min_mbl_required == pytest.approx(result.max_tension * cited.value)
    basis = result.details["strength_factor_basis"]
    for term in (cited.citation.publisher, "Guide for Position Mooring Systems", "April 2022",
                 cited.citation.section.split(" (")[0], "scalar"):
        assert term in basis
    case = designer.generate_design_summary([result])["by_load_case"][result.load_case]
    assert case["strength_factor_bases"] == [basis]
    assert "DNV" not in repr((result, case))


def test_transient_screen_has_no_standard_attribution(designer, monkeypatch):
    monkeypatch.setattr(designer, "analyze_line_tension", lambda *args: 1000)
    result, _ = analyze(designer, ConditionType.TRANSIENT)
    basis = result.details["strength_factor_basis"]
    assert "unsourced" in basis.lower()
    case = designer.generate_design_summary([result])["by_load_case"][result.load_case]
    assert case["strength_factor_bases"] == [basis]
    assert all(standard not in repr((result, case)) for standard in ("ABS", "DNV"))


def test_custom_factor_has_no_abs_attribution(designer, monkeypatch):
    monkeypatch.setitem(designer.SAFETY_FACTORS[ConditionType.INTACT], "dynamic", 3.0)
    monkeypatch.setattr(designer, "analyze_line_tension", lambda *args: 1000)
    result, _ = analyze(designer, ConditionType.INTACT)
    assert result.min_mbl_required == 3000
    basis = result.details["strength_factor_basis"]
    assert "ABS" not in basis
    assert "unsourced" in basis.lower()


@pytest.mark.parametrize("documented", [
    designer_module, MooringDesigner, DesignLoadCase.safety_factor_required,
])
def test_docstrings_do_not_attribute_scalar_factors_to_dnv(documented):
    assert "DNV-OS-E301" not in documented.__doc__
