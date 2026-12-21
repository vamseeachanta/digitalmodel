"""Line-strength attribution for digitalmodel issue 4278, item 15."""

from dataclasses import replace
from pathlib import Path

import pytest

from digitalmodel.citations import CitationResolutionError
from digitalmodel.citations.registry import MooringCondition, get_mooring_safety_factor
from digitalmodel.subsea.mooring_analysis import designer as designer_module
from digitalmodel.subsea.mooring_analysis.designer import MooringDesigner
from digitalmodel.subsea.mooring_analysis.models import (
    AnchorProperties, CHAIN_R3_84MM, ConditionType, DesignLoadCase,
    EnvironmentalConditions, MooringLine, MooringSystem, MooringType, VesselParticulars,
)


@pytest.fixture(autouse=True)
def citation_source(monkeypatch):
    root = Path(__file__).resolve().parents[2] / "citations" / "fixtures"
    monkeypatch.setenv("LLM_WIKI_PATH", str(root))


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
    # Two lines, one removed: 500 kN * 2 redistribution * 1.25 = 1250 kN.
    assert result.min_mbl_required == pytest.approx(1250)
    assert_abs_basis(designer, result, MooringCondition.DAMAGED_DYNAMIC)


def assert_abs_basis(designer, result, condition):
    fixture_root = Path(__file__).resolve().parents[2] / "citations" / "fixtures"
    cited = get_mooring_safety_factor(condition, repo_root=fixture_root)
    basis = result.details["strength_factor_basis"]
    row = ("DEC, one broken line at new equilibrium, dynamic"
           if condition == MooringCondition.DAMAGED_DYNAMIC else "DEC, all intact, dynamic")
    assert f"Section 3/7.7, Table 3 ({row})" in basis
    for term in (cited.citation.publisher, "Guide for Position Mooring Systems", "April 2022",
                 cited.citation.section, "scalar"):
        assert term in basis
    assert result.details["strength_factor_citation"]["section"] == cited.citation.section
    assert result.details["strength_factor_citation"]["code_id"] == "ABS-POSITION-MOORING"
    assert result.details["strength_factor_citation"]["revision"] == "2022-04"
    case = designer.generate_design_summary([result])["by_load_case"][result.load_case]
    assert case["strength_factor_bases"] == [basis]
    assert "DNV" not in repr((result, case))


def test_transient_case_is_refused_without_standard_attribution(designer, monkeypatch):
    """Main (#4278 items 13, 14) refuses transient cases; no factor is attributed to a standard."""
    monkeypatch.setattr(designer, "analyze_line_tension", lambda *args: 1000)
    with pytest.raises(ValueError, match="transient strength criterion is required") as raised:
        analyze(designer, ConditionType.TRANSIENT)
    assert all(standard not in str(raised.value) for standard in ("ABS", "DNV"))


def test_custom_factor_has_no_abs_attribution(designer, monkeypatch):
    monkeypatch.setitem(designer.SAFETY_FACTORS[ConditionType.INTACT], "dynamic", 3.0)
    monkeypatch.setattr(designer, "analyze_line_tension", lambda *args: 1000)
    result, _ = analyze(designer, ConditionType.INTACT)
    assert result.min_mbl_required == 3000
    basis = result.details["strength_factor_basis"]
    assert "ABS" not in basis
    assert "unsourced" in basis.lower()
    assert result.details["strength_factor_citation"] is None


@pytest.mark.parametrize("documented", [
    designer_module, MooringDesigner, DesignLoadCase.safety_factor_required,
])
def test_docstrings_do_not_attribute_scalar_factors_to_dnv(documented):
    assert "DNV-OS-E301" not in documented.__doc__


@pytest.mark.parametrize("failed_id,duplicate", [("unknown", False), ("L2", True)])
def test_damage_requires_exactly_one_matching_line(designer, monkeypatch, failed_id, duplicate):
    if duplicate:
        designer.system.lines.append(replace(designer.system.lines[1]))

    def unexpected_solve(*args):
        pytest.fail("Invalid damage must be rejected before tension analysis")

    monkeypatch.setattr(designer, "analyze_line_tension", unexpected_solve)
    case = DesignLoadCase("invalid", ConditionType.DAMAGED,
                          EnvironmentalConditions(0, 10, 0, 0, 0, 0, 0),
                          damaged_line_id=failed_id)
    with pytest.raises(ValueError, match="exactly one"):
        designer.analyze_damaged_condition(case)


@pytest.mark.parametrize("condition", [ConditionType.INTACT, ConditionType.DAMAGED])
@pytest.mark.parametrize("source", ["missing", "mismatched"])
def test_abs_basis_requires_valid_source(designer, monkeypatch, tmp_path, condition, source):
    if source == "mismatched":
        page = tmp_path / "wikis/engineering-standards/wiki/standards/abs-position-mooring.md"
        page.parent.mkdir(parents=True)
        page.write_text("---\ncode_id: ABS-POSITION-MOORING\npublisher: ABS\nrevision: wrong\n---\n")
    else:
        (tmp_path / "wikis").mkdir()
    monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))
    monkeypatch.setattr(designer, "analyze_line_tension", lambda *args: 500)
    with pytest.raises(CitationResolutionError):
        analyze(designer, condition)


@pytest.mark.parametrize("system_type", [MooringType.CALM, MooringType.SALM])
def test_terminal_systems_have_no_abs_attribution(designer, monkeypatch, system_type):
    designer.system.system_type = system_type
    monkeypatch.setattr(designer, "analyze_line_tension", lambda *args: 500)
    for condition in (ConditionType.INTACT, ConditionType.DAMAGED):
        details = analyze(designer, condition)[0].details
        assert "ABS" not in details["strength_factor_basis"]
        assert details["strength_factor_citation"] is None


@pytest.mark.parametrize("pretension", [-1.0, float("nan"), CHAIN_R3_84MM.mbl, 13000.0])
def test_pretension_beyond_line_strength_is_refused(designer, pretension):
    for line in designer.system.lines:
        line.pretension = pretension
    with pytest.raises(ValueError, match="pretension .* below the minimum breaking load"):
        analyze(designer, ConditionType.INTACT)
