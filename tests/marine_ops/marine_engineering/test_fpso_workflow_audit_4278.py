"""FPSO audit cases for inverse pretension, horizontal balance and chain lookup."""

import math
from pathlib import Path
from types import SimpleNamespace

import pytest
import yaml

from digitalmodel.marine_ops.marine_engineering.mooring_analysis.component_database import (
    ChainGrade, ChainProperties, LinkType,
)
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.fpso_full_workflow import (
    FPSOMooringFullWorkflow,
)


@pytest.fixture
def chain():
    # Audit line properties. The placeholder MBL in kN is unused by force balance.
    return SimpleNamespace(weight_force_water=98.1, stiffness=1e6, mbl=1.0)


def test_item18_unreachable_pretension(chain):
    with pytest.raises(ValueError, match="pretension"):
        FPSOMooringFullWorkflow()._baseline_span(chain, 100, 200, 10e6)


def test_item18_bracket_without_target_rejected(chain, monkeypatch):
    workflow = FPSOMooringFullWorkflow()

    def discontinuous_tension(solver, length, span, depth, weight, source):
        return {"horizontal_tension_N": 500.0 if span < 100.0 else 1500.0}

    monkeypatch.setattr(workflow, "_solve_line", discontinuous_tension)
    with pytest.raises(ValueError, match="pretension"):
        workflow._baseline_span(chain, 100, 200, 1000)


def test_item18_nonfinite_bracket_endpoint_rejected(chain, monkeypatch):
    workflow = FPSOMooringFullWorkflow()

    def missing_lower_tension(solver, length, span, depth, weight, source):
        return {"horizontal_tension_N": math.nan if span < 100.0 else 1500.0}

    monkeypatch.setattr(workflow, "_solve_line", missing_lower_tension)
    with pytest.raises(ValueError, match="pretension"):
        workflow._baseline_span(chain, 100, 200, 1000)


@pytest.fixture
def three_lines(chain):
    return FPSOMooringFullWorkflow()._line_model(
        {"loa": 30.0},
        {"n_lines": 3, "line_length": 200.0, "water_depth": 100.0, "pretension": 1000.0},
        chain,
    )


def test_item19_oblique_load_balances_both_components(three_lines):
    heading = math.radians(20)
    fx, fy = 1000 * math.cos(heading), 1000 * math.sin(heading)
    equilibrium, lines = FPSOMooringFullWorkflow()._static_equilibrium(
        {"total_heading_deg": 20, "total_force_N": 1000}, three_lines
    )
    # Sum the returned line loads towards each anchor at the reported offset.
    for line in lines:
        angle = math.radians(line["heading_deg"])
        dx = three_lines["baseline_span"] * math.cos(angle) - equilibrium["offset_x_m"]
        dy = three_lines["baseline_span"] * math.sin(angle) - equilibrium["offset_y_m"]
        span = math.hypot(dx, dy)
        fx += line["horizontal_tension_N"] * dx / span
        fy += line["horizontal_tension_N"] * dy / span
    assert (fx, fy) == pytest.approx((0, 0), abs=0.01)


def test_item20_unresolved_giganewton_load(three_lines):
    with pytest.raises(ValueError, match="(?i)equilibrium"):
        FPSOMooringFullWorkflow()._static_equilibrium(
            {"total_heading_deg": 20, "total_force_N": 1e9}, three_lines
        )


EXAMPLE = Path(__file__).resolve().parents[3] / "examples/workflows/fpso-mooring-full/input.yml"


def _example_cfg(tmp_path):
    cfg = yaml.safe_load(EXAMPLE.read_text())
    summary, tensions = tmp_path / "summary.json", tmp_path / "tensions.csv"
    cfg["output"] = {"summary_json": str(summary), "line_tensions_csv": str(tensions)}
    return cfg, summary, tensions


def test_item21_example_requires_chain_record(tmp_path):
    # Without an explicit screening basis the lookup needs a database record.
    cfg, summary, tensions = _example_cfg(tmp_path)
    cfg["mooring"].pop("chain_source", None)
    with pytest.raises(ValueError, match="Chain database is empty"):
        FPSOMooringFullWorkflow().router(cfg)
    assert not summary.exists() and not tensions.exists()


def test_item21_example_empirical_screening_is_reported(tmp_path):
    # Desk ruling: the shipped example names its empirical screening basis.
    cfg, summary, tensions = _example_cfg(tmp_path)
    assert cfg["mooring"]["chain_source"] == "empirical_screening"
    result = FPSOMooringFullWorkflow().router(cfg)["fpso_mooring_full"]
    assert result["chain_source"] == "empirical screening, certification not specified"
    assert result["chain"]["certification"] == "not specified"
    assert summary.exists() and tensions.exists()


def test_item21_unknown_chain_source_rejected(tmp_path):
    cfg, _, _ = _example_cfg(tmp_path)
    cfg["mooring"]["chain_source"] = "catalogue"
    with pytest.raises(ValueError, match="chain_source"):
        FPSOMooringFullWorkflow().router(cfg)


def test_item21_formula_chain_has_no_claim_of_certification():
    chain = ChainProperties.from_excel_formula(120, ChainGrade.R4, LinkType.STUDLESS)
    assert chain.certification == "not specified"


def test_item21_formula_chain_properties_are_placeholders(tmp_path, capsys):
    # #4354 review P2, desk ruling: the formula gives R4 120 mm an MBL of
    # about 321 kN, so its safety factor is a screening placeholder, not a
    # pass or fail. No replacement value is introduced.
    cfg, summary, _ = _example_cfg(tmp_path)
    result = FPSOMooringFullWorkflow().router(cfg)["fpso_mooring_full"]
    placeholder = "placeholder, not a certified property"
    assert result["chain_property_status"] == {
        "mbl": placeholder, "ea": placeholder, "weight": placeholder,
    }
    assert result["summary"]["verdict"].startswith("screening placeholder")
    assert "not a pass or fail" in result["summary"]["verdict"]
    saved = __import__("json").loads(summary.read_text(encoding="utf-8"))
    assert saved["summary"]["verdict"] == result["summary"]["verdict"]


def test_item21_database_chain_has_no_placeholder_verdict(monkeypatch, tmp_path):
    cfg, _, _ = _example_cfg(tmp_path)
    cfg["mooring"].pop("chain_source")
    formula = ChainProperties.from_excel_formula(120, ChainGrade.R4, LinkType.STUDLESS)
    from digitalmodel.marine_ops.marine_engineering.mooring_analysis import component_database
    monkeypatch.setattr(component_database.ComponentDatabase, "get_chain",
                        lambda self, *args, **kwargs: formula)
    result = FPSOMooringFullWorkflow().router(cfg)["fpso_mooring_full"]
    assert "chain_property_status" not in result
    assert "verdict" not in result["summary"]
