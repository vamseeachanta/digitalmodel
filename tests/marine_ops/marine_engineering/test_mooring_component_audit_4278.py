"""Regression tests for digitalmodel #4278 items 23, 63, 64 and 65.

Oracles are computed in the test: secant EA = T / strain at T = 0.5 MBL,
one gravity conversion per component, grade independent of stud
construction, and no property rule for an unlisted wire construction.
"""

import pytest

from digitalmodel.data_systems.data_procurement.mooring.database_clients.chain_db_client import (
    ChainDatabaseClient,
)
from digitalmodel.data_systems.data_procurement.mooring.database_clients.synthetic_rope_db_client import (
    SyntheticRopeDatabaseClient,
)
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.component_database import (
    ChainGrade,
    ChainProperties,
    LinkType,
    WireRopeProperties,
)
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.fpso_full_workflow import (
    FPSOMooringFullWorkflow,
)


# ---------------------------------------------------------------------------
# Item 23: secant EA at half MBL is in kN and is converted to N exactly once.
# ---------------------------------------------------------------------------


def _rope():
    client = SyntheticRopeDatabaseClient()
    return client, client.get_synthetic_rope("polyester", 220)


def test_item23_secant_ea_in_kn():
    client, rope = _rope()
    strain = client.FIBER_TYPES["polyester"]["elongation_50"] / 100.0
    expected_kn = 0.5 * rope["minimum_breaking_load"] / strain
    assert rope["axial_stiffness_ea_50"] == pytest.approx(expected_kn, abs=1.0)


def test_item23_orcaflex_export_converts_once():
    import yaml

    client, rope = _rope()
    line = yaml.safe_load(client.to_orcaflex_line_type(rope, include_nonlinear=False))
    strain = client.FIBER_TYPES["polyester"]["elongation_50"] / 100.0
    expected_n = 0.5 * rope["minimum_breaking_load"] * 1000.0 / strain
    assert line["LineType"]["EA"] == pytest.approx(expected_n, rel=1e-4)


# ---------------------------------------------------------------------------
# Item 64: stud construction is given independently of grade.
# ---------------------------------------------------------------------------


def test_item64_r4_studless_is_representable():
    client = ChainDatabaseClient()
    diameter = client.get_standard_diameters()[0]
    chain = client.get_chain("R4", diameter, stud_type="studless")
    assert chain["grade"] == "R4"
    assert chain["stud_type"] == "studless"


def test_item64_grade_suffix_does_not_set_construction():
    client = ChainDatabaseClient()
    diameter = client.get_standard_diameters()[0]
    assert client.get_chain("R4S", diameter)["stud_type"] == "unspecified"
    assert client.get_chain("R4", diameter)["stud_type"] == "unspecified"
    assert client.get_chain("R4S", diameter, stud_type="studlink")["stud_type"] == "studlink"


def test_item64_unknown_stud_type_rejected():
    client = ChainDatabaseClient()
    diameter = client.get_standard_diameters()[0]
    with pytest.raises(ValueError, match="stud type"):
        client.get_chain("R4", diameter, stud_type="welded")


# ---------------------------------------------------------------------------
# Item 65: an unlisted wire construction has no MBL or EA rule.
# ---------------------------------------------------------------------------


def test_item65_unknown_wire_construction_rejected():
    with pytest.raises(ValueError, match="Unknown wire rope construction"):
        WireRopeProperties.from_excel_formula(40.0, construction="7x7 Unlisted")


def test_item65_listed_construction_unchanged():
    wire = WireRopeProperties.from_excel_formula(40.0, construction="6x19 Seale")
    assert wire.mbl == pytest.approx(1570 * 40.0**2 / 1000)


# ---------------------------------------------------------------------------
# Item 63: the FPSO line model uses the component's own gravity conversion.
# ---------------------------------------------------------------------------


def test_item63_line_model_weight_matches_component_property(monkeypatch):
    chain = ChainProperties.from_excel_formula(76, ChainGrade.R4, LinkType.STUDLESS)
    wf = FPSOMooringFullWorkflow()
    monkeypatch.setattr(wf, "_baseline_span", lambda *a, **k: 0.0)
    model = wf._line_model(
        {"loa": 300.0},
        {"water_depth": 100.0, "line_length": 500.0, "pretension": 1.0e6, "n_lines": 4},
        chain,
    )
    assert model["weight_per_length"] == pytest.approx(chain.weight_force_water, rel=1e-12)


def test_item63_baseline_span_uses_component_weight(monkeypatch):
    import digitalmodel.marine_ops.marine_engineering.mooring_analysis.fpso_full_workflow as mod

    chain = ChainProperties.from_excel_formula(76, ChainGrade.R4, LinkType.STUDLESS)
    wf = FPSOMooringFullWorkflow()
    seen = []
    monkeypatch.setattr(mod, "baseline_bounds", lambda *a, **k: (1.0, 2.0))

    def fake_solve(solver, length, span, depth, weight, ch):
        seen.append(weight)
        return {"horizontal_tension_N": 0.0}

    monkeypatch.setattr(wf, "_solve_line", fake_solve)
    wf._baseline_span(chain, 100.0, 500.0, 1.0e6)
    assert seen and all(w == pytest.approx(chain.weight_force_water, rel=1e-12) for w in seen)
