"""Regression tests for digitalmodel #4278 items 23, 63, 64 and 65.

Oracles are computed in the test: secant EA = T / strain at T = 0.5 MBL,
one gravity conversion per component, grade independent of stud
construction, and no property rule for an unlisted wire construction.
"""

import math

import pytest
import yaml

from digitalmodel.data_systems.data_procurement.mooring.client import MooringClient

from digitalmodel.data_systems.data_procurement.mooring.database_clients.chain_db_client import (
    ChainDatabaseClient,
)
from digitalmodel.data_systems.data_procurement.mooring.database_clients.synthetic_rope_db_client import (
    SyntheticRopeDatabaseClient,
)
from digitalmodel.marine_ops.marine_engineering.mooring_analysis import CatenarySolver
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.component_database import (
    ChainGrade,
    ChainProperties,
    LinkType,
    WireRopeProperties,
)
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.fpso_full_workflow import (
    FPSOMooringFullWorkflow,
)
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.fpso_full_catenary import (
    baseline_bounds,
)


# ---------------------------------------------------------------------------
# Item 23: secant EA at half MBL is exported in kN without conversion.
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
    client, rope = _rope()
    line = yaml.safe_load(client.to_orcaflex_line_type(rope))["LineType"]
    strain = client.FIBER_TYPES["polyester"]["elongation_50"] / 100.0
    # kN throughout: the OrcaFlex SI units system's force unit (#4354).
    expected_kn = 0.5 * rope["minimum_breaking_load"] / strain
    assert line["EA"] == pytest.approx(expected_kn, rel=1e-4)
    breaking_load = line["Minimum breaking load"]
    assert breaking_load == pytest.approx(rope["minimum_breaking_load"])
    curve = line["NonlinearStiffness"]
    assert curve["Tension"] == pytest.approx([breaking_load * i / 10 for i in range(11)])
    assert curve["Extension"][5] == pytest.approx(100 * strain)
    linear = yaml.safe_load(client.to_orcaflex_line_type(rope, include_nonlinear=False))
    assert linear["LineType"] == {k: v for k, v in line.items() if k != "NonlinearStiffness"}


@pytest.mark.parametrize("load", [0, -1, math.nan, math.inf])
def test_rope_export_rejects_invalid_breaking_load(load):
    client, rope = _rope()
    rope["minimum_breaking_load"] = load
    with pytest.raises(ValueError, match="breaking load"):
        client.to_orcaflex_line_type(rope)


def test_rope_export_requires_rope_fields():
    with pytest.raises(KeyError):
        SyntheticRopeDatabaseClient().to_orcaflex_line_type({})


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
    chain = client.get_chain("R4S", diameter, stud_type="studlink")
    assert chain["stud_type"] == "studlink"
    assert chain["grade"] == chain["material"]["steel_grade"] == "R4S"


@pytest.mark.parametrize("grade", ["R3S", "R4S"])
@pytest.mark.parametrize("diameter", [50, 200])
def test_catalog_grade_at_diameter_limits(grade, diameter):
    chain = ChainDatabaseClient().get_chain(grade, diameter)
    assert chain["material"]["steel_grade"] == chain["grade"] == grade


@pytest.mark.parametrize("diameter", [0, -1, math.nan, math.inf])
def test_chain_spec_rejects_invalid_diameter(diameter):
    with pytest.raises(ValueError, match="diameter"):
        ChainDatabaseClient()._generate_chain_spec("R4S", diameter)


def test_chain_spec_requires_known_grade():
    with pytest.raises(KeyError):
        ChainDatabaseClient()._generate_chain_spec("", 76)


@pytest.mark.parametrize("diameter, nominal", [(76, 76), (48, 50), (202, 200)])
def test_public_chain_construction(diameter, nominal):
    client = MooringClient()
    chain = client.get_chain("R4", diameter, stud_type="studless")
    assert chain["stud_type"] == "studless"
    assert chain["diameter"] == nominal
    assert client.get_chain("R4", nominal)["stud_type"] == "unspecified"


@pytest.mark.parametrize("diameter", [0, -1, math.nan, 47.99, 202.01])
def test_public_chain_rejects_unavailable_diameter(diameter):
    with pytest.raises(ValueError, match="Diameter"):
        MooringClient().get_chain("R4", diameter, stud_type="studlink")


def test_public_chain_rejects_empty_identifiers():
    client = MooringClient()
    with pytest.raises(ValueError, match="stud type"):
        client.get_chain("R4", 76, stud_type="")
    with pytest.raises(ValueError, match="grade"):
        client.get_chain("", 76)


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


def test_item65_listed_construction_from_table_row():
    # #5434 (PRO-118): the grade x d^2 formula had no breaking-force factor;
    # values now come from the 6x36ws IWRC rows of aqwa/wire.csv, others refuse.
    wire = WireRopeProperties.from_excel_formula(64.0, construction="6x36 IWRC")
    assert wire.mbl == pytest.approx(2860.0)
    with pytest.raises(ValueError, match="breaking-force factor"):
        WireRopeProperties.from_excel_formula(40.0, construction="6x19 Seale")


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
    chain = ChainProperties.from_excel_formula(76, ChainGrade.R4, LinkType.STUDLESS)
    wf = FPSOMooringFullWorkflow()
    seen = []
    monkeypatch.setitem(FPSOMooringFullWorkflow._baseline_span.__globals__, "baseline_bounds",
                        lambda *a, **k: (1.0, 2.0))

    def fake_solve(solver, length, span, depth, weight, ch):
        seen.append(weight)
        # Design decision (#4278 item 18): the tension rises through the 1 MN target
        # inside the (1, 2) m bracket, so the sizing meets it (a constant 0 N
        # never does and is now rejected).
        return {"horizontal_tension_N": 2.0e6 * (span - 1.0)}

    monkeypatch.setattr(wf, "_solve_line", fake_solve)
    wf._baseline_span(chain, 100.0, 500.0, 1.0e6)
    assert seen and all(w == pytest.approx(chain.weight_force_water, rel=1e-12) for w in seen)


@pytest.mark.parametrize(
    "target", [212_065.85, 335_950.0, None],
    ids=["review-target", "above-90-percent", "scan-boundary"],
)
def test_baseline_span_achieves_pretension(target):
    chain = ChainProperties.from_excel_formula(76, ChainGrade.R4, LinkType.STUDLESS)
    workflow = FPSOMooringFullWorkflow()
    solver = CatenarySolver()
    depth, length = 100.0, 500.0

    def horizontal_tension(span):
        result = workflow._solve_line(solver, length, span, depth, chain.weight_force_water, chain)
        return result["horizontal_tension_N"]

    if target is None:
        # Scan point 0.9 of the taut span (432 m); the 0.8 point (384 m) lies
        # below the 400 m minimum reach L - d of a line resting on the bed and
        # has no catenary solution (#4278 item 3).
        target = horizontal_tension(0.9 * 0.98 * math.sqrt(length**2 - depth**2))
    span = workflow._baseline_span(chain, depth, length, target)
    assert horizontal_tension(span) == pytest.approx(target, rel=0, abs=0.01)


@pytest.fixture
def linear_bounds():
    chain = ChainProperties.from_excel_formula(76, ChainGrade.R4, LinkType.STUDLESS)

    def solve_line(solver, length, span, depth, weight, chain):
        return {"horizontal_tension_N": span}

    def bounds(target):
        return baseline_bounds(None, solve_line, chain, 100, 500, target, 100)

    return bounds


def test_baseline_bounds_ordered_above_90_percent(linear_bounds):
    low, high = linear_bounds(92.0)
    assert low <= high
    assert low <= 92.0 <= high


@pytest.mark.parametrize("target", [10.0, 20.0, 90.0, 100.0])
def test_baseline_bounds_exact_scan_point(linear_bounds, target):
    assert linear_bounds(target) == (target, target)


@pytest.mark.parametrize("target", [math.nextafter(10.0, 0.0), math.nextafter(100.0, math.inf)])
def test_baseline_bounds_outside_search_range(linear_bounds, target):
    with pytest.raises(ValueError, match="pretension"):
        linear_bounds(target)


@pytest.mark.parametrize("invalid", [0, -1, math.nan, math.inf])
def test_baseline_bounds_rejects_invalid_inputs(invalid):
    chain = ChainProperties.from_excel_formula(76, ChainGrade.R4, LinkType.STUDLESS)
    inputs = dict(water_depth=100, line_length=500, pretension=212_065.85, max_span=480)

    def unexpected_solve(*args):
        pytest.fail("Invalid inputs reached the solver")

    for field in ("line_length", "pretension", "max_span", "water_depth"):
        if field == "water_depth" and invalid == 0:
            continue  # Equal endpoint elevations are supported.
        with pytest.raises(ValueError, match=field):
            baseline_bounds(None, unexpected_solve, chain, **{**inputs, field: invalid})
    chain.weight_water = invalid
    with pytest.raises(ValueError, match="weight"):
        baseline_bounds(None, unexpected_solve, chain, **inputs)


def test_baseline_bounds_missing_target_and_geometry_limits():
    chain = ChainProperties.from_excel_formula(76, ChainGrade.R4, LinkType.STUDLESS)
    workflow = FPSOMooringFullWorkflow()
    args = (CatenarySolver(), workflow._solve_line, chain)
    with pytest.raises(TypeError):
        baseline_bounds(*args, 100, 500, "", 480)
    with pytest.raises(ValueError, match="line_length"):
        baseline_bounds(*args, 500, 500, 212_065.85, 1)
    # Zero depth puts the fairlead on the seabed beside the anchor: a slack
    # line lying on a frictionless bed carries no catenary pretension, and the
    # former free-hanging answer sagged below the bed (#4278 item 3).
    with pytest.raises(ValueError):
        baseline_bounds(*args, 0, 500, 212_065.85, 480)


def test_short_line_search_respects_geometric_reach():
    # Review #4347. By Pythagoras, x² <= 10² - 9.97² = 0.5991 m².
    # Check the requested tension to the workflow's existing 0.01 N tolerance.
    chain = ChainProperties.from_excel_formula(76, ChainGrade.R4, LinkType.STUDLESS)
    workflow = FPSOMooringFullWorkflow()
    span = workflow._baseline_span(chain, 9.97, 10.0, 968.0)
    assert 0 < span**2 <= 0.5991
    result = workflow._solve_line(CatenarySolver(), 10.0, span, 9.97,
                                  chain.weight_force_water, chain)
    assert result["horizontal_tension_N"] == pytest.approx(968, abs=0.01, rel=0)
