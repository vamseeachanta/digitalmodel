"""API 579-1 Part 6 follow-ups (#4944): routing basis, pit couples, crack check.

Expected numbers are hand-derived grid geometry. No value comes from the
standard, and the pit-couple data carry no strength result.
"""

import json

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.assessment import (
    FFSComponent,
    FFSReport,
    FFSRouter,
    assess_component,
    assess_pitting,
    characterize_pit_field,
    crack_examination_action,
    pit_couple_data,
)
from digitalmodel.asset_integrity.assessment.pitting_workflow import router

WT = 0.500
PARAGRAPH = "API 579-1/ASME FFS-1 (2021) Para. 6.2.5.1(f)"
FIELD = {(3, 5): 0.30, (3, 20): 0.30, (8, 10): 0.25, (12, 30): 0.30, (15, 4): 0.30}
ONE = {(10, 10): 0.15}
PAIR = {(10, 10): 0.30, (10, 14): 0.25}


def _grid(pits, rows=30, cols=40, background=WT):
    values = np.full((rows, cols), background)
    for cell, wall in pits.items():
        values[cell] = wall
    return pd.DataFrame(values)


def _classify(grid, **kwargs):
    return FFSRouter.classify(grid, 16.0, WT, **kwargs)


def _assess(grid, **kwargs):
    component = FFSComponent("PIT-001", "B31.8", 16.0, WT, 1000.0,
                             smys_psi=52_000.0, corrosion_rate_in_per_yr=0.005)
    return assess_component(component, grid, row_spacing_in=1.0, **kwargs)


# --- 1. Routing basis --------------------------------------------------------

@pytest.mark.parametrize("pits,rule", [(ONE, "SINGLE_PIT"), (PAIR, "ISOLATED_PAIR")])
def test_isolated_pits_route_to_part5_with_paragraph(pits, rule):
    route = _classify(_grid(pits))
    assert route["assessment_type"] == "LML"
    basis = route["routing_basis"]
    assert (basis["rule"], basis["part"], basis["reference"]) == (rule, "Part 5", PARAGRAPH)
    assert "local thin area" in basis["reason"]


def test_one_cell_pit_on_small_grid_is_still_a_pit():
    # 1 of 36 cells is above the 2 % component limit that screens out patches.
    assert _classify(_grid({(2, 3): 0.2}, 6, 6))["routing_basis"]["rule"] == "SINGLE_PIT"


@pytest.mark.parametrize("grid,atype,rule", [
    (_grid(FIELD), "PITTING", "PIT_FIELD"),
    (_grid(dict(list(FIELD.items())[:3])), "LML", "DEGRADED_FRACTION"),
    (_grid({}, background=0.40), "GML", "DEGRADED_FRACTION"),
    (_grid({}), "LML", "DEGRADED_FRACTION"),
    # one contiguous 4 x 4 patch is area loss, not a pit
    (_grid({(r, c): 0.3 for r in range(4) for c in range(4)}, 12, 12), "LML",
     "DEGRADED_FRACTION"),
])
def test_other_routes_do_not_cite_the_isolated_pit_paragraph(grid, atype, rule):
    route = _classify(grid)
    assert route["assessment_type"] == atype
    assert route["routing_basis"]["rule"] == rule
    assert route["routing_basis"]["reference"] is None


def test_override_is_stated_as_the_basis():
    basis = _classify(_grid(ONE), force_type="pitting")["routing_basis"]
    assert (basis["rule"], basis["part"]) == ("USER_OVERRIDE", "Part 6")


def test_coordinator_output_carries_the_part5_basis():
    result = _assess(_grid(ONE))
    assert result.assessment_type == "LML"
    payload = json.loads(json.dumps(result.to_dict()))
    assert payload["routing_basis"]["reference"] == PARAGRAPH


# --- 2. Pit couples ----------------------------------------------------------

def test_couple_spacing_and_ligament_are_grid_geometry():
    # 2-cell pit in columns 5-6 (centre 5.5, diameter 2 cells) and a 1-cell pit
    # in column 11; pitch 0.5 in: spacing 2.75, ligament 2.75 - (1.0 + 0.5)/2.
    grid = _grid({(4, 5): 0.30, (4, 6): 0.20, (4, 11): 0.35})
    data = pit_couple_data(characterize_pit_field(grid, WT, row_spacing_in=0.5))
    assert data["couple_count"] == 1
    couple = data["couples"][0]
    assert couple["spacing_in"] == pytest.approx(2.75)
    assert (couple["diameter_i_in"], couple["diameter_j_in"]) == (1.0, 0.5)
    assert (couple["depth_i_in"], couple["depth_j_in"]) == pytest.approx((0.30, 0.15))
    assert couple["ligament_in"] == data["min_ligament_in"] == pytest.approx(2.0)


def test_every_pit_is_in_a_couple_and_couples_are_unique():
    data = pit_couple_data(characterize_pit_field(_grid(FIELD), WT, row_spacing_in=1.0))
    pairs = [(c["pit_i"], c["pit_j"]) for c in data["couples"]]
    assert {p for pair in pairs for p in pair} == set(range(1, 6))
    assert len(pairs) == len(set(pairs)) and all(i < j for i, j in pairs)


def test_smallest_ligament_is_reported_when_it_is_not_the_nearest_centre():
    # The small pit at column 20 has its nearest centre at column 14 (spacing 6,
    # ligament 5) but the 9-cell pit centred at column 27 leaves 7 - 5 = 2.
    pits = {(5, 14): 0.3, (5, 20): 0.3, **{(5, c): 0.3 for c in range(23, 32)}}
    data = pit_couple_data(characterize_pit_field(_grid(pits), WT, row_spacing_in=1.0))
    assert data["min_ligament_in"] == pytest.approx(2.0)
    assert {c["spacing_in"] for c in data["couples"]} == {6.0, 7.0}


def test_single_pit_has_no_couple():
    data = pit_couple_data(characterize_pit_field(_grid(ONE), WT))
    assert data["couples"] == [] and data["min_ligament_in"] is None


def test_couples_sit_beside_the_unchanged_equivalent_lta_result():
    level2 = assess_pitting(_grid(FIELD), nominal_od_in=16.0, nominal_wt_in=WT,
                            t_min_in=0.35, row_spacing_in=1.0)["level2"]
    # Same closed form as before #4944: mean pit wall 0.29 in over 13 rows.
    rt, lam = 0.29 / 0.35, 1.285 * 13 / np.sqrt((16 - 0.7) * 0.35)
    folias = np.sqrt(1 + 0.48 * lam**2)
    assert level2["rsf"] == pytest.approx(rt / (1 - (1 - rt) / folias))
    assert level2["pit_couples"]["couple_count"] > 0
    assert level2["pit_couples"]["rsf"] is None
    assert "equivalent-LTA result governs" in level2["pit_couples"]["status"]


# --- 3. Crack surface examination -------------------------------------------

def test_action_names_the_deepest_pits_first():
    action = crack_examination_action(characterize_pit_field(_grid(FIELD), WT))
    assert action["required"] is True and action["status"] == "OPEN"
    first = action["locations"][0]
    assert (first["deepest_row"], first["deepest_col"]) == (8, 10)
    assert first["depth_in"] == pytest.approx(0.25)
    assert "MT or PT" in action["description"]
    assert crack_examination_action(characterize_pit_field(_grid({}), WT)) is None


@pytest.mark.parametrize("pits,kwargs", [
    (ONE, {}), (PAIR, {}), (dict(list(FIELD.items())[:3]), {}), (FIELD, {}),
    (FIELD, {"force_type": "LML"}),
])
def test_every_pitted_result_and_report_requires_the_examination(pits, kwargs):
    grid = _grid(pits)
    result = _assess(grid, **kwargs)
    assert [a["action"] for a in result.to_dict()["required_actions"]] == [
        "CRACK_SURFACE_EXAMINATION"]
    page = FFSReport.generate_html(grid, result.decision, "PIT-001", 16.0, WT,
                                   result.t_min_in, "B31.8", 1000.0)
    assert "REQUIRED: surface examination for cracks" in page
    assert page.index("Required Actions") < page.index("2. Component Data Sheet")
    if len(pits) < 3:
        assert PARAGRAPH in page


def test_passing_pitted_result_is_not_read_as_crack_free():
    shallow = {cell: 0.44 for cell in FIELD}
    result = _assess(_grid(shallow))
    assert result.passes
    assert "no verdict in this assessment means crack-free" in (
        result.required_actions[0]["description"])


def test_sound_grid_adds_no_action_or_basis_to_the_summary():
    payload = _assess(_grid({})).to_dict()
    assert "required_actions" not in payload and "routing_basis" not in payload


def _workflow(grid):
    cfg = {"basename": "api579_pitting_screen", "pitting_assessment": {
        "component_id": "SYNTHETIC", "nominal_od_in": 24.0, "nominal_wt_in": WT,
        "t_min_in": 0.35, "row_spacing_in": 1.0, "grid": grid.to_numpy().tolist()}}
    return router(cfg)["api579_pitting_screen"]


def test_workflow_result_and_report_carry_all_three_points():
    result = _workflow(_grid(PAIR))
    assert result["decision"]["routing_basis"]["reference"] == PARAGRAPH
    assert result["level2"]["pit_couples"]["min_ligament_in"] == pytest.approx(3.0)
    action = result["decision"]["required_actions"][0]["description"]
    assert action in result["decision"]["governing_criterion"]
    page = result["report_html"]
    for text in (PARAGRAPH, "spacing 4.000; ligament 3.000", action,
                 "Pit couples (reported data; no strength credit)"):
        assert text in page


def test_workflow_without_pits_has_no_examination_action():
    result = _workflow(_grid({}))
    assert result["decision"]["required_actions"] == []
    assert "No pits identified in this grid." in result["report_html"]
