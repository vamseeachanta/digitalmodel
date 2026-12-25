"""Flexible jumper catalogue, hand checks and neutral cases (#7302).

Rows come from the converted public OrcaFlex example A03 "Jumper to high
tower" held in docs/domains/orcaflex/examples/modular/A03/.
"""

from __future__ import annotations

import json
import math
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.riser_database.flexible_jumper_cases import (
    DATABASE_DIR,
    STANDARD_GRAVITY,
    end_positions_m,
    expand_cases,
    extract_row,
    load_jumper_rows,
    submerged_weight_n_m,
)

ROOT = Path(__file__).resolve().parents[2]
SEA_STATES = [
    {"name": "source"},
    {"name": "h4", "trains": [{"height_m": 4.0, "period_s": 10.0, "direction_deg": 270.0}]},
    {"name": "h10", "trains": [{"height_m": 10.0, "period_s": 14.0, "direction_deg": 270.0}]},
]


@pytest.fixture(scope="module")
def rows():
    return load_jumper_rows(DATABASE_DIR)


def test_three_cited_jumpers(rows):
    assert [row["service"] for row in rows] == ["production", "gas_injection", "water_injection"]
    assert {row["citation"]["catalogue_number"] for row in rows} == {"A03"}


def _same(a, b):
    if isinstance(a, dict):
        return a.keys() == b.keys() and all(_same(a[k], b[k]) for k in a)
    if isinstance(a, list):
        return len(a) == len(b) and all(_same(x, y) for x, y in zip(a, b))
    if isinstance(a, float) or isinstance(b, float):
        return a == pytest.approx(b, rel=1e-12)
    return a == b


@pytest.mark.parametrize("index", [0, 1, 2])
def test_row_equals_its_example_extraction(rows, index):
    row = rows[index]
    expected = extract_row(ROOT / row["source_dir"], row["line_name"])
    for key, value in expected.items():
        got = row[key]
        if key == "seabed":  # soil_type is the catalogue's own gap statement
            got = {name: got[name] for name in value}
        assert _same(got, value), key


def test_spot_values_from_a03(rows):
    # A03 includes/05_line_types.yml 'Production Jumper' (te/m, kN, kN.m2),
    # 07_lines.yml 'Product N Out', 03_environment.yml SeabedOriginDepth.
    prod = rows[0]
    lt = prod["line_types"]["Production Jumper"]
    assert lt["outer_diameter_m"] == 0.3814
    assert lt["inner_diameter_m"] == 0.203
    assert lt["mass_per_length_kg_m"] == pytest.approx(180.5)
    assert lt["axial_stiffness_n"] == pytest.approx(46.3e6)
    assert lt["bending_stiffness_nm2"] == pytest.approx(46.7e3)
    assert lt["minimum_bend_radius_m"] is None
    assert prod["water_depth_m"] == 1350.0
    assert sum(s["length_m"] for s in prod["sections"]) == 280.0
    assert prod["contents"]["density_kg_m3"] == pytest.approx(860.0)
    assert prod["end_b"]["buoy_name"] == "Top Can"
    assert rows[1]["line_types"]["Gas Inject"]["mass_per_length_kg_m"] == pytest.approx(290.8)
    assert sum(s["length_m"] for s in rows[1]["sections"]) == 300.0
    assert rows[2]["contents"]["density_kg_m3"] == pytest.approx(1025.0)


def test_submerged_weight_hand_check(rows):
    # w = (m - rho_w A_o + rho_c A_i) g, A = pi D^2 / 4.
    a_o = math.pi / 4 * 0.3814**2
    a_i = math.pi / 4 * 0.203**2
    expected = (180.5 - 1025.0 * a_o + 860.0 * a_i) * 9.80665
    assert submerged_weight_n_m(rows[0]) == pytest.approx(expected, rel=1e-12)
    assert expected == pytest.approx(894.65, abs=0.01)
    assert STANDARD_GRAVITY == 9.80665


def test_end_positions_and_slack_ratio(rows):
    # FPSO at (93, -5, -2), heading 90 deg; connection (21.5, -10.5, -6)
    # rotates to (10.5, 21.5, -6). Top Can initial position plus (-5, 2.8003, 20.4998).
    a, b = end_positions_m(rows[0])
    assert a == pytest.approx([103.5, 16.5, -8.0], abs=1e-9)
    assert b == pytest.approx([283.819479118465, 2.816300484939, -40.763093543390], abs=1e-9)
    chord = math.dist(a, b)
    assert chord == pytest.approx(183.78, abs=0.01)
    assert 280.0 / chord == pytest.approx(1.5235, abs=1e-4)


def test_worked_matrix_has_18_cases(rows):
    cases = expand_cases(rows, sea_states=SEA_STATES, vessel_offsets_m=[0.0, 20.0])
    assert len(cases) == 3 * 3 * 2
    assert len({case["case_id"] for case in cases}) == 18
    source = cases[0]
    assert source["environment"]["wave_source"] == "cited: row source environment"
    assert [t["height_m"] for t in source["environment"]["wave_trains"]] == [7.5, 3.0]
    assert source["environment"]["current"]["surface_speed_m_s"] == 1.5
    assert source["load_case"]["offset_source"] == "cited: row layout"
    shifted = cases[1]
    assert shifted["geometry"]["end_a"]["host_position_m"][0] == 113.0
    assert shifted["load_case"]["offset_source"] == "parametric input"
    assert cases[2]["environment"]["wave_source"] == "parametric input, not site data"
    assert source["criteria"]["Production Jumper"]["minimum_bend_radius_m"].startswith(
        "not established")
    assert source["geometry"]["chord_length_m"] == pytest.approx(183.78, abs=0.01)
    assert source["geometry"]["slack_ratio"] == pytest.approx(1.5235, abs=1e-4)
    # The source row is unchanged by the offset.
    assert rows[0]["end_a"]["host_position_m"][0] == 93.0
    json.dumps(cases)


@pytest.mark.parametrize("bad", [[], [math.nan], [1.0, 1.0]])
def test_bad_offsets_refused(rows, bad):
    with pytest.raises(ValueError):
        expand_cases(rows, sea_states=SEA_STATES, vessel_offsets_m=bad)


def test_bad_sea_state_refused(rows):
    with pytest.raises(ValueError):
        expand_cases(rows, sea_states=[{"name": "x", "trains": [
            {"height_m": -1.0, "period_s": 10.0, "direction_deg": 0.0}]}],
            vessel_offsets_m=[0.0])


def _copy(tmp_path):
    target = tmp_path / "flexible_jumpers"
    shutil.copytree(DATABASE_DIR, target)
    return target


def test_unresolved_citation_fails_closed(tmp_path):
    target = _copy(tmp_path)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["records"][0]["citation_id"] = "missing"
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_jumper_rows(target)


def test_undefined_section_line_type_fails_closed(tmp_path):
    target = _copy(tmp_path)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["records"][0]["sections"][0]["line_type"] = "Unknown"
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_jumper_rows(target)
