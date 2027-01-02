"""Flexible jumper catalogue, hand checks and neutral cases (#7302).

Rows come from the converted public OrcaFlex example A03 "Jumper to high
tower" held in docs/domains/orcaflex/examples/modular/A03/.
"""

from __future__ import annotations

import copy
import datetime
import json
import math
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.riser_database.flexible_jumper_cases import (
    DATABASE_DIR,
    GRAVITY_BASIS,
    STANDARD_GRAVITY,
    end_positions_m,
    expand_cases,
    extract_row,
    load_jumper_rows,
    submerged_weight_n_m,
)

ROOT = Path(__file__).resolve().parents[2]
# The two additional sea states and the 20 m offset are assumed for the matrix.
SEA_STATES = [
    {"name": "source"},
    {"name": "h4", "trains": [{"height_m": 4.0, "period_s": 10.0, "direction_deg": 270.0}]},
    {"name": "h10", "trains": [{"height_m": 10.0, "period_s": 14.0, "direction_deg": 270.0}]},
]


@pytest.fixture(scope="module")
def rows():
    return load_jumper_rows(DATABASE_DIR)


def test_five_cited_jumpers(rows):
    assert [(row["line_name"], row["service"]) for row in rows] == [
        ("Product N Out", "production"), ("Gas", "gas_injection"), ("Water", "water_injection"),
        ("Product N In", "production"), ("Product S In", "production"),
    ]
    assert {row["citation"]["catalogue_number"] for row in rows} == {"A03"}


def _same(a, b):
    if isinstance(a, dict):
        return a.keys() == b.keys() and all(_same(a[k], b[k]) for k in a)
    if isinstance(a, list):
        return len(a) == len(b) and all(_same(x, y) for x, y in zip(a, b))
    if isinstance(a, float) or isinstance(b, float):
        return a == pytest.approx(b, rel=1e-12)
    return a == b


@pytest.mark.parametrize("index", range(5))
def test_row_equals_its_example_extraction(rows, index):
    row = rows[index]
    expected = extract_row(ROOT / row["source_dir"], row["line_name"])
    for key, value in expected.items():
        got = row[key]
        if key == "seabed":  # soil_type is the catalogue's own gap statement
            got = {name: got[name] for name in value}
        assert _same(got, value), key


@pytest.mark.parametrize("ends", [(0,), (1,), (0, 1)], ids=["host", "can", "both"])
@pytest.mark.parametrize("column", [1, 2, 3], ids=["x", "y", "z"])
def test_missing_jumper_coordinate_cannot_shift_angles_into_position(tmp_path, rows, ends, column):
    source = shutil.copytree(ROOT / rows[0]["source_dir"] / "includes", tmp_path / "includes")
    lines = source / "07_lines.yml"
    data = yaml.safe_load(lines.read_text(encoding="utf-8"))
    line = next(item for item in data["Lines"] if item["Name"] == "Product N In")
    connections = next(value for key, value in line.items() if key.startswith("Connection,"))
    for end in ends:
        # Remove the field entirely so later fields slide into the coordinate slots.
        connections[end].pop(column)
    lines.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="connection"):
        extract_row(tmp_path, "Product N In")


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


@pytest.mark.parametrize("line,host_x,can_y,chord,ratio", [
    ("Product N In", 9.5, 1.20031261898868, 183.301166, 1.52754075),
    ("Product S In", 0.5, -1.19968738101132, 183.301753, 1.52753585),
])
def test_uniform_production_layout(rows, line, host_x, can_y, chord, ratio):
    # Orcina A03, OrcaFlex 11.6b, 07_lines.yml, named line connections and sections.
    row = next(r for r in rows if r["line_name"] == line)
    assert row["end_a"]["position_on_host_m"] == [host_x, -10.5, -6.0]
    assert row["end_b"]["position_on_buoy_m"] == [-5.0, can_y, 20.4997919678959]
    assert [s["length_m"] for s in row["sections"]] == [3, 7, 260, 10]
    assert row["contents"] == {"density_kg_m3": 860, "pressure_pa": 0}
    # 06_vessels and 08_buoys. A 90 degree rotation gives A = (103.5, host_x - 5, -8).
    # B = (283.819479, can_y + 0.015988, -40.763094). Hand check by Pythagoras.
    dy = can_y + 0.0159878659499251 - (host_x - 5)
    assert math.sqrt(180.319479118465**2 + dy**2 + 32.76309354339**2) == pytest.approx(
        chord, abs=1e-6)
    (case,) = expand_cases([row], sea_states=[{"name": "source"}], vessel_offsets_m=[0])
    assert case["geometry"]["total_length_m"] == 280
    assert case["geometry"]["chord_length_m"] == pytest.approx(chord, abs=1e-6)
    assert case["geometry"]["slack_ratio"] == pytest.approx(ratio, abs=1e-8)
    assert case["hand_checks"]["submerged_weight_n_m"] == pytest.approx(894.655, abs=0.001)
    criteria = case["criteria"]["Production Jumper"]
    assert criteria["minimum_bend_radius_m"].startswith("not established")
    assert criteria["allowable_tension_n"].startswith("not established")


def test_worked_matrix_has_30_cases(rows):
    cases = expand_cases(rows, sea_states=SEA_STATES, vessel_offsets_m=[0.0, 20.0])
    assert len(cases) == 5 * 3 * 2
    assert len({case["case_id"] for case in cases}) == 30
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


# --- After-merge read of #7429 -------------------------------------------------

A03_DRAG = [[10e3, 1.2], [50e3, 1.2], [240e3, 1.2], [255e3, 1.19], [300e3, 1.16],
            [340e3, 1.05], [380e3, 0.8], [425e3, 0.42], [510e3, 0.4], [600e3, 0.42],
            [675e3, 0.48], [850e3, 0.57], [1.3e6, 0.68], [1.7e6, 0.7], [8.5e6, 0.7],
            [25e6, 0.7]]  # A03 includes/02_var_data.yml, "Generic Drag"
NU = 1.35e-6  # A03 includes/03_environment.yml KinematicViscosity, m2/s


@pytest.mark.parametrize("index", range(5))
def test_drag_table_carried_and_flagged(rows, index):
    row = rows[index]
    (props,) = row["line_types"].values()
    assert props["normal_drag_vs_reynolds"] == A03_DRAG
    assert props["normal_drag_coefficient"] == A03_DRAG[0][1] == 1.2
    # 1.2 holds only up to Re 2.4e5, i.e. normal flow V < Re nu / OD.
    od = props["outer_diameter_m"]
    v_limit = 240e3 * NU / od  # 0.8495, 0.8420, 1.1388 m/s
    re_surface = 1.5 * od / NU  # 4.238e5, 4.276e5, 3.161e5
    (gap,) = [g for g in row["gaps"] if g.startswith("normal drag:")]
    assert f"below {v_limit:.2f} m/s" in gap
    assert f"Re is {re_surface:.2e}".replace("e+05", "e5") in gap
    assert "normal_drag_vs_reynolds" in gap
    case = expand_cases([row], sea_states=[{"name": "source"}], vessel_offsets_m=[0.0])[0]
    assert gap in case["sources"]["gaps"]
    spec_table = next(iter(case["materials"]["line_types"].values()))["normal_drag_vs_reynolds"]
    assert spec_table == A03_DRAG
    spec_table[0][1] = 0.0  # the spec is a copy
    assert props["normal_drag_vs_reynolds"][0][1] == 1.2


def test_drag_limits_hand_numbers():
    assert 240e3 * NU / 0.3814 == pytest.approx(0.8495, abs=1e-4)
    assert 240e3 * NU / 0.2845 == pytest.approx(1.1388, abs=1e-4)
    assert 1.5 * 0.3814 / NU == pytest.approx(4.2378e5, rel=1e-4)


@pytest.mark.parametrize("pair", [[12.5, 12.50001], [100.0, 100.0001], [1234567, 1234568],
                                  [1e22, 1.0000000000000001e22 * 1.0000001]])
def test_close_offsets_get_distinct_ids(rows, pair):
    cases = expand_cases(rows[:1], sea_states=[{"name": "source"}], vessel_offsets_m=pair)
    ids = [case["case_id"] for case in cases]
    assert len(set(ids)) == 2, ids
    assert all("+" not in i and "e0" not in i for i in ids)


def test_offset_ids_unchanged_for_whole_offsets(rows):
    cases = expand_cases(rows[:1], sea_states=[{"name": "source"}],
                         vessel_offsets_m=[0.0, 20.0, -12.5])
    assert [c["case_id"] for c in cases] == [
        "orcina-a03-production-jumper_source_x0", "orcina-a03-production-jumper_source_x20",
        "orcina-a03-production-jumper_source_xm12p5"]


def test_repeated_case_ids_refused(rows):
    with pytest.raises(ValueError, match="case ids repeat"):
        expand_cases([rows[0], rows[0]], sea_states=[{"name": "source"}], vessel_offsets_m=[0.0])


def test_minus_zero_offset_is_zero(rows):
    (case,) = expand_cases(rows[:1], sea_states=[{"name": "source"}], vessel_offsets_m=[-0.0])
    assert case["case_id"].endswith("_x0")
    assert math.copysign(1.0, case["load_case"]["vessel_offset_m"]) == 1.0


def test_gravity_is_marked_assumed(rows):
    assert GRAVITY_BASIS.startswith("assumed: OrcaFlex SI g taken as standard gravity 9.80665")
    case = expand_cases(rows[:1], sea_states=[{"name": "source"}], vessel_offsets_m=[0.0])[0]
    assert case["hand_checks"]["gravity_basis"] == GRAVITY_BASIS
    assert case["hand_checks"]["gravity_m_s2"] == 9.80665
    assert any(g.startswith("gravity: assumed") for g in case["sources"]["gaps"])
    # If OrcaFlex's SI g were 9.81, w would be 894.6547 * 9.81 / 9.80665 = 894.96 N/m.
    assert submerged_weight_n_m(rows[0]) * 9.81 / 9.80665 == pytest.approx(894.96, abs=0.01)


def test_notes_gaps_present(rows):
    for row in rows:
        assert any("RAOs + harmonics" in g for g in row["gaps"])
        assert any("stream function orders" in g for g in row["gaps"])


BAD_SCALARS = [True, np.True_, np.timedelta64(860, "s"), "860", math.nan, math.inf,
               complex(860, 0), datetime.datetime(2026, 1, 1), datetime.timedelta(1),
               np.ma.masked, -1.0]


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
def test_contents_density_domain(rows, bad):
    with pytest.raises((TypeError, ValueError)):
        submerged_weight_n_m(rows[0], contents_density_kg_m3=bad)


@pytest.mark.parametrize("good", [np.int64(860), np.float32(860.0), 860, 0.0])
def test_contents_density_numpy_types(rows, good):
    expected = 894.6547 if good else 621.6934
    assert submerged_weight_n_m(rows[0], contents_density_kg_m3=good) == pytest.approx(
        expected, abs=1e-4)


@pytest.mark.parametrize("field", ["outer_diameter_m", "mass_per_length_kg_m"])
@pytest.mark.parametrize("bad", [math.nan, None, True, np.timedelta64(1, "s")], ids=repr)
def test_submerged_weight_row_domain(rows, field, bad):
    row = json.loads(json.dumps(rows[0], default=str))
    row["line_types"]["Production Jumper"][field] = bad
    with pytest.raises((TypeError, ValueError)):
        submerged_weight_n_m(row)


def test_submerged_weight_missing_column(rows):
    row = json.loads(json.dumps(rows[0], default=str))
    del row["contents"]["density_kg_m3"]
    with pytest.raises(KeyError):
        submerged_weight_n_m(row)
    with pytest.raises(TypeError):
        submerged_weight_n_m(rows[0], line_type=True)


@pytest.mark.parametrize("bad", [[True], [np.True_], [np.timedelta64(1, "s")], [None],
                                 [complex(1, 0)], ["1"], "12", [datetime.timedelta(1)],
                                 [datetime.datetime(2026, 1, 1)], [math.inf],
                                 np.ma.masked_array([0.0, 1.0], mask=[False, True]),
                                 [[0.0, 1.0]], [0.0, -0.0]], ids=repr)
def test_offset_domain(rows, bad):
    with pytest.raises((TypeError, ValueError)):
        expand_cases(rows[:1], sea_states=[{"name": "source"}], vessel_offsets_m=bad)


@pytest.mark.parametrize("good", [[np.int64(0), np.int64(20)], np.array([0, 20], dtype=np.float32),
                                  (v for v in (0.0, 20.0))], ids=["int64", "float32", "generator"])
def test_offset_numpy_types_accepted(rows, good):
    cases = expand_cases(rows[:1], sea_states=[{"name": "source"}], vessel_offsets_m=good)
    assert [c["case_id"][-4:] for c in cases] == ["e_x0", "_x20"]


@pytest.mark.parametrize("bad", [True, None, math.nan, np.timedelta64(1, "s"), "4"], ids=repr)
def test_train_domain(rows, bad):
    with pytest.raises((TypeError, ValueError)):
        expand_cases(rows[:1], sea_states=[{"name": "h", "trains": [
            {"height_m": bad, "period_s": 10.0, "direction_deg": 0.0}]}], vessel_offsets_m=[0.0])


@pytest.mark.parametrize("bad", [True, None, 3])
def test_sea_state_name_domain(rows, bad):
    with pytest.raises(TypeError):
        expand_cases(rows[:1], sea_states=[{"name": bad}], vessel_offsets_m=[0.0])


@pytest.mark.parametrize("field,value", [
    ("host_heading_deg", True), ("host_heading_deg", 360.0001), ("host_heading_deg", math.nan),
    ("host_heading_deg", np.timedelta64(90, "s")), ("host_position_m", [93.0, -5.0]),
    ("host_position_m", [93.0, math.nan, -2.0]), ("position_on_host_m", [True, 0.0, 0.0])])
def test_end_positions_domain(rows, field, value):
    row = json.loads(json.dumps(rows[0], default=str))
    row["end_a"][field] = value
    with pytest.raises((TypeError, ValueError)):
        end_positions_m(row)


def test_end_b_two_coordinates_refused(rows):
    row = json.loads(json.dumps(rows[0], default=str))
    row["end_b"]["position_on_buoy_m"] = [0.0, 0.0]
    with pytest.raises(ValueError):
        end_positions_m(row)


@pytest.mark.parametrize("name,error", [("Tower", KeyError), ("", TypeError),
                                        (True, TypeError), ("Product S Out", ValueError)])
def test_extract_row_refusals(rows, name, error):
    with pytest.raises(error):
        extract_row(ROOT / rows[0]["source_dir"], name)


@pytest.mark.parametrize("mutate", ["unsorted", "first", "bool"])
def test_bad_drag_table_fails_closed(tmp_path, mutate):
    target = _copy(tmp_path)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    props = data["records"][0]["line_types"]["Production Jumper"]
    if mutate == "unsorted":
        props["normal_drag_vs_reynolds"][1][0] = 5e3
    elif mutate == "first":
        props["normal_drag_vs_reynolds"][0][1] = 0.43
    else:
        props["normal_drag_vs_reynolds"][0][1] = True
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_jumper_rows(target)


def test_repeated_source_line_with_another_id_is_refused(tmp_path):
    target = _copy(tmp_path)
    path = target / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["records"][-1]["line_name"] = "Product N In"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="duplicate source line"):
        load_jumper_rows(target)


@pytest.mark.parametrize("name", ["product n in", "PRODUCT N IN", "Product n In"])
def test_source_line_differing_only_in_case_is_refused(tmp_path, name):
    """OrcaFlex names are case-insensitive: a recased copy is the same jumper."""
    target = _copy(tmp_path)
    path = target / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    original = next(r for r in data["records"] if r["line_name"] == "Product N In")
    clone = copy.deepcopy(original)
    clone["id"] = f"{original['id']}-copy"
    clone["line_name"] = name
    data["records"].append(clone)
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="duplicate source line"):
        load_jumper_rows(target)


@pytest.mark.parametrize("bad", [None, True, "9.5", math.nan, math.inf, -math.inf])
def test_host_coordinate_refused_before_offset(rows, bad):
    row = copy.deepcopy(rows[-1])
    row["end_a"]["host_position_m"][0] = bad
    with pytest.raises((TypeError, ValueError), match="host_position_m"):
        expand_cases([row], sea_states=[{"name": "source"}], vessel_offsets_m=[0.0])


@pytest.mark.parametrize("end,field,value", [
    ("end_a", "azimuth_deg", 361), ("end_b", "declination_deg", 180.01),
    ("end_a", "declination_deg", -1), ("end_b", "azimuth_deg", True),
])
def test_connection_angle_domain(rows, end, field, value):
    row = copy.deepcopy(rows[-2])
    row[end][field] = value
    with pytest.raises((TypeError, ValueError), match=field):
        expand_cases([row], sea_states=[{"name": "source"}], vessel_offsets_m=[0.0])


@pytest.mark.parametrize("source,replacement", [
    ("- 9.5", "- true"), ("- 9.5", '- "9.5"'), ("- 9.5", "- .nan"), ("- 9.5", "- ~"),
    ("- 150", "- 181"), ("ContentsDensity: 0.86", "ContentsDensity: false"),
    ("- - Infinity", "- - -Infinity"),
])
def test_malformed_production_source_is_refused(rows, tmp_path, source, replacement):
    includes = tmp_path / "includes"
    shutil.copytree(ROOT / rows[0]["source_dir"] / "includes", includes)
    lines = includes / "07_lines.yml"
    before, line = lines.read_text(encoding="utf-8").split("- Name: Product N In")
    assert source in line.split("- Name: Gas")[0]
    lines.write_text(before + "- Name: Product N In" + line.replace(source, replacement, 1),
                     encoding="utf-8")
    with pytest.raises((TypeError, ValueError)):
        extract_row(tmp_path, "Product N In")
