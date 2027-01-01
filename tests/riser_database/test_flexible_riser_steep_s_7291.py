"""Steep-S row of the flexible riser catalogue: upper and lower lines at an arch (#7291).

Source: the converted public OrcaFlex example A02 Steep S held in
docs/domains/orcaflex/examples/modular/A02/A02 Steep S/includes/:
07_lines.yml (lines '10" upper East' and '10" lower East'), 08_buoys.yml
(6D buoy 'Arch'), 05_line_types.yml ('10"'), 02_var_data.yml
('Generic drag'), 06_vessels.yml ('FPSO'), 03_environment.yml.
"""

from __future__ import annotations

import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.riser_database.flexible_riser_cases import (
    DATABASE_DIR,
    expand_cases,
    extract_row,
    load_flexible_rows,
    to_modular_spec,
)

ROOT = Path(__file__).resolve().parents[2]
SOURCE = ROOT / "docs/domains/orcaflex/examples/modular/A02/A02 Steep S"
WAVES = [{"name": "source", "height_m": 7.0, "period_s": 8.0},
         {"name": "h9", "height_m": 9.0, "period_s": 10.0}]


@pytest.fixture(scope="module")
def steep_s():
    # The East pair; the West pair on the same arch is tested in
    # test_flexible_riser_steep_s_west_7291.py.
    rows = [row for row in load_flexible_rows(DATABASE_DIR)
            if row["id"] == "orcina-a02-steep-s"]
    assert len(rows) == 1
    return rows[0]


def _same(a, b):
    if isinstance(a, dict):
        return a.keys() == b.keys() and all(_same(a[k], b[k]) for k in a)
    if isinstance(a, list):
        return len(a) == len(b) and all(_same(x, y) for x, y in zip(a, b))
    if isinstance(a, float) or isinstance(b, float):
        return a == pytest.approx(b, rel=1e-12)
    return a == b


def test_steep_s_row_equals_its_example_extraction(steep_s):
    expected = extract_row(ROOT / steep_s["source_dir"], steep_s["line_name"],
                           lower_line_name=steep_s["lower_line"]["line_name"])
    assert "arch_buoy" in expected and "lower_line" in expected
    for key, value in expected.items():
        got = steep_s[key]
        if key == "seabed":
            got = {name: got[name] for name in value}
        assert _same(got, value), key


def test_steep_s_spot_values(steep_s):
    assert steep_s["citation"]["catalogue_number"] == "A02"
    assert steep_s["line_name"] == '10" upper East'
    assert steep_s["water_depth_m"] == 100.0
    # Upper sections 5 + 118 + 12 m; lower sections 8 + 32 + 5 m.
    assert [s["length_m"] for s in steep_s["sections"]] == [5.0, 118.0, 12.0]
    lower = steep_s["lower_line"]
    assert lower["line_name"] == '10" lower East'
    assert [s["length_m"] for s in lower["sections"]] == [8.0, 32.0, 5.0]
    # 06_vessels.yml FPSO at (35, 0, 0), heading 180 deg; End A at (-1, 0, -7.5).
    assert steep_s["end_a"]["host_position_m"] == [35.0, 0.0, 0.0]
    assert steep_s["end_a"]["host_heading_deg"] == 180.0
    assert steep_s["end_a"]["position_on_host_m"] == [-1.0, 0.0, -7.5]
    # Upper End B and lower End A on the buoy frame at (0, -2, 0.178).
    assert steep_s["end_b"]["position_m"] == pytest.approx([0.0, -2.0, 0.178])
    assert lower["end_a"]["position_on_buoy_m"] == pytest.approx([0.0, -2.0, 0.178])
    # Lower End B anchored at (140.229322, 16.52391542, 5), azimuth 10, declination 170.
    assert lower["end_b"]["position_m"] == [140.229322, 16.52391542, 5.0]
    assert (lower["end_b"]["azimuth_deg"], lower["end_b"]["declination_deg"]) == (10.0, 170.0)
    # 08_buoys.yml Arch: 99 te, 147 m3.
    arch = steep_s["arch_buoy"]
    assert arch["buoy"] == "Arch"
    assert arch["buoy_mass_kg"] == pytest.approx(99000.0)
    assert arch["buoy_volume_m3"] == 147.0
    assert arch["buoy_initial_position_m"] == pytest.approx(
        [124.215170976777, 14.6379894063767, -54.7566205818138])
    # 05_line_types.yml '10"': 0.1842262 te/m, EA 711.2e3 kN, GJ 0, MinRadius blank;
    # Cd from the 'Generic drag' table, first value 1.2.
    pipe = steep_s["line_types"]['10"']
    assert pipe["mass_per_length_kg_m"] == pytest.approx(184.2262)
    assert pipe["axial_stiffness_n"] == pytest.approx(711.2e6)
    assert pipe["torsional_stiffness_nm2"] == 0.0
    assert pipe["minimum_bend_radius_m"] is None
    assert pipe["normal_drag_coefficient"] == 1.2
    assert steep_s["source_environment"]["wave"] == {
        "type": "dean_stream", "height_m": 7.0, "period_s": 8.0, "direction_deg": 0.0}


def test_rows_with_one_line_carry_no_lower_line():
    for row in load_flexible_rows(DATABASE_DIR):
        if row["configuration"] not in ("steep_s", "pliant_s", "pliant_wave_detailed"):
            assert "lower_line" not in row and "arch_buoy" not in row


def test_steep_s_cases_carry_both_lines_and_keep_the_anchor(steep_s):
    cases = expand_cases([steep_s], waves=WAVES, vessel_offsets_m=[-10.0, 0.0, 10.0])
    assert len(cases) == 6
    far = next(c for c in cases if c["case_id"] == "orcina-a02-steep-s_h9_x10")
    geometry = far["geometry"]
    assert geometry["end_a"]["host_position_m"] == [45.0, 0.0, 0.0]
    # A vessel offset moves the host only; the arch and the anchor stay.
    assert geometry["lower_line"]["end_b"]["position_m"] == [140.229322, 16.52391542, 5.0]
    assert geometry["arch_buoy"]["buoy_initial_position_m"][0] == pytest.approx(124.215170976777)
    assert geometry["total_length_m"] == 135.0
    assert geometry["lower_line"]["total_length_m"] == 45.0
    assert far["criteria"]['10"']["minimum_bend_radius_m"].startswith("not established")
    assert steep_s["end_a"]["host_position_m"] == [35.0, 0.0, 0.0]


def test_bridge_writes_the_two_line_arch(steep_s):
    # Was refused before the arch bridge; the built model is checked in
    # test_flexible_riser_steep_s_bridge_7291.py.
    case = expand_cases([steep_s], waves=WAVES[:1], vessel_offsets_m=[0.0])[0]
    spec = to_modular_spec(case)
    assert [b["name"] for b in spec["riser"]["buoys"]] == ["Arch"]
    assert len(spec["riser"]["lines"]) == 8  # upper, lower, 2 tethers, 4 bridles


def test_upper_line_on_a_buoy_needs_its_lower_line():
    with pytest.raises(ValueError, match="lower_line_name"):
        extract_row(SOURCE, '10" upper East')
    with pytest.raises(ValueError, match="same buoy"):
        extract_row(SOURCE, '10" upper East', lower_line_name="Tether E")


def test_lower_line_type_must_be_defined(tmp_path):
    shutil.copytree(DATABASE_DIR, tmp_path / "db")
    path = tmp_path / "db" / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["id"] == "orcina-a02-steep-s")
    row["lower_line"]["sections"][0]["line_type"] = "missing"
    path.write_text(json.dumps(data), encoding="utf-8")
    from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
    with pytest.raises(CatalogueValidationError, match="undefined line type"):
        load_flexible_rows(tmp_path / "db")


def test_end_b_support_names_the_arch(steep_s):
    # The upper line's End B is on the buoy, so the row's end_b is in the buoy frame.
    assert steep_s["end_b_support"].startswith("mid-water arch")
