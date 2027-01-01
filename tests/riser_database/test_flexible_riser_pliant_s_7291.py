"""Pliant-S pairs of the A02 arch in the flexible riser catalogue (#7291).

Source: the converted public OrcaFlex example A02 Pliant S held in
docs/domains/orcaflex/examples/modular/A02/A02 Pliant S/includes/:
07_lines.yml (lines '10" upper East', '10" lower East', '10" upper West',
'10" lower West'), 11_links.yml (tethers '10" tether East' and
'10" tether West'), 08_buoys.yml (6D buoy 'Arch'), 05_line_types.yml ('10"'),
06_vessels.yml ('FPSO').
"""

from __future__ import annotations

import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.riser_database.flexible_riser_cases import (
    DATABASE_DIR,
    expand_cases,
    extract_row,
    load_flexible_rows,
    to_modular_spec,
)

ROOT = Path(__file__).resolve().parents[2]
SOURCE = ROOT / "docs/domains/orcaflex/examples/modular/A02/A02 Pliant S"

EAST = "orcina-a02-pliant-s"
WEST = "orcina-a02-pliant-s-west"


def _same(a, b):
    if isinstance(a, dict):
        return a.keys() == b.keys() and all(_same(a[k], b[k]) for k in a)
    if isinstance(a, list):
        return len(a) == len(b) and all(_same(x, y) for x, y in zip(a, b))
    if isinstance(a, float) or isinstance(b, float):
        return a == pytest.approx(b, rel=1e-12)
    return a == b


@pytest.fixture(scope="module")
def rows():
    return {row["id"]: row for row in load_flexible_rows(DATABASE_DIR)
            if row["configuration"] == "pliant_s"}


def test_both_pliant_s_pairs_are_catalogued(rows):
    assert set(rows) == {EAST, WEST}
    assert rows[WEST]["citation_id"] == rows[EAST]["citation_id"] == "orcina-a02-pliant-s"
    assert rows[WEST]["arch_buoy"] == rows[EAST]["arch_buoy"]


@pytest.mark.parametrize("row_id", [EAST, WEST])
def test_row_equals_its_example_extraction(rows, row_id):
    row = rows[row_id]
    expected = extract_row(ROOT / row["source_dir"], row["line_name"],
                           lower_line_name=row["lower_line"]["line_name"])
    for key, value in expected.items():
        got = row[key]
        if key == "seabed":
            got = {name: got[name] for name in value}
        assert _same(got, value), key


def test_lower_line_tether_is_read_from_the_links():
    row = extract_row(SOURCE, '10" upper East', lower_line_name='10" lower East')
    # 11_links.yml '10" tether East': on '10" lower East' at z = 55.4166666666667 m
    # from End B, anchored at (141.7065337, 16.78438768, 4); 2.2 m, 545e3 kN.
    assert row["lower_line"]["tether"] == {
        "link": '10" tether East', "link_type": "tether",
        "anchor_position_m": [141.7065337, 16.78438768, 4.0],
        "line_arclength_m": 55.4166666666667, "arclength_from": "End B",
        "unstretched_length_m": 2.2, "axial_stiffness_n": 545e6,
    }
    assert "tether" not in row


@pytest.mark.parametrize("old, new", [
    ("ReleaseStage: ~", "ReleaseStage: 1"),
    ("55.4166666666667", "110"),  # Lower line is 9 + 95 m.
    ("55.4166666666667", ".nan"),
    ("141.7065337", ".inf"),
    ("    - 141.7065337\n", ""),
    ("Stiffness: 545e3", "Stiffness: .nan"),
    ("Stiffness: 545e3", "Stiffness: 0"),
    ("UnstretchedLength: 2.2", "UnstretchedLength: 0"),
])
def test_invalid_lower_tether_is_refused(tmp_path, old, new):
    includes = shutil.copytree(SOURCE / "includes", tmp_path / "includes")
    path = includes / "11_links.yml"
    head, east = path.read_text(encoding="utf-8").split('10" tether East')
    assert old in east
    path.write_text(head + '10" tether East' + east.replace(old, new, 1), encoding="utf-8")
    with pytest.raises(ValueError):
        extract_row(tmp_path, '10" upper East', lower_line_name='10" lower East')


@pytest.mark.parametrize("end", ["End A", "End B"])
def test_catalogue_tether_cannot_extend_past_lower_line(tmp_path, end):
    directory = shutil.copytree(DATABASE_DIR, tmp_path / "catalogue")
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    lower = next(r for r in data["records"] if r["id"] == EAST)["lower_line"]
    lower["tether"].update(arclength_from=end, line_arclength_m=104)
    path.write_text(json.dumps(data), encoding="utf-8")
    load_flexible_rows(directory)
    lower["tether"]["line_arclength_m"] = 110
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="arclength"):
        load_flexible_rows(directory)


def test_steep_s_lower_line_has_no_tether():
    steep = ROOT / "docs/domains/orcaflex/examples/modular/A02/A02 Steep S"
    row = extract_row(steep, '10" upper East', lower_line_name='10" lower East')
    assert "tether" not in row["lower_line"]


def test_spot_values(rows):
    east, west = rows[EAST], rows[WEST]
    # Upper 5 + 118 + 12 m; lower 9 + 95 m (07_lines.yml).
    assert [s["length_m"] for s in east["sections"]] == [5.0, 118.0, 12.0]
    assert [s["length_m"] for s in east["lower_line"]["sections"]] == [9.0, 95.0]
    # East pair joins the buoy at (0, -2, 0.178) m; lower End B anchored at
    # (197.890852333367, 27.5483166172547, 0.1778), azimuth 10, declination 90.
    assert east["end_b"]["position_m"] == pytest.approx([0.0, -2.0, 0.178])
    lower = east["lower_line"]
    assert lower["end_a"]["position_on_buoy_m"] == pytest.approx([0.0, -2.0, 0.178])
    assert lower["end_b"]["position_m"] == [197.890852333367, 27.5483166172547, 0.1778]
    assert (lower["end_b"]["azimuth_deg"], lower["end_b"]["declination_deg"]) == (10.0, 90.0)
    # Arch 6D buoy: 99 te, 147 m^3 (08_buoys.yml).
    assert east["arch_buoy"]["buoy_mass_kg"] == 99000.0
    assert east["arch_buoy"]["buoy_volume_m3"] == 147.0
    assert west["lower_line"]["tether"]["link"] == '10" tether West'
    assert west["lower_line"]["tether"]["anchor_position_m"] == [141.011941, 20.72361869, 4.0]
    # West pair joins the buoy at (0, 2, 0.178) m in the buoy frame (07_lines.yml).
    assert west["end_b"]["position_m"] == pytest.approx([0.0, 2.0, 0.178])
    assert west["lower_line"]["end_a"]["position_on_buoy_m"] == pytest.approx([0.0, 2.0, 0.178])


def test_cases_carry_the_tether_to_the_bridge(rows):
    row = rows[EAST]
    waves = [{"name": "source", "height_m": 7.0, "period_s": 8.0}]
    cases = expand_cases([row], waves=waves, vessel_offsets_m=[0.0])
    assert cases[0]["geometry"]["configuration"] == "pliant_s"
    assert cases[0]["geometry"]["lower_line"]["tether"]["link"] == '10" tether East'
    assert cases[0]["geometry"]["lower_line"]["total_length_m"] == 104.0
    spec = to_modular_spec(cases[0])
    assert [link["name"] for link in spec["riser"]["links"]] == ['10" tether East']
