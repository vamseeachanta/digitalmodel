"""Detailed pliant-wave pair of the flexible riser catalogue (#7291).

Source: the converted public OrcaFlex example A01 Pliant wave riser held in
docs/domains/orcaflex/examples/modular/A01/A01 Pliant wave riser/includes/:
07_lines.yml (lines '10" Pliant Detailed Up', '10" Pliant Detailed Dn' and
'Tether Pliant Detailed'), 08_buoys.yml (6D spar buoy 'Clamp'),
05_line_types.yml ('10"Product', '10"P+SmallBuoys', '10"P+BigBuoys',
'Tether'), 06_vessels.yml ('FPSO').
"""

from __future__ import annotations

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
SOURCE = ROOT / "docs/domains/orcaflex/examples/modular/A01/A01 Pliant wave riser"
ROW = "orcina-a01-pliant-wave-detailed"


def _same(a, b):
    if isinstance(a, dict):
        return a.keys() == b.keys() and all(_same(a[k], b[k]) for k in a)
    if isinstance(a, list):
        return len(a) == len(b) and all(_same(x, y) for x, y in zip(a, b))
    if isinstance(a, float) or isinstance(b, float):
        return a == pytest.approx(b, rel=1e-12)
    return a == b


@pytest.fixture(scope="module")
def row():
    rows = [r for r in load_flexible_rows(DATABASE_DIR)
            if r["configuration"] == "pliant_wave_detailed"]
    assert [r["id"] for r in rows] == [ROW]
    return rows[0]


def test_row_equals_its_example_extraction(row):
    assert row["citation_id"] == "orcina-a01-pliant-wave-riser"
    expected = extract_row(ROOT / row["source_dir"], row["line_name"],
                           lower_line_name=row["lower_line"]["line_name"])
    for key, value in expected.items():
        got = row[key]
        if key == "seabed":
            got = {name: got[name] for name in value}
        assert _same(got, value), key


@pytest.mark.parametrize("name, old, new", [
    ("08_buoys.yml", "CylinderLength: 1", "CylinderLength: Yes"),
    ("08_buoys.yml", "Mass: 0.470203849", "Mass: .nan"),
    ("07_lines.yml", "- 9.7", "- 1:00"),
    ("07_lines.yml", "- 9.7", "- Yes"),
    ("07_lines.yml", "- 9.7", "- .nan"),
])
def test_invalid_detailed_numbers_are_refused(tmp_path, name, old, new):
    includes = shutil.copytree(SOURCE / "includes", tmp_path / "includes")
    path = includes / name
    text = path.read_text(encoding="utf-8")
    assert text.count(old) == 1
    path.write_text(text.replace(old, new), encoding="utf-8")
    with pytest.raises((TypeError, ValueError)):
        extract_row(tmp_path, '10" Pliant Detailed Up', lower_line_name='10" Pliant Detailed Dn')


TETHER_CD = "  Cd:\n  - 1.2\n  - ~\n  - 0.008\n  Cl: 0\n  NormalDragLiftDiameter: ~"
TETHER_CA = "  Ca:\n  - 1\n  - ~\n  - 0\n  Cm:\n  - ~\n  - ~\n  - ~\n  Cs: 0\n  Ce: 0\n  Cd:\n  - 1.2"
TETHER_EI = "  EI:\n  - 0\n  - ~\n  EA: 367.00000000000006e3"


def _tether_type(tmp_path, old, new):
    includes = shutil.copytree(SOURCE / "includes", tmp_path / "includes")
    path = includes / "05_line_types.yml"
    text = path.read_text(encoding="utf-8")
    assert text.count(old) == 1
    path.write_text(text.replace(old, new), encoding="utf-8")
    return extract_row(tmp_path, '10" Pliant Detailed Up',
                       lower_line_name='10" Pliant Detailed Dn')["tether_line"]["line_type"]


# A scalar or empty coefficient container was indexed as text: Cd: 1.2e0 read
# as 1.0 and Cd: "0.95" as 0.0 (second reader, round 2).
@pytest.mark.parametrize("old, new", [
    (TETHER_CD, TETHER_CD.replace("  Cd:\n  - 1.2\n  - ~\n  - 0.008", "  Cd: 1.2e0")),
    (TETHER_CD, TETHER_CD.replace("  Cd:\n  - 1.2\n  - ~\n  - 0.008", '  Cd: "0.95"')),
    (TETHER_CD, TETHER_CD.replace("  Cd:\n  - 1.2\n  - ~\n  - 0.008", "  Cd: 1.2")),
    (TETHER_CD, TETHER_CD.replace("  Cd:\n  - 1.2\n  - ~\n  - 0.008", "  Cd: []")),
    (TETHER_CD, TETHER_CD.replace("  Cd:\n  - 1.2\n  - ~\n  - 0.008", "  Cd: {a: 1.2}")),
    (TETHER_CA, TETHER_CA.replace("  Ca:\n  - 1\n  - ~\n  - 0", "  Ca: 1e0")),
    (TETHER_EI, TETHER_EI.replace("  EI:\n  - 0\n  - ~", '  EI: "0"')),
], ids=["cd-1.2e0", "cd-quoted", "cd-float", "cd-empty", "cd-mapping", "ca-1e0", "ei-quoted"])
def test_scalar_tether_coefficients_are_refused(tmp_path, old, new):
    with pytest.raises((TypeError, ValueError)):
        _tether_type(tmp_path, old, new)


def test_scientific_notation_inside_a_coefficient_sequence_is_read(tmp_path):
    got = _tether_type(tmp_path, TETHER_CD, TETHER_CD.replace(
        "  Cd:\n  - 1.2\n  - ~\n  - 0.008", "  Cd: [12e-1, ~, 0.008]"))
    assert got["normal_drag_coefficient"] == 1.2


def test_clamp_buoy_and_tether_line_are_read_from_the_example():
    got = extract_row(SOURCE, '10" Pliant Detailed Up',
                      lower_line_name='10" Pliant Detailed Dn')
    assert "arch_buoy" not in got and "tether" not in got
    clamp = got["clamp_buoy"]
    # 08_buoys.yml 'Clamp': spar buoy, 0.470203849 te, inertia 0.045954589,
    # 0.045954589, 0.013541871 te.m2, CoG (0.1, 0, 0), stack base (0, 0, -0.5),
    # at (116, 0, -87.4) m, attitude (0, -32, -179.9999999996948) deg.
    assert clamp["buoy"] == "Clamp"
    assert clamp["buoy_type"] == "spar"
    assert clamp["mass_kg"] == pytest.approx(470.203849)
    assert clamp["moments_of_inertia_kg_m2"] == pytest.approx(
        [45.954589, 45.954589, 13.541871])
    assert clamp["centre_of_mass_m"] == [0.1, 0.0, 0.0]
    assert clamp["stack_base_centre_m"] == [0.0, 0.0, -0.5]
    assert clamp["initial_position_m"] == [116.0, 0.0, -87.4]
    assert clamp["initial_attitude_deg"] == [0.0, -32.0, -179.9999999996948]
    # One cylinder: OD 0.48 m, ID 0, 1 m long; drag areas 0.3926 and
    # 1.233389276 m2, Cd 1.2 and 0.008, Ca 0.668987674 and 0.
    assert clamp["cylinders"] == [{
        "outer_diameter_m": 0.48, "inner_diameter_m": 0.0, "length_m": 1.0,
        "drag_area_m2": [0.3926, 1.233389276], "drag_coefficient": [1.2, 0.008],
        "added_mass_coefficient": [0.668987674, 0.0],
    }]
    tether = got["tether_line"]
    # 07_lines.yml 'Tether Pliant Detailed': Anchored (116, 0, 1) to Clamp
    # (0.2, 0, 0), one 9.7 m section of line type 'Tether' (05_line_types.yml:
    # OD 0.082 m, 0.036109 te/m, EA 367e3 kN, EI 0, Cd 1.2, Ca 1).
    assert tether["line_name"] == "Tether Pliant Detailed"
    assert tether["length_m"] == 9.7
    assert tether["end_a"] == {"position_m": [116.0, 0.0, 1.0]}
    assert tether["end_b"] == {"buoy": "Clamp", "position_on_buoy_m": [0.2, 0.0, 0.0]}
    assert tether["line_type"] == {
        "name": "Tether", "outer_diameter_m": 0.082,
        "mass_per_length_kg_m": pytest.approx(36.109),
        "axial_stiffness_n": pytest.approx(367e6),
        "bending_stiffness_nm2": 0.0, "normal_drag_coefficient": 1.2,
        "normal_added_mass_coefficient": 1.0,
    }


def test_spot_values(row):
    # Up: 97.5 + 65 + 10 + 3 m, End B at (0, 0, 0.5) m on 'Clamp';
    # Dn: 3 + 53 m from (0, 0, -0.5) m on 'Clamp' to Anchored (169, 0, 0.1963).
    assert [s["length_m"] for s in row["sections"]] == [97.5, 65.0, 10.0, 3.0]
    assert row["end_b"]["position_m"] == pytest.approx([0.0, 0.0, 0.5])
    lower = row["lower_line"]
    assert [s["length_m"] for s in lower["sections"]] == [3.0, 53.0]
    assert lower["end_a"]["buoy"] == "Clamp"
    assert lower["end_a"]["position_on_buoy_m"] == pytest.approx([0.0, 0.0, -0.5], abs=1e-12)
    assert lower["end_b"]["position_m"] == [169.0, 0.0, 0.1963]
    assert row["end_a"]["position_on_host_m"] == pytest.approx([33.0, -2.0, -7.5])
    assert row["water_depth_m"] == 100.0


def test_cases_carry_the_clamp_and_the_bridge_refuses(row):
    waves = [{"name": "source", "height_m": row["source_environment"]["wave"]["height_m"],
              "period_s": row["source_environment"]["wave"]["period_s"]}]
    (case,) = expand_cases([row], waves=waves, vessel_offsets_m=[0.0])
    geometry = case["geometry"]
    assert geometry["configuration"] == "pliant_wave_detailed"
    assert geometry["clamp_buoy"]["buoy"] == "Clamp"
    assert geometry["tether_line"]["length_m"] == 9.7
    assert geometry["lower_line"]["total_length_m"] == 56.0
    assert "arch_buoy" not in geometry
    with pytest.raises(ValueError, match="not established"):
        to_modular_spec(case)


def test_simple_row_no_longer_lists_the_detailed_variant_as_a_gap():
    (simple,) = [r for r in load_flexible_rows(DATABASE_DIR) if r["id"] == "orcina-a01-pliant-wave"]
    assert not any("detailed tether variant" in gap for gap in simple["gaps"])
