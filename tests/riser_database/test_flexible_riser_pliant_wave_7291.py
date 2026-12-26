"""Pliant-wave row of the flexible riser catalogue, with its seabed tether (#7291).

Source: the converted public OrcaFlex example A01 Pliant wave riser held in
docs/domains/orcaflex/examples/modular/A01/A01 Pliant wave riser/includes/:
07_lines.yml (line '10" Pliant Simple', attachment 'Clamp Type' at 176 m
from End A), 11_links.yml (tether 'Tether Pliant Simple'), 01_general.yml
(ClumpTypes 'Clamp Type'), 05_line_types.yml ('10"Product',
'10"P+SmallBuoys', '10"P+BigBuoys'), 03_environment.yml.
"""

from __future__ import annotations

from pathlib import Path

import pytest
import yaml

from digitalmodel.riser_database.flexible_riser_cases import (
    DATABASE_DIR,
    expand_cases,
    extract_row,
    load_flexible_rows,
    to_modular_spec,
)

ROOT = Path(__file__).resolve().parents[2]
WAVES = [{"name": "source", "height_m": 6.0, "period_s": 7.0},
         {"name": "h8", "height_m": 8.0, "period_s": 9.0}]


@pytest.fixture(scope="module")
def pliant():
    rows = [row for row in load_flexible_rows(DATABASE_DIR)
            if row["configuration"] == "pliant_wave"]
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


def test_pliant_row_equals_its_example_extraction(pliant):
    expected = extract_row(ROOT / pliant["source_dir"], pliant["line_name"])
    assert "tether" in expected
    for key, value in expected.items():
        got = pliant[key]
        if key == "seabed":
            got = {name: got[name] for name in value}
        assert _same(got, value), key


def test_rows_without_a_link_carry_no_tether():
    for row in load_flexible_rows(DATABASE_DIR):
        if row["configuration"] != "pliant_wave":
            assert "tether" not in row


def test_pliant_spot_values(pliant):
    assert pliant["citation"]["catalogue_number"] == "A01"
    assert pliant["line_name"] == '10" Pliant Simple'
    assert pliant["water_depth_m"] == 100.0
    # Sections 97.5 + 65 + 10 + 3.5 + 3.5 + 53 m.
    assert sum(s["length_m"] for s in pliant["sections"]) == 232.5
    product = pliant["line_types"]['10"Product']
    # 05_line_types.yml: OD 0.3926 m, 0.22135 te/m, EA 650e3 kN, MinRadius 3.85 m.
    assert product["outer_diameter_m"] == 0.3926
    assert product["mass_per_length_kg_m"] == pytest.approx(221.35)
    assert product["axial_stiffness_n"] == pytest.approx(650.0e6)
    assert product["minimum_bend_radius_m"] == 3.85
    assert product["allowable_tension_n"] is None
    tether = pliant["tether"]
    # 11_links.yml: Anchored (-116, 0, 1) to the line at z 176 from End A,
    # unstretched length 9.9 m, stiffness 367e3 kN.
    assert tether["link"] == "Tether Pliant Simple"
    assert tether["link_type"] == "tether"
    assert tether["anchor_position_m"] == [-116.0, 0.0, 1.0]
    assert tether["line_arclength_m"] == pytest.approx(176.0)
    assert tether["unstretched_length_m"] == 9.9
    assert tether["axial_stiffness_n"] == pytest.approx(367.0e6)
    clamp = tether["clamp"]
    # 01_general.yml ClumpTypes 'Clamp Type': 0.470203849 te, 0.059898579 m3, 0.48 m.
    assert clamp["clump_type"] == "Clamp Type"
    assert clamp["mass_kg"] == pytest.approx(470.203849)
    assert clamp["volume_m3"] == 0.059898579
    assert clamp["height_m"] == 0.48
    assert clamp["arclength_m"] == 176.0


def test_pliant_cases_carry_the_tether_and_keep_its_anchor(pliant):
    cases = expand_cases([pliant], waves=WAVES, vessel_offsets_m=[-5.0, 0.0, 5.0])
    assert len(cases) == 6
    far = next(c for c in cases if c["case_id"] == "orcina-a01-pliant-wave_h8_x5")
    assert far["geometry"]["end_a"]["host_position_m"] == [5.0, -48.0, 0.0]
    # A vessel offset moves the host only; the seabed tether anchor stays.
    assert far["geometry"]["tether"]["anchor_position_m"] == [-116.0, 0.0, 1.0]
    assert far["criteria"]['10"Product']["allowable_tension_n"].startswith("not established")
    assert pliant["end_a"]["host_position_m"] == [0.0, -48.0, 0.0]


def test_bridge_builds_the_tether_and_clamp(pliant, tmp_path):
    from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    case = expand_cases([pliant], waves=WAVES[:1], vessel_offsets_m=[0.0])[0]
    spec = ProjectInputSpec.model_validate(to_modular_spec(case))
    riser = spec.riser
    assert riser.lines[0].configuration.value == "pliant_wave"
    assert riser.lines[0].get_total_length() == pytest.approx(232.5)
    (link,) = riser.links
    assert link.link_type.value == "tether"
    assert link.unstretched_length == 9.9
    assert link.stiffness == pytest.approx(367.0e3)  # kN
    anchored, on_line = link.connections
    assert (anchored.object_name, anchored.x, anchored.y, anchored.z) == ("Anchored", -116.0, 0.0, 1.0)
    assert anchored.z_relative_to is None
    assert on_line.object_name == riser.lines[0].name
    assert (on_line.z, on_line.z_relative_to) == (pytest.approx(176.0), "End A")
    (clump,) = riser.clump_types
    assert clump.mass == pytest.approx(0.470203849)  # te
    assert clump.volume == 0.059898579
    assert clump.height == 0.48
    attach = riser.lines[0].clump_attachments
    assert (attach.start_arc_length, attach.end_arc_length) == (176.0, 176.0)

    out = tmp_path / case["case_id"]
    ModularModelGenerator.from_spec(spec).generate(out)
    lines = yaml.safe_load((out / "includes" / "07_riser_lines.yml").read_text())
    (line,) = lines["Lines"]
    key = "AttachmentType, Attachmentx, Attachmenty, Attachmentz, AttachmentzRelativeTo"
    assert [row[3] for row in line[key]] == [176.0]
    built = "\n".join(p.read_text() for p in (out / "includes").glob("*.yml"))
    assert "Tether Pliant Simple" in built
