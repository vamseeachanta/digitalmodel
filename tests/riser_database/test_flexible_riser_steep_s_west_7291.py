"""Steep-S West pair of the A02 arch in the flexible riser catalogue (#7291).

Source: the converted public OrcaFlex example A02 Steep S held in
docs/domains/orcaflex/examples/modular/A02/A02 Steep S/includes/:
07_lines.yml (lines '10" upper West' and '10" lower West'), 08_buoys.yml
(6D buoy 'Arch'), 05_line_types.yml ('10"'), 06_vessels.yml ('FPSO').
"""

from __future__ import annotations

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

WEST = "orcina-a02-steep-s-west"
EAST = "orcina-a02-steep-s"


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
            if row["configuration"] == "steep_s"}


def test_both_arch_pairs_are_catalogued(rows):
    assert set(rows) == {EAST, WEST}
    assert rows[WEST]["citation_id"] == rows[EAST]["citation_id"] == "orcina-a02-steep-s"


def test_west_row_equals_its_example_extraction(rows):
    west = rows[WEST]
    expected = extract_row(ROOT / west["source_dir"], west["line_name"],
                           lower_line_name=west["lower_line"]["line_name"])
    for key, value in expected.items():
        got = west[key]
        if key == "seabed":
            got = {name: got[name] for name in value}
        assert _same(got, value), key


def test_west_spot_values(rows):
    west = rows[WEST]
    assert west["line_name"] == '10" upper West'
    assert west["lower_line"]["line_name"] == '10" lower West'
    # Same section lengths as the East pair: upper 5 + 118 + 12 m, lower 8 + 32 + 5 m.
    assert [s["length_m"] for s in west["sections"]] == [5.0, 118.0, 12.0]
    assert [s["length_m"] for s in west["lower_line"]["sections"]] == [8.0, 32.0, 5.0]
    # 07_lines.yml: End A on FPSO at (-0.939631527478909, -0.342366620686958, -7.5),
    # azimuth 190 deg, declination 170 deg.
    assert west["end_a"]["position_on_host_m"] == [
        -0.939631527478909, -0.342366620686958, -7.5]
    assert (west["end_a"]["azimuth_deg"], west["end_a"]["declination_deg"]) == (190.0, 170.0)
    # Upper End B on the buoy at (0, 2, 0.178); lower End A at (0, 2, 0.127):
    # the example joins the West pair at two points 0.051 m apart on the buoy.
    assert west["end_b"]["position_m"] == pytest.approx([0.0, 2.0, 0.178])
    lower = west["lower_line"]
    assert lower["end_a"]["position_on_buoy_m"] == pytest.approx([0.0, 2.0, 0.127])
    # Lower End B anchored at (139.5347293, 20.46314643, 5), azimuth 10, declination 170.
    assert lower["end_b"]["position_m"] == [139.5347293, 20.46314643, 5.0]
    assert (lower["end_b"]["azimuth_deg"], lower["end_b"]["declination_deg"]) == (10.0, 170.0)
    # One arch carries both pairs.
    assert west["arch_buoy"] == rows[EAST]["arch_buoy"]
    assert any("0.051 m" in gap for gap in west["gaps"])


def test_west_cases_and_bridge(rows):
    west = rows[WEST]
    waves = [{"name": "source", "height_m": 7.0, "period_s": 8.0}]
    cases = expand_cases([west], waves=waves, vessel_offsets_m=[-10.0, 0.0, 10.0])
    assert [c["case_id"] for c in cases] == [
        f"{WEST}_source_xm10", f"{WEST}_source_x0", f"{WEST}_source_x10"]
    assert cases[2]["geometry"]["lower_line"]["end_b"]["position_m"] == [
        139.5347293, 20.46314643, 5.0]
    assert cases[2]["geometry"]["lower_line"]["total_length_m"] == 45.0
    # A vessel offset moves the host only; the arch, its chain and the anchor stay.
    near, far = to_modular_spec(cases[0]), to_modular_spec(cases[2])
    assert near["riser"]["vessel"]["position"][0] == far["riser"]["vessel"]["position"][0] - 20.0
    assert near["riser"]["buoys"] == far["riser"]["buoys"]
    assert near["riser"]["lines"][1:] == far["riser"]["lines"][1:]
