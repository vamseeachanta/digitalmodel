"""Lazy-S row from the public OrcaFlex example A02 Lazy S simple (#7291).

Values are read from the converted copy in
docs/domains/orcaflex/examples/modular/A02/A02 Lazy S simple/includes/:
07_lines.yml (line '10" riser N'), 05_line_types.yml ('10"'), 08_buoys.yml
(6D buoy 'Arch'), 10_constraints.yml ('10" riser N clamp'), 03_environment.yml.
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
WAVES = [{"name": "source", "height_m": 7.0, "period_s": 12.0}]


@pytest.fixture(scope="module")
def lazy_s():
    rows = [row for row in load_flexible_rows(DATABASE_DIR) if row["configuration"] == "lazy_s"]
    assert len(rows) == 1
    return rows[0]


def test_lazy_s_row_equals_its_example_extraction(lazy_s):
    expected = extract_row(ROOT / lazy_s["source_dir"], lazy_s["line_name"])
    for key, value in expected.items():
        got = lazy_s[key]
        if key == "seabed":
            got = {name: got[name] for name in value}
        assert got == value, key


def test_lazy_s_spot_values(lazy_s):
    assert lazy_s["citation"]["catalogue_number"] == "A02"
    assert lazy_s["water_depth_m"] == 100.0
    # Sections 123 + 12 + 1 + 5 + 70 + 20 + 30 m.
    assert sum(s["length_m"] for s in lazy_s["sections"]) == 261.0
    assert lazy_s["end_b"]["position_m"] == [-203.5, 3.0, 0.1778]
    assert lazy_s["contents"]["density_kg_m3"] == pytest.approx(429.0)
    riser = lazy_s["line_types"]['10"']
    assert riser["mass_per_length_kg_m"] == pytest.approx(184.2262)
    # The example states no minimum bend radius or allowable tension.
    assert riser["minimum_bend_radius_m"] is None
    assert riser["allowable_tension_n"] is None
    arch = lazy_s["mid_water_arch"]
    assert arch["buoy"] == "Arch"
    assert arch["buoy_mass_kg"] == pytest.approx(102300.0)
    assert arch["buoy_volume_m3"] == 183.2
    assert arch["buoy_initial_position_m"] == [-102.0, 0.0, -44.0]
    assert arch["clamp"] == '10" riser N clamp'
    assert arch["clamp_position_on_buoy_m"] == [0.0, -3.0, 0.19]
    assert arch["clamp_arclengths_m"] == [135.0, 136.0]
    assert lazy_s["source_environment"]["wave"] == {
        "type": "dean_stream", "height_m": 7.0, "period_s": 12.0, "direction_deg": 315.0}


def test_lazy_s_cases_carry_the_arch_and_name_the_missing_criteria(lazy_s):
    cases = expand_cases([lazy_s], waves=WAVES, vessel_offsets_m=[-5.0, 0.0, 5.0])
    assert len(cases) == 3
    case = cases[1]
    assert case["geometry"]["mid_water_arch"]["clamp_arclengths_m"] == [135.0, 136.0]
    criteria = case["criteria"]['10"']
    assert criteria["minimum_bend_radius_m"].startswith("not established")
    assert criteria["allowable_tension_n"].startswith("not established")


def test_bridge_refuses_a_mid_water_arch_it_cannot_build(lazy_s):
    case = expand_cases([lazy_s], waves=WAVES, vessel_offsets_m=[0.0])[0]
    with pytest.raises(ValueError, match="mid-water arch"):
        to_modular_spec(case)
