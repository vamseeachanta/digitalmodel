"""F07 suction anchor: spar-buoy row of the lift structure catalogue (#7305).

The row comes from the converted public OrcaFlex example F07 Suction anchor
lowering, held in docs/domains/orcaflex/examples/modular/F07/. Its buoy is a
stack of 31 cylinders, not a lumped buoy.
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest

from digitalmodel.marine_ops.installation import lift_structure_cases
from digitalmodel.marine_ops.installation.lift_structure_cases import (
    DATABASE_DIR,
    STANDARD_GRAVITY,
    added_mass_kg,
    drag_force_n,
    expand_cases,
    extract_row,
    load_lift_structures,
    submerged_weight_n,
)

ROOT = Path(__file__).resolve().parents[3]
F07 = "docs/domains/orcaflex/examples/modular/F07/F07 Suction anchor lowering"
RHO = 1025.0
# F07 includes/08_buoys.yml 'Suction anchor': top cap OD 5, ID 0, L 0.05;
# then OD 5, ID 4.9, L 0.95; then 29 cylinders OD 5, ID 4.9, L 1.
CAP = math.pi / 4 * 5.0**2 * 0.05
WALL = math.pi / 4 * (5.0**2 - 4.9**2) * (0.95 + 29 * 1.0)
VOLUME = CAP + WALL


@pytest.fixture(scope="module")
def anchor():
    rows = load_lift_structures(DATABASE_DIR)
    return next(row for row in rows if row["id"] == "orcina-f07-suction-anchor")


def test_row_equals_its_example_extraction(anchor):
    expected = extract_row(ROOT / F07, "Suction anchor")
    for key, value in expected.items():
        assert anchor[key] == value, key
    # Both directions: an optional source field held in the row must also come
    # out of the extraction, so a row cannot keep data the reader stopped reading.
    for key in ("cylinders", "child_buoys"):
        assert (key in anchor) == (key in expected), key


def test_spot_values_from_f07(anchor):
    assert anchor["structure"] == "suction_anchor"
    assert anchor["citation"]["catalogue_number"] == "F07"
    assert anchor["mass_kg"] == pytest.approx(190e3)
    assert anchor["height_m"] == pytest.approx(30.0)
    assert anchor["moments_of_inertia_kg_m2"] == pytest.approx([14.84375e6, 14.84375e6, 1.1875e6])
    assert anchor["centre_of_mass_m"] == [0.0, 0.0, 15.0]
    cylinders = anchor["cylinders"]
    assert len(cylinders) == 31
    assert cylinders[0] == {"outer_diameter_m": 5.0, "inner_diameter_m": 0.0, "length_m": 0.05,
                            "axial_drag_area_m2": 19.63, "drag_coefficient": [0.85, 0.85],
                            "added_mass_coefficient": [0.915, 0.0],
                            "slam_coefficient_entry": 5.15, "slam_coefficient_exit": 0.0}
    assert cylinders[1]["length_m"] == 0.95
    assert {c["inner_diameter_m"] for c in cylinders[1:]} == {4.9}
    assert anchor["water_depth_m"] > 0


def test_displaced_volume_is_the_cylinder_stack(anchor):
    assert anchor["displaced_volume_m3"] == pytest.approx(VOLUME, rel=1e-12)
    assert VOLUME == pytest.approx(24.2692, abs=1e-4)
    # Check of the volume basis, not a source value: 190 te over the annulus
    # volume gives about 7,829 kg/m3, the density of steel.
    assert 190e3 / VOLUME == pytest.approx(7829.0, abs=1.0)


def test_centre_of_volume_along_the_stack(anchor):
    # OrcaFlex lists spar cylinders top first: the 0.05 m cap (listed first)
    # spans z = 29.95 to 30.00, where the slings attach (z = 30) and the cap
    # child buoys sit (z = 29.975); the walls span z = 0 to 29.95 (#7514 read).
    z = (CAP * 29.975 + WALL * 29.95 / 2) / VOLUME
    assert z == pytest.approx(15.581786297956347, rel=1e-12)
    assert anchor["centre_of_volume_m"] == pytest.approx([0.0, 0.0, z], rel=1e-12)


def test_drag_lumped_from_the_cylinders(anchor):
    # Normal area OD x L summed (the buoy sets NormalDragAreaCalculatedFromGeometry);
    # axial area summed from CylinderAxialDragArea; Cd weighted by area.
    axial_area = 19.63 + 14.92 + 29 * 15.7
    assert anchor["drag_area_m2"] == pytest.approx([150.0, 150.0, axial_area])
    axial_cd = (0.85 * 19.63 + 0.008 * (14.92 + 29 * 15.7)) / axial_area
    assert anchor["drag_coefficient"] == pytest.approx([0.85, 0.85, axial_cd], rel=1e-12)
    assert drag_force_n(anchor, [0.0, 0.0, 1.0])[2] == pytest.approx(
        0.5 * RHO * (0.85 * 19.63 + 0.008 * (14.92 + 29 * 15.7)), rel=1e-12)


def test_submerged_weight_and_added_mass_status(anchor):
    assert submerged_weight_n(anchor) == pytest.approx(
        (190e3 - RHO * VOLUME) * STANDARD_GRAVITY, rel=1e-12)
    assert anchor["added_mass_coefficient"] is None
    assert added_mass_kg(anchor) is None
    assert any("added mass" in gap for gap in anchor["gaps"])
    assert any("trapped" in gap for gap in anchor["gaps"])


def test_suction_anchor_cases(anchor):
    cases = expand_cases([anchor], sea_states=[{"name": "source"}], lowering_depths_m=[0.0, 20.0])
    assert len(cases) == 2
    case = cases[0]
    assert case["hand_checks"]["added_mass_kg"].startswith("not established")
    assert case["hydrodynamics"]["added_mass_coefficient"].startswith("not established")
    assert len(case["hydrodynamics"]["cylinders"]) == 31
    assert case["hydrodynamics"]["slam_area_m2"].startswith("not established")


def test_child_buoys_from_f07(anchor):
    # F07 includes/08_buoys.yml: two lumped buoys connected to 'Suction anchor' at
    # (0, 0, 29.975) m, 0.05 m high, mass 0, volume 0, diagonal added mass.
    # 'Extra mass from trapped water': hydrodynamic mass (0, 0, 578.9) te, Ca (0, 0, 1),
    # fluid acceleration force coefficient (0, 0, 0).
    # 'Axial added mass when top cap hits sea surface': hydrodynamic mass
    # (0, 0, 72.41) te, Ca (0, 0, 1), fluid acceleration force coefficient (0, 0, 9.28).
    children = {c["name"]: c for c in anchor["child_buoys"]}
    assert list(children) == ["Extra mass from trapped water",
                              "Axial added mass when top cap hits sea surface"]
    trapped = children["Extra mass from trapped water"]
    cap = children["Axial added mass when top cap hits sea surface"]
    for child in (trapped, cap):
        assert child["position_on_parent_m"] == [0.0, 0.0, 29.975]
        assert child["height_m"] == 0.05
        assert child["mass_kg"] == 0.0
        assert child["volume_m3"] == 0.0
        assert child["added_mass_coefficient"] == [0.0, 0.0, 1.0]
        assert child["drag_area_m2"] == [0.0, 0.0, 0.0]
        assert child["slam_area_m2"] == 0.0
    assert trapped["hydrodynamic_mass_kg"] == pytest.approx([0.0, 0.0, 578_900.0])
    assert trapped["fluid_acceleration_force_coefficient"] == [0.0, 0.0, 0.0]
    assert cap["hydrodynamic_mass_kg"] == pytest.approx([0.0, 0.0, 72_410.0])
    assert cap["fluid_acceleration_force_coefficient"] == [0.0, 0.0, 9.28]
    # The vessel-mounted buoys (crane arm, deck cans) are not children of the anchor.
    assert not any(name.startswith(("Crane", "Deck")) for name in children)


def test_rows_without_children_carry_none():
    for row in load_lift_structures(DATABASE_DIR):
        if row["id"] != "orcina-f07-suction-anchor":
            assert "child_buoys" not in row, row["id"]


def test_cases_carry_the_child_buoys(anchor):
    case = expand_cases([anchor], sea_states=[{"name": "source"}], lowering_depths_m=[0.0])[0]
    names = [c["name"] for c in case["hydrodynamics"]["child_buoys"]]
    assert names == ["Extra mass from trapped water",
                     "Axial added mass when top cap hits sea surface"]


def test_child_buoys_sit_at_the_top_cap(anchor):
    # Both children are at z = 29.975 m, within the 30 m stack and its 0.05 m top cap.
    for child in anchor["child_buoys"]:
        z = child["position_on_parent_m"][2]
        assert anchor["height_m"] - 0.05 <= z <= anchor["height_m"]


def test_docstrings_state_that_the_children_are_read():
    # #7593 made extract_row read the F07 children; the module Limits list
    # must not say they are not read, and extract_row must name the key.
    module_doc = lift_structure_cases.__doc__
    assert "dry stack only" not in module_doc
    assert "are not read" not in module_doc
    assert "child_buoys" in extract_row.__doc__


def test_f07_assembly_includes_wet_child_mass(anchor):
    case = expand_cases([anchor], sea_states=[{"name": "source"}], lowering_depths_m=[29.975])[0]
    assert case["hand_checks"]["added_mass_kg"].startswith("not established")
    for depth, wet in [(29.975, 0.5), (30.0, 1.0)]:
        hydro = lift_structure_cases.assembly_lumped_hydrodynamics(
            ROOT / F07, "Suction anchor", parent_depth_m=depth)
        assert hydro["added_mass_kg"][2] == pytest.approx(wet * (578_900 + 72_410))
    doc = lift_structure_cases.__doc__
    assert "hand checks do not include the children" not in doc
    assert "hand checks leave them out" not in doc


def test_f07_cylinder_edits_are_local_to_one_case(anchor):
    first, second = expand_cases([anchor], sea_states=[{"name": "source"}],
                                 lowering_depths_m=[0, 20])
    first["hydrodynamics"]["cylinders"][0]["added_mass_coefficient"][0] = 1.5
    for source in (second["hydrodynamics"], anchor):
        assert source["cylinders"][0]["added_mass_coefficient"][0] == 0.915
