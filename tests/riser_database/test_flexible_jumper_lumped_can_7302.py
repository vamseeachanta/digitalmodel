"""Tower can as a stated lumped-buoy equivalent end (#7302).

Source: the public OrcaFlex example A03 "Jumper to high tower", converted copy
in docs/domains/orcaflex/examples/modular/A03/A03 Jumper to high tower/
includes/: 08_buoys.yml 'Top Can' (spar buoy, mass 350 te, moments of inertia
62.025e3, 62.025e3 and 4050 te.m2, centre of mass (-0.5, 0, 5) m, stack base
(0, 0, -20) m, five cylinders OD 10 m and length 8 m, normal drag area 48 m2
each, axial drag area 14 m2 on the end cylinders, Cd 0.8 normal and 0.85
axial, Ca 1 normal and 0.06 axial), 07_lines.yml 'Tower' (Support, 1270 m,
target segment 10 m) and 'Product Riser1' to 'Product Riser4' (Production
Riser, 1270 m, target segment 5 m), End A on the can, End B anchored, end
stiffness Infinity; 05_line_types.yml homogeneous pipes, E 212e6 kPa, Poisson
ratio 0.293, Cdn 'Generic Drag' (first value 1.2), Can 1, Cdz 0.008.
"""

from __future__ import annotations

import math

import pytest
import yaml

from digitalmodel.riser_database.flexible_jumper_cases import (
    DATABASE_DIR,
    ROOT,
    expand_cases,
    extract_tower,
    load_jumper_rows,
    lumped_can_equivalent,
    to_modular_spec,
)

A03 = ROOT / "docs/domains/orcaflex/examples/modular/A03/A03 Jumper to high tower"


@pytest.fixture(scope="module")
def tower():
    return extract_tower(A03, "Top Can")


@pytest.fixture(scope="module")
def case():
    rows = load_jumper_rows(DATABASE_DIR)
    return expand_cases(rows, sea_states=[{"name": "source"}], vessel_offsets_m=[0.0])[0]


def _spec(case, tower):
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    return ProjectInputSpec.model_validate(to_modular_spec(case, tower=tower))


def test_tower_lines_carry_their_line_type_and_end_data(tower):
    support = next(line for line in tower["lines"] if line["name"] == "Tower")
    assert support["poisson_ratio"] == 0.293
    assert support["normal_drag_coefficient"] == 1.2
    assert support["axial_drag_coefficient"] == 0.008
    assert support["normal_added_mass_coefficient"] == 1.0
    assert support["seabed_lateral_friction"] == 0.5
    assert support["target_segment_length_m"] == 10.0
    assert support["include_torsion"] is True
    assert support["end_a"] == {"azimuth_deg": 0.0, "declination_deg": 180.0, "fixity": "fixed",
                                "twisting_stiffness": math.inf}
    assert support["end_b"] == {"azimuth_deg": 0.0, "declination_deg": 180.0, "fixity": "fixed",
                                "twisting_stiffness": math.inf}


def test_lumped_equivalent_hand_check(tower):
    lumped = lumped_can_equivalent(tower)
    volume = 5 * math.pi / 4 * 10.0 ** 2 * 8.0  # 3141.593 m3
    assert lumped["volume_m3"] == pytest.approx(volume)
    assert lumped["height_m"] == 40.0
    # Stack from the base at z = -20 m upwards: equal cylinders centre at 0.
    assert lumped["centre_of_volume_m"] == pytest.approx([0.0, 0.0, 0.0])
    assert lumped["mass_kg"] == 350_000.0
    assert lumped["centre_of_mass_m"] == [-0.5, 0.0, 5.0]
    # Sum of areas; Cd keeps sum(Cd * A): 5 x 48 = 240 m2 normal, 2 x 14 = 28 m2 axial.
    assert lumped["drag_area_m2"] == pytest.approx([240.0, 240.0, 28.0])
    assert lumped["drag_coefficient"] == pytest.approx([0.8, 0.8, 0.85])
    # Volume-weighted Ca: equal cylinders keep 1, 1 and 0.06.
    assert lumped["added_mass_coefficient"] == pytest.approx([1.0, 1.0, 0.06])


def test_unequal_cylinders_weight_by_volume_and_drag(tower):
    import copy

    t = copy.deepcopy(tower)
    t["can"]["cylinders"][0]["outer_diameter_m"] = 20.0  # V0 = 4 x 628.319 m3
    t["can"]["cylinders"][0]["added_mass_coefficient"]["normal"] = 2.0
    t["can"]["cylinders"][0]["drag_coefficient"]["normal"] = 1.6
    lumped = lumped_can_equivalent(t)
    v = math.pi / 4 * 100 * 8
    vols = [4 * v, v, v, v, v]
    # Cylinder 1 is at the top (OrcaFlex numbers the cylinders backwards along
    # the axis): (4 x 16 + 8 + 0 - 8 - 16) / 8 = +6 m (#8207 after-merge read).
    centres = [16.0, 8.0, 0.0, -8.0, -16.0]
    assert lumped["centre_of_volume_m"][2] == pytest.approx(
        sum(a * b for a, b in zip(vols, centres)) / sum(vols))
    assert lumped["centre_of_volume_m"][2] == pytest.approx(6.0)
    assert lumped["added_mass_coefficient"][0] == pytest.approx((2.0 * 4 * v + 4 * v) / (8 * v))
    assert lumped["drag_coefficient"][0] == pytest.approx((1.6 * 48 + 0.8 * 192) / 240)


def test_spec_with_tower_validates_and_ends_on_the_can(case, tower):
    spec = _spec(case, tower)
    (buoy,) = spec.riser.buoys
    assert buoy.name == "Top Can"
    assert buoy.connection == "Free"
    assert buoy.position == pytest.approx([288.819479118465, 0.0159878659499251,
                                           -61.262885511286])
    assert buoy.mass == pytest.approx(350.0)  # te
    assert buoy.moments_of_inertia == pytest.approx([62.025e3, 62.025e3, 4050.0])
    assert buoy.volume == pytest.approx(3141.593, abs=1e-3)
    assert buoy.height == 40.0
    assert buoy.drag_area == pytest.approx([240.0, 240.0, 28.0])
    names = [line.name for line in spec.riser.lines]
    assert names == ["Flexible jumper", "Tower", "Product Riser1", "Product Riser2",
                     "Product Riser3", "Product Riser4"]
    jumper = spec.riser.lines[0]
    assert jumper.end_b.type.value == "buoy" and jumper.end_b.name == "Top Can"
    assert jumper.end_b.position == pytest.approx([-5.0, 2.80031261898868, 20.4997919678959])
    tower_line = spec.riser.lines[1]
    assert tower_line.end_a.type.value == "buoy"
    assert tower_line.end_a.position == [0.0, 0.0, -20.0]
    assert tower_line.end_b.type.value == "anchor"
    assert tower_line.end_b.position == [220.0, 0.0, 0.67]
    assert math.isinf(tower_line.end_a.bending_stiffness)
    assert tower_line.get_total_length() == 1270.0


def test_homogeneous_pipe_stiffness_in_kn(case, tower):
    spec = _spec(case, tower)
    support = next(t for t in spec.riser.line_types if t.description == "Support")
    e = 212e6  # kPa
    od, id_ = 1.34, 1.25
    area = math.pi / 4 * (od ** 2 - id_ ** 2)
    inertia = math.pi / 64 * (od ** 4 - id_ ** 4)
    assert support.mass_per_length == pytest.approx(7.85 * area)  # te/m
    assert support.axial_stiffness == pytest.approx(e * area)
    assert support.bending_stiffness == pytest.approx(e * inertia)
    assert support.torsional_stiffness == pytest.approx(e / (2 * 1.293) * 2 * inertia)
    assert support.poisson_ratio == 0.293
    assert support.drag_coefficient == 1.2
    assert support.axial_drag_coefficient == 0.008


def test_refuses_a_tower_that_is_not_the_case_can(case, tower):
    import copy

    t = copy.deepcopy(tower)
    t["can"]["name"] = "Other Can"
    with pytest.raises(ValueError, match="Top Can"):
        to_modular_spec(case, tower=t)


def test_generated_model_writes_a_lumped_buoy_and_anchored_tower(case, tower, tmp_path):
    from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator

    out = tmp_path / "jumper_tower"
    ModularModelGenerator.from_spec(_spec(case, tower)).generate(out)
    docs = [yaml.safe_load(p.read_text()) for p in (out / "includes").glob("*.yml")]
    buoys = next(d["6DBuoys"] for d in docs if isinstance(d, dict) and "6DBuoys" in d)
    (can,) = buoys
    assert can["BuoyType"] == "Lumped buoy"
    assert can["Mass"] == pytest.approx(350.0)
    lines = next(d["Lines"] for d in docs if isinstance(d, dict) and "Lines" in d)
    conn = {line["Name"]: next(v for k, v in line.items() if k.startswith("Connection, "))
            for line in lines}
    assert conn["Flexible jumper"][1][0] == "Top Can"
    assert conn["Tower"][0][0] == "Top Can"
    assert conn["Tower"][1][0] == "Anchored"
