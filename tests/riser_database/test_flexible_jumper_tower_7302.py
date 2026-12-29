"""Riser tower and top can below the flexible jumpers (#7302).

Source: the public OrcaFlex example A03 "Jumper to high tower", converted copy
in docs/domains/orcaflex/examples/modular/A03/A03 Jumper to high tower/
includes/: 08_buoys.yml 6D buoy 'Top Can' (spar buoy, mass 350 te, five
cylinders of OD 10 m and length 8 m), 07_lines.yml lines 'Tower' and
'Product Riser1' to 'Product Riser4' (End A on 'Top Can', End B anchored,
length 1270 m), 05_line_types.yml 'Support' (OD 1.34 m, ID 1.25 m) and
'Production Riser' (OD 0.3 m, ID 0.28 m), homogeneous pipe of material
density 7.85 te/m3, and 03_environment.yml water density 1.025 te/m3.
"""

from __future__ import annotations

import math
import shutil

import pytest
import yaml

from digitalmodel.riser_database.flexible_jumper_cases import (
    DATABASE_DIR,
    ROOT,
    STANDARD_GRAVITY,
    can_net_buoyancy_n,
    extract_tower,
    load_jumper_rows,
    tower_lines_submerged_weight_n,
)

A03 = ROOT / "docs/domains/orcaflex/examples/modular/A03/A03 Jumper to high tower"
G = STANDARD_GRAVITY


@pytest.fixture(scope="module")
def tower():
    return extract_tower(A03, "Top Can")


def test_can_spar_buoy_data_in_si(tower):
    can = tower["can"]
    assert can["buoy_type"] == "spar_buoy"
    assert can["mass_kg"] == pytest.approx(350_000.0)
    assert can["moments_of_inertia_kg_m2"] == pytest.approx([62.025e6, 62.025e6, 4.05e6])
    assert can["centre_of_mass_m"] == pytest.approx([-0.5, 0.0, 5.0])
    assert can["stack_base_centre_m"] == pytest.approx([0.0, 0.0, -20.0])
    assert can["initial_position_m"] == pytest.approx(
        [288.819479118465, 0.0159878659499251, -61.262885511286])
    assert len(can["cylinders"]) == 5
    top = can["cylinders"][0]
    assert top["outer_diameter_m"] == 10.0 and top["length_m"] == 8.0
    assert top["drag_area_m2"] == {"normal": 48.0, "axial": 14.0}
    assert top["drag_coefficient"] == {"normal": 0.8, "axial": 0.85}
    assert top["added_mass_coefficient"] == {"normal": 1.0, "axial": 0.06}
    assert [c["drag_area_m2"]["axial"] for c in can["cylinders"]] == [14, 0, 0, 0, 14]


def test_tower_lines_hang_from_the_can_stack_base(tower):
    lines = {line["name"]: line for line in tower["lines"]}
    assert sorted(lines) == ["Product Riser1", "Product Riser2", "Product Riser3",
                             "Product Riser4", "Tower"]
    support = lines["Tower"]
    assert support["line_type"] == "Support"
    assert support["pipe"] == {"outer_diameter_m": 1.34, "inner_diameter_m": 1.25,
                               "material_density_kg_m3": 7850.0,
                               "youngs_modulus_pa": 212e9}
    assert support["length_m"] == 1270.0
    assert support["contents_density_kg_m3"] == 0.0
    assert support["position_on_can_m"] == [0.0, 0.0, -20.0]
    assert support["anchor_position_m"] == [220.0, 0.0, 0.67]
    assert lines["Product Riser1"]["contents_density_kg_m3"] == pytest.approx(860.0)


def test_can_net_buoyancy_hand_check(tower):
    # Fully submerged: V = 5 * pi/4 * 10^2 * 8 = 3141.593 m3 (base at
    # z = -81.263 m, stack length 40 m, either stacking direction).
    volume = 5 * math.pi / 4 * 10.0 ** 2 * 8.0
    assert volume == pytest.approx(3141.593, abs=1e-3)
    expected = (1025.0 * volume - 350_000.0) * G
    assert can_net_buoyancy_n(tower, water_density_kg_m3=1025.0) == pytest.approx(expected)
    assert expected / 1e3 == pytest.approx(28_146.4, abs=0.1)  # kN


def test_tower_lines_submerged_weight_hand_check(tower):
    def w(od, id_, rho_c):  # kg/m in water, homogeneous steel pipe
        steel = 7850.0 * math.pi / 4 * (od ** 2 - id_ ** 2)
        return steel - 1025.0 * math.pi / 4 * od ** 2 + rho_c * math.pi / 4 * id_ ** 2

    support = w(1.34, 1.25, 0.0)
    riser = w(0.30, 0.28, 860.0)
    assert support == pytest.approx(-8.37, abs=0.01)  # air-filled support is buoyant
    assert riser == pytest.approx(52.02, abs=0.01)
    expected = (support + 4 * riser) * 1270.0 * G
    total = tower_lines_submerged_weight_n(tower, water_density_kg_m3=1025.0)
    assert total == pytest.approx(expected)
    assert total / 1e3 == pytest.approx(2487.3, abs=0.1)  # kN


def test_catalogue_rows_name_the_extracted_can():
    for row in load_jumper_rows(DATABASE_DIR):
        tower = extract_tower(ROOT / row["source_dir"], row["end_b"]["buoy_name"])
        assert tower["can"]["initial_position_m"] == row["end_b"]["buoy_initial_position_m"]


def test_refuses_a_buoy_that_is_not_a_spar_buoy(tmp_path):
    copy = tmp_path / "A03"
    shutil.copytree(A03, copy)
    path = copy / "includes" / "08_buoys.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    data["6DBuoys"][0]["BuoyType"] = "Lumped buoy"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="spar buoy"):
        extract_tower(copy, "Top Can")


@pytest.mark.parametrize("field", ["bore", "length"])
def test_tower_weight_requires_physical_pipe(tower, field):
    from copy import deepcopy

    model = deepcopy(tower)
    line = model["lines"][0]
    if field == "bore":
        line["pipe"].update(outer_diameter_m=.25, inner_diameter_m=.30)
    else:
        line["length_m"] = 0
    with pytest.raises(ValueError):
        tower_lines_submerged_weight_n(model, water_density_kg_m3=1025)


@pytest.mark.parametrize("check", [can_net_buoyancy_n, tower_lines_submerged_weight_n])
def test_water_density_is_numeric(tower, check):
    with pytest.raises((TypeError, ValueError), match="water density"):
        check(tower, water_density_kg_m3=True)


def _alter_include(tmp_path, filename, key, name, change):
    folder = tmp_path / "includes"
    shutil.copytree(A03 / "includes", folder)
    path = folder / filename
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    change(next(row for row in data[key] if row["Name"] == name))
    path.write_text(yaml.safe_dump(data), encoding="utf-8")


@pytest.mark.parametrize("layer", ["Coating", "Lining"])
def test_tower_refuses_unmodelled_layers(tmp_path, layer):
    def add_layer(pipe):
        pipe[layer + "Thickness"] = 0.01
        pipe[layer + "MaterialDensity"] = 1.5

    _alter_include(tmp_path, "05_line_types.yml", "LineTypes", "Support", add_layer)
    with pytest.raises(ValueError, match=layer):
        extract_tower(tmp_path, "Top Can")


@pytest.mark.parametrize("end,name", [(1, None), (0, " ")])
def test_tower_refuses_missing_connection_before_filtering(tmp_path, end, name):
    def remove_name(line):
        key = next(k for k in line if k.startswith("Connection,"))
        line[key][end][0] = name

    _alter_include(tmp_path, "07_lines.yml", "Lines", "Product Riser4", remove_name)
    with pytest.raises(ValueError, match="connection"):
        extract_tower(tmp_path, "Top Can")


@pytest.mark.parametrize("field,value", [(None, None), ("CylinderLength", 0),
                                         ("CylinderOuterDiameter", math.nan)])
def test_tower_refuses_incomplete_can(tmp_path, field, value):
    def invalidate(can):
        if field is None:
            can["Cylinders"] = []
        else:
            can["Cylinders"][2][field] = value

    _alter_include(tmp_path, "08_buoys.yml", "6DBuoys", "Top Can", invalidate)
    with pytest.raises(ValueError, match="cylinder"):
        extract_tower(tmp_path, "Top Can")


@pytest.mark.parametrize("stack", [[], [{"length_m": 0, "outer_diameter_m": 10}],
                                   [{"length_m": 8, "outer_diameter_m": math.inf}]])
def test_buoyancy_rechecks_supplied_stack(tower, stack):
    can = dict(tower["can"], cylinders=stack)
    with pytest.raises(ValueError, match="cylinder"):
        can_net_buoyancy_n({"can": can}, water_density_kg_m3=1025)
