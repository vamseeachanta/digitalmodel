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

import datetime
import math
import shutil

import numpy as np
import pytest
import yaml

from digitalmodel.riser_database import flexible_jumper_cases as jumpers
from digitalmodel.riser_database.flexible_jumper_cases import (
    DATABASE_DIR,
    ROOT,
    STANDARD_GRAVITY,
    can_net_buoyancy_n,
    extract_row,
    extract_tower,
    load_jumper_rows,
    tower_lines_submerged_weight_n,
)

A03 = ROOT / "docs/domains/orcaflex/examples/modular/A03/A03 Jumper to high tower"
G = STANDARD_GRAVITY
BAD_NUMBERS = [False, np.bool_(False), np.ma.masked, math.nan, math.inf, None,
               np.timedelta64(0, "s"), np.datetime64("2026-01-01"),
               datetime.timedelta(0), datetime.datetime(2026, 1, 1), 0j, "bad"]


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

    # A03 includes/07_lines.yml gives the support zero contents density.
    support_line = next(line for line in tower["lines"] if line["name"] == "Tower")
    assert support_line["contents_density_kg_m3"] == 0.0
    assert "zero contents density" in " ".join(tower_lines_submerged_weight_n.__doc__.split())
    support = w(1.34, 1.25, support_line["contents_density_kg_m3"])
    riser = w(0.30, 0.28, 860.0)
    assert support == pytest.approx(-8.37, abs=0.01)
    assert riser == pytest.approx(52.02, abs=0.01)
    expected = (support + 4 * riser) * 1270.0 * G
    total = tower_lines_submerged_weight_n(tower, water_density_kg_m3=np.int64(1025))
    assert total == pytest.approx(expected)
    assert total / 1e3 == pytest.approx(2487.3, abs=0.1)  # kN


@pytest.mark.parametrize("bad", BAD_NUMBERS + [True, -1], ids=repr)
def test_tower_weight_refuses_invalid_scalars(tower, bad):
    line = tower["lines"][0]
    with pytest.raises((TypeError, ValueError)):
        tower_lines_submerged_weight_n(tower, water_density_kg_m3=bad)
    for field in ("contents_density_kg_m3", "length_m"):
        with pytest.raises((TypeError, ValueError)):
            tower_lines_submerged_weight_n({"lines": [{**line, field: bad}]},
                                           water_density_kg_m3=1025)
    for field in ("outer_diameter_m", "inner_diameter_m", "material_density_kg_m3"):
        pipe = {**line["pipe"], field: bad}
        with pytest.raises((TypeError, ValueError)):
            tower_lines_submerged_weight_n({"lines": [dict(line, pipe=pipe)]},
                                           water_density_kg_m3=1025)


def test_tower_weight_requires_lines_and_contents_density(tower):
    with pytest.raises(ValueError, match="lines"):
        tower_lines_submerged_weight_n({"lines": []}, water_density_kg_m3=1025)
    lines = [line.copy() for line in tower["lines"]]
    for line in lines:
        line.pop("contents_density_kg_m3")
    with pytest.raises(KeyError, match="contents_density_kg_m3"):
        tower_lines_submerged_weight_n({"lines": lines}, water_density_kg_m3=1025)


def test_tower_weight_requires_positive_wall_thickness(tower):
    line = tower["lines"][0]
    pipe = dict(line["pipe"], inner_diameter_m=line["pipe"]["outer_diameter_m"])
    with pytest.raises(ValueError, match="inner diameter"):
        tower_lines_submerged_weight_n({"lines": [dict(line, pipe=pipe)]},
                                       water_density_kg_m3=1025)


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


def _alter_include(tmp_path, filename, key, name, change):
    folder = tmp_path / "includes"
    shutil.copytree(A03 / "includes", folder)
    path = folder / filename
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    change(next(row for row in data[key] if row["Name"] == name))
    path.write_text(yaml.safe_dump(data), encoding="utf-8")


@pytest.mark.parametrize("field", ["InitialAttitude", "MomentsOfInertia"])
@pytest.mark.parametrize("values", [[], [0, 0], [1, 2], [0, 0, 0, 0], [0, 0, False],
                                    [0, 0, None], [0, 0, math.nan], [[0], [0], [0]],
                                    "000", None], ids=repr)
def test_a03_requires_complete_buoy_axes(tmp_path, field, values):
    def alter(can):
        if values is None:
            can.pop(field)
        else:
            can[field] = values

    _alter_include(tmp_path, "08_buoys.yml", "6DBuoys", "Top Can", alter)
    error = KeyError if values is None else ValueError
    if field == "InitialAttitude":
        with pytest.raises(error, match=field):
            extract_row(tmp_path, "Product N In")
    with pytest.raises(error, match=field):
        extract_tower(tmp_path, "Top Can")


def test_tower_buoy_axis_domains(monkeypatch):
    # Inject scalars that cannot be represented faithfully in YAML.
    include = jumpers._include
    buoys = include(A03, "08_buoys.yml")
    can = buoys["6DBuoys"][0]
    monkeypatch.setattr(jumpers, "_include", lambda path, name:
                        buoys if name == "08_buoys.yml" else include(path, name))
    can["InitialAttitude"] = np.zeros(3, dtype=np.int32)
    can["MomentsOfInertia"] = np.array([0, 1, 2], dtype=np.int64)
    data = extract_tower(A03, "Top Can")
    assert data["can"]["moments_of_inertia_kg_m2"] == [0, 1000, 2000]
    for field, invalid in (("InitialAttitude", 1), ("MomentsOfInertia", -1)):
        valid = can[field]
        for bad in BAD_NUMBERS + [invalid]:
            can[field] = [0, bad, 0]
            with pytest.raises((ValueError, TypeError)):
                extract_tower(A03, "Top Can")
        can[field] = valid


@pytest.mark.parametrize("layer", ["Coating", "Lining"])
@pytest.mark.parametrize("thickness,error", [(0.01, ValueError), (False, TypeError)])
def test_tower_refuses_unmodelled_layers(tmp_path, layer, thickness, error):
    def add_layer(pipe):
        pipe[layer + "Thickness"] = thickness
        pipe[layer + "MaterialDensity"] = 1.5

    _alter_include(tmp_path, "05_line_types.yml", "LineTypes", "Support", add_layer)
    with pytest.raises(error, match=layer):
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
