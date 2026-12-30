"""Fully submerged added mass, drag and slam sums of the F01 Manifold block lumped parts (#7305).

The comparator is a hand sum of the example's own inputs
(``docs/domains/orcaflex/examples/modular/F01/F01 Manifold block/includes/08_buoys.yml``),
written out here without importing the code under test. Every lumped part has
attitude (0, 0, 0), so its local axes are the Main Buoy axes, and the 57
lumped children use ``~`` for displaced mass on each axis, volume x
water density (``docs/domains/orcaflex/reference/6d-buoys-lumped-properties.md``,
"Fluid inertia properties"). Water density 1.025 te/m3 (``03_environment.yml``).

- 32 mud-mat buoys: V 0.065625 m3, z drag area 1.3125 m2 with Cd 1.14,
  z added-mass coefficient 29.21681168, slam area 1.3125 m2, entry 5, exit 2.5;
- 24 roof buoys: the same, with V 0.013125 m3;
- Block B: V 8 m3, drag area 4 m2 on x and y with Cd 1.15, Ca 0.68 on each axis;
- Main Buoy has explicit zero reference masses, zero volume, drag and slam.
"""

from __future__ import annotations

from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    assembly_drag_moment_nm,
    assembly_lumped_hydrodynamics,
    assembly_rotating_drag,
)

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
RHO = 1025.0

MUDMAT_ROOF_VOLUME = 32 * 0.065625 + 24 * 0.013125
HAND_ADDED_MASS_KG = [
    0.68 * RHO * 8.0,
    0.68 * RHO * 8.0,
    29.21681168 * RHO * MUDMAT_ROOF_VOLUME + 0.68 * RHO * 8.0,
]
HAND_CDA_M2 = [4.0 * 1.15, 4.0 * 1.15, 56 * 1.3125 * 1.14]
HAND_SLAM_AREA_M2 = 56 * 1.3125


@pytest.fixture(scope="module")
def hydro():
    return assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")


def test_added_mass_equals_hand_sum(hydro):
    assert hydro["added_mass_kg"] == pytest.approx(HAND_ADDED_MASS_KG, rel=1e-12)
    # 0.68 x 1025 x 8 = 5576 kg on x and y; z adds 29.21681168 x 1025 x 2.415 m3.
    assert hydro["added_mass_kg"][0] == pytest.approx(5576.0, rel=1e-12)
    assert hydro["added_mass_kg"][2] == pytest.approx(77_898.6, abs=0.05)


def test_drag_area_coefficient_equals_hand_sum(hydro):
    assert hydro["drag_cd_area_m2"] == pytest.approx(HAND_CDA_M2, rel=1e-12)
    assert hydro["drag_cd_area_m2"][2] == pytest.approx(83.79, rel=1e-12)


def test_slam_sums_equal_hand_sum(hydro):
    assert hydro["slam_area_m2"] == pytest.approx(HAND_SLAM_AREA_M2, rel=1e-12)
    assert hydro["slam_entry_cs_area_m2"] == pytest.approx(5.0 * HAND_SLAM_AREA_M2, rel=1e-12)
    assert hydro["slam_exit_cs_area_m2"] == pytest.approx(2.5 * HAND_SLAM_AREA_M2, rel=1e-12)


def test_spar_parts_are_excluded_and_named(hydro):
    assert hydro["lumped_part_count"] == 58
    assert hydro["excluded_spar_parts"] == ["Processor", "Block A"]
    assert any("spar" in gap for gap in hydro["not_established"])
    assert any("proportion wet" in gap for gap in hydro["not_established"])


def test_turned_lumped_part_is_read_with_drag_turned(tmp_path):
    import shutil

    copy = tmp_path / "manifold"
    shutil.copytree(MANIFOLD, copy)
    path = copy / "includes" / "08_buoys.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    part = next(b for b in data["6DBuoys"] if b["Name"] == "Block B")
    part["InitialAttitude"] = [0, 0, 30]
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    turned = assembly_lumped_hydrodynamics(copy, "Main Buoy")
    # Block B has equal Ca on every axis, so its added mass is isotropic and
    # a turn leaves the sums unchanged. Its drag areas are equal on x and y,
    # so a turn about z leaves the drag sums unchanged too (R D R^T, #7305).
    assert turned["turned_lumped_parts"] == ["Block B"]
    assert turned["added_mass_kg"] == pytest.approx(HAND_ADDED_MASS_KG, rel=1e-12)
    assert turned["drag_cd_area_m2"] == pytest.approx([4.6, 4.6, 56 * 1.3125 * 1.14], rel=1e-12)


def test_unknown_parent_is_refused():
    with pytest.raises(ValueError, match="no buoy named"):
        assembly_lumped_hydrodynamics(MANIFOLD, "No Such Buoy")


@pytest.fixture
def manifold_inputs(monkeypatch):
    from digitalmodel.marine_ops.installation import lift_structure_cases as cases

    inputs = {name: cases._include(MANIFOLD, name)
              for name in ("01_general.yml", "03_environment.yml", "08_buoys.yml")}
    monkeypatch.setattr(cases, "_include", lambda source, name: inputs[name])
    return inputs["03_environment.yml"]["Environment"], inputs["08_buoys.yml"]["6DBuoys"]


def test_duplicate_block_is_not_summed_twice(manifold_inputs):
    _, buoys = manifold_inputs
    buoys.append(next(b for b in buoys if b["Name"] == "Block B"))
    with pytest.raises(ValueError, match="unique"):
        assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")


@pytest.mark.parametrize("density", [0, -1, float("nan"), True])
def test_invalid_density(manifold_inputs, density):
    env, _ = manifold_inputs
    env["Density"] = density
    with pytest.raises((TypeError, ValueError)):
        assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")


@pytest.mark.parametrize("key, value", [
    ("Volume", -8), ("Volume", False), ("DragArea", [-1, 2, 3]),
    ("HydrodynamicMass", [True, None, 0]), ("AddedMassCoefficient", [0, 0, float("inf")]),
    ("DragForceCoefficient", [0, True, 0]), ("LumpedBuoySlamArea", -1),
    ("InitialAttitude", []), ("DragArea", "123"), ("HydrodynamicMass", []),
    ("HydrodynamicMass", [1, 2, 3, 4]), ("CentreOfVolume", [0, 0, 0, 0]),
    ("LumpedBuoySlamForceDataEntry", True), ("LumpedBuoySlamForceDataExit", float("nan")),
])
def test_invalid_lumped_inputs(manifold_inputs, key, value):
    _, buoys = manifold_inputs
    name = "MudMat Port 1" if key.startswith("LumpedBuoySlam") else "Block B"
    next(b for b in buoys if b["Name"] == name)[key] = value
    with pytest.raises((TypeError, ValueError)):
        assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")


def test_native_reference_masses():
    buoys = yaml.safe_load((MANIFOLD / "includes/08_buoys.yml").read_text())["6DBuoys"]
    lumped = {b["Name"]: b["HydrodynamicMass"] for b in buoys if b["BuoyType"] == "Lumped buoy"}
    assert lumped.pop("Main Buoy") == [0, 0, 0]
    assert len(lumped) == 57
    assert all(mass == [None] * 3 for mass in lumped.values())


def test_child_attitude_cannot_default_to_zero(manifold_inputs):
    _, buoys = manifold_inputs
    block = next(b for b in buoys if b["Name"] == "Block B")
    block["AddedMassCoefficient"] = [0.2, 0.5, 1.1]
    del block["InitialAttitude"]
    with pytest.raises(ValueError, match="Block B.*InitialAttitude"):
        assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")


@pytest.mark.parametrize("key", ["DragAreaMoment", "DragMomentCoefficient"])
def test_rotational_drag_needs_both_vectors(manifold_inputs, key):
    _, buoys = manifold_inputs
    block = next(b for b in buoys if b["Name"] == "Block B")
    buoys[:] = [b for b in buoys if b["Name"] in ("Main Buoy", "Block B")]
    block.update(InitialAttitude=[0, 0, 90], DragAreaMoment=[1, 1.5, 2.5],
                 DragMomentCoefficient=[2, 2, 2])
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=-1)
    result = assembly_rotating_drag(hydro, fluid_velocity_m_s=[0, 0, 0],
                                    angular_velocity_rad_s=[0.2, 0, 0])
    # Half wet, local y aligned with negative parent x.
    assert result["part_moment_nm"][0] == pytest.approx(-0.25 * RHO * 3 * 0.2**2)
    assert result["moment_nm"][0] == pytest.approx(-538.220699)
    del block[key]
    with pytest.raises(ValueError, match=key):
        assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")


@pytest.mark.parametrize("fields", [{}, {"Height": None}, {"Height": float("nan")}])
def test_full_submergence_needs_no_height(manifold_inputs, fields):
    _, buoys = manifold_inputs
    block = next(b for b in buoys if b["Name"] == "Block B")
    del block["Height"]
    block.update(fields)
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    # Block B alone carries x drag, 2357.5 N at (1.7, -1.8, -1) m.
    assert assembly_drag_moment_nm(hydro, [1, 0, 0]) == pytest.approx([0, -2357.5, 4243.5])


@pytest.mark.parametrize("depth, wet, z", [
    (None, 1.0, -1.0), (-4.0, 0.0, -3.0), (-1.0, 0.5, -2.0), (1.0, 1.0, -1.0),
])
def test_f01_block_b_load_point_and_moment(depth, wet, z):
    # Read the original assembly. Block B is 4 m tall, centred at z = -1 m.
    # At half immersion its wetted half is centred one metre lower.
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=depth)
    assert hydro["lumped_part_count"] == 58
    block = next(p for p in hydro["lumped_drag_parts"] if p["name"] == "Block B")
    assert block["proportion_wet"] == pytest.approx(wet, abs=1e-12)
    assert block["load_point_m"] == pytest.approx([1.7, -1.8, z], abs=1e-12)
    fx = wet * 0.5 * RHO * 1.15 * 4.0  # only Block B has x drag at 1 m/s
    assert assembly_drag_moment_nm(hydro, [1, 0, 0]) == pytest.approx(
        [0.0, z * fx, 1.8 * fx], abs=1e-9)


@pytest.mark.parametrize("key", ["CentreOfVolume", "InitialPosition"])
@pytest.mark.parametrize("bad", [
    True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1 + 0j, "bad",
])
def test_f01_refuses_invalid_lever_arm(manifold_inputs, key, bad):
    _, buoys = manifold_inputs
    block = next(b for b in buoys if b["Name"] == "Block B")
    block[key][2] = bad
    with pytest.raises((TypeError, ValueError), match=f"Block B {key}"):
        assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
