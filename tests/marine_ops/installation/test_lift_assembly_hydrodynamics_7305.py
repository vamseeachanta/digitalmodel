"""Fully submerged added mass, drag and slam sums of the F01 Manifold block lumped parts (#7305).

The comparator is a hand sum of the example's own inputs
(``docs/domains/orcaflex/examples/modular/F01/F01 Manifold block/includes/08_buoys.yml``),
written out here without importing the code under test. Every lumped part has
attitude (0, 0, 0), so its local axes are the Main Buoy axes, and each
``HydrodynamicMass`` is ``~``: the fully submerged displaced mass, volume x
water density (``docs/domains/orcaflex/reference/6d-buoys-lumped-properties.md``,
"Fluid inertia properties"). Water density 1.025 te/m3 (``03_environment.yml``).

- 32 mud-mat buoys: V 0.065625 m3, z drag area 1.3125 m2 with Cd 1.14,
  z added-mass coefficient 29.21681168, slam area 1.3125 m2, entry 5, exit 2.5;
- 24 roof buoys: the same, with V 0.013125 m3;
- Block B: V 8 m3, drag area 4 m2 on x and y with Cd 1.15, Ca 0.68 on each axis;
- Main Buoy: zero volume, drag and slam.
"""

from __future__ import annotations

from pathlib import Path

import pytest

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    assembly_lumped_hydrodynamics,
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

    import yaml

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
