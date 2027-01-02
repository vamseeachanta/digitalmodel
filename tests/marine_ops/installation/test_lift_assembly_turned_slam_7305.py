"""Slam sums and slam direction of turned lumped parts of the F01 Manifold block (#7305).

Orcina, "6D buoy theory: Slam force" (retrieved 1 Jan 2027): each buoy is
taken as a cylinder with its axis along the instantaneous surface normal, and
a lumped buoy's half-span is half its Height. The constant-coefficient slam
force is +/- 1/2 rho C A_w v_n^2 n with n the surface normal (Orcina,
"Slamming theory"). The buoy's own attitude therefore turns neither the slam
area nor the direction. A turned part adds C x A to the sums like any other
part, and its slam direction is the upward unit surface normal n.

Hand values: 56 mud-mat and roof buoys with slam area 1.3125 m2, entry 5,
exit 2.5 (``08_buoys.yml``). Block B is edited to slam area 2 m2, entry 4,
exit 1.5.
"""

from __future__ import annotations

import math
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    assembly_lumped_hydrodynamics,
)

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
SLAM_AREA = 56 * 1.3125


def _edited_copy(tmp_path: Path, fields: dict) -> Path:
    copy = tmp_path / "m"
    shutil.copytree(MANIFOLD, copy)
    path = copy / "includes" / "08_buoys.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    next(b for b in data["6DBuoys"] if b["Name"] == "Block B").update(fields)
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    return copy


BLOCK_B_SLAM = {"DragArea": [0.0, 0.0, 0.0], "LumpedBuoySlamArea": 2.0,
                "LumpedBuoySlamForceDataEntry": 4.0, "LumpedBuoySlamForceDataExit": 1.5}


@pytest.mark.parametrize("attitude", [[10.0, 0.0, 0.0], [0.0, 90.0, 0.0], [180.0, 0.0, 0.0],
                                      [0.0, 0.0, 30.0]])
def test_turned_part_adds_its_slam_to_the_sums(tmp_path, attitude):
    copy = _edited_copy(tmp_path, {**BLOCK_B_SLAM, "InitialAttitude": attitude})
    hydro = assembly_lumped_hydrodynamics(copy, "Main Buoy")
    assert hydro["turned_lumped_parts"] == ["Block B"]
    assert hydro["slam_area_m2"] == pytest.approx(SLAM_AREA + 2.0, rel=1e-12)
    assert hydro["slam_entry_cs_area_m2"] == pytest.approx(5.0 * SLAM_AREA + 8.0, rel=1e-12)
    assert hydro["slam_exit_cs_area_m2"] == pytest.approx(2.5 * SLAM_AREA + 3.0, rel=1e-12)
    assert not any("slam" in gap for gap in hydro["not_established"])


def _part(hydro: dict, name: str) -> dict:
    return next(p for p in hydro["lumped_drag_parts"] if p["name"] == name)


def test_slam_direction_is_the_flat_surface_normal_whatever_the_attitude(tmp_path):
    copy = _edited_copy(tmp_path, {**BLOCK_B_SLAM, "InitialAttitude": [0.0, 90.0, 0.0]})
    hydro = assembly_lumped_hydrodynamics(copy, "Main Buoy", parent_depth_m=3.0)
    block = _part(hydro, "Block B")
    assert block["slam_direction"] == [0.0, 0.0, 1.0]
    assert block["slam_area_m2"] == 2.0
    assert block["slam_entry_cs_area_m2"] == pytest.approx(8.0, rel=1e-12)
    assert block["slam_exit_cs_area_m2"] == pytest.approx(3.0, rel=1e-12)


def test_slam_direction_follows_the_sloped_surface_normal(tmp_path):
    copy = _edited_copy(tmp_path, {**BLOCK_B_SLAM, "InitialAttitude": [0.0, 0.0, 30.0]})
    hydro = assembly_lumped_hydrodynamics(copy, "Main Buoy", parent_depth_m=3.0,
                                          surface_elevation_m=lambda x, y: 0.1 * x,
                                          surface_slope=lambda x, y: (0.1, -0.2))
    norm = math.sqrt(1.0 + 0.01 + 0.04)
    for name in ("Block B", "Main Buoy"):
        n = _part(hydro, name)["slam_direction"]
        assert n == pytest.approx([-0.1 / norm, 0.2 / norm, 1.0 / norm], rel=1e-12)
        assert np.linalg.norm(n) == pytest.approx(1.0, rel=1e-12)


def test_slam_direction_needs_the_surface(tmp_path):
    copy = _edited_copy(tmp_path, {**BLOCK_B_SLAM, "InitialAttitude": [0.0, 90.0, 0.0]})
    hydro = assembly_lumped_hydrodynamics(copy, "Main Buoy")
    block = _part(hydro, "Block B")
    # Without parent_depth_m the parent may be turned and no surface is placed.
    assert block["slam_direction"] is None
    assert block["slam_area_m2"] == 2.0


def test_zero_slope_gives_the_vertical_normal(tmp_path):
    copy = _edited_copy(tmp_path, {**BLOCK_B_SLAM, "InitialAttitude": [0.0, 90.0, 0.0]})
    hydro = assembly_lumped_hydrodynamics(copy, "Main Buoy", parent_depth_m=3.0,
                                          surface_elevation_m=lambda x, y: 0.0,
                                          surface_slope=lambda x, y: (0.0, 0.0))
    assert _part(hydro, "Block B")["slam_direction"] == [0.0, 0.0, 1.0]


@pytest.mark.parametrize("fields", [
    {"LumpedBuoySlamArea": float("nan")},
    {"LumpedBuoySlamArea": -1.0},
    {"LumpedBuoySlamArea": True},
    {"LumpedBuoySlamForceDataEntry": float("nan")},
    {"LumpedBuoySlamForceDataExit": True},
    {"LumpedBuoySlamForceDataEntry": "five"},
])
def test_bad_slam_data_of_a_turned_part_are_refused(tmp_path, fields):
    copy = _edited_copy(tmp_path, {**BLOCK_B_SLAM, **fields, "InitialAttitude": [10.0, 0.0, 0.0]})
    with pytest.raises((ValueError, TypeError)):
        assembly_lumped_hydrodynamics(copy, "Main Buoy")
