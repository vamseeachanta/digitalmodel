"""Added mass of turned lumped parts of the F01 Manifold block, in Main Buoy axes (#7305).

The diagonal-values fluid inertia of a lumped buoy is given "for each of the
local buoy axis directions" (``docs/domains/orcaflex/reference/
6d-buoys-lumped-properties.md``, "Fluid inertia specified by diagonal values",
lines 49-53). A part turned by its ``InitialAttitude`` therefore carries the
added-mass tensor ``A_local = diag(Ca x hydrodynamic mass)`` along its own
axes. With the buoy axes as columns of ``B`` in the parent frame, the
added-mass tensor is ``A = B A_local B^T``. For buoy acceleration ``a`` in
that frame, ``A a`` goes on the inertia side of the equation. The fluid
reaction on the buoy due to that acceleration is ``F_reaction = -B A_local B^T a``
(Orcina, "Lumped buoy added mass, damping and drag", "Specified by diagonal values").

The comparator builds ``B`` by turning the axes one step at a time as the
manual words the attitude (``6d-buoys-common-data.md`` lines 29-34), with
the Rodrigues formula, and does not import the code under test. Block B:
V 8 m3, Ca 0.68 on each axis, drag area 4 m2 on x and y with Cd 1.15, no
slam area; water density 1.025 te/m3.
"""

from __future__ import annotations

import math
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    airy_surface_elevation,
    assembly_lumped_hydrodynamics,
    assembly_wave_inertia,
    assembly_wave_kinematics,
)
from digitalmodel.wave_loads.theory import AiryWave

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
RHO = 1025.0
MUDMAT_ROOF_VOLUME = 32 * 0.065625 + 24 * 0.013125
MUDMAT_ROOF_Z_KG = 29.21681168 * RHO * MUDMAT_ROOF_VOLUME


def _edited_copy(tmp_path: Path, edits: dict[str, dict]) -> Path:
    copy = tmp_path / "m"
    shutil.copytree(MANIFOLD, copy)
    path = copy / "includes" / "08_buoys.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    for name, fields in edits.items():
        next(b for b in data["6DBuoys"] if b["Name"] == name).update(fields)
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    return copy


def _rodrigues(axis: np.ndarray, angle_deg: float, vector: np.ndarray) -> np.ndarray:
    a = math.radians(angle_deg)
    return (vector * math.cos(a) + np.cross(axis, vector) * math.sin(a)
            + axis * (axis @ vector) * (1.0 - math.cos(a)))


def _buoy_axes(attitude_deg: list[float]) -> np.ndarray:
    axes = [np.eye(3)[:, i] for i in range(3)]
    for index, angle in enumerate(attitude_deg):
        pivot = axes[index].copy()
        axes = [_rodrigues(pivot, angle, v) for v in axes]
    return np.column_stack(axes)


def _hand_tensor(block_b_local: list[float], attitude: list[float]) -> np.ndarray:
    axes = _buoy_axes(attitude)
    tensor = axes @ np.diag(block_b_local) @ axes.T
    tensor[2, 2] += MUDMAT_ROOF_Z_KG
    return tensor


def test_unturned_tensor_is_the_diagonal_sum():
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    block_b = 0.68 * RHO * 8.0
    expected = np.diag([block_b, block_b, block_b + MUDMAT_ROOF_Z_KG])
    assert np.allclose(hydro["added_mass_tensor_kg"], expected, rtol=1e-12, atol=1e-9)
    assert hydro["added_mass_kg"] == pytest.approx(list(np.diag(expected)), rel=1e-12)
    assert hydro["turned_lumped_parts"] == []


def test_block_b_with_unequal_ca_turned_90_30_matches_hand_turns(tmp_path):
    # Unequal coefficients, so the turn moves added mass between axes:
    # Ca (0.2, 0.5, 1.1) x 8 m3 x 1025 kg/m3 = (1640, 4100, 9020) kg along Bx, By, Bz.
    attitude = [90.0, 30.0, 0.0]
    copy = _edited_copy(tmp_path, {"Block B": {"InitialAttitude": attitude,
                                               "AddedMassCoefficient": [0.2, 0.5, 1.1],
                                               "DragArea": [0.0, 0.0, 0.0]}})
    hydro = assembly_lumped_hydrodynamics(copy, "Main Buoy")
    local = [0.2 * RHO * 8.0, 0.5 * RHO * 8.0, 1.1 * RHO * 8.0]
    expected = _hand_tensor(local, attitude)
    assert np.allclose(hydro["added_mass_tensor_kg"], expected, rtol=1e-12, atol=1e-8)
    # After 90 deg about Bx and 30 deg about the new By, Bz = (sin 30, -cos 30, 0):
    # the parent x-x term is 1640 cos^2 30 + 9020 sin^2 30 = 3485 kg.
    assert hydro["added_mass_tensor_kg"][0][0] == pytest.approx(3485.0, rel=1e-12)
    assert hydro["added_mass_kg"] == pytest.approx(list(np.diag(expected)), rel=1e-12)
    # The trace is unchanged by a rotation.
    assert np.trace(hydro["added_mass_tensor_kg"]) == pytest.approx(
        sum(local) + MUDMAT_ROOF_Z_KG, rel=1e-12)
    assert hydro["turned_lumped_parts"] == ["Block B"]
    # Block B has no drag or slam area here, so those sums stand.
    assert hydro["drag_cd_area_m2"] == pytest.approx([0.0, 0.0, 56 * 1.3125 * 1.14], rel=1e-12)


def test_turned_block_b_reaction_to_unit_x_acceleration(tmp_path):
    copy = _edited_copy(tmp_path, {"Block B": {
        "InitialAttitude": [90, 30, 0],
        "AddedMassCoefficient": [0.2, 0.5, 1.1],
    }})
    wave = AiryWave(height=2.0, period=8.0, depth=100.0, stretching="none")
    hydro = assembly_lumped_hydrodynamics(
        copy, "Main Buoy", parent_depth_m=10.0, surface_elevation_m=airy_surface_elevation(wave))
    assert hydro["proportion_wet_by_part"]["Block B"] == 1.0
    kin = assembly_wave_kinematics(hydro, wave)
    still = assembly_wave_inertia(hydro, kin)
    moving = assembly_wave_inertia(hydro, kin, structure_acceleration_m_s2=np.array([1, 0, 0]))
    delta_n = np.subtract(moving["force_by_part_n"]["Block B"], still["force_by_part_n"]["Block B"])

    # Fixed wave kinematics cancel the fluid acceleration load. The reaction
    # is minus the first column of A, with A_yx = (1640 - 9020) sin 30 cos 30.
    expected_n = [-3485.0, (9020 - 1640) * math.sqrt(3) / 4, 0.0]
    assert delta_n == pytest.approx(expected_n, rel=1e-12, abs=1e-9)
    assert "F_reaction = -B A_local B^T a" in __doc__


def test_turned_part_with_drag_area_turns_its_drag(tmp_path):
    # Drag of turned parts is R D R^T since #7305 (test_lift_assembly_turned_drag_7305.py).
    copy = _edited_copy(tmp_path, {"Block B": {"InitialAttitude": [0.0, 0.0, 30.0]}})
    hydro = assembly_lumped_hydrodynamics(copy, "Main Buoy")
    assert hydro["drag_cd_area_m2"] == pytest.approx([4.6, 4.6, 56 * 1.3125 * 1.14], rel=1e-12)
    assert hydro["slam_area_m2"] == pytest.approx(56 * 1.3125, rel=1e-12)
    assert not any("drag of the turned" in gap for gap in hydro["not_established"])


def test_turned_part_with_slam_area_adds_to_the_slam_sums(tmp_path):
    # The slam of a lumped buoy acts along the surface normal whatever its
    # attitude (test_lift_assembly_turned_slam_7305.py); Block B entry and exit are 0.
    copy = _edited_copy(tmp_path, {"Block B": {"InitialAttitude": [10.0, 0.0, 0.0],
                                               "DragArea": [0.0, 0.0, 0.0],
                                               "LumpedBuoySlamArea": 2.0}})
    hydro = assembly_lumped_hydrodynamics(copy, "Main Buoy")
    assert hydro["slam_area_m2"] == pytest.approx(56 * 1.3125 + 2.0, rel=1e-12)
    assert hydro["slam_entry_cs_area_m2"] == pytest.approx(5.0 * 56 * 1.3125, rel=1e-12)
    assert not any("slam" in gap for gap in hydro["not_established"])
