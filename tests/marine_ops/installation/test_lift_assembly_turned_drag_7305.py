"""Drag of turned lumped parts of the F01 Manifold block, in Main Buoy axes (#7305).

The public OrcaFlex theory page "6D buoy theory: Lumped buoy added mass,
damping and drag" (Orcina, section "Drag", retrieved 25 Dec 2026,
https://www.orcina.com/webhelp/OrcaFlex/Content/html/6Dbuoytheory,Lumpedbuoyaddedmass,dampinganddrag.htm)
gives the drag on each local buoy axis as

    f_Ri = -1/2 p rho Cd_i A_i v_i |v|

with ``v`` the buoy velocity relative to the fluid and ``|v|`` the magnitude
of the whole vector. The comparator uses fluid velocity relative to the buoy,
``u = -v``. With buoy axes B expressed in parent axes, ``u_local = B^T u``
and ``|u_local| = |u|``. The fully submerged force in parent axes is
``1/2 rho |u| B diag(Cd A) B^T u``.

The comparator turns the axes one step at a time with the Rodrigues formula,
as in the added-mass test, applies the theory-page formula per local axis and
sums the parts. It does not import the code under test for the hand values.
Block B: Cd 1.15 on drag area 4 m2 on x and y; each of the 32 mud-mat and 24
roof parts: Cd 1.14 on 1.3125 m2 on z; water density 1.025 te/m3.
"""

from __future__ import annotations

import math
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    assembly_drag_force_n,
    assembly_lumped_hydrodynamics,
)

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
RHO = 1025.0
BLOCK_B_CDA = [1.15 * 4.0, 1.15 * 4.0, 0.0]
PLATES_Z_CDA = 56 * 1.3125 * 1.14  # 32 mud-mat and 24 roof parts, z only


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


def _hand_force(attitude: list[float], velocity: list[float]) -> np.ndarray:
    """Theory-page drag per local axis, summed over Block B and the plates."""
    v = np.asarray(velocity, dtype=float)
    speed = float(np.linalg.norm(v))
    axes = _buoy_axes(attitude)
    v_local = axes.T @ v
    f_local = np.array([0.5 * RHO * cda * vi * speed for cda, vi in zip(BLOCK_B_CDA, v_local)])
    plates = np.array([0.0, 0.0, 0.5 * RHO * PLATES_Z_CDA * v[2] * speed])
    return axes @ f_local + plates


def test_unturned_tensor_is_the_diagonal_sum():
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    expected = np.diag([BLOCK_B_CDA[0], BLOCK_B_CDA[1], PLATES_Z_CDA])
    assert np.allclose(hydro["drag_cd_area_tensor_m2"], expected, rtol=1e-12, atol=1e-12)
    assert hydro["drag_cd_area_m2"] == pytest.approx(list(np.diag(expected)), rel=1e-12)


def test_block_b_turned_30_about_z_gives_the_theory_page_force(tmp_path):
    # Block B turned 30 deg about z: its drag areas stay in the x-y plane, so
    # the x-y block of the tensor is 4.6 x I (Cd A equal on x and y) and the
    # assembly drag stands at Cd A = (4.6, 4.6, 83.79) m2 on the parent axes.
    attitude = [0.0, 0.0, 30.0]
    copy = _edited_copy(tmp_path, {"Block B": {"InitialAttitude": attitude}})
    hydro = assembly_lumped_hydrodynamics(copy, "Main Buoy")
    assert hydro["drag_cd_area_m2"] == pytest.approx([4.6, 4.6, PLATES_Z_CDA], rel=1e-12)
    assert not any("drag of the turned" in gap for gap in hydro["not_established"])
    velocity = [1.2, -0.7, 0.4]
    force = assembly_drag_force_n(hydro, velocity)
    assert force == pytest.approx(list(_hand_force(attitude, velocity)), rel=1e-12, abs=1e-9)


def test_block_b_turned_90_30_moves_drag_onto_z(tmp_path):
    # After 90 deg about Bx and 30 deg about the new By the buoy axes are
    # Bx = (cos 30, sin 30, 0), By = (0, 0, 1), Bz = (sin 30, -cos 30, 0):
    # Block B's y drag (4.6 m2) now acts on parent z, its x drag in the x-y plane.
    attitude = [90.0, 30.0, 0.0]
    copy = _edited_copy(tmp_path, {"Block B": {"InitialAttitude": attitude}})
    hydro = assembly_lumped_hydrodynamics(copy, "Main Buoy")
    axes = _buoy_axes(attitude)
    expected = axes @ np.diag(BLOCK_B_CDA) @ axes.T
    expected[2, 2] += PLATES_Z_CDA
    assert np.allclose(hydro["drag_cd_area_tensor_m2"], expected, rtol=1e-12, atol=1e-12)
    assert hydro["drag_cd_area_tensor_m2"][2][2] == pytest.approx(
        4.6 + PLATES_Z_CDA, rel=1e-12)
    assert hydro["drag_cd_area_tensor_m2"][0][0] == pytest.approx(
        4.6 * math.cos(math.radians(30.0)) ** 2, rel=1e-12)
    # The trace is unchanged by a rotation.
    assert np.trace(hydro["drag_cd_area_tensor_m2"]) == pytest.approx(
        sum(BLOCK_B_CDA) + PLATES_Z_CDA, rel=1e-12)
    for velocity in ([1.0, 0.0, 0.0], [0.0, 0.0, -1.5], [0.3, 0.9, -0.6]):
        force = assembly_drag_force_n(hydro, velocity)
        assert force == pytest.approx(list(_hand_force(attitude, velocity)), rel=1e-12, abs=1e-9)


def test_flow_along_an_axis_is_half_rho_cda_v_squared():
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    # 0.5 x 1025 x 4.6 x 2^2 = 9430 N along x.
    assert assembly_drag_force_n(hydro, [2.0, 0.0, 0.0]) == pytest.approx(
        [9430.0, 0.0, 0.0], rel=1e-12)


def test_oblique_flow_uses_the_whole_speed_not_the_component():
    # Theory page: f_x = 1/2 rho Cd A v_x |v|. For v = (1, 1, 0) m/s the x
    # force is 0.5 x 1025 x 4.6 x 1 x sqrt(2) = 3334.01 N, not the 2357.5 N
    # of a v_x |v_x| model.
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    force = assembly_drag_force_n(hydro, [1.0, 1.0, 0.0])
    assert force[0] == pytest.approx(0.5 * RHO * 4.6 * math.sqrt(2.0), rel=1e-12)
    assert force[0] == pytest.approx(3334.01, abs=0.01)


def test_drag_force_refuses_bad_velocity():
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    for bad in ([1.0, 0.0], [math.nan, 0.0, 0.0], [1.0, math.inf, 0.0]):
        with pytest.raises(ValueError, match="velocity_m_s"):
            assembly_drag_force_n(hydro, bad)


def test_axial_flow_can_give_transverse_drag(tmp_path):
    copy = _edited_copy(tmp_path, {"Block B": {"InitialAttitude": [90, 30, 0]}})
    hydro = assembly_lumped_hydrodynamics(copy, "Main Buoy")
    force = assembly_drag_force_n(hydro, [1, 0, 0])
    assert force == pytest.approx([1768.125, 1020.827, 0], abs=0.001)
    assert "along the flow" not in assembly_drag_force_n.__doc__
    assert "axial component" in assembly_lumped_hydrodynamics.__doc__


def test_hand_check_reverses_buoy_velocity():
    buoy_velocity = np.array([1.0, 0.0, 0.0])
    assert _hand_force([0, 0, 0], -buoy_velocity) == pytest.approx([-2357.5, 0, 0])
    assert "u = -v" in __doc__


def test_hand_check_plate_areas_match_f01():
    buoys = yaml.safe_load((MANIFOLD / "includes/08_buoys.yml").read_text())["6DBuoys"]
    mats = sum(b["Name"].startswith("MudMat") for b in buoys)
    roofs = sum(b["Name"].startswith("Roof") for b in buoys)
    assert PLATES_Z_CDA == pytest.approx((mats + roofs) * 1.3125 * 1.14)
    assert f"{mats} mud-mat and {roofs}" in __doc__
