"""Drag moment of the F01 Manifold block lumped parts about the parent origin (#7305).

Sources (public, retrieved 25 Dec 2026):

- Orcina, "6D buoy theory: Overview", section on hydrodynamic loads: for a
  lumped buoy the hydrodynamic loads are scaled by the proportion wet and
  applied at the centre of wetted volume; section "Proportion wet": the
  centre of wetted volume is (1 - PW) h/2 below the specified centre of
  volume.
- Orcina, "6D buoy theory: Lumped buoy added mass, damping and drag",
  section "Drag": f_Ri = -1/2 p rho Cd_i A_i v_i |v| on each local axis.

Comparator: a hand calculation from the example's own inputs
(``docs/domains/orcaflex/examples/modular/F01/F01 Manifold block/includes/08_buoys.yml``),
written here without importing the code under test. Moments are r x F in
Main Buoy axes (z up), r from the parent origin to each part's load point.

- Block B: centre of volume (1.7, -1.8, -1.0) m, height 4 m, Cd 1.15 on
  drag area 4 m2 on x and y, no z drag.
- 32 mud mats at z -2.1 m and 24 roof parts at z 1.1 m: z drag only
  (Cd 1.14 on 1.3125 m2), laid out symmetrically about x = 0 and y = 0.
- Water density 1.025 te/m3.
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    assembly_drag_force_n,
    assembly_drag_moment_nm,
    assembly_lumped_hydrodynamics,
)

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
RHO = 1025.0
BLOCK_B = (1.7, -1.8, -1.0)
BLOCK_B_CDA = 1.15 * 4.0


def _cross(r, f):
    return [r[1] * f[2] - r[2] * f[1], r[2] * f[0] - r[0] * f[2], r[0] * f[1] - r[1] * f[0]]


def test_x_flow_moment_from_block_b_fully_submerged():
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    fx = 0.5 * RHO * 1.0 * BLOCK_B_CDA * 1.0  # 2357.5 N, only Block B has x drag
    expected = _cross(BLOCK_B, (fx, 0.0, 0.0))  # (0, -2357.5, 4243.5)
    assert expected == pytest.approx([0.0, -2357.5, 4243.5], rel=1e-12)
    moment = assembly_drag_moment_nm(hydro, [1.0, 0.0, 0.0])
    assert moment == pytest.approx(expected, rel=1e-12, abs=1e-9)


def test_y_flow_moment_from_block_b_at_2_m_s():
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    fy = 0.5 * RHO * 2.0 * BLOCK_B_CDA * 2.0
    moment = assembly_drag_moment_nm(hydro, [0.0, 2.0, 0.0])
    assert moment == pytest.approx(_cross(BLOCK_B, (0.0, fy, 0.0)), rel=1e-12, abs=1e-9)


def test_symmetric_plates_give_no_moment_in_vertical_flow():
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    force = assembly_drag_force_n(hydro, [0.0, 0.0, 1.0])
    assert force[2] == pytest.approx(0.5 * RHO * 56 * 1.3125 * 1.14, rel=1e-12)
    assert assembly_drag_moment_nm(hydro, [0.0, 0.0, 1.0]) == pytest.approx(
        [0.0, 0.0, 0.0], abs=1e-8)


def test_partly_wet_block_b_loads_at_its_centre_of_wetted_volume():
    # Parent origin 0.5 m above the surface: Block B centre 0.5 m down,
    # PW = (2.0 + 0.5) / 4.0 = 0.625; centre of wetted volume
    # (1 - 0.625) * 4.0 / 2 = 0.75 m below the centre of volume, z = -1.75 m.
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=-0.5)
    fx = 0.625 * 0.5 * RHO * BLOCK_B_CDA
    expected = _cross((1.7, -1.8, -1.75), (fx, 0.0, 0.0))
    assert assembly_drag_moment_nm(hydro, [1.0, 0.0, 0.0]) == pytest.approx(
        expected, rel=1e-12, abs=1e-9)
    block = next(p for p in hydro["lumped_drag_parts"] if p["name"] == "Block B")
    assert block["proportion_wet"] == pytest.approx(0.625, abs=1e-12)
    assert block["load_point_m"] == pytest.approx([1.7, -1.8, -1.75], abs=1e-12)


def test_moment_about_another_point_shifts_by_the_force():
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    v = [1.0, 0.0, 1.0]
    speed = math.sqrt(2.0)
    fx = 0.5 * RHO * speed * BLOCK_B_CDA * 1.0
    fz = 0.5 * RHO * speed * 56 * 1.3125 * 1.14 * 1.0
    about = (0.0, 0.0, -2.1)
    # Plates: symmetric in x and y, so only their force shifts the moment.
    r_block = [a - b for a, b in zip(BLOCK_B, about)]
    plates = _cross([-a for a in about], (0.0, 0.0, fz))
    expected = [a + b for a, b in zip(_cross(r_block, (fx, 0.0, 0.0)), plates)]
    assert assembly_drag_moment_nm(hydro, v, about_m=about) == pytest.approx(
        expected, rel=1e-12, abs=1e-8)


def test_drag_moment_is_no_longer_listed_as_not_established():
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    text = " ".join(hydro["not_established"])
    assert "drag moments" not in text
    assert "shielding between parts" in text
    assert "rotational added inertia" not in text  # assembly_rotational_added_moment


@pytest.mark.parametrize("bad", [[1.0, 0.0], [float("nan"), 0.0, 0.0], [True, 0.0, 0.0]])
def test_rejects_bad_velocity(bad):
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    with pytest.raises(ValueError, match="velocity_m_s"):
        assembly_drag_moment_nm(hydro, bad)


@pytest.mark.parametrize("bad", [[0.0, 0.0], [0.0, float("inf"), 0.0]])
def test_rejects_bad_moment_point(bad):
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    with pytest.raises(ValueError, match="about_m"):
        assembly_drag_moment_nm(hydro, [1.0, 0.0, 0.0], about_m=bad)
