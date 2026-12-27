"""Drag of the F01 Manifold block lumped parts with the assembly turning (#7305).

Source (public, retrieved 25 Dec 2026): Orcina, "6D buoy theory: Lumped buoy
added mass, damping and drag", section "Drag":

- force on each local axis: f_Ri = -1/2 p rho Cd_i^t A_i v_i |v|, with v the
  buoy velocity relative to the fluid;
- moment about each local axis: m_Ri = -1/2 p rho Cd_i^r AM_i w_i |w|, with
  AM the drag area moment and w the buoy angular velocity; the fluid has no
  angular velocity.

A lumped part of a rigid assembly turning at w about a point O moves at
V + w x (r_p - O) at its load point r_p, so its translational drag uses that
velocity. Comparator: hand calculations from the example's own inputs
(``docs/domains/orcaflex/examples/modular/F01/F01 Manifold block/includes/08_buoys.yml``),
written here without importing the code under test.

- Block B: centre of volume (1.7, -1.8, -1.0) m, Cd 1.15 on drag area 4 m2 on
  x and y, no z drag.
- 32 mud mats and 24 roof parts: z drag only (Cd 1.14 on 1.3125 m2).
- Every drag area moment and rotational drag coefficient in the example is 0.
- Water density 1.025 te/m3.
"""

from __future__ import annotations

import copy
from pathlib import Path

import pytest

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    assembly_drag_force_n,
    assembly_drag_moment_nm,
    assembly_lumped_hydrodynamics,
    assembly_rotating_drag,
)

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
RHO = 1025.0
BLOCK_B = (1.7, -1.8, -1.0)
BLOCK_B_CDA = 1.15 * 4.0


def _cross(a, b):
    return [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]]


def _hydro():
    return assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")


def test_no_rotation_equals_the_uniform_flow_force_and_moment():
    hydro = _hydro()
    flow = [0.7, -0.4, 0.3]
    out = assembly_rotating_drag(hydro, fluid_velocity_m_s=flow,
                                 angular_velocity_rad_s=[0.0, 0.0, 0.0])
    assert out["force_n"] == pytest.approx(assembly_drag_force_n(hydro, flow), rel=1e-12)
    assert out["moment_nm"] == pytest.approx(assembly_drag_moment_nm(hydro, flow),
                                             rel=1e-12, abs=1e-9)


def test_yaw_in_still_water_drags_block_b_against_its_own_motion():
    # w = 0.1 rad/s about z through the parent origin. Block B moves at
    # w x r = (0.18, 0.17, 0) m/s, so the water relative to it is (-0.18, -0.17, 0)
    # and F = 1/2 rho CdA |u| u on x and y (Cd A equal on both axes).
    # The plates sit on z-only drag and move horizontally: no load.
    hydro = _hydro()
    u = [-0.18, -0.17, 0.0]
    speed = (0.18 ** 2 + 0.17 ** 2) ** 0.5
    force = [0.5 * RHO * BLOCK_B_CDA * speed * c for c in u]
    out = assembly_rotating_drag(hydro, fluid_velocity_m_s=[0.0, 0.0, 0.0],
                                 angular_velocity_rad_s=[0.0, 0.0, 0.1])
    assert out["force_n"] == pytest.approx(force, rel=1e-12, abs=1e-9)
    assert out["moment_nm"] == pytest.approx(_cross(BLOCK_B, force), rel=1e-12, abs=1e-9)
    # A damping moment: it opposes the yaw.
    assert out["moment_nm"][2] < 0.0
    assert out["part_moment_nm"] == pytest.approx([0.0, 0.0, 0.0], abs=0.0)


def test_roll_about_a_given_point_moves_the_plates_vertically():
    # w = 0.05 rad/s about x through O = (0, 0, 1). A plate at (x, y, z) moves
    # at w x (r - O) = (0, -0.05 (z - 1), 0.05 y): vertical speed 0.05 y, so
    # its z drag is +1/2 rho CdA |u| u_z with u = -(motion). Summing the moment
    # of every part about O by hand from the example's own load points.
    hydro = _hydro()
    about = (0.0, 0.0, 1.0)
    omega = (0.05, 0.0, 0.0)
    total_f, total_m = [0.0, 0.0, 0.0], [0.0, 0.0, 0.0]
    for part in hydro["lumped_drag_parts"]:
        r = [a - b for a, b in zip(part["load_point_m"], about)]
        u = [-c for c in _cross(omega, r)]
        speed = sum(c * c for c in u) ** 0.5
        t = part["cd_area_tensor_m2"]
        f = [0.5 * RHO * speed * sum(t[i][k] * u[k] for k in range(3)) for i in range(3)]
        m = _cross(r, f)
        total_f = [a + b for a, b in zip(total_f, f)]
        total_m = [a + b for a, b in zip(total_m, m)]
    out = assembly_rotating_drag(hydro, fluid_velocity_m_s=[0.0, 0.0, 0.0],
                                 angular_velocity_rad_s=omega, about_m=about)
    assert out["force_n"] == pytest.approx(total_f, rel=1e-12, abs=1e-9)
    assert out["moment_nm"] == pytest.approx(total_m, rel=1e-12, abs=1e-9)
    assert total_m[0] < 0.0


def test_structure_velocity_is_taken_off_the_fluid_velocity():
    hydro = _hydro()
    a = assembly_rotating_drag(hydro, fluid_velocity_m_s=[1.0, 0.0, 0.0],
                               structure_velocity_m_s=[0.4, 0.0, 0.0],
                               angular_velocity_rad_s=[0.0, 0.0, 0.0])
    b = assembly_drag_force_n(hydro, [0.6, 0.0, 0.0])
    assert a["force_n"] == pytest.approx(b, rel=1e-12)


def test_part_drag_moment_from_area_moment_on_a_turned_part():
    # Synthetic part (not in the example): Cd^r A M = (2, 3, 5) m5 on its local
    # axes, turned 90 deg about z (local x along parent y), half wet. For
    # w = (0.2, 0, 0) rad/s in parent axes the local angular velocity is
    # (0, -0.2, 0), so m_local = -1/2 p rho 3 (-0.2)(0.2) = +0.25*1025*3*0.04
    # on local y, which is -x in parent axes: m = (-30.75, 0, 0) N m.
    hydro = copy.deepcopy(_hydro())
    for part in hydro["lumped_drag_parts"]:
        part["cd_area_tensor_m2"] = [[0.0] * 3 for _ in range(3)]
        part["cd_moment_area_tensor_m5"] = [[0.0] * 3 for _ in range(3)]
    hydro["lumped_drag_parts"][0]["cd_moment_area_tensor_m5"] = [
        [0.5 * 3.0, 0.0, 0.0], [0.0, 0.5 * 2.0, 0.0], [0.0, 0.0, 0.5 * 5.0]]
    out = assembly_rotating_drag(hydro, fluid_velocity_m_s=[0.0, 0.0, 0.0],
                                 angular_velocity_rad_s=[0.2, 0.0, 0.0])
    expected = [-0.5 * 0.5 * RHO * 3.0 * 0.2 * 0.2, 0.0, 0.0]
    assert expected[0] == pytest.approx(-30.75, rel=1e-12)
    assert out["part_moment_nm"] == pytest.approx(expected, rel=1e-12, abs=1e-12)
    assert out["moment_nm"] == pytest.approx(expected, rel=1e-12, abs=1e-12)
    assert out["force_n"] == pytest.approx([0.0, 0.0, 0.0], abs=0.0)


def test_example_parts_carry_their_zero_area_moments():
    hydro = _hydro()
    for part in hydro["lumped_drag_parts"]:
        assert part["cd_moment_area_tensor_m5"] == [[0.0] * 3 for _ in range(3)]


def test_rotational_drag_is_no_longer_listed_as_not_established():
    text = " ".join(_hydro()["not_established"])
    assert "rotational drag" not in text
    assert "shielding between parts" in text
    assert "rotational added inertia" not in text  # assembly_rotational_added_moment


@pytest.mark.parametrize("name", ["fluid_velocity_m_s", "angular_velocity_rad_s",
                                  "structure_velocity_m_s", "about_m"])
def test_rejects_bad_vectors(name):
    kwargs = {"fluid_velocity_m_s": [0.0, 0.0, 0.0], "angular_velocity_rad_s": [0.0, 0.0, 0.0]}
    kwargs[name] = [0.0, float("nan"), 0.0]
    with pytest.raises(ValueError, match=name):
        assembly_rotating_drag(_hydro(), **kwargs)


def test_roll_sign_for_water_relative_to_plate():
    import inspect

    example = inspect.getsource(test_roll_about_a_given_point_moves_the_plates_vertically)
    assert "z drag is +1/2 rho CdA |u| u_z" in example
    hydro = _hydro()
    plate = next(p for p in hydro["lumped_drag_parts"]
                 if p["load_point_m"] == pytest.approx((-2.1875, 2.25, -2.1)))
    hydro["lumped_drag_parts"] = [plate]
    result = assembly_rotating_drag(hydro, fluid_velocity_m_s=[0, 0, 0],
                                    angular_velocity_rad_s=[0.05, 0, 0], about_m=[0, 0, 1])
    # Relative water velocity (0, -0.155, -0.1125) m/s.
    assert result["force_n"][2] == pytest.approx(-16.522380)


def test_rotating_drag_requires_the_part_tensor():
    hydro = _hydro()
    del hydro["lumped_drag_parts"][0]["cd_moment_area_tensor_m5"]
    with pytest.raises(ValueError, match="cd_moment_area_tensor_m5"):
        assembly_rotating_drag(hydro, fluid_velocity_m_s=[0, 0, 0],
                               angular_velocity_rad_s=[0.2, 0, 0])
