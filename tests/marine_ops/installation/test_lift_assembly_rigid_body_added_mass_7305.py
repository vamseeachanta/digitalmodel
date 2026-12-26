"""Added-mass load of each lumped part from the assembly's turning (#7305).

The assembly is one rigid body. With ``structure_acceleration_m_s2`` the
acceleration a_O of the point ``about_m`` (O), angular acceleration alpha and
angular velocity w, the acceleration of a part's load point r_p is the
rigid-body relation

    a_p = a_O + alpha x (r_p - O) + w x (w x (r_p - O))

and its added-mass reaction is -A_p a_p (A_p the part's proportion-wet-scaled
``added_mass_tensor_kg``, ``docs/domains/orcaflex/reference/6d-buoys-lumped-properties.md``,
"Fluid inertia specified by diagonal values").

Comparator: hand values for Block B of the F01 Manifold block. Block B is a
lumped buoy at attitude (0, 0, 0) with Volume 8 m^3, HydrodynamicMass ``~``
and Ca 0.68 on each axis: A = 0.68 x 8 x 1025 = 5576 kg on each axis.
"""

from __future__ import annotations

from pathlib import Path

import pytest

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    airy_surface_elevation,
    assembly_lumped_hydrodynamics,
    assembly_wave_inertia,
    assembly_wave_kinematics,
)
from digitalmodel.wave_loads.theory import AiryWave

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
BLOCK_B_ADDED_MASS_KG = 0.68 * 8.0 * 1025.0  # 5 576 kg


def _case(time_s=0.9):
    wave = AiryWave(height=2.0, period=8.0, depth=100.0, stretching="none")
    hydro = assembly_lumped_hydrodynamics(
        MANIFOLD, "Main Buoy", parent_depth_m=5.0,
        surface_elevation_m=airy_surface_elevation(wave, time_s=time_s))
    return hydro, assembly_wave_kinematics(hydro, wave, time_s=time_s)


def _point(hydro, name):
    return next(p["load_point_m"] for p in hydro["lumped_drag_parts"] if p["name"] == name)


def _cross(a, b):
    return [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]]


def test_angular_acceleration_adds_minus_a_alpha_cross_r_at_block_b():
    hydro, kin = _case()
    still = assembly_wave_inertia(hydro, kin)
    alpha = [0.01, -0.02, 0.03]
    turning = assembly_wave_inertia(hydro, kin, angular_acceleration_rad_s2=alpha)
    r = _point(hydro, "Block B")
    hand = [-BLOCK_B_ADDED_MASS_KG * c for c in _cross(alpha, r)]
    diff = [t - s for t, s in zip(turning["force_by_part_n"]["Block B"],
                                  still["force_by_part_n"]["Block B"])]
    assert hydro["proportion_wet_by_part"]["Block B"] == 1.0
    assert diff == pytest.approx(hand, rel=1e-12, abs=1e-9)


def test_angular_velocity_adds_the_centripetal_term():
    hydro, kin = _case()
    still = assembly_wave_inertia(hydro, kin)
    omega = [0.0, 0.0, 0.2]
    spinning = assembly_wave_inertia(hydro, kin, angular_velocity_rad_s=omega)
    r = _point(hydro, "Block B")
    centripetal = _cross(omega, _cross(omega, r))  # -w^2 (x, y, 0) about z
    assert centripetal == pytest.approx([-0.04 * r[0], -0.04 * r[1], 0.0], abs=1e-15)
    hand = [-BLOCK_B_ADDED_MASS_KG * c for c in centripetal]
    diff = [t - s for t, s in zip(spinning["force_by_part_n"]["Block B"],
                                  still["force_by_part_n"]["Block B"])]
    assert diff == pytest.approx(hand, rel=1e-12, abs=1e-9)


def test_rotation_is_taken_about_the_given_point():
    hydro, kin = _case()
    alpha = [0.0, 0.05, 0.0]
    about = [1.0, -2.0, 0.5]
    still = assembly_wave_inertia(hydro, kin, about_m=about)
    turning = assembly_wave_inertia(hydro, kin, about_m=about, angular_acceleration_rad_s2=alpha)
    r = [x - x0 for x, x0 in zip(_point(hydro, "Block B"), about)]
    hand = [-BLOCK_B_ADDED_MASS_KG * c for c in _cross(alpha, r)]
    diff = [t - s for t, s in zip(turning["force_by_part_n"]["Block B"],
                                  still["force_by_part_n"]["Block B"])]
    assert diff == pytest.approx(hand, rel=1e-12, abs=1e-9)


def test_zero_turning_is_the_translational_result():
    hydro, kin = _case()
    plain = assembly_wave_inertia(hydro, kin, structure_acceleration_m_s2=[0.2, 0.0, -0.1])
    zero = assembly_wave_inertia(hydro, kin, structure_acceleration_m_s2=[0.2, 0.0, -0.1],
                                 angular_acceleration_rad_s2=[0.0, 0.0, 0.0],
                                 angular_velocity_rad_s=[0.0, 0.0, 0.0])
    assert zero["force_n"] == plain["force_n"]
    assert zero["moment_nm"] == plain["moment_nm"]


def test_refuses_bad_turning_vectors_and_drops_the_gap():
    hydro, kin = _case()
    with pytest.raises(ValueError, match="angular_acceleration_rad_s2"):
        assembly_wave_inertia(hydro, kin, angular_acceleration_rad_s2=[0.0, float("nan"), 0.0])
    with pytest.raises(ValueError, match="angular_velocity_rad_s"):
        assembly_wave_inertia(hydro, kin, angular_velocity_rad_s=[0.0, 0.0])
    gaps = assembly_wave_inertia(hydro, kin)["not_established"]
    assert not any("one translational structure acceleration" in s for s in gaps)
