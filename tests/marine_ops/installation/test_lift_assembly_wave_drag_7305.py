"""Drag on the lumped parts from the wave kinematics at each part (#7305).

Comparator: hand values from the F01 Manifold block inputs
(``includes/08_buoys.yml``, ``includes/03_environment.yml``), written out
here: Block B has DragForceCoefficient (1.15, 1.15, 0) and DragArea
(4, 4, 0) m^2, so its Cd x area tensor is diag(4.6, 4.6, 0) m^2; water
density 1.025 te/m^3. Lumped-buoy drag per part (Orcina, "6D buoy theory:
Lumped buoy added mass, damping and drag", section "Drag", retrieved
25 Dec 2026): F_p = 1/2 rho |u_p| T_p u_p, u_p the fluid velocity relative to
the part, with |u_p| the whole speed.
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    airy_surface_elevation,
    assembly_drag_force_n,
    assembly_drag_moment_nm,
    assembly_lumped_hydrodynamics,
    assembly_wave_drag,
    assembly_wave_kinematics,
)
from digitalmodel.wave_loads.theory import AiryWave

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
RHO = 1025.0


def _case(height=2.0, period=8.0, parent_depth=5.0, time_s=0.0):
    wave = AiryWave(height=height, period=period, depth=100.0, stretching="none")
    hydro = assembly_lumped_hydrodynamics(
        MANIFOLD, "Main Buoy", parent_depth_m=parent_depth,
        surface_elevation_m=airy_surface_elevation(wave, time_s=time_s))
    return hydro, assembly_wave_kinematics(hydro, wave, time_s=time_s)


def test_block_b_force_is_the_hand_lumped_drag():
    hydro, kin = _case(time_s=0.9)
    current = [0.3, -0.1, 0.0]
    drag = assembly_wave_drag(hydro, kin, current_m_s=current)
    vel = kin["by_part"]["Block B"]["velocity_m_s"]
    u = [vel[i] + current[i] for i in range(3)]
    speed = math.sqrt(sum(c * c for c in u))
    hand = [0.5 * RHO * speed * 4.6 * u[0], 0.5 * RHO * speed * 4.6 * u[1], 0.0]
    assert drag["force_by_part_n"]["Block B"] == pytest.approx(hand, rel=1e-12, abs=1e-12)
    assert drag["relative_velocity_by_part_m_s"]["Block B"] == pytest.approx(u, rel=1e-12)


def test_still_water_with_current_equals_the_uniform_drag():
    # A wave of 1 micrometre leaves the uniform current alone at every part.
    hydro, kin = _case(height=1e-6)
    current = [0.8, 0.4, 0.0]
    drag = assembly_wave_drag(hydro, kin, current_m_s=current)
    assert drag["force_n"] == pytest.approx(assembly_drag_force_n(hydro, current), rel=1e-5)
    assert drag["moment_nm"] == pytest.approx(assembly_drag_moment_nm(hydro, current), rel=1e-5)


def test_structure_velocity_is_subtracted():
    hydro, kin = _case(height=1e-6)
    drag = assembly_wave_drag(hydro, kin, current_m_s=[0.5, 0.0, 0.0],
                              structure_velocity_m_s=[0.5, 0.0, 0.0])
    assert drag["force_n"] == pytest.approx([0.0, 0.0, 0.0], abs=1e-6)


def test_force_is_the_sum_of_the_parts_and_dry_parts_carry_none():
    hydro, kin = _case(height=0.02, parent_depth=-2.1)
    drag = assembly_wave_drag(hydro, kin)
    assert "Roof 24" in drag["dry_parts"]
    assert "Roof 24" not in drag["force_by_part_n"]
    total = [sum(f[i] for f in drag["force_by_part_n"].values()) for i in range(3)]
    assert drag["force_n"] == pytest.approx(total, rel=1e-12, abs=1e-12)


def test_refuses_kinematics_of_another_hydro_and_bad_vectors():
    hydro, kin = _case()
    other, _ = _case(time_s=1.0)
    with pytest.raises(ValueError, match="kinematics"):
        assembly_wave_drag(other, kin)
    with pytest.raises(ValueError, match="current_m_s"):
        assembly_wave_drag(hydro, kin, current_m_s=[0.0, float("nan"), 0.0])
    with pytest.raises(ValueError, match="structure_velocity_m_s"):
        assembly_wave_drag(hydro, kin, structure_velocity_m_s=[0.0, 0.0])


def test_gaps_are_named():
    hydro, kin = _case()
    drag = assembly_wave_drag(hydro, kin)
    assert any("inertia" in s for s in drag["not_established"])
