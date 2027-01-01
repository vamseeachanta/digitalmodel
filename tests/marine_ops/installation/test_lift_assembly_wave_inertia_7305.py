"""Fluid inertia load on the lumped parts from the wave acceleration (#7305).

Comparator: hand values from the F01 Manifold block inputs
(``includes/08_buoys.yml``, ``includes/03_environment.yml``), written out
here: Block B is a lumped buoy at attitude (0, 0, 0) with Volume 8 m^3,
HydrodynamicMass ``~`` (displaced mass, 8 x 1025 = 8200 kg),
AddedMassCoefficient Ca 0.68 on each axis and FluidAccelerationForceCoefficient
``~`` (Cm = 1 + Ca = 1.68); water density 1.025 te/m^3. For diagonal values
the translational fluid acceleration load on each buoy axis is Cm x hydrodynamic
mass x fluid acceleration, and Ca x hydrodynamic mass is the added mass
(``docs/domains/orcaflex/reference/6d-buoys-lumped-properties.md``, "Fluid
inertia specified by diagonal values"), both scaled by the proportion wet.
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
BLOCK_B_FLUID_INERTIA_KG = 1.68 * 8.0 * 1025.0  # 13 776 kg
BLOCK_B_ADDED_MASS_KG = 0.68 * 8.0 * 1025.0  # 5 576 kg


def _case(height=2.0, period=8.0, parent_depth=5.0, time_s=0.0):
    wave = AiryWave(height=height, period=period, depth=100.0, stretching="none")
    hydro = assembly_lumped_hydrodynamics(
        MANIFOLD, "Main Buoy", parent_depth_m=parent_depth,
        surface_elevation_m=airy_surface_elevation(wave, time_s=time_s))
    return hydro, assembly_wave_kinematics(hydro, wave, time_s=time_s)


def test_block_b_force_is_the_hand_fluid_acceleration_load():
    hydro, kin = _case(time_s=0.9)
    inertia = assembly_wave_inertia(hydro, kin)
    acc = kin["by_part"]["Block B"]["acceleration_m_s2"]
    hand = [BLOCK_B_FLUID_INERTIA_KG * a for a in acc]
    assert hydro["proportion_wet_by_part"]["Block B"] == 1.0
    assert inertia["force_by_part_n"]["Block B"] == pytest.approx(hand, rel=1e-12, abs=1e-9)


def test_structure_acceleration_acts_through_the_added_mass_only():
    hydro, kin = _case(time_s=0.9)
    still = assembly_wave_inertia(hydro, kin)
    moving = assembly_wave_inertia(hydro, kin, structure_acceleration_m_s2=[0.2, 0.0, -0.1])
    diff = [m - s for m, s in zip(moving["force_by_part_n"]["Block B"],
                                  still["force_by_part_n"]["Block B"])]
    hand = [-BLOCK_B_ADDED_MASS_KG * 0.2, 0.0, BLOCK_B_ADDED_MASS_KG * 0.1]
    assert diff == pytest.approx(hand, rel=1e-12, abs=1e-9)


def test_partly_wet_part_is_scaled_by_its_proportion_wet():
    # Parent 1.5 m down: Block B's centre of volume (z -1 m) is 2.5 m down,
    # less the crest elevation; its 4 m height leaves it part wet.
    hydro, kin = _case(height=0.5, parent_depth=-0.5)
    wet = hydro["proportion_wet_by_part"]["Block B"]
    assert 0.0 < wet < 1.0
    inertia = assembly_wave_inertia(hydro, kin)
    acc = kin["by_part"]["Block B"]["acceleration_m_s2"]
    hand = [wet * BLOCK_B_FLUID_INERTIA_KG * a for a in acc]
    assert inertia["force_by_part_n"]["Block B"] == pytest.approx(hand, rel=1e-12, abs=1e-9)


def test_totals_are_the_sum_of_the_parts_and_the_moment_is_r_cross_f():
    hydro, kin = _case(time_s=1.7)
    about = [0.5, -0.2, 0.1]
    inertia = assembly_wave_inertia(hydro, kin, about_m=about)
    total = [sum(f[i] for f in inertia["force_by_part_n"].values()) for i in range(3)]
    assert inertia["force_n"] == pytest.approx(total, rel=1e-12, abs=1e-9)
    points = {p["name"]: p["load_point_m"] for p in hydro["lumped_drag_parts"]}
    moment = [0.0, 0.0, 0.0]
    for name, f in inertia["force_by_part_n"].items():
        r = [x - x0 for x, x0 in zip(points[name], about)]
        moment[0] += r[1] * f[2] - r[2] * f[1]
        moment[1] += r[2] * f[0] - r[0] * f[2]
        moment[2] += r[0] * f[1] - r[1] * f[0]
    assert inertia["moment_nm"] == pytest.approx(moment, rel=1e-12, abs=1e-9)


def test_dry_parts_carry_none():
    hydro, kin = _case(height=0.02, parent_depth=-2.1)
    inertia = assembly_wave_inertia(hydro, kin)
    assert "Roof 24" in inertia["dry_parts"]
    assert "Roof 24" not in inertia["force_by_part_n"]


def test_refuses_kinematics_of_another_hydro_and_bad_vectors():
    hydro, kin = _case()
    other, _ = _case(time_s=1.0)
    with pytest.raises(ValueError, match="kinematics"):
        assembly_wave_inertia(other, kin)
    with pytest.raises(ValueError, match="structure_acceleration_m_s2"):
        assembly_wave_inertia(hydro, kin, structure_acceleration_m_s2=[0.0, float("inf"), 0.0])
    with pytest.raises(ValueError, match="about_m"):
        assembly_wave_inertia(hydro, kin, about_m=[0.0, 0.0])


def test_gaps_are_named():
    hydro, kin = _case()
    inertia = assembly_wave_inertia(hydro, kin)
    assert any("rotational" in s for s in inertia["not_established"])
    assert any("spar" in s for s in inertia["not_established"])


def test_matching_positions_are_insufficient_when_water_depths_differ():
    wave = AiryWave(height=2, period=8, depth=100, stretching="none")
    hydro = assembly_lumped_hydrodynamics(
        MANIFOLD, "Block B", parent_depth_m=5, surface_elevation_m=airy_surface_elevation(wave))
    kin = assembly_wave_kinematics(hydro, wave)
    assert assembly_wave_inertia(hydro, kin)["force_n"][2] == pytest.approx(-6204.58, abs=0.01)
    shallow = AiryWave(height=2, period=8, depth=10, stretching="none")
    other = assembly_wave_kinematics(dict(hydro, water_depth_m=10), shallow)
    with pytest.raises(ValueError, match="water depth"):
        assembly_wave_inertia(hydro, other)


def test_morison_displaced_mass_condition():
    hydro, kin = _case(time_s=0.9)
    part = next(p for p in hydro["lumped_drag_parts"] if p["name"] == "Block B")
    # Explicit 4 tonne reference on each axis with Cm = 1.68.
    part["fluid_inertia_tensor_kg"] = [[6720 if i == j else 0 for i in range(3)] for j in range(3)]
    fx = assembly_wave_inertia(hydro, kin)["force_by_part_n"]["Block B"][0]
    assert fx == pytest.approx(6720 * kin["by_part"]["Block B"]["acceleration_m_s2"][0])
    assert "M_ref = rho V" in assembly_wave_inertia.__doc__
