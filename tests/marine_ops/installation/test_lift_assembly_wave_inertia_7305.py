"""Fluid inertia load on the lumped parts from the wave acceleration (#7305).

Comparator: hand values from the F01 Manifold block inputs
(``includes/08_buoys.yml``, ``includes/03_environment.yml``), written out
here: Block B has Volume 8 m^3, HydrodynamicMass ``~`` (volume x water
density), AddedMassCoefficient 0.68 on each axis and
FluidAccelerationForceCoefficient (Cm) ``~``; water density 1.025 te/m^3, so
its reference mass is M_ref = 8 x 1025 = 8200 kg on each axis.

Lumped-buoy fluid inertia per local axis (Orcina, "6D buoy theory: Lumped
buoy added mass, damping and drag", section "Added mass and inertia",
"Specified by diagonal values", retrieved 26 Dec 2026):

    f_A = Cm dM a_f - Ca dM a_b,   dM = PW M_ref,   Cm '~' = 1 + Ca

with a_f the fluid and a_b the buoy acceleration relative to earth. For
Block B fully submerged: Cm dM = 1.68 x 8200 = 13776 kg and
Ca dM = 0.68 x 8200 = 5576 kg.
"""

from __future__ import annotations

import math
import shutil
from pathlib import Path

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
BLOCK_B_CM_KG = 1.68 * 8 * 1025.0
BLOCK_B_CA_KG = 0.68 * 8 * 1025.0


def _case(source=MANIFOLD, height=2.0, period=8.0, parent_depth=5.0, time_s=0.0):
    wave = AiryWave(height=height, period=period, depth=100.0, stretching="none")
    hydro = assembly_lumped_hydrodynamics(
        source, "Main Buoy", parent_depth_m=parent_depth,
        surface_elevation_m=airy_surface_elevation(wave, time_s=time_s))
    return hydro, assembly_wave_kinematics(hydro, wave, time_s=time_s)


def _edited_copy(tmp_path: Path, edits: dict[str, dict]) -> Path:
    copy = tmp_path / "m"
    shutil.copytree(MANIFOLD, copy)
    path = copy / "includes" / "08_buoys.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    for name, fields in edits.items():
        next(b for b in data["6DBuoys"] if b["Name"] == name).update(fields)
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    return copy


def test_block_b_force_is_the_hand_fluid_inertia():
    hydro, kin = _case(time_s=0.9)
    inertia = assembly_wave_inertia(hydro, kin)
    acc = kin["by_part"]["Block B"]["acceleration_m_s2"]
    hand = [BLOCK_B_CM_KG * a for a in acc]
    assert inertia["force_by_part_n"]["Block B"] == pytest.approx(hand, rel=1e-12, abs=1e-12)


def test_structure_acceleration_takes_the_added_mass_only():
    # Still water (1 micrometre wave): only -Ca dM a_b is left on Block B.
    hydro, kin = _case(height=1e-6)
    a_b = [0.2, -0.1, 0.05]
    inertia = assembly_wave_inertia(hydro, kin, structure_acceleration_m_s2=a_b)
    acc = kin["by_part"]["Block B"]["acceleration_m_s2"]
    hand = [BLOCK_B_CM_KG * acc[i] - BLOCK_B_CA_KG * a_b[i] for i in range(3)]
    assert inertia["force_by_part_n"]["Block B"] == pytest.approx(hand, rel=1e-9, abs=1e-9)
    # Summed over the parts the added-mass term is -A a_b with A the
    # assembly added-mass tensor (spar parts are not in either). The 1 um
    # wave leaves a Cm dM a_f remainder of a few hundredths of a newton.
    total = [-sum(hydro["added_mass_tensor_kg"][i][k] * a_b[k] for k in range(3))
             for i in range(3)]
    assert inertia["force_n"] == pytest.approx(total, rel=1e-6, abs=0.1)


def test_moment_is_r_cross_f_and_force_is_the_sum_of_the_parts():
    hydro, kin = _case(time_s=2.3)
    about = [0.5, -0.2, 0.1]
    inertia = assembly_wave_inertia(hydro, kin, about_m=about)
    parts = {p["name"]: p for p in hydro["lumped_drag_parts"]}
    moment = [0.0, 0.0, 0.0]
    for name, f in inertia["force_by_part_n"].items():
        r = [x - x0 for x, x0 in zip(parts[name]["load_point_m"], about)]
        moment[0] += r[1] * f[2] - r[2] * f[1]
        moment[1] += r[2] * f[0] - r[0] * f[2]
        moment[2] += r[0] * f[1] - r[1] * f[0]
    total = [sum(f[i] for f in inertia["force_by_part_n"].values()) for i in range(3)]
    assert inertia["force_n"] == pytest.approx(total, rel=1e-12, abs=1e-12)
    assert inertia["moment_nm"] == pytest.approx(moment, rel=1e-12, abs=1e-9)


def test_proportion_wet_scales_the_reference_mass_and_dry_parts_carry_none():
    hydro, kin = _case(height=0.02, parent_depth=-2.1)
    inertia = assembly_wave_inertia(hydro, kin)
    assert "Roof 24" in inertia["dry_parts"]
    assert "Roof 24" not in inertia["force_by_part_n"]
    wet = hydro["proportion_wet_by_part"]["Block B"]
    assert 0.0 < wet < 1.0
    acc = kin["by_part"]["Block B"]["acceleration_m_s2"]
    hand = [wet * BLOCK_B_CM_KG * a for a in acc]
    assert inertia["force_by_part_n"]["Block B"] == pytest.approx(hand, rel=1e-12, abs=1e-12)


def test_turned_part_uses_its_own_axes(tmp_path):
    # Block B turned 90 deg about z, with Ca (0.68, 0.30, 0.68): its local
    # x axis lies along parent y, so a parent-y acceleration meets Ca 0.68 and
    # a parent-x one meets Ca 0.30. Still water, structure acceleration only.
    source = _edited_copy(tmp_path, {"Block B": {"InitialAttitude": [0.0, 0.0, 90.0],
                                                 "AddedMassCoefficient": [0.68, 0.30, 0.68]}})
    hydro, kin = _case(source=source, height=1e-6)
    inertia = assembly_wave_inertia(hydro, kin, structure_acceleration_m_s2=[1.0, 1.0, 0.0])
    f = inertia["force_by_part_n"]["Block B"]
    acc = kin["by_part"]["Block B"]["acceleration_m_s2"]
    assert f[0] == pytest.approx(1.30 * 8200.0 * acc[0] - 0.30 * 8200.0, rel=1e-9)
    assert f[1] == pytest.approx(1.68 * 8200.0 * acc[1] - 0.68 * 8200.0, rel=1e-9)


def test_numeric_fluid_acceleration_coefficient_is_cm(tmp_path):
    # Cm 1.5 given as a number replaces 1 + Ca on the fluid-acceleration term.
    source = _edited_copy(tmp_path, {"Block B": {"FluidAccelerationForceCoefficient":
                                                 [1.5, 1.5, 1.5]}})
    hydro, kin = _case(source=source, time_s=0.9)
    inertia = assembly_wave_inertia(hydro, kin)
    acc = kin["by_part"]["Block B"]["acceleration_m_s2"]
    hand = [1.5 * 8200.0 * a for a in acc]
    assert inertia["force_by_part_n"]["Block B"] == pytest.approx(hand, rel=1e-12, abs=1e-12)


def test_refuses_kinematics_of_another_hydro_and_bad_vectors():
    hydro, kin = _case()
    other, _ = _case(time_s=1.0)
    with pytest.raises(ValueError, match="kinematics"):
        assembly_wave_inertia(other, kin)
    with pytest.raises(ValueError, match="structure_acceleration_m_s2"):
        assembly_wave_inertia(hydro, kin, structure_acceleration_m_s2=[0.0, math.inf, 0.0])
    with pytest.raises(ValueError, match="about_m"):
        assembly_wave_inertia(hydro, kin, about_m=[0.0, 0.0])


def test_gaps_are_named():
    hydro, kin = _case()
    inertia = assembly_wave_inertia(hydro, kin)
    gaps = " ".join(inertia["not_established"])
    assert "rotational" in gaps and "spar" in gaps and "convective" in gaps
