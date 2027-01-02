# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""#7292 slice: bending of the stepped stress joint against the tapered screen.

``to_modular_spec`` writes the linear wall taper as ``n`` sections at the
taper wall of each section midpoint. ``stress_joint_step_bending`` solves the
same clamped-base, pinned-top beam with that stepped ``EI`` and weight and
compares the wellhead moment and the peak joint bending stress with
``screen_ttr_tapered_stress_joint``.

Comparator (``math`` only): the wellhead section of the stepped joint has
the wall ``t1 = tb + (t - tb) / (2 n)`` in place of ``tb``. With the moment
held, the bending stress there is ``M / Z`` with
``Z = pi (OD^4 - ID^4) / (32 OD)``, ``OD = ID + 2 t``, so the relative stress
excess tends to ``-(d ln Z / dt) (t1 - tb)``, with
``d ln Z / dt = 2 (3 OD^4 + ID^4) / (OD (OD^4 - ID^4))`` at ``tb``: first
order in ``1 / n``. This is a representation check of the bridge's stepped
joint on the same beam solver, not an independent solver validation. Inputs
are the synthetic screening values (assumed) of the other #7292 bridge tests.
No OrcaFlex licence is used.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.subsea.riser import ttr_cases

OD, WT = 0.27305, 0.020244
BORE = OD - 2 * WT
RISER = {
    "outer_diameter_m": OD, "wall_thickness_m": WT, "inner_strings": [],
    "steel_density_kg_m3": 7850.0, "youngs_modulus_pa": 207.0e9,
    "contents_density_kg_m3": 800.0,
}
CRITERIA = {"minimum_tension_factor": 1.3, "stroke_capacity_m": 7.5}
BASIS = "synthetic generic 10.75 in casing; assumed values, not a design"
LJ, TB = 20.0, 0.050


def _joint(n: int, base_wall: float = TB) -> dict:
    return {"length_m": LJ, "base_wall_thickness_m": base_wall, "section_count": n,
            "wellhead_bending_stiffness_kn_m_per_rad": 1.0e6}


def _case():
    return ttr_cases.ttr_case(
        host_type="tlp", water_depth_m=1000.0, top_elevation_m=20.0,
        seawater_density_kg_m3=1025.0, tension_factor=1.5, top_offset_m=40.0,
        current_load_n_per_m=0.0, riser=RISER, criteria=CRITERIA, basis=BASIS)


def _excess_limit() -> float:
    """Limit of n x (relative peak-stress excess) at the wellhead, from Z(t) alone."""
    od = BORE + 2 * TB
    dlnz_dt = 2 * (3 * od**4 + BORE**4) / (od * (od**4 - BORE**4))
    return -dlnz_dt * (WT - TB) / 2


def test_off_grid_stiffness_jump_matches_refined_joint_end_grid():
    case = ttr_cases.ttr_case(
        host_type="tlp", water_depth_m=490.0, top_elevation_m=20.0,
        seawater_density_kg_m3=1025.0, tension_factor=1.5, top_offset_m=20.0,
        current_load_n_per_m=0.0, riser=dict(RISER, wall_thickness_m=0.0127),
        criteria=CRITERIA, basis=BASIS)
    joint = dict(_joint(1, base_wall=0.100), length_m=4.0)
    r = ttr_cases.stress_joint_step_bending(case, stress_joint=joint)
    # #8023 review, with a node at 4 m on both grids (40800 and 20400 intervals).
    moment = 2 * 160570.356 - 160511.534
    modulus = math.pi * (0.36035**4 - 0.24765**4) / (32 * 0.36035)
    assert r["stepped_base_moment_nm"] == pytest.approx(moment, rel=3e-4)
    assert r["stepped_peak_stress_pa"] == pytest.approx(moment / modulus, rel=3e-4)


def test_uniform_joint_gives_the_screen_values():
    # Base wall equal to the riser wall: every section is the riser, nothing is stepped.
    r = ttr_cases.stress_joint_step_bending(_case(), stress_joint=_joint(4, base_wall=WT))
    assert r["base_moment_relative_difference"] == pytest.approx(0.0, abs=2e-4)
    assert r["peak_stress_relative_difference"] == pytest.approx(0.0, abs=2e-4)


def test_peak_stress_excess_is_first_order_with_the_section_modulus_limit():
    rows = [ttr_cases.stress_joint_step_bending(_case(), stress_joint=_joint(n))
            for n in (4, 8, 16, 32)]
    d = [r["peak_stress_relative_difference"] for r in rows]
    # Thinner wellhead section than the taper: the stepped joint overstates the stress.
    assert all(x > 0 for x in d)
    for a, b in zip(d, d[1:]):
        assert a / b == pytest.approx(2.0, rel=0.05)
    assert 32 * d[-1] == pytest.approx(_excess_limit(), rel=0.02)
    assert _excess_limit() == pytest.approx(0.3809, abs=5e-4)
    for r in rows:
        assert r["stepped_peak_stress_location_m"] == 0.0
        assert r["screen_peak_stress_location_m"] == 0.0


def test_wellhead_moment_converges_faster_than_the_stress():
    d = [abs(ttr_cases.stress_joint_step_bending(_case(), stress_joint=_joint(n))
             ["base_moment_relative_difference"]) for n in (4, 8, 16)]
    assert d[0] > d[1] > d[2]
    assert d[0] / d[1] > 3.0 and d[1] / d[2] > 3.0


def test_result_reports_section_count_grid_change_and_base_section_stiffness():
    r = ttr_cases.stress_joint_step_bending(_case(), stress_joint=_joint(8))
    assert r["section_count"] == 8
    t1 = TB + (WT - TB) / 16
    ei = lambda t: math.pi / 64 * ((BORE + 2 * t) ** 4 - BORE**4)  # noqa: E731
    assert r["base_section_stiffness_ratio"] == pytest.approx(ei(t1) / ei(TB), rel=1e-12)
    assert 0.0 <= r["grid_relative_change"] < 5e-3
    assert r["stepped_peak_stress_pa"] == pytest.approx(
        r["screen_peak_stress_pa"] * (1 + r["peak_stress_relative_difference"]), rel=1e-12)


def test_joint_inputs_are_checked_as_in_the_bridge():
    with pytest.raises(ValueError, match="below the riser wall"):
        ttr_cases.stress_joint_step_bending(_case(), stress_joint=_joint(4, base_wall=WT / 2))


def test_unloaded_riser_gives_zero_bending_and_zero_differences():
    # No top offset and no current: no bending in either model; the comparison stays defined.
    case = ttr_cases.ttr_case(
        host_type="tlp", water_depth_m=1000.0, top_elevation_m=20.0,
        seawater_density_kg_m3=1025.0, tension_factor=1.5, top_offset_m=0.0,
        current_load_n_per_m=0.0, riser=RISER, criteria=CRITERIA, basis=BASIS)
    r = ttr_cases.stress_joint_step_bending(case, stress_joint=_joint(4))
    assert r["screen_base_moment_nm"] == 0.0 and r["stepped_base_moment_nm"] == 0.0
    assert r["screen_peak_stress_pa"] == 0.0 and r["stepped_peak_stress_pa"] == 0.0
    assert r["base_moment_relative_difference"] == 0.0
    assert r["peak_stress_relative_difference"] == 0.0
    assert r["grid_relative_change"] == 0.0
