# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""HDD pullback against closed-form statics. All inputs are synthetic."""

import math

import pytest

from digitalmodel.marine_ops.installation.hdd_pull import (
    HddPath, HddPipe, hdd_pull_force, pullback_stress,
)

PATH = HddPath(pipe_side_angle_deg=12.0, rig_side_angle_deg=10.0, depth_m=20.0,
               bend_radius_m=500.0, level_length_m=300.0)
PIPE = HddPipe(outer_diameter_m=0.5, wall_thickness_m=0.0125,
               steel_density_kg_m3=7850.0, mud_density_kg_m3=1200.0)


def neutral_pipe():
    """Solid-looking tube whose steel mass equals the displaced mud: w = 0."""
    area = math.pi * 0.0125 * (0.5 - 0.0125)
    return HddPipe(0.5, 0.0125, steel_density_kg_m3=1200 * (math.pi / 4 * 0.25) / area,
                   mud_density_kg_m3=1200.0)


def test_path_geometry_closes():
    """Arc drops: 500 (1 - cos 12) = 10.926 m and 500 (1 - cos 10) = 7.596 m.

    Tangents: (20 - 10.926)/sin 12 = 43.64 m and (20 - 7.596)/sin 10 = 71.43 m.
    Arcs: 500 * 12 pi/180 = 104.72 m and 500 * 10 pi/180 = 87.27 m.
    """
    lengths = {name: length for name, length, _, _ in PATH.segments()}
    assert lengths["pipe_side_tangent"] == pytest.approx(43.64, abs=0.01)
    assert lengths["rig_side_tangent"] == pytest.approx(71.43, abs=0.01)
    assert lengths["pipe_side_arc"] == pytest.approx(104.72, abs=0.01)
    assert lengths["rig_side_arc"] == pytest.approx(87.27, abs=0.01)
    assert PATH.drilled_length_m == pytest.approx(607.06, abs=0.03)
    # 43.64 cos 12 + 500 sin 12 + 300 + 500 sin 10 + 71.43 cos 10 = 603.81 m.
    assert PATH.horizontal_length_m == pytest.approx(603.81, abs=0.03)


def test_net_weight_by_hand():
    """Steel pi*0.0125*0.4875*7850 = 150.28 kg/m; mud pi/4*0.25*1200 = 235.62 kg/m.

    Net -85.34 kg/m * 9.80665 = -0.8369 kN/m: the empty pipe floats. Filling the
    0.475 m bore with water adds pi/4*0.475^2*1000 = 177.21 kg/m, so it sinks.
    """
    assert PIPE.net_weight_kn_m == pytest.approx(-0.8369, abs=2e-4)
    full = HddPipe(0.5, 0.0125, 7850.0, 1200.0, ballast_density_kg_m3=1000.0,
                   ballast_fill_fraction=1.0)
    assert full.net_weight_kn_m == pytest.approx((-85.34 + 177.21) * 9.80665e-3, abs=2e-4)


def test_coating_adds_weight_and_displacement():
    """5 mm at 1000 kg/m3 in 1200 kg/m3 mud: pi*0.005*0.505*(1000-1200) = -1.5865 kg/m."""
    coated = HddPipe(0.5, 0.0125, 7850.0, 1200.0, coating_thickness_m=0.005,
                     coating_density_kg_m3=1000.0)
    change = coated.net_weight_kn_m - PIPE.net_weight_kn_m
    assert change == pytest.approx(-1.5865 * 9.80665e-3, abs=1e-5)


def test_weightless_frictionless_pull_is_drag_only():
    """T = pi D tau L."""
    result = hdd_pull_force(PATH, neutral_pipe(), friction_factor=0.0, mud_shear_kpa=0.2)
    assert result.pull_force_kn == pytest.approx(math.pi * 0.5 * 0.2 * PATH.drilled_length_m)


def test_weightless_pull_without_drag_is_the_belt_equation():
    """T = T0 exp(mu * total turn); the two arcs turn 12 + 10 = 22 degrees."""
    result = hdd_pull_force(PATH, neutral_pipe(), friction_factor=0.3, mud_shear_kpa=0.0,
                            tail_tension_kn=100.0)
    assert result.pull_force_kn == pytest.approx(100 * math.exp(0.3 * math.radians(22)), rel=1e-8)


def test_frictionless_pull_between_equal_levels_needs_no_net_lift():
    """Without friction or drag only height counts, and both ends are at one level."""
    result = hdd_pull_force(PATH, PIPE, friction_factor=0.0, mud_shear_kpa=0.0,
                            tail_tension_kn=50.0)
    assert result.pull_force_kn == pytest.approx(50.0, abs=1e-6)
    # Level run is 20 m down: T = 50 - w * 20 = 50 + 0.8369 * 20 = 66.74 kN.
    level = result.segment_names.index("level")
    assert result.segment_end_tensions_kn[level] == pytest.approx(66.74, abs=0.01)
    assert result.peak_tension_kn == pytest.approx(66.74, abs=0.01)


def test_straight_segment_by_hand():
    """Floating pipe down the first tangent, mu 0.3, tau 0.2 kPa, no tail tension.

    Per metre: friction 0.3*0.8369*cos 12 = 0.24558; drag pi*0.5*0.2 = 0.31416;
    buoyancy resists going down: 0.8369*sin 12 = 0.17400. Sum 0.73374 * 43.64 m.
    """
    result = hdd_pull_force(PATH, PIPE, friction_factor=0.3, mud_shear_kpa=0.2)
    assert result.segment_end_tensions_kn[0] == pytest.approx(0.73374 * 43.64, abs=0.02)
    assert result.pull_force_kn == result.segment_end_tensions_kn[-1]


def test_result_does_not_depend_on_the_step():
    coarse, fine = (
        hdd_pull_force(PATH, PIPE, friction_factor=0.3, mud_shear_kpa=0.2, max_step_m=step)
        for step in (5.0, 0.25))
    assert coarse.pull_force_kn == pytest.approx(fine.pull_force_kn, rel=1e-6)


def test_heavy_pipe_that_runs_away_is_refused():
    full = HddPipe(0.5, 0.0125, 7850.0, 1200.0, ballast_density_kg_m3=1000.0,
                   ballast_fill_fraction=1.0)
    with pytest.raises(ValueError, match="compression"):
        hdd_pull_force(PATH, full, friction_factor=0.05, mud_shear_kpa=0.0)


def test_combined_stress_by_hand():
    """A = 0.0191441 m2: 1000 kN gives 52.24 MPa. Bending 2e5*0.5/(2*500) = 100 MPa.

    Hoop -0.5*0.5/(2*0.0125) = -10 MPa. Longitudinal 152.24 or -47.76 MPa.
    sqrt(152.24^2 + 1522.4 + 100) = 157.48 MPa governs; /300 = 0.5249.
    """
    stress = pullback_stress(PIPE, tension_kn=1000.0, bend_radius_m=500.0,
                             youngs_modulus_mpa=2e5, external_overpressure_mpa=0.5,
                             allowable_mpa=300.0)
    assert stress["tension_stress_mpa"] == pytest.approx(52.24, abs=0.01)
    assert stress["bending_stress_mpa"] == pytest.approx(100.0)
    assert stress["hoop_stress_mpa"] == pytest.approx(-10.0)
    assert stress["von_mises_mpa"] == pytest.approx(157.48, abs=0.01)
    assert stress["utilisation"] == pytest.approx(0.5249, abs=1e-4)


def test_straight_pipe_has_no_bending_and_no_default_limit():
    stress = pullback_stress(PIPE, tension_kn=100.0, bend_radius_m=math.inf,
                             youngs_modulus_mpa=2e5)
    assert stress["bending_stress_mpa"] == 0.0 and stress["utilisation"] is None
    assert stress["von_mises_mpa"] == pytest.approx(stress["tension_stress_mpa"])


@pytest.mark.parametrize("change,message", [
    ({"depth_m": 5.0}, "drop of the arc"), ({"rig_side_angle_deg": 90.0}, "below 90"),
    ({"bend_radius_m": 0.0}, "positive"), ({"level_length_m": -1.0}, "nonnegative"),
    ({"depth_m": math.nan}, "finite"), ({"depth_m": True}, "finite"),
])
def test_invalid_path_is_refused(change, message):
    values = dict(pipe_side_angle_deg=12.0, rig_side_angle_deg=10.0, depth_m=20.0,
                  bend_radius_m=500.0, level_length_m=300.0)
    with pytest.raises(ValueError, match=message):
        HddPath(**{**values, **change})


@pytest.mark.parametrize("change", [
    {"wall_thickness_m": 0.25}, {"ballast_fill_fraction": 1.1}, {"mud_density_kg_m3": 0.0},
])
def test_invalid_pipe_is_refused(change):
    values = dict(outer_diameter_m=0.5, wall_thickness_m=0.0125,
                  steel_density_kg_m3=7850.0, mud_density_kg_m3=1200.0)
    with pytest.raises(ValueError):
        HddPipe(**{**values, **change})


@pytest.mark.parametrize("change", [
    {"friction_factor": -0.1}, {"mud_shear_kpa": math.inf}, {"tail_tension_kn": True},
    {"max_step_m": 0.0},
])
def test_invalid_pull_inputs_are_refused(change):
    values = dict(friction_factor=0.3, mud_shear_kpa=0.2)
    with pytest.raises(ValueError):
        hdd_pull_force(PATH, PIPE, **{**values, **change})


@pytest.mark.parametrize("change", [
    {"tension_kn": -1.0}, {"bend_radius_m": 0.4}, {"bend_radius_m": math.nan},
    {"youngs_modulus_mpa": 0.0}, {"allowable_mpa": 0.0},
])
def test_invalid_stress_inputs_are_refused(change):
    values = dict(tension_kn=100.0, bend_radius_m=500.0, youngs_modulus_mpa=2e5)
    with pytest.raises(ValueError):
        pullback_stress(PIPE, **{**values, **change})
