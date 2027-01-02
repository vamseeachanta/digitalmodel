"""Steady pressure profile along the route (#7299).

Single-phase liquid, steady flow, Darcy-Weisbach friction with a caller friction
factor f and hydrostatic head (derived here, no clause cited):
    dp/dx = -f rho v^2 / (2 D_i) - rho g dz/dx
    p(x) = p_in - f rho v^2 / (2 D_i) x - rho g (z(x) - z(0))

Hand case: rho 800 kg/m3, m 20 kg/s, D_i 0.3239 - 2 x 0.0159 = 0.2921 m, f 0.02:
    A_i = pi/4 x 0.2921^2 = 0.067012064 m2
    v = 20 / (800 x 0.067012064) = 0.373067 m/s
    friction gradient = 0.02 x 800 x 0.373067^2 / (2 x 0.2921) = 3.811821 Pa/m
Route 0, 5, 10, 20 km at elevation -100, -150, -150, -50 m, inlet 10 MPa,
g 9.80665 m/s2 (standard gravity):
    p(5 km)  = 10e6 - 19 059.10 + 800 x 9.80665 x 50 = 10 373 206.90 Pa
    p(10 km) = 10e6 - 38 118.21 + 392 266.00       = 10 354 147.79 Pa
    p(20 km) = 10e6 - 76 236.41 - 392 266.00       =  9 531 497.59 Pa
"""
import math

import pytest

from digitalmodel.subsea.pipeline.global_buckling import PipeSection
from digitalmodel.subsea.pipeline.global_buckling.route_profile import (
    restrained_force_profile,
    steady_pressure_profile,
    steady_temperature_profile,
)

DISTANCES = [0.0, 5000.0, 10000.0, 20000.0]
ELEVATIONS = [-100.0, -150.0, -150.0, -50.0]
LIQUID = {"inlet_pressure_pa": 10e6, "density_kg_m3": 800.0, "mass_flow_kg_s": 20.0,
          "internal_diameter_m": 0.2921, "darcy_friction_factor": 0.02}


def test_hand_pressures():
    out = steady_pressure_profile(DISTANCES, ELEVATIONS, **LIQUID)
    assert out["velocity_m_s"] == pytest.approx(0.3730672, rel=1e-6)
    assert out["friction_gradient_pa_m"] == pytest.approx(3.8118206, rel=1e-7)
    assert out["pressure_pa"] == pytest.approx(
        [10e6, 10373206.90, 10354147.79, 9531497.59], abs=0.01)
    assert out["distance_m"] == DISTANCES
    assert "derived here" in out["basis"]


def test_flat_route_drops_linearly_and_zero_friction_is_hydrostatic():
    flat = steady_pressure_profile([0.0, 1000.0], [0.0, 0.0], **LIQUID)
    assert flat["pressure_pa"][1] == pytest.approx(10e6 - 3811.8206, rel=1e-9)
    still = steady_pressure_profile([0.0, 1000.0], [0.0, -10.0],
                                    **{**LIQUID, "darcy_friction_factor": 0.0})
    assert still["pressure_pa"][1] == pytest.approx(10e6 + 800 * 9.80665 * 10, rel=1e-12)


def test_pressures_feed_the_restrained_force_per_point():
    pipe = PipeSection.from_dimensions(e_modulus_pa=207e9, od_m=0.3239, wt_m=0.0159,
                                       submerged_weight_N_m=900.0)
    temps = steady_temperature_profile(
        DISTANCES, inlet_temperature_c=90.0, ambient_temperature_c=4.0,
        mass_flow_kg_s=20.0, specific_heat_j_kg_k=2200.0, overall_u_w_m2k=2.5,
        reference_diameter_m=0.3239)
    pressures = steady_pressure_profile(DISTANCES, ELEVATIONS, **LIQUID)
    out = restrained_force_profile(pipe, temps, installation_temperature_c=4.0,
                                   internal_pressure_pa=pressures["pressure_pa"])
    assert out["internal_pressure_pa"] == pressures["pressure_pa"]
    assert "per point" in out["basis"]


def test_pressure_below_zero_is_refused_by_point():
    with pytest.raises(ValueError, match="below zero at distance_m 20000"):
        steady_pressure_profile(DISTANCES, ELEVATIONS,
                                **{**LIQUID, "inlet_pressure_pa": 400e3})


@pytest.mark.parametrize("key,value", [
    ("density_kg_m3", 0.0), ("mass_flow_kg_s", -1.0), ("internal_diameter_m", math.nan),
    ("darcy_friction_factor", -0.01), ("inlet_pressure_pa", math.inf),
    ("inlet_pressure_pa", -1.0),
])
def test_invalid_inputs_are_refused(key, value):
    with pytest.raises(ValueError, match=key):
        steady_pressure_profile(DISTANCES, ELEVATIONS, **{**LIQUID, key: value})


def test_elevation_needs_one_value_per_distance():
    with pytest.raises(ValueError, match="elevation_m"):
        steady_pressure_profile(DISTANCES, ELEVATIONS[:3], **LIQUID)
    with pytest.raises(ValueError, match="elevation_m"):
        steady_pressure_profile(DISTANCES, [0.0, math.nan, 0.0, 0.0], **LIQUID)
