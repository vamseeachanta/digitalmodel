"""Steady temperature profile along the route and its restrained force (#7299).

Steady single-phase energy balance on a pipe element (derived here, no clause):
    m cp dT/dx = -U pi D (T - Ta)  =>  T(x) = Ta + (Ti - Ta) exp(-x / Ld),
    Ld = m cp / (U pi D)

Hand case: m 20 kg/s, cp 2200 J/(kg K), U 2.5 W/(m2 K) on D 0.3239 m:
    Ld = 44 000 / (2.5 pi 0.3239) = 17 296.246 m
Ti 90 C, Ta 4 C:
    T(5 km) = 4 + 86 exp(-0.289080) = 68.409892 C
    T(10 km) = 52.239932 C;  T(20 km) = 31.059198 C
Restrained force at 10 km, installed at 4 C, 10 MPa, nu 0.3 (OD 0.3239, WT 0.0159,
E 207 GPa, alpha 1.17e-5):
    A = 0.015385008 m2, EA = 3.184697e9 N, A_i = 0.067012064 m2
    S = EA alpha 48.239932 + 10e6 x 0.067012064 x 0.4 = 1 797 465.7 + 268 048.3
      = 2 065 513.9 N
"""
import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.global_buckling import PipeSection
from digitalmodel.subsea.pipeline.global_buckling.route_profile import (
    restrained_force_profile,
    steady_temperature_profile,
)

FLOW = {"mass_flow_kg_s": 20.0, "specific_heat_j_kg_k": 2200.0,
        "overall_u_w_m2k": 2.5, "reference_diameter_m": 0.3239}


def _profile(distances):
    return steady_temperature_profile(distances, inlet_temperature_c=90.0,
                                      ambient_temperature_c=4.0, **FLOW)


def test_hand_temperatures():
    out = _profile([0.0, 5000.0, 10000.0, 20000.0])
    assert out["decay_length_m"] == pytest.approx(17296.2457, rel=1e-8)
    assert out["temperature_c"] == pytest.approx(
        [90.0, 68.409892, 52.239932, 31.059198], rel=1e-7)
    assert out["distance_m"] == [0.0, 5000.0, 10000.0, 20000.0]
    assert "derived here" in out["basis"]


def test_cold_inlet_warms_towards_ambient():
    cold = steady_temperature_profile([0.0, 1e6], inlet_temperature_c=-10.0,
                                      ambient_temperature_c=4.0, **FLOW)
    assert cold["temperature_c"][1] == pytest.approx(4.0, abs=1e-9)
    assert cold["temperature_c"][0] == -10.0


@pytest.mark.parametrize("key,value", [
    ("mass_flow_kg_s", 0.0), ("specific_heat_j_kg_k", -1.0),
    ("overall_u_w_m2k", math.nan), ("reference_diameter_m", math.inf),
])
def test_invalid_flow_inputs_are_refused(key, value):
    with pytest.raises(ValueError):
        steady_temperature_profile([0.0], inlet_temperature_c=90.0,
                                   ambient_temperature_c=4.0, **{**FLOW, key: value})


@pytest.mark.parametrize("distances", [[], [0.0, -1.0], [10.0, 5.0], [math.nan]])
def test_bad_distances_are_refused(distances):
    with pytest.raises(ValueError):
        _profile(distances)


def test_restrained_force_hand_value():
    pipe = PipeSection.from_dimensions(e_modulus_pa=207e9, od_m=0.3239, wt_m=0.0159,
                                       submerged_weight_N_m=900.0)
    temps = _profile([0.0, 10000.0])
    out = restrained_force_profile(pipe, temps, installation_temperature_c=4.0,
                                   internal_pressure_pa=10e6, poisson_ratio=0.3)
    assert out["temperature_rise_k"][1] == pytest.approx(48.239932, rel=1e-7)
    assert out["restrained_force_n"][1] == pytest.approx(2065513.9, rel=1e-7)
    assert out["restrained_force_n"][0] > out["restrained_force_n"][1]
    assert out["distance_m"] == [0.0, 10000.0]


def test_profile_below_installation_temperature_is_refused():
    pipe = PipeSection.from_dimensions(e_modulus_pa=207e9, od_m=0.3239, wt_m=0.0159,
                                       submerged_weight_N_m=900.0)
    temps = _profile([0.0, 20000.0])
    with pytest.raises(ValueError, match="installation"):
        restrained_force_profile(pipe, temps, installation_temperature_c=40.0)


def _pipe():
    return PipeSection.from_dimensions(e_modulus_pa=207e9, od_m=0.3239, wt_m=0.0159,
                                       submerged_weight_N_m=900.0)


def test_restrained_force_basis_floors_net_tension():
    temps = steady_temperature_profile([0.0], inlet_temperature_c=5.0,
                                       ambient_temperature_c=4.0, **FLOW)
    # At 1 K the thermal compression is 37,260.95 N, less than the lay tension.
    out = restrained_force_profile(_pipe(), temps, installation_temperature_c=4.0,
                                   residual_lay_tension_N=50_000.0)
    assert out["restrained_force_n"] == [0.0]
    formula = "max(0, EA alpha dT + p_i A_i (1 - 2 nu) - H)"
    assert formula in out["basis"]
    assert formula in restrained_force_profile.__doc__


# Internal pressure per route point (#7299, pressure profile).
# Same pipe; EA = 3.184697e9 N, alpha 1.17e-5, A_i = 0.067012064 m2, nu 0.3:
#   inlet (rise 86 K), 12 MPa: S = EA alpha 86 + 12e6 A_i 0.4 = 3 526 099.59 N
#   10 km (rise 48.239932 K), 8 MPa: S = 1 797 465.7 + 214 438.6 = 2 011 904.29 N
def test_pressure_per_point_hand_values():
    out = restrained_force_profile(_pipe(), _profile([0.0, 10000.0]),
                                   installation_temperature_c=4.0,
                                   internal_pressure_pa=[12e6, 8e6], poisson_ratio=0.3)
    assert out["restrained_force_n"] == pytest.approx([3526099.59, 2011904.29], rel=1e-8)
    assert out["internal_pressure_pa"] == [12e6, 8e6]
    assert "per point" in out["basis"]


def test_constant_pressure_is_listed_per_point():
    out = restrained_force_profile(_pipe(), _profile([0.0, 10000.0]),
                                   installation_temperature_c=4.0,
                                   internal_pressure_pa=10e6)
    assert out["internal_pressure_pa"] == [10e6, 10e6]
    assert out["restrained_force_n"][1] == pytest.approx(2065513.9, rel=1e-7)


@pytest.mark.parametrize("pressure", [[10e6], [10e6, 9e6, 8e6], [10e6, math.nan],
                                      [10e6, -1.0], [10e6, True], []])
def test_bad_pressure_profiles_are_refused(pressure):
    with pytest.raises(ValueError):
        restrained_force_profile(_pipe(), _profile([0.0, 10000.0]),
                                 installation_temperature_c=4.0,
                                 internal_pressure_pa=pressure)


@pytest.mark.parametrize("temps", [[90, False], [90, None], [90, "52"], None,
                                   {0: 90, 10000: 52}])
def test_temperatures_must_be_ordered_readings(temps):
    profile = _profile([0, 10000])
    profile["temperature_c"] = temps
    with pytest.raises(ValueError, match="temperature_c"):
        restrained_force_profile(_pipe(), profile, installation_temperature_c=0)


@pytest.mark.parametrize("distances", [[0], [0, math.nan], [0, True], [10000, 0], None])
def test_force_needs_a_valid_station_for_each_temperature(distances):
    profile = _profile([0, 10000])
    profile["distance_m"] = distances
    with pytest.raises(ValueError, match="distance_m"):
        restrained_force_profile(_pipe(), profile, installation_temperature_c=0)


@pytest.mark.parametrize("profile", [None, {}, {"temperature_c": [90], "distance_m": [0]}])
def test_missing_profile_data_is_refused(profile):
    with pytest.raises(ValueError, match="temperature_profile"):
        restrained_force_profile(_pipe(), profile, installation_temperature_c=0)


@pytest.mark.parametrize("key", ["distance_m", "temperature_c", "internal_pressure_pa"])
def test_encoded_digits_are_not_route_readings(key):
    profile = _profile([0, 10000])
    kwargs = {}
    target = kwargs if key == "internal_pressure_pa" else profile
    target[key] = bytearray(b"12")  # byte codes 49 and 50
    with pytest.raises(ValueError, match=key):
        restrained_force_profile(_pipe(), profile, installation_temperature_c=0, **kwargs)


@pytest.mark.parametrize("key", ["ambient_temperature_c", "inlet_temperature_c"])
def test_route_temperature_below_absolute_zero(key):
    inputs = dict(FLOW, ambient_temperature_c=4, inlet_temperature_c=90)
    inputs[key] = -999  # -725.85 K
    with pytest.raises(ValueError, match=key):
        steady_temperature_profile([0, 10000], **inputs)


def test_force_rejects_impossible_absolute_temperatures():
    profile = _profile([0, 10000])
    with pytest.raises(ValueError, match="installation_temperature_c"):
        restrained_force_profile(_pipe(), profile, installation_temperature_c=-999)


@pytest.mark.parametrize("pressure", [
    {0: 12e6, 10000: 8e6}, {0: None, 10000: None}, {12e6, 8e6}, frozenset([12e6, 8e6]),
])
def test_pressure_profile_requires_ordered_values(pressure):
    with pytest.raises(ValueError, match="internal_pressure_pa"):
        restrained_force_profile(_pipe(), _profile([0, 10000]),
                                 installation_temperature_c=4, internal_pressure_pa=pressure)


def test_zero_dimensional_pressure_is_constant():
    out = restrained_force_profile(_pipe(), _profile([0, 10000]),
                                   installation_temperature_c=4, internal_pressure_pa=np.asarray(10e6))
    assert out["internal_pressure_pa"] == [10e6, 10e6]
    assert "constant internal pressure" in out["basis"]
    assert out["restrained_force_n"] == pytest.approx([3472489.94, 2065513.94], rel=1e-8)
