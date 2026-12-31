# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Hand integration and kinematic identities; no empirical force is inferred."""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.added_resistance import (
    OperatingPoint,
    RegularWaves,
    Ship,
    Status,
)
from digitalmodel.hydrodynamics.added_resistance.energy import (
    complex_vector,
    radiated_energy_table,
    relative_vertical_velocity,
    sectional_energy,
    wave_frequencies,
)


def test_three_section_hand_integration():
    """Independent harmonic work calculation, x = [0,2,4] m.

    b = [2,4,2] N s/m² and velocity amplitudes = [1,2i,-1] m/s.
    b|v|² = [2,16,2] N/s; trapezoids = 18+18 = 36 W before
    the harmonic average <cos²> = 1/2: P = 18 W.
    At encounter frequency pi rad/s, period = 2 s, E = 36 J.
    Identity: E * omega_e / (2*pi) = P, from integral of b*v(t)².
    """
    result = sectional_energy([0, 2, 4], [2, 4, 2], [1, 2j, -1], math.pi)
    assert result.mean_power_w == pytest.approx(18)
    assert result.energy_per_cycle_j == pytest.approx(36)
    assert result.energy_per_cycle_j * math.pi / (2 * math.pi) == pytest.approx(18)


def test_relative_velocity_uses_complex_phase_and_pitch_sign():
    """With exp(i*omega_e*t), velocity is i*omega_e*(h+x*p)*a - w*a.

    x=[-1,0,1], h=i m/m, p=1 rad/m, omega_e=2, a=3 m,
    w=[1,1,1] m/s per metre. Result: [-9-6i,-9,-9+6i] m/s.
    x is forward from the RAO origin; positive pitch raises the bow.
    """
    velocity = relative_vertical_velocity(
        [-1, 0, 1], 3, 2, 1j, 1, [1, 1, 1], speed_m_s=0
    )
    assert velocity == pytest.approx([-9 - 6j, -9, -9 + 6j])


@pytest.mark.parametrize(
    "damping,velocity", [([0, 0, 0], [1, 2, 3]), ([1, 2, 3], [0, 0, 0])]
)
def test_zero_energy_controls(damping, velocity):
    assert sectional_energy([-1, 0, 1], damping, velocity, 1).mean_power_w == 0


@pytest.mark.parametrize(
    "x,b,v,frequency",
    [
        ([0], [1], [1], 1),
        ([0, 0], [1, 1], [1, 1], 1),
        ([1, 0], [1, 1], [1, 1], 1),
        ([0, 1], [-1, 1], [1, 1], 1),
        ([0, 1], [1], [1, 1], 1),
        ([0, 1], [1, 1], [complex(float("nan"), 1), 1], 1),
        ([0, 1], [1, 1], [1, 1], 0),
    ],
)
def test_invalid_energy_inputs(x, b, v, frequency):
    with pytest.raises(ValueError):
        sectional_energy(x, b, v, frequency)


@pytest.mark.parametrize("heading", [0, 30, 90, 180])
def test_table_without_sectional_data_never_produces_zero_force(heading):
    """The table takes no sectional damping or added mass, so no force."""
    rows = radiated_energy_table(
        Ship(100, 20, 80, 6, 1000, 10),
        OperatingPoint(5, heading),
        RegularWaves([50, 100], [1, 2]),
        heave_rao=[0j, 0j],
        pitch_rao_rad_per_m=[0j, 0j],
    )
    assert len(rows) == 2
    assert all(row.status == Status.NOT_EVALUATED for row in rows)
    assert all(row.resistance_n is None and row.transfer is None for row in rows)
    assert all("radiated_energy_resistance" in row.reason for row in rows)


def test_radiated_raos_are_required_and_validated():
    args = Ship(100, 20, 80, 6, 1000, 10), OperatingPoint(5, 0), RegularWaves([50], [1])
    with pytest.raises(TypeError):
        radiated_energy_table(*args)
    with pytest.raises(ValueError):
        radiated_energy_table(*args, heave_rao=[0j, 0j], pitch_rao_rad_per_m=[0j])
    with pytest.raises(ValueError):
        radiated_energy_table(*args, heave_rao=[float("inf")], pitch_rao_rad_per_m=[0j])


X, B, V = [0, 2, 4], [2, 4, 2], [1, 2j, -1]
# g = 4 m/s² and lambda = 2*pi m give k = 1 rad/m and omega = sqrt(4*1) = 2 rad/s.
WAVE = {"wavelength_m": 2 * math.pi, "gravity_m_s2": 4}


@pytest.mark.parametrize(
    "added_mass,speed,heading,expected",
    [
        # m = 0: d' = b; b|v|² = [2,16,2]; trapezoids 18+18 = 36.
        # omega_e = 2 + 1*1*cos(0) = 3; R = 1*1/(2*3)*36 = 6 N.
        ([0, 0, 0], 1, 0, 6.0),
        # dm/dx = 0.5 exactly (linear); d' = b - 1*0.5 = [1.5,3.5,1.5];
        # d'|v|² = [1.5,14,1.5]; integral 15.5+15.5 = 31; R = 31/6 N.
        ([0, 1, 2], 1, 0, 31 / 6),
        # cos(60) = 0.5: omega_e = 2 + 0.5 = 2.5; R = 0.5/(2*2.5)*31 = 3.1 N.
        ([0, 1, 2], 1, 60, 3.1),
        # U = 0 drops the added-mass term: d' = b, omega_e = 2, R = 36/4 = 9 N.
        ([0, 1, 2], 0, 0, 9.0),
    ],
)
def test_radiated_resistance_hand_values(added_mass, speed, heading, expected):
    """Bordogna (2013) eq. (A.57) with (A.52): independent hand arithmetic."""
    from digitalmodel.hydrodynamics.added_resistance import radiated_energy_resistance

    result = radiated_energy_resistance(
        X, B, added_mass, V, speed_m_s=speed, heading_deg=heading, **WAVE
    )
    assert result == pytest.approx(expected, rel=1e-12, abs=0)


@pytest.mark.parametrize("speed,heading", [(0, 0), (1.5, 0), (1.5, -45), (3, 80)])
def test_radiated_resistance_is_cycle_energy_over_apparent_wavelength(speed, heading):
    """Eq. (A.56): R = E*cos(beta)/lambda, E from sectional_energy (m = 0)."""
    from digitalmodel.hydrodynamics.added_resistance import radiated_energy_resistance
    from digitalmodel.hydrodynamics.added_resistance.energy import wave_frequencies

    ship = Ship(100, 20, 80, 6, 1000, 4)
    _, encounter = wave_frequencies(ship, OperatingPoint(speed, heading), 2 * math.pi)
    energy = sectional_energy(X, B, V, encounter).energy_per_cycle_j
    result = radiated_energy_resistance(
        X, B, [0, 0, 0], V, speed_m_s=speed, heading_deg=heading, **WAVE
    )
    expected = energy * math.cos(math.radians(heading)) / (2 * math.pi)
    assert result == pytest.approx(expected, rel=1e-12, abs=0)


def test_relative_velocity_forward_speed_term():
    """D/Dt = d/dt - U d/dx on h + x*p adds -U*p: a*U*p = 3*2*1 = 6 m/s.

    The zero-speed result [-9-6i,-9,-9+6i] becomes [-15-6i,-15,-15+6i].
    """
    velocity = relative_vertical_velocity(
        [-1, 0, 1], 3, 2, 1j, 1, [1, 1, 1], speed_m_s=2
    )
    assert velocity == pytest.approx([-15 - 6j, -15, -15 + 6j], rel=1e-12, abs=0)


def test_radiated_resistance_accepts_numpy_integers():
    from digitalmodel.hydrodynamics.added_resistance import radiated_energy_resistance

    result = radiated_energy_resistance(
        np.array(X, dtype=np.int32), np.array(B, dtype=np.int32),
        np.array([0, 1, 2], dtype=np.int64), np.array(V, dtype=np.complex64),
        wavelength_m=np.float64(2 * math.pi), speed_m_s=np.int32(1),
        heading_deg=np.int64(0), gravity_m_s2=np.int32(4),
    )
    assert result == pytest.approx(31 / 6, rel=1e-6, abs=0)


BAD_SCALARS = [True, np.bool_(True), float("nan"), None, 1j, "1",
               datetime.timedelta(1), np.datetime64("2020-01-01")]
BAD_ARRAYS = [[True, 1, 2], [0, float("nan"), 4], [float("nan")] * 3, [0, None, 4],
              ["0", "2", "4"], [0, 2j, 4], np.array([0, 2, 4], dtype="m8[s]"),
              np.ma.array([0, 2, 4], mask=[0, 1, 0])]
BAD_VELOCITIES = [[True, 1, 1], [None, 1, 1], ["1", "1", "1"],
                  [complex(float("nan"), 1), 1, 1], [float("nan")] * 3,
                  np.ma.array([1, 2, 3], mask=[0, 1, 0], dtype=complex),
                  np.array(["2020-01-01"] * 3, dtype="M8[D]")]
GOOD = {"section_x_m": X, "damping_n_s_m2": B, "added_mass_kg_m": [0, 1, 2],
        "relative_velocity_m_s": V, "wavelength_m": 6.0, "speed_m_s": 1.0,
        "heading_deg": 0.0, "gravity_m_s2": 4.0}
MATCH = {"section_x_m": "section positions", "damping_n_s_m2": "sectional damping",
         "added_mass_kg_m": "sectional added mass", "relative_velocity_m_s": "relative velocity",
         "wavelength_m": "wavelength", "speed_m_s": "speed", "heading_deg": "heading",
         "gravity_m_s2": "gravity"}
BAD_CASES = [(name, bad) for name in list(MATCH)[4:] for bad in BAD_SCALARS] + [
    (name, bad) for name in list(MATCH)[:3] for bad in BAD_ARRAYS] + [
    ("relative_velocity_m_s", bad) for bad in BAD_VELOCITIES] + [
    ("heading_deg", 90), ("heading_deg", -90), ("heading_deg", 180),
    ("speed_m_s", -1.0), ("wavelength_m", 0.0), ("gravity_m_s2", -4.0),
    ("damping_n_s_m2", [2, -4, 2])]


@pytest.mark.parametrize("name,bad", BAD_CASES)
def test_radiated_resistance_refuses_bad_inputs(name, bad):
    from digitalmodel.hydrodynamics.added_resistance import radiated_energy_resistance

    args = dict(GOOD, **{name: bad})
    with pytest.raises((TypeError, ValueError), match=MATCH[name]):
        radiated_energy_resistance(**args)


@pytest.mark.parametrize("index,name", [(1, "wave amplitude"), (2, "encounter frequency")])
@pytest.mark.parametrize("bad", BAD_SCALARS)
def test_relative_velocity_refuses_bad_scalars(index, name, bad):
    args = [[-1, 0, 1], 3, 2, 1j, 1, [1, 1, 1]]
    args[index] = bad
    with pytest.raises((TypeError, ValueError), match=name):
        relative_vertical_velocity(*args, speed_m_s=0)
    with pytest.raises((TypeError, ValueError), match="speed"):
        relative_vertical_velocity([-1, 0, 1], 3, 2, 1j, 1, [1, 1, 1], speed_m_s=bad)


@pytest.mark.parametrize("bad", BAD_VELOCITIES)
def test_complex_inputs_refuse_booleans_text_masks_and_times(bad):
    with pytest.raises((TypeError, ValueError), match="incident velocity RAO"):
        relative_vertical_velocity([-1, 0, 1], 3, 2, 1j, 1, bad, speed_m_s=0)
    item = bad[1] if np.ma.isMaskedArray(bad) else bad[0]  # bad[1] is np.ma.masked
    with pytest.raises((TypeError, ValueError), match="motion RAOs"):
        relative_vertical_velocity([-1, 0, 1], 3, 2, item, 1, [1, 1, 1], speed_m_s=0)
    with pytest.raises((TypeError, ValueError), match="relative velocity"):
        sectional_energy([0, 2, 4], [2, 4, 2], bad, 1)


@pytest.mark.parametrize("bad", BAD_ARRAYS)
def test_sectional_energy_refuses_bad_arrays(bad):
    with pytest.raises((TypeError, ValueError), match="section positions"):
        sectional_energy(bad, [2, 4, 2], [1, 1, 1], 1)
    with pytest.raises((TypeError, ValueError), match="sectional damping"):
        sectional_energy([0, 2, 4], bad, [1, 1, 1], 1)


@pytest.mark.parametrize("bad", [*BAD_SCALARS, float("inf"), 0, -1, 1e-320])
def test_wave_frequencies_reject_invalid_wavelength(bad):
    with pytest.raises((TypeError, ValueError), match="wavelength|frequency"):
        wave_frequencies(Ship(100, 20, 80, 6, 1000, 4), OperatingPoint(1, 0), bad)


def test_signed_encounter_frequency():
    # MIT Marine Hydrodynamics (2005) lecture 20 §6.2.4 (6), deep water.
    # k=1, omega=2. Following seas at U=3 give omega_e=2-3=-1.
    ship = Ship(100, 20, 80, 6, 1000, 4)
    assert wave_frequencies(ship, OperatingPoint(3, 180), 2 * math.pi) == (2, -1)


@pytest.mark.parametrize("count", [True, np.bool_(True), None, "1", 1.0, 0, -1])
def test_complex_vector_requires_positive_integer_count(count):
    with pytest.raises(ValueError, match="count"):
        complex_vector([1j], count, "motion")


def test_nonfinite_derived_quantities_are_refused():
    from digitalmodel.hydrodynamics.added_resistance import radiated_energy_resistance

    with pytest.raises(ValueError, match="cycle"):
        sectional_energy(X, B, V, 1e-310)
    with pytest.raises(ValueError, match="velocity"):
        relative_vertical_velocity(X, 1e308, 3, 1, 1, V, speed_m_s=0)
    # Overflow in g*k used to produce a plausible zero force.
    with pytest.raises(ValueError, match="frequency"):
        radiated_energy_resistance(**dict(GOOD, wavelength_m=1, gravity_m_s2=1e308))
