# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Gerritsma-Beukelman radiated-energy added resistance from supplied sectional data.

The force conversion is taken from a public restatement of the 1972 method
(see radiated_energy_resistance). Sectional damping, added mass and motions
come from the caller; no strip-theory solver runs here.
"""

from dataclasses import dataclass
from math import cos, isfinite, pi, radians, sqrt
from typing import Sequence

import numpy as np

from digitalmodel.common import validate as _v

from .models import OperatingPoint, RegularWaves, ResistanceRow, Ship, Status

_trapezoid = getattr(np, "trapezoid", None) or np.trapz


def signed_sections(values: Sequence[float]) -> np.ndarray:
    x = _v.finite_values("section positions", values)
    if x.ndim != 1 or len(x) < 2 or np.any(np.diff(x) <= 0):
        raise ValueError(
            "section positions must be finite, strictly increasing, and have at least two points"
        )
    return x


def complex_vector(values: Sequence[complex], count: int, name: str) -> np.ndarray:
    """Real or complex entries; booleans, text, None, times and masks are refused."""
    if isinstance(count, bool) or not isinstance(count, (int, np.integer)) or count < 1:
        raise ValueError(f"{name} count must be a positive integer")
    if np.ma.isMaskedArray(values) and np.ma.getmask(values).any():
        raise ValueError(f"{name} must not have masked entries")
    if np.ndim(values) != 1 or len(values) != count:
        raise ValueError(f"{name} must be a finite complex vector of length {count}")
    for item in values:
        complex_item = isinstance(item, (complex, np.complexfloating))
        for part in (item.real, item.imag) if complex_item else (item,):
            _v.finite(name, part)
    return np.asarray(values, dtype=complex)


@dataclass(frozen=True)
class SectionalEnergy:
    mean_power_w: float
    energy_per_cycle_j: float


def sectional_energy(
    section_x_m: Sequence[float],
    damping_n_s_m2: Sequence[float],
    relative_velocity_m_s: Sequence[complex],
    encounter_rad_s: float,
) -> SectionalEnergy:
    """Integrate harmonic sectional work with trapezoidal spatial quadrature.

    Identity derived directly from v(t)=Re(v_hat*exp(i*omega_e*t)):
    <v(t)^2>=|v_hat|^2/2, P=integral b*|v_hat|^2/2 dx,
    E_cycle=P*(2*pi/omega_e), hence E_cycle*omega_e/(2*pi)=P.
    The factor 1/2 is the analytic integral of cos² over one cycle, not an
    empirical coefficient. Damping is per unit length; there is no density
    multiplier or default damping. End sections should bound the wetted hull.
    Domain: finite real sections, nonnegative damping, positive frequency.
    """
    x = signed_sections(section_x_m)
    encounter_rad_s = _v.positive("encounter frequency", encounter_rad_s)
    b = _v.non_negative_values("sectional damping", damping_n_s_m2)
    v = complex_vector(relative_velocity_m_s, len(x), "relative velocity")
    if b.shape != x.shape:
        raise ValueError("sectional damping must match sections")
    power = float(_trapezoid(b * np.abs(v) ** 2, x) / 2)
    if not isfinite(power):
        raise ValueError("sectional power overflowed")
    cycle = power * 2 * pi / encounter_rad_s
    if not isfinite(cycle):
        raise ValueError("sectional energy per cycle overflowed")
    return SectionalEnergy(power, cycle)


def relative_vertical_velocity(
    section_x_m: Sequence[float],
    amplitude_m: float,
    encounter_rad_s: float,
    heave_rao: complex,
    pitch_rao_rad_per_m: complex,
    incident_vertical_velocity_rao: Sequence[complex],
    *,
    speed_m_s: float,
) -> np.ndarray:
    """Hull vertical velocity seen by the water minus local wave velocity.

    x is forward from the common RAO origin; positive pitch raises the bow.
    RAOs use exp(i*omega_e*t), heave in m/m and pitch in rad/m. A station at
    x moving at speed U has D/Dt = d/dt - U*d/dx, so its vertical velocity is
    a*(i*omega_e*(h+x*p) - U*p), matching the -Vs*theta term of Bordogna
    (2013) eq. (A.53) in that source's axes. Incident velocities are
    complex m/s per metre of wave amplitude, at the same sections and phase
    origin; the caller supplies their depth attenuation.
    Domain: amplitude and encounter frequency positive, speed nonnegative,
    all finite reals; RAOs finite real or complex.
    """
    x = signed_sections(section_x_m)
    amplitude_m = _v.positive("wave amplitude", amplitude_m)
    encounter_rad_s = _v.positive("encounter frequency", encounter_rad_s)
    speed_m_s = _v.non_negative("speed", speed_m_s)
    h, p = complex_vector([heave_rao, pitch_rao_rad_per_m], 2, "motion RAOs")
    wave = complex_vector(
        incident_vertical_velocity_rao, len(x), "incident velocity RAO"
    )
    with np.errstate(over="ignore", invalid="ignore"):
        velocity = amplitude_m * (1j * encounter_rad_s * (h + x * p) - speed_m_s * p - wave)
    if not np.all(np.isfinite(velocity)):
        raise ValueError("relative vertical velocity overflowed")
    return velocity


def _frequencies(k, gravity, speed, cos_beta):
    omega = sqrt(gravity * k)
    encounter = omega + k * speed * cos_beta
    if not isfinite(omega) or omega <= 0 or not isfinite(encounter):
        raise ValueError("wave or encounter frequency outside numerical range")
    return omega, encounter


def radiated_energy_resistance(
    section_x_m: Sequence[float],
    damping_n_s_m2: Sequence[float],
    added_mass_kg_m: Sequence[float],
    relative_velocity_m_s: Sequence[complex],
    *,
    wavelength_m: float,
    speed_m_s: float,
    heading_deg: float,
    gravity_m_s2: float,
) -> float:
    """Mean added resistance in one regular wave, N (Gerritsma and Beukelman 1972).

    Equations from G. Bordogna (2013), TU Delft MSc thesis, Appendix A.2:
    d' = b - U*dm/dx (A.52), with b and m the sectional heave damping and
    added mass; E = (pi/omega_e)*integral(d'*|v|^2 dx) per encounter period
    (A.55); E = R*lambda/cos(beta) (A.56). Hence (A.57):
    R = k*cos(beta)/(2*omega_e)*integral(d'*|v|^2 dx). The source's mu is
    180 degrees in head seas, so -cos(mu) = cos(beta) for beta from the bow.
    Head seas are the 1972 case; the bow-oblique cosine factor follows (A.57)
    and its range is assumed, as the 1972 text was not read. Beam and following
    seas are refused. k = 2*pi/lambda, deep water, omega_e = omega + k*U*cos(beta)
    as in wave_frequencies. dm/dx is numpy.gradient (second order inside,
    first order at the ends), a numerical choice. x is forward, strictly
    increasing; v is from relative_vertical_velocity at the same omega_e.
    The result is returned as computed and is negative where U*dm/dx outweighs b.
    Domain: wavelength and gravity positive, speed nonnegative, heading in
    (-90, 90) degrees, damping nonnegative, added mass finite, all real.
    """
    x = signed_sections(section_x_m)
    b = _v.non_negative_values("sectional damping", damping_n_s_m2)
    m = _v.finite_values("sectional added mass", added_mass_kg_m)
    v = complex_vector(relative_velocity_m_s, len(x), "relative velocity")
    if b.shape != x.shape or m.shape != x.shape:
        raise ValueError("sectional damping and added mass must match sections")
    wavelength_m = _v.positive("wavelength", wavelength_m)
    speed_m_s = _v.non_negative("speed", speed_m_s)
    heading = _v.in_range(
        "heading", heading_deg, -90, 90, low_inclusive=False, high_inclusive=False
    )
    gravity_m_s2 = _v.positive("gravity", gravity_m_s2)
    k = 2 * pi / wavelength_m
    cos_beta = cos(radians(heading))
    _, encounter = _frequencies(k, gravity_m_s2, speed_m_s, cos_beta)
    corrected = b - speed_m_s * np.gradient(m, x)
    resistance = k * cos_beta / encounter * 0.5 * float(
        _trapezoid(corrected * np.abs(v) ** 2, x)
    )
    if not isfinite(resistance):
        raise ValueError("radiated-energy resistance overflowed")
    return resistance


def wave_frequencies(
    ship: Ship, point: OperatingPoint, wavelength_m: float
) -> tuple[float, float]:
    """Deep-water dispersion and signed Doppler shift; no encounter spectrum.

    Source for omega²=g*k: repository capytaine/screening.py,
    finite_depth_wave_number docstring, MIT Marine Hydrodynamics (2005),
    Lecture 20, section 6.2.4, equation (6), deep-water limit.
    k=2*pi/lambda is the definition of radian wavenumber. With waves coming
    from heading beta, differentiating phase along the ship path adds
    k*U*cos(beta); head seas here are zero, unlike propagation-angle readers.
    """
    k = 2 * pi / _v.positive("wavelength", wavelength_m)
    return _frequencies(k, ship.gravity_m_s2, point.speed_m_s, cos(radians(point.heading_deg)))


def radiated_energy_table(
    ship: Ship,
    point: OperatingPoint,
    waves: RegularWaves,
    *,
    heave_rao: Sequence[complex],
    pitch_rao_rad_per_m: Sequence[complex],
) -> list[ResistanceRow]:
    """Rows stay NOT_EVALUATED: the table takes no sectional data.

    Reference: International Shipbuilding Progress 19 (1972), 217,
    'Analysis of the resistance increase in waves of a fast cargo ship',
    pages 285–293, as listed in ITTC 7.5-02-07-02.8 (2024), bibliography.
    Supplied RAOs are checked but not used to claim a resistance prediction.
    Call radiated_energy_resistance per wave with sectional damping, added
    mass and relative velocities.
    """
    count = len(waves.wavelength_m)
    complex_vector(heave_rao, count, "heave RAO")
    complex_vector(pitch_rao_rad_per_m, count, "pitch RAO")
    rows = []
    for wavelength, amplitude in zip(waves.wavelength_m, waves.amplitude_m):
        omega, encounter = wave_frequencies(ship, point, wavelength)
        rows.append(
            ResistanceRow(
                wavelength,
                amplitude,
                omega,
                encounter,
                Status.NOT_EVALUATED,
                None,
                None,
                "Needs sectional damping, added mass and incident velocities; use radiated_energy_resistance per wave.",
                "radiated-energy sectional-data gap",
                point.speed_m_s,
                point.heading_deg,
            )
        )
    return rows
