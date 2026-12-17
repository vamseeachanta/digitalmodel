"""Wave layer: linear wave kinematics and Morison load on a vertical cylinder.

The dispersion relation is solved by the shared solver in
:func:`digitalmodel.subsea.pipeline.free_span.wave_velocity.solve_dispersion`.

Linear (Airy) theory, integrated from the seabed to still water level (no
stretching to the crest). Morison's equation per unit length:
dF = 0.5 rho Cd D |u| u + rho Cm (pi D^2 / 4) du/dt.

References
----------
* Morison, O'Brien, Johnson and Schaaf (1950), J. Petroleum Technology 2(5).
* DNV-RP-C205, sections 3 (wave kinematics) and 6 (Morison loads).
* IEC 61400-3-1: maximum wave height Hmax = 1.86 Hs for a 3 hour sea state.
"""

from __future__ import annotations

import numpy as np

_trapz = getattr(np, "trapezoid", None) or np.trapz  # numpy 1.x and 2.x

from digitalmodel.subsea.pipeline.free_span.wave_velocity import solve_dispersion

G = 9.80665
RHO_SEAWATER = 1025.0
HMAX_OVER_HS = 1.86
BREAKING_RATIO = 0.78  # depth limited breaking, H / h (McCowan)


def wave_number(period_s: float, depth_m: float) -> float:
    """Finite depth wave number k, 1/m."""
    omega = 2.0 * np.pi / period_s
    return float(solve_dispersion(np.array([omega]), depth_m)[0])


def kinematics(height_m: float, period_s: float, depth_m: float, z, phase):
    """Horizontal particle velocity and acceleration (m/s, m/s2).

    ``z`` is measured upward from still water level (seabed at -depth).
    ``phase`` is k x - omega t; the crest passes at phase 0.
    """
    k = wave_number(period_s, depth_m)
    omega = 2.0 * np.pi / period_s
    z = np.asarray(z, dtype=float)
    phase = np.asarray(phase, dtype=float)
    shape = np.cosh(k * (z + depth_m)) / np.sinh(k * depth_m)
    u = omega * height_m / 2.0 * shape * np.cos(phase)
    a = omega**2 * height_m / 2.0 * shape * np.sin(phase)
    return u, a


def design_wave(hs_m: float, depth_m: float) -> tuple[float, bool]:
    """Maximum wave height 1.86 Hs, capped at the breaking limit 0.78 h.

    Returns the height and whether the cap governed.
    """
    h = HMAX_OVER_HS * hs_m
    cap = BREAKING_RATIO * depth_m
    return (min(h, cap), h > cap)


def morison_pile_load(height_m: float, period_s: float, depth_m: float, diameter_m: float,
                      cd: float = 1.0, cm: float = 2.0, rho: float = RHO_SEAWATER,
                      n_z: int = 80, n_phase: int = 144) -> dict:
    """Peak base shear (kN) and mudline overturning moment (kN m) over one wave.

    Integrates Morison's equation from the seabed to still water level at each
    phase and returns the phase giving the largest moment.
    """
    z = np.linspace(-depth_m, 0.0, n_z)
    ph = np.linspace(0.0, 2.0 * np.pi, n_phase, endpoint=False)
    Z, P = np.meshgrid(z, ph)
    u, a = kinematics(height_m, period_s, depth_m, Z, -P)
    area = np.pi * diameter_m**2 / 4.0
    f = 0.5 * rho * cd * diameter_m * np.abs(u) * u + rho * cm * area * a  # N/m
    shear = _trapz(f, z, axis=1)
    moment = _trapz(f * (z + depth_m), z, axis=1)
    i = int(np.argmax(np.abs(moment)))
    inertia_only = rho * cm * area * G * height_m / 2.0 * np.tanh(wave_number(period_s, depth_m) * depth_m)
    return {
        "base_shear_kn": float(abs(shear[i]) / 1000.0),
        "mudline_moment_knm": float(abs(moment[i]) / 1000.0),
        "phase_deg": float(np.degrees(ph[i])),
        "inertia_amplitude_kn": float(inertia_only / 1000.0),
        "wave_height_m": height_m,
        "period_s": period_s,
        "wavelength_m": float(2 * np.pi / wave_number(period_s, depth_m)),
    }
