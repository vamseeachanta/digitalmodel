"""Wave layer: linear wave kinematics and Morison load on a vertical cylinder.

The dispersion relation is solved by the shared solver in
:func:`digitalmodel.subsea.pipeline.free_span.wave_velocity.solve_dispersion`.

Linear (Airy) theory. By default the load is integrated from the seabed to the
instantaneous surface with Wheeler stretching. Steep waves in shallow water lie
outside linear theory (stream function or cnoidal range); the Ursell number is
returned so the caller can flag this. Morison's equation per unit length:
dF = 0.5 rho Cd D |u| u + rho Cm (pi D^2 / 4) du/dt.

References
----------
* Morison, O'Brien, Johnson and Schaaf (1950), J. Petroleum Technology 2(5).
* DNV-RP-C205, sections 3 (wave kinematics) and 6 (Morison loads).
* Maximum wave height Hmax = 1.86 Hs for about 1,000 waves: DNV-RP-C205 (2010)
  section 3.5.11.5 (Arany et al. 2017, Eq. 74, gives about 1.87 Hs).
* Wheeler stretching of linear kinematics to the instantaneous surface.
"""

from __future__ import annotations

import numpy as np
from digitalmodel.common import validate as _v

# numpy 1.x has only trapz; 2.x renamed it trapezoid.
_trapezoid = getattr(np, "trapezoid", None) or np.trapz

from digitalmodel.subsea.pipeline.free_span.wave_velocity import solve_dispersion

G = 9.80665
RHO_SEAWATER = 1025.0
HMAX_OVER_HS = 1.86
BREAKING_RATIO = 0.78  # depth limited breaking, H / h (McCowan)


def wave_number(period_s: float, depth_m: float) -> float:
    """Finite depth wave number k, 1/m.

    Linear dispersion ``omega^2 = g k tanh(k d)`` solved by Newton iteration in
    ``free_span.wave_velocity.solve_dispersion`` with g = 9.80665 m/s2.
    """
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
    _v.positive("hs_m", hs_m)
    _v.positive("depth_m", depth_m)
    h = HMAX_OVER_HS * hs_m
    cap = BREAKING_RATIO * depth_m
    return (min(h, cap), h > cap)


def morison_pile_load(height_m: float, period_s: float, depth_m: float, diameter_m: float,
                      cd: float = 1.0, cm: float = 2.0, rho: float = RHO_SEAWATER,
                      n_z: int = 80, n_phase: int = 144, stretching: str = "wheeler") -> dict:
    """Peak base shear (kN) and peak mudline overturning moment (kN m) over one wave.

    Integrates Morison's equation from the seabed to the surface at each of
    ``n_phase`` phases. Shear and moment peak at different phases, so each is
    the largest absolute value over the cycle at its own phase:
    ``shear_phase_deg`` for the shear and ``phase_deg`` for the moment.
    ``stretching='wheeler'`` integrates to the instantaneous surface
    eta = H/2 cos(phase), evaluating the kinematics at
    z' = h (z - eta) / (h + eta); ``'none'`` stops at still water level.

    Inputs are finite real scalars (Python or NumPy, not bool): height, period,
    depth, diameter and rho above zero, with H/2 below the depth; cd and cm zero
    or above. ``n_z`` and ``n_phase`` are integers of at least 2, and
    ``stretching`` is ``'wheeler'`` or ``'none'``. Anything else raises.
    """
    height_m, period_s, depth_m, diameter_m, rho = (_v.positive(n, x) for n, x in (
        ("height_m", height_m), ("period_s", period_s), ("depth_m", depth_m),
        ("diameter_m", diameter_m), ("rho", rho)))
    cd, cm = _v.non_negative("cd", cd), _v.non_negative("cm", cm)
    if height_m / 2.0 >= depth_m:
        raise ValueError(f"height_m must be below twice the depth (trough above the seabed), got {height_m}")
    for name, n in (("n_z", n_z), ("n_phase", n_phase)):
        if isinstance(n, (bool, np.bool_)) or not isinstance(n, (int, np.integer)) or n < 2:
            raise ValueError(f"{name} must be an integer of at least 2, got {n!r}")
    n_z, n_phase = int(n_z), int(n_phase)
    if not isinstance(stretching, str) or stretching not in ("wheeler", "none"):
        raise ValueError(f"stretching must be 'wheeler' or 'none', got {stretching!r}")
    k = wave_number(period_s, depth_m)
    area = np.pi * diameter_m**2 / 4.0
    ph = np.linspace(0.0, 2.0 * np.pi, n_phase, endpoint=False)
    # one row per phase
    eta = height_m / 2.0 * np.cos(ph)[:, None] if stretching == "wheeler" else np.zeros((n_phase, 1))
    z = np.ascontiguousarray(np.linspace(-depth_m, eta[:, 0], n_z, axis=-1))
    zk = depth_m * (z - eta) / (depth_m + eta) if stretching == "wheeler" else z
    u, a = kinematics(height_m, period_s, depth_m, zk, -ph[:, None])
    f = 0.5 * rho * cd * diameter_m * np.abs(u) * u + rho * cm * area * a  # N/m
    shear = _trapezoid(f, z)
    moment = _trapezoid(f * (z + depth_m), z)
    i = int(np.argmax(np.abs(moment)))
    j = int(np.argmax(np.abs(shear)))
    inertia_only = rho * cm * area * G * height_m / 2.0 * np.tanh(k * depth_m)
    wavelength = 2 * np.pi / k
    return {
        "base_shear_kn": float(abs(shear[j]) / 1000.0),
        "shear_phase_deg": float(np.degrees(ph[j])),
        "mudline_moment_knm": float(abs(moment[i]) / 1000.0),
        "phase_deg": float(np.degrees(ph[i])),
        "inertia_amplitude_kn": float(inertia_only / 1000.0),
        "wave_height_m": height_m,
        "period_s": period_s,
        "wavelength_m": float(wavelength),
        "ursell_number": float(height_m * wavelength**2 / depth_m**3),
        "stretching": stretching,
    }
