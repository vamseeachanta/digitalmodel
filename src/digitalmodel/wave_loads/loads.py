"""Morison wave and wave-plus-current load on a vertical circular member, seabed to surface.

Per metre at elevation ``z`` and phase ``theta``::

    f = 0.5 rho Cd D |u| u + rho Cm (pi D^2 / 4) a
    u = F_k u_w(theta, z) + b U_c(s')         (in-line vector sum)
    a = F_k r du_w/dt(theta, z)

``F_k`` is the wave kinematics factor, ``b`` the current blockage factor,
``U_c(s')`` the current profile stretched linearly to the instantaneous surface
(``s' = d - (z + d) d / (d + eta)``), and ``r = T_app / T`` converts the
local acceleration computed in the current frame (period ``T_app``) to the
fixed frame, exact for a uniform current. The base shear
``F = integral f dz`` and overturning moment about the seabed
``M = integral f (z + d) dz`` run from the seabed to the instantaneous surface
(Airy with ``stretching="none"``: to still water level). Their maxima over
the wave cycle are found separately.

Quasi-static: no dynamic amplification, no diffraction (D/L small), no
shielding, no slamming above the crest.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np

from digitalmodel.common import validate
from digitalmodel.current_loads.profiles import CurrentProfile, _breakpoints
from digitalmodel.wave_loads.theory import AiryWave, StreamFunctionWave

RHO_SEAWATER = 1025.0

__all__ = ["RHO_SEAWATER", "WaveLoad", "morison_member_load", "line_load"]


@dataclass(frozen=True)
class WaveLoad:
    base_shear: float  # N, max |F| over the cycle
    base_shear_phase: float  # rad
    overturning_moment: float  # N m about the seabed, max |M|
    overturning_moment_phase: float  # rad
    u_crest: float  # m/s, horizontal velocity at the crest surface (wave x F_k + current)
    theory: str
    height: float
    period: float  # period of the wave solution (apparent period with Doppler)
    depth: float
    diameter: float
    cd: float
    cm: float
    kinematics_factor: float
    blockage: float
    current_surface: float

    @property
    def lever_above_seabed(self) -> float:
        return self.overturning_moment / self.base_shear if self.base_shear > 0 else float("nan")


def _current_lookup(profile: CurrentProfile | None, depth: float):
    if profile is None:
        return None
    if abs(profile.water_depth - depth) > 1e-9 * depth:
        raise ValueError("current profile water depth differs from the wave depth")
    s = np.union1d(np.linspace(0.0, depth, 4001), list(_breakpoints(profile)))
    v = profile.speeds(s)
    return lambda q: np.interp(q, s, v)


def line_load(wave: AiryWave | StreamFunctionWave, theta: float, z: np.ndarray, diameter: float, cd: float,
              cm: float, current=None, kinematics_factor: float = 1.0, blockage: float = 1.0,
              accel_scale: float = 1.0, rho: float = RHO_SEAWATER) -> np.ndarray:
    """Force per metre (N/m) at elevations ``z`` and phase ``theta``.

    Morison: ``0.5 rho Cd D u|u| + rho Cm (pi D^2 / 4) a``.
    """
    uw, aw = wave.kinematics(theta, z)
    u = kinematics_factor * uw
    if current is not None:
        d = wave.depth
        eta = wave.top(theta)
        s = np.clip(d - (np.asarray(z) + d) * d / (d + eta), 0.0, d)
        u = u + blockage * current(s)
    a = kinematics_factor * accel_scale * aw
    return 0.5 * rho * cd * diameter * np.abs(u) * u + rho * cm * 0.25 * math.pi * diameter**2 * a


def morison_member_load(wave: AiryWave | StreamFunctionWave, diameter: float, cd: float, cm: float,
                        current: CurrentProfile | None = None, kinematics_factor: float = 1.0,
                        blockage: float = 1.0, accel_scale: float = 1.0, rho: float = RHO_SEAWATER,
                        n_z: int = 64, n_phase: int = 720,
                        steady_force: float = 0.0, steady_moment: float = 0.0) -> WaveLoad:
    """Maximum base shear and seabed overturning moment over one wave cycle.

    ``steady_force`` (N) and ``steady_moment`` (N m about the seabed) are
    signed external actions added at every phase before extracting absolute
    maxima. They do not alter the wave/current kinematics. Defaults preserve
    hydrodynamic-only results. Shear and moment maxima may occur separately.

    Accept an Airy or stream-function wave and an optional current profile
    at the same water depth. Numeric inputs must be finite real scalars.
    Diameter, density and kinematics factor must be positive. Drag and inertia
    coefficients and blockage must be nonnegative. Acceleration scale and
    steady actions may have either sign. The number of Gauss points per depth
    panel and phases per cycle must be Python or NumPy integers of at least
    eight. Invalid inputs raise ``ValueError``.
    """
    if not isinstance(wave, (AiryWave, StreamFunctionWave)):
        raise ValueError("wave must be an AiryWave or StreamFunctionWave")
    if current is not None and not isinstance(current, CurrentProfile):
        raise ValueError("current must be a CurrentProfile or None")
    try:
        steady_force = validate.finite("steady_force", steady_force)
        steady_moment = validate.finite("steady_moment", steady_moment)
        accel_scale = validate.finite("accel_scale", accel_scale)
        diameter = validate.positive("diameter", diameter)
        rho = validate.positive("rho", rho)
        kinematics_factor = validate.positive("kinematics_factor", kinematics_factor)
        cd = validate.non_negative("cd", cd)
        cm = validate.non_negative("cm", cm)
        blockage = validate.non_negative("blockage", blockage)
        for name, count in (("n_z", n_z), ("n_phase", n_phase)):
            if validate.finite(name, count) < 8 or not isinstance(count, (int, np.integer)):
                raise ValueError(f"{name} must be an integer >= 8")
    except TypeError as exc:
        raise ValueError(str(exc)) from exc

    d = wave.depth
    cur = _current_lookup(current, d)
    x, w = np.polynomial.legendre.leggauss(int(n_z))
    # Wave velocity decays as exp(-k s). Resolve the surface even when the
    # first current knot is deep. At 32 decay lengths the factor is < 2e-14.
    knots = _breakpoints(current)
    knots.update(m / wave.k for m in (4, 8, 16, 32))
    # Map every panel to the moving water column, from bed to surface.
    depths = sorted((s for s in knots if 0 < s < d), reverse=True)
    edges = 1 - 2 * np.array([d, *depths, 0]) / d
    half_width = np.diff(edges)[:, None] / 2
    x = (edges[:-1, None] + half_width * (1 + x)).ravel()
    w = (half_width * w).ravel()

    def integrals(theta: float) -> tuple[float, float]:
        top = wave.top(theta)
        half = 0.5 * (top + d)
        z = half * x + 0.5 * (top - d)
        f = line_load(wave, theta, z, diameter, cd, cm, cur, kinematics_factor, blockage, accel_scale, rho)
        return (float(half * np.sum(w * f)) + steady_force,
                float(half * np.sum(w * f * (z + d))) + steady_moment)

    phases = np.linspace(0.0, 2.0 * math.pi, int(n_phase), endpoint=False)
    vals = np.array([integrals(p) for p in phases])

    from scipy.optimize import minimize_scalar

    step = phases[1] - phases[0]
    out = []
    for col in (0, 1):
        i = int(np.argmax(np.abs(vals[:, col])))
        res = minimize_scalar(lambda t: -abs(integrals(t)[col]), bounds=(phases[i] - step, phases[i] + step),
                              method="bounded", options={"xatol": 1e-10})
        best = max(abs(vals[i, col]), -res.fun)
        ph = float(res.x if -res.fun >= abs(vals[i, col]) else phases[i]) % (2.0 * math.pi)
        out.append((best, ph))
    crest_top = wave.top(0.0)
    u_c = line_load(wave, 0.0, np.array([crest_top]), 1.0, 1.0, 0.0, cur, kinematics_factor, blockage, 1.0, 2.0)
    u_crest = float(np.sign(u_c[0]) * math.sqrt(abs(u_c[0])))  # f = |u|u with rho Cd D / 2 = 1
    cs = float(current.speed(0.0)) if current is not None else 0.0
    return WaveLoad(out[0][0], out[0][1], out[1][0], out[1][1], u_crest, wave.theory, wave.height, wave.period,
                    d, float(diameter), float(cd), float(cm), float(kinematics_factor), float(blockage), cs)
