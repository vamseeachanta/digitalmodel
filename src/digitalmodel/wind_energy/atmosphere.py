"""Atmosphere layer: air density and vertical wind profile.

Shared by any calculation that needs wind at a height other than the
measurement height (energy yield, tower and rotor loads, mooring wind load).

References
----------
* IEC 61400-1 and IEC 61400-3-1: power law normal wind profile.
* DNV-RP-C205 (Environmental conditions and environmental loads), section 2.3:
  logarithmic profile and sea surface roughness.
* Standard atmosphere sea level density 1.225 kg/m3 (ISO 2533).
"""

from __future__ import annotations

import numpy as np
from digitalmodel.common import validate as _v

R_DRY_AIR = 287.05  # J/(kg K)
RHO_STANDARD = 1.225  # kg/m3, ISO 2533 sea level
_LAPSE = 0.0065  # K/m


def air_density(temperature_c: float, pressure_hpa: float = 1013.25) -> float:
    """Dry air density from the ideal gas law, kg/m3."""
    # NaN passed "t_k <= 0" and gave NaN; inf pressure gave inf (#7852).
    t_k = _v.finite("temperature_c", temperature_c) + 273.15
    if t_k <= 0.0 or _v.finite("pressure_hpa", pressure_hpa) <= 0.0:
        raise ValueError("temperature and pressure must be physical")
    return pressure_hpa * 100.0 / (R_DRY_AIR * t_k)


def air_density_at_height(rho_surface: float, height_m: float, temperature_c: float = 15.0) -> float:
    """Density at a height above the surface, standard lapse rate, kg/m3."""
    _v.positive("rho_surface", rho_surface)
    _v.non_negative("height_m", height_m)
    _v.finite("temperature_c", temperature_c)
    t0 = temperature_c + 273.15
    expo = 9.80665 / (R_DRY_AIR * _LAPSE) - 1.0
    return rho_surface * (1.0 - _LAPSE * height_m / t0) ** expo


def power_law(u_ref, z_ref: float, z: float, alpha: float):
    """Power law profile U(z) = U(z_ref) (z / z_ref)^alpha."""
    _v.non_negative_values("u_ref", u_ref)
    _v.non_negative_values("alpha", alpha)
    # NaN passes "z <= 0" unnoticed (#6214).
    _v.finite("z_ref", z_ref), _v.finite("z", z)
    if z_ref <= 0.0 or z <= 0.0:
        raise ValueError("heights must be positive")
    return np.asarray(u_ref, dtype=float) * (z / z_ref) ** alpha


def log_law(u_ref, z_ref: float, z: float, z0: float):
    """Neutral logarithmic profile U(z) = U(z_ref) ln(z/z0) / ln(z_ref/z0)."""
    _v.non_negative_values("u_ref", u_ref)
    # min(10, nan) is 10, so a NaN height would pass the roughness check (#6214).
    _v.finite("z_ref", z_ref), _v.finite("z", z), _v.finite("z0", z0)
    if not (0.0 < z0 < min(z_ref, z)):
        raise ValueError("roughness length must be positive and below both heights")
    return np.asarray(u_ref, dtype=float) * np.log(z / z0) / np.log(z_ref / z0)


def extrapolate(u_ref, z_ref: float, z: float, method: str = "power", **kw):
    """Extrapolate measured wind speed to another height.

    ``method='power'`` needs ``alpha``; ``method='log'`` needs ``z0``.
    """
    if method == "power":
        return power_law(u_ref, z_ref, z, kw["alpha"])
    if method == "log":
        return log_law(u_ref, z_ref, z, kw["z0"])
    raise ValueError(f"unknown profile method {method!r}")
