"""Vortex-shedding check for a circular cylinder in wind.

Definitions used (no code coefficients):

* shedding frequency, from the definition of the Strouhal number
  ``St = f_s * D / U``:  ``f_s = St * U / D``;
* critical wind speed, where ``f_s`` equals the natural frequency ``f_n``:
  ``U_cr = f_n * D / St``;
* reduced velocity ``Vr = U / (f_n * D)``;
* Scruton number ``Sc = 2 * m_e * delta / (rho * D**2)`` with ``m_e`` the
  equivalent mass per unit length and ``delta`` the logarithmic decrement of
  structural damping. With ``delta = 2*pi*zeta / sqrt(1 - zeta**2)`` (exact for
  viscous damping) this equals ``4*pi*m_e*zeta / (rho*D**2)`` to first order in
  ``zeta``, the stability-parameter form used offshore.

Code numbers enter as inputs: the Strouhal number, the reduced-velocity
lock-in band and, where a code gives one, a Scruton limit above which
vortex-induced vibration is not checked further. The lock-in flag is set when
``Vr`` lies inside the band and ``Sc`` is below the limit (or no limit is given).
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Sequence

from digitalmodel.wind.sources import SourcedValue, as_number


def log_decrement_from_damping_ratio(zeta: float) -> float:
    """delta = 2*pi*zeta / sqrt(1 - zeta**2) for viscous damping, 0 <= zeta < 1."""
    if not (0.0 <= zeta < 1.0):
        raise ValueError("damping ratio must be in [0, 1)")
    return 2.0 * math.pi * zeta / math.sqrt(1.0 - zeta * zeta)


def shedding_frequency(strouhal: float | SourcedValue, speed: float, diameter: float) -> float:
    st = as_number(strouhal, "strouhal")
    if diameter <= 0.0 or st <= 0.0:
        raise ValueError("diameter and Strouhal number must be positive")
    return st * speed / diameter


def critical_speed(natural_frequency: float, diameter: float, strouhal: float | SourcedValue) -> float:
    st = as_number(strouhal, "strouhal")
    if natural_frequency <= 0.0 or diameter <= 0.0 or st <= 0.0:
        raise ValueError("frequency, diameter and Strouhal number must be positive")
    return natural_frequency * diameter / st


def scruton_number(mass_per_length: float, log_decrement: float, rho: float | SourcedValue,
                   diameter: float) -> float:
    rho_v = as_number(rho, "rho")
    if mass_per_length <= 0.0 or log_decrement < 0.0 or rho_v <= 0.0 or diameter <= 0.0:
        raise ValueError("mass, density and diameter must be positive; decrement non-negative")
    return 2.0 * mass_per_length * log_decrement / (rho_v * diameter * diameter)


@dataclass(frozen=True)
class VortexCheck:
    speed: float
    shedding_frequency: float
    critical_speed: float
    reduced_velocity: float
    scruton: float
    in_band: bool
    scruton_limit: float | None
    lock_in: bool


def vortex_check(
    *,
    speed: float,
    diameter: float,
    natural_frequency: float,
    mass_per_length: float,
    rho: float | SourcedValue,
    strouhal: float | SourcedValue,
    lock_in_band: Sequence[float] | SourcedValue,
    log_decrement: float | None = None,
    damping_ratio: float | None = None,
    scruton_limit: float | SourcedValue | None = None,
) -> VortexCheck:
    """Shedding frequency, critical speed, Scruton number and lock-in flag."""
    if (log_decrement is None) == (damping_ratio is None):
        raise ValueError("give exactly one of log_decrement or damping_ratio")
    delta = log_decrement if log_decrement is not None else log_decrement_from_damping_ratio(damping_ratio)
    band = lock_in_band.require() if isinstance(lock_in_band, SourcedValue) else lock_in_band
    lo, hi = (float(v) for v in band)
    if not (0.0 < lo <= hi):
        raise ValueError("lock-in band must satisfy 0 < low <= high")
    if natural_frequency <= 0.0 or diameter <= 0.0:
        raise ValueError("frequency and diameter must be positive")
    vr = speed / (natural_frequency * diameter)
    sc = scruton_number(mass_per_length, delta, rho, diameter)
    limit = None if scruton_limit is None else as_number(scruton_limit, "scruton_limit")
    in_band = lo <= vr <= hi
    return VortexCheck(
        speed=speed,
        shedding_frequency=shedding_frequency(strouhal, speed, diameter),
        critical_speed=critical_speed(natural_frequency, diameter, strouhal),
        reduced_velocity=vr,
        scruton=sc,
        in_band=in_band,
        scruton_limit=limit,
        lock_in=in_band and (limit is None or sc < limit),
    )
