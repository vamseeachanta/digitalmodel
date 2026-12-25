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

A code may grant the Scruton exemption only above a Reynolds number. Give
``scruton_limit_min_reynolds`` and ``kinematic_viscosity`` to gate it: the
Reynolds number is taken at the onset of the band, ``U_on = Vr_low * f_n * D``
(for DNV-RP-C205, ``Vr_low = 0.8 / St``, i.e. ``U_on = 0.8 U_cr``), and the limit
is applied only when ``Re_on = U_on * D / nu`` is at or above the minimum.
Below it the flag is set on the band alone.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Sequence

from digitalmodel.wind.sources import SourcedValue, as_number
from digitalmodel.common.limits import within_limit


def log_decrement_from_damping_ratio(zeta: float) -> float:
    """delta = 2*pi*zeta / sqrt(1 - zeta**2) for viscous damping, 0 <= zeta < 1."""
    if not (0.0 <= zeta < 1.0):
        raise ValueError("damping ratio must be in [0, 1)")
    return 2.0 * math.pi * zeta / math.sqrt(1.0 - zeta * zeta)


def _require_positive(**values: float) -> None:
    # NaN fails every ordered comparison, so test "finite and > 0" positively (#6237).
    for name, value in values.items():
        if not (math.isfinite(value) and value > 0.0):
            raise ValueError(f"{name} must be finite and > 0, got {value}")


def shedding_frequency(strouhal: float | SourcedValue, speed: float, diameter: float) -> float:
    st = as_number(strouhal, "strouhal")
    _require_positive(diameter=diameter, strouhal=st)
    if not (math.isfinite(speed) and speed >= 0.0):
        raise ValueError(f"speed must be finite and >= 0, got {speed}")
    return st * speed / diameter


def critical_speed(natural_frequency: float, diameter: float, strouhal: float | SourcedValue) -> float:
    st = as_number(strouhal, "strouhal")
    _require_positive(natural_frequency=natural_frequency, diameter=diameter, strouhal=st)
    return natural_frequency * diameter / st


def scruton_number(mass_per_length: float, log_decrement: float, rho: float | SourcedValue,
                   diameter: float) -> float:
    rho_v = as_number(rho, "rho")
    _require_positive(mass_per_length=mass_per_length, rho=rho_v, diameter=diameter)
    if not (math.isfinite(log_decrement) and log_decrement >= 0.0):
        raise ValueError(f"log_decrement must be finite and >= 0, got {log_decrement}")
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
    onset_reynolds: float | None = None
    scruton_limit_applied: bool = False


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
    scruton_limit_min_reynolds: float | SourcedValue | None = None,
    kinematic_viscosity: float | SourcedValue | None = None,
) -> VortexCheck:
    """Shedding frequency, critical speed, Scruton number and lock-in flag."""
    if (log_decrement is None) == (damping_ratio is None):
        raise ValueError("give exactly one of log_decrement or damping_ratio")
    if not math.isfinite(speed) or speed < 0.0:
        raise ValueError(f"speed must be finite and >= 0, got {speed}")
    # NaN fails every ordered comparison (<, <=, >, >=), so test "finite and > 0"
    # positively (#6018): a NaN diameter or frequency must not become "no lock-in",
    # and a NaN mass must not become a NaN Scruton number.
    for name, value in (("diameter", diameter), ("natural_frequency", natural_frequency),
                        ("mass_per_length", mass_per_length)):
        if not (math.isfinite(value) and value > 0.0):
            raise ValueError(f"{name} must be finite and > 0, got {value}")
    delta = log_decrement if log_decrement is not None else log_decrement_from_damping_ratio(damping_ratio)
    if not (math.isfinite(delta) and delta >= 0.0):
        raise ValueError(f"log_decrement must be finite and >= 0, got {delta}")
    band = lock_in_band.require() if isinstance(lock_in_band, SourcedValue) else lock_in_band
    lo, hi = (float(v) for v in band)
    if not (0.0 < lo <= hi):
        raise ValueError("lock-in band must satisfy 0 < low <= high")
    vr = speed / (natural_frequency * diameter)
    sc = scruton_number(mass_per_length, delta, rho, diameter)
    limit = None if scruton_limit is None else as_number(scruton_limit, "scruton_limit")
    in_band = lo <= vr <= hi
    onset_re = None
    if kinematic_viscosity is not None:
        nu = as_number(kinematic_viscosity, "kinematic_viscosity")
        if nu <= 0.0:
            raise ValueError("kinematic viscosity must be positive")
        onset_re = lo * natural_frequency * diameter * diameter / nu
    applied = limit is not None
    if limit is not None and scruton_limit_min_reynolds is not None:
        if onset_re is None:
            raise ValueError("a Reynolds-number gate on the Scruton limit needs kinematic_viscosity")
        applied = onset_re >= as_number(scruton_limit_min_reynolds, "scruton_limit_min_reynolds")
    return VortexCheck(
        speed=speed,
        shedding_frequency=shedding_frequency(strouhal, speed, diameter),
        critical_speed=critical_speed(natural_frequency, diameter, strouhal),
        reduced_velocity=vr,
        scruton=sc,
        in_band=in_band,
        scruton_limit=limit,
        lock_in=in_band and not (applied and within_limit(limit, sc)),
        onset_reynolds=onset_re,
        scruton_limit_applied=applied,
    )
