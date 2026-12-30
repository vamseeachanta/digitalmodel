"""Reverse-osmosis stage screen: recovery, concentrate balance and driving pressure.

Third slice of issue #5826. Flows in m3/h, concentrations in mol/m3 of the
dissolved formula unit (for example NaCl), pressures in bar gauge, temperature
in degC. Every input is required; no fluid or membrane default is applied.

* Recovery r = Qp / Qf; concentrate flow Qc = Qf - Qp.
* Permeate concentration Cp = SP Cf, with salt passage SP referred to the feed.
  The salt balance Qf Cf = Qp Cp + Qc Cc gives the concentrate-to-permeate
  difference directly, Cc - Cp = Cf (1 - SP) Qf / (Qf - Qp), and Cc is reported
  as Cp plus that difference. Osmotic differences are taken from concentration
  differences, so full passage (SP = 1) gives exactly zero osmotic driving term.
* Osmotic pressure by the ideal van 't Hoff relation pi = i C R T. This assumes
  dilute, ideal behaviour and is NOT a bound in either direction for strong
  brines: real seawater at 120 g/kg and 20 degC is about 4 % above the ideal
  value (MIT Seawater Property Tables, tables 5 and 21), so a brine near the
  limit can have a positive ideal margin and a negative real one.
* Feed-side osmotic pressure is the arithmetic mean of feed and concentrate;
  the feed pressure falls by half the channel drop to the mid-stage point:
  NDP = Pf - dP/2 - Pp - (pi_fc - pi_p).
* Exit driving pressure (Pf - dP) - Pp - (pi_c - pi_p). ``feasible`` is True
  only when this ideal bulk exit margin is positive. It is a screening flag on
  ideal bulk values, not a guarantee that the last element makes permeate.
* A margin within floating-point roundoff of zero (relative 1e-12 of the
  largest term) is reported as exactly 0.0, so it is neither feasible nor used
  as a divisor for specific flux.
* An input or result that overflows a float (an integer such as 10**400, an
  infinite osmotic pressure or flux) raises ValueError; it is never returned
  as inf or as a zero margin.

Not covered: concentration polarisation, temperature correction of
permeability, scaling limits and multi-stage arrays.
"""

from __future__ import annotations

from dataclasses import dataclass, fields
from math import fsum, isfinite
from numbers import Real

GAS_CONSTANT_J_MOLK = 8.314462618
ZERO_CELSIUS_K = 273.15
PA_PER_BAR = 1e5
# Margins within this fraction of their largest term are roundoff, not pressure.
ROUNDOFF_REL = 1e-12


@dataclass(frozen=True)
class ROStage:
    recovery: float
    concentrate_flow_m3_h: float
    permeate_concentration_mol_m3: float
    concentrate_concentration_mol_m3: float
    concentration_factor: float
    feed_osmotic_bar: float
    concentrate_osmotic_bar: float
    permeate_osmotic_bar: float
    net_driving_pressure_bar: float
    exit_driving_pressure_bar: float
    flux_lmh: float
    specific_flux_lmh_bar: float | None  # None when NDP <= 0
    feasible: bool


def _real(name: str, value) -> float:
    """Return a finite float; NumPy numbers pass, bool, text and None do not."""
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    try:
        x = float(value)
    except OverflowError:
        raise ValueError(f"{name} is too large for a float") from None
    if not isfinite(x):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return x


def _positive(name: str, value) -> float:
    x = _real(name, value)
    if x <= 0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return x


def _margin(*terms: float) -> float:
    """Sum pressure terms; a result within roundoff of zero is exactly 0.0."""
    total = fsum(terms)
    if abs(total) <= ROUNDOFF_REL * max(abs(t) for t in terms):
        return 0.0
    return total


def osmotic_pressure_pa(concentration_mol_m3: float, van_t_hoff_factor: float, temperature_c: float) -> float:
    """Ideal osmotic pressure pi = i C R T in Pa."""
    c = _real("concentration_mol_m3", concentration_mol_m3)
    if c < 0:
        raise ValueError(f"concentration_mol_m3 must not be negative, got {concentration_mol_m3!r}")
    t_k = _real("temperature_c", temperature_c) + ZERO_CELSIUS_K
    if t_k <= 0:
        raise ValueError(f"temperature_c must be above absolute zero, got {temperature_c!r}")
    pi = _positive("van_t_hoff_factor", van_t_hoff_factor) * c * GAS_CONSTANT_J_MOLK * t_k
    if not isfinite(pi):
        raise ValueError("osmotic pressure overflowed a float; check concentration, "
                         "van 't Hoff factor and temperature")
    return pi


def ro_stage(
    *,
    feed_flow_m3_h: float,
    permeate_flow_m3_h: float,
    feed_concentration_mol_m3: float,
    salt_passage: float,
    van_t_hoff_factor: float,
    temperature_c: float,
    feed_pressure_bar: float,
    feed_channel_drop_bar: float,
    permeate_pressure_bar: float,
    membrane_area_m2: float,
) -> ROStage:
    """Screen one RO stage; see the module docstring for the balance."""
    qf = _positive("feed_flow_m3_h", feed_flow_m3_h)
    qp = _positive("permeate_flow_m3_h", permeate_flow_m3_h)
    if qp >= qf:
        raise ValueError(f"permeate_flow_m3_h must be below feed_flow_m3_h, got {qp!r} >= {qf!r}")
    cf = _positive("feed_concentration_mol_m3", feed_concentration_mol_m3)
    sp = _real("salt_passage", salt_passage)
    if not 0 <= sp <= 1:
        raise ValueError(f"salt_passage must lie in [0, 1], got {salt_passage!r}")
    dp = _real("feed_channel_drop_bar", feed_channel_drop_bar)
    if dp < 0:
        raise ValueError(f"feed_channel_drop_bar must not be negative, got {feed_channel_drop_bar!r}")
    pf = _real("feed_pressure_bar", feed_pressure_bar)
    pp = _real("permeate_pressure_bar", permeate_pressure_bar)
    # Gauge reference is one standard atmosphere (101325 Pa).
    if min(pf - dp, pp) < -1.01325:
        raise ValueError("feed exit and permeate absolute pressures cannot be negative")
    area = _positive("membrane_area_m2", membrane_area_m2)

    r = qp / qf
    cp = sp * cf
    # Cc - Cp from the salt balance, without subtracting nearly equal numbers.
    dc = cf * (1.0 - sp) * qf / (qf - qp)
    cc = cp + dc

    def pi_bar(c: float) -> float:
        return osmotic_pressure_pa(c, van_t_hoff_factor, temperature_c) / PA_PER_BAR

    pi_f, pi_c, pi_p = pi_bar(cf), pi_bar(cc), pi_bar(cp)
    # Mean feed-side minus permeate: ((Cf - Cp) + (Cc - Cp)) / 2, with Cf - Cp = Cf (1 - SP).
    dpi_mid = pi_bar((cf * (1.0 - sp) + dc) / 2.0)
    dpi_exit = pi_bar(dc)
    ndp = _margin(pf, -dp / 2.0, -pp, -dpi_mid)
    exit_dp = _margin(pf, -dp, -pp, -dpi_exit)
    flux = qp * 1000.0 / area
    stage = ROStage(
        recovery=r,
        concentrate_flow_m3_h=qf - qp,
        permeate_concentration_mol_m3=cp,
        concentrate_concentration_mol_m3=cc,
        concentration_factor=cc / cf,
        feed_osmotic_bar=pi_f,
        concentrate_osmotic_bar=pi_c,
        permeate_osmotic_bar=pi_p,
        net_driving_pressure_bar=ndp,
        exit_driving_pressure_bar=exit_dp,
        flux_lmh=flux,
        specific_flux_lmh_bar=flux / ndp if ndp > 0 else None,
        feasible=exit_dp > 0,
    )
    for field in fields(ROStage):
        value = getattr(stage, field.name)
        if isinstance(value, float) and not isfinite(value):
            raise ValueError(f"{field.name} overflowed a float ({value!r})")
    return stage
