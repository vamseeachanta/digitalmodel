"""Wellhead datum and critical conductor section fatigue — screening tier (#813).

A riser lower-flex-joint shear range dH acts a stand-off h above the mudline
wellhead datum. The conductor response of :mod:`conductor_response` (Hetényi
beam on an elastic foundation) is linear in H, so each shear range maps to a
moment range dM = dH * m(x), with m(x) the moment per unit shear:

* datum (x = 0, mudline): m = h;
* critical section: the moment peak at tan bx = 1 / (1 + 2 b h).

The nominal bending stress range SCF * dM * (OD / 2) / I is summed with
Miner's rule on a DNV-RP-C203 (2011) S-N class (Tables 2-1 to 2-3, through
:func:`digitalmodel.fatigue.sn_curves.get_sn_curve`). The SCF is an input:
the caller names its source (for example a weld or connector SCF from
:mod:`digitalmodel.fatigue.scf_library`). Static single-modulus soil, no axial
load and no dynamics, as in :mod:`conductor_response`. SI units.
"""
from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np
import pandas as pd

from digitalmodel.common import validate as _v
from digitalmodel.drilling_riser.conductor_response import solve_conductor_moment
from digitalmodel.fatigue.damage import miner_damage
from digitalmodel.fatigue.sn_curves import get_sn_curve


@dataclass(frozen=True)
class SectionFatigue:
    """Fatigue at one section: depth below mudline [m], lever arm (moment per unit shear)
    [m], stress ranges [MPa], annual Miner damage and life [years] after DFF."""

    depth_m: float
    lever_arm_m: float
    stress_ranges_mpa: np.ndarray
    annual_damage: float
    life_years: float


@dataclass(frozen=True)
class WellheadFatigueResult:
    datum: SectionFatigue
    critical: SectionFatigue
    sn_class: str
    environment: str
    scf: float
    design_fatigue_factor: float


def _text(name: str, value: object) -> str:
    if not isinstance(value, str):
        raise TypeError(f"{name} must be text, got {value!r}")
    return value


def wellhead_conductor_fatigue(
    *,
    shear_ranges_n,
    cycles_per_year,
    stand_off_m: float,
    soil_modulus_n_per_m2: float,
    outer_diameter_m: float,
    wall_thickness_m: float,
    youngs_modulus_pa: float,
    scf: float,
    sn_class: str,
    environment: str = "seawater_cp",
    design_fatigue_factor: float = 1.0,
) -> WellheadFatigueResult:
    """Fatigue life at the wellhead datum and the critical conductor section.

    Accepted domain: ``shear_ranges_n`` and ``cycles_per_year`` are equal-length,
    non-empty 1-D arrays of finite values >= 0 (shear range [N], cycles per
    year). ``stand_off_m`` is finite and >= 0; ``soil_modulus_n_per_m2``,
    ``outer_diameter_m``, ``youngs_modulus_pa``, ``scf`` and
    ``design_fatigue_factor`` are finite and > 0; ``wall_thickness_m`` is in
    (0, OD/2], a value within rel_tol 1e-9 of OD/2 counting as OD/2 (solid).
    ``sn_class`` and ``environment`` are text accepted by ``get_sn_curve``.
    NaN, infinity, None, booleans, complex, time values, masked entries and
    text numbers are refused. Life is ``inf`` when the section has no damage.
    """
    shear = _v.non_negative_values("shear_ranges_n", shear_ranges_n)
    cycles = _v.non_negative_values("cycles_per_year", cycles_per_year)
    if shear.ndim != 1 or cycles.ndim != 1 or shear.size == 0 or shear.size != cycles.size:
        raise ValueError("shear_ranges_n and cycles_per_year must be equal-length, non-empty 1-D arrays")
    h = _v.non_negative("stand_off_m", stand_off_m)
    k = _v.positive("soil_modulus_n_per_m2", soil_modulus_n_per_m2)
    od = _v.positive("outer_diameter_m", outer_diameter_m)
    wt = _v.positive("wall_thickness_m", wall_thickness_m)
    if math.isclose(wt, od / 2.0, rel_tol=1e-9):
        wt = od / 2.0
    wt = _v.in_range("wall_thickness_m", wt, 0.0, od / 2.0, low_inclusive=False)
    e = _v.positive("youngs_modulus_pa", youngs_modulus_pa)
    scf = _v.positive("scf", scf)
    dff = _v.positive("design_fatigue_factor", design_fatigue_factor)
    sn_class = _text("sn_class", sn_class).upper()
    environment = _text("environment", environment)
    curve = get_sn_curve(sn_class, environment)

    i = math.pi / 64.0 * (od**4 - (od - 2.0 * wt) ** 4)
    b = solve_conductor_moment(
        shear_n=1.0, stand_off_m=h, soil_modulus_n_per_m2=k, ei_nm2=e * i, n_nodes=2,
    ).beta_per_m
    x_peak = math.atan(1.0 / (1.0 + 2.0 * b * h)) / b
    decay = math.exp(-b * x_peak)
    m_peak = (h * decay * (math.cos(b * x_peak) + math.sin(b * x_peak))
              + decay * math.sin(b * x_peak) / b)

    def section(depth: float, m_unit: float) -> SectionFatigue:
        stress = scf * shear * m_unit * (od / 2.0) / i / 1.0e6
        loaded = (stress > 0.0) & (cycles > 0.0)
        damage = 0.0
        if loaded.any():
            table = pd.DataFrame({"stress_range": stress[loaded], "cycles": cycles[loaded]})
            damage = miner_damage(table, curve).attrs["total_damage"]
        life = math.inf if damage == 0.0 else 1.0 / (damage * dff)
        return SectionFatigue(float(depth), float(m_unit), stress, float(damage), life)

    return WellheadFatigueResult(
        datum=section(0.0, h), critical=section(x_peak, m_peak),
        sn_class=sn_class, environment=environment, scf=scf,
        design_fatigue_factor=dff,
    )
