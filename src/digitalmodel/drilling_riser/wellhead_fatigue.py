"""Wellhead datum and critical conductor section fatigue — screening tier (#813).

A riser lower-flex-joint shear range dH acts a stand-off h above the mudline
wellhead datum. The conductor response of :mod:`conductor_response` (Hetényi
beam on an elastic foundation) is linear in H, so each shear range maps to a
moment range dM = dH * m(x), with m(x) the moment per unit shear:

* datum (x = 0, mudline): m = h;
* critical section: the moment peak at tan bx = 1 / (1 + 2 b h).

The nominal bending stress range is dM * (OD / 2) / I. It is multiplied by
the SCF, giving the local (hot-spot) stress range when the SCF is a hot-spot
SCF (DNV-RP-C203 (2011) sections 2.2 and 2.3.3 keep the two apart), and then
by the thickness factor (t / 25 mm)^k when the wall t exceeds 25 mm
(DNV-RP-C203 (2011) equation (2.4.3)). k is the class value of Tables 2-1 to
2-3 (0.20 for class D, Table A-9 detail 4, a circumferential butt weld made
from both sides) unless the caller gives the weld detail's own exponent.

Miner's rule sums the bin damage fractions n / N. In air and seawater with
cathodic protection, the B1 limit applies below 100,000 allowable cycles
(DNV-RP-C203 (2011) sections 2.4.4 and 2.4.5). At each section, each loaded
bin below this threshold uses the lower of the class N and the tabulated
B1 N. B1 itself has k = 0 (Tables 2-1 and 2-2). Applying the weld's
thickness-corrected stress range to B1 is a conservative screening
assumption because it can only reduce or leave unchanged the B1 allowance.
Free corrosion uses a single slope for all cycles (section 2.4.9, Table 2-3).

The caller supplies the SCF and records its source separately. For example,
:mod:`digitalmodel.fatigue.scf_library` covers butt weld misalignment.
For wellhead connector bending, supply an SCF from a separate assessment
of that connector (DNV-RP-C203 (2011) section 5.4).

As in :mod:`conductor_response`, the model assumes static loading, a single
soil modulus and no axial load. Inputs use SI units.
"""
from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np
import pandas as pd

from digitalmodel.common import validate as _v
from digitalmodel.drilling_riser.conductor_response import solve_conductor_moment
from digitalmodel.fatigue import c203_sn_tables as _c203
from digitalmodel.fatigue.damage import miner_damage, thickness_correction
from digitalmodel.fatigue.sn_curves import get_sn_curve

_OMITTED = object()


@dataclass(frozen=True)
class SectionFatigue:
    """Fatigue at one section: depth below mudline [m], lever arm (moment per unit shear)
    [m], stress ranges entering the S-N curve [MPa] (SCF and thickness factor
    applied), annual Miner damage and life [years] after DFF."""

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
    thickness_exponent: float
    thickness_factor: float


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
    thickness_exponent: float | object = _OMITTED,
) -> WellheadFatigueResult:
    """Fatigue life at the wellhead datum and the critical conductor section.

    Accepted domain: ``shear_ranges_n`` and ``cycles_per_year`` are equal-length,
    non-empty 1-D arrays of finite values >= 0 (shear range [N], cycles per
    year). ``stand_off_m`` is finite and >= 0. ``soil_modulus_n_per_m2``,
    ``outer_diameter_m``, ``youngs_modulus_pa``, ``scf`` and
    ``design_fatigue_factor`` are finite and > 0. ``wall_thickness_m`` is in
    (0, OD/2], a value within rel_tol 1e-9 of OD/2 counting as OD/2 (solid).
    ``sn_class`` and ``environment`` are text accepted by ``get_sn_curve``.
    Omit ``thickness_exponent`` to use the class value from DNV-RP-C203 (2011)
    Tables 2-1 to 2-3, or supply a finite value in [0, 1] for the weld detail.
    The factor (t / 25 mm)^k applies only when the wall exceeds 25 mm.
    Numeric inputs must be real. None, NaN, infinity, booleans, complex
    values, time values, masked entries and text numbers are refused.
    Life is ``inf`` when the section has no damage.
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
    if thickness_exponent is _OMITTED:
        table = _c203.FREE_CORROSION if environment == "free_corrosion" else _c203.BILINEAR
        k_t = float(table[sn_class].k)
    else:
        k_t = _v.in_range("thickness_exponent", thickness_exponent, 0.0, 1.0)
    t_mm = wt * 1000.0
    t_factor = float(thickness_correction(np.ones(1), t_mm, _c203.T_REF_WELDED_MM, k_t)[0])

    i = math.pi / 64.0 * (od**4 - (od - 2.0 * wt) ** 4)
    b = solve_conductor_moment(
        shear_n=1.0, stand_off_m=h, soil_modulus_n_per_m2=k, ei_nm2=e * i, n_nodes=2,
    ).beta_per_m
    x_peak = math.atan(1.0 / (1.0 + 2.0 * b * h)) / b
    decay = math.exp(-b * x_peak)
    m_peak = (h * decay * (math.cos(b * x_peak) + math.sin(b * x_peak))
              + decay * math.sin(b * x_peak) / b)

    def section(depth: float, m_unit: float) -> SectionFatigue:
        """Evaluate a finite non-negative depth and lever arm, both in metres."""
        depth = _v.non_negative("depth_m", depth)
        m_unit = _v.non_negative("lever_arm_m", m_unit)
        nominal = shear * m_unit * (od / 2.0) / i / 1.0e6
        stress = thickness_correction(scf * nominal, t_mm, _c203.T_REF_WELDED_MM, k_t)
        loaded = (stress > 0.0) & (cycles > 0.0)
        damage = 0.0
        if loaded.any():
            table = pd.DataFrame({"stress_range": stress[loaded], "cycles": cycles[loaded]})
            bins = miner_damage(table, curve)
            damage = bins.attrs["total_damage"]
            allowable = bins["allowable_cycles"].to_numpy(copy=True)
            low = allowable < 1e5
            if environment != "free_corrosion" and low.any():
                # Tables 2-1 and 2-2 specify the B1 limiting line directly.
                # The shared bilinear curve adjusts its knee for rounding.
                b1 = _c203.BILINEAR["B1"]
                log_a = b1.log_a1_air if environment == "air" else b1.log_a1_cp
                # The weld correction is assumed for this check even though B1 has k = 0.
                limit = 10.0**log_a / stress[loaded][low]**b1.m1
                allowable[low] = np.minimum(allowable[low], limit)
                damage = _v.non_negative("annual_damage", math.fsum(cycles[loaded] / allowable))
        life = math.inf if damage == 0.0 else 1.0 / (damage * dff)
        return SectionFatigue(depth, m_unit, stress, float(damage), life)

    return WellheadFatigueResult(
        datum=section(0.0, h), critical=section(x_peak, m_peak),
        sn_class=sn_class, environment=environment, scf=scf,
        design_fatigue_factor=dff, thickness_exponent=k_t, thickness_factor=t_factor,
    )
