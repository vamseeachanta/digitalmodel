"""Gas compressor stage power: centrifugal (polytropic) and reciprocating (adiabatic).

Port of two legacy workbooks (#7837), US field units: rate in MMscf/d,
temperatures in degF at the interface (degR = degF + 460 inside formulas),
pressures in psia, power in hp, head in lbf*ft/lbm, heat in Btu/d. ``log`` is
base 10. z comes from Hall-Yarborough with the linear pseudo-critical pair
(``gas_pvt.pseudo_critical_linear``).

Method source (unconfirmed against the edition): Guo, Lyons and Ghalambor
(2007), *Petroleum Production Engineering: A Computer-Assisted Approach*,
ch. 13, field-unit constants 3.027 and 229 and the fixed 50 hp bearing and
seal allowance; GPSA *Engineering Data Book* section 13 for the polytropic
relations. Natural Gas Compression, Eq. 14.1, gives the actual inlet volume
in proportion to the inlet z1 with a fixed conversion coefficient (cited,
unconfirmed against the publisher's text). The division by ``zbase`` at base
conditions is derived here from conservation of molar flow, not taken from
Eq. 14.1; the centrifugal inlet volume is corrected by ``z1/zbase``. The reciprocating
discharge exponent is ``z1*(k - 1)/k``.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.production_engineering.gas_pvt import (
    pseudo_critical_linear,
    z_hall_yarborough,
)

__all__ = [
    "CentrifugalStage",
    "ReciprocatingStage",
    "centrifugal_stage_power",
    "reciprocating_stage_power",
]

_R = 460.0  # degF to degR, as in the workbooks
_SEAL_ALLOWANCE_HP = 50.0


@dataclass(frozen=True)
class CentrifugalStage:
    """Centrifugal stage results; temperatures degF, volumes actual ft3/min."""

    q1_inlet_cfm: float
    Ep_first: float
    T2_first_F: float
    z1: float
    z2: float
    q_corrected_cfm: float
    Ep: float
    n_ratio: float
    T2_F: float
    gas_hp: float
    brake_hp: float
    poly_head_lbfft_lbm: float


@dataclass(frozen=True)
class ReciprocatingStage:
    """Reciprocating stage results; temperatures degF, cp in Btu/(lbmol*degF)."""

    z1: float
    hp_per_MMscfd: float
    brake_hp: float
    T2_F: float
    T_avg_F: float
    cp_btu_lbmol_F: float
    heat_btu_day: float  # Workbook midpoint estimate, fixed base conversion only
    cooler_duty_btu_day: float  # Sensible cooling from discharge back to inlet


def _check(q_mmscfd, T1_F, p1_psia, p2_psia, sg, k, Tb_F, pb_psia) -> None:
    for name, value in (
        ("q_mmscfd", q_mmscfd),
        ("p1_psia", p1_psia),
        ("p2_psia", p2_psia),
        ("sg", sg),
        ("pb_psia", pb_psia),
        ("T1_F + 460", T1_F + _R),
        ("Tb_F + 460", Tb_F + _R),
    ):
        if not value > 0.0:
            raise ValueError(f"{name} must be positive, got {value!r}")
    if not p2_psia > p1_psia:
        raise ValueError(f"p2_psia must exceed p1_psia, got {p2_psia!r} <= {p1_psia!r}")
    if not k > 1.0:
        raise ValueError(f"k must exceed 1, got {k!r}")


def _z(sg: float, T_R: float, p_psia: float) -> float:
    tpc, ppc = pseudo_critical_linear(sg)
    return z_hall_yarborough(T_R, p_psia, tpc, ppc)[0]


def centrifugal_stage_power(
    q_mmscfd: float,
    T1_F: float,
    p1_psia: float,
    p2_psia: float,
    sg: float,
    k: float,
    Tb_F: float = 60.0,
    pb_psia: float = 14.7,
) -> CentrifugalStage:
    """Centrifugal stage power, polytropic, efficiency from inlet volume.

    ``E_p = 0.61 + 0.031*log10(q1)``, ``x = (k - 1)/(k*E_p)``; ``z2`` at the
    first discharge estimate; inlet volume corrected by ``z1/zbase``; then
    ``Hp_g = q1'*p1/(229*E_p')*(z1 + z2)/(2*z1)*(r^x' - 1)/x'``,
    brake hp = gas hp + 50, and head
    ``H_p = 1544/(29*sg)*T1*(z1 + z2)/2*(r^x' - 1)/x'``.
    """
    _check(q_mmscfd, T1_F, p1_psia, p2_psia, sg, k, Tb_F, pb_psia)
    t1, tb = T1_F + _R, Tb_F + _R
    r = p2_psia / p1_psia
    q1 = (pb_psia / p1_psia) * (t1 / tb) * q_mmscfd * 1e6 / 1440.0
    ep_first = 0.61 + 0.031 * math.log10(q1)
    x = (k - 1.0) / (k * ep_first)
    t2_first = t1 * r**x
    z1 = _z(sg, t1, p1_psia)
    z2 = _z(sg, t2_first, p2_psia)
    q1c = z1 / _z(sg, tb, pb_psia) * q1
    ep = 0.61 + 0.031 * math.log10(q1c)
    for name, value in (("E_p", ep_first), ("E_p corrected", ep)):
        if not 0.0 < value <= 1.0:
            raise ValueError(f"{name} must lie in (0, 1], got {value!r}")
    xc = x * ep_first / ep
    lift = (r**xc - 1.0) / xc
    gas_hp = q1c * p1_psia / (229.0 * ep) * (z1 + z2) / (2.0 * z1) * lift
    head = 1544.0 / (29.0 * sg) * t1 * (z1 + z2) / 2.0 * lift
    return CentrifugalStage(
        q1_inlet_cfm=q1,
        Ep_first=ep_first,
        T2_first_F=t2_first - _R,
        z1=z1,
        z2=z2,
        q_corrected_cfm=q1c,
        Ep=ep,
        n_ratio=xc,
        T2_F=t1 * r**xc - _R,
        gas_hp=gas_hp,
        brake_hp=gas_hp + _SEAL_ALLOWANCE_HP,
        poly_head_lbfft_lbm=head,
    )


def reciprocating_stage_power(
    q_mmscfd: float,
    T1_F: float,
    p1_psia: float,
    p2_psia: float,
    sg: float,
    k: float,
    eff_overall: float,
    Tb_F: float = 60.0,
    pb_psia: float = 14.7,
) -> ReciprocatingStage:
    """Reciprocating stage power, adiabatic with overall efficiency ``eff_overall``.

    ``w = k/(k - 1)*3.027*(pb/Tb)*T1*(r^(z1*(k - 1)/k) - 1)`` [hp per MMscf/d],
    brake hp ``= q*w/E_o``; ``T2 = T1*r^(z1*(k - 1)/k)``; mean temperature in
    degF, ``cp = 14*sg + 0.01*(T_avg - 100)``. For workbook parity only,
    ``heat_btu_day`` uses half the temperature drop and a fixed 2640 lbmol
    per MMscf. For cooling to inlet temperature use ``cooler_duty_btu_day``,
    with cp at the mean and ideal-gas molar flow scaled from 14.7 psia, 520 R.
    """
    _check(q_mmscfd, T1_F, p1_psia, p2_psia, sg, k, Tb_F, pb_psia)
    if not 0.0 < eff_overall <= 1.0:
        raise ValueError(f"eff_overall must lie in (0, 1], got {eff_overall!r}")
    t1, tb = T1_F + _R, Tb_F + _R
    r = p2_psia / p1_psia
    z1 = _z(sg, t1, p1_psia)
    ratio = r ** (z1 * (k - 1.0) / k)
    w = k / (k - 1.0) * 3.027 * (pb_psia / tb) * t1 * (ratio - 1.0)
    t2_f = t1 * ratio - _R
    t_avg = 0.5 * (T1_F + t2_f)
    cp = 14.0 * sg + 0.01 * (t_avg - 100.0)
    lbmol_day = 2640.0 * q_mmscfd * (pb_psia / 14.7) * (520.0 / tb)
    return ReciprocatingStage(
        z1=z1,
        hp_per_MMscfd=w,
        brake_hp=q_mmscfd * w / eff_overall,
        T2_F=t2_f,
        T_avg_F=t_avg,
        cp_btu_lbmol_F=cp,
        heat_btu_day=2640.0 * q_mmscfd * cp * (t_avg - T1_F),
        cooler_duty_btu_day=lbmol_day * cp * (t2_f - T1_F),
    )
