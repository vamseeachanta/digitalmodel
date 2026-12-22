"""Pipeline stresses of ASME B31.4 (liquid) and B31.8 (gas): hoop, longitudinal, combined.

Equation forms as commonly published for the two codes (no edition text is
reproduced; the clause named is where the term appears):

* hoop stress by the Barlow formula, ``S_H = (P_i - P_e) D / (2 t)``
  (B31.4 403.2.1, B31.8 841.1.1), and the offshore form that uses
  ``D - t`` for ``D/t < 30`` (B31.8 A842.2.2(a), B31.4 A402.3.5);
* wall thickness for an allowable hoop stress, the inverse of both forms;
* thermal expansion stress of a restrained pipe, ``E alpha (T_1 - T_2)``;
* longitudinal stress of a restrained pipe,
  ``S_L = E alpha (T_1 - T_2) + nu S_H + M/Z + F_a/A`` (restrained pipe, B31.4;
  tension positive, ``T_1`` the installation and ``T_2`` the operating
  temperature, so heating gives compression);
* torsional shear stress ``S_t = M_t / (2 Z)``;
* combined stress by Tresca, ``2 sqrt(((S_L - S_H)/2)^2 + S_t^2)``, and by von
  Mises, ``sqrt(S_L^2 - S_L S_H + S_H^2 + 3 S_t^2)`` (B31.8 A842.2.2(c));
* section modulus of the pipe, ``pi (D^4 - d^4) / (32 D)``.

Any consistent units (e.g. psi, in, lbf, degF with alpha per degF).
"""
from __future__ import annotations

import math

from digitalmodel.common import validate as _v

#: D/t at and above which the offshore hoop stress uses the outside diameter.
THIN_WALL_D_OVER_T: float = 30.0

__all__ = [
    "barlow_hoop_stress",
    "offshore_hoop_stress",
    "allowable_hoop_stress",
    "wall_for_allowable_hoop_stress",
    "restrained_thermal_stress",
    "restrained_longitudinal_stress",
    "torsional_shear_stress",
    "tresca_combined_stress",
    "von_mises_combined_stress",
    "pipe_section_modulus",
]


def _pipe(D: float, t: float) -> None:
    _v.positive("D", D)
    _v.positive("t", t)
    if 2.0 * t >= D:
        raise ValueError(f"t must be less than D/2, got t={t}, D={D}")


def barlow_hoop_stress(p_i: float, p_e: float, D: float, t: float) -> float:
    """Hoop stress by the Barlow formula on the outside diameter, ``(P_i - P_e) D / (2 t)``."""
    _pipe(D, t)
    _v.finite("p_i", p_i)
    _v.finite("p_e", p_e)
    return (p_i - p_e) * D / (2.0 * t)


def offshore_hoop_stress(p_i: float, p_e: float, D: float, t: float) -> float:
    """Offshore hoop stress, B31.8 A842.2.2(a): ``(P_i - P_e) D / 2t`` for D/t >= 30, else ``(P_i - P_e)(D - t) / 2t``."""
    _pipe(D, t)
    _v.finite("p_i", p_i)
    _v.finite("p_e", p_e)
    d = D if D / t >= THIN_WALL_D_OVER_T else D - t
    return (p_i - p_e) * d / (2.0 * t)


def allowable_hoop_stress(smys: float, design_factor: float, joint_factor: float = 1.0,
                          temperature_factor: float = 1.0) -> float:
    """Allowable hoop stress ``F E T SMYS`` (B31.4 uses T = 1)."""
    _v.positive("smys", smys)
    for name, value in (("design_factor", design_factor), ("joint_factor", joint_factor),
                        ("temperature_factor", temperature_factor)):
        _v.in_range(name, value, 0.0, 1.0, low_inclusive=False)
    return smys * design_factor * joint_factor * temperature_factor


def wall_for_allowable_hoop_stress(p_i: float, p_e: float, D: float, allowable: float,
                                   d_over_t: float | None = None) -> float:
    """Wall thickness at which the offshore hoop stress equals the allowable.

    ``t = dP D / (2 S)`` for the thin-wall form and ``t = dP D / (2 S + dP)``
    for the ``D - t`` form. ``d_over_t`` selects the form (the D/t of the pipe
    being checked); without it the thin-wall result is used when it gives
    D/t >= 30, and the ``D - t`` form otherwise.
    """
    _v.positive("D", D)
    _v.positive("allowable", allowable)
    _v.finite("p_i", p_i)
    _v.finite("p_e", p_e)
    dp = p_i - p_e
    if dp <= 0.0:
        raise ValueError("p_i must exceed p_e for a hoop-stress wall")
    thin = dp * D / (2.0 * allowable)
    if d_over_t is None:
        d_over_t = D / thin
    _v.positive("d_over_t", d_over_t)
    if d_over_t >= THIN_WALL_D_OVER_T:
        return thin
    return dp * D / (2.0 * allowable + dp)


def restrained_thermal_stress(E: float, alpha: float, t_install: float,
                              t_operate: float) -> float:
    """Thermal expansion stress of a fully restrained pipe, ``E alpha (T_1 - T_2)``.

    Tension positive: operating above the installation temperature gives a
    negative (compressive) stress.
    """
    _v.positive("E", E)
    _v.non_negative("alpha", alpha)
    _v.finite("t_install", t_install)
    _v.finite("t_operate", t_operate)
    return E * alpha * (t_install - t_operate)


def restrained_longitudinal_stress(hoop_stress: float, poisson: float, thermal_stress: float,
                                   moment: float = 0.0, section_modulus: float | None = None,
                                   axial_force: float = 0.0, area: float | None = None) -> float:
    """Longitudinal stress of a restrained pipe, ``S_E + nu S_H + M/Z + F_a/A``.

    ``thermal_stress`` is from :func:`restrained_thermal_stress`. ``area`` is the
    steel cross-section ``pi (D - t) t``. Bending and axial terms are left out
    when their moment or force is zero.
    """
    for name, value in (("hoop_stress", hoop_stress), ("thermal_stress", thermal_stress),
                        ("moment", moment), ("axial_force", axial_force)):
        _v.finite(name, value)
    _v.in_range("poisson", poisson, 0.0, 0.5)
    s = thermal_stress + poisson * hoop_stress
    if moment != 0.0:
        if section_modulus is None:
            raise ValueError("section_modulus is required with a moment")
        s += moment / _v.positive("section_modulus", section_modulus)
    if axial_force != 0.0:
        if area is None:
            raise ValueError("area is required with an axial force")
        s += axial_force / _v.positive("area", area)
    return s


def torsional_shear_stress(torque: float, section_modulus: float) -> float:
    """Torsional shear stress ``S_t = M_t / (2 Z)``."""
    _v.finite("torque", torque)
    _v.positive("section_modulus", section_modulus)
    return torque / (2.0 * section_modulus)


def tresca_combined_stress(s_l: float, s_h: float, s_t: float = 0.0) -> float:
    """Combined stress by Tresca, ``2 sqrt(((S_L - S_H)/2)^2 + S_t^2)``."""
    for name, value in (("s_l", s_l), ("s_h", s_h), ("s_t", s_t)):
        _v.finite(name, value)
    return 2.0 * math.sqrt(((s_l - s_h) / 2.0) ** 2 + s_t ** 2)


def von_mises_combined_stress(s_l: float, s_h: float, s_t: float = 0.0) -> float:
    """Combined stress by von Mises, ``sqrt(S_L^2 - S_L S_H + S_H^2 + 3 S_t^2)``."""
    for name, value in (("s_l", s_l), ("s_h", s_h), ("s_t", s_t)):
        _v.finite(name, value)
    return math.sqrt(s_l ** 2 - s_l * s_h + s_h ** 2 + 3.0 * s_t ** 2)


def pipe_section_modulus(D: float, t: float) -> float:
    """Elastic section modulus of a pipe, ``pi (D^4 - d^4) / (32 D)`` with ``d = D - 2t``."""
    _pipe(D, t)
    return math.pi * (D ** 4 - (D - 2.0 * t) ** 4) / (32.0 * D)
