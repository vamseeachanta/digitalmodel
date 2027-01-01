"""Pipeline stresses of ASME B31.4 (liquid) and B31.8 (gas): hoop, longitudinal, combined.

Equation forms as commonly published for the two codes (no edition text is
reproduced; the clause named is where the term appears):

* hoop stress by the Barlow formula, ``S_H = (P_i - P_e) D / (2 t)``
  (B31.4 403.2.1, B31.8 841.1.1), and the offshore form that uses
  ``D - t`` for ``D/t < 30`` (B31.8 A842.2.2(a), B31.4 A402.3.5);
* wall thickness for an allowable hoop stress, the inverse of the offshore
  form; the returned wall always passes the forward check, including next to
  the jump at ``D/t = 30``;
* thermal expansion stress of a restrained pipe, ``E alpha (T_1 - T_2)``;
* longitudinal stress of a restrained pipe,
  ``S_L = E alpha (T_1 - T_2) + nu S_H + M/Z + F_a/A`` (restrained pipe, B31.4;
  tension positive, ``T_1`` the installation and ``T_2`` the operating
  temperature, so heating gives compression);
* torsional shear stress ``S_t = M_t / (2 Z)``;
* combined stress by Tresca and by von Mises,
  ``sqrt(S_L^2 - S_L S_H + S_H^2 + 3 S_t^2)`` (B31.8 A842.2.2(c)). The Tresca
  result is the plane-stress envelope ``max(|s1 - s2|, |s1|, |s2|)``, which
  counts the zero radial principal stress. The in-plane expression
  ``2 sqrt(((S_L - S_H)/2)^2 + S_t^2)`` written in the offshore clause is
  available as an option; it reads zero for equal biaxial tension;
* section modulus of the pipe, ``pi (D^4 - d^4) / (32 D)``.

Any consistent units (e.g. psi, in, lbf, degF with alpha per degF).
"""
from __future__ import annotations

import math

from digitalmodel.common import validate as _v
from digitalmodel.common.limits import within_limit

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


def _pipe(D: float, t: float) -> tuple[float, float]:
    D = _v.positive("D", D)
    t = _v.positive("t", t)
    if 2.0 * t >= D:
        raise ValueError(f"t must be less than D/2, got t={t}, D={D}")
    return D, t


def barlow_hoop_stress(p_i: float, p_e: float, D: float, t: float) -> float:
    """Hoop stress by the Barlow formula on the outside diameter, ``(P_i - P_e) D / (2 t)``."""
    D, t = _pipe(D, t)
    p_i = _v.finite("p_i", p_i)
    p_e = _v.finite("p_e", p_e)
    return (p_i - p_e) * D / (2.0 * t)


def offshore_hoop_stress(p_i: float, p_e: float, D: float, t: float) -> float:
    """Offshore hoop stress, B31.8 A842.2.2(a): ``(P_i - P_e) D / 2t`` for D/t >= 30, else ``(P_i - P_e)(D - t) / 2t``."""
    D, t = _pipe(D, t)
    p_i = _v.finite("p_i", p_i)
    p_e = _v.finite("p_e", p_e)
    d = D if within_limit(THIN_WALL_D_OVER_T, D / t) else D - t
    return (p_i - p_e) * d / (2.0 * t)


def allowable_hoop_stress(smys: float, design_factor: float, joint_factor: float = 1.0,
                          temperature_factor: float = 1.0) -> float:
    """Allowable hoop stress ``F E T SMYS`` (B31.4 uses T = 1)."""
    _v.positive("smys", smys)
    for name, value in (("design_factor", design_factor), ("joint_factor", joint_factor),
                        ("temperature_factor", temperature_factor)):
        _v.in_range(name, value, 0.0, 1.0, low_inclusive=False)
    return smys * design_factor * joint_factor * temperature_factor


def wall_for_allowable_hoop_stress(p_i: float, p_e: float, D: float, allowable: float) -> float:
    """A sufficient wall for which :func:`offshore_hoop_stress` does not exceed ``allowable``.

    The forward stress falls with wall thickness but jumps down where D/t
    passes below 30 (the ``D - t`` form takes over). So:

    * if ``t = dP D / (2 S)`` gives ``D/t >= 30``, the thin-wall form governs
      and that wall is returned;
    * else if ``t = dP D / (2 S + dP)`` gives ``D/t < 30``, the ``D - t``
      form governs and that wall is returned;
    * otherwise the allowable lies inside the jump (``14.5 dP <= S < 15 dP``):
      no wall gives exactly ``S``, any wall just thicker than ``D/30`` passes,
      and the thin-wall value (which is thicker than ``D/30``) is returned.
      It is sufficient, not least: the passing walls form an open interval
      above ``D/30``, which has no least member.
    """
    D = _v.positive("D", D)
    _v.positive("allowable", allowable)
    p_i = _v.finite("p_i", p_i)
    p_e = _v.finite("p_e", p_e)
    dp = p_i - p_e
    if dp <= 0.0:
        raise ValueError("p_i must exceed p_e for a hoop-stress wall")
    thin = dp * D / (2.0 * allowable)
    if within_limit(THIN_WALL_D_OVER_T, D / thin):
        return thin
    thick = dp * D / (2.0 * allowable + dp)
    if 2.0 * thick >= D:
        raise ValueError("allowable is too low for any wall below D/2")
    if not within_limit(THIN_WALL_D_OVER_T, D / thick):
        return thick
    return thin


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


def tresca_combined_stress(s_l: float, s_h: float, s_t: float = 0.0, *,
                           in_plane_only: bool = False) -> float:
    """Combined stress by Tresca for plane stress (radial stress zero).

    With principal stresses ``s1, s2 = (S_L + S_H)/2 +- sqrt(((S_L - S_H)/2)^2 + S_t^2)``
    the result is ``max(|s1 - s2|, |s1|, |s2|)``. With ``in_plane_only`` it is
    ``|s1 - s2| = 2 sqrt(((S_L - S_H)/2)^2 + S_t^2)``, the expression written in
    the offshore combined-stress clause; that form is lower whenever ``S_L``
    and ``S_H`` have the same sign.
    """
    s_l = _v.finite("s_l", s_l)
    s_h = _v.finite("s_h", s_h)
    s_t = _v.finite("s_t", s_t)
    radius = math.sqrt(((s_l - s_h) / 2.0) ** 2 + s_t ** 2)
    if not isinstance(in_plane_only, bool):
        raise TypeError("in_plane_only must be a boolean")
    if in_plane_only:
        return 2.0 * radius
    centre = (s_l + s_h) / 2.0
    s1, s2 = centre + radius, centre - radius
    return max(s1 - s2, abs(s1), abs(s2))


def von_mises_combined_stress(s_l: float, s_h: float, s_t: float = 0.0) -> float:
    """Combined stress by von Mises, ``sqrt(S_L^2 - S_L S_H + S_H^2 + 3 S_t^2)``."""
    s_l = _v.finite("s_l", s_l)
    s_h = _v.finite("s_h", s_h)
    s_t = _v.finite("s_t", s_t)
    return math.sqrt(s_l ** 2 - s_l * s_h + s_h ** 2 + 3.0 * s_t ** 2)


def pipe_section_modulus(D: float, t: float) -> float:
    """Elastic section modulus of a pipe, ``pi (D^4 - d^4) / (32 D)`` with ``d = D - 2t``."""
    D, t = _pipe(D, t)
    return math.pi * (D ** 4 - (D - 2.0 * t) ** 4) / (32.0 * D)
