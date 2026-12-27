"""Riser pipe stress terms of API RP 2RD (1998) and API STD 2RD (2013), one equation per function.

API RP 2RD (1st ed., June 1998, reaffirmed May 2006), Section 5.2 / Eq. (5)
(API errata issued June 10, 2009 replace Eq. (9) of Sec. 5.2.4.3, p. 54,
which substitutes Eqs. 6 to 8 into Eq. (5)): the von Mises equivalent
stress of the pipe wall from three principal stresses, checked against
``C_f * sigma_a`` with the basic allowable ``sigma_a = C_a * sigma_y`` and
``C_a = 2/3``. The principal stresses used for a thick pipe under internal
pressure ``p_i``, external pressure ``p_o``, true wall tension ``T`` and
bending moment ``M`` are

* radial (mean through the wall): ``s_r = -(p_o D_o + p_i D_i) / (D_o + D_i)``;
* hoop: ``s_h = (p_i - p_o) D_o / (2 t) - p_i``;
* axial: ``s_a = T / A +/- M (D_o - t) / (2 I)`` (bending at the mid-wall
  radius ``(D_o - t)/2``);

with the true wall tension from the effective tension
``T = T_eff + p_i A_i - p_o A_o``.

API STD 2RD (2nd ed., 2013), Section 5: yield and elastic collapse
pressures ``p_y = 2 S t / D`` and ``p_el = 2 E (t/D)^3 / (1 - nu^2)`` and their
combination ``p_c = p_y p_el / sqrt(p_y^2 + p_el^2)``; the pipe yield tension
``T_y = S A`` with ``A = pi (D - t) t``, the yield moment
``M_y = pi/4 S (D - t)^2 t`` and the plastic moment ``M_p = (4/pi) M_y``.
Burst and the combined collapse pressure are on main in
:mod:`digitalmodel.drilling_riser.postprocess.pressure`.

A plastic collapse pressure with a fabrication factor,
``p_p = 2 f_y alpha_fab t / D`` (DNV-OS-F201 Sec. 5 D300 form), is included
for comparison.

Wall thickness ``t`` is whatever the caller passes. Stress checks usually
take the minimum wall (nominal less fabrication tolerance and corrosion
allowance) and weight or tension terms the nominal wall; choose the one the
governing clause names. These functions do not reduce ``t``.

Any consistent units may be used (N, m, Pa or lbf, in, psi).
"""

from __future__ import annotations

import math

__all__ = [
    "true_wall_tension",
    "radial_stress",
    "hoop_stress",
    "axial_stress",
    "von_mises_from_principal",
    "basic_allowable_stress",
    "yield_collapse_pressure",
    "elastic_collapse_pressure",
    "plastic_collapse_pressure",
    "combined_collapse_pressure",
    "pipe_wall_area",
    "yield_tension",
    "yield_moment",
    "plastic_moment",
]

BASIC_ALLOWABLE_FACTOR = 2.0 / 3.0


def _positive(**values: float) -> None:
    for name, value in values.items():
        if not (math.isfinite(value) and value > 0.0):
            raise ValueError(f"{name} must be finite and positive, got {value}")


def _finite(**values: float) -> None:
    for name, value in values.items():
        if not math.isfinite(value):
            raise ValueError(f"{name} must be finite, got {value}")


def _wall(outer_diameter: float, t: float) -> None:
    _positive(outer_diameter=outer_diameter, t=t)
    if 2.0 * t >= outer_diameter:
        raise ValueError("2 t must be less than the outer diameter")


def true_wall_tension(effective_tension: float, p_i: float, inner_area: float,
                      p_o: float, outer_area: float) -> float:
    """True wall tension ``T = T_eff + p_i A_i - p_o A_o``."""
    _finite(effective_tension=effective_tension, p_i=p_i, p_o=p_o)
    return effective_tension + (p_i * inner_area - p_o * outer_area)


def radial_stress(p_i: float, p_o: float, outer_diameter: float, inner_diameter: float) -> float:
    """Mean radial stress ``-(p_o D_o + p_i D_i) / (D_o + D_i)`` (API RP 2RD)."""
    _finite(p_i=p_i, p_o=p_o)
    _positive(outer_diameter=outer_diameter)
    return -(p_o * outer_diameter + p_i * inner_diameter) / (outer_diameter + inner_diameter)


def hoop_stress(p_i: float, p_o: float, outer_diameter: float, t: float) -> float:
    """Hoop stress ``(p_i - p_o) D_o / (2 t) - p_i`` (API RP 2RD)."""
    _finite(p_i=p_i, p_o=p_o)
    _wall(outer_diameter, t)
    return (p_i - p_o) * outer_diameter / (2.0 * t) - p_i


def axial_stress(true_tension: float, area: float, moment: float, second_moment: float,
                 outer_diameter: float, t: float, sign: int = 1) -> float:
    """Axial stress ``T/A + sign * M (D_o - t) / (2 I)`` at the mid-wall fibre.

    ``sign`` is +1 for the tension side of the bending and -1 for the
    compression side.
    """
    if sign not in (1, -1):
        raise ValueError("sign must be +1 or -1")
    _positive(area=area, second_moment=second_moment)
    _wall(outer_diameter, t)
    return true_tension / area + sign * moment * (outer_diameter - t) / (2.0 * second_moment)


def von_mises_from_principal(s1: float, s2: float, s3: float) -> float:
    """Von Mises stress ``sqrt(((s1-s2)^2 + (s2-s3)^2 + (s3-s1)^2) / 2)``."""
    _finite(s1=s1, s2=s2, s3=s3)
    return (1.0 / math.sqrt(2.0)) * math.sqrt((s1 - s2) ** 2 + (s2 - s3) ** 2 + (s3 - s1) ** 2)


def basic_allowable_stress(yield_strength: float, design_case_factor: float = 1.0,
                           ca: float = BASIC_ALLOWABLE_FACTOR) -> float:
    """Allowable von Mises stress ``C_f * C_a * sigma_y`` (API RP 2RD, ``C_a = 2/3``)."""
    _positive(yield_strength=yield_strength, design_case_factor=design_case_factor, ca=ca)
    return design_case_factor * ca * yield_strength


def yield_collapse_pressure(outer_diameter: float, t: float, yield_strength: float) -> float:
    """Yield collapse pressure ``p_y = 2 S t / D`` (API STD 2RD)."""
    _wall(outer_diameter, t)
    _positive(yield_strength=yield_strength)
    return 2.0 * yield_strength * t / outer_diameter


def elastic_collapse_pressure(outer_diameter: float, t: float, youngs_modulus: float,
                              poisson: float = 0.3) -> float:
    """Elastic collapse pressure ``p_el = 2 E (t/D)^3 / (1 - nu^2)`` (API STD 2RD)."""
    _wall(outer_diameter, t)
    _positive(youngs_modulus=youngs_modulus)
    if not -1.0 < poisson < 0.5:
        raise ValueError("poisson must lie in (-1, 0.5)")
    return 2.0 * youngs_modulus * (t / outer_diameter) ** 3 / (1.0 - poisson ** 2)


def plastic_collapse_pressure(outer_diameter: float, t: float, yield_strength: float,
                              fabrication_factor: float = 1.0) -> float:
    """Plastic collapse pressure ``p_p = 2 f_y alpha_fab t / D`` (DNV-OS-F201 form)."""
    _wall(outer_diameter, t)
    _positive(yield_strength=yield_strength, fabrication_factor=fabrication_factor)
    if fabrication_factor > 1:
        raise ValueError("fabrication_factor must be a fraction in (0, 1]")
    return 2.0 * yield_strength * fabrication_factor * t / outer_diameter


def combined_collapse_pressure(yield_pressure: float, elastic_pressure: float) -> float:
    """Collapse pressure ``p_c = p_y p_el / sqrt(p_y^2 + p_el^2)`` (API STD 2RD)."""
    _positive(yield_pressure=yield_pressure, elastic_pressure=elastic_pressure)
    return yield_pressure * elastic_pressure / math.hypot(yield_pressure, elastic_pressure)


def pipe_wall_area(outer_diameter: float, t: float) -> float:
    """Thin-wall steel area ``A = pi (D - t) t`` (exact for a tube: ``pi/4 (D^2 - (D - 2t)^2)``)."""
    _wall(outer_diameter, t)
    return math.pi * (outer_diameter - t) * t


def yield_tension(outer_diameter: float, t: float, yield_strength: float) -> float:
    """Pipe yield tension ``T_y = S pi (D - t) t``."""
    _positive(yield_strength=yield_strength)
    return yield_strength * pipe_wall_area(outer_diameter, t)


def yield_moment(outer_diameter: float, t: float, yield_strength: float) -> float:
    """Yield moment ``M_y = pi/4 S (D - t)^2 t`` (thin-wall section modulus)."""
    _wall(outer_diameter, t)
    _positive(yield_strength=yield_strength)
    return math.pi / 4.0 * yield_strength * (outer_diameter - t) ** 2 * t


def plastic_moment(outer_diameter: float, t: float, yield_strength: float) -> float:
    """Plastic moment ``M_p = S (D - t)^2 t = (4/pi) M_y``."""
    return 4.0 / math.pi * yield_moment(outer_diameter, t, yield_strength)
