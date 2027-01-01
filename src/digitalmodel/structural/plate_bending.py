"""Flat rectangular plate bending screens in the form of Roark's tables, one step per function.

Young, Budynas and Sadegh, Roark's Formulas for Stress and Strain, 8th ed.
(2012), Table 11.4 (rectangular plates, constant thickness ``t``, short
side ``b``):

* uniform pressure ``q``: ``sigma_max = beta q b^2 / t^2`` and
  ``y_max = alpha q b^4 / (E t^3)``, with ``alpha``, ``beta`` read from the
  table for the edge condition and ``a/b`` (inputs here);
* load ``W`` on a small central circle of radius ``r_o`` (simply supported):
  ``sigma_max = 3 W / (2 pi t^2) [(1 + nu) ln(2 b / (pi r'_o)) + beta]`` and
  ``y_max = alpha W b^2 / (E t^3)``;
* the same table's form ``sigma = beta W / t^2`` for a load spread over a
  small area;
* equivalent radius (Roark Sec. 11.1): ``r'_o = sqrt(1.6 r_o^2 + t^2) - 0.675 t``
  when ``r_o < 0.5 t``, otherwise ``r'_o = r_o``.

Also the self-weight pressure of a plate ``rho g t`` and a deflection limit
``min(span / ratio, cap)``.

Units: any consistent set (the coefficients are dimensionless), except
``deflection_limit``, whose span, cap and result are in millimetres.
"""

from __future__ import annotations

import math

from digitalmodel.common.validate import finite, in_range, positive

__all__ = [
    "plate_self_weight_pressure",
    "uniform_load_stress",
    "uniform_load_deflection",
    "equivalent_load_radius",
    "central_load_stress",
    "central_load_deflection",
    "patch_load_stress",
    "deflection_limit",
]


def plate_self_weight_pressure(thickness: float, density: float, gravity: float = 9.81) -> float:
    """Self-weight pressure ``rho g t``."""
    thickness = positive("thickness", thickness)
    density = positive("density", density)
    gravity = positive("gravity", gravity)
    return density * gravity * thickness


def uniform_load_stress(beta: float, pressure: float, short_side: float, thickness: float) -> float:
    """``beta q b^2 / t^2``."""
    short_side = positive("short_side", short_side)
    thickness = positive("thickness", thickness)
    return finite("beta", beta) * finite("pressure", pressure) * short_side**2 / thickness**2


def uniform_load_deflection(alpha: float, pressure: float, short_side: float, youngs_modulus: float,
                            thickness: float) -> float:
    """``alpha q b^4 / (E t^3)``."""
    short_side = positive("short_side", short_side)
    youngs_modulus = positive("youngs_modulus", youngs_modulus)
    thickness = positive("thickness", thickness)
    return finite("alpha", alpha) * finite("pressure", pressure) * short_side**4 / (youngs_modulus * thickness**3)


def equivalent_load_radius(radius: float, thickness: float) -> float:
    """Roark's equivalent radius ``r'_o`` of a small loaded circle."""
    radius = positive("radius", radius)
    thickness = positive("thickness", thickness)
    if radius >= 0.5 * thickness:
        return radius
    return math.sqrt(1.6 * radius**2 + thickness**2) - 0.675 * thickness


def central_load_stress(load: float, thickness: float, short_side: float, equivalent_radius: float,
                        beta: float, poisson: float = 0.3) -> float:
    """``3 W / (2 pi t^2) [(1 + nu) ln(2 b / (pi r'_o)) + beta]``."""
    thickness = positive("thickness", thickness)
    short_side = positive("short_side", short_side)
    equivalent_radius = positive("equivalent_radius", equivalent_radius)
    if equivalent_radius > short_side / 2:
        raise ValueError("equivalent_radius exceeds half the short side")
    poisson = in_range("poisson", poisson, -1, 0.5, low_inclusive=False)
    beta = finite("beta", beta)
    return 3.0 * finite("load", load) / (2.0 * math.pi * thickness**2) * (
        (1.0 + poisson) * math.log(2.0 * short_side / (math.pi * equivalent_radius)) + beta)


def central_load_deflection(alpha: float, load: float, short_side: float, youngs_modulus: float,
                            thickness: float) -> float:
    """``alpha W b^2 / (E t^3)``."""
    short_side = positive("short_side", short_side)
    youngs_modulus = positive("youngs_modulus", youngs_modulus)
    thickness = positive("thickness", thickness)
    return finite("alpha", alpha) * finite("load", load) * short_side**2 / (youngs_modulus * thickness**3)


def patch_load_stress(beta: float, load: float, thickness: float) -> float:
    """``beta W / t^2``."""
    thickness = positive("thickness", thickness)
    return finite("beta", beta) * finite("load", load) / thickness**2


def deflection_limit(span_mm: float, ratio: float = 200.0, cap_mm: float | None = 6.0) -> float:
    """Allowable deflection ``min(span / ratio, cap)``, mm.

    ``span_mm`` and ``cap_mm`` are in millimetres; the 6 mm default cap is a
    fixed length, so the span must be in millimetres too (a 2 m span is
    ``2000``). No cap when ``cap_mm`` is None. The 1/200 ratio and 6 mm cap
    are workbook defaults, not a cited code limit.
    """
    limit = positive("span_mm", span_mm) / positive("ratio", ratio)
    if cap_mm is None:
        return limit
    return min(limit, positive("cap_mm", cap_mm))
