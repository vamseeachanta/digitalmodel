"""Padeye design-space study: five failure mechanisms per design, the governing one marked.

One allowable-stress basis is used for every mechanism, AISC ASD (9th edition,
June 1989). The clauses and factors below are assumed. Code compliance is
not established. This comparison uses geometric areas without effective-width
or detailing checks for pin-connected members.

| Mechanism | Stress | Allowable | Clause (assumed) |
|---|---|---|---|
| bearing | ``P / (D_pin t_total)`` | ``0.90 Fy`` | J8, bearing on pins |
| tear_out | ``P / (2 sum(n_i (a_i - D_h/2) t_i))`` | ``0.40 Fy`` | F4, shear |
| net_tension | ``P / sum(n_i (w_i - D_h) t_i)`` | ``0.45 Fy`` | D3.1, pin-connected net area |
| cheek_weld | ``P t_c / t_total`` over ``2 pi R_c weld_leg_mm / sqrt(2)`` | ``0.30 F_EXX`` | J2.5, fillet weld shear |
| out_of_plane | ``fa / (0.60 Fy) + fb / (0.75 Fy)`` at the base | 1 | H2-1, D1 and F2.1 |

``t_total = t + 2 t_c``. The main plate has edge distance ``a`` (hole centre
to the loaded edge) and width ``w`` across the hole; a cheek plate is a disc of
radius ``R_c``, so ``a_i = R_c`` and ``w_i = 2 R_c`` for it. At the base the
main plate alone (length ``L``, thickness ``t``) carries ``fa = P / (L t)``
and ``fb = f_side P h / (L t^2 / 6)``, where ``f_side`` is the out-of-plane
force as a fraction of the design load ``P`` and ``h`` its lever above the
base. Every utilisation is stress over allowable and so is linear in ``P``.
Results are nominal stresses; pin bending, contact peaks and ovalisation are
not included. The hole is centred across the width. The full ring weld has
equal legs on the cheek and main plate. The fit check covers the specified
width, edge and height only. Screening result. Verify with a qualified engineer before use.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, fields

from digitalmodel.common import validate as _v

__all__ = ["MECHANISMS", "PadeyeDesign", "mechanism_utilisations", "governing_table",
           "SAMPLE_DESIGNS"]

MECHANISMS = ("bearing", "tear_out", "net_tension", "cheek_weld", "out_of_plane")
_BEARING, _SHEAR, _NET, _WELD = 0.90, 0.40, 0.45, 0.30
_TENSION, _WEAK_BENDING = 0.60, 0.75


@dataclass(frozen=True)
class PadeyeDesign:
    """Padeye geometry in mm; ``cheek_thickness_mm`` is one of two equal cheeks."""

    name: str
    pin_diameter_mm: float
    hole_diameter_mm: float
    plate_thickness_mm: float
    edge_distance_mm: float
    width_mm: float
    base_length_mm: float
    hole_height_mm: float
    cheek_thickness_mm: float = 0.0
    cheek_radius_mm: float = 0.0
    weld_leg_mm: float = 0.0


def _geometry(design: PadeyeDesign) -> dict[str, float]:
    if not isinstance(design, PadeyeDesign):
        raise TypeError(f"design must be a PadeyeDesign, got {type(design).__name__}")
    if not isinstance(design.name, str) or not design.name.strip():
        raise ValueError("design.name must be a nonempty string")
    positive = {f.name for f in fields(PadeyeDesign)[1:8]}
    g = {f.name: (_v.positive if f.name in positive else _v.non_negative)(
        f.name, getattr(design, f.name)) for f in fields(PadeyeDesign)[1:]}
    r = g["hole_diameter_mm"] / 2.0
    if g["pin_diameter_mm"] > g["hole_diameter_mm"]:
        raise ValueError("pin_diameter_mm must not exceed hole_diameter_mm")
    if g["edge_distance_mm"] <= r or g["width_mm"] <= g["hole_diameter_mm"]:
        raise ValueError("edge_distance_mm and width_mm must leave a ligament past the hole")
    if g["hole_height_mm"] <= r:
        raise ValueError("hole_height_mm must leave a ligament above the base")
    if g["cheek_thickness_mm"] > 0:
        leg = g["weld_leg_mm"]
        if g["cheek_radius_mm"] <= r or leg <= 0:
            raise ValueError("cheek_radius_mm must exceed the hole radius and weld_leg_mm be positive")
        if leg > g["cheek_thickness_mm"]:
            raise ValueError("weld_leg_mm must fit on cheek_thickness_mm")
        if g["cheek_radius_mm"] + leg > min(
            g["edge_distance_mm"], g["width_mm"] / 2, g["hole_height_mm"]
        ):
            raise ValueError("cheek_radius_mm plus weld_leg_mm must fit within edge_distance_mm, "
                             "half width_mm and hole_height_mm")
    return g


def mechanism_utilisations(design: PadeyeDesign, design_load_kn: float, yield_mpa: float,
                           electrode_mpa: float, *, side_fraction: float = 0.05) -> dict:
    """Utilisation of each mechanism in ``MECHANISMS`` and the governing one.

    ``design_load_kn`` >= 0; ``yield_mpa`` (plate Fy) and ``electrode_mpa``
    (weld metal F_EXX) > 0; ``side_fraction`` in [0, 1], default 0.05 (the 5 %
    side force of API RP 2A-WSD 5.4.2.1, assumed). Lengths: pin, hole, plate,
    edge, width, base length and lever > 0; cheek thickness, radius and weld
    leg >= 0, radius and leg required with cheeks. Every input must be a real
    finite Python or NumPy number: booleans, None, text, complex, NaN, inf and
    time values are refused. Without cheeks ``cheek_weld`` is None. The
    governing mechanism is chosen from the utilisations at 1 N, so it is the
    same at every load, zero included. A calculation outside the finite
    range of the section properties or utilisations raises ValueError.
    """
    g = _geometry(design)
    p = 1000.0 * _v.non_negative("design_load_kn", design_load_kn)  # N
    fy = _v.positive("yield_mpa", yield_mpa)
    fexx = _v.positive("electrode_mpa", electrode_mpa)
    side = _v.in_range("side_fraction", side_fraction, 0.0, 1.0)
    t, tc, rc = g["plate_thickness_mm"], g["cheek_thickness_mm"], g["cheek_radius_mm"]
    d_h, total = g["hole_diameter_mm"], g["plate_thickness_mm"] + 2.0 * g["cheek_thickness_mm"]
    shear_area = 2.0 * ((g["edge_distance_mm"] - d_h / 2.0) * t + 2.0 * (rc - d_h / 2.0) * tc)
    net_area = (g["width_mm"] - d_h) * t + 2.0 * (2.0 * rc - d_h) * tc
    base, h = g["base_length_mm"], g["hole_height_mm"]
    modulus = _v.positive("base section modulus", base * t * t / 6.0)
    # Rank at unit load even when the applied load is zero.
    try:
        unit = {
            "bearing": 1.0 / (g["pin_diameter_mm"] * total) / (_BEARING * fy),
            "tear_out": 1.0 / shear_area / (_SHEAR * fy),
            "net_tension": 1.0 / net_area / (_NET * fy),
            "cheek_weld": None if tc == 0.0 else (tc / total) / (
                2.0 * math.pi * rc * g["weld_leg_mm"] / math.sqrt(2.0)) / (_WELD * fexx),
            "out_of_plane": 1.0 / (base * t) / (_TENSION * fy)
            + side * h / modulus / (_WEAK_BENDING * fy),
        }
    except ZeroDivisionError as exc:
        raise ValueError("section area or allowable stress underflows to zero") from exc
    for name, value in unit.items():
        if value is not None:
            _v.positive(f"{name} utilisation per newton", value)
    governing = max((k for k in MECHANISMS if unit[k] is not None), key=lambda k: unit[k])
    util = {k: None if u is None else _v.finite(f"{k} utilisation", p * u) for k, u in unit.items()}
    return {**util, "governing": governing}


# Sample set for one design load (1000 kN, Fy 355 MPa, F_EXX 482 MPa, 5 % side
# force): each synthetic design has a different governing mechanism.
SAMPLE_DESIGNS = (
    PadeyeDesign("D1 small pin", 50.0, 52.0, 50.0, 160.0, 300.0, 400.0, 150.0),
    PadeyeDesign("D2 short edge", 80.0, 84.0, 50.0, 100.0, 260.0, 400.0, 150.0),
    PadeyeDesign("D3 narrow plate", 80.0, 84.0, 50.0, 160.0, 180.0, 400.0, 150.0),
    PadeyeDesign("D4 small cheek weld", 80.0, 84.0, 30.0, 110.0, 220.0, 400.0, 150.0,
                 20.0, 90.0, 4.0),
    PadeyeDesign("D5 thin tall plate", 80.0, 84.0, 25.0, 110.0, 220.0, 300.0, 250.0,
                 25.0, 100.0, 10.0),
)


def governing_table(designs, design_load_kn: float, yield_mpa: float, electrode_mpa: float,
                    *, side_fraction: float = 0.05) -> list[dict]:
    """Return one row per named design. Supply at least one design."""
    rows = []
    for design in designs:
        result = mechanism_utilisations(design, design_load_kn, yield_mpa, electrode_mpa,
                                        side_fraction=side_fraction)
        rows.append({"design": design.name, **result})
    if not rows:
        raise ValueError("designs must contain at least one PadeyeDesign")
    return rows
