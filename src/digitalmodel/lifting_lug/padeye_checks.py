"""Built-up padeye checks: main plate with cheek plates, and a padeye base section.

Two families of closed-form checks are collected here.

1. Working-stress padeye checks of the kind found in AISC ASD (9th ed.)
   practice, for a main plate stiffened by up to two pairs of cheek plates
   (any consistent units, e.g. N, mm, MPa):

   * pin bearing ``P / (D_pin * sum(t))`` against ``0.9 Fy`` (AISC ASD 9th ed.
     J8, bearing on pins);
   * shear pull-out through two planes per plate, ``P / (2 sum((R_i - D_h/2) t_i))``,
     against ``0.4 Fy`` (AISC ASD 9th ed. F4);
   * net tension across the hole, ``P / sum((2 R_i - D_h) t_i)``, against
     ``0.6 Fy`` (AISC ASD 9th ed. D1);
   * load carried by one cheek plate in proportion to its thickness, and the
     shear on its circumferential fillet weld;
   * a built-up base cross-section from rectangles and the combined stress
     ``sqrt(fx^2 + fy^2 - fx fy + 3 fs^2)`` (von Mises for plane stress)
     against ``0.66 Fy``.

   Cheek plates are commonly limited in effective thickness to a fraction of
   the plate they are welded to (e.g. 0.75 t); the fraction is an input.

2. Padeye sizing in the form of API Spec 17D, Annex K (subsea lifting
   padeyes), with the shackle working-load rule of DNV 2.7-1 (offshore
   containers, sec. 8): design load per lift point, hole/thickness/radius
   limits from the shackle dimensions, pad-eye height and length, and the
   tear-out, shear, tension, bending and combined weld stresses on a full
   penetration weld group. SI units: kg, N, mm, MPa. The code factors are
   parameters with the values printed in the code as defaults; check them
   against the edition you work to.

Results are nominal (P/A, Mc/I) stresses; contact peaks, pin bending and
hole ovalisation are not included.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Sequence

__all__ = [
    "PlateLayer",
    "effective_cheek_thickness",
    "pin_hole_diameter",
    "padeye_radii_from_pin",
    "padeye_bearing_stress",
    "padeye_pullout_shear_area",
    "padeye_net_tension_area",
    "cheek_plate_load",
    "ring_fillet_weld_throat_area",
    "shackle_jaw_side_gap",
    "sling_clearance",
    "Rectangle",
    "BuiltUpSection",
    "built_up_section",
    "padeye_base_moments",
    "combined_stress",
    "api17d_padeye_design_load",
    "dnv_shackle_wll",
    "max_shackle_pin_diameter",
    "api17d_hole_limits",
    "api17d_thickness_limits",
    "api17d_min_radius",
    "api17d_weld_height",
    "api17d_clearance",
    "api17d_padeye_height",
    "api17d_padeye_length",
    "Api17dWeldStresses",
    "api17d_weld_stresses",
    "api17d_tearout_stress",
    "api17d_checks",
]


def _pos(value: float, name: str) -> float:
    if not math.isfinite(value) or value <= 0.0:
        raise ValueError(f"{name} must be finite and positive")
    return float(value)


def _nonneg(value: float, name: str) -> float:
    if not math.isfinite(value) or value < 0.0:
        raise ValueError(f"{name} must be finite and non-negative")
    return float(value)


# ---------------------------------------------------------------------------
# 1. Built-up padeye (main plate + cheek plates), working stress
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class PlateLayer:
    """One plate in the pin-hole build-up.

    ``count`` is how many such plates there are (1 for the main plate, 2 for a
    symmetric pair of cheek plates). ``radius`` is the plate's outer radius
    about the hole centre; ``thickness`` its (effective) thickness.
    """

    radius: float
    thickness: float
    count: int = 1


def effective_cheek_thickness(cheek: float, parent: float, fraction: float = 0.75) -> float:
    """Effective cheek-plate thickness, ``min(t_cheek, fraction * t_parent)``."""
    return min(_nonneg(cheek, "cheek"), _pos(fraction, "fraction") * _nonneg(parent, "parent"))


def pin_hole_diameter(pin: float, clearance: float = 3.0, ratio: float = 1.05) -> float:
    """Pin-hole diameter ``max(D + clearance, ratio * D)`` (clearance in pin units).

    The defaults (3 mm or 5 %, whichever is larger) are a common rule of thumb
    for a close-fitting shackle pin.
    """
    pin = _pos(pin, "pin")
    return max(pin + _nonneg(clearance, "clearance"), _pos(ratio, "ratio") * pin)


def padeye_radii_from_pin(pin: float, main: float = 2.0, cheek: float = 1.75,
                          second_cheek: float = 1.5) -> tuple[float, float, float]:
    """First-guess radii as multiples of the pin diameter: main, cheek, second cheek."""
    pin = _pos(pin, "pin")
    return main * pin, cheek * pin, second_cheek * pin


def _thickness(layers: Sequence[PlateLayer]) -> float:
    total = sum(layer.count * _nonneg(layer.thickness, "thickness") for layer in layers)
    return _pos(total, "total thickness")


def padeye_bearing_stress(load: float, pin: float, layers: Sequence[PlateLayer]) -> float:
    """Nominal pin bearing stress ``P / (D_pin * sum(n_i t_i))``."""
    return _nonneg(load, "load") / (_pos(pin, "pin") * _thickness(layers))


def padeye_pullout_shear_area(hole: float, layers: Sequence[PlateLayer]) -> float:
    """Two-plane shear pull-out area ``2 * sum(n_i (R_i - D_h/2) t_i)``.

    Layers with zero thickness contribute nothing whatever their radius.
    """
    hole = _pos(hole, "hole")
    area = 0.0
    for layer in layers:
        if layer.thickness == 0.0:
            continue
        area += layer.count * (layer.radius - hole / 2.0) * layer.thickness
    return 2.0 * area


def padeye_net_tension_area(hole: float, layers: Sequence[PlateLayer]) -> float:
    """Net section across the hole ``sum(n_i (2 R_i - D_h) t_i)``."""
    hole = _pos(hole, "hole")
    return sum(layer.count * (2.0 * layer.radius - hole) * layer.thickness
               for layer in layers if layer.thickness != 0.0)


def cheek_plate_load(load: float, cheek_thickness: float, layers: Sequence[PlateLayer]) -> float:
    """Load taken by one cheek plate, shared in proportion to bearing thickness."""
    return _nonneg(load, "load") * _nonneg(cheek_thickness, "cheek_thickness") / _thickness(layers)


def ring_fillet_weld_throat_area(radius: float, leg: float) -> float:
    """Throat area of a circular fillet weld of radius ``R``: ``2 pi R a / sqrt(2)``."""
    return 2.0 * math.pi * _pos(radius, "radius") * _nonneg(leg, "leg") / math.sqrt(2.0)


def shackle_jaw_side_gap(jaw_width: float, total_thickness: float) -> float:
    """Clear gap each side of the padeye inside the shackle jaw."""
    return (_pos(jaw_width, "jaw_width") - _pos(total_thickness, "total_thickness")) / 2.0


def sling_clearance(shackle_inside_length: float, sling_diameter: float,
                    radius: float, hole: float) -> float:
    """Gap between sling and padeye crown inside the shackle bow.

    ``C_shackle - d_sling - (R - D_h/2)``.
    """
    return shackle_inside_length - sling_diameter - (radius - hole / 2.0)


@dataclass(frozen=True)
class Rectangle:
    """Rectangle of width ``b`` (along x) and depth ``h`` (along y), centroid at y."""

    b: float
    h: float
    y: float


@dataclass(frozen=True)
class BuiltUpSection:
    area: float
    centroid_y: float
    ixx: float  # about the horizontal centroidal axis
    iyy: float  # about the vertical axis of symmetry (all rectangles centred on it)
    ixx_own: float  # sum of b h^3 / 12
    ixx_transfer: float  # sum of A d^2


def built_up_section(rects: Sequence[Rectangle]) -> BuiltUpSection:
    """Area, centroid and second moments of rectangles symmetric about x = 0.

    Parallel-axis theorem: ``I = sum(b h^3/12) + sum(A (y - y_bar)^2)``.
    """
    area = sum(r.b * r.h for r in rects)
    _pos(area, "section area")
    ybar = sum(r.b * r.h * r.y for r in rects) / area
    own = sum(r.b * r.h ** 3 / 12.0 for r in rects)
    transfer = sum(r.b * r.h * (r.y - ybar) ** 2 for r in rects)
    iyy = sum(r.h * r.b ** 3 / 12.0 for r in rects)
    return BuiltUpSection(area, ybar, own + transfer, iyy, own, transfer)


def padeye_base_moments(in_plane: float, vertical: float, out_of_plane: float,
                        hole_height: float, vertical_offset: float) -> tuple[float, float]:
    """Moments at the padeye base from the pin forces.

    ``in_plane`` acts horizontally in the plate plane at the hole height,
    ``vertical`` acts along the plate at a lever ``vertical_offset`` from the
    base section's neutral axis, ``out_of_plane`` acts normal to the plate at
    the hole height. Returns ``(M_out, M_in)``:
    ``M_out = F_out * h`` and ``M_in = -F_in * h + F_v * e``.
    """
    return out_of_plane * hole_height, -in_plane * hole_height + vertical * vertical_offset


def combined_stress(fx: float, fy: float, fs: float, *, abs_cross_term: bool = False) -> float:
    """Plane-stress von Mises ``sqrt(fx^2 + fy^2 - fx fy + 3 fs^2)``.

    With ``abs_cross_term`` the cross term is ``-|fx fy|``, a conservative
    variant that ignores the relief from normal stresses of opposite sign.
    """
    cross = abs(fx * fy) if abs_cross_term else fx * fy
    return math.sqrt(fx * fx + fy * fy - cross + 3.0 * fs * fs)


# ---------------------------------------------------------------------------
# 2. API Spec 17D Annex K form padeye sizing
# ---------------------------------------------------------------------------


def api17d_padeye_design_load(mass_kg: float, lift_points: int, sling_angle_deg: float,
                              laf: float, *, g: float = 9.80665,
                              single_point_factor: float = 5.0,
                              multi_point_factor: float = 3.0) -> float:
    """Design load on one padeye, N.

    One lift point: ``Fp = 5 * W * LAF * g``. Two to four lift points:
    ``Fp = 3 * W * LAF * g / ((n - 1) cos(alpha))``, with ``alpha`` the sling
    angle from vertical, the most-loaded-point convention that one point may
    go slack. More than four points is outside the rule.
    """
    _pos(mass_kg, "mass_kg")
    _pos(laf, "laf")
    if lift_points == 1:
        return single_point_factor * mass_kg * laf * g
    if 2 <= lift_points <= 4:
        return multi_point_factor * mass_kg / ((lift_points - 1) * math.cos(math.radians(sling_angle_deg))) * laf * g
    raise ValueError("lift_points must be 1 to 4")


def dnv_shackle_wll(set_wll: float, lift_points: int, sling_angle_deg: float) -> float:
    """Minimum shackle WLL from the lifting-set WLL (DNV 2.7-1 sec. 8 rule).

    Four legs: ``WLL / (3 cos v)``; two or three legs: ``WLL / (2 cos v)``;
    one leg: ``WLL``. Same units as ``set_wll``.
    """
    c = math.cos(math.radians(sling_angle_deg))
    if lift_points == 4:
        return set_wll / (3.0 * c)
    if lift_points in (2, 3):
        return set_wll / (2.0 * c)
    if lift_points == 1:
        return set_wll
    raise ValueError("lift_points must be 1 to 4")


def max_shackle_pin_diameter(nominal: float, plus_tolerance_pct: float, coating: float = 0.0) -> float:
    """Largest pin diameter: ``B (1 + tol/100) + 2 * coating``."""
    return _pos(nominal, "nominal") * (1.0 + plus_tolerance_pct / 100.0) + 2.0 * _nonneg(coating, "coating")


def api17d_hole_limits(pin_max: float, upper: float = 1.06, lower: float = 1.03) -> tuple[float, float]:
    """Hole diameter limits ``(lower * B, upper * B)`` from the largest pin diameter."""
    return lower * _pos(pin_max, "pin_max"), upper * pin_max


def api17d_thickness_limits(jaw_width: float, lower: float = 0.75, upper: float = 0.9) -> tuple[float, float]:
    """Padeye thickness limits ``(0.75 A, 0.9 A)`` from the shackle jaw width ``A``."""
    return lower * _pos(jaw_width, "jaw_width"), upper * jaw_width


def api17d_min_radius(hole_max: float, factor: float = 1.75) -> float:
    """Minimum padeye radius ``1.75 * DH_max``."""
    return factor * _pos(hole_max, "hole_max")


def api17d_weld_height(min_thickness: float, factor: float = 0.5) -> float:
    """Full-penetration weld height ``h = 0.5 * t_min``."""
    return factor * _pos(min_thickness, "min_thickness")


def api17d_clearance(design_load_n: float, threshold_n: float = 57_827.0,
                     large_mm: float = 25.4, small_mm: float = 12.7) -> float:
    """Clearance below the shackle, mm: 25.4 mm (1 in) above 57 827 N (13 000 lbf), else 12.7 mm."""
    return large_mm if design_load_n > threshold_n else small_mm


def api17d_padeye_height(flange_width: float, weld_height: float, clearance: float) -> float:
    """Height from base to hole centre ``H = F/2 + h + C``."""
    return flange_width / 2.0 + weld_height + clearance


def api17d_padeye_length(radius: float, height: float, weld_height: float,
                         angle_deg: float = 30.0) -> float:
    """Base length ``L = 2 (R / cos 30 + (H - h) tan 30)``."""
    a = math.radians(angle_deg)
    return 2.0 * (radius / math.cos(a) + (height - weld_height) * math.tan(a))


def api17d_tearout_stress(load_n: float, radius: float, hole: float, thickness: float) -> float:
    """Tear-out stress ``3 Fp / (2 R t - DH t)``, MPa for N and mm."""
    return 3.0 * load_n / (2.0 * radius * thickness - hole * thickness)


@dataclass(frozen=True)
class Api17dWeldStresses:
    throat_area: float
    shear_force: float
    shear_stress: float
    tensile_force: float
    tensile_stress: float
    moment: float
    lever: float
    inertia: float
    bending_stress: float
    direct_stress: float
    max_shear_stress: float


def api17d_weld_stresses(load_n: float, sling_angle_deg: float, weld_height: float,
                         length: float, thickness: float, height: float, *,
                         throat_factor: float = 0.707,
                         out_of_plane_fraction: float = 0.05) -> Api17dWeldStresses:
    """Stresses on the two-sided base weld group (length ``L``, thickness ``t``).

    * throat area ``Aw = 2 * 0.707 h (L + t)``;
    * shear force ``Sf = Fp sin(alpha) + 0.05 Fp`` (5 % lateral force as in
      API RP 2A-WSD 5.4.2.1) and ``Ss = Sf / Aw``;
    * tension ``Tp = Fp cos(alpha)``, ``ST = Tp / Aw``;
    * bending ``M = Sf H``, lever ``y = (L + 2*h)/2``,
      ``Iw = 0.707 h L^2 (3t + L) / 6``, ``SB = M y / Iw``;
    * ``SD = SB + ST`` and ``tau_max = sqrt((SD/2)^2 + Ss^2)``.
    """
    a = math.radians(sling_angle_deg)
    aw = 2.0 * throat_factor * weld_height * (length + thickness)
    sf = load_n * math.sin(a) + out_of_plane_fraction * load_n
    tp = load_n * math.cos(a)
    m = sf * height
    y = (length + 2.0 * weld_height) / 2.0
    iw = throat_factor * weld_height * length ** 2 * (3.0 * thickness + length) / 6.0
    ss, st, sb = sf / aw, tp / aw, m * y / iw
    sd = sb + st
    return Api17dWeldStresses(aw, sf, ss, tp, st, m, y, iw, sb, sd,
                              math.sqrt((sd / 2.0) ** 2 + ss ** 2))


def api17d_checks(yield_mpa: float, tearout: float, weld: Api17dWeldStresses, *,
                  reusable: bool, reusable_factor: float = 0.85,
                  shear_sf: float = 1.44, tension_sf: float = 1.67,
                  bending_sf: float = 1.52) -> dict[str, bool]:
    """Pass/fail of the tear-out and weld stress checks.

    Permanently installed equipment uses ``Sy``; reusable lifting equipment
    uses ``0.85 Sy``. Tear-out must not exceed the strength; shear, tension,
    bending and maximum shear must leave safety factors of at least
    1.44, 1.67, 1.52 and 1.44.
    """
    s = yield_mpa * (reusable_factor if reusable else 1.0)
    return {
        "tearout": 0.0 < tearout <= s,
        "shear": s / weld.shear_stress >= shear_sf,
        "tension": s / weld.tensile_stress >= tension_sf,
        "bending": s / weld.bending_stress >= bending_sf,
        "max_shear": s / weld.max_shear_stress >= shear_sf,
    }
