"""Built-up padeye checks: main plate with cheek plates, and a padeye base section.

Two families of closed-form checks are collected here.

1. Nominal stresses and geometric areas for a main plate stiffened by up to
   two pairs of cheek plates (any consistent units, e.g. N, mm, MPa):

   * pin bearing ``P / (D_pin * sum(t))``. AISC ASD (9th ed., 1989) J8
     compares bearing on pins with ``0.90 Fy``;
   * the geometric shear pull-out area through two planes per plate,
     ``2 sum((R_i - D_h/2) t_i)``;
   * the geometric net area across the hole, ``sum((2 R_i - D_h) t_i)``;
   * load carried by one cheek plate in proportion to its thickness, and the
     throat area of its circumferential fillet weld;
   * a built-up base cross-section from rectangles and the plane-stress
     von Mises stress ``sqrt(fx^2 + fy^2 - fx fy + 3 fs^2)``.

   The two areas are geometric, not permitted design areas. AISC ASD (1989)
   D1 gives ``0.60 Fy`` on the gross area and ``0.50 Fu`` on the effective
   net area of a tension member; D3.1 gives ``0.45 Fy`` on the net area of a
   pin-connected member, and D3 also limits the plate width that may be
   counted beyond the hole. None of those limits or allowables is applied
   here. Choose the design area and the allowable stress for the code you
   work to, and compare the stress from ``load / area`` against it.

   Cheek plates are commonly limited in effective thickness to a fraction of
   the plate they are welded to (e.g. 0.75 t); the fraction is an input.

2. Padeye sizing in the form of the padeye procedure in API Spec 17D (subsea
   lifting padeyes), with the lift-point load and shackle working-load rules
   of DNV 2.7-1 (offshore containers, June 2013, sec. 4.2.3 and 8): design load
   per lift point, hole/thickness/radius limits from the shackle dimensions,
   pad-eye height and length, and the tear-out, shear, tension, bending and
   combined weld stresses on a full penetration weld group. SI units: kg, N,
   mm, MPa. Sling angles are from vertical and limited to 0 to 45 degrees,
   the range DNV 2.7-1 covers.

   Edition basis: API Spec 17D, 3rd edition (October 2021), Annex G (padeye
   design), as amended by Addendum 1 (December 2022), which is the basis for
   clauses G.11, G.14, G.17, G.19 and G.22. The acceptance limits in
   ``api17d_checks`` are fixed at those limits: tear-out at most 0.85 Sy, weld
   shear and maximum shear at most Sy / 2.5, tension at most Sy / 1.67 and
   bending at most Sy / 1.52, the same for every equipment type. They are not
   parameters. The 0.75 to 0.90 jaw-width
   rule, the 1.75 radius rule, the half-thickness weld, the 30 degree spread
   and the 12.7/25.4 mm clearance also follow Annex G. The source workbook's
   own policy (a 0.85 reduction of Sy for reusable equipment only, and a
   1.44 margin on Sy / sqrt(3) for shear) is kept apart in
   ``api17d_workbook_policy_checks``; it is not a code check. The 1.03/1.06
   hole factors and the 5 and 3 load factors used with a lift amplification
   factor are workbook values not checked against any edition; those are
   parameters.

Results are nominal (P/A, Mc/I) stresses; contact peaks, pin bending and
hole ovalisation are not included.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from numbers import Integral
from typing import Sequence

from digitalmodel.common import validate as _v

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
    "PadeyeBaseMoments",
    "padeye_base_moments",
    "combined_stress",
    "api17d_padeye_design_load",
    "MAX_SLING_ANGLE_DEG",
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
    "api17d_workbook_policy_checks",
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
    """Geometric two-plane shear pull-out area ``2 * sum(n_i (R_i - D_h/2) t_i)``.

    Layers with zero thickness contribute nothing whatever their radius. This
    is the full ligament area; it is not reduced to a permitted design area
    and carries no allowable (see the module notes).
    """
    hole = _pos(hole, "hole")
    area = 0.0
    for layer in layers:
        if layer.thickness == 0.0:
            continue
        area += layer.count * (layer.radius - hole / 2.0) * layer.thickness
    return 2.0 * area


def padeye_net_tension_area(hole: float, layers: Sequence[PlateLayer]) -> float:
    """Geometric net section across the hole ``sum(n_i (2 R_i - D_h) t_i)``.

    The full width ``2 R`` is counted. AISC ASD (1989) D3 limits the width
    beyond a pin hole that may be counted and gives ``0.45 Fy`` on that net
    area; neither the limit nor the allowable is applied here.
    """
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
    rects = [Rectangle(_v.finite("b", r.b), _v.finite("h", r.h), _v.finite("y", r.y)) for r in rects]
    area = sum(r.b * r.h for r in rects)
    _pos(area, "section area")
    ybar = sum(r.b * r.h * r.y for r in rects) / area
    own = sum(r.b * r.h ** 3 / 12.0 for r in rects)
    transfer = sum(r.b * r.h * (r.y - ybar) ** 2 for r in rects)
    iyy = sum(r.h * r.b ** 3 / 12.0 for r in rects)
    return BuiltUpSection(area, ybar, own + transfer, iyy, own, transfer)


class PadeyeBaseMoments(tuple):
    """``(M_out, M_in)``, with the levers used in ``out_of_plane_lever`` and ``in_plane_lever``."""

    def __new__(cls, m_out: float, m_in: float, out_of_plane_lever: float, in_plane_lever: float):
        moments = super().__new__(cls, (m_out, m_in))
        moments.out_of_plane_lever = out_of_plane_lever
        moments.in_plane_lever = in_plane_lever
        return moments

    def __getnewargs__(self):
        return (*self, self.out_of_plane_lever, self.in_plane_lever)


def padeye_base_moments(in_plane: float, vertical: float, out_of_plane: float,
                        hole_height: float, vertical_offset: float, *,
                        out_of_plane_lever: float | None = None) -> PadeyeBaseMoments:
    """Moments at the padeye base from the pin forces.

    ``in_plane`` acts horizontally in the plate plane at the hole height
    ``h``; ``vertical`` acts along the plate at a lever ``vertical_offset``
    from the base section's neutral axis; ``out_of_plane`` acts normal to the
    plate at ``out_of_plane_lever`` above the base section: the height of its
    load point (shackle contact, or the hole centre plus any depth from the
    plate root down to the checked section). The default is ``h``, the
    centre of the pin hole, where the 5 % side force of API RP 2A-WSD
    5.4.2.1 is taken to act (assumed: the clause text was not read). Returns
    ``(M_out, M_in)`` with the levers used as attributes:
    ``M_out = F_out * h_out`` and ``M_in = -F_in * h + F_v * e``.

    Forces and ``vertical_offset`` must be real and finite (any sign); the
    two levers real, finite and positive. Booleans, None (other than the
    lever default), text, complex, masked values, NaN, inf, timedelta and
    datetime are refused for every input.
    """
    f_in, f_v = _v.finite("in_plane", in_plane), _v.finite("vertical", vertical)
    f_out = _v.finite("out_of_plane", out_of_plane)
    h = _v.positive("hole_height", hole_height)
    e = _v.finite("vertical_offset", vertical_offset)
    h_out = h if out_of_plane_lever is None else _v.positive("out_of_plane_lever",
                                                             out_of_plane_lever)
    return PadeyeBaseMoments(f_out * h_out, -f_in * h + f_v * e, h_out, h)


def combined_stress(fx: float, fy: float, fs: float) -> float:
    """Plane-stress von Mises ``sqrt(fx^2 + fy^2 - fx fy + 3 fs^2)``.

    Normal stresses keep their signs: for ``fx = -fy`` the cross term adds to
    the result. No allowable is attached; compare with the limit of the code
    you work to.
    """
    fx, fy, fs = _v.finite("fx", fx), _v.finite("fy", fy), _v.finite("fs", fs)
    return math.sqrt(fx * fx + fy * fy - fx * fy + 3.0 * fs * fs)


# ---------------------------------------------------------------------------
# 2. API Spec 17D (2021) Annex G padeye sizing
# ---------------------------------------------------------------------------


MAX_SLING_ANGLE_DEG = 45.0
"""Largest sling angle from vertical covered by DNV 2.7-1 (June 2013)."""


def _sling_angle(sling_angle_deg: float) -> float:
    if not (math.isfinite(sling_angle_deg) and 0.0 <= sling_angle_deg <= MAX_SLING_ANGLE_DEG):
        raise ValueError(
            f"sling_angle_deg must lie in [0, {MAX_SLING_ANGLE_DEG:g}] degrees from vertical; "
            "larger angles are outside DNV 2.7-1 (June 2013)"
        )
    return math.radians(sling_angle_deg)


def api17d_padeye_design_load(mass_kg: float, lift_points: int, sling_angle_deg: float,
                              laf: float, *, g: float = 9.80665,
                              single_point_factor: float = 5.0,
                              multi_point_factor: float = 3.0) -> float:
    """Design load on one padeye, N.

    One lift point: ``Fp = 5 * W * LAF * g``. Two to four lift points:
    ``Fp = 3 * W * LAF * g / ((n - 1) cos(alpha))``, with ``alpha`` the sling
    angle from vertical (one point may go slack; the DNV 2.7-1 form); ``alpha``
    in 0 to 45 degrees, at most four points. 3Rg and 5Rg are the whole design
    force, so ``laf`` must be finite and at least 1: 1 gives the rule, above 1
    is a workbook margin not checked against an edition.
    """
    mass_kg = _v.positive("mass_kg", mass_kg)
    g = _v.positive("g", g)
    if (not isinstance(lift_points, Integral) or isinstance(lift_points, bool)
            or not 1 <= _v.finite("lift_points", lift_points) <= 4):
        raise ValueError("lift_points must be an integer from 1 to 4")
    laf = _v.real("laf", laf)
    if not (math.isfinite(laf) and laf >= 1.0):
        raise ValueError("laf must be finite and at least 1")
    a = _sling_angle(_v.finite("sling_angle_deg", sling_angle_deg))
    if lift_points == 1:
        return _v.positive("single_point_factor", single_point_factor) * mass_kg * laf * g
    factor = _v.positive("multi_point_factor", multi_point_factor)
    return factor * mass_kg / ((int(lift_points) - 1) * math.cos(a)) * laf * g


def dnv_shackle_wll(set_wll: float, lift_points: int, sling_angle_deg: float) -> float:
    """Minimum shackle WLL from the lifting-set WLL (DNV 2.7-1 sec. 8 rule).

    Four legs: ``WLL / (3 cos v)``; two legs: ``WLL / (2 cos v)``; one leg:
    ``WLL``. Same units as ``set_wll``. DNV 2.7-1 tabulates one, two and four
    leg sets only, so three legs raise ``ValueError``; ``v`` must lie in 0 to
    45 degrees.
    """
    _pos(set_wll, "set_wll")
    c = math.cos(_sling_angle(sling_angle_deg))
    if lift_points == 4:
        return set_wll / (3.0 * c)
    if lift_points == 2:
        return set_wll / (2.0 * c)
    if lift_points == 1:
        return set_wll
    raise ValueError("lift_points must be 1, 2 or 4 (DNV 2.7-1 has no three-leg rule)")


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
    load = _v.non_negative("design_load_n", design_load_n)
    return large_mm if load > _v.positive("threshold_n", threshold_n) else small_mm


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
    """Nominal stresses on the base weld group, MPa for N and mm.

    ``in_plane`` terms come from the horizontal sling component in the plane
    of the padeye, bending the group about its strong axis. ``out_of_plane``
    terms come from the side force normal to the padeye, bending the group
    about its weak axis. ``shear_stress`` is the vector sum of both shears and
    ``bending_stress`` the sum of both bending stresses at the weld corner.
    """

    throat_area: float
    in_plane_shear_force: float
    out_of_plane_shear_force: float
    shear_stress: float
    tensile_force: float
    tensile_stress: float
    in_plane_moment: float
    out_of_plane_moment: float
    in_plane_lever: float
    out_of_plane_lever: float
    in_plane_inertia: float
    out_of_plane_inertia: float
    in_plane_bending_stress: float
    out_of_plane_bending_stress: float
    bending_stress: float
    direct_stress: float
    max_shear_stress: float


def api17d_weld_stresses(load_n: float, sling_angle_deg: float, weld_height: float,
                         length: float, thickness: float, height: float, *,
                         static_sling_load_n: float,
                         side_load_fraction: float = 0.05,
                         throat_factor: float = 0.707) -> Api17dWeldStresses:
    """Stresses on the two-sided base weld group (length ``L``, thickness ``t``).

    * throat area ``Aw = 2 * 0.707 h (L + t)``;
    * in-plane shear ``Fp sin(alpha)``; side force normal to the padeye
      ``0.05 * static sling load`` (API RP 2A-WSD 5.4.2.1), both at the hole
      height ``H``; ``Ss = sqrt(F_in^2 + F_out^2) / Aw``;
    * tension ``Tp = Fp cos(alpha)``, ``ST = Tp / Aw``;
    * strong-axis bending ``M_in = F_in H``, ``y_in = (L + 2 h)/2``,
      ``I_in = 0.707 h L^2 (3t + L) / 6``;
    * weak-axis bending ``M_out = F_out H``, ``y_out = (t + 2 h)/2``,
      ``I_out = 0.707 h t^2 (3L + t) / 6``;
    * ``SB = M_in y_in / I_in + M_out y_out / I_out`` (weld corner),
      ``SD = SB + ST`` and ``tau_max = sqrt((SD/2)^2 + Ss^2)``.

    ``sling_angle_deg`` is the in-plane sling angle from vertical, 0 to 45
    degrees. ``static_sling_load_n`` is the unfactored sling load; set
    ``side_load_fraction`` to 0 to omit the side force.
    """
    load_n = _v.non_negative("load_n", load_n)
    static_sling_load_n = _v.non_negative("static_sling_load_n", static_sling_load_n)
    side_load_fraction = _v.non_negative("side_load_fraction", side_load_fraction)
    a = _sling_angle(sling_angle_deg)
    h = _pos(weld_height, "weld_height")
    length = _pos(length, "length")
    t = _pos(thickness, "thickness")
    height = _nonneg(height, "height")
    c = _pos(throat_factor, "throat_factor")
    aw = 2.0 * c * h * (length + t)
    f_in = load_n * math.sin(a)
    f_out = side_load_fraction * static_sling_load_n
    tp = load_n * math.cos(a)
    m_in, m_out = f_in * height, f_out * height
    y_in, y_out = (length + 2.0 * h) / 2.0, (t + 2.0 * h) / 2.0
    i_in = c * h * length ** 2 * (3.0 * t + length) / 6.0
    i_out = c * h * t ** 2 * (3.0 * length + t) / 6.0
    sb_in, sb_out = m_in * y_in / i_in, m_out * y_out / i_out
    ss, st = math.hypot(f_in, f_out) / aw, tp / aw
    sb = sb_in + sb_out
    sd = sb + st
    return Api17dWeldStresses(aw, f_in, f_out, ss, tp, st, m_in, m_out, y_in, y_out,
                              i_in, i_out, sb_in, sb_out, sb, sd,
                              math.sqrt((sd / 2.0) ** 2 + ss ** 2))


_ANNEX_G_TEAROUT_FACTOR = 0.85
_ANNEX_G_SHEAR_DIVISOR = 2.5
_ANNEX_G_TENSION_SF = 1.67
_ANNEX_G_BENDING_SF = 1.52


def api17d_checks(yield_mpa: float, tearout: float, weld: Api17dWeldStresses) -> dict[str, bool]:
    """Pass/fail of the API 17D (2021) Annex G tear-out and weld stress limits.

    With ``Sy`` the specified minimum yield strength (MPa):

    * tear-out ``<= 0.85 Sy``;
    * weld shear ``Ss`` and maximum shear ``tau_max`` ``<= Sy / 2.5``;
    * weld tension ``ST <= Sy / 1.67`` and bending ``SB <= Sy / 1.52``.

    The factors are fixed: they cannot be weakened under this name. Use
    :func:`api17d_workbook_policy_checks` for the workbook's own, stricter
    rules. The limits do not depend on whether the equipment is reusable or
    permanently installed. A stress equal to its limit passes. A zero stress
    passes; a negative weld stress is checked by magnitude; a negative
    tear-out stress fails. The source workbook's own rules are in
    :func:`api17d_workbook_policy_checks`.
    """
    sy = _pos(yield_mpa, "yield_mpa")
    shear_limit = sy / _ANNEX_G_SHEAR_DIVISOR
    return {
        "tearout": 0.0 <= tearout <= _ANNEX_G_TEAROUT_FACTOR * sy,
        "shear": abs(weld.shear_stress) <= shear_limit,
        "tension": abs(weld.tensile_stress) <= sy / _ANNEX_G_TENSION_SF,
        "bending": abs(weld.bending_stress) <= sy / _ANNEX_G_BENDING_SF,
        "max_shear": abs(weld.max_shear_stress) <= shear_limit,
    }


def api17d_workbook_policy_checks(yield_mpa: float, tearout: float, weld: Api17dWeldStresses, *,
                                  reusable: bool, reusable_factor: float = 0.85,
                                  shear_sf: float = 1.44,
                                  shear_yield_ratio: float = 1.0 / math.sqrt(3.0),
                                  tension_sf: float = 1.67,
                                  bending_sf: float = 1.52) -> dict[str, bool]:
    """The source workbook's acceptance policy, kept apart from the code check.

    Workbook rule, not an API 17D clause: ``S = 0.85 Sy`` for reusable
    equipment and ``S = Sy`` otherwise; tear-out ``<= S``; shear and maximum
    shear ``<= (S / sqrt(3)) / 1.44``; tension ``<= S / 1.67``; bending
    ``<= S / 1.52``. Each result is combined (logical AND) with
    :func:`api17d_checks`, so this policy can only be stricter than Annex G,
    never more permissive. For permanent equipment it allowed tear-out up to
    ``Sy`` and shear up to about ``0.401 Sy``, both above the Annex G limits;
    that is why the code check no longer uses it.
    """
    sy = _pos(yield_mpa, "yield_mpa")
    s = sy * (_pos(reusable_factor, "reusable_factor") if reusable else 1.0)
    shear_limit = _pos(shear_yield_ratio, "shear_yield_ratio") * s / _pos(shear_sf, "shear_sf")
    policy = {
        "tearout": 0.0 <= tearout <= s,
        "shear": abs(weld.shear_stress) <= shear_limit,
        "tension": abs(weld.tensile_stress) <= s / _pos(tension_sf, "tension_sf"),
        "bending": abs(weld.bending_stress) <= s / _pos(bending_sf, "bending_sf"),
        "max_shear": abs(weld.max_shear_stress) <= shear_limit,
    }
    code = api17d_checks(sy, tearout, weld)
    return {k: policy[k] and code[k] for k in policy}
