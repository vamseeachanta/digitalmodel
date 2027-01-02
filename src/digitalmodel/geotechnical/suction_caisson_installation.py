# ABOUTME: Suction caisson installation in clay: skirt penetration resistance, required
# ABOUTME: and allowable underpressure, and soil plug heave (DNV-RP-E303, Appendix A).
"""Installation of a suction caisson (skirted anchor) in clay.

Source: DNV-RP-E303, Geotechnical Design and Installation of Suction Anchors in
Clay, October 2005, Appendix A: Eq. (A-1) penetration resistance, Eq. (A-2)
necessary underpressure, Eq. (A-3) allowable underpressure, Section A2.4 soil
heave inside the skirts.

Scope: ``suction_caisson_installation`` takes a plain cylindrical skirt and soil
strengths given as the depth averages the equations use.
``stiffened_caisson_installation`` adds inside ring stiffeners (Section A2.2)
on linear strength profiles. Outside stiffeners (A2.3) are not modelled: the RP
recommends not to use them because no accepted method exists. Not checked: thixotropy after a stop (A3.1), cavitation in shallow water
and wall buckling under suction (A3.2). Units: m, kPa, kN and kN/m3.
"""

from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass

from digitalmodel.common.validate import in_range, non_negative, positive

REFERENCE = "DNV-RP-E303 (October 2005), Appendix A, Eq. (A-1) to (A-3), Section A2.4"

# Eq. (A-3): Nc varies from 6.2 to 9 with the depth/diameter ratio.
NC_HEAVE_RANGE = (6.2, 9.0)
# Eq. (A-3): the lower-bound tip strength is 2/3 of the average tip strength.
LOWER_BOUND_TIP_FACTOR = 2.0 / 3.0
# Section A2.4: half the skirt volume pushed in by self weight goes inside.
SELF_WEIGHT_HEAVE_FRACTION = 0.5


@dataclass(frozen=True)
class CaissonInstallation:
    """Installation results; a required underpressure at or below zero means
    the submerged weight alone penetrates the skirt to this depth."""

    side_shear_kn: float
    tip_resistance_kn: float
    penetration_resistance_kn: float
    required_underpressure_kpa: float
    allowable_underpressure_kpa: float
    within_allowable: bool
    plug_heave_m: float
    reference: str = REFERENCE


def _snap(value: float, edge: float) -> float:
    return edge if math.isclose(value, edge, rel_tol=1e-9) else value


def suction_caisson_installation(
    diameter_m: float,
    wall_thickness_m: float,
    penetration_m: float,
    su_dss_avg_kpa: float,
    su_tip_avg_kpa: float,
    alpha: float,
    nc_tip: float,
    nc_heave: float,
    submerged_unit_weight_kn_m3: float,
    submerged_weight_kn: float,
    self_weight_penetration_m: float = 0.0,
) -> CaissonInstallation:
    """Penetration resistance, underpressure and plug heave at depth ``penetration_m``.

    Eq. (A-1): Q = A_wall*alpha*su_dss_avg + (nc_tip*su_tip_avg + gamma'*z)*A_tip,
    with A_wall the inside plus outside wall area and A_tip the rim area.
    Eq. (A-2): required = (Q - W') / A_in, A_in the inside plan area.
    Eq. (A-3): allowable = nc_heave*(2/3)*su_tip_avg + alpha*su_dss_avg*A_inside/A_in,
    with A_inside the inside wall area.
    Section A2.4: heave = A_tip*(z - 0.5*z_sw) / A_in, z_sw the self-weight depth.

    Accepted inputs (real scalars; bool, NaN, None, complex and text are refused):
    diameter, wall thickness, penetration, both strengths and nc_tip positive,
    with 2*wall thickness below the diameter; alpha in (0, 1] (normally the
    inverse of sensitivity); nc_heave in [6.2, 9]; unit weight and submerged
    weight non-negative (W' = 0 when a crane carries the anchor);
    self_weight_penetration_m in [0, penetration_m]. Values within rel_tol 1e-9
    of a range edge count as on it.
    """
    d = positive("diameter_m", diameter_m)
    t = positive("wall_thickness_m", wall_thickness_m)
    z = positive("penetration_m", penetration_m)
    su_d = positive("su_dss_avg_kpa", su_dss_avg_kpa)
    su_tip = positive("su_tip_avg_kpa", su_tip_avg_kpa)
    a = in_range("alpha", _snap(positive("alpha", alpha), 1.0), 0.0, 1.0, low_inclusive=False)
    nc_t = positive("nc_tip", nc_tip)
    nc_h = non_negative("nc_heave", nc_heave)
    nc_h = in_range("nc_heave", _snap(_snap(nc_h, NC_HEAVE_RANGE[0]), NC_HEAVE_RANGE[1]),
                    *NC_HEAVE_RANGE)
    gamma = non_negative("submerged_unit_weight_kn_m3", submerged_unit_weight_kn_m3)
    weight = non_negative("submerged_weight_kn", submerged_weight_kn)
    z_sw = _snap(non_negative("self_weight_penetration_m", self_weight_penetration_m), z)
    z_sw = in_range("self_weight_penetration_m", z_sw, 0.0, z)
    inner = d - 2.0 * t
    if inner <= 0.0 or math.isclose(inner, 0.0, abs_tol=1e-9 * d):
        raise ValueError("wall_thickness_m must be less than half of diameter_m")

    a_wall = math.pi * (d + inner) * z
    a_tip = math.pi / 4.0 * (d * d - inner * inner)
    a_in = math.pi / 4.0 * inner * inner
    a_inside = math.pi * inner * z

    side = a_wall * a * su_d
    tip = (nc_t * su_tip + gamma * z) * a_tip
    total = side + tip
    required = (total - weight) / a_in
    allowable = nc_h * LOWER_BOUND_TIP_FACTOR * su_tip + a * su_d * a_inside / a_in
    within = required <= allowable or math.isclose(required, allowable, rel_tol=1e-9)
    heave = a_tip * (z - SELF_WEIGHT_HEAVE_FRACTION * z_sw) / a_in
    return CaissonInstallation(side, tip, total, required, allowable, within, heave)


STIFFENED_REFERENCE = (
    "DNV-RP-E303 (October 2005), Appendix A, Eq. (A-1) to (A-3), "
    "Section A2.2 inside stiffeners, Section A2.4 soil heave"
)
# Section A2.2: stiffeners closer than about 10 stiffener widths may interact.
STIFFENER_INTERACTION_SPACING_WIDTHS = 10.0

STIFFENED_NOT_ESTABLISHED = (
    "plug stand depth: a caller input; A2.2 derives it from the plug weight against a "
    "percentage of the triaxial compression strength from special extension-then-"
    "compression tests, which this function does not hold",
    "stiffener bearing capacity factor: a caller input; A2.2 states it is likely below "
    "the homogeneous-soil value and gives no number",
    "interaction between stiffeners closer than about 10 widths: flagged, not reduced",
    "extra heave from a standing plug or trapped water (A2.4): not included",
    "stiffener bearing in the allowable underpressure (A-3): not included",
    "outside stiffeners (A2.3): not modelled; the RP recommends not to use them",
)


@dataclass(frozen=True)
class StiffenedCaissonInstallation:
    """Installation results for a skirt with inside ring stiffeners."""

    outside_shear_kn: float
    inside_shear_kn: float
    stiffener_bearing_kn: float
    tip_resistance_kn: float
    penetration_resistance_kn: float
    required_underpressure_kpa: float
    allowable_underpressure_kpa: float
    within_allowable: bool
    plug_heave_m: float
    inside_wall_condition: str
    warnings: tuple[str, ...]
    not_established: tuple[str, ...] = STIFFENED_NOT_ESTABLISHED
    reference: str = STIFFENED_REFERENCE


def _wall_shear(perimeter: float, alpha: float, su0: float, k: float,
                top: float, bottom: float) -> float:
    """alpha * integral of su_DSS = su0 + k*depth over [top, bottom], times perimeter."""
    length = bottom - top
    if length <= 0.0:
        return 0.0
    return perimeter * alpha * length * (su0 + k * 0.5 * (top + bottom))


def stiffened_caisson_installation(
    diameter_m: float,
    wall_thickness_m: float,
    penetration_m: float,
    su_dss_mudline_kpa: float,
    su_dss_gradient_kpa_m: float,
    su_av_mudline_kpa: float,
    su_av_gradient_kpa_m: float,
    alpha: float,
    nc_tip: float,
    nc_heave: float,
    submerged_unit_weight_kn_m3: float,
    submerged_weight_kn: float,
    stiffener_heights_m: Sequence[float],
    stiffener_width_m: float,
    stiffener_height_m: float,
    nc_stiffener: float,
    plug_stand_depth_m: float,
    su_remoulded_upper_kpa: float | None = None,
    self_weight_penetration_m: float = 0.0,
) -> StiffenedCaissonInstallation:
    """Penetration resistance, underpressure and heave with inside ring stiffeners.

    Strength profiles are linear in depth below the mudline: su_DSS for wall shear
    and su_av (average of triaxial compression, extension and DSS) at the skirt
    tip and at each stiffener. Both profiles must be positive below the mudline.
    ``stiffener_heights_m`` are measured up from the
    skirt tip; a stiffener is in the soil when its height is below the penetration.

    Section A2.2 rules applied to the inside wall:
    - no stiffener in the soil: alpha*su_DSS over the full depth, as outside;
    - below the first (lowest) stiffener: alpha*su_DSS, as outside;
    - one stiffener: zero shear from the mudline to ``plug_stand_depth_m`` (the
      depth where the plug deforms back to the wall), alpha*su_DSS below it;
    - more stiffeners: above the first, zero when water is trapped (plug stand
      depth larger than every stiffener spacing) or ``su_remoulded_upper_kpa``
      when clay is trapped (plug stand depth at most every spacing); spacings
      that give both conditions are refused. With clay trapped only the first
      stiffener bears.
    Stiffener bearing: nc_stiffener * su_av(depth) * ring area. Eq. (A-1) gives
    the plain skirt terms; Eq. (A-2) the required underpressure on the inside
    plan area; Eq. (A-3) the allowable underpressure with the inside shear above.
    Section A2.4 heave adds the stiffener volume (ring area * stiffener height).
    """
    d = positive("diameter_m", diameter_m)
    t = positive("wall_thickness_m", wall_thickness_m)
    z = positive("penetration_m", penetration_m)
    sd0 = non_negative("su_dss_mudline_kpa", su_dss_mudline_kpa)
    sdk = non_negative("su_dss_gradient_kpa_m", su_dss_gradient_kpa_m)
    sa0 = non_negative("su_av_mudline_kpa", su_av_mudline_kpa)
    sak = non_negative("su_av_gradient_kpa_m", su_av_gradient_kpa_m)
    if sd0 == sdk == 0:
        raise ValueError("su_dss strength must be positive below the mudline")
    if sa0 == sak == 0:
        raise ValueError("su_av strength must be positive below the mudline")
    a = in_range("alpha", _snap(positive("alpha", alpha), 1.0), 0.0, 1.0, low_inclusive=False)
    nc_t = positive("nc_tip", nc_tip)
    nc_h = non_negative("nc_heave", nc_heave)
    nc_h = in_range("nc_heave", _snap(_snap(nc_h, NC_HEAVE_RANGE[0]), NC_HEAVE_RANGE[1]),
                    *NC_HEAVE_RANGE)
    gamma = non_negative("submerged_unit_weight_kn_m3", submerged_unit_weight_kn_m3)
    weight = non_negative("submerged_weight_kn", submerged_weight_kn)
    w = positive("stiffener_width_m", stiffener_width_m)
    hs = non_negative("stiffener_height_m", stiffener_height_m)
    nc_s = positive("nc_stiffener", nc_stiffener)
    stand = non_negative("plug_stand_depth_m", plug_stand_depth_m)
    z_sw = _snap(non_negative("self_weight_penetration_m", self_weight_penetration_m), z)
    z_sw = in_range("self_weight_penetration_m", z_sw, 0.0, z)
    if isinstance(stiffener_heights_m, (str, bytes)):
        raise TypeError("stiffener_heights_m must be a sequence of heights in m")
    heights = sorted(positive(f"stiffener_heights_m[{i}]", h)
                     for i, h in enumerate(stiffener_heights_m))
    if any(math.isclose(h1, h0, rel_tol=1e-9) for h0, h1 in zip(heights, heights[1:])):
        raise ValueError("stiffener_heights_m must not repeat a height")
    if any(_snap(h1 - h0, hs) < hs for h0, h1 in zip(heights, heights[1:])):
        raise ValueError("stiffener_heights_m give overlapping stiffeners")
    inner = d - 2.0 * t
    if inner <= 0.0 or math.isclose(inner, 0.0, abs_tol=1e-9 * d):
        raise ValueError("wall_thickness_m must be less than half of diameter_m")
    ring_inner = inner - 2.0 * w
    if heights and (ring_inner <= 0.0 or math.isclose(ring_inner, 0.0, abs_tol=1e-9 * d)):
        raise ValueError("stiffener_width_m must be less than half the inside diameter")

    def su_av(depth: float) -> float:
        return sa0 + sak * depth

    a_tip = math.pi / 4.0 * (d * d - inner * inner)
    a_in = math.pi / 4.0 * inner * inner
    a_ring = math.pi / 4.0 * (inner * inner - ring_inner * ring_inner) if heights else 0.0
    embedded = [h for h in heights if h < z and not math.isclose(h, z, rel_tol=1e-9)]
    warnings: list[str] = []

    outside = _wall_shear(math.pi * d, a, sd0, sdk, 0.0, z)
    p_in = math.pi * inner
    bearing_heights = embedded
    if not embedded:
        condition = "no stiffeners"
        inside = _wall_shear(p_in, a, sd0, sdk, 0.0, z)
    else:
        first_depth = z - embedded[0]
        below = _wall_shear(p_in, a, sd0, sdk, first_depth, z)
        if len(embedded) == 1:
            condition = "gap above first stiffener to plug return depth"
            inside = below + _wall_shear(p_in, a, sd0, sdk, min(stand, first_depth),
                                         first_depth)
        else:
            # A2.2: water is trapped where the plug stands deeper than the
            # distance between stiffeners. One inside-wall model holds only
            # when every compartment has the same condition.
            water = {stand > _snap(h1 - h0, stand) for h0, h1 in zip(embedded, embedded[1:])}
            if len(water) > 1:
                raise ValueError("stiffener spacings give water in one compartment and clay in "
                                 "another; mixed compartment conditions are not modelled")
            if water.pop():
                condition = "water trapped between stiffeners"
                inside = below
            else:
                if su_remoulded_upper_kpa is None:
                    raise ValueError("su_remoulded_upper_kpa is needed when clay is "
                                     "trapped between stiffeners")
                su_r = non_negative("su_remoulded_upper_kpa", su_remoulded_upper_kpa)
                condition = "clay trapped between stiffeners"
                inside = below + p_in * first_depth * su_r
                bearing_heights = embedded[:1]
        gaps = [h1 - h0 for h0, h1 in zip(embedded, embedded[1:])]
        if any(g < STIFFENER_INTERACTION_SPACING_WIDTHS * w for g in gaps):
            warnings.append("stiffeners closer than about 10 times the stiffener width "
                            "may interact; resistance may be less than the sum (A2.2)")

    bearing = sum(nc_s * su_av(z - h) * a_ring for h in bearing_heights)
    tip = (nc_t * su_av(z) + gamma * z) * a_tip
    total = outside + inside + bearing + tip
    required = (total - weight) / a_in
    allowable = nc_h * LOWER_BOUND_TIP_FACTOR * su_av(z) + inside / a_in
    within = required <= allowable or math.isclose(required, allowable, rel_tol=1e-9)
    heave = (a_tip * (z - SELF_WEIGHT_HEAVE_FRACTION * z_sw)
             + a_ring * hs * len(embedded)) / a_in
    return StiffenedCaissonInstallation(outside, inside, bearing, tip, total, required,
                                        allowable, within, heave, condition,
                                        tuple(warnings))
