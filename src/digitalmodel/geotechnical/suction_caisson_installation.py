# ABOUTME: Suction caisson installation in clay: skirt penetration resistance, required
# ABOUTME: and allowable underpressure, and soil plug heave (DNV-RP-E303, Appendix A).
"""Installation of a suction caisson (skirted anchor) in clay.

Source: DNV-RP-E303, Geotechnical Design and Installation of Suction Anchors in
Clay, October 2005, Appendix A: Eq. (A-1) penetration resistance, Eq. (A-2)
necessary underpressure, Eq. (A-3) allowable underpressure, Section A2.4 soil
heave inside the skirts.

Scope: a plain cylindrical skirt with no stiffeners (Sections A2.2 and A2.3 are
not implemented) and soil strengths given as the depth averages the equations
use. Not checked: thixotropy after a stop (A3.1), cavitation in shallow water
and wall buckling under suction (A3.2). Units: m, kPa, kN and kN/m3.
"""

from __future__ import annotations

import math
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
