"""Beam wind and current coefficients from UFC 4-159-03 for ``tug_push_alongside`` (issue 7718).

Source: Unified Facilities Criteria UFC 4-159-03 *Design: Moorings*, 12 March
2020 (superseded edition, free from the Whole Building Design Guide). Values and
equation numbers only. Source readings and moment origins are assumed pending
publisher verification.

- Eq. 4-2: transverse wind drag coefficient (adapted there from NCEL TN-1628)

      Cyw = C [ (0.5 (hs + hh)/hr)^(2/7) As + (0.5 hh/hr)^(2/7) AH ] / Ay,  hr = 10 m

  with the empirical C of Table 4-2 (0.82 hull dominated, 0.92 typical,
  1.02 extensive superstructure; the text gives C = 0.92 +/- 0.1);
- Wind shape fyw uses sin(5θ) assumed from Figure 4-4. Printed Eq. 4-3 uses sin(θ) twice.
- Eq. 4-8 with Table 4-5: normalized wind yaw moment coefficient
  Cxyw = -a1 sin(t 180/tz) for t < tz, a2 sin((t - tz) 180/(180 - tz)) for t >= tz.
- Eq. 4-10 (Seelig et al. 1992) gives transverse current drag coefficient
  Cyc = C0 + (C1 - C0)(T/d)^K with C0 = 0.22 sqrt(chi) from Eq. 4-11.
  Eq. 4-12 gives chi = LwL^2 Am/(B V) with Am = Cm B T from Eq. 4-13.
  C1 = 3.2 and K = 2 are recommended for currents of 1.5 m/s or less.
- Eq. 4-25 and 4-26 with Table 4-10: current yaw eccentricity ec/LwL = a + b t.
  Section 4-5.4 recommends this fit below 1.5 m/s. The data are for level keels.

The coefficients map onto the drag form of ``tug_push_alongside``: the wind
area is the longitudinal projected area Ay and the moment arm the ship length;
the current area is LwL T and the current yaw coefficient is Cyc ec/LwL with the
waterline length as the ship length.

Sign mapping (``screen_yaw_moment_coefficient``). UFC 4-159-03 3-5.3 and
Figure 3-3 use a right-hand system: X forward, Y to port, Z up, with angle and
moment positive counter-clockwise seen from above (bow to port); Figure 3-4 puts
X = 0 at midships. Wind yaw (4-4.3) is taken about the centre of gravity
and current yaw (4-5.4) about midships. The angle describes the direction
of the load. Environmental loads act toward the tugs, at 90 deg for
port tugs and 270 deg for starboard tugs. The resisting moment has the
opposite physical sign. In screen coordinates positive yaw turns the bow
away from the tugs, so use the port-load coefficients directly and mirror
the starboard-load coefficients. A moment about the centre of
gravity, x_g forward of midships, moves to midships as Cn + (x_g/L) Cy.
"""

from __future__ import annotations

import math

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite, non_negative, positive
from digitalmodel.tug._inputs import _checked

REFERENCE = "UFC 4-159-03 (12 March 2020) Design: Moorings"

#: Table 4-2 empirical coefficient C for Eq. 4-2.
EMPIRICAL_C = {"hull_dominated": 0.82, "typical": 0.92, "extensive_superstructure": 1.02}

#: Eq. 4-2 reference height, m.
REFERENCE_HEIGHT_M = 10.0

#: Table 4-1 standard salt water at 15 degC and air at 20 degC, kg/m3.
SEAWATER_DENSITY_TABLE_4_1_KG_M3 = 1026.0
AIR_DENSITY_TABLE_4_1_KG_M3 = 1.221

#: Table 4-5 normalized wind yaw moment variables.
WIND_YAW_TABLE_4_5 = {
    "liner": {"zero_moment_angle_deg": 80.0, "a1": 0.075, "a2": 0.14},
    "carrier": {"zero_moment_angle_deg": 90.0, "a1": 0.068, "a2": 0.072},
    "tanker_center_island_cluttered_deck": {"zero_moment_angle_deg": 95.0, "a1": 0.077, "a2": 0.07},
    "tanker_center_island_trim_deck": {"zero_moment_angle_deg": 100.0, "a1": 0.085, "a2": 0.04},
    "destroyer": {"zero_moment_angle_deg": 68.0, "a1": 0.02, "a2": 0.12},
    "others_stern_superstructure": {"zero_moment_angle_deg": 130.0, "a1": 0.13, "a2": 0.025},
    "others_aft_midships_superstructure": {"zero_moment_angle_deg": 102.0, "a1": 0.096, "a2": 0.029},
    "others_midships_superstructure": {"zero_moment_angle_deg": 90.0, "a1": 0.1, "a2": 0.1},
    "others_forward_midships_superstructure": {"zero_moment_angle_deg": 75.0, "a1": 0.03, "a2": 0.05},
    "others_bow_superstructure": {"zero_moment_angle_deg": 105.0, "a1": 0.18, "a2": 0.12},
}

#: Table 4-10 current moment eccentricity: (y-intercept a, slope b per degree).
CURRENT_ECCENTRICITY_TABLE_4_10 = {
    "series_60": (-0.291, 0.00353),
    "ffg": (-0.201, 0.00221),
    "cve_55": (-0.168, 0.00189),
    "ss_212": (-0.244, 0.00255),
}

#: Eq. 4-10 shallow-water coefficient and the exponents of the model data.
C1_SHALLOW = 3.2
K_EXPONENTS = (2.0, 3.0, 5.0)


def _pos(name: str, value) -> float:
    """Finite and positive: a Python or NumPy integer or float, also in a 0-d array.

    Other types are refused with ValueError (``tug._inputs._checked``).
    """
    return _checked(positive, name, value)


def _finite(name: str, value) -> float:
    return _checked(finite, name, value)


def _angle(theta_deg) -> float:
    return _checked(finite, "angle", theta_deg) % 360.0


def _all_finite(what: str, *values: float) -> None:
    if not all(math.isfinite(v) for v in values):
        raise ValueError(f"{what} is not finite: the inputs overflow a float")


def transverse_wind_coefficient(*, empirical_c: float, superstructure_height_m: float,
                                hull_height_m: float, superstructure_area_m2: float,
                                hull_area_m2: float, longitudinal_area_m2: float) -> float:
    """Eq. 4-2 transverse wind drag coefficient Cyw (hull height hh = AH/LwL)."""
    c = _pos("empirical_c", empirical_c)
    hs = _checked(non_negative, "superstructure_height_m", superstructure_height_m)
    hh = _pos("hull_height_m", hull_height_m)
    a_s = _checked(non_negative, "superstructure_area_m2", superstructure_area_m2)
    a_h = _pos("hull_area_m2", hull_area_m2)
    a_y = _pos("longitudinal_area_m2", longitudinal_area_m2)
    if (hs == 0) != (a_s == 0):
        raise ValueError("superstructure height and area must be zero together")
    hr = REFERENCE_HEIGHT_M
    cyw = c * ((0.5 * (hs + hh) / hr) ** (2 / 7) * a_s + (0.5 * hh / hr) ** (2 / 7) * a_h) / a_y
    _all_finite("Cyw", cyw)
    # Figure 4-5 rounds the total to 2239 m² from 2239.1 m².
    if not math.isclose(a_y, a_h + a_s, rel_tol=1e-4):
        raise ValueError("longitudinal_area_m2 must equal hull plus superstructure area")
    return cyw


def transverse_wind_shape(theta_deg: float) -> float:
    """Wind shape from bow angle in degrees, with sin(5θ) assumed from Figure 4-4."""
    t = math.radians(_angle(theta_deg))
    return (math.sin(t) - 0.05 * math.sin(5.0 * t)) / 0.95


def wind_yaw_coefficient(theta_deg: float, *, zero_moment_angle_deg: float,
                         a1: float, a2: float) -> float:
    """Eq. 4-8 normalized wind yaw moment coefficient.

    All inputs are finite real scalars. The wind angle modulo 360 must be
    in [0, 180] degrees, the zero-moment angle in (0, 180). Both amplitudes
    must be nonnegative, including the one on the unused branch.
    """
    t = _angle(theta_deg)
    if t > 180.0:
        raise ValueError("wind_yaw_coefficient takes 0 to 180 deg; mirror the sign for the other side")
    tz = _pos("zero_moment_angle_deg", zero_moment_angle_deg)
    if tz >= 180.0:
        raise ValueError("zero_moment_angle_deg must be below 180")
    a1, a2 = _checked(non_negative, "a1", a1), _checked(non_negative, "a2", a2)
    # At equality use sin(0) exactly. A residual from sin(pi) can imply a pull.
    if t < tz:
        return -a1 * math.sin(math.radians(t * 180.0 / tz))
    return a2 * math.sin(math.radians((t - tz) * 180.0 / (180.0 - tz)))


def ship_parameter_chi(*, waterline_length_m: float, beam_m: float, draft_m: float,
                       midship_coefficient: float, displaced_volume_m3: float) -> float:
    """Eq. 4-12 ship parameter chi = LwL^2 Am / (B V) with Am = Cm B T (Eq. 4-13).

    All lengths, the midship coefficient and volume must be positive,
    finite real scalars.
    """
    lwl = _pos("waterline_length_m", waterline_length_m)
    b = _pos("beam_m", beam_m)
    t = _pos("draft_m", draft_m)
    cm = _pos("midship_coefficient", midship_coefficient)
    v = _pos("displaced_volume_m3", displaced_volume_m3)
    if cm > 1:
        raise ValueError("midship_coefficient must be at most 1")
    if not within_limit(v, lwl * b * t):
        raise ValueError("displaced_volume_m3 exceeds waterline length × beam × draft")
    chi = lwl * lwl * (cm * b * t) / (b * v)  # a product, not **, overflows to inf
    _all_finite("chi", chi)
    return chi


def transverse_current_coefficient(t_over_d: float, *, chi: float,
                                   c1: float = C1_SHALLOW, k: float = 2.0) -> float:
    """Eq. 4-10 transverse current drag coefficient Cyc for 0 <= T/d <= 1.

    A T/d within 1e-9 relative of 1 counts as 1 (``common.limits.within_limit``).
    """
    r = _finite("t_over_d", t_over_d)
    if not (within_limit(0.0, r) and within_limit(r, 1.0)):
        raise ValueError(f"t_over_d must be within 0 to 1, got {t_over_d!r}")
    r = min(r, 1.0)
    c0 = 0.22 * math.sqrt(_pos("chi", chi))
    cyc = c0 + (_pos("c1", c1) - c0) * r ** _pos("k", k)
    _all_finite("Cyc", cyc)
    return cyc


def current_eccentricity_ratio(theta_deg: float, *, hull: str) -> float:
    """Eq. 4-25 (0-180 deg) and Eq. 4-26 (180-360 deg) give ec/LwL.

    The angle is a finite real scalar in degrees, reduced modulo 360.
    The hull must be a string key in CURRENT_ECCENTRICITY_TABLE_4_10.
    """
    if not isinstance(hull, str) or hull not in CURRENT_ECCENTRICITY_TABLE_4_10:
        raise ValueError(f"hull must be one of {sorted(CURRENT_ECCENTRICITY_TABLE_4_10)}, got {hull!r}")
    a, b = CURRENT_ECCENTRICITY_TABLE_4_10[hull]
    t = _angle(theta_deg)
    return a + b * (t if t <= 180.0 else 360.0 - t)


TUG_SIDES = {"starboard": -1.0, "port": 1.0}
MOMENT_ORIGINS = ("centre_of_gravity", "midships")


def screen_yaw_moment_coefficient(*, ufc_yaw_coefficient: float, ufc_lateral_coefficient: float,
                                  tug_side: str, about: str, cg_forward_of_midships_m: float,
                                  ship_length_m: float) -> float:
    """UFC signed yaw coefficient to ``tug_push_alongside``'s convention.

    Inputs are the UFC values at the load angle (90 deg with the tugs to
    port, 270 deg with the tugs to starboard), signed as in Figure 3-3. The
    result is about midships, bow away from the tugs positive. ``about`` names
    the UFC moment origin: ``centre_of_gravity`` (wind, 4-4.3) or ``midships``.
    """
    if tug_side not in TUG_SIDES:
        raise ValueError(f"tug_side must be one of {sorted(TUG_SIDES)}, got {tug_side!r}")
    if about not in MOMENT_ORIGINS:
        raise ValueError(f"about must be one of {list(MOMENT_ORIGINS)}, got {about!r}")
    ufc_yaw_coefficient = _finite("ufc_yaw_coefficient", ufc_yaw_coefficient)
    ufc_lateral_coefficient = _finite("ufc_lateral_coefficient", ufc_lateral_coefficient)
    cg_forward_of_midships_m = _finite("cg_forward_of_midships_m", cg_forward_of_midships_m)
    length = _pos("ship_length_m", ship_length_m)
    if abs(cg_forward_of_midships_m) > length / 2:
        raise ValueError("cg_forward_of_midships_m must lie within the ship length")
    sign = TUG_SIDES[tug_side]
    if sign * ufc_lateral_coefficient <= 0:
        raise ValueError(
            f"the UFC lateral coefficient {ufc_lateral_coefficient!r} does not point toward "
            f"the tugs on the {tug_side} side (Figure 3-3: Y positive to port)")
    cn = ufc_yaw_coefficient
    if about == "centre_of_gravity":
        cn += cg_forward_of_midships_m / length * ufc_lateral_coefficient
    _all_finite("the yaw coefficient", cn)
    return sign * cn


class _Omitted:
    """Distinguish an omitted offset from an explicit null."""


_OMITTED = _Omitted()


def beam_coefficients(*, wind_ship_type: str, wind_yaw_row: str, current_hull: str,
                      water_depth_m: float, superstructure_height_m: float,
                      hull_height_m: float, superstructure_area_m2: float,
                      hull_area_m2: float, longitudinal_area_m2: float,
                      waterline_length_m: float, beam_m: float, draft_m: float,
                      midship_coefficient: float, displaced_volume_m3: float,
                      cg_forward_of_midships_m: float | _Omitted = _OMITTED) -> dict:
    """Beam (90 deg) wind and current inputs for ``tug_push_alongside``, with the spread.

    Ship type, yaw row and hull must be string keys in the respective tables
    4-2, 4-5 and 4-10. Geometry, water depth and midship coefficient must be
    positive finite real scalars, except that superstructure height and
    area may both be zero. Draft may exceed depth only within the 1e-9
    relative tolerance of unity for T/d. Mean hull height is hull area
    divided by waterline length. The supplied hull_height_m must be positive
    for compatibility. Cm is at most one and volume at most LwL × B × T.

    The signs hold for tugs on either side (``screen_yaw_moment_coefficient``).
    Supply a finite signed offset within half the length to move wind yaw to midships.
    Omit it to retain the centre of gravity as origin. None is invalid.
    """
    if not isinstance(wind_ship_type, str) or wind_ship_type not in EMPIRICAL_C:
        raise ValueError(f"wind_ship_type must be one of {sorted(EMPIRICAL_C)}, got {wind_ship_type!r}")
    if not isinstance(wind_yaw_row, str) or wind_yaw_row not in WIND_YAW_TABLE_4_5:
        raise ValueError(f"wind_yaw_row must be one of {sorted(WIND_YAW_TABLE_4_5)}, got {wind_yaw_row!r}")
    # Eq. 4-2 uses the mean height of this hull, even for borrowed windage data.
    _pos("hull_height_m", hull_height_m)
    hh = _pos("hull_area_m2", hull_area_m2) / _pos("waterline_length_m", waterline_length_m)
    geometry = dict(superstructure_height_m=superstructure_height_m, hull_height_m=hh,
                    superstructure_area_m2=superstructure_area_m2, hull_area_m2=hull_area_m2,
                    longitudinal_area_m2=longitudinal_area_m2)
    shape = transverse_wind_shape(90.0)
    cyw = {k: transverse_wind_coefficient(empirical_c=c, **geometry) * shape
           for k, c in EMPIRICAL_C.items()}
    cn_w = wind_yaw_coefficient(90.0, **WIND_YAW_TABLE_4_5[wind_yaw_row])
    has_cg = cg_forward_of_midships_m is not _OMITTED
    if has_cg:
        cn_w = screen_yaw_moment_coefficient(
            ufc_yaw_coefficient=cn_w, ufc_lateral_coefficient=cyw[wind_ship_type],
            tug_side="port", about="centre_of_gravity",
            cg_forward_of_midships_m=cg_forward_of_midships_m,
            ship_length_m=waterline_length_m)

    t_over_d = _pos("draft_m", draft_m) / _pos("water_depth_m", water_depth_m)
    if not within_limit(t_over_d, 1.0):
        raise ValueError(f"draft exceeds water depth (T/d = {t_over_d!r})")
    t_over_d = min(t_over_d, 1.0)  # within 1e-9 relative of 1 counts as 1
    chi = ship_parameter_chi(waterline_length_m=waterline_length_m, beam_m=beam_m, draft_m=draft_m,
                             midship_coefficient=midship_coefficient,
                             displaced_volume_m3=displaced_volume_m3)
    cyc_k = [transverse_current_coefficient(t_over_d, chi=chi, k=k) for k in K_EXPONENTS]
    cyc = cyc_k[0]
    ecc = current_eccentricity_ratio(90.0, hull=current_hull)
    return {
        "wind": {
            "lateral_area_m2": _pos("longitudinal_area_m2", longitudinal_area_m2),
            "lateral_coefficient": cyw[wind_ship_type],
            "yaw_moment_coefficient": cn_w,
            "moment_origin": "midships" if has_cg else "centre_of_gravity",
            "spread": {"lateral_coefficient": [min(cyw.values()), max(cyw.values())]},
        },
        "current": {
            "lateral_area_m2": _pos("waterline_length_m", waterline_length_m) * _pos("draft_m", draft_m),
            "lateral_coefficient": cyc,
            "yaw_moment_coefficient": cyc * ecc,
            "moment_origin": "midships",
            "t_over_d": t_over_d,
            "chi": chi,
            "eccentricity_ratio": ecc,
            "spread": {"lateral_coefficient": [min(cyc_k), max(cyc_k)]},
        },
        "ship_length_m": _pos("waterline_length_m", waterline_length_m),
        "references": [
            f"{REFERENCE} (assumed): Eq. 4-2 and Table 4-2 (transverse wind), "
            "sin(5θ) assumed from Figure 4-4 for the wind shape. Eq. 4-8 and Table 4-5 "
            "(wind yaw). Eq. 4-10 (transverse current, Seelig et al. 1992) uses Eq. 4-11 "
            "(C0), Eq. 4-12 (chi) and Eq. 4-13 (Am). Eq. 4-25 and Table 4-10 give the "
            "current yaw eccentricity.",
        ],
        "assumptions": [
            "beam wind and current at 90 deg to the centerline; the screen signs (loads toward "
            "the tugs, bow away from the tugs positive) hold for tugs on either side "
            "(UFC 4-159-03 Figure 3-3 mirrored)",
            "wind yaw uses L = LwL as the ship length",
            f"mean hull height derived from hull area / LwL = {hh:g} m",
            f"wind empirical C = {EMPIRICAL_C[wind_ship_type]} ({wind_ship_type}, Table 4-2); "
            "spread over 0.82 to 1.02",
            "transverse current force uses C1 = 3.2 and K = 2 for currents of 1.5 m/s or less "
            "in wide channels (4-5.1), with spread over K = 2, 3 and 5",
            "the current yaw eccentricity fit uses level keel data (Table 4-10) and is "
            "recommended below 1.5 m/s (4-5.4)",
            f"Table 4-1 densities are salt water {SEAWATER_DENSITY_TABLE_4_1_KG_M3:g} kg/m3 and air "
            f"{AIR_DENSITY_TABLE_4_1_KG_M3:g} kg/m3; tug_push_alongside keeps its own defaults",
        ],
        "gaps": [g for g in (
            None if has_cg else
            "the wind yaw coefficient is about the centre of gravity (UFC 4-159-03 4-4.3); "
            "the transfer to midships needs cg_forward_of_midships_m, which was not given",
            "the current yaw moment of 4-5.4 is taken about the Z axis at midships "
            "(Figure 3-4, X = 0 at midships); the document does not say whether ec is "
            "measured from midships or the centre of gravity",
            "ROM 3.1 coefficients and the spread between ROM 3.1 and UFC 4-159-03 are not established",
            "current force above 1.5 m/s or in restricted channels is outside the guidance "
            "for Eq. 4-10 (UFC 4-159-03 4-5.1)",
            "current yaw at or above 1.5 m/s and trim effects are not established "
            "(UFC 4-159-03 4-5.4)",
            "the empirical C values rest on older ship profiles (Table 4-2 note)",
        ) if g],
    }
