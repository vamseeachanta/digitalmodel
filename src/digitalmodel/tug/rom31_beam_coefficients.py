"""Beam wind and current coefficients from ROM 3.1-99 for ``tug_push_alongside`` (issue 7718).

Source: Puertos del Estado, ROM 3.1-99 *Proyecto de la configuración marítima
de los puertos; canales de acceso y áreas de flotación* (Spanish edition, free
PDF from puertos.es). Table and clause readings are assumed
pending publisher verification.

- Table 4.1 (p. 127-131), wind on the ship. Simplified form

      R_V = (rho/2g) C_VF V_vr^2 (A_TV cos^2 a + A_LV sin^2 a)
          ≈ C_VF V_vr^2 (A_TV cos^2 a + A_LV sin^2 a) / 16000      [t]

  with rho = 1.225e-3 t/m3 (specific weight of air), g = 9.81 m/s2 and C_VF
  between 1.0 and 1.3 (1.3 without model tests). At a = 90 deg, tan(phi) is
  infinite, phi = 90 deg and F_TV = R_V. The general form uses C_VT, about
  1.25 at a = 90 deg. Only the C_VT definition enters the spread.
  Yaw about the centre of gravity: M_TV = F_TV e_v = F_TV K_ev L, L the overall
  length, eccentricity positive toward the bow; K_ev by superstructure
  position and loading (p. 130-131).
- Table 4.2 (p. 133-135), current pressure: R_CP = (gamma_w/2g) C_CT V^2 A_LC at
  90 deg, gamma_w = 1.03 t/m3 salt water and 1.00 fresh, A_LC = Lpp D; C_CT
  readings and the deep-water value 1.00 are assumed pending verification
  of the p. 134 graph and text. See ``current_transverse_factor``. K_ec = 0 at 90 deg.
- Table 4.3 (p. 135-136), current friction: F_TCF = (gamma_w/2g) C_r V^2 A_TCF
  sin^2 a, C_r = 0.004 in service and 0.001 new, A_TCF = (Lpp + 2D) B.
- 5.7.3 a) (p. 163): tugs holding a ship under climatic loads balance the
  loads times a safety coefficient of 1.25.

Mapping onto the drag form of ``tug_push_alongside`` (F = 1/2 rho V^2 A C_y,
M = 1/2 rho V^2 A L C_n): the ROM (gamma/2g) with gamma in t/m3 is 1/2 rho with
rho = 1000 gamma kg/m3, apart from g = 9.81 against 1 tf = 9.80665 kN (0.034 %).
So C_y = C_VF for wind on A_LV, and C_y = C_CT + C_r A_TCF/A_LC for current on
A_LC. With positive eccentricity toward the bow, a load toward the tugs requires
a resisting moment that turns the bow away from them on either side,
so C_n = K_ev C_y about the centre of gravity in the screen's sign. A centre of
gravity x_g forward of midships moves the moment to midships as
C_n + (x_g/L) C_y.
"""

from __future__ import annotations

import math

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite, non_negative, positive
from digitalmodel.tug._inputs import _checked

REFERENCE = "Puertos del Estado ROM 3.1-99 (Spanish edition, readings assumed)"

#: Table 4.1: specific weight of air, t/m3, and gravity, m/s2.
AIR_SPECIFIC_WEIGHT_T_M3 = 1.225e-3
GRAVITY_M_S2 = 9.81

#: Table 4.2: specific weight of water, t/m3.
SEAWATER_SPECIFIC_WEIGHT_T_M3 = 1.03
FRESHWATER_SPECIFIC_WEIGHT_T_M3 = 1.00

#: Table 4.1 simplified form factor C_VF (1.0 to 1.3; 1.3 without model tests).
WIND_FORM_FACTOR_SIMPLIFIED = {"min": 1.0, "max": 1.3, "default": 1.3}

#: Table 4.1 general form: C_VT first approximation at a = 90 deg.
WIND_TRANSVERSE_FORM_FACTOR_GENERAL = 1.25

#: Table 4.1 eccentricity coefficient K_ev at a = 90 deg (p. 130-131).
WIND_ECCENTRICITY_AT_BEAM = {
    "centred": {"ballast": -0.02, "full_load": 0.02},
    "forward": {"ballast": -0.04, "full_load": 0.16},
    "aft": {"ballast": -0.04, "full_load": -0.16},
}

#: Assumed Table 4.2 C_CT range: deep water to depth/draft = 1.00.
CURRENT_TRANSVERSE_FACTOR_RANGE = (1.0, 6.0)

#: Assumed Table 4.2 graph readings (p. 134), pending official verification.
#: Rows are (depth/draft, C_CT, reading uncertainty in C_CT). The grid mask
#: in scripts/tug/digitise_rom31_cct.py excludes the endpoint at 7.0, so
#: 1.06 there is an assumed endpoint. From 5.8 the visible upper edge may
#: overstate C_CT, so the uncertainty includes the 1.00 grid line.
CURRENT_TRANSVERSE_FACTOR_CURVE = (
    (1.2, 5.46, 0.10), (1.3, 4.88, 0.10), (1.4, 4.47, 0.10), (1.5, 4.08, 0.10),
    (1.6, 3.78, 0.10), (1.7, 3.46, 0.10), (1.8, 3.18, 0.10), (1.9, 2.87, 0.10),
    (2.0, 2.61, 0.10), (2.2, 2.26, 0.05), (2.5, 1.93, 0.03), (3.0, 1.67, 0.03),
    (3.5, 1.50, 0.03), (4.0, 1.36, 0.03), (4.5, 1.25, 0.03), (5.0, 1.17, 0.03),
    (5.5, 1.10, 0.03), (6.0, 1.07, 0.07), (7.0, 1.06, 0.06),
)

#: Table 4.2 K_ec at a = 90 deg.
CURRENT_ECCENTRICITY_AT_BEAM = 0.0

#: Table 4.3 friction coefficient C_r.
FRICTION_COEFFICIENT = {"in_service": 0.004, "new": 0.001}

#: 5.7.3 a): safety coefficient on the climatic loads for holding a ship.
HOLDING_LOAD_FACTOR = 1.25


def _pos(name: str, value) -> float:
    """Finite and positive: a Python or NumPy integer or float, also in a 0-d array.

    Other types are refused with ValueError (``tug._inputs._checked``).
    """
    return _checked(positive, name, value)


def _nonneg(name: str, value) -> float:
    return _checked(non_negative, name, value)


def _finite(name: str, value) -> float:
    return _checked(finite, name, value)


def _in_table(name: str, value, lo: float, hi: float, table: str) -> float:
    """Positive and within ``lo`` to ``hi``; a value on a limit to 1e-9 relative is on it."""
    c = _pos(name, value)
    if not (within_limit(lo, c) and within_limit(c, hi)):
        raise ValueError(f"{name} must be within {lo} to {hi} ({table}), got {value!r}")
    return c


def _wind_form_factor(value) -> float:
    lo, hi = WIND_FORM_FACTOR_SIMPLIFIED["min"], WIND_FORM_FACTOR_SIMPLIFIED["max"]
    return _in_table("wind_form_factor", value, lo, hi, "Table 4.1")


def _current_factor(value, name: str = "current_transverse_factor") -> float:
    return _in_table(name, value, *CURRENT_TRANSVERSE_FACTOR_RANGE, "Table 4.2")


def _all_finite(what: str, *values: float) -> None:
    if not all(math.isfinite(v) for v in values):
        raise ValueError(f"{what} is not finite: the inputs overflow a float")


def current_transverse_factor(*, water_depth_m: float, draft_m: float) -> dict:
    """Assumed Table 4.2 C_CT pending verification of the graph and text.

    Interpolate from 1.2 through the assumed endpoint at 7.0, then use
    1.00 in deeper water. Below 1.2 the value is not established. Depth
    below draft is rejected. A ratio within 1e-9 relative of 1.0, 1.2 or
    7.0 counts as on that edge.
    """
    h = _pos("water_depth_m", water_depth_m)
    d = _pos("draft_m", draft_m)
    ratio = h / d
    if not within_limit(1.0, ratio):
        raise ValueError(f"water depth {h:g} m is less than the draft {d:g} m")
    ref = f"{REFERENCE}: Table 4.2, C_CT graph (p. 134), assumed pending verification"
    pts = CURRENT_TRANSVERSE_FACTOR_CURVE
    out = {"depth_draft_ratio": ratio, "references": [ref], "gaps": []}
    if not within_limit(ratio, pts[-1][0]):
        out.update(value=1.0, uncertainty=None, status="assumed")
        out["gaps"].append("Beyond depth/draft 7.0 the deep-water value 1.00 is assumed")
        return out
    if not within_limit(pts[0][0], ratio):
        out.update(value=None, uncertainty=None, status="not established")
        out["gaps"].append("Below 1.2 the reported conflict with 6.00 at 1.00 is unverified")
        return out
    r = min(max(ratio, pts[0][0]), pts[-1][0])
    if r > pts[-2][0]:
        out["gaps"].append("C_CT 1.06 at 7.0 is an assumed endpoint outside the sampled stroke")
    for x, value, uncertainty in pts:
        if abs(r - x) <= math.ulp(x):
            out.update(value=value, uncertainty=uncertainty, status="assumed")
            return out
    for (x0, y0, u0), (x1, y1, u1) in zip(pts, pts[1:]):
        if x0 < r < x1:
            t = (r - x0) / (x1 - x0)
            value = y0 + t * (y1 - y0)
            uncertainty = max(u0, u1, value - 1.0 if r >= 5.8 else 0.0)
            out.update(value=value, uncertainty=uncertainty, status="assumed")
            return out
    raise AssertionError("unreachable")  # pragma: no cover


def beam_wind_force_t(*, wind_speed_m_s: float, lateral_area_m2: float,
                      form_factor: float = WIND_FORM_FACTOR_SIMPLIFIED["default"],
                      specific_weight_t_m3: float = AIR_SPECIFIC_WEIGHT_T_M3) -> float:
    """Table 4.1 simplified form at a = 90 deg: F_TV = (rho/2g) C_VF V^2 A_LV, in t."""
    v = _nonneg("wind_speed_m_s", wind_speed_m_s)
    a = _nonneg("lateral_area_m2", lateral_area_m2)
    c = _wind_form_factor(form_factor)
    gamma = _pos("specific_weight_t_m3", specific_weight_t_m3)
    force = gamma / (2.0 * GRAVITY_M_S2) * c * (v * v) * a
    _all_finite("the wind force", force)
    return force


def _friction_area_ratio(lpp: float, b: float, d: float) -> float:
    """Table 4.3 A_TCF over Table 4.2 A_LC: (Lpp + 2D) B / (Lpp D)."""
    den = lpp * d  # underflows to 0.0 for tiny inputs: the ratio is then not finite
    return math.inf if den == 0.0 else (lpp + 2.0 * d) * b / den


def beam_current_force_t(*, current_speed_m_s: float, length_between_perpendiculars_m: float,
                         beam_m: float, draft_m: float, transverse_factor: float,
                         friction_coefficient: float = FRICTION_COEFFICIENT["in_service"],
                         specific_weight_t_m3: float = SEAWATER_SPECIFIC_WEIGHT_T_M3) -> dict:
    """Tables 4.2 and 4.3 at a = 90 deg: pressure, friction and total transverse force, in t."""
    v = _nonneg("current_speed_m_s", current_speed_m_s)
    lpp = _pos("length_between_perpendiculars_m", length_between_perpendiculars_m)
    b = _pos("beam_m", beam_m)
    d = _pos("draft_m", draft_m)
    cct = _current_factor(transverse_factor, "transverse_factor")
    cr = _nonneg("friction_coefficient", friction_coefficient)
    q = _pos("specific_weight_t_m3", specific_weight_t_m3) / (2.0 * GRAVITY_M_S2) * (v * v)
    pressure = q * cct * lpp * d
    friction = q * cr * (lpp + 2.0 * d) * b
    _all_finite("the current force", pressure + friction)
    return {"pressure_t": pressure, "friction_t": friction, "total_t": pressure + friction}


def beam_coefficients(*, wind_lateral_area_m2: float, ship_length_overall_m: float,
                      superstructure: str, loading: str, current_transverse_factor: float,
                      length_between_perpendiculars_m: float, beam_m: float, draft_m: float,
                      wind_form_factor: float = WIND_FORM_FACTOR_SIMPLIFIED["default"],
                      friction_coefficient: float = FRICTION_COEFFICIENT["in_service"],
                      cg_forward_of_midships_m: float | None = None) -> dict:
    """Beam (90 deg) wind and current inputs for ``tug_push_alongside`` from ROM 3.1-99.

    ``superstructure`` is ``centred``, ``forward`` or ``aft`` and ``loading`` is
    ``ballast`` or ``full_load`` (Table 4.1 K_ev rows). ``current_transverse_factor``
    is caller-supplied C_CT. The depth curve and 1.00 in deep water are assumed
    pending verification of Table 4.2. Given ``cg_forward_of_midships_m``, the yaw coefficients are moved from
    the centre of gravity to midships; otherwise they stay about the centre of
    gravity and a gap says so.
    """
    if superstructure not in WIND_ECCENTRICITY_AT_BEAM:
        raise ValueError(f"superstructure must be one of {sorted(WIND_ECCENTRICITY_AT_BEAM)}, "
                         f"got {superstructure!r}")
    if loading not in WIND_ECCENTRICITY_AT_BEAM[superstructure]:
        raise ValueError(f"loading must be 'ballast' or 'full_load', got {loading!r}")
    a_lv = _pos("wind_lateral_area_m2", wind_lateral_area_m2)
    loa = _pos("ship_length_overall_m", ship_length_overall_m)
    lpp = _pos("length_between_perpendiculars_m", length_between_perpendiculars_m)
    b = _pos("beam_m", beam_m)
    d = _pos("draft_m", draft_m)
    cvf = _wind_form_factor(wind_form_factor)
    cct = _current_factor(current_transverse_factor)
    cr = _nonneg("friction_coefficient", friction_coefficient)
    x_g = None if cg_forward_of_midships_m is None else _finite(
        "cg_forward_of_midships_m", cg_forward_of_midships_m)
    origin = "centre_of_gravity" if x_g is None else "midships"
    shift = 0.0 if x_g is None else x_g / loa

    kev_row = WIND_ECCENTRICITY_AT_BEAM[superstructure]
    kev = kev_row[loading]
    cn_w = cvf * kev + shift * cvf
    cn_w_range = sorted(cvf * k + shift * cvf for k in kev_row.values())

    ratio = _friction_area_ratio(lpp, b, d)
    cy_c = cct + cr * ratio
    cy_c_range = [cct + c * ratio for c in sorted(FRICTION_COEFFICIENT.values())]
    cn_c = cy_c * CURRENT_ECCENTRICITY_AT_BEAM + shift * cy_c
    _all_finite("a beam coefficient", cn_w, *cn_w_range, cy_c, *cy_c_range, cn_c)

    wind_spread = sorted({WIND_FORM_FACTOR_SIMPLIFIED["min"], WIND_FORM_FACTOR_SIMPLIFIED["max"],
                          WIND_TRANSVERSE_FORM_FACTOR_GENERAL})
    return {
        "wind": {
            "lateral_area_m2": a_lv,
            "lateral_coefficient": cvf,
            "yaw_moment_coefficient": cn_w,
            "moment_origin": origin,
            "eccentricity_coefficient": kev,
            "spread": {"lateral_coefficient": [wind_spread[0], wind_spread[-1]],
                       "yaw_moment_coefficient": cn_w_range},
        },
        "current": {
            "lateral_area_m2": lpp * d,
            "lateral_coefficient": cy_c,
            "yaw_moment_coefficient": cn_c,
            "moment_origin": origin,
            "pressure_coefficient": cct,
            "friction_part": cr * ratio,
            "spread": {"lateral_coefficient": cy_c_range},
        },
        "ship_length_m": loa,
        "holding_load_factor": HOLDING_LOAD_FACTOR,
        "density_kg_m3": {"air": AIR_SPECIFIC_WEIGHT_T_M3 * 1000.0,
                          "water": SEAWATER_SPECIFIC_WEIGHT_T_M3 * 1000.0},
        "references": [
            f"{REFERENCE}: Table 4.1 (wind, simplified form, C_VF and K_ev, p. 127-131); "
            "Table 4.2 (current pressure, C_CT, K_ec, p. 133-135); Table 4.3 (current "
            "friction, C_r, p. 135-136); 5.7.3 a) (holding safety coefficient 1.25, p. 163)",
        ],
        "assumptions": [
            "beam wind and current act toward the tugs. For a forward eccentricity the "
            "required resisting moment turns the bow away from the tugs",
            f"wind form factor C_VF = {cvf:g} (Table 4.1 simplified form; 1.3 without model "
            "tests); spread over C_VF 1.0 to 1.3 and the general-form C_VT 1.25",
            f"K_ev = {kev:g} ({superstructure} superstructure, {loading}); yaw spread over the "
            "ballast and full-load rows; yaw arm L = overall length",
            f"current C_CT = {cct:g} supplied for the depth/draft ratio; friction C_r = {cr:g} on "
            "A_TCF = (Lpp + 2D) B; spread over C_r 0.001 (new) to 0.004 (in service)",
            "ROM densities: air 1.225 kg/m3 and salt water 1030 kg/m3 (Table 4.1, 4.2); pass them "
            "to tug_push_alongside to reproduce ROM forces (its defaults are 1.222 and 1025)",
            "the 1.25 holding factor (5.7.3 a) is reported, not applied to the coefficients",
        ],
        "gaps": [g for g in (
            None if x_g is not None else
            "the yaw coefficients are about the centre of gravity (Table 4.1, 4.2); the "
            "transfer to midships needs cg_forward_of_midships_m, which was not given",
            "C_CT is a caller input within 1.00 to 6.00; the Table 4.2 readings and deep-water "
            "rule in current_transverse_factor are assumed pending verification",
            "Figure 5.05 is assumed to describe ahead thrust. Push fractions in waves "
            "and with speed are not established",
        ) if g],
    }


def spread_against_ufc(rom_beam: dict, ufc_beam: dict) -> dict:
    """Force and yaw spread between ROM 3.1-99 and UFC 4-159-03 beam outputs for one ship.

    Ratios are ROM over UFC of the drag-form products C_y A (force) and
    C_n A L (moment) at the same speed and density; the densities each source
    prescribes are compared separately. Yaw ratios require matching moment origins
    and a UFC yaw coefficient greater than 1e-12 in absolute value.
    """
    def product(side: dict, key: str, length: float = 1.0) -> float:
        return float(side[key]) * float(side["lateral_area_m2"]) * length

    out: dict = {}
    notes = []
    for load in ("wind", "current"):
        r, u = rom_beam[load], ufc_beam[load]
        out[f"{load}_lateral_force_ratio"] = (
            product(r, "lateral_coefficient") / product(u, "lateral_coefficient"))
        if not r.get("moment_origin") or r["moment_origin"] != u.get("moment_origin"):
            out[f"{load}_yaw_moment_ratio"] = None
            notes.append(f"{load} yaw ratio not established because moment origins "
                         "differ or are missing")
            continue
        m_u = product(u, "yaw_moment_coefficient", ufc_beam["ship_length_m"])
        m_r = product(r, "yaw_moment_coefficient", rom_beam["ship_length_m"])
        # A UFC yaw coefficient within 1e-12 of zero (for example Eq. 4-8 at its
        # zero-moment angle, evaluated in floating point) is taken as zero.
        zero = abs(float(u["yaw_moment_coefficient"])) <= 1e-12
        out[f"{load}_yaw_moment_ratio"] = None if zero else m_r / m_u
    # UFC Table 4-1 densities, kg/m3, are module constants of ufc_beam_coefficients.
    from digitalmodel.tug.ufc_beam_coefficients import (
        AIR_DENSITY_TABLE_4_1_KG_M3,
        SEAWATER_DENSITY_TABLE_4_1_KG_M3,
    )
    out["density_ratio"] = {
        "air": AIR_SPECIFIC_WEIGHT_T_M3 * 1000.0 / AIR_DENSITY_TABLE_4_1_KG_M3,
        "water": SEAWATER_SPECIFIC_WEIGHT_T_M3 * 1000.0 / SEAWATER_DENSITY_TABLE_4_1_KG_M3,
    }
    out["notes"] = notes + [
        "Assumed ROM 3.1-99 wind speed is a 1-minute mean at 10 m (15 s for ships under 25 m); "
        "UFC 4-159-03 uses its own wind averaging: compare forces at speeds on the same basis",
        "Assumed ROM current speed is a 1-minute mean at half the draft (Table 4.2)",
    ]
    return out
