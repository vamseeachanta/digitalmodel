"""Equipment seismic force and pad bearing screens (screening).

Engine of the planned Deckhand tools for issue #8061 (part of epic #8069):
the seismic design force on a nonstructural component and the bearing,
overturning, sliding and anchorage check of an equipment pad on soil.

Method and locators (ASCE, AISC and ASTM readings assumed pending confirmation)
----------------------------------------------------
- ASCE 7-16 Eq. 13.3-1: ``Fp = 0.4 ap SDS Wp / (Rp / Ip) (1 + 2 z / h)``,
  not greater than Eq. 13.3-2 ``1.6 SDS Ip Wp`` and not less than Eq. 13.3-3
  ``0.3 SDS Ip Wp``. ``z`` is the attachment height above the base, taken as 0
  at or below the base; ``z / h`` need not exceed 1.0 (13.3.1). ``ap`` and
  ``Rp`` are user inputs from Table 13.5-1 or 13.6-1 (not held here); ``Ip`` is
  1.0 or 1.5 (13.1.3). Cross-check of the bounds: STRUCTURE Magazine, June
  2017, "Seismic Design of Nonbuilding Structures and Nonstructural Components".
- Vertical seismic effect ``Ev = 0.2 SDS D`` (ASCE 7-16 12.4.2.2). The beam
  screen uses ASD 2.4.5 (8) ``(1.0 + 0.14 SDS) D + 0.7 Eh`` for gravity plus
  seismic and (10) ``(0.6 - 0.14 SDS) D + 0.7 Eh`` for stability. See California
  HCAI OPM-0747, p. 4 and the SEI FAQ on vertical seismic load effect.
  Redundancy factor 1.0 (13.3.1).
- Wind: ASD combinations 5 ``D + 0.6 W`` (bearing) and 7 ``0.6 D + 0.6 W``
  (stability) of ASCE 7-16 2.4.1. The pad check takes nominal wind force
  as an input. The equipment support beam screen calculates the force
  from wind speed and the factors listed below.
- Soil: IBC 2021 Table 1806.2 presumptive load-bearing values by class of
  material (vertical pressure, lateral sliding friction coefficient times the
  dead load, or cohesion times contact area), with 1806.3.2: for class 5 the
  sliding resistance is not more than one-half the dead load. Read from the
  2021 Illinois Building Code (IBC 2021 as adopted) on UpCodes, retrieved
  26 Dec 2026. No one-third increase is applied (IBC 1806.1 permits it only
  with the alternative basic load combinations, which are not used here).
- Bearing pressure by statics of a rigid rectangular pad: trapezoidal when the
  eccentricity ``e <= L / 6``, ``q_max = P / (B L) (1 + 6 e / L)``; otherwise
  triangular over a contact length ``3 (L / 2 - e)``,
  ``q_max = 2 P / (3 B (L / 2 - e))``; no bearing when ``e >= L / 2``.

- Rack floor: the rack weight spread over its bay (rack width times row pitch)
  and over its own footprint, each against the live-load allowance the caller
  states; the leg load (weight over four legs) against a concentrated-load
  allowance when one is given. Deflection flag: ACI 318-19 Table 7.3.1.1
  minimum thickness of solid nonprestressed one-way slabs, l/20 simply
  supported, l/24 one end continuous, l/28 both ends continuous, l/10
  cantilever, times ``(0.4 + fy / 100,000)`` for fy other than 60,000 psi;
  normalweight concrete. A thinner slab is not failed: it needs the computed
  deflection of 7.3.2. Values cross-read from the ideCAD one-way slab design
  limits page and the Tekla Tedds ACI one-way slab verification example
  (retrieved 26 Dec 2026).

- Equipment support beams: the equipment sits on two parallel simply supported
  beams at the footprint width ``B``; its weight is a centred patch of length
  ``a`` (footprint length along the span). Per beam, by statics,
  ``M = P (2 L - a) / 8`` and the end reaction is ``P / 2``. The lateral force
  ``H`` at the centre-of-gravity height ``h`` adds ``H h / B`` to one beam and
  takes it from the other. Required plastic modulus
  ``Zx = Omega_b M / Fy`` with ``Mn = Fy Zx`` (AISC 360-16 F2.1) and
  ``Omega_b = 1.67`` (F1); only shapes compact by Table B4.1b (case 10 flange
  ``bf / 2tf <= 0.38 sqrt(E / Fy)``, case 15 web ``h / tw <= 3.76 sqrt(E / Fy)``,
  ``h = d - 2 k_des``) are shortlisted, with ``E = 29,000 ksi`` (AISC 360-16
  B3 / Table B4.1b notation). Lateral-torsional buckling is not checked
  (``Lb <= Lp`` is assumed and reported). The W-shape rows come from the
  catalogue file the caller names (``data/aisc_shapes.yaml``).
- Wind force on equipment: ASCE 7-16 Eq. 29.4-1 ``F = qz G Cf Af`` with
  Eq. 26.10-1 ``qz = 0.00256 Kz Kzt Kd Ke V^2`` (psf, mph), evaluated here
  from SI inputs by exact unit conversion (about ``0.613 V^2`` N/m^2 with V in
  m/s). ``G = 0.85`` for a rigid structure (26.11.1) unless given;
  ``Kz``, ``Kd``, ``Cf`` and ``Af`` are user inputs (Tables 26.10-1 and 26.6-1,
  Figures 29.4-1 to 29.4-3 not held here); ``Kzt`` and ``Ke`` default to 1.0.
  The rooftop-equipment provisions of 29.4.1 (``GCr``) are not applied.

Not established here: ``ap`` and ``Rp`` by component type, passive lateral
bearing, pad flexure and punching, lateral-torsional buckling and beam
self-weight, slab flexure and punching under rack legs, and anchor design to ASCE 7-16 13.4.2
(overstrength and ductility rules). Anchor demands are ASD-level and do not
include overstrength.
"""

from __future__ import annotations

import math
from collections.abc import Mapping
from decimal import Decimal
from fractions import Fraction
from pathlib import Path
from typing import Any, Sequence

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.structural.rack_floor_load import rack_footprint

__all__ = [
    "PSF_TO_KPA",
    "IBC_TABLE_1806_2",
    "presumptive_soil_values",
    "nonstructural_seismic_force",
    "equipment_pad_bearing_check",
    "ACI_318_19_TABLE_7_3_1_1",
    "rack_floor_load_screen",
    "wind_force_on_equipment",
    "equipment_support_load_screen",
]

#: 1 psf = 0.45359237 kg x 9.80665 m/s^2 / 0.3048^2 m^2 [kPa]
PSF_TO_KPA = 0.45359237 * 9.80665 / 0.3048**2 / 1000.0

#: IBC 2021 Table 1806.2 presumptive load-bearing values by class of material.
IBC_TABLE_1806_2 = {
    1: {"material": "Crystalline bedrock", "vertical_psf": 12000.0,
        "lateral_bearing_psf_per_ft": 1200.0, "friction_coefficient": 0.70, "cohesion_psf": None},
    2: {"material": "Sedimentary and foliated rock", "vertical_psf": 4000.0,
        "lateral_bearing_psf_per_ft": 400.0, "friction_coefficient": 0.35, "cohesion_psf": None},
    3: {"material": "Sandy gravel and gravel (GW and GP)", "vertical_psf": 3000.0,
        "lateral_bearing_psf_per_ft": 200.0, "friction_coefficient": 0.35, "cohesion_psf": None},
    4: {"material": "Sand, silty sand, clayey sand, silty gravel and clayey gravel "
                    "(SW, SP, SM, SC, GM and GC)", "vertical_psf": 2000.0,
        "lateral_bearing_psf_per_ft": 150.0, "friction_coefficient": 0.25, "cohesion_psf": None},
    5: {"material": "Clay, sandy clay, silty clay, clayey silt, silt and sandy silt "
                    "(CL, ML, MH and CH)", "vertical_psf": 1500.0,
        "lateral_bearing_psf_per_ft": 100.0, "friction_coefficient": None, "cohesion_psf": 130.0},
}

EDITION_BASIS = {
    "seismic_force": "ASCE 7-16 Eq. 13.3-1 to 13.3-3, 13.3.1 (assumed)",
    "load_combinations": "ASCE 7-16 2.4.1 (ASD) and 12.4.2.3 (assumed)",
    "soil": "IBC 2021 Table 1806.2 and 1806.3.2",
}

SCREENING_NOTICE = (
    "Screening result, not a design or sign-off. ap, Rp and the wind force are "
    "user inputs; presumptive soil values apply only where the building official "
    "accepts the soil classification (IBC 1806.2)."
)


def _num(name: str, value: Any, *, positive: bool = False, nonneg: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise TypeError(f"{name} must be a number")
    v = float(value)
    if not math.isfinite(v):
        raise ValueError(f"{name} must be finite")
    if positive and v <= 0:
        raise ValueError(f"{name} must be > 0")
    if nonneg and v < 0:
        raise ValueError(f"{name} must be >= 0")
    return v


def presumptive_soil_values(soil_class: int) -> dict:
    """IBC 2021 Table 1806.2 row for ``soil_class`` (1 to 5), with kPa values.

    Accepted input: a real scalar (Python or NumPy integer or float, Decimal)
    equal to a whole number from 1 to 5. Booleans, time values, masked, complex,
    NaN, None and text are refused.
    """
    msg = "soil_class must be one of 1, 2, 3, 4, 5 (IBC Table 1806.2)"
    try:
        number = validate.in_range("soil_class", soil_class, 1, 5)
    except ValueError as exc:
        raise ValueError(msg) from exc
    if not number.is_integer():
        raise ValueError(msg)
    soil_class = int(number)
    row = dict(IBC_TABLE_1806_2[soil_class])
    row["soil_class"] = soil_class
    row["vertical_kpa"] = row["vertical_psf"] * PSF_TO_KPA
    row["cohesion_kpa"] = None if row["cohesion_psf"] is None else row["cohesion_psf"] * PSF_TO_KPA
    row["source"] = "IBC 2021 Table 1806.2"
    return row


def nonstructural_seismic_force(
    wp_kn: float, sds: float, ap: float, rp: float, ip: float, z_m: float, h_m: float
) -> dict:
    """Horizontal seismic design force Fp on a nonstructural component [kN]."""
    wp = _num("wp_kn", wp_kn, positive=True)
    s = _num("sds", sds, positive=True)
    a = _num("ap", ap, positive=True)
    r = _num("rp", rp, positive=True)
    i = _num("ip", ip, positive=True)
    if i not in (1.0, 1.5):
        raise ValueError("ip must be 1.0 or 1.5 (ASCE 7-16 13.1.3)")
    z = _num("z_m", z_m)
    h = _num("h_m", h_m, positive=True)
    z_over_h = min(max(z, 0.0) / h, 1.0)
    fp_eq = 0.4 * a * s * wp / (r / i) * (1.0 + 2.0 * z_over_h)
    fp_max = 1.6 * s * i * wp
    fp_min = 0.3 * s * i * wp
    if fp_eq > fp_max:
        fp, gov = fp_max, "Eq. 13.3-2 (upper bound)"
    elif fp_eq < fp_min:
        fp, gov = fp_min, "Eq. 13.3-3 (lower bound)"
    else:
        fp, gov = fp_eq, "Eq. 13.3-1"
    return {
        "fp_kn": fp,
        "fp_equation_kn": fp_eq,
        "fp_min_kn": fp_min,
        "fp_max_kn": fp_max,
        "governing": gov,
        "z_over_h": z_over_h,
        "fv_kn": 0.2 * s * wp,
        "edition_basis": EDITION_BASIS["seismic_force"] + "; Ev per 12.4.2.2",
        "notes": ["ap and Rp are user inputs (Table 13.5-1 or 13.6-1 not held here)"],
    }


def _pressure(p: float, m: float, length: float, width: float) -> dict:
    e = m / p
    if e <= length / 6.0:
        q_max = p / (width * length) * (1.0 + 6.0 * e / length)
        q_min = p / (width * length) * (1.0 - 6.0 * e / length)
        return {"eccentricity_m": e, "full_contact": True, "q_max_kpa": q_max,
                "q_min_kpa": q_min, "contact_length_m": length}
    if e < length / 2.0:
        c = 3.0 * (length / 2.0 - e)
        return {"eccentricity_m": e, "full_contact": False,
                "q_max_kpa": 2.0 * p / (3.0 * width * (length / 2.0 - e)),
                "q_min_kpa": 0.0, "contact_length_m": c}
    return {"eccentricity_m": e, "full_contact": False, "q_max_kpa": None,
            "q_min_kpa": None, "contact_length_m": 0.0}


def equipment_pad_bearing_check(
    equipment_weight_kn: float,
    pad_dims_m: Sequence[float],
    soil_allowable_bearing_kpa: float | None = None,
    soil_class: int | None = None,
    lateral_force_kn: float = 0.0,
    lateral_load: str = "seismic",
    sds: float | None = None,
    force_height_m: float = 0.0,
    eccentricity_m: float = 0.0,
    pad_weight_kn: float = 0.0,
    anchor_spacing_m: float | None = None,
) -> dict:
    """Bearing, overturning, sliding and anchorage of an equipment pad on soil.

    ``pad_dims_m`` is ``(L, B)``: the lateral force acts along ``L``.
    ``lateral_force_kn`` is the nominal force: ``Fp`` (from
    :func:`nonstructural_seismic_force`) for ``lateral_load="seismic"``, or the
    nominal wind force ``W`` for ``"wind"``. ``force_height_m`` is its height
    above the pad base (soil contact); anchor uplift uses the same lever.
    ``eccentricity_m`` is the static offset of the equipment weight from the pad
    centre along ``L``. Seismic and wind loads reverse, so its sign is ignored:
    the checks take ``|e|``, the offset towards the leeward toe, which is the
    adverse direction for bearing and overturning, so +e and -e give the same
    result.

    Accepted inputs (``digitalmodel.common.validate``): equipment_weight_kn > 0;
    pad_dims_m two finite values, each > 0; soil_allowable_bearing_kpa None or
    > 0; soil_class None or a whole number 1 to 5; lateral_force_kn,
    force_height_m and pad_weight_kn >= 0; sds None or >= 0 (needed for
    seismic, and checked whenever given); eccentricity_m finite, either sign;
    anchor_spacing_m None or > 0; lateral_load the text "seismic" or "wind".
    Booleans, NumPy booleans, masked entries, NaN, infinity, timedelta,
    datetime, complex values and text are refused for every numeric input.
    """
    we = validate.positive("equipment_weight_kn", equipment_weight_kn)
    try:
        dims = validate.finite_values("pad_dims_m", pad_dims_m)
    except ValueError as exc:
        raise ValueError("pad_dims_m must be (L, B), two finite numbers") from exc
    if dims.shape != (2,):
        raise ValueError("pad_dims_m must be (L, B)")
    length = validate.positive("pad length", dims[0])
    width = validate.positive("pad width", dims[1])
    wpad = validate.non_negative("pad_weight_kn", pad_weight_kn)
    h_force = validate.non_negative("lateral_force_kn", lateral_force_kn)
    lever = validate.non_negative("force_height_m", force_height_m)
    ecc = abs(validate.finite("eccentricity_m", eccentricity_m))
    if not isinstance(lateral_load, str) or lateral_load not in ("seismic", "wind"):
        raise ValueError("lateral_load must be 'seismic' or 'wind'")
    s = None if sds is None else validate.non_negative("sds", sds)
    d_anchor = None if anchor_spacing_m is None else validate.positive("anchor_spacing_m", anchor_spacing_m)

    soil = None
    if soil_class is not None:
        soil = presumptive_soil_values(soil_class)
    if soil_allowable_bearing_kpa is not None:
        allowable = validate.positive("soil_allowable_bearing_kpa", soil_allowable_bearing_kpa)
        allowable_source = "user supplied"
    elif soil is not None:
        allowable = soil["vertical_kpa"]
        allowable_source = "IBC 2021 Table 1806.2, class %d" % soil["soil_class"]
    else:
        raise ValueError("give soil_allowable_bearing_kpa or soil_class")

    if lateral_load == "seismic":
        if s is None:
            raise ValueError("sds is needed for lateral_load='seismic'")
        k_bear, k_stab, k_h = 1.0 + 0.14 * s, 0.6 - 0.14 * s, 0.7
        combos = {"bearing": "ASCE 7-16 12.4.2.3 (5): (1.0 + 0.14 SDS) D + 0.7 Eh",
                  "stability": "ASCE 7-16 12.4.2.3 (8): (0.6 - 0.14 SDS) D + 0.7 Eh"}
    else:
        k_bear, k_stab, k_h = 1.0, 0.6, 0.6
        combos = {"bearing": "ASCE 7-16 2.4.1 (5): D + 0.6 W",
                  "stability": "ASCE 7-16 2.4.1 (7): 0.6 D + 0.6 W"}

    dead = we + wpad
    h_f = k_h * h_force
    m_lat = h_f * lever

    # Bearing: worst of gravity alone (D) and the lateral combination.
    gravity = _pressure(dead, we * ecc, length, width)
    p_b = k_bear * dead
    m_b = m_lat + k_bear * we * ecc
    lateral = _pressure(p_b, m_b, length, width)
    cases = [("D", gravity), (combos["bearing"], lateral)]
    if any(c["q_max_kpa"] is None for _, c in cases):
        gov_name, gov = next((n, c) for n, c in cases if c["q_max_kpa"] is None)
    else:
        gov_name, gov = max(cases, key=lambda nc: nc[1]["q_max_kpa"])
    bearing = dict(gov)
    bearing.update({
        "combination": gov_name,
        "vertical_kn": dead if gov_name == "D" else p_b,
        "allowable_kpa": allowable,
        "allowable_source": allowable_source,
        "utilisation": None if gov["q_max_kpa"] is None else gov["q_max_kpa"] / allowable,
    })

    # Overturning about the pad toe, stability combination.
    p_s = k_stab * dead
    m_res = p_s * length / 2.0 - k_stab * we * ecc
    if m_lat > 0:
        ot_ratio = m_res / m_lat
    else:
        ot_ratio = math.inf if m_res > 0 else 0.0
    overturning = {"combination": combos["stability"], "resisting_moment_knm": m_res,
                   "overturning_moment_knm": m_lat,
                   "ratio": ot_ratio if math.isfinite(ot_ratio) else None,
                   "required_ratio": 1.0}

    # Sliding, stability combination (IBC 1806.2, 1806.3.2).
    if soil is None:
        sliding = {"resistance_kn": None, "demand_kn": h_f, "ratio": None,
                   "note": "not established: sliding resistance needs a soil class"}
    else:
        if soil["friction_coefficient"] is not None:
            res = soil["friction_coefficient"] * p_s
            basis = "friction coefficient x dead load (IBC Table 1806.2)"
        else:
            res = min(soil["cohesion_kpa"] * length * width, 0.5 * p_s)
            basis = "cohesion x contact area, not more than half the dead load (IBC 1806.3.2)"
        ratio = res / h_f if h_f > 0 else None
        sliding = {"resistance_kn": res, "demand_kn": h_f, "ratio": ratio,
                   "required_ratio": 1.0, "basis": basis, "combination": combos["stability"]}

    anchorage = None
    if d_anchor is not None:
        d = d_anchor
        t = max(m_lat / d - k_stab * we / 2.0, 0.0)
        anchorage = {"tension_per_side_kn": t, "shear_kn": h_f, "anchor_spacing_m": d,
                     "combination": combos["stability"],
                     "note": "ASD demand without overstrength; anchor design per ASCE 7-16 "
                             "13.4.2 not established here"}

    failed, open_items = [], []
    if bearing["utilisation"] is None or bearing["utilisation"] > 1.0:
        failed.append("bearing")
    if overturning["ratio"] is not None and overturning["ratio"] < 1.0:
        failed.append("overturning")
    if sliding["ratio"] is None:
        if h_f > 0:
            open_items.append("sliding")
    elif sliding["ratio"] < 1.0:
        failed.append("sliding")
    passes = False if failed else (None if open_items else True)

    return {
        "passes": passes,
        "failed_checks": failed,
        "not_established": open_items,
        "bearing": bearing,
        "overturning": overturning,
        "sliding": sliding,
        "anchorage": anchorage,
        "soil": soil,
        "lateral_load": lateral_load,
        "edition_basis": dict(EDITION_BASIS),
        "notice": SCREENING_NOTICE,
    }


#: ACI 318-19 Table 7.3.1.1 span over minimum thickness, solid nonprestressed one-way slabs.
ACI_318_19_TABLE_7_3_1_1 = {
    "simply_supported": 20.0,
    "one_end_continuous": 24.0,
    "both_ends_continuous": 28.0,
    "cantilever": 10.0,
}


# Sentinel shared by both screens: it tells an omitted input from an
# explicit null (rack slab and point load; equipment wind factors).
_OMITTED: Any = object()


def rack_floor_load_screen(
    rack_weight_kn: float,
    footprint_m: Mapping[str, float],
    aisle_pitch_m: float,
    slab_span_m: float,
    live_load_allowance_kpa: float,
    slab_thickness_m: float | object = _OMITTED,
    support: str = "simply_supported",
    fy_psi: float = 60000.0,
    concentrated_load_allowance_kn: float | object = _OMITTED,
) -> dict:
    """Rack weight against a floor live-load allowance, with a span-to-depth flag.

    ``footprint_m`` is the mapping ``{"depth": ..., "width": ...}`` of one rack
    (:func:`digitalmodel.structural.rack_floor_load.rack_footprint`); a bare
    pair is refused because the two rack screens once read it in opposite
    orders. ``aisle_pitch_m`` is the distance between row centrelines (rack
    depth plus aisle), so one rack's bay is ``width x aisle_pitch_m``. The
    allowances are the caller's (design live load of the floor and its
    concentrated load per leg); none are held here.

    Accepted domain: every number, including both footprint values, is a
    positive finite real scalar (Python or NumPy integer or float); booleans,
    NumPy booleans, masked entries, NaN, infinity, None, time values, complex
    values and text are refused. ``aisle_pitch_m`` is at least the rack depth.
    ``support`` is a key of :data:`ACI_318_19_TABLE_7_3_1_1`. Omit
    ``slab_thickness_m`` or ``concentrated_load_allowance_kn`` to leave that
    check not established; ``detailed_analysis_needed`` is then True, because
    the screen has not cleared it. Values on a limit (to 1e-9 relative) pass.
    """
    w = validate.positive("rack_weight_kn", rack_weight_kn)
    depth, width = rack_footprint(footprint_m, allow_pair=False)
    pitch = validate.positive("aisle_pitch_m", aisle_pitch_m)
    if not within_limit(depth, pitch):
        raise ValueError("aisle_pitch_m must be at least the rack depth")
    span = validate.positive("slab_span_m", slab_span_m)
    allow = validate.positive("live_load_allowance_kpa", live_load_allowance_kpa)
    if not isinstance(support, str) or support not in ACI_318_19_TABLE_7_3_1_1:
        raise ValueError("support must be one of " + ", ".join(ACI_318_19_TABLE_7_3_1_1))
    fy = validate.positive("fy_psi", fy_psi)

    uniform = w / (width * pitch)
    footprint = w / (width * depth)
    leg = w / 4.0
    not_established: list[str] = []
    leg_util = None
    if concentrated_load_allowance_kn is _OMITTED:
        not_established.append("leg load check: no concentrated_load_allowance_kn given")
    else:
        conc = validate.positive("concentrated_load_allowance_kn", concentrated_load_allowance_kn)
        leg_util = leg / conc

    factor = 1.0 if fy == 60000.0 else 0.4 + fy / 100000.0
    h_min = span / ACI_318_19_TABLE_7_3_1_1[support] * factor
    if slab_thickness_m is _OMITTED:
        thick = None
        deflection_needed = None
        not_established.append("span-to-depth flag: no slab_thickness_m given")
    else:
        thick = validate.positive("slab_thickness_m", slab_thickness_m)
        deflection_needed = not within_limit(h_min, thick)

    u_util = uniform / allow
    f_util = footprint / allow
    exceeded = (
        not within_limit(u_util, 1.0) or not within_limit(f_util, 1.0)
        or (leg_util is not None and not within_limit(leg_util, 1.0))
        or bool(deflection_needed)
    )
    return {
        "uniform_load_kpa": uniform,
        "uniform_utilisation": u_util,
        "footprint_pressure_kpa": footprint,
        "footprint_utilisation": f_util,
        "leg_load_kn": leg,
        "leg_load_utilisation": leg_util,
        "minimum_thickness_m": h_min,
        "slab_thickness_m": thick,
        "deflection_check_needed": deflection_needed,
        "limit_exceeded": exceeded,
        "detailed_analysis_needed": exceeded or bool(not_established),
        "not_established": not_established,
        "edition_basis": "ACI 318-19 Table 7.3.1.1 (normalweight concrete); allowances user supplied",
        "notes": [
            "both local footprint pressure and uniform bay load are screened against the allowance",
            "leg_load_utilisation is the load on one of four legs over the concentrated "
            "load allowance; it is not the midspan moment check of "
            "rack_floor_load.concentrated_moment_utilisation",
            "slab flexure, shear and punching under the legs are not checked",
        ],
        "notice": SCREENING_NOTICE,
    }


#: Unit factors (NIST SP 811 B.8). One kip inch in kN m, from lb, g and in.
_MPH_PER_MS = 1.0 / 0.44704
_KIP_IN_TO_KNM = Fraction("0.45359237") * Fraction("9.80665") * Fraction("0.0254")
#: Assumed AISC 360-16 modulus of elasticity of steel [ksi].
E_STEEL_KSI = 29000.0
#: Assumed AISC 360-16 F1 safety factor for flexure (ASD).
OMEGA_B = 1.67


def wind_force_on_equipment(
    wind_speed_ms: float,
    kz: float,
    kd: float,
    cf: float,
    projected_area_m2: float,
    kzt: float = 1.0,
    ke: float = 1.0,
    gust_factor: float = 0.85,
) -> dict:
    """Nominal wind force [kN] from ASCE 7-16 Eq. 29.4-1 and 26.10-1 (assumed)."""
    v = _num("wind_speed_ms", wind_speed_ms, nonneg=True)
    k = {n: _num(n, x, positive=True) for n, x in
         (("kz", kz), ("kd", kd), ("cf", cf), ("kzt", kzt), ("ke", ke), ("gust_factor", gust_factor))}
    af = _num("projected_area_m2", projected_area_m2, positive=True)
    q_psf = 0.00256 * k["kz"] * k["kzt"] * k["kd"] * k["ke"] * (v * _MPH_PER_MS) ** 2
    q_kpa = q_psf * PSF_TO_KPA
    return {
        "qz_kpa": q_kpa,
        "force_kn": q_kpa * k["gust_factor"] * k["cf"] * af,
        "edition_basis": "ASCE 7-16 Eq. 26.10-1 and 29.4-1, G per 26.11.1 (assumed)",
        "notes": ["Kz, Kd, Cf and Af are user inputs; rooftop GCr (29.4.1) not applied"],
    }


def _shortlist(
    catalog_path: str | Path, z_req_in3: float | Fraction | Decimal, fy_ksi: float, count: int
) -> dict:
    """Select up to count compact W-shapes carrying a nonnegative Zx demand.

    Demand (in³) and positive yield stress (ksi) are finite real scalars.
    Count is a positive Python or NumPy integer. The YAML file at catalog_path
    maps W-shapes to positive finite bf, tf, d, k_des, tw (in) and Zx (in³),
    with tf <= k_des < d/2 and tw < bf.
    """
    import re
    from numbers import Integral

    from digitalmodel.section_catalog import load_shapes, normalize_designation

    demand = validate.non_negative("z_req_in3", z_req_in3)
    # Preserve the unrounded demand from the screen, even when both sides
    # of a catalogue threshold round to the same float.
    required = (
        Fraction(z_req_in3) if isinstance(z_req_in3, (Fraction, Decimal)) else Fraction(str(demand))
    )
    fy = validate.positive("fy_ksi", fy_ksi)
    try:
        validate.positive("shortlist_count", count)
    except TypeError as exc:
        raise ValueError("shortlist_count must be a positive integer") from exc
    if not isinstance(count, Integral):
        raise ValueError("shortlist_count must be a positive integer")
    if (not isinstance(catalog_path, (str, Path)) or not str(catalog_path).strip()
            or "\0" in str(catalog_path)):
        raise ValueError("catalog_path must name a YAML file")
    shapes = load_shapes(catalog_path)
    # Table B4.1b limits are inclusive. Compare squared positive ratios
    # exactly so neither a square root nor a rounded ratio decides equality.
    e_over_fy = Fraction(str(E_STEEL_KSI)) / Fraction(str(fy))
    lam_f_sq = Fraction("0.38") ** 2 * e_over_fy
    lam_w_sq = Fraction("3.76") ** 2 * e_over_fy
    ok, excluded = [], []
    for name, row in shapes.items():
        name = normalize_designation(str(name))
        match = re.fullmatch(r"W([0-9]+)x([0-9]+(?:\.[0-9]+)?)", name)
        if not match:
            raise ValueError(f"invalid W-shape designation {name!r}")
        validate.positive(f"designation {name} depth", float(match[1]))
        weight = validate.positive(f"designation {name} weight", float(match[2]))
        if not isinstance(row, dict):
            raise ValueError(f"catalogue row {name} must be a mapping")
        bf, tf, d, k_des, tw, zx = (
            Fraction(str(validate.positive(f"{name} {key}", row.get(key))))
            for key in ("bf", "tf", "d", "k_des", "tw", "Zx")
        )
        if not tf <= k_des < d / 2 or tw >= bf:
            raise ValueError(f"catalogue row {name} needs tf <= k_des < d/2 and tw < bf")
        flange = bf / (2 * tf)
        web = (d - 2 * k_des) / tw
        entry = {"designation": name, "weight_lb_per_ft": weight, "zx_in3": float(zx),
                 "flange_ratio": float(flange), "web_ratio": float(web)}
        if flange**2 > lam_f_sq or web**2 > lam_w_sq:
            excluded.append(entry)
        elif zx >= required:
            entry["utilisation"] = float(required / zx)
            ok.append(entry)
    ok.sort(key=lambda e: (e["weight_lb_per_ft"], -e["zx_in3"]))
    return {"shortlist": ok[:int(count)], "noncompact_excluded": excluded,
            "flange_limit": math.sqrt(lam_f_sq), "web_limit": math.sqrt(lam_w_sq)}


def equipment_support_load_screen(
    equipment_weight_kn: float,
    footprint_m: Sequence[float],
    span_m: float,
    sds: float,
    importance_factor: float,
    wind_speed_ms: float,
    attachment_height_ratio: float,
    *,
    ap: float,
    rp: float,
    cg_height_m: float,
    catalog_path: str | Path,
    kz: float = _OMITTED,
    kd: float = _OMITTED,
    cf: float = _OMITTED,
    projected_area_m2: float = _OMITTED,
    kzt: float = 1.0,
    ke: float = 1.0,
    gust_factor: float = 0.85,
    fy_ksi: float = 50.0,
    shortlist_count: int = 3,
) -> dict:
    """Factored reactions, governing combination and W-shape shortlist for equipment on two beams.

    ``footprint_m`` is ``(a, B)``: ``a`` along the beam span, ``B`` the beam
    spacing. The lateral force (``Fp`` or ``W``) acts across the beams at
    ``cg_height_m`` above the beam top. ``fy_ksi`` defaults to 50 ksi, the
    assumed ASTM A992 minimum yield stress. ``catalog_path`` names the W-shape file.

    All numeric inputs must be finite real values. Weight, span, ap, rp, Fy,
    wind factors and area are positive. The footprint is a pair of positive
    lengths with a <= span. SDS, wind speed, attachment height ratio and CG
    height are nonnegative. Importance is 1 or 1.5. Only at zero wind speed
    may kz, kd, cf and projected_area_m2 be omitted. Explicit nulls, booleans,
    masked entries, times, complex values and numeric text are refused even
    for inactive hazards. The shortlist count is a positive Python or NumPy
    integer. See :func:`_shortlist` for catalogue requirements.
    """
    we = validate.positive("equipment_weight_kn", equipment_weight_kn)
    dims = validate.finite_values("footprint_m", footprint_m)
    if dims.shape != (2,):
        raise ValueError("footprint_m must be (length along span, beam spacing)")
    span = validate.positive("span_m", span_m)
    a = validate.in_range("footprint_m length along span_m", dims[0], 0, span, low_inclusive=False)
    b = validate.positive("footprint_m beam spacing", dims[1])
    s = validate.non_negative("sds", sds)
    v = validate.non_negative("wind_speed_ms", wind_speed_ms)
    ratio = validate.non_negative("attachment_height_ratio", attachment_height_ratio)
    hcg = validate.non_negative("cg_height_m", cg_height_m)
    fy = validate.positive("fy_ksi", fy_ksi)
    ap = validate.positive("ap", ap)
    rp = validate.positive("rp", rp)
    ip = validate.positive("importance_factor", importance_factor)
    if ip not in (1.0, 1.5):
        raise ValueError("importance_factor must be 1.0 or 1.5")

    seismic = None
    if s > 0:
        seismic = nonstructural_seismic_force(we, s, ap, rp, ip, ratio, 1.0)
    factors = {"kz": kz, "kd": kd, "cf": cf, "projected_area_m2": projected_area_m2,
               "kzt": kzt, "ke": ke, "gust_factor": gust_factor}
    wind_inputs = {name: validate.positive(name, x) for name, x in factors.items()
                   if x is not _OMITTED}
    wind = None
    if v > 0:
        missing = [name for name in factors if name not in wind_inputs]
        if missing:
            raise ValueError("wind_speed_ms > 0 needs " + ", ".join(missing))
        wind = wind_force_on_equipment(v, **wind_inputs)

    # Keep the decimal inputs through statics and the Zx comparison. Rounding
    # the moment first can put adjacent weights on the same side of capacity.
    half_weight = Fraction(str(we)) / 2
    lever_ratio = Fraction(str(hcg)) / Fraction(str(b))
    moment_arm = (2 * Fraction(str(span)) - Fraction(str(a))) / 8
    combos = [("ASCE 7-16 2.4.1 (1): D", 1, 0)]
    if wind is not None:
        lateral = Fraction("0.6") * Fraction(str(wind["force_kn"]))
        combos += [("ASCE 7-16 2.4.1 (5): D + 0.6 W", 1, lateral),
                   ("ASCE 7-16 2.4.1 (7): 0.6 D + 0.6 W", Fraction("0.6"), lateral)]
    if seismic is not None:
        vertical = Fraction("0.14") * Fraction(str(s))
        lateral = Fraction("0.7") * Fraction(str(seismic["fp_kn"]))
        combos += [("ASCE 7-16 2.4.5 (8): (1.0 + 0.14 SDS) D + 0.7 Eh",
                    1 + vertical, lateral),
                   ("ASCE 7-16 2.4.5 (10): (0.6 - 0.14 SDS) D + 0.7 Eh",
                    Fraction("0.6") - vertical, lateral)]

    rows = []
    for name, k_d, h in combos:
        gravity = k_d * half_weight
        couple = h * lever_ratio
        heavy = gravity + couple
        light = gravity - couple
        # The hazard forces arrive as floats. Allow a few rounding steps at
        # the scale of the opposing loads, with no fixed kN cut-off.
        if gravity > 0 and couple > 0 and abs(light) <= 4 * math.ulp(max(gravity, couple)):
            light = 0
        rows.append({
            "combination": name,
            "lateral_kn": float(h),
            "beam_load_kn": float(heavy),
            "light_beam_load_kn": float(light),
            "beam_moment_knm": heavy * moment_arm,
            "max_reaction_kn": float(heavy / 2),
            "min_reaction_kn": float(light / 2),
            "horizontal_per_support_kn": float(h) / 4,
        })
    gov = max(rows, key=lambda r: r["beam_moment_knm"])
    z_req = Fraction(str(OMEGA_B)) * gov["beam_moment_knm"] / (Fraction(str(fy)) * _KIP_IN_TO_KNM)
    for row in rows:
        row["beam_moment_knm"] = float(row["beam_moment_knm"])
    beam = {"required_zx_in3": float(z_req), "fy_ksi": fy, "omega_b": OMEGA_B,
            **_shortlist(catalog_path, z_req, fy, shortlist_count)}
    uplift = min(r["min_reaction_kn"] for r in rows) < 0.0
    not_established = ["lateral-torsional buckling (Lb <= Lp assumed)",
                       "beam self-weight and shear", "anchor design (ASCE 7-16 13.4)"]
    if not beam["shortlist"]:
        not_established.append("no compact shape in the catalogue carries the moment")
    return {
        "governing": gov,
        "combinations": rows,
        "uplift": uplift,
        "seismic": seismic,
        "wind": wind,
        "beam": beam,
        "not_established": not_established,
        "edition_basis": {
            **EDITION_BASIS,
            "load_combinations": "ASCE 7-16 ASD 2.4.1 (assumed) and 2.4.5 (8) and (10)",
            "beam": "AISC 360-16 F1, F2.1, Table B4.1b and ASTM A992 default Fy (assumed)",
            "wind": "ASCE 7-16 Eq. 26.10-1 and 29.4-1 (assumed)",
        },
        "notice": "Screening result, not a design or sign-off. ap and Rp are user inputs. "
                  "Wind force is calculated from wind speed and exposure inputs.",
    }
