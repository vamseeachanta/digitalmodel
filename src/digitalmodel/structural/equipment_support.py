"""Equipment seismic force and pad bearing screens (screening).

Engine of the planned Deckhand tools for issue #8061 (part of epic #8069):
the seismic design force on a nonstructural component and the bearing,
overturning, sliding and anchorage check of an equipment pad on soil.

Method and locators (values and clause numbers only)
----------------------------------------------------
- ASCE 7-16 Eq. 13.3-1: ``Fp = 0.4 ap SDS Wp / (Rp / Ip) (1 + 2 z / h)``,
  not greater than Eq. 13.3-2 ``1.6 SDS Ip Wp`` and not less than Eq. 13.3-3
  ``0.3 SDS Ip Wp``. ``z`` is the attachment height above the base, taken as 0
  at or below the base; ``z / h`` need not exceed 1.0 (13.3.1). ``ap`` and
  ``Rp`` are user inputs from Table 13.5-1 or 13.6-1 (not held here); ``Ip`` is
  1.0 or 1.5 (13.1.3). Cross-check of the bounds: STRUCTURE Magazine, June
  2017, "Seismic Design of Nonbuilding Structures and Nonstructural Components".
- Vertical seismic effect ``Ev = 0.2 SDS D`` (ASCE 7-16 12.4.2.2), carried in
  the ASD combinations of 12.4.2.3: combination 5 ``(1.0 + 0.14 SDS) D + 0.7 Eh``
  and combination 8 ``(0.6 - 0.14 SDS) D + 0.7 Eh``. Bearing takes the worst of
  D, 5 and 8 (at partial contact the reduced dead load gives the higher peak);
  overturning, sliding and anchor uplift use 8. Redundancy factor 1.0 (13.3.1).
- Wind: ASD combinations 5 ``D + 0.6 W`` and 7 ``0.6 D + 0.6 W`` of ASCE 7-16
  2.4.1, used the same way. The nominal wind force ``W`` on the
  equipment is a user input: wind pressure from a wind speed (ASCE 7-16
  Chapter 29) is not established in this module.
- Soil: IBC 2021 Table 1806.2 presumptive load-bearing values by class of
  material (vertical pressure, lateral sliding friction coefficient times the
  dead load, or cohesion times contact area, here the contact area ``B x``
  contact length of the stability combination), with 1806.3.2: for class 5 the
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

Not established here: ``ap`` and ``Rp`` by component type, wind pressure from
speed, passive lateral bearing, pad flexure and punching, the beam-size
shortlist, slab flexure and punching under rack legs, and anchor design to ASCE 7-16 13.4.2
(overstrength and ductility rules). Anchor demands are ASD-level and do not
include overstrength.
"""

from __future__ import annotations

import math
from typing import Any, Sequence

import numpy as np

__all__ = [
    "PSF_TO_KPA",
    "IBC_TABLE_1806_2",
    "presumptive_soil_values",
    "nonstructural_seismic_force",
    "equipment_pad_bearing_check",
    "ACI_318_19_TABLE_7_3_1_1",
    "rack_floor_load_screen",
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
    "seismic_force": "ASCE 7-16 Eq. 13.3-1 to 13.3-3, 13.3.1",
    "load_combinations": "ASCE 7-16 2.4.1 (ASD) and 12.4.2.3",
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


def _over(value: float, limit: float) -> bool:
    """True when ``value`` is above ``limit``; a value on the limit counts as on it."""
    return value > limit and not math.isclose(value, limit, rel_tol=1e-9)


def presumptive_soil_values(soil_class: int) -> dict:
    """IBC 2021 Table 1806.2 row for ``soil_class`` (1 to 5), with kPa values."""
    if isinstance(soil_class, bool) or soil_class not in IBC_TABLE_1806_2:
        raise ValueError("soil_class must be one of 1, 2, 3, 4, 5 (IBC Table 1806.2)")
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
    centre along ``L``, taken in the direction of the lateral force.
    """
    we = _num("equipment_weight_kn", equipment_weight_kn, positive=True)
    if isinstance(pad_dims_m, (str, bytes)) or len(pad_dims_m) != 2:
        raise ValueError("pad_dims_m must be (L, B)")
    length = _num("pad length", pad_dims_m[0], positive=True)
    width = _num("pad width", pad_dims_m[1], positive=True)
    wpad = _num("pad_weight_kn", pad_weight_kn, nonneg=True)
    h_force = _num("lateral_force_kn", lateral_force_kn, nonneg=True)
    lever = _num("force_height_m", force_height_m, nonneg=True)
    ecc = _num("eccentricity_m", eccentricity_m)
    if lateral_load not in ("seismic", "wind"):
        raise ValueError("lateral_load must be 'seismic' or 'wind'")

    soil = None
    if soil_class is not None:
        soil = presumptive_soil_values(soil_class)
    if soil_allowable_bearing_kpa is not None:
        allowable = _num("soil_allowable_bearing_kpa", soil_allowable_bearing_kpa, positive=True)
        allowable_source = "user supplied"
    elif soil is not None:
        allowable = soil["vertical_kpa"]
        allowable_source = "IBC 2021 Table 1806.2, class %d" % soil_class
    else:
        raise ValueError("give soil_allowable_bearing_kpa or soil_class")

    if lateral_load == "seismic":
        if sds is None:
            raise ValueError("sds is needed for lateral_load='seismic'")
        s = _num("sds", sds, nonneg=True)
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

    # Bearing: worst of gravity alone (D), the lateral combination and the
    # stability combination (reduced dead load gives the higher peak at partial contact).
    gravity = _pressure(dead, we * ecc if ecc >= 0 else -we * ecc, length, width)
    p_b = k_bear * dead
    m_b = m_lat + k_bear * we * ecc
    lateral = _pressure(p_b, abs(m_b), length, width)
    p_s = k_stab * dead
    m_s = m_lat + k_stab * we * ecc
    if p_s > 0:
        stability = _pressure(p_s, abs(m_s), length, width)
    else:  # net uplift: the pad leaves the soil
        stability = {"eccentricity_m": None, "full_contact": False, "q_max_kpa": None,
                     "q_min_kpa": None, "contact_length_m": 0.0}
    cases = [("D", gravity, dead), (combos["bearing"], lateral, p_b),
             (combos["stability"], stability, p_s)]
    if any(c["q_max_kpa"] is None for _, c, _ in cases):
        gov_name, gov, p_gov = next(x for x in cases if x[1]["q_max_kpa"] is None)
    else:
        gov_name, gov, p_gov = max(cases, key=lambda x: x[1]["q_max_kpa"])
    bearing = dict(gov)
    bearing.update({
        "combination": gov_name,
        "vertical_kn": p_gov,
        "allowable_kpa": allowable,
        "allowable_source": allowable_source,
        "utilisation": None if gov["q_max_kpa"] is None else gov["q_max_kpa"] / allowable,
    })

    # Overturning about the pad toe, stability combination.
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
        area = width * stability["contact_length_m"]
        if soil["friction_coefficient"] is not None:
            res = max(soil["friction_coefficient"] * p_s, 0.0)
            basis = "friction coefficient x dead load (IBC Table 1806.2)"
        else:
            res = max(min(soil["cohesion_kpa"] * area, 0.5 * p_s), 0.0)
            basis = ("cohesion x contact area of the stability combination, not more "
                     "than half the dead load (IBC Table 1806.2 note, 1806.3.2)")
        ratio = res / h_f if h_f > 0 else None
        sliding = {"resistance_kn": res, "demand_kn": h_f, "ratio": ratio,
                   "contact_area_m2": area,
                   "required_ratio": 1.0, "basis": basis, "combination": combos["stability"]}

    anchorage = None
    if anchor_spacing_m is not None:
        d = _num("anchor_spacing_m", anchor_spacing_m, positive=True)
        t = max(m_lat / d - k_stab * we / 2.0, 0.0)
        anchorage = {"tension_per_side_kn": t, "shear_kn": h_f, "anchor_spacing_m": d,
                     "combination": combos["stability"],
                     "note": "ASD demand without overstrength; anchor design per ASCE 7-16 "
                             "13.4.2 not established here"}

    failed, open_items = [], []
    if bearing["utilisation"] is None or _over(bearing["utilisation"], 1.0):
        failed.append("bearing")
    if overturning["ratio"] is not None and _over(1.0, overturning["ratio"]):
        failed.append("overturning")
    if sliding["ratio"] is None:
        if h_f > 0:
            open_items.append("sliding")
    elif _over(1.0, sliding["ratio"]):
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


def rack_floor_load_screen(
    rack_weight_kn: float,
    footprint_m: Sequence[float],
    aisle_pitch_m: float,
    slab_span_m: float,
    live_load_allowance_kpa: float,
    slab_thickness_m: float | None = None,
    support: str = "simply_supported",
    fy_psi: float = 60000.0,
    concentrated_load_allowance_kn: float | None = None,
    supports_partitions: bool = False,
) -> dict:
    """Rack weight against a floor live-load allowance, with a span-to-depth flag.

    ``footprint_m`` is ``(width, depth)`` of one rack; ``aisle_pitch_m`` is the
    distance between row centrelines (rack depth plus aisle), so one rack's bay
    is ``width x aisle_pitch_m``. The allowances are the caller's (design live
    load of the floor and its concentrated load); none are held here.
    ``supports_partitions`` (bool or NumPy bool) is True when the slab supports
    or is attached to partitions or other construction likely to be damaged by
    large deflections: Table 7.3.1.1 does not cover it (7.3.1.1), so the
    computed deflection of 7.3.2 is flagged as needed. ``detailed_analysis_needed``
    is True when a check fails, None when none fails but one is not established,
    and False otherwise.
    """
    if not isinstance(supports_partitions, (bool, np.bool_)):
        raise TypeError("supports_partitions must be True or False")
    partitions = bool(supports_partitions)
    w = _num("rack_weight_kn", rack_weight_kn, positive=True)
    if isinstance(footprint_m, (str, bytes)) or len(footprint_m) != 2:
        raise ValueError("footprint_m must be (width, depth)")
    width = _num("rack width", footprint_m[0], positive=True)
    depth = _num("rack depth", footprint_m[1], positive=True)
    pitch = _num("aisle_pitch_m", aisle_pitch_m, positive=True)
    if pitch < depth:
        raise ValueError("aisle_pitch_m must be at least the rack depth")
    span = _num("slab_span_m", slab_span_m, positive=True)
    allow = _num("live_load_allowance_kpa", live_load_allowance_kpa, positive=True)
    if support not in ACI_318_19_TABLE_7_3_1_1:
        raise ValueError("support must be one of " + ", ".join(ACI_318_19_TABLE_7_3_1_1))
    fy = _num("fy_psi", fy_psi, positive=True)

    uniform = w / (width * pitch)
    footprint = w / (width * depth)
    leg = w / 4.0
    not_established: list[str] = []
    conc_util = None
    if concentrated_load_allowance_kn is None:
        not_established.append("concentrated load check: no concentrated_load_allowance_kn given")
    else:
        conc = _num("concentrated_load_allowance_kn", concentrated_load_allowance_kn, positive=True)
        conc_util = leg / conc

    factor = 1.0 if fy == 60000.0 else 0.4 + fy / 100000.0
    h_min = span / ACI_318_19_TABLE_7_3_1_1[support] * factor
    if slab_thickness_m is None:
        thick = None
        deflection_needed = None
        not_established.append("span-to-depth flag: no slab_thickness_m given")
    else:
        thick = _num("slab_thickness_m", slab_thickness_m, positive=True)
        deflection_needed = _over(h_min, thick)
    if partitions:
        deflection_needed = True  # outside the scope of Table 7.3.1.1

    u_util = uniform / allow
    detailed = (
        _over(u_util, 1.0)
        or (conc_util is not None and _over(conc_util, 1.0))
        or bool(deflection_needed)
    )
    if not detailed and not_established:
        detailed = None
    return {
        "uniform_load_kpa": uniform,
        "uniform_utilisation": u_util,
        "footprint_pressure_kpa": footprint,
        "footprint_utilisation": footprint / allow,
        "leg_load_kn": leg,
        "concentrated_utilisation": conc_util,
        "minimum_thickness_m": h_min,
        "slab_thickness_m": thick,
        "deflection_check_needed": deflection_needed,
        "supports_partitions": partitions,
        "detailed_analysis_needed": detailed,
        "not_established": not_established,
        "edition_basis": "ACI 318-19 Table 7.3.1.1 (normalweight concrete); allowances user supplied",
        "notes": [
            "footprint pressure is a local figure; the uniform bay load is compared with a uniform live load",
            "slab flexure, shear and punching under the legs are not checked",
        ],
        "notice": SCREENING_NOTICE,
    }
