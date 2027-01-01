"""Data-center fire-protection water demand screen (#8046, part of the #8042 data-center screens).

MCP-ready: plain JSON numbers in, a dict out, US customary units (gpm, psi,
ft, gal) with the flow and tank volume also in SI. Shaped for the Deckhand
tool ``fire_water_demand_screen``.

Method (area/density, one design area, one feed path):

* Sprinkler demand ``Q_s = density x design area x overage``, or a flow from
  the user's full hydraulic calculation (``sprinkler_flow_gpm``).
* Hose allowance and duration by hazard class from the selected criteria.
* Total demand ``Q = Q_s + Q_h``; tank volume ``Q x T`` when the tank also
  serves hose streams, ``Q_s x T`` when it serves sprinklers only (NFPA 13
  annex note, 2016 A.11.1.5.2 / 2022 A.19.1.5.2).
* Remote sprinkler pressure ``p = (q / K)^2`` with ``q = density x coverage``.
  Base of riser ``p_base = p_end + f (L + L_eq) + 0.433 dz``, with the whole
  flow carried over the full path. This bounds friction only for fixed inlet
  flow, bore and C. It does not bound riser pressure. Hazen-Williams friction is
  ``f = 4.52 Q^1.85 / (C^1.85 d^4.87)`` psi/ft (Q gpm, d in).

Values are held as numbers with table locators only; no standard text.
Two agreeing public sources support a ``confirmed`` input. Single-source
inputs and values derived from them are ``assumed``. Hazard classification,
pre-action and clean-agent requirements are not established here.

Not established in this slice: a full sprinkler-by-sprinkler hydraulic
calculation, quick-response and high-temperature area adjustments, storage
(high-piled) and in-rack protection, pump curves and the supply test curve.
"""

from __future__ import annotations

import math
from typing import Any

from digitalmodel.common import validate

GAL_TO_M3 = 3.785411784e-3
PSI_PER_FT_WATER = 0.433

_TN432 = ("NFSA TechNotes #432 (28 Jan 2020), reproducing NFPA 13-2019 "
          "Table 19.3.3.1.2")
_STUDY = ("NICET water-based study guide, open-exam-prep.com, 'Density-area "
          "curves' (NFPA 13 Ch. 19 design points and curve ranges)")
_HARVARD = "Harvard Medical School design standard, Fire Protection (12 May 2019), Table"
_PORTLAND = "City of Portland Fire, design guideline for car stacking/lift systems (EH1 0.30/2500)"
_MEYER_DUR = "MeyerFire, 'Why is there a range for fire sprinkler supply' (NFPA 13-2016 11.2.3.1.3)"
_MEYER_TANK = ("MeyerFire, 'Tank sizing: where to add hose allowance' "
               "(NFPA 13-2016 A.11.1.5.2, 2022 A.19.1.5.2)")
_UFC = "UFC 3-600-01 (8 Aug 2016, Change 6, 6 May 2021)"

HAZARDS = ("light", "ordinary_1", "ordinary_2", "extra_1", "extra_2")
SYSTEM_TYPES = ("wet", "dry", "preaction_single", "preaction_double", "deluge")

# NFPA 13-2019 Figure 19.3.3.1.1 design points and curve far ends:
# (density gpm/ft2, area ft2) at the small-area end, then the large-area end.
NFPA13_CURVES: dict[str, dict[str, Any]] = {
    "light": {"point": (0.10, 1500.0), "far": (0.07, 3000.0),
              "status": f"confirmed: {_STUDY}; {_HARVARD}"},
    "ordinary_1": {"point": (0.15, 1500.0), "far": (0.10, 4000.0),
                   "status": f"confirmed: {_STUDY}; {_HARVARD}"},
    "ordinary_2": {"point": (0.20, 1500.0), "far": (0.15, 4000.0),
                   "status": f"confirmed: {_STUDY}; {_HARVARD}"},
    "extra_1": {"point": (0.30, 2500.0), "far": (0.20, 5000.0),
                "status": f"confirmed: {_STUDY}; {_PORTLAND}"},
    "extra_2": {"point": (0.40, 2500.0), "far": (0.30, 5000.0),
                "status": f"assumed (one free source): {_STUDY}"},
}

# NFPA 13-2019 Table 19.3.3.1.2: total combined hose gpm, duration range min.
NFPA13_HOSE: dict[str, tuple[float, tuple[float, float]]] = {
    "light": (100.0, (30.0, 30.0)),
    "ordinary_1": (250.0, (60.0, 90.0)),
    "ordinary_2": (250.0, (60.0, 90.0)),
    "extra_1": (500.0, (90.0, 120.0)),
    "extra_2": (500.0, (90.0, 120.0)),
}

# UFC 3-600-01 Table 9-3: (density, area) by class, ceiling band and wet/dry.
# Bands: <=30 ft, >30-45 ft, >45-60 ft. Above 60 ft the table gives a number
# of sprinklers at an end pressure, which this area screen does not cover.
UFC_BANDS_FT = (30.0, 45.0, 60.0)
UFC_TABLE_9_3: dict[str, dict[str, tuple[tuple[float, float], ...]]] = {
    "light": {"wet": ((0.1, 1500.0), (0.2, 2500.0), (0.2, 2500.0)),
              "dry": ((0.1, 1500.0), (0.2, 3500.0), (0.2, 3500.0))},
    "ordinary": {"wet": ((0.2, 2500.0), (0.2, 2500.0), (0.2, 2500.0)),
                 "dry": ((0.2, 3500.0), (0.2, 3500.0), (0.2, 3500.0))},
    "extra": {"wet": ((0.3, 2500.0), (0.3, 3600.0), (0.5, 3000.0)),
              "dry": ((0.3, 3500.0), (0.3, 4600.0), (0.5, 4000.0))},
}
# Change 6, Table 9-3 "Minimum K-Factor" rows (gpm/psi^0.5), by the same
# ceiling bands. Wet and dry columns give the same K in every band.
UFC_MIN_K: dict[str, tuple[float, float, float]] = {
    "light": (5.6, 11.2, 11.2),
    "ordinary": (8.0, 11.2, 11.2),
    "extra": (11.2, 11.2, 11.2),
}
# UFC 3-600-01 Table 9-4: hose gpm (ceilings <= 60 ft) and duration min.
UFC_TABLE_9_4: dict[str, tuple[float, float]] = {
    "light": (250.0, 60.0), "ordinary": (250.0, 60.0), "extra": (500.0, 90.0),
}

NFPA13_DRY_AREA_FACTOR = 1.30  # dry pipe and double-interlock preaction

REQUIREMENTS_SET_ELSEWHERE = (
    "Hazard class of a data hall or electronic equipment area is an input. "
    "Applicable NFPA 75 and insurer criteria are not established here.",
    "Telecommunications facilities require a separate applicability review. "
    "The choice of NFPA 76 or NFPA 75 is not established here "
    f"({_UFC} para 4-15).",
    "Pre-action and clean-agent requirements are not established here. "
    "Check NFPA 75/76 and owner and insurer criteria.",
    "Wet pipe protection and smoke detection requirements for electronic "
    "equipment areas in DoD facilities are not established here "
    f"({_UFC} para 4-15).",
)


def _number(name: str, value: object, *, allow_zero: bool = False,
            allow_negative: bool = False) -> float:
    """Real finite scalar via ``digitalmodel.common.validate``; > 0 by default.

    Python and NumPy real scalars (including int32 and 0-d arrays) are
    accepted. Booleans, None, NaN, inf, complex, text, timedelta/datetime
    and arrays are refused. Every refusal is raised as ValueError.
    """
    try:
        if allow_negative:
            return validate.finite(name, value)
        if allow_zero:
            return validate.non_negative(name, value)
        return validate.positive(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def hazen_williams_psi_per_ft(flow_gpm: float, c_factor: float, diameter_in: float) -> float:
    """Hazen-Williams friction loss, psi per ft: 4.52 Q^1.85 / (C^1.85 d^4.87)."""
    q = _number("flow_gpm", flow_gpm)
    c = _number("c_factor", c_factor)
    d = _number("diameter_in", diameter_in)
    return 4.52 * q ** 1.85 / (c ** 1.85 * d ** 4.87)


def _nfpa13_point(hazard: str, system_type: str, design_area_ft2: float | None,
                  warnings: list[str]) -> tuple[float, float, str]:
    curve = NFPA13_CURVES[hazard]
    (d0, a0), (d1, a1) = curve["point"], curve["far"]
    status = curve["status"]
    if design_area_ft2 is None:
        density, area = d0, a0
    else:
        area = _number("design_area_ft2", design_area_ft2)
        if not a0 <= area <= a1:
            raise ValueError(
                f"design_area_ft2 {area} is outside the {hazard} curve {a0}-{a1} ft2; "
                "not established")
        density = d0 + (d1 - d0) * (area - a0) / (a1 - a0)
        status = (f"assumed: linear between curve ends, far end from one free source "
                  f"({_STUDY})")
    if system_type in ("dry", "preaction_double"):
        area *= NFPA13_DRY_AREA_FACTOR
        status = f"assumed ({NFPA13_DRY_AREA_FACTOR:.2f} area factor from {_STUDY}). Base point {status}"
        warnings.append(
            "Design area increased 30 % for a dry or double-interlock system "
            f"(NFPA 13-2019 Ch. 19); assumed, one free source ({_STUDY})")
    return density, area, status


def fire_water_demand_screen(
    hazard_class: str,
    criteria: str = "nfpa13_2019",
    system_type: str = "wet",
    design_area_ft2: float | None = None,
    ceiling_height_ft: float | None = None,
    supervised_monitored: bool = False,
    hose_from_tank: bool = True,
    overage_factor: float = 1.0,
    sprinkler_flow_gpm: float | None = None,
    sprinkler_k: float | None = None,
    sprinkler_coverage_ft2: float | None = None,
    path: dict[str, float] | None = None,
) -> dict[str, Any]:
    """Fire-protection water demand of one sprinklered data-center hall or plant room.

    hazard_class: light, ordinary_1, ordinary_2, extra_1 or extra_2.
    The caller supplies the classification for the space.
    criteria: ``nfpa13_2019`` (design point, hose, duration range) or
    ``ufc_3_600_01`` (Tables 9-3 and 9-4; needs ``ceiling_height_ft`` <= 60).
    system_type: wet, dry, preaction_single, preaction_double or deluge.
    supervised_monitored: assume the lower duration only with waterflow and
    supervisory monitoring at a continuously attended location.
    sprinkler_flow_gpm: flow from a full hydraulic calculation, replacing
    density x area x overage. Required for deluge to cover all open heads.
    sprinkler_k, sprinkler_coverage_ft2: remote sprinkler K-factor
    (gpm/psi^0.5) and coverage, both or neither.
    path: feed path to the base of riser with ``length_ft``,
    ``equivalent_length_ft`` (fittings), ``diameter_in``, ``c_factor`` and
    ``elevation_ft`` (remote sprinkler above the base of riser).
    """
    if hazard_class not in HAZARDS:
        raise ValueError(f"hazard_class must be one of {HAZARDS}, got {hazard_class!r}")
    if system_type not in SYSTEM_TYPES:
        raise ValueError(f"system_type must be one of {SYSTEM_TYPES}, got {system_type!r}")
    if criteria not in ("nfpa13_2019", "ufc_3_600_01"):
        raise ValueError(f"criteria must be nfpa13_2019 or ufc_3_600_01, got {criteria!r}")
    if not isinstance(supervised_monitored, bool):
        raise ValueError("supervised_monitored must be a boolean")
    if not isinstance(hose_from_tank, bool):
        raise ValueError("hose_from_tank must be a boolean")
    if system_type == "deluge" and sprinkler_flow_gpm is None:
        raise ValueError("deluge requires sprinkler_flow_gpm for all simultaneous heads")
    overage = _number("overage_factor", overage_factor)
    if overage < 1.0:
        raise ValueError(f"overage_factor must be >= 1, got {overage_factor!r}")
    warnings: list[str] = []
    value_status: dict[str, str] = {}
    references: list[str] = []

    if criteria == "nfpa13_2019":
        density, area, value_status["density_area"] = _nfpa13_point(
            hazard_class, system_type, design_area_ft2, warnings)
        hose, (t_lo, t_hi) = NFPA13_HOSE[hazard_class]
        duration = t_lo if supervised_monitored else t_hi
        value_status["hose_duration"] = f"confirmed: {_TN432}; {_STUDY}"
        if t_lo != t_hi:
            value_status["duration_choice"] = (
                f"assumed (one free source): lower value only where supervised and "
                f"monitored ({_MEYER_DUR})")
        references += [
            "NFPA 13-2019 Figure 19.3.3.1.1 (density/area), values only",
            "NFPA 13-2019 Table 19.3.3.1.2 (hose allowance, duration), values only",
            _TN432, _STUDY]
    else:
        if ceiling_height_ft is None:
            raise ValueError("ceiling_height_ft is required for ufc_3_600_01")
        h = _number("ceiling_height_ft", ceiling_height_ft)
        if h > UFC_BANDS_FT[-1]:
            raise ValueError(
                "ceiling above 60 ft: UFC Table 9-3 sets sprinklers at an end "
                "pressure, not an area density; not established in this screen")
        if design_area_ft2 is not None:
            raise ValueError("design_area_ft2 is fixed by UFC Table 9-3; omit it")
        band = next(i for i, top in enumerate(UFC_BANDS_FT) if h <= top)
        group = hazard_class.split("_")[0]
        # UFC: wet and single-interlock preaction use "wet"; dry,
        # double-interlock preaction and deluge use "dry".
        column = "wet" if system_type in ("wet", "preaction_single") else "dry"
        density, area = UFC_TABLE_9_3[group][column][band]
        hose, duration = UFC_TABLE_9_4[group]
        value_status["density_area"] = f"assumed (one source) {_UFC} Table 9-3"
        value_status["hose_duration"] = f"assumed (one source) {_UFC} Table 9-4"
        references += [f"{_UFC} Table 9-3, Table 9-4, para 4-15"]
        if group != "light":
            warnings.append(f"Assumed UFC mapping of groups 1 and 2 to one {group} class")

    if sprinkler_flow_gpm is not None:
        q_s = _number("sprinkler_flow_gpm", sprinkler_flow_gpm)
        if q_s < density * area and not math.isclose(q_s, density * area, rel_tol=1e-12):
            raise ValueError("sprinkler_flow_gpm is below the selected density times design area")
        warnings.append("Sprinkler flow taken from the user's hydraulic calculation")
    else:
        q_s = density * area * overage
        if overage == 1.0:
            warnings.append(
                "Sprinkler flow is density x area with no hydraulic overage; a full "
                "calculation gives a higher flow (not established here)")
    q_total = q_s + hose
    tank_gal = (q_total if hose_from_tank else q_s) * duration
    if not hose_from_tank:
        warnings.append(f"Tank serves sprinklers only; hose excluded ({_MEYER_TANK})")
    references.append(_MEYER_TANK)

    result: dict[str, Any] = {
        "tool": "fire_water_demand_screen",
        "criteria": criteria,
        "hazard_class": hazard_class,
        "system_type": system_type,
        "density_gpm_ft2": density,
        "design_area_ft2": area,
        "sprinkler_flow_gpm": q_s,
        "hose_allowance_gpm": hose,
        "total_flow_gpm": q_total,
        "duration_min": duration,
        "tank_volume_gal": tank_gal,
        "tank_volume_m3": tank_gal * GAL_TO_M3,
        "total_flow_m3_h": q_total * GAL_TO_M3 * 60.0,
    }

    if (sprinkler_k is None) != (sprinkler_coverage_ft2 is None):
        raise ValueError("give sprinkler_k and sprinkler_coverage_ft2 together")
    if sprinkler_k is not None:
        k = _number("sprinkler_k", sprinkler_k)
        if criteria == "ufc_3_600_01":
            minimum = UFC_MIN_K[group][band]
            if k < minimum:
                raise ValueError(f"sprinkler_k must be at least {minimum} for this UFC band")
        cov = _number("sprinkler_coverage_ft2", sprinkler_coverage_ft2)
        q_end = density * cov
        if sprinkler_flow_gpm is not None and q_s < q_end:
            raise ValueError("sprinkler_flow_gpm cannot be below the remote sprinkler flow")
        p_end = (q_end / k) ** 2
        result["end_sprinkler_flow_gpm"] = q_end
        result["end_sprinkler_pressure_psi"] = p_end
        warnings.append(
            "Minimum operating pressure and maximum coverage come from the sprinkler "
            "listing and NFPA 13; not checked here")
        references.append("Sprinkler discharge q = K p^0.5")
        if path is not None:
            if not isinstance(path, dict):
                raise ValueError("path must be a dict")
            length = _number("length_ft", path.get("length_ft"))
            l_eq = _number("equivalent_length_ft", path.get("equivalent_length_ft"),
                           allow_zero=True)
            f = hazen_williams_psi_per_ft(q_s, path.get("c_factor"), path.get("diameter_in"))
            dz = _number("elevation_ft", path.get("elevation_ft"), allow_negative=True)
            friction = f * (length + l_eq)
            elev = PSI_PER_FT_WATER * dz
            result.update({
                "friction_loss_psi": friction,
                "elevation_psi": elev,
                "base_of_riser_pressure_psi": p_end + friction + elev,
            })
            warnings.append(
                "Full-path flow bounds friction only at fixed inlet flow, bore and C. "
                "Riser pressure can be higher in a hydraulic calculation.")
            references.append("Hazen-Williams, US form 4.52 Q^1.85/(C^1.85 d^4.87) psi/ft")
    elif path is not None:
        raise ValueError("path needs sprinkler_k and sprinkler_coverage_ft2")

    result.update({
        "value_status": value_status,
        "requirements_set_elsewhere": list(REQUIREMENTS_SET_ELSEWHERE),
        "warnings": warnings,
        "references": references,
    })
    return result
