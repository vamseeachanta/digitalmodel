# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Padeye checks to DNVGL-ST-N001 (June 2016) and DNV 2.7-3 (May 2011).

Both codes are run with their own load factors and stress limit. Mixing the
load of one with the limit of the other is not a check to either code.

| Step | DNVGL-ST-N001, LRFD | DNV 2.7-3 |
|---|---|---|
| Dynamic | Table 16-1, or an analysed value | Table 3-4, inside DF |
| Other load factors | skew; 1.30 consequence (Table 16-5); 1.3 load (16.8.2.4) | 1.4, or 1.2 x skew x share / cos (3.5.4) |
| Stress limit | yield / 1.15 (5.9.8.4) | 0.85 x yield (3.4.3) |
| Bearing | P.2.7 | A.3 |
| Tear-out | P.2.8 | A.4 |

The bearing formulas give a stress that rises with the square root of load, so
the bearing utilisation is the squared stress ratio. Every utilisation here is
design load over the load at which the check reaches its limit.

Not checked: out-of-plane load, cheek-plate welds, and combined stress in the
plate below the hole. Both codes require them.
"""

from __future__ import annotations

import math
import numbers
from dataclasses import dataclass

import numpy as np

from digitalmodel.common.limits import within_limit

G_M_S2 = 9.81  # matches 50 t = 490.5 kN in the reference case of #5102
E_STEEL_MPA = 210_000.0  # DNV 2.7-3 A.2
N001 = "DNVGL-ST-N001"
DNV_273 = "DNV 2.7-3"

N001_CONSEQUENCE_FACTOR = 1.30  # Table 16-5, lift points and their attachments
N001_LOAD_FACTOR = 1.30  # 16.8.2.4, with the default dynamic factors only
N001_MATERIAL_FACTOR = 1.15  # 5.9.8.4
DNV_273_STRESS_FACTOR = 0.85  # 3.4.3, stress limit as a fraction of yield
# P.2.7.4 adjustment factor by use of the padeye.
N001_BETA = {"single_lift": 0.5, "multiple_lifts": 0.7, "pin_rotates": 1.0}
# Table 16-1, above 100 t: upper static hook load (t), then factor by location.
_N001_DAF = (
    (300.0, {"onshore": 1.05, "inshore": 1.12, "offshore": 1.25}),
    (1000.0, {"onshore": 1.05, "inshore": 1.10, "offshore": 1.20}),
    (2500.0, {"onshore": 1.03, "inshore": 1.08, "offshore": 1.15}),
    (math.inf, {"onshore": 1.03, "inshore": 1.05, "offshore": 1.10}),
)
# Table 3-4: slope term below 50 t, constant from 50 t.
_DNV_273_DF = {"R60": (0.8, 2.2), "R45": (0.6, 2.0), "R30": (0.4, 1.8)}
# 3.5.4: minimum skew load factor by number of sling legs.
_DNV_273_SKEW = {2: 1.1, 3: 1.1, 4: 1.25}

NOT_CHECKED = (
    "out-of-plane load (3% of sling force or more in both codes)",
    "cheek-plate welds",
    "combined stress in the plate below the hole",
)


@dataclass(frozen=True)
class LoadFactor:
    """One multiplier applied between static load and design load."""

    name: str
    value: float
    source: str


@dataclass(frozen=True)
class Padeye:
    """Circular padeye with optional equal cheek plates, in mm and MPa."""

    plate_thickness_mm: float
    pin_diameter_mm: float
    hole_diameter_mm: float
    outer_radius_mm: float
    yield_strength_mpa: float
    cheek_thickness_mm: float = 0.0
    cheek_radius_mm: float | None = None

    def __post_init__(self) -> None:
        for name in ("plate_thickness_mm", "pin_diameter_mm", "hole_diameter_mm",
                     "outer_radius_mm", "yield_strength_mpa"):
            _positive(getattr(self, name), name)
        if not math.isfinite(self.cheek_thickness_mm) or self.cheek_thickness_mm < 0.0:
            raise ValueError("cheek_plate_thickness_mm must be finite and >= 0")
        if self.cheek_thickness_mm > 0.0:
            if self.cheek_radius_mm is None:
                raise ValueError("cheek_plate_radius_mm is required with cheek plates")
            _positive(self.cheek_radius_mm, "cheek_plate_radius_mm")
            if not self.hole_diameter_mm / 2 < self.cheek_radius_mm <= self.outer_radius_mm:
                raise ValueError("cheek_plate_radius_mm must exceed hole radius and fit the padeye")
        if self.pin_diameter_mm > self.hole_diameter_mm:
            raise ValueError("pin_diameter_mm must not exceed hole_diameter_mm")
        if 2.0 * self.effective_radius_mm <= self.hole_diameter_mm:
            raise ValueError("the padeye radius must exceed the hole radius")

    @property
    def thickness_mm(self) -> float:
        return self.plate_thickness_mm + 2.0 * self.cheek_thickness_mm

    @property
    def effective_radius_mm(self) -> float:
        """Thickness-weighted radius: N001 P.2.5.1 and 2.7-3 A.2."""
        cheek = 2.0 * self.cheek_thickness_mm * (self.cheek_radius_mm or 0.0)
        return (self.outer_radius_mm * self.plate_thickness_mm + cheek) / self.thickness_mm


def n001_dynamic_factor(static_hook_load_t: float, location: str) -> float:
    """Default in-air dynamic factor, Table 16-1 (not for elevated jack-ups).

    The table starts at 3 t; its note 1 recommends 3 t for lighter items.
    """
    _positive(static_hook_load_t, "static_hook_load_t")
    if location not in ("onshore", "inshore", "offshore"):
        raise ValueError("location must be onshore, inshore or offshore")
    load_t = max(static_hook_load_t, 3.0)
    if load_t <= 100.0:
        root = math.sqrt(100.0 / load_t)
        return {"onshore": 1.10, "inshore": 1.07 + 0.05 * root,
                "offshore": 1.0 + 0.25 * root}[location]
    return next(row[location] for limit, row in _N001_DAF if load_t <= limit)


def lift_dynamic_factor(
    static_hook_load_t: float,
    dynamic_factor: float | None = None,
    lift_location: str | None = None,
) -> tuple[float, str]:
    """Dynamic factor of a lift in air, and its basis. Neither input has a default.

    Give exactly one of ``dynamic_factor`` (the project's own value) and
    ``lift_location`` ("onshore", "inshore" or "offshore"), which takes the factor
    from DNVGL-ST-N001 (2016) Table 16-1 at the static hook load. A given
    ``dynamic_factor`` is a finite real number of at least 1.0; booleans and
    text are refused, NumPy numbers are accepted.
    """
    _positive(static_hook_load_t, "static_hook_load_t")
    if (dynamic_factor is None) == (lift_location is None):
        raise ValueError(
            "give either the lift dynamic factor or the lift location (onshore, inshore, "
            "offshore) for DNVGL-ST-N001 (2016) Table 16-1; no factor is assumed"
        )
    if dynamic_factor is not None:
        # Booleans and text are refused, not read as 1 or parsed (#6350).
        if not _is_number(dynamic_factor):
            raise ValueError(f"the lift dynamic factor must be a number, got {dynamic_factor!r}")
        factor = float(dynamic_factor)
        if not (math.isfinite(factor) and factor >= 1.0):
            raise ValueError(f"the lift dynamic factor must be at least 1.0, got {dynamic_factor!r}")
        return factor, "given by the caller"
    factor = n001_dynamic_factor(static_hook_load_t, lift_location)
    return factor, f"{N001} (2016) Table 16-1, {lift_location}, lift in air"


# API RP 2A-WSD 2.4.2.c minimum load factors on the calculated static lift loads,
# by lift location, for (lift point, other member). The lift point covers padeyes
# and the internal members, with both end connections, framing into the padeye
# joint and transmitting the lift forces. The factor includes the dynamic effect.
_API_2A_WSD_LIFT_FACTOR = {
    "offshore": (2.0, 1.35),  # lift at an offshore location
    "sheltered": (1.5, 1.15),  # other marine lifts, such as a loadout at a sheltered site
    "land": (1.0, 1.0),  # crane and lifted structure both on land: no dynamic factor
}
# Held texts of the 21st edition with the same 2.4.2 and 3.2.1.
_API_2A_WSD_LIFT_EDITIONS = ("21st edition, Supplement 2 (2005)",
                             "21st edition, Supplement 3 (2007)")
_API_2A_WSD_TENSION_ALLOWABLE_OVER_YIELD = 0.6  # 3.2.1, Ft = 0.6 Fy


def api_rp_2a_wsd_lift_load_factor(lift_location: str, member: str, edition: str) -> dict:
    """Minimum lift load factor of API RP 2A-WSD 2.4.2.c, and the yield it implies.

    ``lift_location`` is "offshore", "sheltered" or "land"; ``member`` is
    "lift_point" or "other". The factor is a minimum on the static load from
    2.4.2.a and 2.4.2.b; for a sheltered site the code asks for a value that meets
    the local conditions, not less than this one. Under 2.4.2.d the lift is
    checked at basic allowable stress with no one-third increase, so a member in
    axial tension needs a yield strength of factor / 0.6 times the static stress
    (3.2.1). The factor holds only within the 2.4.2.e tolerances.
    """
    if edition not in _API_2A_WSD_LIFT_EDITIONS:
        raise ValueError("edition must be one of: " + "; ".join(_API_2A_WSD_LIFT_EDITIONS)
                         + " (API RP 2A-WSD); no edition is assumed")
    if lift_location not in _API_2A_WSD_LIFT_FACTOR:
        raise ValueError("lift_location must be offshore, sheltered or land")
    if member not in ("lift_point", "other"):
        raise ValueError("member must be lift_point or other")
    factor = _API_2A_WSD_LIFT_FACTOR[lift_location][0 if member == "lift_point" else 1]
    return {
        "load_factor": factor,
        "tension_allowable_over_yield": _API_2A_WSD_TENSION_ALLOWABLE_OVER_YIELD,
        "required_yield_over_static_tension_stress":
            factor / _API_2A_WSD_TENSION_ALLOWABLE_OVER_YIELD,
        "clause": f"API RP 2A-WSD, {edition}, 2.4.2.c (factor), 2.4.2.d and 3.2.1 (allowable)",
    }


def n001_load_factors(
    static_hook_load_t: float, location: str, skew_factor: float
) -> list[LoadFactor]:
    """N001 LRFD factors on a lift point with the default dynamic factor."""
    _at_least(skew_factor, 1.0, "skew_load_factor")
    return [
        LoadFactor("dynamic", n001_dynamic_factor(static_hook_load_t, location),
                   "DNVGL-ST-N001 (2016-06) Table 16-1"),
        LoadFactor("skew", skew_factor, "input; see DNVGL-ST-N001 (2016-06) 16.2.6"),
        LoadFactor("consequence", N001_CONSEQUENCE_FACTOR,
                   "DNVGL-ST-N001 (2016-06) Table 16-5, lift points"),
        LoadFactor("load", N001_LOAD_FACTOR,
                   "DNVGL-ST-N001 (2016-06) 16.8.2.4, LRFD with default dynamic factor"),
    ]


def dnv_273_load_factors(
    gross_mass_t: float,
    operational_class: str,
    legs: int = 1,
    skew_factor: float | None = None,
    most_loaded_share: float | None = None,
    sling_angle_deg: float | None = None,
) -> list[LoadFactor]:
    """2.7-3 factors from unit weight to the in-line padeye load, 3.5.1 and 3.5.4.

    ``sling_angle_deg`` is from vertical, a real number from 0 to 60 degrees;
    booleans and text are refused.
    """
    _positive(gross_mass_t, "gross_mass_t")
    if operational_class not in _DNV_273_DF:
        raise ValueError("operational_class must be R60, R45 or R30")
    slope, constant = _DNV_273_DF[operational_class]
    design = constant if gross_mass_t >= 50.0 else 1.4 + slope * math.sqrt(50.0 / gross_mass_t)
    factors = [LoadFactor("design", design, f"DNV 2.7-3 (2011-05) Table 3-4, {operational_class}")]
    clause = "DNV 2.7-3 (2011-05) 3.5.4"
    if not _is_number(legs, numbers.Integral) or legs not in (1, 2, 3, 4):
        raise ValueError("num_slings must be an integer from 1 to 4")
    legs = int(legs)
    if legs == 1:
        if any(value is not None for value in (most_loaded_share, sling_angle_deg)) \
                or skew_factor not in (None, 1.0):
            raise ValueError("skew, share and sling angle do not apply to a single lift point")
        return [*factors, LoadFactor("lift_point", 1.4, f"{clause}, single lift point")]
    if skew_factor is None or most_loaded_share is None or sling_angle_deg is None:
        raise ValueError(
            "DNV 2.7-3 with 2 to 4 slings requires skew_load_factor, "
            "most_loaded_share and sling_angle_deg"
        )
    _at_least(skew_factor, _DNV_273_SKEW[legs], "skew_load_factor")
    _positive(most_loaded_share, "most_loaded_share")
    if not 1.0 / legs - 1e-9 <= most_loaded_share <= 1.0:
        raise ValueError("most_loaded_share must be between 1/num_slings and 1")
    if not _is_number(sling_angle_deg) or not math.isfinite(sling_angle_deg) \
            or not 0.0 <= sling_angle_deg <= 60.0:
        raise ValueError("sling_angle_deg must be from 0 to 60 degrees from vertical")
    return [
        *factors,
        LoadFactor("lift_point", 1.2, f"{clause}, 2 to 4 slings"),
        LoadFactor("skew", skew_factor, f"input; minimum {_DNV_273_SKEW[legs]} in {clause}"),
        LoadFactor("most_loaded_share", most_loaded_share, f"input; {clause}"),
        LoadFactor("sling_angle", 1.0 / math.cos(math.radians(sling_angle_deg)), clause),
    ]


# 7.3.2: sling MBL over the resultant sling force of 3.5.4. The held copy of this
# inequality is legible only with its digits reversed, as for the 1.4 of 3.5.4;
# the factor 2.0 is read on that basis.
_DNV_273_SLING_MBL_FACTOR = {"2011-05": 2.0}


def dnv_273_sling_required_mbl_kn(resultant_sling_force_kn: float, edition: str) -> dict:
    """Least sling MBL to DNV 2.7-3 Sec. 7.3.2: MBL >= 2.0 x RSF, in kN.

    ``resultant_sling_force_kn`` is the RSF of 3.5.4 on the padeye the sling
    connects to: the unit weight times the factors of ``dnv_273_load_factors``.
    For an extra top leg (forerunner) give the RSF of a single padeye. MBL is the
    documented breaking load after reductions for terminations and bending.
    ``edition`` is required; only "2011-05" is held.
    """
    if edition not in _DNV_273_SLING_MBL_FACTOR:
        raise ValueError(
            "edition must be one of " + ", ".join(_DNV_273_SLING_MBL_FACTOR)
            + " (DNV 2.7-3); no edition is assumed"
        )
    rsf = _positive(resultant_sling_force_kn, "resultant_sling_force_kN")
    factor = _DNV_273_SLING_MBL_FACTOR[edition]
    return {
        "required_mbl_kN": factor * rsf,
        "resultant_sling_force_kN": rsf,
        "factor_on_rsf": factor,
        "clause": f"{DNV_273} ({edition}) 7.3.2",
    }


def n001_checks(padeye: Padeye, design_load_kn: float, use: str) -> list[dict]:
    """Bearing (P.2.7) and tear-out (P.2.8) against yield / 1.15."""
    if use not in N001_BETA:
        raise ValueError("padeye_use must be one of " + ", ".join(N001_BETA))
    return _checks(
        padeye, design_load_kn, padeye.yield_strength_mpa / N001_MATERIAL_FACTOR,
        beta=N001_BETA[use], close_fit=0.96, close_fit_coefficient=0.036,
        tearout_coefficient=1.7, edition="DNVGL-ST-N001 (2016-06)",
        bearing_clause="P.2.7", tearout_clause="P.2.8",
    )


def dnv_273_checks(padeye: Padeye, design_load_kn: float) -> list[dict]:
    """Bearing (A.3) and tear-out (A.4) against 0.85 x yield."""
    return _checks(
        padeye, design_load_kn, DNV_273_STRESS_FACTOR * padeye.yield_strength_mpa,
        beta=1.0, close_fit=0.94, close_fit_coefficient=0.045,
        tearout_coefficient=2.0, edition="DNV 2.7-3 (2011-05)",
        bearing_clause="A.3", tearout_clause="A.4",
    )


def _checks(
    padeye: Padeye, design_load_kn: float, limit_mpa: float, *, beta: float,
    close_fit: float, close_fit_coefficient: float, tearout_coefficient: float,
    edition: str, bearing_clause: str, tearout_clause: str,
) -> list[dict]:
    load_n = 1000.0 * _positive(design_load_kn, "design_load_kN")
    pin, hole, t = padeye.pin_diameter_mm, padeye.hole_diameter_mm, padeye.thickness_mm
    if pin / hole >= close_fit:
        bearing = close_fit_coefficient * math.sqrt(load_n * E_STEEL_MPA * beta / (hole * t))
    else:
        bearing = 0.18 * math.sqrt(load_n * (1.0 / pin - 1.0 / hole) * E_STEEL_MPA * beta / t)
    tearout = tearout_coefficient * load_n / ((2.0 * padeye.effective_radius_mm - hole) * t)
    return [
        _result("pin_bearing", bearing, limit_mpa, (bearing / limit_mpa) ** 2,
                f"{edition} {bearing_clause}"),
        _result("shear_tearout", tearout, limit_mpa, tearout / limit_mpa,
                f"{edition} {tearout_clause}"),
    ]


def _result(name: str, demand: float, limit: float, utilization: float, clause: str) -> dict:
    return {"name": name, "demand_mpa": demand, "allowable_mpa": limit,
            "utilization": utilization, "passes": within_limit(utilization, 1.0), "clause": clause}


def _is_number(value: object, kind: type = numbers.Real) -> bool:
    """True for a real number (or integer, with ``kind=numbers.Integral``).

    numbers.Real covers NumPy integers and floats; bool and numpy.bool_ are refused.
    numpy.timedelta64 is refused too: it subclasses numpy.signedinteger, so NumPy
    registers it as numbers.Integral, but it is a duration, not a count or a load.
    """
    return isinstance(value, kind) and not isinstance(value, (bool, np.timedelta64))


def _positive(value: float, name: str) -> float:
    if not _is_number(value) or not math.isfinite(value) or value <= 0.0:
        raise ValueError(f"{name} must be finite and positive")
    return float(value)


def _at_least(value: float, minimum: float, name: str) -> None:
    if _positive(value, name) < minimum:
        raise ValueError(f"{name} must be at least {minimum}")
