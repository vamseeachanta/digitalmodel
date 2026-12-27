"""Environmental loads as pressure: from a speed to a pressure to a force, code by code.

Every wind and current load on a moored system is built the same way::

    q = 0.5 rho V^2                    dynamic (velocity) pressure, Pa
    F = q x C x A x f(direction) x eta  force, N

The codes differ only in how they fill each term: which speed (averaging period,
height, profile), which density, which coefficient and which area. This module
evaluates each step separately, so the spread between codes can be traced to
the step that causes it. Code values come from ``data/wind_basis_register.yml``
(document, edition, clause and page per entry); no code number is written here.

The systems are generic and use no project data: a ship at a berth, a deck
barge, a tubular dolphin, and the same ship on an offshore mooring.
"""
from __future__ import annotations

import math
import warnings
from dataclasses import dataclass

import numpy as np

from digitalmodel.common import validate

from digitalmodel.wind import coefficients as co
from digitalmodel.wind.averaging import FroyaTypeModel
from digitalmodel.wind.mooring import KNOT, comparison
from digitalmodel.wind.sources import load_register, non_negative_number, positive_number

#: Density used where a code's own value is not established in the register.
COMMON_AIR = 1.225


# ------------------------------------------------------------------ systems


@dataclass(frozen=True)
class Ship:
    """Generic ship; the wind geometry is the moored-ship benchmark of ``wind.benchmarks``."""

    waterline_length: float = 230.0
    beam: float = 32.2
    draft: float = 12.0
    ballast_draft: float = 7.0
    hull_area: float = 2300.0          # laden, above the waterline
    superstructure_area: float = 600.0
    superstructure_height: float = 30.0
    block_coefficient: float = 0.80
    midship_coefficient: float = 0.98
    water_depth: float = 15.0
    ship_type: str = "typical"

    def hull(self, ballast: bool = False) -> float:
        extra = (self.draft - self.ballast_draft) * self.waterline_length if ballast else 0.0
        return self.hull_area + extra

    def wind_area(self, ballast: bool = False) -> float:
        return self.hull(ballast) + self.superstructure_area

    def underwater_area(self, ballast: bool = False) -> float:
        return self.waterline_length * (self.ballast_draft if ballast else self.draft)


@dataclass(frozen=True)
class Barge:
    """Generic flat-top deck barge, no deck cargo."""

    length: float = 90.0
    beam: float = 27.0
    depth: float = 6.0
    draft: float = 3.0
    water_depth: float = 6.0

    @property
    def freeboard(self) -> float:
        return self.depth - self.draft

    @property
    def wind_area(self) -> float:
        return self.length * self.freeboard


@dataclass(frozen=True)
class Dolphin:
    """Generic single tubular pile dolphin."""

    diameter: float = 1.8
    height_above_water: float = 6.0
    water_depth: float = 12.0


# ------------------------------------------------------------------ pressure


def pressure(rho: float, speed: float) -> float:
    """q = 0.5 rho V^2 in Pa."""
    if not (math.isfinite(rho) and rho > 0 and math.isfinite(speed)):
        raise ValueError("density must be positive and speed finite")
    return 0.5 * rho * speed * speed


def equal_pressure_speed(speed: float, rho_from: float, rho_to: float) -> float:
    """Speed in the second fluid that gives the same pressure: V sqrt(rho_from / rho_to)."""
    return speed * math.sqrt(rho_from / rho_to)


# ------------------------------------------------------------------ wind bases

#: (label, row of mooring.comparison, register key of the air density or None, where that density
#:  comes from, height treatment, clause of the speed basis). Speeds are at 10 m from the same storm.
#: The UFC rows are a mixed-edition sensitivity: 30 s ratios of the 2016 Change 2 (Figure 3-5, p39)
#: with the density (and, in the matrix, the drag) of the 12 March 2020 PDF.
WIND_BASES = (
    ("OCIMF MEG4", "OCIMF MEG4 (2018)", "mooring.meg4.density", "MEG4 App. A2, p235", "10 m",
     "3.2.2, p49-50"),
    ("PIANC WG 153B, 30 s", "PIANC WG 153B (2022), 30 s", None, "PIANC density not read here; 1.225 assumed",
     "10 m", "7.3, p7-152"),
    ("PIANC WG 153B, 60 s", "PIANC WG 153B (2022), 60 s", None, "PIANC density not read here; 1.225 assumed",
     "10 m", "7.3, p7-152"),
    ("BS 6349-1", "BS 6349-1 (2000)", None,
     "BS 42.2, p92 gives a range for 0 to 30 degC; 1.225 assumed", "10 m", "34, p79"),
    ("UFC 2016 C2 ratio, non hurricane", "UFC (2016), non hurricane", "loads.ufc.air_density",
     "UFC 2020 Table 4-1, p53", "UFC", "UFC 2016 Change 2 Figure 3-5, p39"),
    ("UFC 2016 C2 ratio, hurricane", "UFC (2016), hurricane", "loads.ufc.air_density",
     "UFC 2020 Table 4-1, p53", "UFC", "UFC 2016 Change 2 Figure 3-5, p39"),
    ("API RP 2SK Method 1", "API RP 2SK (2005) Method 1", None, "2SK density not read here; 1.225 assumed",
     "Froya", "3.3, p15"),
    ("DNV-RP-C205, 1 min", "DNV-RP-C205 (2010), global", "loads.dnv.air_density", "DNV-RP-C205 5.2.1, p47",
     "Froya", "2.1.1, p14"),
    ("1 h mean: 2SK M2, OS-E301, ISO", "ISO 19901-1 (2005), global hour", "loads.dnv.air_density",
     "DNV-RP-C205 1.226, taken for OS-E301; assumed for 2SK and ISO", "Froya",
     "2SK 3.3, p15; E301 Ch.2 Sec.1 B304, p24; ISO 7.2, p18"),
)

PERIOD_OF = {3600.0: "1 h", 60.0: "1 min", 30.0: "30 s", 3.0: "3 s"}


#: How each row's air density is known, for the Figure 3 markers. "code": the code's clause read here
#: gives the value used. "fallback": this comparison assumes 1.225 kg/m3 (ISA sea-level air at 15 degC)
#: because no single value was taken from the code: PIANC's and API RP 2SK's density clauses were not
#: read here, and BS 6349-1 (2000) 42.2 (p92 of the July 2000 print) gives a temperature-dependent
#: range for ship wind forces over 0 to 30 degC, not one value. "borrowed": the hourly row takes DNV's
#: DNV-RP-C205 1.226 kg/m3 (5.2.1), taken for OS-E301 (no separate OS-E301 density clause read here)
#: and an assumption for API RP 2SK and ISO 19901-1.
RHO_CODE, RHO_FALLBACK, RHO_BORROWED = "code", "fallback", "borrowed"
RHO_BORROWED_ROWS = {"1 h mean: 2SK M2, OS-E301, ISO"}


def wind_pressure_rows(speed_m_s=60 * KNOT, period_s=30.0):
    """Pressure step at 10 m for each code: speed on its period, its density, q.

    ``rho_fallback`` is True only where this comparison assumes 1.225 kg/m3 (see RHO_FALLBACK);
    ``rho_basis`` is one of RHO_CODE, RHO_FALLBACK and RHO_BORROWED.
    """
    reg = load_register()
    by_code = {r["code"]: r for r in comparison(speed_m_s, period_s)}
    rows = []
    for label, row, density_key, density_source, height, clause in WIND_BASES:
        r = by_code[row]
        rho = reg[density_key].require() if density_key else COMMON_AIR
        speed = r["U_m_s"]
        period = 60.0 if row.startswith("BS ") else r["period_s"]
        fallback = density_key is None
        basis = RHO_FALLBACK if fallback else RHO_BORROWED if label in RHO_BORROWED_ROWS else RHO_CODE
        rows.append(dict(code=label, period=PERIOD_OF.get(period, f"{period:g} s"), U10_m_s=speed, rho=rho,
                         rho_source=density_source,
                         rho_fallback=fallback, rho_basis=basis,
                         q10_Pa=pressure(rho, speed), q10_common_Pa=pressure(COMMON_AIR, speed),
                         height=height, clause=clause))
    return rows


# ------------------------------------------------------------------ height and coefficient models


def _froya() -> FroyaTypeModel:
    return FroyaTypeModel.from_mapping("Froya DNV", load_register()["froya.dnv.coefficients"])


def froya_height_factor(parts, u10: float, period_s: float) -> float:
    """Area-weighted (U(T, z) / U(T, 10))^2 over ``parts`` = [(area, centroid height), ...]."""
    parts = [(non_negative_number(a, "area"), positive_number(z, "centroid height")) for a, z in parts]
    total = positive_number(sum(a for a, _ in parts), "total area")
    u10 = positive_number(u10, "u10")
    model = _froya()
    u0 = model.reference_speed(u10, period_s, 10.0)
    ref = model.speed(u0, period_s, 10.0)
    return sum(a * (model.speed(u0, period_s, z) / ref) ** 2 for a, z in parts) / total


def ufc_height_factor(hull_area, superstructure_area, waterline_length, superstructure_height):
    """The profile part of UFC Equation 4-2, so that Cyw = C x this factor."""
    k = load_register()["ship.ufc.cyw_form"].require()
    hh = hull_area / waterline_length
    sup = (k["half"] * (superstructure_height + hh) / k["hr"]) ** k["exponent"]
    hull = (k["half"] * hh / k["hr"]) ** k["exponent"]
    return (sup * superstructure_area + hull * hull_area) / (hull_area + superstructure_area)


def ufc_wind_shape(theta_deg: float) -> float:
    """f_yw of UFC Equation 4-3; positive from 0 to 180 degrees."""
    c = load_register()["ship.ufc.wind_shape"].require()
    t = math.radians(theta_deg)
    return (math.sin(t) - c["a"] * math.sin(c["n"] * t)) / c["div"]


def ship_parts(ship: Ship, ballast: bool = False):
    """Hull and superstructure as (area, centroid height) pairs, the heights of UFC Equation 4-2."""
    hh = ship.hull(ballast) / ship.waterline_length
    top = ship.superstructure_height + (ship.draft - ship.ballast_draft if ballast else 0)
    return [(ship.hull(ballast), 0.5 * hh), (ship.superstructure_area, 0.5 * (top + hh))]


def _check_geometry(system, ballast: bool = False):
    """Refuse a geometry outside the accepted domain; ``ballast`` selects the ship's draft.

    Accepted domain (``digitalmodel.common.validate``): every dimension and the
    water depth finite and above zero, except a ship's ``superstructure_area``
    (finite, at least zero) and its ``superstructure_height``, which is finite
    and at least zero, and above zero only when the superstructure area is
    above zero (a ship with no superstructure has no superstructure height).
    The selected draft (``ballast_draft`` in ballast, ``draft`` laden) must not
    exceed the water depth; the ballast draft must not exceed the laden draft,
    because the ballast hull area adds the strip between them. ``ballast`` is a
    ``bool`` or ``np.bool_``; booleans, NaN, None, time values, complex numbers
    and text are refused for every numeric input.
    """
    if not isinstance(ballast, (bool, np.bool_)):
        raise TypeError(f"ballast must be a boolean, got {ballast!r}")
    if isinstance(system, Ship):
        dimensions = ("waterline_length", "beam", "draft", "ballast_draft", "hull_area")
        if validate.non_negative("superstructure_area", system.superstructure_area) > 0:
            validate.positive("superstructure_height", system.superstructure_height)
        else:
            validate.non_negative("superstructure_height", system.superstructure_height)
    elif isinstance(system, Barge):
        dimensions = ("length", "beam", "depth", "draft")
    elif isinstance(system, Dolphin):
        dimensions = ("diameter", "height_above_water")
    else:
        raise TypeError("unknown system")
    for name in (*dimensions, "water_depth"):
        validate.positive(name, getattr(system, name))
    if isinstance(system, Ship):
        draft = system.ballast_draft if ballast else system.draft
        if draft > system.water_depth:
            raise ValueError("draft exceeds water depth")
        if system.ballast_draft > system.draft:
            raise ValueError("ballast draft exceeds laden draft")
    if isinstance(system, Barge):
        if system.draft > system.water_depth:
            raise ValueError("draft exceeds water depth")
        if system.freeboard <= 0:
            raise ValueError("barge draft must be less than depth")


def wind_models(system, ballast: bool = False):
    """Coefficient models for ``system``: name -> (coefficient, height treatment, area, parts, clause)."""
    _check_geometry(system, ballast)
    reg = load_register()
    if isinstance(system, Ship):
        c = reg["ship.ufc.c"].require()[system.ship_type]
        area = system.wind_area(ballast)
        parts = ship_parts(system, ballast)
        block = co.interpolate(min(system.waterline_length / system.beam, 4.0), reg["block.dnv.shape"].require())
        return {
            "UFC Eq. 4-2": (c, "UFC", area, parts, "UFC 2020 Eq. 4-2 and Table 4-2, p55"),
            "API RP 2A overall": (reg["loads.api.shape"].require()["overall_projected_area"], "Froya", area, parts,
                                  "API RP 2A-WSD 2.3.2.e, p20"),
            "DNV block (bound)": (block, "Froya", area, parts, "DNV-RP-C205 Table 5-5, p50"),
        }
    if isinstance(system, Barge):
        parts = [(system.wind_area, 0.5 * system.freeboard)]
        block = co.interpolate(min(system.length / system.beam, 4.0), reg["block.dnv.shape"].require())
        return {
            "UFC Eq. 4-2": (reg["ship.ufc.c"].require()["hull_dominated"], "UFC", system.wind_area, parts,
                            "UFC 2020 Eq. 4-2 and Table 4-2, p55"),
            "API RP 2A overall": (reg["loads.api.shape"].require()["overall_projected_area"], "Froya", system.wind_area,
                                  parts, "API RP 2A-WSD 2.3.2.e, p20"),
            "DNV block (bound)": (block, "Froya", system.wind_area, parts, "DNV-RP-C205 Table 5-5, p50"),
        }
    if isinstance(system, Dolphin):
        area = system.diameter * system.height_above_water
        parts = [(area, 0.5 * system.height_above_water)]
        k_over_d = reg["cylinder.dnv.roughness_m"].require()["painted"] / system.diameter
        # One end meets the water surface, so l/d is doubled (5.4.3, p48).
        kappa = co.dnv_finite_length(reg, 2.0 * system.height_above_water / system.diameter)
        return {
            "API RP 2A cylinder": (reg["loads.api.shape"].require()["cylindrical_sections"], "Froya", area, parts,
                                   "API RP 2A-WSD 2.3.2.e, p20"),
            "DNV cylinder": (co.dnv_cylinder_cds(reg, k_over_d) * kappa, "Froya", area, parts,
                             "DNV-RP-C205 5.4.1 and 5.4.3, p48; 6.7.1.5, p56; Table 6-2, p57"),
        }
    raise TypeError("unknown system")


def _height(treatment, parts, u10, period_s):
    if treatment == "UFC":
        k = load_register()["ship.ufc.cyw_form"].require()
        return sum(a * (z / k["hr"]) ** k["exponent"] for a, z in parts) / sum(a for a, _ in parts)
    return froya_height_factor(parts, u10, period_s)


def wind_force_matrix(system, ballast: bool = False, speed_m_s=60 * KNOT, period_s=30.0):
    """Force for every pressure basis (row) and coefficient model (column).

    Each cell is q10 x height factor x C x A at beam wind (direction factor 1).
    """
    pressures = wind_pressure_rows(speed_m_s, period_s)
    seconds = {"1 h": 3600.0, "1 min": 60.0, "30 s": 30.0, "3 s": 3.0}
    out = []
    models = wind_models(system, ballast)
    for p in pressures:
        for name, (c, treatment, area, parts, clause) in models.items():
            h = _height(treatment, parts, p["U10_m_s"], seconds[p["period"]])
            out.append(dict(basis=p["code"], model=name, ballast=ballast, q10_Pa=p["q10_Pa"], height=h, C=c, A_m2=area,
                            F_kN=p["q10_Pa"] * h * c * area / 1000.0, clause=clause))
    return out


# ------------------------------------------------------------------ current


def profile_mean_square(exponent: float, depth: float, top: float, bottom: float) -> float:
    """Mean of (v / v_surface)^2 between depths ``top`` and ``bottom`` below the surface, power-law profile.

    v(z) = v_surface (s / d)^exponent with s the height above the seabed (DNV-RP-C205 4.1.4.1).
    """
    if not 0 <= top < bottom <= depth:
        raise ValueError("need 0 <= top < bottom <= depth")
    p = 2 * exponent + 1
    s_hi, s_lo = depth - top, depth - bottom
    return (s_hi**p - s_lo**p) / (p * depth ** (2 * exponent) * (bottom - top))


def ufc_chi(waterline_length, beam, draft, volume, midship_coefficient):
    """chi = LwL^2 Am / (B V), Am = Cm B T (UFC Equations 4-12 and 4-13)."""
    return waterline_length**2 * midship_coefficient * beam * draft / (beam * volume)


def ufc_cyc(chi: float, t_over_d: float, k: float | None = None) -> float:
    """Cyc = C0 + (C1 - C0) (T/d)^K, C0 = 0.22 sqrt(chi) (UFC Equations 4-10 and 4-11)."""
    c = load_register()["current.ufc.cyc"].require()
    if not 0 <= t_over_d <= 1:
        raise ValueError("T/d must be between 0 and 1")
    k = c["k"]["most"] if k is None else k
    c0 = c["c0_factor"] * math.sqrt(chi)
    return c0 + (c["c1"] - c0) * t_over_d**k


def ufc_transverse_current(rho, speed, waterline_length, draft, cyc, theta_deg=90.0):
    """Fyc = 0.5 rho Vc^2 LwL T Cyc sin(theta) in N (UFC Equation 4-9)."""
    return pressure(rho, speed) * waterline_length * draft * cyc * math.sin(math.radians(theta_deg))


def current_rows(speed=1.0, ship: Ship | None = None, barge: Barge | None = None, dolphin: Dolphin | None = None):
    """Current force on each system, step by step; ``speed`` is the current speed in m/s.

    UFC Equation 4-9 takes one current speed, with no profile, so its rows use the speed as
    given. The dolphin rows integrate the DNV-RP-C205 4.1.4.1 tidal profile over the pile,
    with ``speed`` at the surface.

    Model limits, reported in each row's ``check``:

    - Every row uses one water density, the UFC 2020 Table 4-1 salt water (1026 kg/m3);
      DNV-RP-C205 Table F-1 gives 1025.9 kg/m3.
    - ``speed`` is a magnitude; a negative speed raises ``ValueError`` (the load goes with the
      square, so a sign would only hide a reversed direction, which ``theta`` carries).
    - UFC Eq. 4-9 is for moderate currents in wide channels up to ``current.ufc.cyc``
      ``speed_limit`` (1.5 m/s, included; p72-73). UFC advises consultation at 1.5 m/s or more and
      in restricted channels. A speed at or above the limit is flagged and warned, not refused.
    - The dolphin drag is the DNV-RP-C205 6.7.1.5 law, which holds for Re above 1e6 and large KC;
      the Reynolds number is not checked here. "Highly corroded" is steel with k = 3 mm (Table 6-1);
      marine growth (5 to 50 mm in Table 6-1, with a larger diameter) is not modelled.
    - The submerged pile runs from the seabed to the free surface and continues above it, so it has
      no free end in the water and kappa = 1 (6.8, Table 6-2). The wind model makes the matching
      assumption, one end blocked at the water. A sensitivity row takes the seabed as the only
      blocked end: l/d doubled and kappa from Table 6-2 row B.
    """
    ship, barge, dolphin = ship or Ship(), barge or Barge(), dolphin or Dolphin()
    reg = load_register()
    rho = reg["current.ufc.water_density"].require()["salt"]
    alpha = reg["current.dnv.profile"].require()["tidal_exponent"]
    limit = reg["current.ufc.cyc"].require()["speed_limit"]
    speed = non_negative_number(speed, "current speed magnitude")
    for system in (ship, barge, dolphin):
        _check_geometry(system)
    for name in ("block_coefficient", "midship_coefficient"):
        if positive_number(getattr(ship, name), name) > 1:
            raise ValueError(f"{name} cannot exceed 1")
    if speed < limit:
        ufc_check = f"within UFC moderate range for wide channels, V <= {limit:g} m/s"
    elif speed == limit:
        ufc_check = f"at the UFC {limit:g} m/s limit for wide channels; consultation advised"
    else:
        ufc_check = f"OUTSIDE UFC moderate range for wide channels, V > {limit:g} m/s"
    if speed >= limit:
        where = "at the top of" if speed == limit else "above"
        warnings.warn(f"current speed {speed:g} m/s is {where} the UFC Eq. 4-9 moderate range for wide channels "
                      f"(up to {limit:g} m/s, p72-73); UFC advises consultation at {limit:g} m/s or more, "
                      "and in restricted channels at any speed", UserWarning, stacklevel=2)
    rows = []

    def add(system, case, depth, draft, area, coefficient, clause, check, profile=True):
        m2 = profile_mean_square(alpha, depth, 0.0, draft) if profile else 1.0
        q = pressure(rho, speed)
        rows.append(dict(system=system, case=case, q_Pa=q, profile=m2, C=coefficient, A_m2=area,
                         F_kN=q * m2 * coefficient * area / 1000.0, clause=clause, check=check, rho=rho))

    for ballast in (False, True):
        draft = ship.ballast_draft if ballast else ship.draft
        volume = ship.block_coefficient * ship.waterline_length * ship.beam * draft
        chi = ufc_chi(ship.waterline_length, ship.beam, draft, volume, ship.midship_coefficient)
        tag = "ballast" if ballast else "laden"
        add("Ship at berth", f"UFC Eq. 4-9, {tag}, T/d {draft/ship.water_depth:.2f}", ship.water_depth, draft,
            ship.underwater_area(ballast), ufc_cyc(chi, draft / ship.water_depth), "UFC 2020 Eq. 4-9 to 4-13, p68-71",
            ufc_check, profile=False)
        add("Ship at berth", f"UFC deep water C0, {tag}", ship.water_depth, draft, ship.underwater_area(ballast),
            ufc_cyc(chi, 0.0), "UFC 2020 Eq. 4-11, p71", ufc_check, profile=False)
    chi_b = ufc_chi(barge.length, barge.beam, barge.draft, barge.length * barge.beam * barge.draft, 1.0)
    add("Barge", f"UFC Eq. 4-9, T/d {barge.draft/barge.water_depth:.2f}", barge.water_depth, barge.draft,
        barge.length * barge.draft, ufc_cyc(chi_b, barge.draft / barge.water_depth), "UFC 2020 Eq. 4-9 to 4-13, p68-71",
        ufc_check, profile=False)
    roughness = reg["cylinder.dnv.roughness_m"].require()
    drag_check = "Re > 1e6 assumed, not checked; kappa 1"
    for label, rough in (("painted", "painted"), ("highly corroded", "highly_corroded")):
        add("Dolphin", f"DNV cylinder, {label}", dolphin.water_depth, dolphin.water_depth,
            dolphin.diameter * dolphin.water_depth, co.dnv_cylinder_cds(reg, roughness[rough] / dolphin.diameter),
            "DNV-RP-C205 6.2.1, p52; 6.7.1.5, p56; Table 6-1, p56", drag_check)
    kappa = co.dnv_finite_length(reg, 2.0 * dolphin.water_depth / dolphin.diameter)
    add("Dolphin", f"DNV highly corroded, seabed end only (kappa {kappa:.3f})", dolphin.water_depth,
        dolphin.water_depth, dolphin.diameter * dolphin.water_depth,
        co.dnv_cylinder_cds(reg, roughness["highly_corroded"] / dolphin.diameter) * kappa,
        "DNV-RP-C205 6.7.1.5, p56; 6.8 and Table 6-2 row B, p57", "sensitivity: Re > 1e6 assumed; l/d doubled")
    return rows


# ------------------------------------------------------------------ spread study


def _range(values):
    return max(values) / min(values)


def wind_spread(ship: Ship | None = None):
    """What moves the beam wind force on the ship: each step's max/min ratio and its share of the total.

    The two averaging steps vary the speed alone, gust conversion included, at one density. Their
    UFC end is a mixed-edition sensitivity: 2016 Change 2 Figure 3-5 ratios, 2020 density and drag.
    The hourly mean excludes the fluctuating load that the spectrum methods add.

    Shares are of the logarithm, as in ``wind.benchmarks``: a step with share 0.5 accounts for
    half of the overall max/min ratio when the steps are taken one at a time.
    """
    ship = ship or Ship()
    reg = load_register()
    p = wind_pressure_rows()
    steady = [r for r in p if r["period"] != "1 h"]
    densities = [reg[k].require() for k in ("mooring.meg4.density", "loads.ufc.air_density", "loads.dnv.air_density",
                                            "loads.api.air_density")]
    parts = ship_parts(ship)
    heights = [ufc_height_factor(ship.hull_area, ship.superstructure_area, ship.waterline_length,
                                 ship.superstructure_height),
               froya_height_factor(parts, 60 * KNOT, 30.0), froya_height_factor(parts, 24.822786, 3600.0), 1.0]
    coefficients = [m[0] for m in wind_models(ship).values()]
    steps = [
        ("Averaging period and gust ratio (steady codes)", _range([r["U10_m_s"] ** 2 for r in steady]),
         "speed only: BS 6349-1 one minute to UFC 2016 C2 Figure 3-5 hurricane 30 s"),
        ("Averaging, hourly mean to the largest steady", _range([r["U10_m_s"] ** 2 for r in p]),
         "speed only: 1 h mean, no fluctuating load, to UFC 2016 C2 hurricane 30 s"),
        ("Area: laden or ballast windage", ship.wind_area(True) / ship.wind_area(), "project input, not a code choice"),
        ("Coefficient model", _range(coefficients), "UFC Eq. 4-2, API RP 2A 1.0, DNV block"),
        ("Height treatment", _range(heights), "flat 10 m, UFC 1/7 power, Froya profile"),
        ("Air density", _range(densities), "API 1.2198 to MEG4 1.28"),
        ("Direction, beam sector", _range([ufc_wind_shape(t) for t in range(60, 121)]),
         "UFC Eq. 4-3 (sin 5 theta), max / min over 60 to 120 deg"),
    ]
    return [dict(step=s, ratio=r, between=b) for s, r, b in steps]


def current_spread(ship: Ship | None = None, speed=1.0):
    """What moves the beam current force on the ship (same form as :func:`wind_spread`)."""
    ship = ship or Ship()
    reg = load_register()
    rho = reg["current.ufc.water_density"].require()
    volume = ship.block_coefficient * ship.waterline_length * ship.beam * ship.draft
    chi = ufc_chi(ship.waterline_length, ship.beam, ship.draft, volume, ship.midship_coefficient)
    td = ship.draft / ship.water_depth
    ks = reg["current.ufc.cyc"].require()["k"].values()
    alpha = reg["current.dnv.profile"].require()["tidal_exponent"]
    steps = [
        ("Coefficient: underkeel clearance (deep water to T/d)", ufc_cyc(chi, td) / ufc_cyc(chi, 0.0),
         f"UFC C0 to Cyc at T/d {td:.2f}"),
        ("Area: laden or ballast draft", ship.draft / ship.ballast_draft, "project input, not a code choice"),
        ("Coefficient: exponent K", _range([ufc_cyc(chi, td, k) for k in ks]),
         "K = 2 most ships; 3 and 5 from few hull tests (sensitivity at fixed T/d)"),
        ("Speed profile over the draft", 1 / profile_mean_square(alpha, ship.water_depth, 0.0, ship.draft),
         "surface speed against the mean square of a 1/7 power profile"),
        ("Water density", rho["salt"] / rho["fresh"], "fresh 999 to salt 1026"),
    ]
    return [dict(step=s, ratio=r, between=b) for s, r, b in steps]


def chain_summary():
    """One row per system and load: pressure, coefficient, area and force for the governing-style basis."""
    ship, barge, dolphin = Ship(), Barge(), Dolphin()
    reg = load_register()
    meg4 = next(r for r in wind_pressure_rows() if r["code"] == "OCIMF MEG4")
    hour = next(r for r in wind_pressure_rows() if r["period"] == "1 h")
    rows = []
    for system, label, basis, model in ((ship, "Ship at berth", meg4, "UFC Eq. 4-2"),
                                        (barge, "Barge", meg4, "UFC Eq. 4-2"),
                                        (dolphin, "Dolphin", meg4, "DNV cylinder"),
                                        (ship, "Ship, offshore mooring (mean)", hour, "DNV block (bound)")):
        cell = next(c for c in wind_force_matrix(system) if c["basis"] == basis["code"] and c["model"] == model)
        rows.append(dict(system=label, load="Wind", speed=f'{basis["U10_m_s"]:.2f} m/s, {basis["period"]}, 10 m',
                         q_Pa=cell["q10_Pa"], factor=cell["height"] * cell["C"], A_m2=cell["A_m2"], F_kN=cell["F_kN"],
                         note=f'{basis["code"]} pressure, {model}'))
    cur = current_rows()
    for system, case in (("Ship at berth", "UFC Eq. 4-9, laden"), ("Barge", "UFC Eq. 4-9"), ("Dolphin", "DNV cylinder, highly corroded")):
        c = next(r for r in cur if r["system"] == system and r["case"].startswith(case))
        rows.append(dict(system=system, load="Current", speed="1.00 m/s", q_Pa=c["q_Pa"],
                         factor=c["profile"] * c["C"], A_m2=c["A_m2"], F_kN=c["F_kN"], note=c["case"]))
    rho_w = reg["current.ufc.water_density"].require()["salt"]
    return rows, equal_pressure_speed(meg4["U10_m_s"], COMMON_AIR, rho_w)
