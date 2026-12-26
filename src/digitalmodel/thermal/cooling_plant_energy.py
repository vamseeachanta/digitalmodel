"""Annual energy and water of a data-center cooling plant (#8045, part of #8042).

Compares an air-cooled chiller plant, a water-cooled plant with cooling
towers, and either one with an economizer (dry cooler or water-side free
cooling through the towers), over a year of weather given as hourly records or
bin hours. SI units: heat and power in kW, energy in MWh, temperature in degC,
water in m3. Screening result only; verify with a qualified engineer before use.

Method
* Cooling load Q = IT load x heat fraction (1.0 when all IT power ends as heat
  in the chilled-water loop), constant over the year.
* Chiller efficiency against condensing temperature: reverse-Carnot lift
  scaling at a constant second-law efficiency,
  COP = COP_rated x [Te / (Tc - Te)] / [Te,r / (Tc,r - Te,r)], with
  Te = chilled-water supply - evaporator approach and
  Tc = condenser entering fluid + condensing approach, both in kelvin.
  The rated COP and its rating conditions come from the caller's chiller data
  sheet. Part-load efficiency and capacity derating with ambient are not
  modelled (not established; vendor curves are needed).
* Condenser entering fluid: air-cooled, the dry bulb; water-cooled, the wet bulb
  plus the tower approach. Both are held at or above the caller's minimum
  condenser entering temperature (head-pressure or tower-bypass control).
* Economizer: free-cooling water temperature Tfc = dry bulb (dry cooler) or wet
  bulb + tower approach (water side), plus the caller's economizer approach
  (heat exchanger and coil). The free-cooled share of the load is
  f = (T_return - Tfc) / (T_return - T_supply), held to 0..1; the chiller
  carries (1 - f) Q. Full free-cooling hours have f = 1.
* Auxiliary power (pumps and fans) = caller specific power x Q in every hour.
* Tower water, after US DOE FEMP "Cooling Towers: Understanding Key Components
  of Cooling Towers and How to Improve Water Efficiency" (fact sheet, 2011):
  heat rejected Q_rej = Q + chiller power; evaporation E = evaporation fraction
  x Q_rej / h_fg; circulating flow m = Q_rej / (cp x range); drift D = drift
  fraction x m; blowdown B = E / (C - 1) - D (not below zero); make-up
  M = E + D + B. h_fg is the NIST saturation row at the tower leaving water
  temperature (wet bulb + approach), linear between rows.
* Metrics after The Green Grid: partial PUE (cooling) = (IT + cooling energy) /
  IT energy; WUE = site water [L] / IT energy [kWh]. Only tower water counts.

Values built in: water latent heat, cp and density from the NIST Chemistry
WebBook SRD 69 (water, C7732185; saturation rows 10 to 40 degC in 5 degC
steps; isobar 0.101325 MPa at 20 and 30 degC; retrieved 26 Dec 2026); the
Stull (2011) wet-bulb fit. No ASHRAE 90.4 value is built in: the mechanical
load component limits by climate zone are not established here, the caller
compares the result with them.

Accepted input domain: every numeric input is a finite real number (not a
boolean). Weather records are (dry bulb degC, wet bulb degC, hours) with
hours > 0 and wet bulb at or below dry bulb.
"""

from __future__ import annotations

import math
from numbers import Real
from typing import Any, Iterable, Sequence

KELVIN = 273.15
PLANTS = ("air_cooled", "water_cooled", "air_cooled_economizer", "water_cooled_economizer")

# (T degC, h_fg kJ/kg): NIST WebBook SRD 69, water, saturation, vapour minus
# liquid enthalpy, six digits.
NIST_WATER_HFG: tuple[tuple[float, float], ...] = (
    (10.0, 2519.21 - 42.0213),
    (15.0, 2528.33 - 62.9815),
    (20.0, 2537.43 - 83.9141),
    (25.0, 2546.51 - 104.829),
    (30.0, 2555.55 - 125.734),
    (35.0, 2564.55 - 146.634),
    (40.0, 2573.51 - 167.533),
)
CP_WATER_30C_KJ_PER_KG_K = 4.18008  # NIST WebBook, 0.101325 MPa, 30 degC
RHO_WATER_20C_KG_PER_M3 = 998.162  # NIST WebBook, 0.101325 MPa, 20 degC
FULL_YEAR_HOURS = (8760.0, 8784.0)

REFERENCES = (
    "Reverse-Carnot lift scaling of the rated chiller COP at constant second-law efficiency",
    "US DOE FEMP, Cooling Towers: Understanding Key Components of Cooling Towers and How "
    "to Improve Water Efficiency (2011): make-up = evaporation + drift + blowdown, "
    "cycles of concentration",
    "NIST Chemistry WebBook SRD 69, water (C7732185): saturation h_fg 10-40 degC; "
    "cp 30 degC and density 20 degC at 0.101325 MPa (retrieved 2026-12-26)",
    "The Green Grid: PUE and partial PUE; WUE (White Paper 35, 2011)",
    "Stull, R. (2011), Wet-bulb temperature from relative humidity and air temperature, "
    "J. Appl. Meteor. Climatol. 50, 2267-2269",
)


def _real(name: str, value: Any, *, positive: bool = False, non_negative: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
        raise TypeError(f"{name} must be a real number, got {value!r}")
    try:
        x = float(value)
    except OverflowError:
        raise ValueError(f"{name} must be finite, got an integer too large for a float") from None
    if not math.isfinite(x):
        raise ValueError(f"{name} must be finite, got {value!r}")
    if positive and x <= 0.0:
        raise ValueError(f"{name} must be above zero, got {value!r}")
    if non_negative and x < 0.0:
        raise ValueError(f"{name} must be zero or more, got {value!r}")
    return x


def latent_heat_kj_per_kg(t_c: float) -> float:
    """Latent heat of vaporization of water [kJ/kg], NIST rows 10 to 40 degC, linear between."""
    t = _real("t_c", t_c)
    lo, hi = NIST_WATER_HFG[0][0], NIST_WATER_HFG[-1][0]
    if not lo <= t <= hi:
        raise ValueError(f"t_c must be within {lo} to {hi} degC (the tabulated rows), got {t}")
    for (t0, h0), (t1, h1) in zip(NIST_WATER_HFG, NIST_WATER_HFG[1:]):
        if t <= t1:
            return h0 + (t - t0) / (t1 - t0) * (h1 - h0)
    return NIST_WATER_HFG[-1][1]  # pragma: no cover


def wet_bulb_stull_c(dry_bulb_c: float, rh_percent: float) -> float:
    """Wet-bulb temperature [degC] by the Stull (2011) fit at 101.325 kPa.

    Stated range of the fit: RH 5 to 99 %, dry bulb -20 to 50 degC; error within
    about -1 to +0.65 degC there. Outside that range the fit is not established
    and a ValueError is raised.
    """
    t = _real("dry_bulb_c", dry_bulb_c)
    rh = _real("rh_percent", rh_percent)
    if not (5.0 <= rh <= 99.0 and -20.0 <= t <= 50.0):
        raise ValueError(
            f"Stull (2011) fit covers RH 5 to 99 % and -20 to 50 degC, got {t} degC, {rh} %"
        )
    return (
        t * math.atan(0.151977 * math.sqrt(rh + 8.313659))
        + math.atan(t + rh)
        - math.atan(rh - 1.676331)
        + 0.00391838 * rh**1.5 * math.atan(0.023101 * rh)
        - 4.686035
    )


def weather_from_epw(text: str) -> list[tuple[float, float, float]]:
    """Hourly (dry bulb, wet bulb, 1 h) records from EnergyPlus weather (EPW) text.

    EPW layout: eight header lines, then one comma-separated row per hour with
    dry bulb in field 7 and relative humidity in field 9 (1-based). The wet
    bulb is from :func:`wet_bulb_stull_c`; RH is held to the fit's 5 to 99 %,
    and the wet bulb is capped at the dry bulb (near -20 degC or near
    saturation the fit can return a value just above it, within its error).
    The station pressure in field 10 is not used (the fit is at 101.325 kPa).
    """
    if not isinstance(text, str):
        raise TypeError("text must be the EPW file contents as a string")
    rows = [ln for ln in text.splitlines()[8:] if ln.strip()]
    out: list[tuple[float, float, float]] = []
    for i, ln in enumerate(rows, start=9):
        f = ln.split(",")
        if len(f) < 9:
            raise ValueError(f"EPW line {i} has {len(f)} fields, at least 9 are needed")
        db, rh = float(f[6]), float(f[8])
        if not (math.isfinite(db) and math.isfinite(rh)):
            raise ValueError(f"EPW line {i} has a non-finite dry bulb or RH")
        out.append((db, min(wet_bulb_stull_c(db, min(max(rh, 5.0), 99.0)), db), 1.0))
    if not out:
        raise ValueError("EPW text holds no hourly rows after the eight header lines")
    return out


def _weather(records: Iterable[Sequence[Any]]) -> list[tuple[float, float, float]]:
    if isinstance(records, (str, bytes)):
        raise TypeError("weather must be a sequence of (dry bulb, wet bulb, hours) records")
    out = []
    for i, rec in enumerate(records):
        if isinstance(rec, (str, bytes)) or len(rec) != 3:
            raise ValueError(f"weather record {i} must be (dry bulb, wet bulb, hours)")
        db = _real(f"weather[{i}] dry bulb", rec[0])
        wb = _real(f"weather[{i}] wet bulb", rec[1])
        h = _real(f"weather[{i}] hours", rec[2], positive=True)
        if wb > db + 1e-9:
            raise ValueError(f"weather record {i}: wet bulb {wb} is above dry bulb {db}")
        out.append((db, wb, h))
    if not out:
        raise ValueError("weather must hold at least one record")
    return out


def cooling_plant_annual_energy(
    weather: Iterable[Sequence[float]],
    *,
    plant: str,
    it_load_kw: float,
    rated_cop: float,
    rated_chw_supply_c: float,
    rated_condenser_entering_c: float,
    chw_supply_c: float,
    chw_return_c: float,
    evaporator_approach_k: float,
    condensing_approach_k: float,
    min_condenser_entering_c: float,
    auxiliary_kw_per_kw: float,
    installed_mechanical_capacity_kw: float,
    heat_fraction: float = 1.0,
    economizer_approach_k: float | None = None,
    tower_approach_k: float | None = None,
    tower_range_k: float | None = None,
    cycles_of_concentration: float | None = None,
    drift_fraction: float | None = None,
    evaporation_fraction: float = 1.0,
) -> dict[str, Any]:
    """Annual cooling energy, partial PUE, tower water and WUE of one plant option.

    Shaped for the Deckhand tool ``cooling_plant_annual_energy``. ``plant`` is
    one of ``PLANTS``. Water-cooled plants need ``tower_approach_k``,
    ``tower_range_k``, ``cycles_of_concentration`` and ``drift_fraction``;
    economizer plants need ``economizer_approach_k``. Every plant input is a
    caller duty: no vendor, ASHRAE or tower default is built in.
    ``evaporation_fraction`` 1.0 takes all rejected heat as latent heat, the
    upper bound on evaporation.
    """
    if plant not in PLANTS:
        raise ValueError(f"plant must be one of {PLANTS}, got {plant!r}")
    rec = _weather(weather)
    it = _real("it_load_kw", it_load_kw, positive=True)
    hf = _real("heat_fraction", heat_fraction, positive=True)
    cop_r = _real("rated_cop", rated_cop, positive=True)
    t_sup_r = _real("rated_chw_supply_c", rated_chw_supply_c)
    t_cnd_r = _real("rated_condenser_entering_c", rated_condenser_entering_c)
    t_sup = _real("chw_supply_c", chw_supply_c)
    t_ret = _real("chw_return_c", chw_return_c)
    a_evap = _real("evaporator_approach_k", evaporator_approach_k, non_negative=True)
    a_cond = _real("condensing_approach_k", condensing_approach_k, non_negative=True)
    t_min = _real("min_condenser_entering_c", min_condenser_entering_c)
    aux = _real("auxiliary_kw_per_kw", auxiliary_kw_per_kw, non_negative=True)
    cap = _real("installed_mechanical_capacity_kw", installed_mechanical_capacity_kw,
                non_negative=True)
    if t_ret <= t_sup:
        raise ValueError(f"chw_return_c ({t_ret}) must be above chw_supply_c ({t_sup})")

    water = plant.startswith("water")
    econ = plant.endswith("economizer")
    a_econ = a_tow = rng = coc = drift = evf = 0.0
    if econ:
        if economizer_approach_k is None:
            raise ValueError(f"plant {plant!r} needs economizer_approach_k")
        a_econ = _real("economizer_approach_k", economizer_approach_k, non_negative=True)
    if water:
        missing = [n for n, v in (("tower_approach_k", tower_approach_k),
                                  ("tower_range_k", tower_range_k),
                                  ("cycles_of_concentration", cycles_of_concentration),
                                  ("drift_fraction", drift_fraction)) if v is None]
        if missing:
            raise ValueError(f"plant {plant!r} needs tower inputs: {', '.join(missing)}")
        a_tow = _real("tower_approach_k", tower_approach_k, non_negative=True)
        rng = _real("tower_range_k", tower_range_k, positive=True)
        coc = _real("cycles_of_concentration", cycles_of_concentration)
        if coc <= 1.0:
            raise ValueError(f"cycles_of_concentration must be above 1, got {coc}")
        drift = _real("drift_fraction", drift_fraction, non_negative=True)
        evf = _real("evaporation_fraction", evaporation_fraction, non_negative=True)
        if drift >= 1.0 or evf > 1.0:
            raise ValueError("drift_fraction must be below 1 and evaporation_fraction at most 1")

    te = t_sup - a_evap + KELVIN
    te_r = t_sup_r - a_evap + KELVIN
    tc_r = t_cnd_r + a_cond + KELVIN
    if tc_r <= te_r:
        raise ValueError("rated condensing temperature must be above the rated evaporating one")
    carnot_r = te_r / (tc_r - te_r)
    if t_min + a_cond + KELVIN <= te:
        raise ValueError(
            "min_condenser_entering_c + condensing_approach_k must be above the evaporating "
            f"temperature ({te - KELVIN:.3f} degC): the lift model has no meaning at zero lift"
        )

    q = it * hf
    warnings: list[str] = []
    hours = chiller_kwh = aux_kwh = 0.0
    free_h = part_h = 0.0
    evap_kg = drift_kg = blow_kg = 0.0
    peak_mech = 0.0
    hottest_cond = -math.inf
    clamped = False
    for db, wb, h in rec:
        hours += h
        t_fluid = max(wb + a_tow if water else db, t_min)
        if econ:
            t_fc = (wb + a_tow if water else db) + a_econ
            f = min(max((t_ret - t_fc) / (t_ret - t_sup), 0.0), 1.0)
        else:
            f = 0.0
        if f >= 1.0:
            free_h += h
        elif f > 0.0:
            part_h += h
        mech = (1.0 - f) * q
        tc = t_fluid + a_cond + KELVIN
        cop = cop_r * (te / (tc - te)) / carnot_r
        w = mech / cop
        chiller_kwh += w * h
        aux_kwh += aux * q * h
        peak_mech = max(peak_mech, mech)
        hottest_cond = max(hottest_cond, t_fluid)
        if water:
            q_rej = q + w
            t_tw = wb + a_tow
            lo, hi = NIST_WATER_HFG[0][0], NIST_WATER_HFG[-1][0]
            if not lo <= t_tw <= hi:
                clamped = True
                t_tw = min(max(t_tw, lo), hi)
            e = evf * q_rej * 3600.0 * h / latent_heat_kj_per_kg(t_tw)
            d = drift * q_rej * 3600.0 * h / (CP_WATER_30C_KJ_PER_KG_K * rng)
            b = e / (coc - 1.0) - d
            if b < 0.0:
                warnings.append("drift exceeds the blowdown the cycles need in some hours; "
                                "blowdown set to zero there")
                b = 0.0
            evap_kg += e
            drift_kg += d
            blow_kg += b

    if not any(abs(hours - y) < 1e-6 for y in FULL_YEAR_HOURS):
        warnings.append(f"weather covers {hours:g} h, not a full year (8760 or 8784 h): "
                        "totals are for the hours given")
    if clamped:
        warnings.append("tower water temperature outside 10 to 40 degC in some hours: "
                        "latent heat taken at the nearest tabulated row")
    warnings.append("chiller part-load efficiency and capacity derating with ambient are not "
                    "established: the COP follows lift only")

    it_kwh = it * hours
    cooling_kwh = chiller_kwh + aux_kwh
    makeup_kg = evap_kg + drift_kg + blow_kg
    water_m3 = makeup_kg / RHO_WATER_20C_KG_PER_M3
    return {
        "plant": plant,
        "hours": hours,
        "cooling_load_kw": q,
        "it_energy_mwh": it_kwh / 1000.0,
        "chiller_energy_mwh": chiller_kwh / 1000.0,
        "auxiliary_energy_mwh": aux_kwh / 1000.0,
        "cooling_energy_mwh": cooling_kwh / 1000.0,
        "partial_pue_cooling": (it_kwh + cooling_kwh) / it_kwh,
        "free_cooling_hours": free_h,
        "partial_free_cooling_hours": part_h,
        "evaporation_m3": evap_kg / RHO_WATER_20C_KG_PER_M3,
        "drift_m3": drift_kg / RHO_WATER_20C_KG_PER_M3,
        "blowdown_m3": blow_kg / RHO_WATER_20C_KG_PER_M3,
        "water_m3": water_m3,
        "wue_l_per_kwh": water_m3 * 1000.0 / it_kwh,
        "peak_mechanical_load_kw": peak_mech,
        "peak_condenser_entering_c": hottest_cond,
        "installed_mechanical_capacity_kw": cap,
        "capacity_margin_kw": cap - peak_mech,
        "capacity_ok": cap >= peak_mech,
        "ashrae_90_4_comparison": "not established: mechanical load component limits are "
                                  "not built in; compare with ASHRAE 90.4 by climate zone",
        "warnings": list(dict.fromkeys(warnings)),
        "method_references": list(REFERENCES),
    }
