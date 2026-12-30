"""Annual energy and water of a data-center cooling plant: air vs water vs economizer.

Screening method for issue #8045 (part of the data-center mechanical screens,
#8042). It compares four plant types over a year of weather given as bin hours
(hours at a coincident dry-bulb and wet-bulb temperature):

``air_cooled``
    Air-cooled chillers. Condensing temperature = dry bulb + air-cooled condenser
    approach.
``air_cooled_economizer``
    Air-cooled chillers with a dry cooler in series ahead of the chiller.
    Economizer fluid temperature = dry bulb + economizer approach.
``water_cooled``
    Water-cooled chillers with open cooling towers. Condenser water supply =
    wet bulb + tower approach; condensing temperature = condenser water supply
    + condenser water range + water-cooled condenser approach.
``water_cooled_economizer``
    Water-cooled chillers with a water-side economizer (plate heat exchanger on
    the tower water) in series. Economizer chilled-water temperature = wet bulb
    + tower approach + economizer approach.

Relations, per bin (temperatures in degC, absolute in K, power in kW):

* Evaporating temperature ``T_e = chw_supply - evaporator_approach``.
* Lift ``L = max(T_cond - T_e, minimum_lift)``; the floor stands for the head
  pressure control that keeps a chiller above its minimum lift.
* Chiller COP ``= carnot_efficiency * (T_e + 273.15) / L`` (reversed-Carnot
  COP times a second-law efficiency). The second-law efficiency is an input;
  this is the default model for cooling_plant_annual_energy.
* Alternatively, cooling_plant_annual_energy_eir uses public EnergyPlus
  capacity and electric input ratio (EIR) curves. See its operating limits
  below. Both models use the same economizer, auxiliary and tower balances.
* Economizer share of the load, for a series economizer on the return water,
  ``f = clamp((chw_return - T_econ) / (chw_return - chw_supply), 0, 1)``;
  ``f = 1`` is full free cooling (compressors off), ``0 < f < 1`` partial.
* Compressor power ``W = (1 - f) Q / COP`` with ``Q`` the IT load (all IT power
  becomes heat to the cooling plant).
* Heat rejected ``Q_rej = Q + W``; auxiliary power ``chw_pump_kw_per_kw * Q +
  heat_rejection_kw_per_kw * Q_rej`` (chilled-water pumps, and condenser or
  tower fans with condenser-water pumps).
* Tower water (water-cooled plants only): evaporation ``E = Q_rej / h_fg``
  (assumes zero sensible heat transfer between air and water),
  circulating flow ``M = Q_rej / (c_p * range)``, drift
  ``D = drift_fraction * M``, blowdown ``B = E / (C - 1) - D`` (cycles of
  concentration ``C``), make-up ``E + D + B = E C / (C - 1)``.

Metrics:

* Partial PUE for cooling ``(E_IT + E_cooling) / E_IT``; the partial PUE
  concept is from The Green Grid; PUE is defined in ISO/IEC 30134-2.
* WUE ``= site water [L] / IT energy [kWh]``, the definition of The Green Grid
  White Paper 35 and ISO/IEC 30134-9. Only tower make-up water is counted.

There are no default inputs: every approach, efficiency, auxiliary ratio and
water property for the lift model is supplied by the caller with its source.
Site-specific capacity derating, humidification water, adiabatic assist on dry
coolers and compliance with the ASHRAE 90.4 mechanical load component are not
established by this screen.

``cooling_plant_annual_energy`` is shaped for the Deckhand tool
``cooling_plant_annual_energy``: plain numbers and lists of dicts in, a
JSON-ready dict out.
"""

from __future__ import annotations

import math
from collections.abc import Mapping, Sequence
from typing import NamedTuple

from digitalmodel.common import validate
from digitalmodel.power.datacenter._chiller_eir import AIR, WATER

__all__ = [
    "PLANTS",
    "bin_hourly_weather",
    "compare_cooling_plants",
    "cooling_plant_annual_energy",
    "cooling_plant_annual_energy_eir",
]

PLANTS = (
    "air_cooled",
    "air_cooled_economizer",
    "water_cooled",
    "water_cooled_economizer",
)

KELVIN_OFFSET = 273.15
SECONDS_PER_HOUR = 3600.0
HOURS_PER_YEAR = 8760.0
HOURS_PER_LEAP_YEAR = 8784.0

METHOD_REFERENCES = (
    "Chiller COP: reversed-Carnot COP times a second-law efficiency supplied "
    "as an input (thermodynamics closed form, no manufacturer curve).",
    "Cooling tower make-up: evaporation + drift + blowdown mass balance with "
    "cycles of concentration, B = E/(C-1) - D.",
    "Partial PUE (cooling): The Green Grid partial PUE; PUE per ISO/IEC 30134-2.",
    "WUE: The Green Grid White Paper 35; ISO/IEC 30134-9 (site water / IT energy).",
)

NOT_ESTABLISHED = (
    "ASHRAE 90.4 mechanical load component compliance: the limit values are "
    "not held in this repository.",
    "Chiller capacity derating at high ambient: no manufacturer data supplied.",
    "Humidification, adiabatic assist and other site water uses: not modelled.",
)


def _finite(
    name: str, value: float, *, positive: bool = False, nonneg: bool = False
) -> float:
    """Validate a finite real scalar with the requested lower bound."""
    try:
        if positive:
            return validate.positive(name, value)
        if nonneg:
            return validate.non_negative(name, value)
        return validate.finite(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from None


def _check_bins(
    weather_bins: Sequence[Mapping[str, float]],
) -> tuple[list[tuple[float, float, float]], float]:
    if (
        not isinstance(weather_bins, Sequence)
        or isinstance(weather_bins, (str, bytes))
        or not weather_bins
    ):
        raise ValueError("weather_bins must hold at least one bin")
    out = []
    for i, b in enumerate(weather_bins):
        try:
            h, db, wb = b["hours"], b["dry_bulb_c"], b["wet_bulb_c"]
        except (KeyError, TypeError) as exc:
            raise ValueError(
                f"weather_bins[{i}] needs hours, dry_bulb_c and wet_bulb_c"
            ) from exc
        h = _finite(f"weather_bins[{i}].hours", h, nonneg=True)
        db = _finite(f"weather_bins[{i}].dry_bulb_c", db)
        wb = _finite(f"weather_bins[{i}].wet_bulb_c", wb)
        if wb <= -KELVIN_OFFSET or db <= -KELVIN_OFFSET:
            raise ValueError(
                f"wet_bulb_c and dry_bulb_c at index {i} must exceed absolute zero"
            )
        if wb > db:
            raise ValueError(
                f"weather_bins[{i}].wet_bulb_c ({wb}) exceeds dry_bulb_c ({db})"
            )
        out.append((h, db, wb))
    total = sum(h for h, _, _ in out)
    if total <= 0.0 or total > HOURS_PER_LEAP_YEAR:
        raise ValueError(
            f"weather_bins hours must total more than 0 and at most {HOURS_PER_LEAP_YEAR:g}, got {total:g}"
        )
    return out, total


class _LiftModel(NamedTuple):
    evaporator_approach: float
    air_approach: float
    water_approach: float
    minimum_lift: float
    efficiency: float


def cooling_plant_annual_energy(
    weather_bins: Sequence[Mapping[str, float]],
    it_load_kw: float,
    plant: str,
    chw_supply_c: float,
    chw_return_c: float,
    evaporator_approach_k: float,
    air_cooled_condenser_approach_k: float,
    water_cooled_condenser_approach_k: float,
    tower_approach_k: float,
    condenser_water_range_k: float,
    economizer_approach_k: float,
    minimum_lift_k: float,
    carnot_efficiency: float,
    chw_pump_kw_per_kw: float,
    heat_rejection_kw_per_kw: float,
    installed_cooling_capacity_kw: float,
    cycles_of_concentration: float,
    drift_fraction: float,
    latent_heat_kj_per_kg: float,
    water_specific_heat_kj_per_kgk: float,
    water_density_kg_per_m3: float,
) -> dict:
    """Annual cooling energy, partial PUE, tower water and WUE of one plant type.

    ``weather_bins`` is a list of ``{"hours", "dry_bulb_c", "wet_bulb_c"}``.
    The IT load is constant over the year. See the module docstring for the
    relations, units and what is not established.
    """
    evap_app = _finite("evaporator_approach_k", evaporator_approach_k, nonneg=True)
    air_app = _finite(
        "air_cooled_condenser_approach_k", air_cooled_condenser_approach_k, nonneg=True
    )
    water_app = _finite(
        "water_cooled_condenser_approach_k",
        water_cooled_condenser_approach_k,
        nonneg=True,
    )
    min_lift = _finite("minimum_lift_k", minimum_lift_k, positive=True)
    eta = _finite("carnot_efficiency", carnot_efficiency, positive=True)
    if eta > 1.0:
        raise ValueError(f"carnot_efficiency must be in (0, 1], got {eta}")
    return _annual(
        weather_bins,
        it_load_kw,
        plant,
        chw_supply_c,
        chw_return_c,
        tower_approach_k,
        condenser_water_range_k,
        economizer_approach_k,
        chw_pump_kw_per_kw,
        heat_rejection_kw_per_kw,
        installed_cooling_capacity_kw,
        cycles_of_concentration,
        drift_fraction,
        latent_heat_kj_per_kg,
        water_specific_heat_kj_per_kgk,
        water_density_kg_per_m3,
        _LiftModel(evap_app, air_app, water_app, min_lift, eta),
    )


def cooling_plant_annual_energy_eir(
    weather_bins: Sequence[Mapping[str, float]],
    it_load_kw: float,
    plant: str,
    chw_supply_c: float,
    chw_return_c: float,
    tower_approach_k: float,
    condenser_water_range_k: float,
    economizer_approach_k: float,
    chw_pump_kw_per_kw: float,
    heat_rejection_kw_per_kw: float,
    installed_cooling_capacity_kw: float,
    cycles_of_concentration: float,
    drift_fraction: float,
    latent_heat_kj_per_kg: float,
    water_specific_heat_kj_per_kgk: float,
    water_density_kg_per_m3: float,
) -> dict:
    """Annual screen using EnergyPlus v24.2.0 ElectricEIR test chillers.

    Use the same bins, plant names and SI inputs as cooling_plant_annual_energy.
    The installed kW scale the reference capacity. Compressor power is available
    kW times EIRFT times EIRFPLR divided by reference COP. The air curve uses
    chilled-water supply 4.44 to 10 degC and dry bulb 23.89 to 46.11 degC.
    The water curve uses supply 7.22 to 12.78 degC and wet bulb plus tower
    approach 12.78 to 26.67 degC. An operating bin outside either fit raises
    ValueError. Full free cooling needs no condenser fit and has no chiller COP.

    Capacity requires both installed kW >= IT load and sufficient available
    kW for each bin's mechanical demand. The smallest of these margins sets
    available_kw and required_kw. On shortage, energy and tower water
    cover the served load only, with unmet cooling reported separately in MWh.
    """
    return _annual(
        weather_bins,
        it_load_kw,
        plant,
        chw_supply_c,
        chw_return_c,
        tower_approach_k,
        condenser_water_range_k,
        economizer_approach_k,
        chw_pump_kw_per_kw,
        heat_rejection_kw_per_kw,
        installed_cooling_capacity_kw,
        cycles_of_concentration,
        drift_fraction,
        latent_heat_kj_per_kg,
        water_specific_heat_kj_per_kgk,
        water_density_kg_per_m3,
        None,
    )


def _annual(
    weather_bins: Sequence[Mapping[str, float]],
    it_load_kw: float,
    plant: str,
    chw_supply_c: float,
    chw_return_c: float,
    tower_approach_k: float,
    condenser_water_range_k: float,
    economizer_approach_k: float,
    chw_pump_kw_per_kw: float,
    heat_rejection_kw_per_kw: float,
    installed_cooling_capacity_kw: float,
    cycles_of_concentration: float,
    drift_fraction: float,
    latent_heat_kj_per_kg: float,
    water_specific_heat_kj_per_kgk: float,
    water_density_kg_per_m3: float,
    lift_model: _LiftModel | None,
) -> dict:
    """Evaluate a listed plant over nonnegative bin hours totalling (0, 8784].

    Inputs are finite reals. Return exceeds supply. Load, capacity, range,
    latent heat, specific heat and density are positive. Approaches and
    auxiliary ratios are nonnegative, cycles exceed one and drift is in [0, 1).
    A validated lift model selects the Carnot calculation, otherwise use EIR.
    """
    if not isinstance(plant, str) or plant not in PLANTS:
        raise ValueError(f"plant must be one of {PLANTS}, got {plant!r}")
    bins, total_h = _check_bins(weather_bins)
    q = _finite("it_load_kw", it_load_kw, positive=True)
    chws = _finite("chw_supply_c", chw_supply_c)
    chwr = _finite("chw_return_c", chw_return_c)
    if chwr <= chws:
        raise ValueError(f"chw_return_c ({chwr}) must exceed chw_supply_c ({chws})")
    tower_app = _finite("tower_approach_k", tower_approach_k, nonneg=True)
    cw_range = _finite(
        "condenser_water_range_k", condenser_water_range_k, positive=True
    )
    econ_app = _finite("economizer_approach_k", economizer_approach_k, nonneg=True)
    pump = _finite("chw_pump_kw_per_kw", chw_pump_kw_per_kw, nonneg=True)
    rej = _finite("heat_rejection_kw_per_kw", heat_rejection_kw_per_kw, nonneg=True)
    cap = _finite(
        "installed_cooling_capacity_kw", installed_cooling_capacity_kw, positive=True
    )
    coc = _finite("cycles_of_concentration", cycles_of_concentration, positive=True)
    if coc <= 1.0:
        raise ValueError(f"cycles_of_concentration must exceed 1, got {coc}")
    drift = _finite("drift_fraction", drift_fraction, nonneg=True)
    if drift >= 1.0:
        raise ValueError(f"drift_fraction must be below 1, got {drift}")
    h_fg = _finite("latent_heat_kj_per_kg", latent_heat_kj_per_kg, positive=True)
    cp = _finite(
        "water_specific_heat_kj_per_kgk", water_specific_heat_kj_per_kgk, positive=True
    )
    rho = _finite("water_density_kg_per_m3", water_density_kg_per_m3, positive=True)

    it_kwh = _finite("it_load_kw * total_hours", q * total_h, positive=True)
    water_cooled = plant.startswith("water_cooled")
    economizer = plant.endswith("economizer")
    curve = WATER if water_cooled else AIR
    if lift_model is None:
        curve.check_supply(chws)
    else:
        t_evap = chws - lift_model.evaporator_approach
        t_evap_k = t_evap + KELVIN_OFFSET
        if t_evap_k <= 0.0:
            raise ValueError(
                "chw_supply_c - evaporator_approach_k is below absolute zero"
            )

    heat_per_kg = _finite(
        "water_specific_heat_kj_per_kgk * condenser_water_range_k",
        cp * cw_range,
        positive=True,
    )
    margin = cap - q
    required, available = q, cap
    unmet_kwh = 0.0
    comp_kwh = aux_kwh = 0.0
    evap_kg = drift_kg = blow_kg = 0.0
    full_h = partial_h = 0.0
    peak = None
    blowdown_clipped = False

    for hours, db, wb in bins:
        if hours == 0:
            continue
        inlet = wb + tower_app if water_cooled else db
        t_econ = inlet + econ_app
        f = 0.0
        if economizer:
            # Decimal approaches and bin means can put an endpoint just inside.
            if t_econ <= chws + 1e-12:
                f = 1.0
            elif t_econ < chwr - 1e-12:
                f = (chwr - t_econ) / (chwr - chws)
        if f >= 1.0:
            full_h += hours
        elif f > 0.0:
            partial_h += hours
        demand = (1.0 - f) * q
        served = q
        if lift_model is not None:
            if water_cooled:
                t_cond = inlet + cw_range + lift_model.water_approach
            else:
                t_cond = inlet + lift_model.air_approach
            lift = max(t_cond - t_evap, lift_model.minimum_lift)
            cop = _finite(
                "chiller COP", lift_model.efficiency * t_evap_k / lift, positive=True
            )
            w = demand / cop
        elif demand > 0:
            capacity = curve.available_kw(chws, inlet, cap)
            w = curve.power_kw(chws, inlet, capacity, demand)
            _finite("chiller power", w, positive=True)
            cop = min(demand, capacity) / w
            if capacity - demand < margin:
                margin = capacity - demand
                required, available = demand, capacity
            if demand > capacity:
                served = f * q + capacity
                unmet_kwh += (demand - capacity) * hours
        else:
            cop, w = None, 0.0
        q_rej = served + w
        p_aux = pump * served + rej * q_rej
        comp_kwh += w * hours
        aux_kwh += p_aux * hours
        if water_cooled:
            e = q_rej * SECONDS_PER_HOUR / h_fg * hours
            d = drift * q_rej * SECONDS_PER_HOUR / heat_per_kg * hours
            b = e / (coc - 1.0) - d
            if b < 0.0:
                blowdown_clipped = True
                b = 0.0
            evap_kg += e
            drift_kg += d
            blow_kg += b
        power = _finite("cooling_power_kw", w + p_aux)
        if peak is None or power > peak["cooling_power_kw"]:
            peak = {
                "dry_bulb_c": db,
                "wet_bulb_c": wb,
                "cop": cop,
                "economizer_fraction": f,
                "cooling_power_kw": power,
            }

    cool_kwh = comp_kwh + aux_kwh
    water_m3 = (evap_kg + drift_kg + blow_kg) / rho

    warnings = []
    if (
        abs(total_h - HOURS_PER_YEAR) > 1e-9
        and abs(total_h - HOURS_PER_LEAP_YEAR) > 1e-9
    ):
        warnings.append(
            f"weather bins cover {total_h:g} h, not a full year of 8760 h: annual "
            "totals are for the hours given"
        )
    if cap < q:
        warnings.append(
            f"installed cooling capacity {cap:g} kW is below the IT load {q:g} kW"
        )
    if blowdown_clipped:
        warnings.append(
            "drift exceeds E/(C-1) in some bins: blowdown set to zero, make-up is "
            "evaporation plus drift there"
        )
    if water_cooled:
        warnings.append(
            "evaporation assumes zero sensible heat transfer. Heat gained from "
            "hot air can increase evaporation above this estimate."
        )

    references = list(METHOD_REFERENCES)
    gaps = list(NOT_ESTABLISHED)
    criterion = "installed chiller capacity >= IT heat load (no ambient derating)"
    extra = {}
    if lift_model is None:
        references[0] = (
            f"EnergyPlus v24.2.0 StandardRatings.unit.cc {curve.case}, "
            "StandardRatings.cc CalcChillerIPLV ElectricEIR power equation."
        )
        gaps[1] = (
            "Applicability to site equipment is not established without site curves."
        )
        criterion = "installed >= IT load and available >= mechanical load in every occupied bin"
        warnings.append(
            "Assumed reference capacity scaling, no overload and ideal cycling "
            f"below {curve.min_unloading:g} part load. Screening result. "
            "Verify with a qualified engineer before use."
        )
        if unmet_kwh > 0:
            warnings.append(
                "Insufficient capacity. Energy and water exclude unmet cooling."
            )
        extra["unmet_cooling_mwh"] = unmet_kwh / 1000.0

    result = {
        **extra,
        "plant": plant,
        "total_hours": total_h,
        "annual_it_energy_mwh": it_kwh / 1000.0,
        "annual_cooling_energy_mwh": cool_kwh / 1000.0,
        "compressor_energy_mwh": comp_kwh / 1000.0,
        "auxiliary_energy_mwh": aux_kwh / 1000.0,
        "partial_pue_cooling": (it_kwh + cool_kwh) / it_kwh,
        "annual_water_m3": water_m3,
        "evaporation_m3": evap_kg / rho,
        "drift_m3": drift_kg / rho,
        "blowdown_m3": blow_kg / rho,
        "wue_l_per_kwh": water_m3 * 1000.0 / it_kwh,
        "full_free_cooling_hours": full_h,
        "partial_free_cooling_hours": partial_h,
        "peak": peak,
        "capacity_check": {
            "installed_kw": cap,
            **({"available_kw": available} if lift_model is None else {}),
            "required_kw": required,
            "margin_kw": margin,
            "passes": margin >= 0.0,
            "criterion": criterion,
        },
        "warnings": warnings,
        "method_references": references,
        "not_established": gaps,
    }
    for name, value in result.items():
        if isinstance(value, float) and not math.isfinite(value):
            raise ValueError(f"inputs outside numerical range for {name}")
    return result


def compare_cooling_plants(
    weather_bins: Sequence[Mapping[str, float]], **inputs
) -> dict:
    """Run :func:`cooling_plant_annual_energy` for every plant in :data:`PLANTS`."""
    if "plant" in inputs:
        raise ValueError("compare_cooling_plants runs every plant; do not pass plant")
    return {
        p: cooling_plant_annual_energy(weather_bins=weather_bins, plant=p, **inputs)
        for p in PLANTS
    }


def bin_hourly_weather(
    dry_bulb_c: Sequence[float], wet_bulb_c: Sequence[float], bin_width_k: float
) -> list[dict]:
    """Group hourly records into dry-bulb bins with mean dry and wet bulbs.

    Supply 1 to 8784 paired finite temperatures above absolute zero, with
    wet bulb at most dry bulb, and a finite positive bin width in K.
    Bin ``k`` spans ``[k w, (k + 1) w)``. It is reported at the mean dry bulb
    and the mean coincident wet bulb of its records, so the bin keeps wet bulb
    <= dry bulb (the bin mid-point would not, for humid records near the top
    of a bin). Each record counts as one hour. Use this on hourly dry-bulb and wet-bulb series
    from a public weather file (for example a TMY file).
    """
    w = _finite("bin_width_k", bin_width_k, positive=True)
    dry = validate.finite_values("dry_bulb_c", dry_bulb_c)
    wet = validate.finite_values("wet_bulb_c", wet_bulb_c)
    for name, series in (("dry_bulb_c", dry), ("wet_bulb_c", wet)):
        if series.ndim != 1 or not series.size:
            raise ValueError(f"{name} must be a nonempty one-dimensional sequence")
    if len(dry) > HOURS_PER_LEAP_YEAR:
        raise ValueError("dry_bulb_c exceeds 8784 hourly records")
    if len(dry) != len(wet):
        raise ValueError("dry_bulb_c and wet_bulb_c must have the same length")
    groups: dict[int, list[tuple[float, float]]] = {}
    for i, (db, wb) in enumerate(zip(dry.tolist(), wet.tolist())):
        if wb <= -KELVIN_OFFSET or db <= -KELVIN_OFFSET:
            raise ValueError(
                f"wet_bulb_c and dry_bulb_c at index {i} must exceed absolute zero"
            )
        if wb > db:
            raise ValueError(f"wet_bulb_c[{i}] ({wb}) exceeds dry_bulb_c[{i}] ({db})")
        # Decimal bin edges such as 18.2 / 0.1 can land one ulp below an integer.
        quotient = _finite("dry_bulb_c / bin_width_k", db / w)
        nearest = round(quotient)
        if abs(quotient - nearest) <= 2 * math.ulp(quotient):
            quotient = nearest
        groups.setdefault(math.floor(quotient), []).append((db, wb))
    return [
        {
            "hours": float(len(recs)),
            "dry_bulb_c": _finite(
                "dry_bulb_c mean", sum(db for db, _ in recs) / len(recs)
            ),
            "wet_bulb_c": _finite(
                "wet_bulb_c mean", sum(wb for _, wb in recs) / len(recs)
            ),
        }
        for _, recs in sorted(groups.items())
    ]
