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
  this module holds no manufacturer curve.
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
water property is supplied by the caller with its source. Chiller capacity
derating at high ambient, humidification water, adiabatic assist on dry
coolers and compliance with the ASHRAE 90.4 mechanical load component are not
established by this screen.

``cooling_plant_annual_energy`` is shaped for the Deckhand tool
``cooling_plant_annual_energy``: plain numbers and lists of dicts in, a
JSON-ready dict out.
"""

from __future__ import annotations

import math
from collections.abc import Mapping, Sequence

__all__ = [
    "PLANTS",
    "bin_hourly_weather",
    "compare_cooling_plants",
    "cooling_plant_annual_energy",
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
    try:
        v = float(value)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{name} must be a number, got {value!r}") from exc
    if not math.isfinite(v):
        raise ValueError(f"{name} must be finite, got {value!r}")
    if positive and v <= 0.0:
        raise ValueError(f"{name} must be > 0, got {v}")
    if nonneg and v < 0.0:
        raise ValueError(f"{name} must be >= 0, got {v}")
    return v


def _check_bins(
    weather_bins: Sequence[Mapping[str, float]],
) -> list[tuple[float, float, float]]:
    if not weather_bins:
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
    return out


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
    if plant not in PLANTS:
        raise ValueError(f"plant must be one of {PLANTS}, got {plant!r}")
    bins = _check_bins(weather_bins)
    q = _finite("it_load_kw", it_load_kw, positive=True)
    chws = _finite("chw_supply_c", chw_supply_c)
    chwr = _finite("chw_return_c", chw_return_c)
    if chwr <= chws:
        raise ValueError(f"chw_return_c ({chwr}) must exceed chw_supply_c ({chws})")
    evap_app = _finite("evaporator_approach_k", evaporator_approach_k, nonneg=True)
    air_app = _finite(
        "air_cooled_condenser_approach_k", air_cooled_condenser_approach_k, nonneg=True
    )
    water_app = _finite(
        "water_cooled_condenser_approach_k",
        water_cooled_condenser_approach_k,
        nonneg=True,
    )
    tower_app = _finite("tower_approach_k", tower_approach_k, nonneg=True)
    cw_range = _finite(
        "condenser_water_range_k", condenser_water_range_k, positive=True
    )
    econ_app = _finite("economizer_approach_k", economizer_approach_k, nonneg=True)
    min_lift = _finite("minimum_lift_k", minimum_lift_k, positive=True)
    eta = _finite("carnot_efficiency", carnot_efficiency, positive=True)
    if eta > 1.0:
        raise ValueError(f"carnot_efficiency must be in (0, 1], got {eta}")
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

    water_cooled = plant.startswith("water_cooled")
    economizer = plant.endswith("economizer")
    t_evap = chws - evap_app
    t_evap_k = t_evap + KELVIN_OFFSET
    if t_evap_k <= 0.0:
        raise ValueError("chw_supply_c - evaporator_approach_k is below absolute zero")

    comp_kwh = aux_kwh = 0.0
    evap_kg = drift_kg = blow_kg = 0.0
    full_h = partial_h = total_h = 0.0
    peak = None
    blowdown_clipped = False

    for hours, db, wb in bins:
        total_h += hours
        if water_cooled:
            t_cond = wb + tower_app + cw_range + water_app
            t_econ = wb + tower_app + econ_app
        else:
            t_cond = db + air_app
            t_econ = db + econ_app
        lift = max(t_cond - t_evap, min_lift)
        cop = eta * t_evap_k / lift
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
        w = (1.0 - f) * q / cop
        q_rej = q + w
        p_aux = pump * q + rej * q_rej
        comp_kwh += w * hours
        aux_kwh += p_aux * hours
        if water_cooled:
            e = q_rej * SECONDS_PER_HOUR / h_fg * hours
            d = drift * q_rej * SECONDS_PER_HOUR / (cp * cw_range) * hours
            b = e / (coc - 1.0) - d
            if b < 0.0:
                blowdown_clipped = True
                b = 0.0
            evap_kg += e
            drift_kg += d
            blow_kg += b
        power = w + p_aux
        if hours > 0.0 and (peak is None or power > peak["cooling_power_kw"]):
            peak = {
                "dry_bulb_c": db,
                "wet_bulb_c": wb,
                "cop": cop,
                "economizer_fraction": f,
                "cooling_power_kw": power,
            }

    it_kwh = q * total_h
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
    margin = cap - q
    if margin < 0.0:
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

    return {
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
            "required_kw": q,
            "margin_kw": margin,
            "passes": margin >= 0.0,
            "criterion": "installed chiller capacity >= IT heat load (no ambient derating)",
        },
        "warnings": warnings,
        "method_references": list(METHOD_REFERENCES),
        "not_established": list(NOT_ESTABLISHED),
    }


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

    Bin ``k`` spans ``[k w, (k + 1) w)``. It is reported at the mean dry bulb
    and the mean coincident wet bulb of its records, so the bin keeps wet bulb
    <= dry bulb (the bin mid-point would not, for humid records near the top
    of a bin). Each record counts as one hour. Use this on hourly dry-bulb and wet-bulb series
    from a public weather file (for example a TMY file).
    """
    w = _finite("bin_width_k", bin_width_k, positive=True)
    if len(dry_bulb_c) != len(wet_bulb_c):
        raise ValueError("dry_bulb_c and wet_bulb_c must have the same length")
    groups: dict[int, list[tuple[float, float]]] = {}
    for i, (db, wb) in enumerate(zip(dry_bulb_c, wet_bulb_c)):
        db = _finite(f"dry_bulb_c[{i}]", db)
        wb = _finite(f"wet_bulb_c[{i}]", wb)
        if wb > db:
            raise ValueError(f"wet_bulb_c[{i}] ({wb}) exceeds dry_bulb_c[{i}] ({db})")
        # Decimal bin edges such as 18.2 / 0.1 can land one ulp below an integer.
        quotient = db / w
        nearest = round(quotient)
        if abs(quotient - nearest) <= 2 * math.ulp(quotient):
            quotient = nearest
        groups.setdefault(math.floor(quotient), []).append((db, wb))
    return [
        {
            "hours": float(len(recs)),
            "dry_bulb_c": sum(db for db, _ in recs) / len(recs),
            "wet_bulb_c": sum(wb for _, wb in recs) / len(recs),
        }
        for _, recs in sorted(groups.items())
    ]
