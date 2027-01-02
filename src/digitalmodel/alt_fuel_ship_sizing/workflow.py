# ABOUTME: Routed workflow (basename alt_fuel_ship_sizing) composing LH2
# ABOUTME: fuel-chain sizing, wind-assist, trade study and ITC 69 tonnage.
"""Durable workflow: alternative-fuel (LH2) ship-design sizing toolkit.

Concept-design screening only. Composes four calculators:

1. LH2 fuel-chain sizing (tank volume from endurance + powering + fuel-cell
   efficiency chain; boil-off from tank heat leak; net/gross volumes),
2. wind-assist integration (user thrust matrix over a route wind rose),
3. endurance / fuel-cost trade study (speed x wind-assist sweep), and
4. ITC 69 gross/net tonnage estimate.

Shaft-power demand is an input (bare-hull resistance/propulsion, weight
groups and stability are separate lanes and feed this workflow, they are
not reimplemented here).

Config schema (YAML basename ``alt_fuel_ship_sizing``)::

    basename: alt_fuel_ship_sizing
    alt_fuel_ship_sizing:
      route:
        distance_nm: 4000.0            # single sea passage ...
        service_speed_kn: 12.0
        # legs:                        # ... or an ordered voyage profile
        #   - {type: sea, distance_nm: 2000.0, speed_kn: 12.0}
        #   - {type: port, dwell_h: 240.0}
        #   - {type: sea, distance_nm: 2000.0, speed_kn: 12.0}
      powering:
        shaft_power_kw: 5000.0        # at service speed, incl. margins (input lane)
        hotel_load_kw: 500.0
        # speed_power_curve: [{speed_kn: 10, shaft_power_kw: 3000}, ...]  # optional
        # power_speed_exponent: 3.0   # cube-law fallback exponent
      efficiency:
        fuel_cell_lhv: 0.50
        electric_drivetrain: 0.95
      fuel:                            # optional; defaults = published LH2 values
        margin_fraction: 0.10
        # preset: lh2                  # lh2 | nh3_refrigerated | methanol (cited)
        # density_kg_per_m3: 70.85     # explicit values override the preset
        # lhv_mj_per_kg: 119.96
        # heat_of_vaporization_kj_per_kg: 446.0
        # storage_temperature_k: 20.28
      tank:
        ullage_fraction: 0.08
        length_to_diameter: 5.0
        insulation_heat_flux_w_per_m2: 1.5   # or u_value_w_per_m2_k (+ ambient_temperature_k)
        bog_handling: consumed         # consumed | lost
      wind_assist:                     # optional
        enabled: true
        propulsive_efficiency: 0.70
        thrust_matrix:
          # ship_speed_mps: required for sail tables, omit for generic tables
          tws_mps: [4.0, 8.0, 12.0, 16.0]
          twa_deg: [0.0, 45.0, 90.0, 135.0, 180.0]
          thrust_kn:                   # rows = tws, columns = twa
            - [0.0, 5.0, 10.0, 8.0, 2.0]
            - ...
        wind_rose:
          - {tws_mps: 8.0, twa_deg: 60.0, probability: 0.25}
          - ...
      trade_study:                     # optional
        speeds_kn: [10.0, 12.0, 14.0]
        wind_assist: [false, true]
      tonnage:                         # optional; ITC 69 Annex I Regs 3-4
        total_enclosed_volume_m3: 60000.0
        cargo_volume_m3: 47000.0
        moulded_draught_m: 10.0
        moulded_depth_m: 15.0
        passengers_in_cabins_up_to_8_berths: 0
        passengers_other: 0
      economics:                       # optional
        fuel_price_per_kg: 6.0
      output_dir: results

Voyage profile semantics: when ``route.legs`` is given the design point is
sized over the ordered profile (port dwell accrues BOG against inventory
with zero burn, see :func:`~digitalmodel.alt_fuel_ship_sizing.lh2_fuel_chain.
size_fuel_chain_voyage`); ``route.distance_nm`` is then optional (the total
sea distance is derived from the legs). ``route.service_speed_kn`` remains
required (wind-assist design point and trade-study reference). Sea-leg power
is unassisted. Explicit leg power takes precedence. Otherwise the workflow
uses the speed-power curve or, without a curve, scales reference power by
the leg-to-service speed ratio raised to ``power_speed_exponent`` (default 3).
Wind savings use each leg's speed and power. ``wind_assist.enabled`` and
``trade_study.wind_assist`` take only booleans (text such as ``"false"`` is
refused). A speed-power curve may not give two powers at one speed. The trade study sweeps the
aggregate sea distance as a *single passage*, excluding port dwell.

Outputs (CSV, under ``output_dir``): ``<stem>_fuel_chain_summary.csv``;
``<stem>_voyage_legs.csv`` when a voyage profile is given (per-leg BOG
accounting); ``<stem>_wind_assist_bins.csv`` when wind-assist is enabled;
``<stem>_trade_study.csv`` when a trade study is requested (drops straight
into ``report_pack`` ``results.tables``); ``<stem>_tonnage.csv`` when
tonnage inputs are given. The enriched config carries the same results.
"""

from __future__ import annotations

import csv
import re
from dataclasses import asdict, replace
from pathlib import Path
from shutil import copy2, rmtree
from tempfile import mkdtemp
from typing import Any

import numpy as np

from digitalmodel.alt_fuel_ship_sizing.constants import METHANOL_NBP_K
from digitalmodel.alt_fuel_ship_sizing.lh2_fuel_chain import (
    FuelProperties,
    PortLeg,
    SeaLeg,
    TankParameters,
    VoyageLeg,
    electrical_power_kw,
    fuel_mass_flow_kg_per_h,
    fuel_preset,
    size_fuel_chain,
    size_fuel_chain_voyage,
)
from digitalmodel.alt_fuel_ship_sizing.tonnage import tonnage
from digitalmodel.alt_fuel_ship_sizing.trade_study import (
    TradeStudyInputs,
    WindAssistInputs,
    run_trade_study,
    shaft_power_at_speed,
)
from digitalmodel.alt_fuel_ship_sizing.wind_assist import (
    ThrustMatrix,
    WindRoseBin,
    wind_assist_saving,
)
from digitalmodel.common.validate import finite

REPO_ROOT = Path(__file__).resolve().parents[3]
_LABEL = "alt_fuel_ship_sizing"
_YAML_SCIENTIFIC = re.compile(
    r"[+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)[eE][+-]?[0-9]+"
)


def router(cfg: dict) -> dict:
    settings = cfg.get(_LABEL) or {}
    if not isinstance(settings, dict) or not settings:
        raise ValueError(f"{_LABEL} mapping is required")

    route = _mapping(settings, "route")
    speed_kn = _positive(route, "service_speed_kn", "route.service_speed_kn")
    legs = _voyage_legs(route)
    if legs is None:
        distance_nm = _positive(route, "distance_nm", "route.distance_nm")
    else:
        distance_nm = sum(
            leg.distance_nm for leg in legs if isinstance(leg, SeaLeg)
        )

    powering = _mapping(settings, "powering")
    shaft_power_kw = _positive(powering, "shaft_power_kw", "powering.shaft_power_kw")
    hotel_load_kw = _non_negative(powering, "hotel_load_kw", "powering.hotel_load_kw")

    efficiency = _mapping(settings, "efficiency")
    eta_fc = _positive(efficiency, "fuel_cell_lhv", "efficiency.fuel_cell_lhv")
    eta_el = _positive(
        efficiency, "electric_drivetrain", "efficiency.electric_drivetrain"
    )

    fuel_settings = _optional_mapping(settings, "fuel")
    fuel = _fuel_properties(fuel_settings)
    margin = _number("margin_fraction", fuel_settings.get("margin_fraction", 0.10))

    tank = _tank_parameters(_mapping(settings, "tank"))

    wind_settings = settings.get("wind_assist")
    if wind_settings is None:
        wind_settings = {}
    if not isinstance(wind_settings, dict):
        raise ValueError(f"{_LABEL} wind_assist must be a mapping")
    wind_enabled = (
        _flag(wind_settings["enabled"], "wind_assist.enabled")
        if "enabled" in wind_settings else bool(wind_settings)
    )
    wind_inputs = _wind_inputs(wind_settings) if wind_enabled else None

    economics = _optional_mapping(settings, "economics")
    fuel_price = (
        _non_negative(economics, "fuel_price_per_kg", "economics.fuel_price_per_kg")
        if economics.get("fuel_price_per_kg") is not None else None
    )

    inputs = TradeStudyInputs(
        distance_nm=distance_nm,
        reference_speed_kn=speed_kn,
        reference_shaft_power_kw=shaft_power_kw,
        hotel_load_kw=hotel_load_kw,
        eta_electric_drivetrain=eta_el,
        eta_fuel_cell_lhv=eta_fc,
        tank=tank,
        fuel=fuel,
        fuel_margin_fraction=margin,
        power_speed_exponent=_number(
            "power_speed_exponent", powering.get("power_speed_exponent", 3.0)
        ),
        speed_power_curve=_speed_power_curve(powering),
        wind=wind_inputs,
        fuel_price_per_kg=fuel_price,
    )
    if inputs.speed_power_curve is not None:
        # Check the whole curve (domain, conflicting powers) even when no
        # leg or trade-study speed uses it.
        shaft_power_at_speed(inputs, inputs.speed_power_curve[0][0])

    # --- design point: wind assist first, then the fuel chain -------------
    wind_result = None
    effective_shaft_power = shaft_power_kw
    if wind_inputs is not None:
        wind_result = wind_assist_saving(
            wind_inputs.matrix,
            wind_inputs.wind_rose,
            ship_speed_kn=speed_kn,
            required_shaft_power_kw=shaft_power_kw,
            propulsive_efficiency=wind_inputs.propulsive_efficiency,
        )
        effective_shaft_power = wind_result.effective_shaft_power_kw

    voyage = None
    if legs is not None:
        voyage = size_fuel_chain_voyage(
            legs=[_powered_leg(leg, inputs) for leg in legs],
            shaft_power_kw=effective_shaft_power,
            hotel_load_kw=hotel_load_kw,
            eta_electric_drivetrain=eta_el,
            eta_fuel_cell_lhv=eta_fc,
            tank=tank,
            fuel=fuel,
            fuel_margin_fraction=margin,
        )
        sized = voyage
        endurance = voyage.sea_hours
        p_elec = electrical_power_kw(
            effective_shaft_power, hotel_load_kw, eta_el
        )
        fuel_lhv_power = p_elec / eta_fc
        mdot = fuel_mass_flow_kg_per_h(p_elec, eta_fc, fuel.lhv_mj_per_kg)
    else:
        chain = size_fuel_chain(
            distance_nm=distance_nm,
            speed_kn=speed_kn,
            shaft_power_kw=effective_shaft_power,
            hotel_load_kw=hotel_load_kw,
            eta_electric_drivetrain=eta_el,
            eta_fuel_cell_lhv=eta_fc,
            tank=tank,
            fuel=fuel,
            fuel_margin_fraction=margin,
        )
        sized = chain
        endurance = chain.endurance_hours
        p_elec = chain.electrical_power_kw
        fuel_lhv_power = chain.fuel_lhv_power_kw
        mdot = chain.fuel_mass_flow_kg_per_h

    summary: dict[str, Any] = {
        "distance_nm": distance_nm,
        "service_speed_kn": speed_kn,
        "shaft_power_kw": shaft_power_kw,
        "wind_assist_enabled": wind_inputs is not None,
        "wind_power_saving_kw": (
            wind_result.expected_power_saving_kw if wind_result else 0.0
        ),
        "wind_saving_fraction": wind_result.saving_fraction if wind_result else 0.0,
        "effective_shaft_power_kw": effective_shaft_power,
        "endurance_hours": endurance,
        "electrical_power_kw": p_elec,
        "fuel_lhv_power_kw": fuel_lhv_power,
        "fuel_mass_flow_kg_per_h": mdot,
        "voyage_fuel_kg": sized.voyage_fuel_kg,
        "bog_lost_kg": sized.bog_lost_kg,
        "required_fuel_mass_kg": sized.required_fuel_mass_kg,
        "net_tank_volume_m3": sized.net_tank_volume_m3,
        "gross_tank_volume_m3": sized.gross_tank_volume_m3,
        "tank_diameter_m": sized.tank.diameter_m,
        "tank_length_m": sized.tank.length_m,
        "tank_surface_area_m2": sized.tank.surface_area_m2,
        "tank_heat_leak_w": sized.boil_off.heat_leak_w,
        "bog_kg_per_day": sized.boil_off.bog_kg_per_day,
        "bog_rate_percent_per_day": sized.boil_off.bog_rate_percent_per_day,
        "bog_handling": sized.bog_handling,
        "bog_exceeds_consumption": sized.bog_exceeds_consumption,
    }
    if voyage is not None:
        summary["voyage_profile"] = True
        summary["total_voyage_hours"] = voyage.total_voyage_hours
        summary["port_dwell_h"] = voyage.port_dwell_h
    if fuel_price is not None:
        summary["fuel_cost"] = fuel_price * sized.required_fuel_mass_kg

    result: dict[str, Any] = {
        "method": "alt_fuel_lh2_concept_sizing",
        "posture": "concept-design screening (public math, uncalibrated)",
        "summary": summary,
        "warnings": list(sized.warnings),
    }

    tables = {"fuel_chain_summary": [summary]}

    if voyage is not None:
        leg_rows = [asdict(item) for item in voyage.legs]
        tables["voyage_legs"] = leg_rows
        result["voyage_legs"] = leg_rows

    if wind_result is not None:
        bin_rows = [asdict(item) for item in wind_result.bins]
        tables["wind_assist_bins"] = bin_rows
        result["wind_assist"] = {
            "expected_power_saving_kw": wind_result.expected_power_saving_kw,
            "saving_fraction": wind_result.saving_fraction,
            "effective_shaft_power_kw": wind_result.effective_shaft_power_kw,
            "bins": bin_rows,
        }

    trade_settings = _optional_mapping(settings, "trade_study")
    if trade_settings:
        rows = run_trade_study(
            inputs,
            speeds_kn=_float_list(
                trade_settings, "speeds_kn", "trade_study.speeds_kn"
            ),
            wind_assist_options=_bool_list(
                trade_settings, "wind_assist", "trade_study.wind_assist"
            ),
        )
        tables["trade_study"] = rows
        result["trade_study"] = rows

    tonnage_settings = _optional_mapping(settings, "tonnage")
    if tonnage_settings:
        ton = tonnage(
            total_enclosed_volume_m3=_positive(
                tonnage_settings,
                "total_enclosed_volume_m3",
                "tonnage.total_enclosed_volume_m3",
            ),
            cargo_volume_m3=_positive(
                tonnage_settings, "cargo_volume_m3", "tonnage.cargo_volume_m3"
            ),
            moulded_draught_m=_positive(
                tonnage_settings, "moulded_draught_m", "tonnage.moulded_draught_m"
            ),
            moulded_depth_m=_positive(
                tonnage_settings, "moulded_depth_m", "tonnage.moulded_depth_m"
            ),
            passengers_in_cabins_up_to_8_berths=tonnage_settings.get(
                "passengers_in_cabins_up_to_8_berths", 0
            ),
            passengers_other=tonnage_settings.get("passengers_other", 0),
        )
        ton_row = asdict(ton)
        tables["tonnage"] = [ton_row]
        result["tonnage"] = ton_row

    outputs = {}
    for name, rows in tables.items():
        path = _output_path(cfg, settings, f"{name}.csv")
        outputs[path] = rows
        result[f"{name}_csv"] = _display_path(path)
    _publish_csvs(outputs)
    cfg[_LABEL] = result
    return cfg


# --- input parsing ---------------------------------------------------------


def _mapping(settings: dict[str, Any], name: str) -> dict[str, Any]:
    value = settings.get(name)
    if not isinstance(value, dict) or not value:
        raise ValueError(f"{_LABEL} {name} mapping is required")
    return value


def _optional_mapping(settings: dict[str, Any], name: str) -> dict[str, Any]:
    """An optional section: absent or empty gives {}, anything else must be a mapping."""
    value = settings.get(name)
    if value is None:
        return {}
    if not isinstance(value, dict):
        raise ValueError(f"{_LABEL} {name} must be a mapping")
    return value


def _number(name: str, value: object) -> float:
    """Parse numeric YAML text (e.g. 5e-3) without coercing booleans to 0 or 1.

    PyYAML leaves scientific literals such as 4.75e3 as strings; only those
    are converted. Other text, such as "4750" or "nan", is refused.
    """
    if isinstance(value, str):
        if not _YAML_SCIENTIFIC.fullmatch(value):
            raise ValueError(f"{name} must be numeric, got {value!r}")
        value = float(value)
    return finite(name, value)


def _positive(source: dict[str, Any], name: str, label: str | None = None) -> float:
    label = label or name
    value = source.get(name)
    if value is None:
        raise ValueError(f"{_LABEL} {label} is required")
    value = _number(label, value)
    if value <= 0.0:
        raise ValueError(f"{_LABEL} {label} must be positive")
    return value


def _non_negative(
    source: dict[str, Any], name: str, label: str | None = None
) -> float:
    label = label or name
    value = source.get(name)
    if value is None:
        raise ValueError(f"{_LABEL} {label} is required")
    value = _number(label, value)
    if value < 0.0:
        raise ValueError(f"{_LABEL} {label} must be non-negative")
    return value


def _float_list(source: dict[str, Any], name: str, label: str) -> list[float]:
    value = source.get(name)
    if not isinstance(value, list) or not value:
        raise ValueError(f"{_LABEL} {label} must be a non-empty list")
    return [_number(label, v) for v in value]


def _bool_list(source: dict[str, Any], name: str, label: str) -> list[bool]:
    value = source.get(name)
    if not isinstance(value, list) or not value:
        raise ValueError(f"{_LABEL} {label} must be a non-empty list")
    return [_flag(v, f"{label}[{i}]") for i, v in enumerate(value)]


def _flag(value: object, label: str) -> bool:
    """Accept only a YAML/Python or NumPy boolean; text such as "false" is refused."""
    if not isinstance(value, (bool, np.bool_)):
        raise TypeError(f"{_LABEL} {label} must be true or false, got {value!r}")
    return bool(value)


def _powered_leg(leg: VoyageLeg, inputs: TradeStudyInputs) -> VoyageLeg:
    if isinstance(leg, PortLeg):
        return leg
    power = leg.shaft_power_kw
    if power is None:
        power = shaft_power_at_speed(inputs, leg.speed_kn)
    wind = inputs.wind
    if wind is not None and power > 0:
        power = wind_assist_saving(
            wind.matrix, wind.wind_rose, ship_speed_kn=leg.speed_kn,
            required_shaft_power_kw=power,
            propulsive_efficiency=wind.propulsive_efficiency,
        ).effective_shaft_power_kw
    return replace(leg, shaft_power_kw=power)


def _voyage_legs(route: dict[str, Any]) -> list[VoyageLeg] | None:
    raw = route.get("legs")
    if raw is None:
        return None
    if not isinstance(raw, list) or not raw:
        raise ValueError(f"{_LABEL} route.legs must be a non-empty list")
    legs: list[VoyageLeg] = []
    for i, item in enumerate(raw):
        if not isinstance(item, dict):
            raise ValueError(f"{_LABEL} route.legs[{i}] must be a mapping")
        leg_type = str(item.get("type", "")).lower()
        if leg_type == "sea":
            power = item.get("shaft_power_kw")
            legs.append(
                SeaLeg(
                    distance_nm=_positive(
                        item, "distance_nm", f"route.legs[{i}].distance_nm"
                    ),
                    speed_kn=_positive(item, "speed_kn", f"route.legs[{i}].speed_kn"),
                    shaft_power_kw=(
                        _number("shaft_power_kw", power) if power is not None else None
                    ),
                )
            )
        elif leg_type == "port":
            legs.append(
                PortLeg(
                    dwell_h=_positive(item, "dwell_h", f"route.legs[{i}].dwell_h")
                )
            )
        else:
            raise ValueError(
                f"{_LABEL} route.legs[{i}].type must be 'sea' or 'port'"
            )
    return legs


def _fuel_properties(fuel_settings: dict[str, Any]) -> FuelProperties:
    preset = fuel_settings.get("preset")
    defaults = fuel_preset(str(preset)) if preset is not None else FuelProperties()
    fields = (
        "density_kg_per_m3", "lhv_mj_per_kg", "heat_of_vaporization_kj_per_kg",
        "storage_temperature_k",
    )
    overrides = {
        key: _number(key, fuel_settings[key]) for key in fields if key in fuel_settings
    }
    fuel = replace(defaults, **overrides)
    if preset == "methanol" and fuel.storage_temperature_k >= METHANOL_NBP_K:
        raise ValueError(
            f"methanol storage_temperature_k must be below {METHANOL_NBP_K} K "
            "for liquid storage at atmospheric pressure"
        )
    return fuel


def _tank_parameters(tank_settings: dict[str, Any]) -> TankParameters:
    heat_flux = tank_settings.get("insulation_heat_flux_w_per_m2")
    u_value = tank_settings.get("u_value_w_per_m2_k")
    return TankParameters(
        ullage_fraction=_number(
            "ullage_fraction", tank_settings.get("ullage_fraction", 0.08)
        ),
        length_to_diameter=_number(
            "length_to_diameter", tank_settings.get("length_to_diameter", 5.0)
        ),
        insulation_heat_flux_w_per_m2=(
            _number("insulation_heat_flux_w_per_m2", heat_flux)
            if heat_flux is not None else None
        ),
        u_value_w_per_m2_k=(
            _number("u_value_w_per_m2_k", u_value) if u_value is not None else None
        ),
        ambient_temperature_k=_number(
            "ambient_temperature_k", tank_settings.get("ambient_temperature_k", 293.15)
        ),
        bog_handling=str(tank_settings.get("bog_handling", "consumed")),
    )


def _wind_inputs(wind_settings: dict[str, Any]) -> WindAssistInputs:
    """Parse a wind mapping with a rectangular thrust grid and a nonempty rose.

    Each increasing axis has at least two points (speed >= 0, angle 0..180).
    Thrust is signed. A supplied ship speed must be finite and nonnegative.
    Rose bins take nonnegative speeds, finite angles and probabilities in [0, 1].
    Efficiency must be positive. The saving calculation rejects efficiencies
    above unity and checks total probability.
    """
    if not isinstance(wind_settings, dict):
        raise ValueError(f"{_LABEL} wind_assist must be a mapping")
    matrix_settings = _mapping(wind_settings, "thrust_matrix")
    rows = matrix_settings.get("thrust_kn")
    if not isinstance(rows, (list, tuple)) or not all(
        isinstance(row, (list, tuple)) for row in rows
    ):
        raise ValueError(f"{_LABEL} wind_assist.thrust_matrix.thrust_kn must contain rows")
    matrix = ThrustMatrix(
        _float_list(matrix_settings, "tws_mps", "wind_assist.thrust_matrix.tws_mps"),
        _float_list(matrix_settings, "twa_deg", "wind_assist.thrust_matrix.twa_deg"),
        [[_number("thrust_kn", v) for v in row] for row in rows],
        ship_speed_mps=(
            _non_negative(matrix_settings, "ship_speed_mps")
            if "ship_speed_mps" in matrix_settings else None
        ),
    )
    rose_raw = wind_settings.get("wind_rose")
    if not isinstance(rose_raw, list) or not rose_raw:
        raise ValueError(f"{_LABEL} wind_assist.wind_rose must be a non-empty list")
    if not all(isinstance(item, dict) for item in rose_raw):
        raise ValueError(f"{_LABEL} wind_assist.wind_rose must contain mappings")
    rose = [
        WindRoseBin(
            tws_mps=_non_negative(item, "tws_mps", f"wind_rose[{i}].tws_mps"),
            twa_deg=_number(f"wind_rose[{i}].twa_deg", item.get("twa_deg")),
            probability=_non_negative(
                item, "probability", f"wind_rose[{i}].probability"
            ),
        )
        for i, item in enumerate(rose_raw)
    ]
    return WindAssistInputs(
        matrix=matrix,
        wind_rose=rose,
        propulsive_efficiency=_positive(
            wind_settings, "propulsive_efficiency", "wind_assist.propulsive_efficiency"
        ),
    )


def _speed_power_curve(
    powering: dict[str, Any],
) -> list[tuple[float, float]] | None:
    curve = powering.get("speed_power_curve")
    if curve is None:
        return None
    if not isinstance(curve, list) or not curve:
        raise ValueError(f"{_LABEL} powering.speed_power_curve must be a list")
    points: list[tuple[float, float]] = []
    for i, item in enumerate(curve):
        if not isinstance(item, dict):
            raise ValueError(f"{_LABEL} speed_power_curve[{i}] must be a mapping")
        points.append(
            (
                _positive(item, "speed_kn", f"speed_power_curve[{i}].speed_kn"),
                _positive(
                    item, "shaft_power_kw", f"speed_power_curve[{i}].shaft_power_kw"
                ),
            )
        )
    return points


# --- output plumbing (sibling-module pattern) ------------------------------


def _output_path(cfg: dict, settings: dict[str, Any], suffix: str) -> Path:
    output_dir = Path(settings.get("output_dir", "results"))
    if not output_dir.is_absolute():
        output_dir = _config_dir(cfg) / output_dir
    return output_dir / f"{_input_stem(cfg)}_{suffix}"


def _config_dir(cfg: dict) -> Path:
    if cfg.get("_config_dir_path"):
        return Path(cfg["_config_dir_path"])
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).parent
    return Path.cwd()


def _input_stem(cfg: dict) -> str:
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).stem
    return str(cfg.get("basename", _LABEL))


def _publish_csvs(outputs: dict[Path, list[dict]]) -> None:
    """Stage the whole run beside its targets and roll back failed replacements.

    Each restoration is attempted independently. If any original cannot be put
    back, the staging folder and its ``.bak`` copies are kept and the error
    names each unrestored target with its recovery path.
    """
    directory = next(iter(outputs)).parent
    directory.mkdir(parents=True, exist_ok=True)
    stage = Path(mkdtemp(prefix=".publish-", dir=directory))
    keep_stage = False
    try:
        backups = {}
        for path, rows in outputs.items():
            _write_csv(stage / path.name, rows)
            if path.exists():
                backups[path] = Path(copy2(path, stage / (path.name + ".bak")))
        published = []
        try:
            for path in outputs:
                (stage / path.name).replace(path)
                published.append(path)
        except OSError as exc:
            unrestored = []
            for path in reversed(published):
                try:
                    if path in backups:
                        backups[path].replace(path)
                    else:
                        path.unlink()
                except OSError as restore_exc:
                    recovery = backups.get(path)
                    unrestored.append(
                        f"{path} (original kept at {recovery}: {restore_exc})"
                        if recovery else f"{path} (new file, not removed: {restore_exc})"
                    )
            if unrestored:
                keep_stage = True
                raise OSError(
                    f"{_LABEL} publication failed ({exc}); rollback incomplete for "
                    + "; ".join(unrestored)
                ) from exc
            raise
    finally:
        if not keep_stage:
            rmtree(stage, ignore_errors=True)


def _write_csv(path: Path, rows: list[dict[str, Any]]) -> None:
    if not rows:
        raise ValueError(f"{_LABEL} cannot write empty results")
    with path.open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0].keys()))
        writer.writeheader()
        writer.writerows(rows)


def _display_path(path: Path) -> str:
    resolved = path.resolve()
    try:
        return str(resolved.relative_to(REPO_ROOT.resolve()))
    except ValueError:
        return str(resolved)
