"""Rack thermal budget and loss-of-cooling transient, liquid plus air (screening).

Engine of the planned Deckhand MCP tool ``rack_thermal_budget`` (issue #8059,
part of epic #8069).

Method
------
- Rack heat ``P = node_power_w * nodes_per_rack``. A fraction
  ``liquid_capture_fraction`` goes to the liquid loop, the rest to air.
- Liquid leg, steady energy balance ``Q = m cp dT`` (``coolant_flow`` of
  ``thermal.liquid_cooling`` gives the same relation): the return temperature
  is ``T_in + Q / (rho V cp)``. Coolant properties are the user's (glycol mixes)
  or, by default, water from the NIST Chemistry WebBook rows at the inlet
  temperature (15 to 50 degC).
- Air leg, ``Q = rho cp V dT`` with standard air 0.075 lb/ft3 and
  0.24 BTU/(lb degF), converted exactly to SI. In US units
  ``rho cp 60 = 1.08 BTU/(h CFM degF)``, the familiar ``Q = 1.08 CFM dT``;
  the coefficient is derived here, not asserted.
- Airflow ratio = supplied CFM / CFM the rack needs at the design air dT.
  Below 1 the servers draw more air than is supplied (recirculation risk);
  above 1 supplied air returns unused (bypass). This is the airflow form of the
  Return Temperature Index (Herrlin 2007; see ``thermal.datacenter``). No
  tolerance band is applied: the ratio is reported.
- Loss of cooling, lumped capacitance: ``C dT/dt = P - UA (T - T0)`` from
  ``T0`` (default the liquid return temperature). With ``UA = 0``
  ``t = C (T_trip - T0) / P``; with ``UA > 0``
  ``t = -(C / UA) ln(1 - (T_trip - T0) UA / P)``, never reached when
  ``T_trip - T0 >= P / UA``.
- ASHRAE TC 9.9 classes, by class limits only: air recommended 18 to 27 degC,
  allowable A1 15 to 32, A2 10 to 35, A3 5 to 40, A4 5 to 45 degC; liquid
  W17, W27, W32, W40, W45 (upper facility water supply limit in degC, lower
  2 degC) and W+ above 45 degC. W classes are defined on facility water; here
  they are applied to the rack coolant inlet as a screen.

Not established by this module: component (silicon) junction limits, CDU
approach temperature, and humidity and dew point checks.
"""

from __future__ import annotations

import math
from numbers import Real
from typing import Any

__all__ = [
    "AIR_COEFF_BTU_H_CFM_F",
    "STD_AIR_DENSITY_KG_M3",
    "STD_AIR_CP_J_KGK",
    "SCREENING_NOTICE",
    "water_properties",
    "ashrae_air_class",
    "ashrae_liquid_class",
    "loss_of_cooling_time_s",
    "rack_thermal_budget",
]

LB_KG = 0.45359237  # exact
FT_M = 0.3048  # exact
BTU_IT_J = 1055.05585262  # exact (International Table BTU)
DEGF_K = 5.0 / 9.0
CFM_M3_S = FT_M**3 / 60.0

STD_AIR_DENSITY_LB_FT3 = 0.075
STD_AIR_CP_BTU_LBF = 0.24
AIR_COEFF_BTU_H_CFM_F = STD_AIR_DENSITY_LB_FT3 * STD_AIR_CP_BTU_LBF * 60.0
STD_AIR_DENSITY_KG_M3 = STD_AIR_DENSITY_LB_FT3 * LB_KG / FT_M**3
STD_AIR_CP_J_KGK = STD_AIR_CP_BTU_LBF * BTU_IT_J / (LB_KG * DEGF_K)

# (T degC, density kg/m3, cp J/(g K)): NIST WebBook, water, isobar 0.101325 MPa.
NIST_WATER_ROWS: tuple[tuple[float, float, float], ...] = (
    (15.0, 999.103, 4.18846),
    (20.0, 998.207, 4.18405),
    (25.0, 997.048, 4.18131),
    (30.0, 995.649, 4.17982),
    (35.0, 994.033, 4.17926),
    (40.0, 992.216, 4.17941),
    (45.0, 990.213, 4.18014),
    (50.0, 988.035, 4.18134),
)

AIR_RECOMMENDED_C = (18.0, 27.0)
AIR_CLASSES_C = (("A1", 15.0, 32.0), ("A2", 10.0, 35.0), ("A3", 5.0, 40.0), ("A4", 5.0, 45.0))
LIQUID_CLASSES_C = (("W17", 17.0), ("W27", 27.0), ("W32", 32.0), ("W40", 40.0), ("W45", 45.0))
LIQUID_CLASS_LOWER_C = 2.0

SCREENING_NOTICE = (
    "Screening calculation only: steady energy balances and a lumped-capacitance "
    "transient with stated properties. Component junction limits, CDU approach and "
    "humidity are not checked; the IT vendor's thermal specification governs."
)
REFERENCES = [
    "NIST Chemistry WebBook SRD 69, water, isobar 0.101325 MPa, 15 to 50 degC "
    "(retrieved 2026-12-26)",
    "Standard air 0.075 lb/ft3 and 0.24 BTU/(lb degF): rho cp 60 = 1.08 BTU/(h CFM degF) (derived)",
    "ASHRAE TC 9.9, Thermal Guidelines for Data Processing Environments, 5th ed. (2021): "
    "air classes A1 to A4 and recommended envelope; liquid classes W17 to W45 and W+",
    "Herrlin (2007), Return Temperature Index: airflow ratio below 1 recirculation, above 1 bypass",
    "Lumped capacitance C dT/dt = P - UA (T - T0), closed-form solution (derived)",
]


def _real(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
        raise TypeError(f"{name} must be a real number, got {value!r}")
    try:
        x = float(value)
    except OverflowError:
        raise ValueError(f"{name} is too large for a float") from None
    if not math.isfinite(x):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return x


def _positive(name: str, value: Any) -> float:
    x = _real(name, value)
    if x <= 0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return x


def _count(name: str, value: Any) -> int:
    if isinstance(value, bool) or not isinstance(value, Real) or int(value) != value or value < 1:
        raise ValueError(f"{name} must be a whole number >= 1, got {value!r}")
    return int(value)


def _finite(name: str, value: float) -> float:
    if not math.isfinite(value):
        raise ValueError(f"{name} is not finite for these inputs")
    return value


def water_properties(temperature_c: float) -> dict[str, float]:
    """Water density [kg/m3] and cp [J/(kg K)] at 15 to 50 degC (NIST rows, linear)."""
    t = _real("temperature_c", temperature_c)
    rows = NIST_WATER_ROWS
    if not rows[0][0] <= t <= rows[-1][0]:
        raise ValueError(
            f"water properties are tabulated for 15 to 50 degC, got {t!r}; "
            "give coolant_cp_j_kgk and coolant_density_kg_m3"
        )
    for lo, hi in zip(rows, rows[1:]):
        if t <= hi[0]:
            break
    w = (t - lo[0]) / (hi[0] - lo[0])
    rho = lo[1] + w * (hi[1] - lo[1])
    cp = lo[2] + w * (hi[2] - lo[2])
    return {"temperature_c": t, "density_kg_m3": rho, "cp_j_kgk": cp * 1000.0}


def ashrae_air_class(supply_temp_c: float) -> str:
    """Tightest ASHRAE TC 9.9 air envelope that holds the dry-bulb supply temperature."""
    t = _real("supply_temp_c", supply_temp_c)
    if AIR_RECOMMENDED_C[0] <= t <= AIR_RECOMMENDED_C[1]:
        return "recommended"
    for name, lo, hi in AIR_CLASSES_C:
        if lo <= t <= hi:
            return name
    return "outside A4"


def ashrae_liquid_class(inlet_temp_c: float) -> str:
    """Tightest ASHRAE TC 9.9 liquid class whose upper water limit holds the inlet."""
    t = _real("inlet_temp_c", inlet_temp_c)
    if t < LIQUID_CLASS_LOWER_C:
        return "below W classes"
    for name, hi in LIQUID_CLASSES_C:
        if t <= hi:
            return name
    return "W+"


def loss_of_cooling_time_s(
    power_w: float,
    thermal_mass_j_per_k: float,
    initial_temp_c: float,
    trip_temp_c: float,
    residual_ua_w_per_k: float = 0.0,
) -> float | None:
    """Time [s] for a lumped mass to heat from ``initial`` to ``trip`` with cooling lost.

    ``None`` when residual conductance holds the mass below the trip temperature.
    """
    p = _positive("power_w", power_w)
    c = _positive("thermal_mass_j_per_k", thermal_mass_j_per_k)
    dt = _real("trip_temp_c", trip_temp_c) - _real("initial_temp_c", initial_temp_c)
    if dt <= 0:
        raise ValueError("trip_temp_c must be above the initial temperature")
    ua = _real("residual_ua_w_per_k", residual_ua_w_per_k)
    if ua < 0:
        raise ValueError("residual_ua_w_per_k must be >= 0")
    if ua == 0:
        return _finite("time to trip", c * dt / p)
    x = dt * ua / p
    if x >= 1.0:
        return None
    return _finite("time to trip", -(c / ua) * math.log1p(-x))


def rack_thermal_budget(
    node_power_w: float,
    nodes_per_rack: int,
    rack_count: int,
    coolant_inlet_temp_c: float,
    coolant_flow_lpm_per_rack: float,
    liquid_capture_fraction: float,
    air_supply_temp_c: float,
    air_cfm_per_rack: float | None = None,
    thermal_mass_j_per_k: float | None = None,
    *,
    air_delta_t_design_k: float | None = None,
    trip_temp_c: float | None = None,
    residual_ua_w_per_k: float = 0.0,
    initial_temp_c: float | None = None,
    coolant_cp_j_kgk: float | None = None,
    coolant_density_kg_m3: float | None = None,
) -> dict[str, Any]:
    """Split rack heat between liquid and air and check both legs.

    ``thermal_mass_j_per_k`` is per rack; with it, ``trip_temp_c`` is needed and
    the time to trip on loss of all cooling is returned.
    ``air_delta_t_design_k`` gives the CFM the rack needs; without it the
    required CFM and airflow ratio are not established.
    """
    node_w = _real("node_power_w", node_power_w)
    if node_w < 0:
        raise ValueError("node_power_w must be >= 0")
    nodes = _count("nodes_per_rack", nodes_per_rack)
    racks = _count("rack_count", rack_count)
    t_in = _real("coolant_inlet_temp_c", coolant_inlet_temp_c)
    lpm = _positive("coolant_flow_lpm_per_rack", coolant_flow_lpm_per_rack)
    f = _real("liquid_capture_fraction", liquid_capture_fraction)
    if not 0.0 <= f <= 1.0:
        raise ValueError("liquid_capture_fraction must be in [0, 1]")
    t_air = _real("air_supply_temp_c", air_supply_temp_c)
    if (coolant_cp_j_kgk is None) != (coolant_density_kg_m3 is None):
        raise ValueError("give both coolant_cp_j_kgk and coolant_density_kg_m3, or neither")
    if coolant_cp_j_kgk is None:
        props = water_properties(t_in)
        fluid = "water (NIST rows at the inlet temperature)"
    else:
        props = {"cp_j_kgk": _positive("coolant_cp_j_kgk", coolant_cp_j_kgk),
                 "density_kg_m3": _positive("coolant_density_kg_m3", coolant_density_kg_m3)}
        fluid = "user-supplied coolant properties"

    rack_w = _finite("rack power", node_w * nodes)
    q_liq = rack_w * f
    q_air = rack_w - q_liq
    m_dot = lpm / 60_000.0 * props["density_kg_m3"]
    dt_liq = _finite("coolant dT", q_liq / (m_dot * props["cp_j_kgk"]))
    t_ret = t_in + dt_liq

    rho_cp = STD_AIR_DENSITY_KG_M3 * STD_AIR_CP_J_KGK
    warnings: list[str] = []
    cfm = None if air_cfm_per_rack is None else _real("air_cfm_per_rack", air_cfm_per_rack)
    if cfm is not None and cfm <= 0:
        raise ValueError("air_cfm_per_rack must be positive")
    dt_air = None
    if cfm is not None:
        dt_air = _finite("air dT", q_air / (rho_cp * cfm * CFM_M3_S))
    req_cfm = ratio = None
    if air_delta_t_design_k is not None:
        dt_design = _positive("air_delta_t_design_k", air_delta_t_design_k)
        req_cfm = _finite("required CFM", q_air / (rho_cp * dt_design) / CFM_M3_S)
        if cfm is not None and req_cfm > 0:
            ratio = cfm / req_cfm
    elif q_air > 0:
        warnings.append("required CFM not established: give air_delta_t_design_k")
    if q_air > 0 and cfm is None:
        warnings.append(f"air load {q_air / 1000:.3f} kW per rack with no air_cfm_per_rack given")

    transient = None
    if thermal_mass_j_per_k is not None:
        if trip_temp_c is None:
            raise ValueError("thermal_mass_j_per_k needs trip_temp_c")
        t0 = t_ret if initial_temp_c is None else _real("initial_temp_c", initial_temp_c)
        t_trip = loss_of_cooling_time_s(rack_w, thermal_mass_j_per_k, t0, trip_temp_c,
                                        residual_ua_w_per_k)
        transient = {
            "thermal_mass_j_per_k": float(thermal_mass_j_per_k),
            "initial_temp_c": t0,
            "trip_temp_c": float(trip_temp_c),
            "residual_ua_w_per_k": float(residual_ua_w_per_k),
            "time_to_trip_s": t_trip,
        }
        if t_trip is None:
            warnings.append("residual conductance holds the rack below the trip temperature")

    air_class = ashrae_air_class(t_air)
    liquid_class = ashrae_liquid_class(t_in)
    if air_class != "recommended":
        warnings.append(f"air supply {t_air} degC is outside the recommended 18 to 27 degC ({air_class})")
    return {
        "rack_kw": rack_w / 1000.0,
        "total_kw": rack_w * racks / 1000.0,
        "rack_count": racks,
        "liquid": {
            "fluid": fluid,
            "density_kg_m3": props["density_kg_m3"],
            "cp_j_kgk": props["cp_j_kgk"],
            "heat_kw_per_rack": q_liq / 1000.0,
            "mass_flow_kg_s_per_rack": m_dot,
            "delta_t_k": dt_liq,
            "return_temp_c": t_ret,
            "facility_flow_lpm": lpm * racks,
        },
        "air": {
            "heat_kw_per_rack": q_air / 1000.0,
            "heat_kw_total": q_air * racks / 1000.0,
            "cfm_per_rack": cfm,
            "delta_t_k": dt_air,
            "exhaust_temp_c": None if dt_air is None else t_air + dt_air,
            "required_cfm_per_rack": req_cfm,
            "airflow_ratio": ratio,
            "recirculation_risk": None if ratio is None else ratio < 1.0,
            "bypass_risk": None if ratio is None else ratio > 1.0,
            "coefficient_btu_h_cfm_f": AIR_COEFF_BTU_H_CFM_F,
        },
        "ashrae": {"air_supply_class": air_class, "liquid_inlet_class": liquid_class,
                   "edition": "ASHRAE TC 9.9 Thermal Guidelines, 5th ed. (2021)"},
        "loss_of_cooling": transient,
        "assumptions": [
            "steady state; coolant properties at the inlet temperature",
            "standard air 0.075 lb/ft3, 0.24 BTU/(lb degF)",
            "loss of cooling: all rack power into one lumped mass",
        ],
        "warnings": warnings,
        "screening_notice": SCREENING_NOTICE,
        "references": list(REFERENCES),
    }
