"""Rack thermal budget, liquid plus air, and loss-of-cooling time (#8059).

One function, :func:`rack_thermal_budget`, splits the rack heat between a
direct-to-chip liquid loop and the room air, closes the energy balance on both
legs, states the ASHRAE TC 9.9 class of the supply temperatures, flags air
recirculation or bypass, and gives the time to a trip temperature when the
liquid loop stops. SI units unless the key says otherwise. Screening result
only; verify with a qualified engineer before use.

Method
* Rack heat P = node power x nodes per rack (all electrical power ends as heat).
  Liquid leg P_liq = capture fraction x P; air leg P_air = P - P_liq.
* Liquid leg: Q = m cp dT, m = rho x volumetric flow. rho and cp at the coolant
  inlet temperature. The rack return temperature is the facility return
  temperature when all racks are alike and there is no bypass in the loop.
* Air leg: Q = rho cp V dT with standard air, 0.075 lb/ft3 and
  0.24 Btu/(lb F). The US rule Q [Btu/h] = 1.08 x CFM x dT [F] follows from
  the same two values and 60 min/h; the module derives the coefficient
  (``STANDARD_AIR_BTU_H_PER_CFM_F``) rather than asserting it.
* Air leg temperatures, well-mixed room. The room's mixed return
  (``mixed_return_temp_c``, rise ``mixed_air_dt_k``) carries the air-leg heat on
  all supplied CFM. At demand the servers draw supply air and the mixed return
  equals ``server_exhaust_temp_c``, one server rise above supply. Only surplus
  flow bypasses the servers and cools the return. With supply below demand the
  shortfall is recirculated exhaust: in steady state the exhaust equals the mixed
  return and ``server_inlet_temp_c`` is one server rise below it, above the
  supply temperature. So the exhaust rise is ``max(mixed rise, server rise)``,
  continuous at the demand flow, and the supply temperature alone never states
  the equipment-side temperature.
* Air balance: the server demand CFM against the supplied CFM. After Herrlin's
  Return Temperature Index (ASHRAE Transactions, 2008; volume 114(2) and
  Eq. 2 assumed, copy unconfirmed), RTI = demand / supply x
  100 % for a mixed room: above 100 % the servers draw more air than is
  supplied (recirculation of hot exhaust); below 100 % supplied air returns
  unused (bypass).
* Loss of cooling (liquid flow stops, heat stays in the lumped thermal mass C of
  coolant, cold plates and silicon): C dT/dt = P_liq - UA (T - T0) with
  T(0) = T0, the steady return temperature. Adiabatic (UA = 0):
  t = C (T_trip - T0) / P_liq. With UA > 0, tau = C / UA and
  t = -tau ln(1 - (T_trip - T0) UA / P_liq); the trip is not reached when
  P_liq / UA <= T_trip - T0. The air leg is assumed to keep running.
* Liquid W17, W27, W32, W40, W45 and W+ start at 2 degC facility supply.
  Assumed basis for the class limits is ASHRAE TC 9.9, Thermal Guidelines for
  Data Processing Environments, 5th ed. (2021), reference card p. 8 (AIC-03 S61).
  Air inlet classes use :func:`digitalmodel.thermal.datacenter.classify`.

Values built in: water density and cp from the NIST Chemistry WebBook SRD 69
(water, C7732185, isobar 0.101325 MPa, 10 to 60 degC in 5 degC steps,
retrieved 26 Dec 2026), linear between rows; the standard-air definition above.
For glycol mixtures or other coolants the caller gives both density and cp.
"""

from __future__ import annotations

import math
from numbers import Integral, Real
from typing import Any

from digitalmodel.thermal.datacenter import classify as air_inlet_class

# (T degC, density kg/m3, cp J/(g K)): NIST WebBook SRD 69, water, 0.101325 MPa.
NIST_WATER_ISOBAR_0101325_MPA: tuple[tuple[float, float, float], ...] = (
    (10.0, 999.702, 4.19516),
    (15.0, 999.103, 4.18846),
    (20.0, 998.207, 4.18405),
    (25.0, 997.048, 4.18131),
    (30.0, 995.649, 4.17982),
    (35.0, 994.033, 4.17926),
    (40.0, 992.216, 4.17941),
    (45.0, 990.213, 4.18014),
    (50.0, 988.035, 4.18134),
    (55.0, 985.693, 4.18296),
    (60.0, 983.196, 4.18495),
)
WATER_SOURCE = ("NIST Chemistry WebBook SRD 69, water (C7732185), isobar 0.101325 MPa, "
                "10 to 60 degC (retrieved 2026-12-26)")

# Standard air: 0.075 lb/ft3 and 0.24 Btu/(lb F), exact unit conversions.
LB_KG = 0.45359237
FT3_M3 = 0.3048 ** 3
BTU_IT_J = 1055.05585262
STANDARD_AIR_DENSITY_LB_FT3 = 0.075
STANDARD_AIR_CP_BTU_LB_F = 0.24
STANDARD_AIR_BTU_H_PER_CFM_F = STANDARD_AIR_DENSITY_LB_FT3 * STANDARD_AIR_CP_BTU_LB_F * 60.0
STANDARD_AIR_DENSITY_KG_M3 = STANDARD_AIR_DENSITY_LB_FT3 * LB_KG / FT3_M3
STANDARD_AIR_CP_J_KG_K = STANDARD_AIR_CP_BTU_LB_F * BTU_IT_J / LB_KG * 1.8
CFM_M3_S = FT3_M3 / 60.0

LIQUID_CLASSES: tuple[tuple[str, float], ...] = (
    ("W17", 17.0), ("W27", 27.0), ("W32", 32.0), ("W40", 40.0), ("W45", 45.0),
)

NOTICE = ("Screening result only: lumped energy balances and a first-order transient. "
          "Verify with a qualified engineer and the equipment data before use.")
EDITION_BASIS = (
    "ASHRAE TC 9.9, Thermal Guidelines for Data Processing Environments, 5th ed. (2021), "
    "reference card p. 8 (AIC-03 S61), assumed basis for liquid classes W17-W45 and W+. "
    "Air inlet classes follow digitalmodel.thermal.datacenter.",
    "Herrlin, Return Temperature Index, ASHRAE Transactions, 2008; volume 114(2) "
    "and Eq. 2 assumed (author's copy SL-08-018 unconfirmed)",
    "Standard air 0.075 lb/ft3, 0.24 Btu/(lb F): 1.08 Btu/(h CFM F) derived",
    WATER_SOURCE,
)


def _real(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    try:
        x = float(value)
    except OverflowError:
        raise ValueError(f"{name} must be finite, got an integer too large for a float") from None
    if not math.isfinite(x):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return x


def _positive(name: str, value: Any) -> float:
    x = _real(name, value)
    if x <= 0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return x


def _count(name: str, value: Any) -> int:
    if isinstance(value, bool) or not isinstance(value, Integral) or value < 1:
        raise ValueError(f"{name} must be a whole number of at least 1, got {value!r}")
    return int(value)


def water_properties(temperature_c: float) -> dict[str, float]:
    """Water density [kg/m3] and cp [J/(kg K)] at 10 to 60 degC from the NIST rows."""
    t = _real("temperature_c", temperature_c)
    rows = NIST_WATER_ISOBAR_0101325_MPA
    if not rows[0][0] <= t <= rows[-1][0]:
        raise ValueError(f"temperature_c must be within the tabulated 10 to 60 degC, got {t!r}; "
                         "give coolant_density_kg_m3 and coolant_cp_j_kg_k instead")
    for lo, hi in zip(rows, rows[1:]):
        if lo[0] <= t <= hi[0]:
            break
    w = (t - lo[0]) / (hi[0] - lo[0])
    rho = lo[1] + w * (hi[1] - lo[1])
    cp = lo[2] + w * (hi[2] - lo[2])
    return {"temperature_c": t, "density_kg_m3": rho, "cp_j_kgk": cp * 1000.0}


def liquid_class(supply_temp_c: float) -> str:
    """ASHRAE TC 9.9 liquid-cooling class whose facility supply limit covers ``supply_temp_c``."""
    t = _real("supply_temp_c", supply_temp_c)
    if t < 2.0:
        return "outside W classes"
    for name, limit in LIQUID_CLASSES:
        if t <= limit:
            return name
    return "W+"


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
    server_air_dt_k: float | None = None,
    trip_temp_c: float | None = None,
    heat_loss_ua_w_per_k: float = 0.0,
    coolant_density_kg_m3: float | None = None,
    coolant_cp_j_kg_k: float | None = None,
) -> dict[str, Any]:
    """Rack heat split, liquid and air energy balances, class checks and loss-of-cooling time.

    ``server_air_dt_k`` (server air temperature rise) gives the required CFM and
    the air balance; ``thermal_mass_j_per_k`` with ``trip_temp_c`` gives the time
    to trip. Without them those results are ``None`` and marked not established.
    """
    p_node = _real("node_power_w", node_power_w)
    if p_node < 0:
        raise ValueError(f"node_power_w must be at least 0, got {node_power_w!r}")
    n_nodes = _count("nodes_per_rack", nodes_per_rack)
    n_racks = _count("rack_count", rack_count)
    t_in = _real("coolant_inlet_temp_c", coolant_inlet_temp_c)
    flow_lpm = _positive("coolant_flow_lpm_per_rack", coolant_flow_lpm_per_rack)
    frac = _real("liquid_capture_fraction", liquid_capture_fraction)
    if not 0.0 <= frac <= 1.0:
        raise ValueError(f"liquid_capture_fraction must be within 0 to 1, got {liquid_capture_fraction!r}")
    t_air = _real("air_supply_temp_c", air_supply_temp_c)
    if min(t_air, t_in) < -273.15:
        raise ValueError("air_supply_temp_c and coolant_inlet_temp_c cannot be below absolute zero")

    if (coolant_density_kg_m3 is None) != (coolant_cp_j_kg_k is None):
        raise ValueError("give both coolant_density_kg_m3 and coolant_cp_j_kg_k, or neither (water)")
    if coolant_density_kg_m3 is None:
        props = water_properties(t_in)
        rho, cp = props["density_kg_m3"], props["cp_j_kgk"]
        prop_source = WATER_SOURCE
    else:
        rho = _positive("coolant_density_kg_m3", coolant_density_kg_m3)
        cp = _positive("coolant_cp_j_kg_k", coolant_cp_j_kg_k)
        prop_source = "caller"

    rack_w = p_node * n_nodes
    liquid_w = frac * rack_w
    air_w = rack_w - liquid_w
    m_dot = rho * flow_lpm / 60_000.0
    dt_liq = liquid_w / (m_dot * cp)
    t_ret = t_in + dt_liq

    result: dict[str, Any] = {
        "rack_kw": rack_w / 1000.0,
        "total_kw": rack_w * n_racks / 1000.0,
        "liquid_kw_per_rack": liquid_w / 1000.0,
        "air_kw_per_rack": air_w / 1000.0,
        "total_liquid_kw": liquid_w * n_racks / 1000.0,
        "total_air_kw": air_w * n_racks / 1000.0,
        "energy_balance_residual_kw": (rack_w - liquid_w - air_w) / 1000.0,
        "coolant_density_kg_m3": rho,
        "coolant_cp_j_kg_k": cp,
        "coolant_property_source": prop_source,
        "coolant_mass_flow_kg_s_per_rack": m_dot,
        "coolant_dt_k": dt_liq,
        "coolant_return_temp_c": t_ret,
        "facility_return_temp_c": t_ret,
        "liquid_class": liquid_class(t_in),
        "air_supply_class": air_inlet_class(t_air),
    }

    # Air leg.
    air_vol_coeff = STANDARD_AIR_DENSITY_KG_M3 * STANDARD_AIR_CP_J_KG_K * CFM_M3_S  # W/(CFM K)
    result["air_w_per_cfm_k"] = air_vol_coeff
    req_cfm = None
    if server_air_dt_k is not None:
        dt_srv = _positive("server_air_dt_k", server_air_dt_k)
        req_cfm = air_w / (air_vol_coeff * dt_srv)
    result["required_cfm_per_rack"] = req_cfm
    result["total_required_cfm"] = None if req_cfm is None else req_cfm * n_racks
    supplied = None
    if air_cfm_per_rack is not None:
        supplied = _positive("air_cfm_per_rack", air_cfm_per_rack)
        result["mixed_air_dt_k"] = air_w / (air_vol_coeff * supplied)
        result["mixed_return_temp_c"] = t_air + result["mixed_air_dt_k"]
    else:
        result["mixed_air_dt_k"] = None
        result["mixed_return_temp_c"] = None
    # At demand the return equals the exhaust. Only surplus flow dilutes it.
    # Below the demand: the shortfall is made up by recirculated exhaust, so in
    # steady state the exhaust equals the mixed return (all the heat leaves on the
    # supplied flow) and the inlet sits one server rise below it. The two regimes
    # meet at the demand flow.
    if server_air_dt_k is None or supplied is None:
        result["server_exhaust_temp_c"] = None
        result["server_inlet_temp_c"] = None
        result["server_air_basis"] = ("not established; needs server_air_dt_k and "
                                      "air_cfm_per_rack")
    elif air_w == 0.0:
        result["server_exhaust_temp_c"] = t_air
        result["server_inlet_temp_c"] = t_air
        result["server_air_basis"] = "no air-side heat: inlet and exhaust at the supply temperature"
    else:
        dt_srv = float(server_air_dt_k)
        mixed_dt = result["mixed_air_dt_k"]
        exhaust_rise = max(mixed_dt, dt_srv)
        result["server_exhaust_temp_c"] = t_air + exhaust_rise
        result["server_inlet_temp_c"] = t_air + exhaust_rise - dt_srv
        result["server_air_basis"] = (
            "recirculation: the supplied flow is below the server demand, so the exhaust "
            "equals the mixed return and the inlet is one server rise below it"
            if supplied < req_cfm else
            "bypass: surplus supply dilutes the return below the server exhaust"
            if supplied > req_cfm else
            "balanced: the servers draw supply air and the return equals the exhaust"
        )
    if supplied is not None and req_cfm is not None:
        ratio = supplied / req_cfm if req_cfm > 0 else math.inf
        rti = 100.0 * (req_cfm / supplied)
        result.update(air_flow_ratio=ratio, rti_pct=rti,
                      recirculation_risk=supplied < req_cfm, bypass_risk=supplied > req_cfm,
                      air_balance_basis="Herrlin RTI: demand/supply x 100 %; > 100 recirculation, < 100 bypass")
    else:
        result.update(air_flow_ratio=None, rti_pct=None, recirculation_risk=None, bypass_risk=None,
                      air_balance_basis="not established; needs server_air_dt_k and air_cfm_per_rack")

    # Loss of cooling.
    ua = _real("heat_loss_ua_w_per_k", heat_loss_ua_w_per_k)
    if ua < 0:
        raise ValueError(f"heat_loss_ua_w_per_k must be at least 0, got {heat_loss_ua_w_per_k!r}")
    t_trip = None
    if thermal_mass_j_per_k is not None and trip_temp_c is not None:
        c = _positive("thermal_mass_j_per_k", thermal_mass_j_per_k)
        t_lim = _real("trip_temp_c", trip_temp_c)
        rise = t_lim - t_ret
        if rise <= 0:
            raise ValueError(f"trip_temp_c {t_lim!r} must exceed the steady return temperature {t_ret:.3f} degC")
        if liquid_w == 0:
            basis = "trip not reached: no liquid-side heat"
        elif ua == 0:
            t_trip = c * rise / liquid_w
            basis = "adiabatic lumped capacitance: t = C (T_trip - T0) / P_liq"
        # Include the rise in the rounding allowance for trips near zero degC.
        elif t_ret + liquid_w / ua <= t_lim + 4 * math.ulp(max(abs(t_lim), rise)):
            basis = (f"trip not reached: heat loss holds the rise at P_liq/UA = {liquid_w / ua:.3f} K "
                     f"<= {rise:.3f} K")
        else:
            tau = c / ua
            # log1p keeps the near-adiabatic limit: 1 - x loses every digit of a
            # tiny x, and the result then falls below the adiabatic time.
            t_trip = -tau * math.log1p(-rise * ua / liquid_w)
            basis = "lumped capacitance with heat loss: t = -tau ln(1 - (T_trip - T0) UA / P_liq), tau = C/UA"
    else:
        basis = "not established; needs thermal_mass_j_per_k and trip_temp_c"
    result["time_to_trip_s"] = t_trip
    result["time_to_trip_min"] = None if t_trip is None else t_trip / 60.0
    result["time_to_trip_basis"] = basis

    result["assumptions"] = [
        "all electrical power ends as heat in the rack",
        "coolant properties at the inlet temperature",
        "air leg keeps running on loss of liquid cooling",
        "standard air 0.075 lb/ft3, 0.24 Btu/(lb F)",
    ]
    result["edition_basis"] = list(EDITION_BASIS)
    result["review"] = []
    result["notice"] = NOTICE
    return result
