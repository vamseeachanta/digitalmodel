"""Cost layer: bottom-up capital cost from quantities, and levelised cost.

Each capital cost line is either *bottom-up* (a quantity produced by the
physics layers times a unit rate) or an *allowance* (a published USD/kW or a
fraction of hard cost). The result keeps that label on every line so the
reader can see which parts the engineering actually drives.

Levelised cost uses the fixed charge rate method of NREL's Cost of Wind
Energy Review: LCOE = (FCR x CapEx + OpEx) / net annual energy. A discounted
cash flow cross-check goes through
:func:`digitalmodel.floating_wind.economics.compute_lcoe`.
"""

from __future__ import annotations

import math

import numpy as np

from digitalmodel.floating_wind.economics import (
    CapexBreakdown,
    FinancialParameters,
    ProjectEconomics,
    compute_lcoe,
)

from .wake import Layout


def string_cable_length_km(layout: Layout, substation_xy: tuple[float, float],
                           turbines_per_string: int, routing_factor: float = 1.1) -> dict:
    """Array cable length for radial strings.

    Turbines are grouped by bearing from the substation into strings of at
    most ``turbines_per_string``. Each string is a nearest-neighbour chain that
    starts at its turbine closest to the substation. ``routing_factor`` allows
    for routing around obstacles and the cable rise up each foundation.
    """
    sx, sy = substation_xy
    ang = np.arctan2(layout.y - sy, layout.x - sx)
    order = np.argsort(ang)
    n_str = math.ceil(layout.n / turbines_per_string)
    groups = np.array_split(order, n_str)
    total = 0.0
    for g in groups:
        pts = list(g)
        dist = np.hypot(layout.x[pts] - sx, layout.y[pts] - sy)
        cur = pts.pop(int(np.argmin(dist)))
        total += float(np.min(dist))
        while pts:
            d = np.hypot(layout.x[pts] - layout.x[cur], layout.y[pts] - layout.y[cur])
            i = int(np.argmin(d))
            total += float(d[i])
            cur = pts.pop(i)
    return {"strings": n_str, "length_km": routing_factor * total / 1000.0,
            "straight_length_km": total / 1000.0}


def capital_cost(q: dict, r: dict) -> dict:
    """Capital cost lines in USD.

    ``q`` quantities: capacity_kw, n_turbines, monopile_mass_t, tp_mass_t,
    array_km, export_km, export_circuits, vessel_days {vessel: days}.
    ``r`` unit rates: turbine_usd_per_kw, monopile_usd_per_t, tp_usd_per_t,
    array_usd_per_km, export_usd_per_km, day_rate_usd {vessel: rate},
    mobilisation_days, rate_year_factor (applied to bottom-up rates from a
    different price year), and allowances (USD/kW): substation, scour,
    development, lease, onshore; and fractions of hard cost: contingency,
    financing, insurance, commissioning, decommissioning.
    """
    kw = q["capacity_kw"]
    f = r.get("rate_year_factor", 1.0)
    lines = []

    def add(name, usd, basis, group):
        lines.append({"line": name, "usd": float(usd), "usd_per_kw": float(usd) / kw,
                      "basis": basis, "group": group})

    add("Turbine", r["turbine_usd_per_kw"] * kw, "allowance", "turbine")
    add("Monopiles", q["n_turbines"] * q["monopile_mass_t"] * r["monopile_usd_per_t"] * f,
        "bottom-up", "foundation")
    add("Transition pieces", q["n_turbines"] * q["tp_mass_t"] * r["tp_usd_per_t"] * f,
        "bottom-up", "foundation")
    add("Scour protection", r["scour_usd_per_kw"] * kw, "allowance", "foundation")
    add("Array cables", q["array_km"] * r["array_usd_per_km"] * f, "bottom-up", "electrical")
    add("Export cables", q["export_km"] * q["export_circuits"] * r["export_usd_per_km"] * f,
        "bottom-up", "electrical")
    add("Offshore substation", r["substation_usd_per_kw"] * kw, "allowance", "electrical")
    vessel_usd = 0.0
    for vessel, days in q["vessel_days"].items():
        vessel_usd += (days + r.get("mobilisation_days", 0.0)) * r["day_rate_usd"][vessel] * f
    add("Installation vessels", vessel_usd, "bottom-up", "installation")
    add("Development and lease", (r["development_usd_per_kw"] + r["lease_usd_per_kw"]) * kw,
        "allowance", "development")
    hard = sum(x["usd"] for x in lines)
    for name in ("contingency", "financing", "insurance", "commissioning", "decommissioning"):
        add(name.capitalize(), r[f"{name}_fraction"] * hard, "fraction of hard cost", "soft")
    total = sum(x["usd"] for x in lines)
    groups: dict[str, float] = {}
    for x in lines:
        groups[x["group"]] = groups.get(x["group"], 0.0) + x["usd_per_kw"]
    bottom_up = sum(x["usd"] for x in lines if x["basis"] == "bottom-up")
    return {"lines": lines, "total_usd": total, "total_usd_per_kw": total / kw,
            "groups_usd_per_kw": groups, "bottom_up_share": bottom_up / total}


def lcoe_fcr(capex_usd_per_kw: float, opex_usd_per_kw_yr: float, net_mwh_per_mw_yr: float,
             fcr: float) -> float:
    """Levelised cost, USD/MWh, by the fixed charge rate method."""
    return (fcr * capex_usd_per_kw + opex_usd_per_kw_yr) / (net_mwh_per_mw_yr / 1000.0)


def lcoe_discounted(capex_usd_per_kw: float, opex_usd_per_kw_yr: float, net_cf: float,
                    turbine_mw: float, n_turbines: int, rate: float, life: int) -> float:
    """Discounted cost cross-check through the floating wind economics engine.

    The whole capital cost is passed as one line; no tax or depreciation.
    """
    econ = ProjectEconomics(
        name="fixed_bottom_crosscheck", turbine_rating_mw=turbine_mw, turbine_count=n_turbines,
        capacity_factor=net_cf,
        financial=FinancialParameters(discount_rate=rate, inflation_rate=0.0, design_life_years=life),
        capex=CapexBreakdown(turbine=capex_usd_per_kw, substructure=0, mooring=0, array_cable=0,
                             export_cable=0, installation=0, development=0),
        opex_per_kw_year=opex_usd_per_kw_yr,
    )
    return compute_lcoe(econ).lcoe_usd_per_mwh
