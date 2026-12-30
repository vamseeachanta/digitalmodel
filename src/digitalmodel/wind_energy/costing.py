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
from digitalmodel.common import validate as _v

TOPSIDE_DESIGN_ALLOWANCE = "Substation topside design"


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


def mobilisation_days(vessel: str, r: dict) -> float:
    """Mobilisation days charged for a vessel at its full day rate."""
    return r.get("mobilisation_days_by_vessel", {}).get(vessel, r.get("mobilisation_days", 0.0))


def component_rates(r: dict, labour_usd_per_hour: float) -> dict:
    """Derive screening rates in the case year from independent benchmarks.

    NREL's 2024 review (slides 64–65) splits a 12 MW turbine between
    RNA and tower. Divide those amounts by ORBIT's generic 12 MW cargo
    masses, keeping the farm's own masses out of the rate calculation.
    Convert the lease benchmark with the assumed US lease density and
    scale construction compensation by the BLS industry ratio.
    """
    b = r["component_benchmarks"]
    for key, value in b.items():
        _v.positive(f"component_benchmarks.{key}", value)
    tower = _v.in_range("tower_fraction", b["tower_fraction"], 0, 1, high_inclusive=False)
    turbine = r["turbine_usd_per_kw"] * b["turbine_kw"]
    return {
        "rna_usd_per_t": turbine * (1 - tower) / b["rna_t"],
        "tower_usd_per_t": turbine * tower / b["tower_t"],
        "design_usd_per_hour": labour_usd_per_hour * b["professional_to_construction"],
        "lease_usd_per_km2": r["lease_usd_per_kw"] * 1000 * b["lease_density_mw_per_km2"],
    }


def capital_cost(q: dict, r: dict) -> dict:
    """Capital cost lines in USD.

    ``q`` quantities: capacity_kw, n_turbines, monopile_mass_t, tp_mass_t,
    array_km, export_km, export_circuits, vessel_days {vessel: days}; optional
    substation_lines (from :func:`offshore_substation`, replaces the substation
    allowance), port_months (priced at ``port_usd_per_month``),
    onshore_substations (priced at ``onshore_substation_usd_each``) and
    crew_lines (from :func:`crew_costs`, already in the money year of the case).
    The components basis uses farm totals for RNA and tower tonnes, topside
    design hours and lease area with the case-year :func:`component_rates`.
    ``r`` unit rates: turbine_usd_per_kw, monopile_usd_per_t, tp_usd_per_t,
    array_usd_per_km, export_usd_per_km, day_rate_usd {vessel: rate},
    mobilisation_days, optional mobilisation_days_by_vessel {vessel: days},
    rate_year_factor (applied to bottom-up rates from a
    different price year), and allowances (USD/kW): substation, scour,
    development, lease, onshore; and fractions of hard cost: contingency,
    financing, insurance, commissioning, decommissioning.
    """
    for _key, _rate in dict(r).items():
        if isinstance(_rate, dict):
            for _sub, _value in _rate.items():
                if isinstance(_value, (int, float)) and not isinstance(_value, bool):
                    _v.non_negative(f"r.{_key}.{_sub}", _value)
        elif isinstance(_rate, (int, float)) and not isinstance(_rate, bool):
            _v.non_negative(f"r.{_key}", _rate)
    for _key in ("capacity_kw", "monopile_mass_t", "n_turbines", "tp_mass_t", "array_km",
                 "export_circuits", "export_km", "rna_t", "tower_t", "topside_design_hours", "lease_area_km2"):
        if _key in q:
            _v.non_negative(f"q.{_key}", q[_key])
    for _key, _days in dict(q.get("vessel_days", {})).items():
        _v.non_negative(f"q.vessel_days.{_key}", _days)
    kw = q["capacity_kw"]
    f = r.get("rate_year_factor", 1.0)
    lines = []

    def add(name, usd, basis, group):
        lines.append({"line": name, "usd": float(usd), "usd_per_kw": float(usd) / kw,
                      "basis": basis, "group": group})

    if ("rna_t" in q) != ("tower_t" in q):
        raise ValueError("turbine supply requires both rna_t and tower_t")
    if "topside_design_hours" in q and "substation_lines" not in q:
        raise ValueError("topside_design_hours requires substation_lines")
    if "rna_t" in q:
        add("Rotor-nacelle assemblies", q["rna_t"] * r["rna_usd_per_t"], "bottom-up", "turbine")
        add("Towers", q["tower_t"] * r["tower_usd_per_t"], "bottom-up", "turbine")
    else:
        add("Turbine", r["turbine_usd_per_kw"] * kw, "allowance", "turbine")
    add("Monopiles", q["n_turbines"] * q["monopile_mass_t"] * r["monopile_usd_per_t"] * f,
        "bottom-up", "foundation")
    add("Transition pieces", q["n_turbines"] * q["tp_mass_t"] * r["tp_usd_per_t"] * f,
        "bottom-up", "foundation")
    add("Scour protection", r["scour_usd_per_kw"] * kw, "allowance", "foundation")
    add("Array cables", q["array_km"] * r["array_usd_per_km"] * f, "bottom-up", "electrical")
    add("Export cables", q["export_km"] * q["export_circuits"] * r["export_usd_per_km"] * f,
        "bottom-up", "electrical")
    if "substation_lines" in q:  # built up from quantities (quantities cost basis)
        for x in q["substation_lines"]:
            if "topside_design_hours" in q and x["line"] == TOPSIDE_DESIGN_ALLOWANCE:
                continue
            add(x["line"], x["usd"] * f, x["basis"], "electrical")
        if "topside_design_hours" in q:
            add("Substation design labour", q["topside_design_hours"] * r["design_usd_per_hour"],
                "bottom-up", "electrical")
    else:
        add("Offshore substation", r["substation_usd_per_kw"] * kw, "allowance", "electrical")
    vessel_usd = 0.0
    for vessel, days in q["vessel_days"].items():
        vessel_usd += (days + mobilisation_days(vessel, r)) * r["day_rate_usd"][vessel] * f
    add("Installation vessels", vessel_usd, "bottom-up", "installation")
    if "port_months" in q:
        add("Installation port", q["port_months"] * r["port_usd_per_month"] * f, "bottom-up",
            "installation")
    if "onshore_substations" in q:
        add("Onshore substation construction",
            q["onshore_substations"] * r["onshore_substation_usd_each"] * f, "bottom-up", "installation")
    for x in q.get("crew_lines", []):  # labour rates are in the money year of the case: no factor
        add(x["line"], x["usd"], "bottom-up", "installation")
    if "lease_area_km2" in q:
        add("Development", r["development_usd_per_kw"] * kw, "allowance", "development")
        add("Lease", q["lease_area_km2"] * r["lease_usd_per_km2"], "bottom-up", "development")
    else:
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


def offshore_substation(capacity_mw: float, d: dict) -> dict:
    """Offshore AC substation quantities and cost items, after NREL ORBIT.

    Follows ``OffshoreSubstationDesign`` in orbit-nrel 1.3.1
    (``ORBIT/phases/design/oss_design.py``). ``d`` holds the sizing constants
    and the unit rates (rate currency; the caller applies any price-year
    factor):

    * substations = ceil(capacity / ``mw_per_substation``);
    * main power transformers per substation = ceil(capacity /
      (``mpt_max_mw`` x substations)), each rated capacity x ``mpt_oversize``
      / (transformers x substations), rounded to 10 MW;
    * topside mass = ``topside_t_per_mw`` x transformer MW + ``topside_fixed_t``;
    * substructure (jacket) mass = ``substructure_mass_ratio`` x topside mass,
      pile mass = ``pile_mass_coefficient`` x substructure mass ^
      ``pile_mass_exponent``.

    Items driven by a quantity (transformer MW, reactor MW, switchgear count,
    topside and substructure tonnes) are labelled bottom-up. The lump sums per
    substation (topside design, ancillary systems) and the land assembly
    factor are labelled allowance.
    """
    n_ss = int(d.get("num_substations") or math.ceil(capacity_mw / d["mw_per_substation"]))
    n_mpt = math.ceil(capacity_mw / (d["mpt_max_mw"] * n_ss))
    rating = round(capacity_mw * d["mpt_oversize"] / (n_mpt * n_ss) / 10.0) * 10.0
    mpt_mw = rating * n_mpt  # per substation
    topside_t = d["topside_t_per_mw"] * mpt_mw + d["topside_fixed_t"]
    sub_t = d["substructure_mass_ratio"] * topside_t
    pile_t = d["pile_mass_coefficient"] * sub_t ** d["pile_mass_exponent"]
    switchgear = n_mpt * d["switchgear_usd_each"]
    shunt = d["shunt_fraction_of_mpt_mw"] * mpt_mw * d["shunt_usd_per_mw"]
    ancillary = d["backup_generator_usd"] + d["workspace_usd"] + d["other_ancillary_usd"]
    per_ss = [
        ("Substation transformers", mpt_mw * d["mpt_usd_per_mw"], "bottom-up"),
        ("Substation shunt reactors", shunt, "bottom-up"),
        ("Substation switchgear", switchgear, "bottom-up"),
        ("Substation topside structure", topside_t * d["topside_usd_per_t"], "bottom-up"),
        ("Substation substructure", sub_t * d["substructure_usd_per_t"]
         + pile_t * d["pile_usd_per_t"], "bottom-up"),
        (TOPSIDE_DESIGN_ALLOWANCE, d["topside_design_usd"], "allowance"),
        ("Substation ancillary systems", ancillary, "allowance"),
        ("Substation land assembly", d["land_assembly_factor"] * (switchgear + shunt + ancillary),
         "allowance"),
    ]
    return {"substations": n_ss, "transformers_per_substation": n_mpt,
            "transformer_rating_mw": rating, "topside_mass_t": topside_t,
            "substructure_mass_t": sub_t, "pile_mass_t": pile_t,
            "lines": [{"line": name, "usd": n_ss * usd, "basis": basis} for name, usd, basis in per_ss]}


def port_months(campaign: list[dict], operations: list[str]) -> float:
    """Months of port use: elapsed time of the named operations / (8760 h / 12).

    As ORBIT ``InstallPhase.port_costs``, where each monopile and turbine
    installation phase rents the port for its whole duration.
    """
    for _i, _row in enumerate(campaign):
        _v.non_negative(f"campaign[{_i}].elapsed_days", _row["elapsed_days"])
    days = sum(c["elapsed_days"] for c in campaign if c["operation"] in operations)
    return days * 24.0 / (8760.0 / 12.0)


def crew_costs(c: dict, *, programme_days: float, export_circuits: int,
               operation_days: dict[str, float] | None = None) -> list[dict]:
    """Crew hours and cost for work the vessel day rates do not cover.

    ``c`` holds ``labour_usd_per_hour`` (employer cost per hour worked) and one
    block per crew. A block that is absent is not priced:

    * ``port``: ``persons`` at ``hours_per_year`` full time over the programme;
    * ``onshore_cable``: ``persons`` x ``hours_per_day`` x route length x days
      per km, where days per km = 1000 / ``trench_m_per_day`` +
      ``pulling_days_per_km`` + ``splicing_days_per_km``;
    * ``landfall``: ``persons`` x ``hours_per_week`` x (``rig_up_weeks`` +
      ``drilling_weeks_per_circuit`` x circuits + ``rig_down_weeks``);
    * ``offshore_technicians``: {operation: {persons, hours_per_day}} for
      people carried in addition to the crew in the vessel day rate.
    """
    hours: dict[str, float] = {}
    if c.get("port"):
        p = c["port"]
        hours["Port crew"] = p["persons"] * p["hours_per_year"] * programme_days * 24.0 / 8760.0
    if c.get("onshore_cable"):
        p = c["onshore_cable"]
        days_per_km = 1000.0 / p["trench_m_per_day"] + p["pulling_days_per_km"] + p["splicing_days_per_km"]
        hours["Onshore cable crew"] = p["persons"] * p["hours_per_day"] * p["route_km"] * days_per_km
    if c.get("landfall"):
        p = c["landfall"]
        weeks = p["rig_up_weeks"] + p["drilling_weeks_per_circuit"] * export_circuits + p["rig_down_weeks"]
        hours["Landfall crew"] = p["persons"] * p["hours_per_week"] * weeks
    for name, p in (c.get("offshore_technicians") or {}).items():
        if name not in (operation_days or {}):
            raise ValueError(f"offshore_technicians names an unknown operation {name!r}")
        hours[f"Offshore technicians: {name}"] = p["persons"] * p["hours_per_day"] * operation_days[name]
    return [{"line": k, "hours": float(h), "usd": float(h * c["labour_usd_per_hour"])} for k, h in hours.items()]


def installation_comparison(campaign: list[dict], cost: dict, r: dict, ref: dict) -> dict:
    """Installation cost by component beside a published breakdown, USD/kW.

    ``ref["components"]`` maps a component to ``usd_per_kw`` and the campaign
    ``operations`` it covers. Vessel time of those operations is compared with
    the published value. Mobilisation, port and crews are listed on their own,
    because the published breakdown does not say where it carries them.
    """
    kw = cost["total_usd"] / cost["total_usd_per_kw"]
    f = r.get("rate_year_factor", 1.0)
    days: dict[str, dict[str, float]] = {}
    for entry in campaign:
        totals = days.setdefault(entry["operation"], {})
        for vessel, duration in entry["vessel_days"].items():
            totals[vessel] = totals.get(vessel, 0.0) + duration

    def vessel_cost(op: str) -> float:
        return sum(n * r["day_rate_usd"][v] for v, n in days[op].items()) * f / kw

    rows = []
    for name, x in ref["components"].items():
        own = sum(vessel_cost(op) for op in x["operations"])
        rows.append({"component": name, "vessel_time_usd_per_kw": own,
                     "published_usd_per_kw": x["usd_per_kw"], "difference_usd_per_kw": own - x["usd_per_kw"]})
    vessels = {v for d in days.values() for v in d}
    mob = sum(mobilisation_days(v, r) * r["day_rate_usd"][v] for v in vessels) * f / kw
    other = {x["line"]: x["usd_per_kw"] for x in cost["lines"]
             if x["group"] == "installation" and x["line"] != "Installation vessels"}
    total = cost["groups_usd_per_kw"]["installation"]
    outside = sum(other.get(k, 0.0) for k in ref.get("lines_outside_published_scope", []))
    published = sum(x["usd_per_kw"] for x in ref["components"].values())
    return {"components": rows, "mobilisation_usd_per_kw": mob, "other_lines_usd_per_kw": other,
            "total_usd_per_kw": total, "total_in_published_scope_usd_per_kw": total - outside,
            "published_total_usd_per_kw": published,
            "difference_usd_per_kw": total - outside - published, "source": ref["source"]}


def lcoe_fcr(capex_usd_per_kw: float, opex_usd_per_kw_yr: float, net_mwh_per_mw_yr: float,
             fcr: float) -> float:
    """Levelised cost, USD/MWh, by the fixed charge rate method."""
    _v.non_negative("capex_usd_per_kw", capex_usd_per_kw)
    _v.non_negative("opex_usd_per_kw_yr", opex_usd_per_kw_yr)
    _v.positive("net_mwh_per_mw_yr", net_mwh_per_mw_yr)
    _v.non_negative("fcr", fcr)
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
