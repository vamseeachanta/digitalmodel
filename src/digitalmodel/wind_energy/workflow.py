"""Bottom-up fixed-bottom wind farm workflow: metocean to energy to cost.

Chain::

    hourly buoy wind and waves --> hub height wind (atmosphere)
        --> Weibull and direction statistics (resource)
        --> turbine curve at site density (power_curve)
        --> farm layout and wake losses, hour by hour (wake)
        --> net energy after other losses
        --> monopile screening from rotor thrust and the design wave (waves, monopile)
        --> installation campaign from the hourly sea states (installation)
        --> bottom-up capital cost and levelised cost (costing)

Run the packaged reference case::

    python -m digitalmodel.wind_energy --out results.json

Every input sits in the YAML config with its source. Screening level only.
"""

from __future__ import annotations

import csv
import gzip
import json
import math
from datetime import datetime, timedelta
from pathlib import Path
from typing import Any

import numpy as np
import yaml

from digitalmodel.common import validate as _v

from . import atmosphere, resource
from .evidence import input_evidence
from .costing import (
    capital_cost,
    component_rates,
    crew_costs,
    installation_comparison,
    lcoe_discounted,
    lcoe_fcr,
    offshore_substation,
    port_months,
    string_cable_length_km,
)
from .installation import (
    Operation,
    fill_short_gaps,
    scour_port_hours_per_pile,
    scour_rock_mass_t,
    simulate_operation,
)
from .monopile import SupportInputs, WindLoadInputs, arany_wind_cases, size_monopile
from .monopile_checks import check_inputs, size_tapered_monopile
from .power_curve import DATA_DIR, HOURS_PER_YEAR, PowerCurve
from .wake import farm_table, grid_layout

REFERENCE_CONFIG = (Path(__file__).resolve().parents[1] / "base_configs" / "modules"
                    / "wind_energy" / "fixed_bottom_reference.yml")


def load_metocean(path) -> dict[str, np.ndarray]:
    """Read an hourly csv(.gz) with time_utc, wspd_ms, wdir_deg, wvht_m, dpd_s."""
    path = Path(path)
    if not path.is_absolute():
        path = DATA_DIR / path
    opener = gzip.open if path.suffix == ".gz" else open
    with opener(path, "rt") as fh:
        rows = list(csv.DictReader(fh))

    def col(name):
        return np.array([float(r[name]) if r[name] not in ("", None) else np.nan for r in rows])

    return {"time": np.array([r["time_utc"] for r in rows]), "wspd": col("wspd_ms"),
            "wdir": col("wdir_deg"), "hs": col("wvht_m"), "tp": col("dpd_s")}


def load_config(path=None) -> dict:
    return yaml.safe_load(Path(path or REFERENCE_CONFIG).read_text(encoding="utf-8"))


REFERENCE_BASIS = "reference"


def _merge(base: dict, over: dict) -> dict:
    out = dict(base)
    for k, v in over.items():
        out[k] = _merge(base[k], v) if isinstance(v, dict) and isinstance(base.get(k), dict) else v
    return out


def cost_bases(config: dict | None = None) -> list[str]:
    """Names of the cost bases a case offers; ``reference`` is always first."""
    cfg = config or load_config()
    return [REFERENCE_BASIS] + [k for k in cfg.get("cost_bases", {}) if k != REFERENCE_BASIS]


def apply_cost_basis(config: dict, basis: str | None) -> dict:
    """Return the case with the named cost basis merged in.

    ``reference`` (the default) returns the case unchanged. Any other name
    must be a key of ``cost_bases`` in the case; its ``rates``,
    ``installation`` and other sections are merged over the case.
    """
    if basis in (None, REFERENCE_BASIS):
        return config
    bases = config.get("cost_bases", {})
    if basis not in bases:
        raise ValueError(f"unknown cost basis {basis!r}; choose from {cost_bases(config)}")
    over = {k: v for k, v in bases[basis].items() if k not in ("description", "sources")}
    return _merge(config, over)


def resource_bases(config: dict | None = None) -> list[str]:
    """Names of the wind resource bases a case offers; ``reference`` is always first."""
    cfg = config or load_config()
    return [REFERENCE_BASIS] + [k for k in cfg.get("resource_bases", {}) if k != REFERENCE_BASIS]


def _resource_basis(config: dict, basis: str | None) -> dict | None:
    if basis in (None, REFERENCE_BASIS):
        return None
    bases = config.get("resource_bases", {})
    if basis not in bases:
        raise ValueError(f"unknown resource basis {basis!r}; choose from {resource_bases(config)}")
    return bases[basis]


def _wind_records(met):
    ok = np.isfinite(met["wspd"]) & (np.isfinite(met["wdir"]) | (met["wspd"] == 0.0))
    calm = ~np.isfinite(met["wdir"][ok])
    return ok, met["wspd"][ok], np.where(calm, 0.0, met["wdir"][ok]), calm


def _energy_wind(rb: dict, hub: float, shear: dict):
    """Hub height wind of a resource basis: (time, measured speed, hub speed, direction).

    Calm hours (speed 0, no direction) are kept: they produce no power in any
    direction, so they enter the energy average with direction 0. They are
    left out of the sector frequencies.
    """
    met = load_metocean(rb["metocean_file"])
    ok, u, d, calm = _wind_records(met)
    u_hub = atmosphere.extrapolate(u, rb["anemometer_height_m"], hub, method=shear["method"],
                                   **{k: v for k, v in shear.items() if k != "method"})
    u_hub = u_hub * rb.get("long_term_factor", 1.0)
    return met["time"][ok], u, u_hub, d, calm


def _r(x, n=3):
    return float(round(float(x), n))


def _round_all(x, n=4):
    """Round every float in nested dicts and lists."""
    if isinstance(x, dict):
        return {k: _round_all(v, n) for k, v in x.items()}
    if isinstance(x, list):
        return [_round_all(v, n) for v in x]
    return _r(x, n) if isinstance(x, float) else x


def run(config: dict | None = None, cost_basis: str | None = None,
        resource_basis: str | None = None) -> dict[str, Any]:
    """Run the whole chain; returns a JSON-serialisable result.

    ``cost_basis`` selects a named basis from ``cost_bases`` in the case
    (see :func:`apply_cost_basis`). The default, ``reference``, gives the
    published reference results unchanged.

    ``resource_basis`` selects a named wind record from ``resource_bases``
    in the case. It replaces the wind of the energy calculation only; the
    foundation and the installation campaign keep the case's own metocean
    year, where wind and waves are paired hour by hour. The result then
    carries a ``resource_basis`` section with the energy, capacity factor
    and levelised cost of every calendar year of the record.
    """
    cfg = apply_cost_basis(config or load_config(), cost_basis)
    rb = _resource_basis(cfg, resource_basis)
    site, tur, farm, loss = cfg["site"], cfg["turbine"], cfg["farm"], cfg["losses"]
    met = load_metocean(site["metocean_file"])

    # --- 1. resource at measurement height and at hub height -------------
    # Only the installation year needs an unbroken hourly index.
    times = [datetime.fromisoformat(t.replace("Z", "+00:00")) for t in met["time"]]
    if any(b - a != timedelta(hours=1) for a, b in zip(times, times[1:])):
        raise ValueError("installation metocean timestamps must be consecutive hours")
    ok_w, u_meas, d_meas, calm = _wind_records(met)
    curve0 = PowerCurve.iea_15mw() if tur["table"] == "iea15mw" else PowerCurve.from_csv(
        tur["table"], tur["rotor_diameter_m"], tur["hub_height_m"])
    hub = curve0.hub_height_m
    shear = site["shear"]
    u_hub = atmosphere.extrapolate(u_meas, site["anemometer_height_m"], hub,
                                   method=shear["method"], **{k: v for k, v in shear.items() if k != "method"})
    u_hub = u_hub * site.get("long_term_factor", 1.0)
    wb_meas = resource.fit_weibull_mle(u_meas)
    wb_hub = resource.fit_weibull_mle(u_hub)
    sectors = resource.sector_frequencies(d_meas[~calm], 12)
    # wind of the energy calculation: the case's own year unless a resource basis is chosen
    e_meas, e_hub, e_dir, e_time, e_calm = u_meas, u_hub, d_meas, None, None
    if rb is not None:
        e_time, e_meas, e_hub, e_dir, e_calm = _energy_wind(rb, hub, shear)
        wb_meas_e = resource.fit_weibull_mle(e_meas)
        wb_hub_e = resource.fit_weibull_mle(e_hub)
        sectors = resource.sector_frequencies(e_dir[~e_calm], 12)
    else:
        wb_meas_e, wb_hub_e = wb_meas, wb_hub

    # --- 2. turbine at site density ---------------------------------------
    rho = site.get("air_density_kg_m3", atmosphere.RHO_STANDARD)
    curve = curve0.at_density(rho) if abs(rho - curve0.rho_ref) > 1e-6 else curve0

    # --- 3. farm layout and wakes, hour by hour ---------------------------
    D = curve.rotor_diameter_m
    lay = grid_layout(farm["rows"], farm["columns"], farm["spacing_x_d"] * D, farm["spacing_y_d"] * D,
                      farm.get("rotation_deg", 0.0))
    n = lay.n
    cap_mw = n * curve.rated_kw / 1000.0
    free_p = curve.power(e_hub)  # kW per turbine
    gross_mwh = float(free_p.mean() * n * HOURS_PER_YEAR / 1000.0)
    wakes = {}
    farm_hourly_kw = {}
    for model in farm["wake_models"]:
        table = farm_table(lay, curve, model=model, k=farm["wake_k"][model],
                           direction_sigma_deg=farm.get("direction_sigma_deg", 5.0))
        p_turb = table.turbine_power(e_hub, e_dir)  # [hour, turbine]
        if rb is not None:
            farm_hourly_kw[model] = p_turb.sum(axis=1)
        waked_mwh = float(p_turb.sum(axis=1).mean() * HOURS_PER_YEAR / 1000.0)
        eff = p_turb.mean(axis=0) / free_p.mean()
        by_sector = []
        sec = resource.sector_index(e_dir, 12)
        for s in range(12):
            m = sec == s
            g = free_p[m].sum() * n
            by_sector.append(_r(100.0 * (1.0 - p_turb[m].sum() / g), 2) if g > 0 else 0.0)
        wakes[model] = {"waked_mwh": waked_mwh, "wake_loss_pct": _r(100.0 * (1.0 - waked_mwh / gross_mwh), 2),
                        "turbine_efficiency": [_r(e, 4) for e in eff],
                        "wake_loss_by_sector_pct": by_sector}
    main = farm["wake_models"][0]
    other = 1.0
    for name, v in loss.items():
        other *= 1.0 - _v.in_range(f"losses.{name}", v, 0, 1)
    net_mwh = wakes[main]["waked_mwh"] * other
    net_cf = net_mwh / (cap_mw * HOURS_PER_YEAR)

    # --- 4. monopile screening --------------------------------------------
    fd = cfg["foundation"]
    u_grid = np.linspace(curve.cut_in, curve.cut_out, 2000)
    peak_thrust = float(curve.thrust_kn(u_grid, rho).max())
    u_rated = float(u_grid[np.argmax(curve.power(u_grid) >= 0.999 * curve.rated_kw)])
    wind_cases = arany_wind_cases(WindLoadInputs(
        rho_air=rho, rotor_diameter_m=D, rated_speed_ms=u_rated,
        ct_rated=float(curve.thrust_coefficient(u_rated)), hub_weibull_k=wb_hub.k, hub_weibull_A=wb_hub.A,
        hub_mean_speed_ms=float(u_hub.mean()), i_ref=fd["i_ref"], length_scale_m=fd["length_scale_m"],
        rotor_rpm_max=fd["structure"]["rotor_rpm_max"]))
    load_cases = {"E-2 extreme turbulence + 50-year wave": (wind_cases["etm_kn"], fd["hs_50yr_m"], fd["tp_50yr_s"]),
                  "E-3 extreme gust + 1-year wave": (wind_cases["eog_kn"], fd["hs_1yr_m"], fd["tp_1yr_s"])}
    sup = SupportInputs(water_depth_m=site["water_depth_m"], hub_height_m=hub, load_cases=load_cases,
                        tp_mass_t=fd["tp_mass_t"], **fd["structure"])
    if fd.get("checks"):  # tapered wall, soil capacity and fatigue
        hub_wind = _hourly_hub_wind(met, ok_w, u_hub)
        running = np.where((hub_wind >= curve.cut_in) & (hub_wind <= curve.cut_out),
                           1.0 - loss.get("availability", 0.0), 0.0)
        running[~np.isfinite(hub_wind)] = running[np.isfinite(hub_wind)].mean()
        pile = size_tapered_monopile(sup, check_inputs(fd["checks"], cfg["finance"]["life_years"]),
                                     met["hs"], met["tp"], running, fd["checks"].get("diameters_m"))
    else:
        pile = size_monopile(sup)
    pile["wind_cases"] = dict(wind_cases, rated_speed_ms=u_rated)

    # --- 5. installation campaign from the hourly sea states --------------
    hs = fill_short_gaps(met["hs"])
    start = _start_index(met["time"], cfg["installation"]["start_month"])
    campaign, vessel_days = [], {}
    detailed = "installation_reference" in cfg  # extra keys; the reference output stays as published
    arr = string_cable_length_km(lay, (0.0, 0.0), farm["turbines_per_string"],
                                 farm.get("routing_factor", 1.1))
    export_circuits = math.ceil(cap_mw / cfg["electrical"]["export_circuit_mw"])
    rates = cfg["rates"]
    substation = offshore_substation(cap_mw, rates["substation_design"]) if "substation_design" in rates else None
    units = {"turbines": n, "array_cables": n, "export_circuits": export_circuits,
             "offshore_substations": substation["substations"] if substation else 0}
    ends: dict[str, int] = {}
    crane_wind = _hourly_hub_wind(met, ok_w, u_hub / site.get("long_term_factor", 1.0))  # the year's own wind
    for op in cfg["installation"]["operations"] + cfg["installation"].get("additional_operations", []):
        steps = op["steps_hours"]
        if "lay_km_per_h" in op:  # cable: lay and bury split into chunks
            length = arr["length_km"] / n if op["per"] == "array_cables" else site["export_route_km"]
            lay_h = length / _v.positive("lay_km_per_h", op["lay_km_per_h"])
            chunk = op.get("lay_chunk_hours", 24.0)
            steps = list(steps) + [chunk] * int(lay_h // chunk) + ([lay_h % chunk] if lay_h % chunk else [])
        port_hours = op.get("port_transit_hours_per_unit", 0.0)
        rock_t = None
        if op.get("rock"):  # scour protection: trips follow from the rock mass per pile
            rock_t = scour_rock_mass_t(pile["diameter_m"], op["rock"])
            port_hours = scour_port_hours_per_pile(rock_t, op["rock"])
        o = Operation(op["name"], units[op["per"]], steps, op["hs_limit_m"], op["vessel"],
                      port_hours, op.get("wind_limit_ms"))
        t0 = ends[op["after"]] if op.get("after") else start
        res = simulate_operation(hs, o, t0, wind=crane_wind)
        res["start_day"] = (t0 - start) / 24.0
        ends[o.name] = t0 + int(round(res["elapsed_days"] * 24))
        used = {o.vessel: res["elapsed_days"]}
        for v, extra_h in op.get("support_vessels", {}).items():  # on hire for the operation plus its own trip
            used[v] = res["elapsed_days"] + extra_h * o.units / 24.0
        if detailed:
            res["vessel_days"] = used
            if rock_t is not None:
                res["rock_t_per_pile"] = rock_t
        campaign.append(res)
        for v, d in used.items():
            vessel_days[v] = vessel_days.get(v, 0.0) + d
    programme_days = max(c["start_day"] + c["elapsed_days"] for c in campaign)

    # --- 6. cost ----------------------------------------------------------
    q = {"capacity_kw": cap_mw * 1000.0, "n_turbines": n, "monopile_mass_t": pile["mass_t"],
         "tp_mass_t": fd["tp_mass_t"], "array_km": arr["length_km"],
         "export_km": site["export_route_km"], "export_circuits": export_circuits,
         "vessel_days": vessel_days}
    if substation is not None:
        q["substation_lines"] = substation["lines"]
    port_ops = cfg["installation"].get("port_operations")
    if port_ops:
        q["port_months"] = port_months(campaign, port_ops)
    if "onshore_substation_usd_each" in rates:  # one onshore per offshore substation, as ORBIT
        q["onshore_substations"] = substation["substations"]
    crews = []
    if "crews" in cfg["installation"]:
        crews = crew_costs(cfg["installation"]["crews"], programme_days=programme_days,
                           export_circuits=export_circuits,
                           operation_days={c["operation"]: c["elapsed_days"] for c in campaign})
        q["crew_lines"] = crews
    benchmarks = rates.get("component_benchmarks")
    if benchmarks is not None:
        if substation is None:
            raise ValueError("component benchmarks require a substation design")
        rates = {**rates, **component_rates(rates, cfg["installation"]["crews"]["labour_usd_per_hour"])}
        # One rectangular cell per turbine includes half a spacing at each boundary.
        cell_km2 = farm["spacing_x_d"] * farm["spacing_y_d"] * (D / 1000) ** 2
        topside_t = substation["topside_mass_t"] * substation["substations"]
        component_quantities = {
            "rna_t": n * fd["structure"]["rna_mass_t"],
            "tower_t": n * fd["structure"]["tower_mass_t"],
            "topside_design_hours": topside_t * benchmarks["design_hours_per_t"],
            "lease_area_km2": n * cell_km2,
        }
        q.update(component_quantities)
        cfg = {**cfg, "rates": rates}
    cost = capital_cost(q, rates)
    if benchmarks is not None:
        cost["component_quantities"] = component_quantities
    cost["input_evidence"] = input_evidence(cfg, q)
    cost["bottom_up_share_note"] = (
        "Share classified by calculation method; evidence completeness and site applicability "
        "are not established by this share. See input_evidence."
    )
    fin = cfg["finance"]
    net_mwh_per_mw = net_mwh / cap_mw
    lcoe = lcoe_fcr(cost["total_usd_per_kw"], fin["opex_usd_per_kw_yr"], net_mwh_per_mw, fin["fcr_real"])
    lcoe_dcf = lcoe_discounted(cost["total_usd_per_kw"], fin["opex_usd_per_kw_yr"], net_cf,
                               curve.rated_kw / 1000.0, n, fin["wacc_real"], fin["life_years"])

    out = {
        "case": cfg.get("name", "wind farm"),
        "inputs_source": cfg.get("sources", {}),
        "site": {"water_depth_m": site["water_depth_m"], "export_route_km": site["export_route_km"],
                 "anemometer_height_m": site["anemometer_height_m"], "shear": site["shear"],
                 "long_term_factor": site.get("long_term_factor", 1.0)},
        "resource": {
            "records_used": int(ok_w.sum()) if rb is None else int(e_hub.size),
            "mean_speed_measured_ms": _r(e_meas.mean()),
            "weibull_measured": {"k": _r(wb_meas_e.k), "A": _r(wb_meas_e.A)},
            "mean_speed_hub_ms": _r(e_hub.mean()),
            "weibull_hub": {"k": _r(wb_hub_e.k), "A": _r(wb_hub_e.A)},
            "hub_height_m": hub,
            "sector_frequency_pct": [_r(100 * s, 2) for s in sectors],
            "air_density_kg_m3": rho,
        },
        "turbine": {"name": curve.name, "rated_mw": curve.rated_kw / 1000.0, "rotor_m": D,
                    "single_turbine_gross_cf": _r(free_p.mean() / curve.rated_kw, 4),
                    "single_turbine_gross_cf_weibull": _r(curve.aep_mwh_from_weibull(wb_hub_e)
                                                          / (curve.rated_kw / 1000.0 * HOURS_PER_YEAR), 4),
                    "peak_thrust_kn": _r(peak_thrust, 1)},
        "farm": {"turbines": n, "capacity_mw": cap_mw, "layout_x_m": [_r(x, 1) for x in lay.x],
                 "layout_y_m": [_r(y, 1) for y in lay.y], "spacing_m": [_r(farm["spacing_x_d"] * D, 1),
                                                                       _r(farm["spacing_y_d"] * D, 1)]},
        "energy": {"gross_mwh": _r(gross_mwh, 0), "gross_cf": _r(gross_mwh / (cap_mw * HOURS_PER_YEAR), 4),
                   "wakes": wakes, "main_wake_model": main,
                   "other_losses": loss, "other_loss_pct": _r(100 * (1 - other), 2),
                   "net_mwh": _r(net_mwh, 0), "net_cf": _r(net_cf, 4),
                   "net_mwh_per_mw": _r(net_mwh_per_mw, 0),
                   "total_loss_pct": _r(100 * (1 - net_mwh / gross_mwh), 2)},
        "foundation": {k: (v if not isinstance(v, float) else _r(v, 4)) for k, v in pile.items()
                       if k not in ("trials", "inputs")},
        "foundation_trials": _round_all(pile["trials"]) if fd.get("checks") else pile["trials"],
        "installation": {"start_month": cfg["installation"]["start_month"], "campaign": campaign,
                         "mobilisation_days_per_vessel": cfg["rates"].get("mobilisation_days", 0.0),
                         "programme_days": _r(programme_days, 1),
                         "vessel_days": {k: _r(v, 1) for k, v in vessel_days.items()}},
        "electrical": {"array": arr, "export_circuits": export_circuits},
        "cost": cost,
        "lcoe": {"fcr_usd_per_mwh": _r(lcoe, 1), "dcf_crosscheck_usd_per_mwh": _r(lcoe_dcf, 1),
                 "opex_usd_per_kw_yr": fin["opex_usd_per_kw_yr"], "fcr_real": fin["fcr_real"]},
    }
    if rb is not None:  # the reference output stays as published
        out["resource_basis"] = _yearly(resource_basis, rb, e_time, e_hub, e_calm, free_p, n, cap_mw,
                                        farm_hourly_kw[main], other, cost["total_usd_per_kw"], fin)
        out["site"]["resource_basis_wind"] = {"metocean_file": rb["metocean_file"],
                                              "anemometer_height_m": rb["anemometer_height_m"],
                                              "long_term_factor": rb.get("long_term_factor", 1.0)}
    if cost_basis not in (None, REFERENCE_BASIS):  # the reference output stays as published
        basis = cfg["cost_bases"][cost_basis]
        out["cost_basis"] = {"name": cost_basis, "description": basis.get("description", ""),
                             "sources": basis.get("sources", {})}
        if fd.get("checks"):
            out["foundation"] = _round_all(out["foundation"])
        if substation is not None:
            out["electrical"]["offshore_substation"] = {k: v for k, v in substation.items()
                                                        if k != "lines"}
        if port_ops:
            out["installation"]["port_operations"] = list(port_ops)
            out["installation"]["port_months"] = _r(q["port_months"], 3)
        if crews:
            out["installation"]["crews"] = crews
        if detailed:
            ref = cfg["installation_reference"]
            out["installation"]["comparison"] = installation_comparison(campaign, cost, rates, ref)
            out["installation"]["not_priced"] = ref["not_priced"]
    return out


SENSITIVITIES = {
    "Shear exponent 0.14": {"site.shear.alpha": 0.14},
    "Anemometer height 5.0 m (NDBC metadata)": {"site.anemometer_height_m": 5.0},
    "No long-term factor (2023 only)": {"site.long_term_factor": 1.0},
    "Spacing 10 D": {"farm.spacing_x_d": 10.0, "farm.spacing_y_d": 10.0},
    "Jensen wake model": {"farm.wake_models": ["jensen", "gaussian"]},
}


def _set(cfg: dict, dotted: str, value) -> None:
    keys = dotted.split(".")
    node = cfg
    for k in keys[:-1]:
        node = node[k]
    node[keys[-1]] = value


# Site keys of the energy wind that a resource basis carries itself (``_energy_wind``).
_BASIS_WIND_KEYS = {"site.anemometer_height_m": "anemometer_height_m",
                    "site.long_term_factor": "long_term_factor"}


def run_sensitivities(config: dict | None = None, cases: dict | None = None, *,
                      cost_basis: str | None = None, resource_basis: str | None = None) -> list[dict]:
    """Re-run the chain with one change at a time; key outputs per case.

    With a resource basis other than ``reference``, the energy wind reads its
    anemometer height and long-term factor from the basis, not from ``site``.
    A case key ``site.anemometer_height_m`` or ``site.long_term_factor`` is
    then set on the selected basis instead, so the change reaches the energy;
    the installation year keeps its own value, as in
    ``examples/wind_energy/multiyear_resource.py``. Such a value must be a
    finite positive real number (``validate.positive``). The default case
    "No long-term factor (2023 only)" is left out under a basis: the basis is
    itself the long-term record (factor 1.0), so that row would repeat the
    base case under a false label.
    """
    import copy

    base_cfg = apply_cost_basis(config or load_config(), cost_basis)
    basis = resource_basis if _resource_basis(base_cfg, resource_basis) is not None else None
    if cases is None:
        cases = {k: v for k, v in SENSITIVITIES.items()
                 if basis is None or "site.long_term_factor" not in v}
    out = []
    for label, changes in {"Base case": {}, **cases}.items():
        cfg = copy.deepcopy(base_cfg)
        for k, v in changes.items():
            if basis is not None and k in _BASIS_WIND_KEYS:
                v = _v.positive(k, v)
                k = f"resource_bases.{basis}.{_BASIS_WIND_KEYS[k]}"
            _set(cfg, k, v)
        r = run(cfg, resource_basis=resource_basis)
        e = r["energy"]
        out.append({"case": label, "hub_mean_ms": r["resource"]["mean_speed_hub_ms"],
                    "wake_loss_pct": e["wakes"][e["main_wake_model"]]["wake_loss_pct"],
                    "net_cf": e["net_cf"], "capex_usd_per_kw": round(r["cost"]["total_usd_per_kw"]),
                    "lcoe_usd_per_mwh": r["lcoe"]["fcr_usd_per_mwh"]})
    return out


def _yearly(name, rb, times, u_hub, calm, free_kw, n, cap_mw, farm_kw, other, capex_kw, fin) -> dict:
    """Energy, capacity factor and levelised cost of each calendar year of a resource basis.

    Each year is the mean over its valid hours, scaled to a full year; gaps
    are assumed to carry the same wind as the hours recorded.
    """
    years = np.array([int(t[:4]) for t in times])
    rows = []
    for y in np.unique(years):
        m = years == y
        net_mwh_y = float(farm_kw[m].mean() * HOURS_PER_YEAR / 1000.0) * other
        gross_y = float(free_kw[m].mean() * n * HOURS_PER_YEAR / 1000.0)
        net_cf_y = net_mwh_y / (cap_mw * HOURS_PER_YEAR)
        lcoe_y = lcoe_fcr(capex_kw, fin["opex_usd_per_kw_yr"], net_mwh_y / cap_mw, fin["fcr_real"])
        rows.append({"year": int(y), "hours": int(m.sum()), "calm_hours": int(calm[m].sum()),
                     "mean_speed_hub_ms": _r(u_hub[m].mean()), "gross_cf": _r(gross_y / (cap_mw * HOURS_PER_YEAR), 4),
                     "net_cf": _r(net_cf_y, 4), "lcoe_fcr_usd_per_mwh": _r(lcoe_y, 1),
                     "_cf": net_cf_y, "_lcoe": lcoe_y})

    def spread(key, nd):
        v = np.array([r[key] for r in rows])
        return {"mean": _r(v.mean(), nd), "std": _r(v.std(ddof=1), nd), "min": _r(v.min(), nd),
                "max": _r(v.max(), nd), "max_minus_min": _r(v.max() - v.min(), nd)}

    out = {"name": name, "description": rb.get("description", ""), "sources": rb.get("sources", {}),
           "years_used": len(rows), "hours_used": int(years.size),
           "net_cf_spread": spread("_cf", 4), "lcoe_fcr_spread_usd_per_mwh": spread("_lcoe", 1),
           "note": "Spread over calendar years (std with n - 1). Capital cost, foundation and installation "
                   "are those of the case year; only the wind of the energy calculation changes."}
    out["years"] = [{k: v for k, v in r.items() if not k.startswith("_")} for r in rows]
    return out


def _hourly_hub_wind(met, ok, u_hub) -> np.ndarray:
    """Hub height wind on the full hourly index (missing hours stay NaN)."""
    out = np.full(met["wspd"].size, np.nan)
    out[ok] = u_hub
    return out


def _start_index(times, month: int) -> int:
    for i, t in enumerate(times):
        if datetime.fromisoformat(t.replace("Z", "+00:00")).month == month:
            return i
    return 0


def main(argv=None) -> int:
    import argparse

    p = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    p.add_argument("--config", help="YAML case file (default: packaged reference case)")
    p.add_argument("--out", help="write the JSON result here")
    p.add_argument("--sensitivities", help="also run the one-at-a-time cases; write JSON here")
    p.add_argument("--cost-basis", default=REFERENCE_BASIS,
                   help="named cost basis from the case file (default: reference)")
    p.add_argument("--resource-basis", default=REFERENCE_BASIS,
                   help="named wind resource basis from the case file (default: reference)")
    a = p.parse_args(argv)
    cfg = load_config(a.config)
    res = run(cfg, cost_basis=a.cost_basis, resource_basis=a.resource_basis)
    if a.sensitivities:
        rows = run_sensitivities(cfg, cost_basis=a.cost_basis, resource_basis=a.resource_basis)
        Path(a.sensitivities).write_text(json.dumps(rows, indent=1), encoding="utf-8")
    text = json.dumps(res, indent=1, default=float)
    if a.out:
        Path(a.out).write_text(text, encoding="utf-8")
    e, c = res["energy"], res["cost"]
    print(f"{res['case']}: {res['farm']['capacity_mw']:.0f} MW, net CF {100 * e['net_cf']:.1f}%, "
          f"wake loss {e['wakes'][e['main_wake_model']]['wake_loss_pct']:.1f}%, "
          f"capex {c['total_usd_per_kw']:,.0f} USD/kW, LCOE {res['lcoe']['fcr_usd_per_mwh']:.0f} USD/MWh, "
          f"cost basis {a.cost_basis} ({100 * c['bottom_up_share']:.1f}% from quantities)")
    return 0
