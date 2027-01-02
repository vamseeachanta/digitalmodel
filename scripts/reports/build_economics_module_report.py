# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the economics module report (#8241): revision A, pipeline_cost_model;
revision B, lng_terminal_cost; revision C, lng_export_economics;
revision D, the capex_sensitivity key check (F3); revision E, the
lng_terminal_cost prediction interval; revision F, ppa_vs_grid_screen;
revision G, energy_tech_screen; revision H, the concrete bore over the
anti-corrosion coating (F4); revision I, interconnection_queue_screen and the
county name shared by two states (F10). Revision J covers matching state
and county names and the scope of the missing-county check."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/economics"
MODULE = f"{PACKAGE}/pipeline_cost_model.py"
MODULE_B = f"{PACKAGE}/lng_terminal_cost.py"
MODULE_C = f"{PACKAGE}/lng_export_economics.py"
MODULE_D = f"{PACKAGE}/ppa_vs_grid_screen.py"
MODULE_G = f"{PACKAGE}/energy_tech_screen.py"
MODULE_I = f"{PACKAGE}/interconnection_queue_screen.py"
PAYMENT_SOURCE = "https://github.com/numpy/numpy-financial/blob/v1.0.0/numpy_financial/_financial.py"
OUT = "docs/reports/modules/economics"
CHANGES = [{
    "revision": "A", "date": "2026-12-26",
    "change": (
        "Initial module report on pipeline_cost_model: public API inventory, "
        "a synthetic 24 m pipe priced by hand through the steel, coating and "
        "weld base and the eight installed-cost categories, and a wall "
        "thickness sweep. estimate_pipeline_capex dropped a mobilisation_cost "
        "given without the vessel inputs, and a tie_in_ends given without a "
        "per-end cost, so the total left out an input the caller supplied "
        "(F1, F2); both now raise ValueError."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": (
        "Adds lng_terminal_cost: public API inventory and a synthetic reference "
        "class of ten projects built on chosen multipliers, so that the fit, the "
        "10 mtpa estimate, the scale exponent, the exclusions and the overrun "
        "quantiles are checked by hand. load_reference_class read a NaN or "
        "infinite capacity, and a NaN, zero or negative cost or escalation "
        "factor, as given, so the fit returned NaN coefficients or a log domain "
        "error that named no row (F5); it now raises ValueError naming the "
        "project and the column."
    ),
}, {
    "revision": "C", "date": "2026-12-26",
    "change": (
        "Adds lng_export_economics. A synthetic cargo loses money and a lower "
        "fee misses discounted recovery. F6 rejects invalid cited values, "
        "partial grid inputs and out-of-range shares. F7 bounds payback by "
        "the contract, including zero-rate discounting. F8 withholds margin "
        "when a route omits port costs."
    ),
}, {
    "revision": "D", "date": "2026-12-26",
    "change": (
        "Fixes F3: capex_sensitivity passed case keys through, so a misspelt "
        "key such as vesel_day_rate raised TypeError from "
        "estimate_pipeline_cost. A key that neither estimate_pipeline_capex "
        "nor estimate_pipeline_cost accepts now raises ValueError naming the "
        "key and the case index."
    ),
}, {
    "revision": "E", "date": "2026-12-27",
    "change": (
        "Checks the lng_terminal_cost prediction interval by hand on a case with "
        "known residuals: six one-factor rows and four base rows with residuals "
        "+0.1, -0.1, +0.1, -0.1 leave 2 degrees of freedom, s^2 = 0.02 and a "
        "prediction variance of 0.025 at the base case. With the closed-form "
        "Student t on 2 degrees of freedom (1.885618 at 0.9) the 80 % interval "
        "is 742.196 to 1347.354 USD/tpa about 1000 USD/tpa. No code change."
    ),
}, {
    "revision": "F", "date": "2026-12-27",
    "change": (
        "Adds ppa_vs_grid_screen: public API inventory and a synthetic two-year "
        "contract checked by hand (levelised 88 / 2.1 = 41.905 USD/MWh against a "
        "50 USD/MWh grid, a 62.5 % hourly match and 10 t CO2e avoided). "
        "levelised_escalating_price returned NaN or inf where its direct sums "
        "overflowed, for example 240 USD/MWh by the geometric series returned as "
        "NaN for 2000 years at 50 % and 60 % (F9). It now takes the same ratio in "
        "log space, and a levelised price above the largest float raises ValueError."
    ),
}, {
    "revision": "G", "date": "2026-12-27",
    "change": (
        "Adds energy_tech_screen: public API inventory and a synthetic plant checked "
        "by hand at a zero cost of capital (CRF 1 / 20, (60 + 27.6) / 4.38 = 20 USD/MWh "
        "of capital and fixed O&M, 3 variable and 7.5 x 4 = 30 fuel: 53.000 USD/MWh), "
        "with the capacity-factor and WACC sensitivity rows (43.000 to 73.000 USD/MWh). "
        "No code change; the review found no defect."
    ),
}, {
    "revision": "H", "date": "2026-12-27",
    "change": (
        "Fixes F4: estimate_pipeline_capex placed the concrete coat on the steel OD, "
        "leaving out the anti-corrosion coating. The new optional "
        "anticorrosion_coating_thickness_m sets the concrete bore to OD + 2 t_ac: on the "
        "synthetic 1.0 m pipe, 0.1 m of concrete over a 0.005 m coat is "
        "pi x 0.1 x 1.11 x 24 = 8.369 m3 against 8.294 m3 on the bare OD. Unset, it is "
        "0 and every earlier result is unchanged; given without the concrete group, "
        "or negative or not finite, it is refused."
    ),
}, {
    "revision": "I", "date": "2026-12-27",
    "change": (
        "Adds interconnection_queue_screen: public API inventory and a synthetic "
        "queue of eight records checked by hand (five solar matches, withdrawal share "
        "2 / 3 of exited entries, median study duration 365 days from 365, 365 and "
        "547, remaining headroom 500 - 370 = 130 MW). Fixes F10: a county name found "
        "in two states of the ISO was screened as one place, so active requests of "
        "both states were taken off one headroom with no warning. The screen now "
        "warns and leaves headroom not established; every other result is unchanged."
    ),
}, {
    "revision": "J", "date": "2026-12-29",
    "change": (
        "The county ambiguity check now includes a county with the same name as "
        "its state. Two active requests of 10 and 20 MW in different states "
        "previously left 70 MW against 100 MW. Headroom is now not established. "
        "The method explains why a missing county still permits statewide totals."
    ),
}]
SOURCES = [
    MODULE,
    MODULE_B,
    MODULE_C,
    MODULE_D,
    MODULE_G,
    MODULE_I,
    "src/digitalmodel/common/limits.py",
    "src/digitalmodel/field_development/lng_train_energy.py",
    "tests/field_development/test_lng_export_economics.py",
    "scripts/reports/build_economics_module_report.py",
    "tests/reporting/test_economics_module_report.py",
    "tests/field_development/test_pipeline_cost_model.py",
    "tests/field_development/test_lng_terminal_cost.py",
    "tests/field_development/test_lng_terminal_cost_interval_8241.py",
    "tests/field_development/test_ppa_vs_grid_screen_8068.py",
    "tests/field_development/test_energy_tech_screen_8068.py",
    "tests/field_development/test_interconnection_queue_screen_8068.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "PipelineCostInputs": ("Snapshot of the base inputs.", "Frozen record of SI geometry, rates, currency label and provenance."),
    "PipelineCostEstimate": ("-", "Steel mass [kg], coating area [m²], weld count, steel, coating and weld/NDT cost, total and cost per metre [currency], units and category status."),
    "estimate_pipeline_cost": ("Length, OD, wall, joint length [m]; density [kg/m³]; rates per kg, per m² and per weld; currency; provenance.", "PipelineCostEstimate."),
    "CAPEX_CATEGORIES": ("-", "The eight installed-cost category names."),
    "PipelineCapexEstimate": ("-", "Per-category cost or None, total and cost per km over evaluated categories, lay days."),
    "estimate_pipeline_capex": ("Base inputs; optional concrete, vessel, survey, shore-approach and tie-in groups.", "PipelineCapexEstimate."),
    "capex_sensitivity": ("Override dicts; common inputs.", "List of (case, PipelineCapexEstimate)."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a market price.
BASE = {
    "length_m": 24.0, "outer_diameter_m": 1.0, "wall_thickness_m": 0.1,
    "steel_density_kg_m3": 1000.0, "steel_rate_per_kg": 2.0,
    "coating_rate_per_m2": 3.0, "joint_length_m": 12.0,
    "weld_ndt_rate_per_weld": 100.0, "currency": "USD",
    "input_provenance": "Synthetic inputs for the #8241 module report",
}
CATEGORIES = {
    "concrete_thickness_m": 0.1, "concrete_rate_per_m3": 10.0,
    "vessel_day_rate": 1000.0, "lay_rate_m_per_day": 12.0, "mobilisation_cost": 500.0,
    "survey_fixed_cost": 50.0, "survey_rate_per_km": 1000.0,
    "shore_approach_cost": 700.0, "tie_in_cost_per_end": 300.0,
}
SWEEP_WALL_M = [0.025, 0.05, 0.1, 0.2]
INPUTS = {"base": BASE, "categories": CATEGORIES, "sweep_wall_m": SWEEP_WALL_M}

INVENTORY_B = {
    "REFERENCE_CAPACITY_MTPA": ("-", "Capacity of the base case, 10 mtpa."),
    "REGIONS": ("-", "north_america, australia, other."),
    "SCOPES": ("-", "Cost scope classes of a reference row."),
    "CONCEPTS": ("-", "onshore, nearshore, floating."),
    "FACTORS": ("-", "Factor name to label, in design-matrix order after the intercept."),
    "ReferenceProject": ("-", "One reference row: capacity [mtpa], costs [USD mm], escalation factor, growth [%]."),
    "ProjectSpec": ("Capacity [mtpa], region, brownfield, floating, scope.", "A project to estimate."),
    "UnitCostModel": ("-", "Coefficients of ln(USD per tpa), errors, fit statistics, used and excluded rows."),
    "Estimate": ("-", "Median and interval unit cost [USD/tpa] and total [USD bn]."),
    "OverrunReference": ("-", "Growth after FID [%] of completed projects and its quantiles."),
    "AtCompletion": ("-", "Sanction cost and its outcomes at the growth quantiles [USD bn]."),
    "load_reference_class": ("CSV path.", "List of ReferenceProject."),
    "fit_unit_cost_model": ("Projects; escalate flag.", "UnitCostModel."),
    "estimate": ("Model, ProjectSpec, confidence.", "Estimate."),
    "overrun_reference": ("Projects, regions, label.", "OverrunReference."),
    "at_completion": ("Sanction cost [USD bn], OverrunReference.", "AtCompletion."),
    "SensitivityBar": ("-", "One factor's low and high total [USD bn]."),
    "sensitivity": ("Model, ProjectSpec, ranges and adders.", "Bars ranked by swing."),
    "factor_table": ("Model, projects, confidence.", "Multiplier, range and support per factor."),
    "TYPICAL": ("-", "The 10 mtpa North American greenfield base case."),
    "VARIANTS": ("-", "Five variants of the base case."),
    "REGION_SCOPE": ("-", "Scope used when the region changes in the sensitivity."),
    "worked_example": ("Projects; pipeline share; confidence.", "Everything the article shows, as data."),
    "main": ("Command-line arguments.", "Exit code; prints the fit and the typical estimate."),
}
# [H] synthetic multipliers on a base of 1000 USD/tpa; not a market cost.
LNG_TRUE = {"base": 1000.0, "brownfield": 0.75, "floating": 1.25,
            "integrated_upstream": 1.5, "scope_unknown": 0.9, "australia": 2.0,
            "other_region": 1.6, "log_capacity": -0.25}
# id, region, development type, concept, scope, capacity [mtpa], escalation, growth [%]
LNG_ROWS = [
    ("s01", "north_america", "greenfield", "onshore", "liquefaction_plant", 10.0, 1.0, 0.0),
    ("s02", "north_america", "greenfield", "onshore", "liquefaction_plant", 20.0, 1.25, 10.0),
    ("s03", "north_america", "brownfield", "onshore", "liquefaction_plant", 10.0, 1.0, 20.0),
    ("s04", "north_america", "greenfield", "floating", "liquefaction_plant", 10.0, 1.0, 30.0),
    ("s05", "north_america", "greenfield", "onshore", "integrated_upstream", 10.0, 1.0, 40.0),
    ("s06", "north_america", "greenfield", "onshore", "unknown", 10.0, 1.0, None),
    ("s07", "australia", "greenfield", "onshore", "liquefaction_plant", 10.0, 1.0, None),
    ("s08", "other", "greenfield", "onshore", "liquefaction_plant", 10.0, 1.0, None),
    ("s09", "australia", "greenfield", "onshore", "integrated_upstream", 5.0, 1.0, None),
    ("s10", "other", "brownfield", "onshore", "liquefaction_plant", 20.0, 1.0, None),
]
LNG_EXCLUDED = [  # id, scope, development type, FID cost given
    ("x01", "epc_only", "greenfield", True),
    ("x02", "liquefaction_plant", "greenfield", False),
    ("x03", "liquefaction_plant", "", True),
]


INVENTORY_C = {
    "annual_output_mmbtu": ("Capacity [mtpa], energy [MMBtu/t], utilisation fraction.", "Output [MMBtu/y]."),
    "OperatingCost": ("-", "Fuel, fixed, power and total [USD/MMBtu], fixed [USD/y], fuel fraction."),
    "operating_cost": ("Gas and O&M [USD/MMBtu], fuel fraction, output [MMBtu/y], optional grid [USD/MWh, kWh/t, MMBtu/t].", "OperatingCost."),
    "cargo_mmbtu": ("Volume [m³], fill fraction, density [kg/m³], energy [MMBtu/t].", "Loaded energy [MMBtu]."),
    "shipping_cost_per_mmbtu": ("Load [MMBtu], charter [USD/day], days each way, daily loss fraction, ports [USD], FOB [USD/MMBtu].", "Freight [USD/MMBtu delivered] and delivered energy [MMBtu]."),
    "CargoEconomics": ("-", "Route, energies [MMBtu], unit costs, price and margin [USD/MMBtu], values [USD]."),
    "cargo_economics": ("Route, shipping inputs, gas, fixed fee and destination price [USD/MMBtu], gas multiplier.", "CargoEconomics."),
    "simple_payback_years": ("Capital [USD], cash [USD/y].", "Unbounded simple payback [y]."),
    "discounted_payback_years": ("Capital [USD], cash [USD/y], rate, horizon [y].", "Interpolated discounted payback [y] or infinity."),
    "breakeven_fee_usd_per_mmbtu": ("Capital [USD], contract [MMBtu/y], fixed cost [USD/y], rate, term [y].", "Required fee [USD/MMBtu]."),
    "Payback": ("-", "Capital [USD], contract [MMBtu/y], annual flows [USD/y], rate, recovery times [y], cumulative cash [USD bn]."),
    "payback": ("Capital [USD], volume [MMBtu/y], fee [USD/MMBtu], fixed cost [USD/y], rate, term [y].", "Payback."),
    "run_inputs": ("Cited plant, price, ship, route and fee records.", "Inputs, energy, costs, sales, margins, fees and payback."),
    "main": ("Input JSON and optional output path.", "Summary, optional JSON and exit code."),
}


def calculate_export():
    """H8 to H10 use assumed inputs. P checks only the annuity component."""
    from digitalmodel.economics.lng_export_economics import breakeven_fee_usd_per_mmbtu, run_inputs

    def cited(value):
        return {"value": value, "source": "assumed [H], revision C"}

    def group(**values):
        return {key: cited(value) for key, value in values.items()}

    case = run_inputs({
        "plant": group(capacity_mtpa=2, utilisation=0.8, mmbtu_per_tonne=50,
                       capex_usd=144e6, fuel_share_of_feed=0.2, om_usd_per_mmbtu=0.375,
                       contracted_share=0.75, contract_years=2, discount_rate=0.25),
        "prices": group(henry_hub_usd_per_mmbtu=4, hh_multiplier=1.125, fixed_fee_usd_per_mmbtu=2.5),
        "ship": group(cargo_m3=100000, fill=0.8, lng_density_kg_m3=500,
                      charter_usd_per_day=100000, boil_off_per_day=0.01),
        "routes": [{"name": "Synthetic voyage", **group(
            one_way_days=1, port_and_canal_usd=56000, destination_price_usd_per_mmbtu=7.1)}],
        "fee_cases": [cited(2.5), cited(2)],
    })
    for row in case["payback"]:
        for key in ("simple_years", "discounted_years"):
            if row[key] == math.inf:
                row[key] = "NO_RECOVERY_IN_TERM"
    case["payment_check_usd_per_period"] = breakeven_fee_usd_per_mmbtu(
        capex_usd=200000, contracted_mmbtu_per_year=1, fixed_opex_usd_per_year=0,
        rate=0.075 / 12, years=180)
    return case


def lng_unit_cost(region, dev, concept, scope, capacity):
    """[H] the chosen unit cost [2026 USD/tpa] of a synthetic row."""
    t = LNG_TRUE
    m = t["base"] * (capacity / 10.0) ** t["log_capacity"]
    m *= t["brownfield"] if dev == "brownfield" else 1.0
    m *= t["floating"] if concept == "floating" else 1.0
    m *= {"integrated_upstream": t["integrated_upstream"], "unknown": t["scope_unknown"]}.get(scope, 1.0)
    m *= {"australia": t["australia"], "other": t["other_region"]}.get(region, 1.0)
    return m


def lng_projects():
    """The synthetic reference class, through the public ReferenceProject."""
    from digitalmodel.economics.lng_terminal_cost import ReferenceProject

    def row(pid, region, dev, concept, scope, capacity, fid_cost, escalation, growth):
        return ReferenceProject(
            project_id=pid, name=f"Synthetic {pid}", country="none", region=region,
            status="operating", fid_year=2020, capacity_mtpa=capacity, development_type=dev,
            concept=concept, scope=scope, fid_cost_usd_mm=fid_cost, latest_cost_usd_mm=None,
            escalation_to_2026=escalation, cost_growth_pct=growth,
            cost_growth_basis="latest_vs_announced" if growth is not None else "",
            schedule_slip_months=None)
    rows = [row(pid, region, dev, concept, scope, cap,
                lng_unit_cost(region, dev, concept, scope, cap) * cap / esc, esc, growth)
            for pid, region, dev, concept, scope, cap, esc, growth in LNG_ROWS]
    rows += [row(pid, "north_america", dev, "onshore", scope, 10.0,
                 10000.0 if has_cost else None, 1.0, None)
             for pid, scope, dev, has_cost in LNG_EXCLUDED]
    return rows


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026").replace("<", "\\u003c").replace(">", "\\u003e")


def tidy(value):
    """Round floats to 13 significant digits for platform-stable bytes."""
    if isinstance(value, float):
        return float(f"{value:.13g}")
    if isinstance(value, dict):
        return {k: tidy(v) for k, v in value.items()}
    if isinstance(value, list):
        return [tidy(v) for v in value]
    return value


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.economics.pipeline_cost_model import (
        capex_sensitivity, estimate_pipeline_capex, estimate_pipeline_cost)

    base = estimate_pipeline_cost(**BASE)
    capex = estimate_pipeline_capex(**CATEGORIES, **BASE)
    common = {k: v for k, v in BASE.items() if k != "wall_thickness_m"}
    sweep = capex_sensitivity([{"wall_thickness_m": w} for w in SWEEP_WALL_M], **common)
    return tidy({
        "inputs": INPUTS,
        "base": {
            "steel_mass_kg": base.steel_mass_kg, "coating_area_m2": base.coating_area_m2,
            "weld_count": base.weld_count, "steel_cost": base.steel_cost,
            "coating_cost": base.coating_cost, "weld_ndt_cost": base.weld_ndt_cost,
            "total_cost": base.total_cost, "cost_per_m": base.cost_per_m,
            "category_status": base.category_status,
        },
        "capex": {
            "breakdown": capex.breakdown, "total_cost": capex.total_cost,
            "cost_per_km": capex.cost_per_km, "lay_days": capex.lay_days,
            "category_status": capex.category_status,
        },
        "sweep": [{"wall_thickness_m": case["wall_thickness_m"],
                   "steel_mass_kg": r.base.steel_mass_kg, "total_cost": r.total_cost}
                  for case, r in sweep],
        "lng": calculate_lng(),
        "lng_interval": calculate_lng_interval(),
        "export": calculate_export(),
        "ppa": calculate_ppa(),
        "tech": calculate_tech(),
        "queue": calculate_queue(),
    })


INVENTORY_D = {
    "NOT_ESTABLISHED": ("-", "Text returned for a price or emission basis that is not named."),
    "SCREENING_NOTICE": ("-", "Screening notice returned with every result."),
    "levelised_escalating_price": ("Year-one price [USD/MWh], whole years, escalation [%/y], real discount rate [-].",
                                   "Levelised price [USD/MWh], equal energy each year."),
    "hourly_cfe_match": ("Hourly load and carbon-free supply [MWh].", "Load and matched energy [MWh], match [%]."),
    "basis_risk_band": ("Hourly node and hub prices [USD/MWh], optional settled volume [MWh].",
                        "Mean, P10, P50, P90, min and max node-minus-hub basis [USD/MWh], settlement [USD]."),
    "ppa_vs_grid_cost_screen": ("Contract and optional grid price terms, shapes [MWh], region, optional emission factor [t CO2e/MWh] and bases.",
                                "Levelised contract and grid prices and premium [USD/MWh], match, avoided t CO2e, bases and notice."),
}
# [H] revision F: synthetic contract, grid, shapes and emission factor; not market data.
PPA_INPUTS = {
    "contract_price_per_mwh": 40.0, "term_years": 2, "escalation_pct": 10.0,
    "discount_rate": 0.1, "grid_price_per_mwh": 50.0, "grid_escalation_pct": 0.0,
    "load_shape_mwh": [10.0, 10.0, 10.0, 10.0], "carbon_free_shape_mwh": [0.0, 5.0, 15.0, 20.0],
    "emission_factor_t_per_mwh": 0.4, "region": "synthetic",
}
# [H] revision F, F9: 2000 years at 50 % escalation and a 60 % real rate.
PPA_LONG = {"price_per_mwh": 40.0, "term_years": 2000, "escalation_pct": 50.0, "discount_rate": 0.6}


def calculate_ppa():
    """Revision F: the synthetic contract, its zero-rate case and the F9 long term [H]."""
    from digitalmodel.economics.ppa_vs_grid_screen import (
        levelised_escalating_price, ppa_vs_grid_cost_screen)

    screen = ppa_vs_grid_cost_screen(**PPA_INPUTS)
    keys = ("levelised_contract_usd_per_mwh", "levelised_grid_usd_per_mwh",
            "premium_over_grid_usd_per_mwh", "load_mwh", "matched_mwh", "match_pct",
            "avoided_tco2e", "price_basis", "emission_basis")
    return {"inputs": PPA_INPUTS, "screen": {k: screen[k] for k in keys},
            "zero_rate_usd_per_mwh": levelised_escalating_price(40.0, 2, 10.0, 0.0),
            "long_term": {"inputs": PPA_LONG,
                          "usd_per_mwh": round(levelised_escalating_price(**PPA_LONG), 9) + 0.0}}


INVENTORY_G = {
    "HOURS_PER_YEAR": ("-", "8760 h, the non-leap year of published capacity factors."),
    "NOT_ESTABLISHED": ("-", "Text returned for a cost basis that is not named."),
    "SCREENING_NOTICE": ("-", "Screening notice returned with every result."),
    "capital_recovery_factor": ("Real cost of capital [-], plant life [years].", "CRF [1/year]; 1 / n at a zero rate."),
    "annual_energy_mwh_per_kw": ("Capacity factor (0, 1].", "Net energy [MWh/kW per year]."),
    "fuel_cost_usd_per_mwh": ("Heat rate [MMBtu/MWh], fuel price [USD/MMBtu].", "Fuel cost [USD/MWh]."),
    "energy_tech_screen": ("Technology, capacity factor, capex [USD/kW], fixed O&M [USD/kW-yr], variable O&M and fuel [USD/MWh], WACC, life [years], optional TRL, basis and ranges.",
                           "LCOE and its four components [USD/MWh], CRF, energy, sensitivity rows, band, basis, TRL note and notice."),
}
# [H] revision G: synthetic plant at a zero cost of capital, so CRF = 1 / n exactly; not market data.
TECH_INPUTS = {
    "technology": "synthetic thermal plant", "capacity_factor": 0.5, "capex_usd_per_kw": 1200.0,
    "fixed_om_usd_per_kw_yr": 27.6, "variable_om_usd_per_mwh": 3.0, "wacc": 0.0, "life_years": 20.0,
    "trl": 6, "capacity_factor_range": (0.25, 1.0), "wacc_range": (0.0, 0.1),
}
TECH_FUEL = {"heat_rate_mmbtu_per_mwh": 7.5, "fuel_price_usd_per_mmbtu": 4.0}


def calculate_tech():
    """Revision G: the synthetic plant, its fuel cost and the sensitivity rows [H]."""
    from digitalmodel.economics.energy_tech_screen import energy_tech_screen, fuel_cost_usd_per_mwh

    fuel = fuel_cost_usd_per_mwh(**TECH_FUEL)
    out = energy_tech_screen(fuel_usd_per_mwh=fuel, **TECH_INPUTS)
    keys = ("capital_recovery_factor", "annual_energy_mwh_per_kw", "components_usd_per_mwh",
            "lcoe_usd_per_mwh", "sensitivity", "lcoe_band_usd_per_mwh", "cost_basis", "trl")
    return {"inputs": {**TECH_INPUTS, **TECH_FUEL}, "fuel_usd_per_mwh": fuel,
            "screen": {k: out[k] for k in keys}}


INVENTORY_I = {
    "NOT_ESTABLISHED": ("-", "Text returned for a basis, date or headroom that is not established."),
    "STATUSES": ("-", "active, withdrawn, operational."),
    "SCREENING_NOTICE": ("-", "Screening notice returned with every result."),
    "read_lbnl_nyiso_queue": ("Path of the May 2026 LBNL workbook (SHA-256 pinned), retrieval date.",
                              "NYISO queue records, basis and date, as keyword arguments of the screen."),
    "interconnection_queue_screen": ("ISO, state or county, requested MW, resource type, queue records [MW, dates], optional headroom [MW], basis and date.",
                                     "Counts, active MW, withdrawal shares, study durations [days] and median, remaining headroom [MW], flag, warnings and notice."),
}
# [H] revision I: synthetic queue in one ISO; not a published queue record.
QUEUE_ENTRIES = [
    {"iso": "Synthetic ISO", "state": "SY", "county": "North", "resource_type": "solar", "mw": 200.0,
     "status": "active", "queue_date": "2020-01-01"},
    {"iso": "Synthetic ISO", "state": "SY", "county": "South", "resource_type": "solar", "mw": 50.0,
     "status": "active", "queue_date": "2021-01-01", "agreement_date": "2022-01-01"},
    {"iso": "Synthetic ISO", "state": "SY", "county": "North", "resource_type": "solar", "mw": 300.0,
     "status": "withdrawn", "queue_date": "2019-01-01", "agreement_date": "2020-01-01"},
    {"iso": "Synthetic ISO", "state": "SY", "county": "South", "resource_type": "solar", "mw": 100.0,
     "status": "operational", "queue_date": "2018-01-01", "agreement_date": "2019-07-02"},
    {"iso": "Synthetic ISO", "state": "SY", "county": "North", "resource_type": "solar", "mw": 80.0,
     "status": "withdrawn", "queue_date": "2022-01-01"},
    {"iso": "Synthetic ISO", "state": "SY", "county": "South", "resource_type": "wind", "mw": 120.0,
     "status": "active", "queue_date": "2021-06-01"},
    {"iso": "Synthetic ISO", "state": "ZZ", "county": "East", "resource_type": "solar", "mw": 999.0,
     "status": "active", "queue_date": "2020-01-01"},
    {"iso": "Other ISO", "state": "SY", "county": "North", "resource_type": "solar", "mw": 999.0,
     "status": "active", "queue_date": "2020-01-01"},
]
QUEUE_CASE = {"iso": "Synthetic ISO", "state_or_county": "SY", "resource_type": "solar",
              "headroom_mw": 500.0}
# [H] revision I, F10: one county name in two states of one ISO.
QUEUE_F10 = [
    {"iso": "Synthetic ISO", "state": "SY", "county": "Twin", "resource_type": "solar", "mw": 10.0,
     "status": "active", "queue_date": "2020-01-01"},
    {"iso": "Synthetic ISO", "state": "ZZ", "county": "Twin", "resource_type": "solar", "mw": 20.0,
     "status": "active", "queue_date": "2020-01-01"},
]


def calculate_queue():
    """Revision I: the synthetic queue at 100 and 150 MW, all types, and the F10 case [H]."""
    from digitalmodel.economics.interconnection_queue_screen import interconnection_queue_screen

    keys = ("matched_entries", "active_entries", "active_mw", "withdrawn_entries",
            "withdrawal_share_of_exited", "withdrawal_share_of_matched", "study_durations_days",
            "median_study_duration_days", "active_mw_any_type", "remaining_headroom_mw",
            "headroom_flag", "queue_basis", "retrieval_date", "warnings")

    def run(mw, entries=QUEUE_ENTRIES, **overrides):
        out = interconnection_queue_screen(mw_requested=mw, queue_entries=entries,
                                           **{**QUEUE_CASE, **overrides})
        return {k: out[k] for k in keys}

    return {"inputs": {"case": QUEUE_CASE, "entries": QUEUE_ENTRIES, "f10_entries": QUEUE_F10},
            "at_100_mw": run(100.0), "at_150_mw": run(150.0),
            "all_types": run(100.0, same_resource_type_only=False),
            "f10": run(5.0, QUEUE_F10, state_or_county="Twin", headroom_mw=100.0)}


# [H] revision E: id, region, development type, concept, scope, ln(capacity / 10), residual
LNG_INTERVAL_ROWS = [
    ("f_brownfield", "north_america", "brownfield", "onshore", "liquefaction_plant", 0.0, None),
    ("f_floating", "north_america", "greenfield", "floating", "liquefaction_plant", 0.0, None),
    ("f_integrated", "north_america", "greenfield", "onshore", "integrated_upstream", 0.0, None),
    ("f_unknown", "north_america", "greenfield", "onshore", "unknown", 0.0, None),
    ("f_australia", "australia", "greenfield", "onshore", "liquefaction_plant", 0.0, None),
    ("f_other", "other", "greenfield", "onshore", "liquefaction_plant", 0.0, None),
    ("b1", "north_america", "greenfield", "onshore", "liquefaction_plant", -1.0, 0.1),
    ("b2", "north_america", "greenfield", "onshore", "liquefaction_plant", -1.0, -0.1),
    ("b3", "north_america", "greenfield", "onshore", "liquefaction_plant", 1.0, 0.1),
    ("b4", "north_america", "greenfield", "onshore", "liquefaction_plant", 1.0, -0.1),
]


def calculate_lng_interval():
    """Revision E: the prediction interval on a cell-means case with known residuals [H]."""
    import math

    from digitalmodel.economics.lng_terminal_cost import (
        ProjectSpec, ReferenceProject, estimate, fit_unit_cost_model)

    projects = []
    for pid, region, dev, concept, scope, x, e in LNG_INTERVAL_ROWS:
        capacity = 10.0 * math.exp(x)
        unit = 1500.0 if e is None else 1000.0 * math.exp(-0.25 * x + e)
        projects.append(ReferenceProject(
            project_id=pid, name=f"Synthetic {pid}", country="none", region=region,
            status="operating", fid_year=2020, capacity_mtpa=capacity, development_type=dev,
            concept=concept, scope=scope, fid_cost_usd_mm=unit * capacity, latest_cost_usd_mm=None,
            escalation_to_2026=1.0, cost_growth_pct=None, cost_growth_basis="",
            schedule_slip_months=None))
    model = fit_unit_cost_model(projects)
    base = estimate(model, ProjectSpec("base", 10.0), confidence=0.8)
    # Rounded so that round-off of order 1e-15, which differs between platforms,
    # does not reach the committed artifacts (+ 0.0 turns -0.0 into 0.0).
    def r(v, nd=10):
        return round(v, nd) + 0.0
    return {"rows": [list(row) for row in LNG_INTERVAL_ROWS], "n": model.n, "p": model.p,
            "residuals": {pid: r(e) for pid, e in model.residuals.items()},
            "residual_variance": r(model.residual_sd ** 2),
            "usd_per_tpa": r(base.usd_per_tpa, 6), "low_usd_per_tpa": r(base.low_usd_per_tpa, 6),
            "high_usd_per_tpa": r(base.high_usd_per_tpa, 6), "confidence": base.confidence}


def calculate_lng():
    """Fit, estimate and overrun quantiles of the synthetic reference class."""
    from digitalmodel.economics.lng_terminal_cost import (
        TYPICAL, VARIANTS, at_completion, estimate, fit_unit_cost_model, overrun_reference)

    projects = lng_projects()
    model = fit_unit_cost_model(projects)
    overrun = overrun_reference(projects, label="synthetic operating rows")
    typical = estimate(model, TYPICAL)
    four_trains = estimate(model, VARIANTS[2])
    return {
        "inputs": {"true": LNG_TRUE, "rows": [list(r) for r in LNG_ROWS],
                   "excluded": [list(r) for r in LNG_EXCLUDED]},
        "n": model.n, "used": list(model.used), "excluded": model.excluded,
        "base_usd_per_tpa": model.base_usd_per_tpa, "multipliers": model.multipliers(),
        "scale_exponent": model.scale_exponent(),
        "max_abs_residual_below_1e-9": max(abs(r) for r in model.residuals.values()) < 1e-9,
        "typical": {"name": TYPICAL.name, "usd_per_tpa": typical.usd_per_tpa,
                    "total_usd_bn": typical.total_usd_bn},
        "four_trains": {"name": VARIANTS[2].name, "usd_per_tpa": four_trains.usd_per_tpa,
                        "total_usd_bn": four_trains.total_usd_bn},
        "overrun": {"n": overrun.n, "quantiles": overrun.quantiles, "mean_pct": overrun.mean_pct,
                    "share_over_budget": overrun.share_over_budget},
        "at_completion_usd_bn": at_completion(typical.total_usd_bn, overrun).outcomes_usd_bn,
    }


def inventory_rows(module=MODULE, inventory=INVENTORY):
    """Bind the inventory to the module's public top-level names."""
    tree = ast.parse((ROOT / module).read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
            names.append(node.name)
        elif isinstance(node, ast.Assign):
            names += [t.id for t in node.targets if isinstance(t, ast.Name)]
    names = [n for n in names if not n.startswith("_")]
    if set(names) != set(inventory):
        raise ValueError("Public API inventory has drifted from the module")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(inventory[n][0])}</td>"
        f"<td>{html.escape(inventory[n][1])} [S]</td></tr>" for n in names)


# Scope of every module in PACKAGE; package_modules() refuses a package whose
# module files differ from these keys, so the scope text cannot go stale.
MODULE_SCOPE = {
    "energy_tech_screen": "G",
    "interconnection_queue_screen": "I",
    "lng_export_economics": "C",
    "lng_terminal_cost": "B",
    "pipeline_cost_model": "A",
    "ppa_vs_grid_screen": "F",
}
NUMBER_WORDS = ("zero", "one", "two", "three", "four", "five", "six", "seven",
                "eight", "nine", "ten", "eleven", "twelve")


def package_modules():
    """Bind the scope text to the module files of PACKAGE (not __init__.py)."""
    names = sorted(p.stem for p in (ROOT / PACKAGE).glob("*.py") if p.name != "__init__.py")
    if set(names) != set(MODULE_SCOPE):
        raise ValueError("Package module list has drifted from MODULE_SCOPE")
    return names


def count_word(n):
    return NUMBER_WORDS[n] if 0 <= n < len(NUMBER_WORDS) else str(n)


def scope_text():
    """Section 2 scope sentence and the count of modules not reviewed here."""
    names = package_modules()
    screens = [f"<code>{html.escape(n)}</code>" for n in names if MODULE_SCOPE[n] == "#8068"]
    if not screens:
        return count_word(len(names)), "Every module of the package is reviewed here.", None
    listed = screens[0] if len(screens) == 1 else ", ".join(screens[:-1]) + " and " + screens[-1]
    other = f"{count_word(len(screens))} module{'' if len(screens) == 1 else 's'}"
    return count_word(len(names)), f"{listed} is under issue #8068 and is not reviewed here.", other


def money(value):
    return "NOT_EVALUATED" if value is None else f"{value:,.3f}"


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    b, c, g = data["base"], data["capex"], data["lng"]
    li = data["lng_interval"]
    tg = data["tech"]
    ts = tg["screen"]
    tc = ts["components_usd_per_mwh"]
    tech_rows = [
        ("CRF [1/year]", ts["capital_recovery_factor"], "1 / 20 [H15]"),
        ("Energy [MWh/kW per year]", ts["annual_energy_mwh_per_kw"], "8760 × 0.5 / 1000 [H15]"),
        ("Fuel [USD/MWh]", tg["fuel_usd_per_mwh"], "7.5 × 4 [H15]"),
        ("Capital [USD/MWh]", tc["capital"], "60 / 4.38 [H15]"),
        ("Fixed O&amp;M [USD/MWh]", tc["fixed_om"], "27.6 / 4.38 [H15]"),
        ("LCOE [USD/MWh]", ts["lcoe_usd_per_mwh"], "20 + 3 + 30 [H15]"),
    ]
    tech_rows += [(f"CF {r['capacity_factor']:.2f} [USD/MWh]", r["lcoe_usd_per_mwh"], hand)
                  for r, hand in zip(ts["sensitivity"]["capacity_factor"],
                                     ("87.6 / 2.19 + 33 [H16]", "as reference [H15]", "87.6 / 8.76 + 33 [H16]"))]
    tech_rows += [(f"WACC {r['wacc']:.2f} [USD/MWh]", r["lcoe_usd_per_mwh"], hand)
                  for r, hand in zip(ts["sensitivity"]["wacc"],
                                     ("as reference [H15]", "as reference [H15]", "(1200 CRF<sub>0.1,20</sub> + 27.6) / 4.38 + 33 [H16]"))]
    tech_results = "".join(f"<tr><td>{a}</td><td>{v:,.3f}</td><td>{h}</td></tr>" for a, v, h in tech_rows)
    pp = data["ppa"]
    ps = pp["screen"]
    ppa_results = "".join(
        f"<tr><td>{label}</td><td>{value:,.3f}</td><td>{check}</td></tr>" for label, value, check in (
            ("Levelised contract [USD/MWh]", ps["levelised_contract_usd_per_mwh"], "88 / 2.1 [H12]"),
            ("Levelised grid [USD/MWh]", ps["levelised_grid_usd_per_mwh"], "50 [H12]"),
            ("Premium over grid [USD/MWh]", ps["premium_over_grid_usd_per_mwh"], "88 / 2.1 − 50 [H12]"),
            ("Load [MWh]", ps["load_mwh"], "4 × 10 [H13]"),
            ("Matched [MWh]", ps["matched_mwh"], "0 + 5 + 10 + 10 [H13]"),
            ("Hourly match [%]", ps["match_pct"], "100 × 25 / 40 [H13]"),
            ("Avoided [t CO2e]", ps["avoided_tco2e"], "25 × 0.4 [H13]"),
            ("Zero-rate levelised [USD/MWh]", pp["zero_rate_usd_per_mwh"], "(40 + 44) / 2 [H12]"),
            ("2000 years, 50 % at 60 % [USD/MWh]", pp["long_term"]["usd_per_mwh"], "40 × 16 / (8 / 3) [H14]"),
        ))
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    hand = {"steel": "4320 π", "coating": "72 π", "concrete_coating": "26.4 π",
            "weld_ndt": "1 × 100", "installation": "2 × 1000 + 500",
            "survey": "50 + 1000 × 0.024", "shore_approach": "700",
            "tie_in_commissioning": "2 × 300"}
    breakdown = "".join(
        f"<tr><td>{esc(k)}</td><td>{money(v)}</td><td>{hand[k]}</td><td>{c['category_status'][k]}</td></tr>"
        for k, v in c["breakdown"].items())
    n_modules, screens, n_other = scope_text()
    other_text = "" if n_other is None else f", and the other {n_other} of the package"
    qg = data["queue"]
    q1, q2, qa, qf = qg["at_100_mw"], qg["at_150_mw"], qg["all_types"], qg["f10"]
    queue_rows = "".join(
        f"<tr><td>{i}</td><td>{esc(e['iso'])}; {esc(e['state'])}; {esc(e['county'])}</td>"
        f"<td>{esc(e['resource_type'])}; {e['mw']:,.3f}</td><td>{esc(e['status'])}</td>"
        f"<td>{esc(e['queue_date'])}; {esc(e.get('agreement_date') or '-')}</td></tr>"
        for i, e in enumerate(qg["inputs"]["entries"], start=1))
    queue_results = "".join(
        f"<tr><td>{label}</td><td>{value}</td><td>{check}</td></tr>" for label, value, check in (
            ("Matched solar entries", q1["matched_entries"], "rows 1 to 5 [H17]"),
            ("Active solar [MW]", f"{q1['active_mw']:,.3f}", "200 + 50 [H17]"),
            ("Withdrawal share of exited", f"{q1['withdrawal_share_of_exited']:.3f}", "2 / (2 + 1) [H17]"),
            ("Withdrawal share of matched", f"{q1['withdrawal_share_of_matched']:.3f}", "2 / 5 [H17]"),
            ("Study durations [days]", ", ".join(str(d) for d in q1["study_durations_days"]), "365, 365, 365 + 182 [H17]"),
            ("Median study duration [days]", f"{q1['median_study_duration_days']:.3f}", "median of 365, 365, 547 [H17]"),
            ("Active, all types [MW]", f"{q1['active_mw_any_type']:,.3f}", "250 + 120 [H18]"),
            ("Remaining headroom [MW]", f"{q1['remaining_headroom_mw']:,.3f}", "500 − 370 [H18]"),
            ("Flag at 100 MW", esc(q1["headroom_flag"]), "100 ≤ 130 [H18]"),
            ("Flag at 150 MW", esc(q2["headroom_flag"]), "150 &gt; 130 [H18]"),
            ("All types: matched; active [MW]", f"{qa['matched_entries']}; {qa['active_mw']:,.3f}", "6; 370 [H18]"),
            ("F10: two states named Twin", esc(qf["headroom_flag"]), "SY and ZZ [H19]"),
        ))
    export = data["export"]
    route = export["routes"][0]
    base_fee, low_fee = export["payback"]
    breakeven = export["breakeven"]
    export_results = "".join(
        f"<tr><td>{label}</td><td>{money(value) if not isinstance(value, str) else esc(value)}</td>"
        f"<td>{check}</td></tr>" for label, value, check in (
            ("Output [MMBtu/y]", export["annual_mmbtu"], "80 million [H8]"),
            ("Contract [MMBtu/y]", export["contracted_mmbtu_per_year"], "60 million [H8]"),
            ("Operating cost [USD/MMBtu]", export["operating_cost"]["total_usd_per_mmbtu"], "1 + 0.375 [H8]"),
            ("Delivered energy [MMBtu]", route["delivered_mmbtu"], "2 million × 0.99 [H9]"),
            ("Landed [USD/MMBtu]", route["delivered_cost_usd_per_mmbtu"], "7 + 0.2 [H9]"),
            ("Margin [USD/MMBtu]", route["margin_usd_per_mmbtu"], "7.1 − 7.2 [H9]"),
            ("Simple fee [USD/MMBtu]", breakeven["simple_fee_usd_per_mmbtu"], "102 / 60 [H10]"),
            ("Discounted fee [USD/MMBtu]", breakeven["discounted_fee_usd_per_mmbtu"], "130 / 60 [H10]"),
            ("Base simple payback [y]", base_fee["simple_years"], "144 / 120 [H10]"),
            ("Base discounted payback [y]", base_fee["discounted_years"], "1 + 48 / 76.8 [H10]"),
            ("Lower fee simple payback [y]", low_fee["simple_years"], "144 / 90 [H10]"),
            ("Lower fee discounted payback [y]", low_fee["discounted_years"], "129.6 &lt; 144 [H10]"),
            ("Payment magnitude [USD/period]", export["payment_check_usd_per_period"], "1854.0247200054619 [P]"),
        ))
    lng_rows = "".join(
        f"<tr><td>{pid}</td><td>{region.replace('_', ' ')}</td><td>{dev}</td><td>{concept}</td>"
        f"<td>{scope.replace('_', ' ')}</td><td>{cap:.1f}</td><td>{factor:.2f}</td>"
        f"<td>{'-' if growth is None else f'{growth:.1f}'}</td></tr>"
        for pid, region, dev, concept, scope, cap, factor, growth in g["inputs"]["rows"])
    excluded = "; ".join(f"{esc(k)}: {esc(v)}" for k, v in sorted(g["excluded"].items()))
    mult = g["multipliers"]
    q = g["overrun"]["quantiles"]
    ac = g["at_completion_usd_bn"]
    lng_results = "".join(
        f"<tr><td>{esc(label)}</td><td>{value:,.3f}</td><td>{hand}</td></tr>" for label, value, hand in (
            ("Base unit cost [USD/tpa]", g["base_usd_per_tpa"], "1000"),
            ("Brownfield multiplier", mult["brownfield"], "0.75"),
            ("Floating multiplier", mult["floating"], "1.25"),
            ("Integrated upstream multiplier", mult["integrated_upstream"], "1.5"),
            ("Scope not stated multiplier", mult["scope_unknown"], "0.9"),
            ("Australia multiplier", mult["australia"], "2.0"),
            ("Other regions multiplier", mult["other_region"], "1.6"),
            ("Scale exponent m", g["scale_exponent"], "1 − 0.25 = 0.75"),
            ("Typical 10 mtpa total [USD bn]", g["typical"]["total_usd_bn"], "1000 × 10 / 1000 = 10"),
            ("20 mtpa total [USD bn]", g["four_trains"]["total_usd_bn"], "20 × 2^−0.25"),
            ("Growth P10 [%]", q["P10"], "0.4 of the way from 0 to 10 = 4"),
            ("Growth P50 [%]", q["P50"], "20"),
            ("Growth P80 [%]", q["P80"], "30 + 0.2 × 10 = 32"),
            ("Growth P90 [%]", q["P90"], "30 + 0.6 × 10 = 36"),
            ("At completion P50 [USD bn]", ac["P50"], "10 × 1.20 = 12"),
            ("At completion P90 [USD bn]", ac["P90"], "10 × 1.36 = 13.6"),
        ))
    sweep = "".join(
        f"<tr><td>{1000 * r['wall_thickness_m']:.3f}</td><td>{r['steel_mass_kg']:,.3f}</td>"
        f"<td>{r['total_cost']:,.3f}</td></tr>" for r in data["sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Economics module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Economics module report</h1>
<p>Revision A: the caller-priced pipeline cost model. Revision B covers LNG terminal costs. Revision C covers LNG export economics. Revision F covers the PPA against grid screen. Revision G covers the technology LCOE screen. Revision I covers the interconnection queue screen. Draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>The assumed export cargo has a margin of {route['margin_usd_per_mmbtu']:.3f} USD/MMBtu at a destination price of {route['destination_price_usd_per_mmbtu']:.3f} against a delivered cost of {route['delivered_cost_usd_per_mmbtu']:.3f} USD/MMBtu. The destination price would need to reach that cost to break even [H9]. Separately, the two-year liquefaction contract needs {breakeven['discounted_fee_usd_per_mmbtu']:.3f} USD/MMBtu at 25%. The assumed fee of 2.50 recovers capital in {base_fee['discounted_years']:.3f} years. At 2.00 the discounted shortfall is 14.4 million USD [H10]. Screening result. Verify with a qualified engineer before use.</p>
<p>For a synthetic 24 m pipe of 1 m outside diameter and 100.000 mm wall, <code>estimate_pipeline_cost</code> gives a steel mass of {b['steel_mass_kg']:,.3f} kg (2160 π) and an evaluated steel, coating and weld/NDT subtotal of {b['total_cost']:,.3f} USD (4392 π + 100). With all eight categories priced, <code>estimate_pipeline_capex</code> gives {c['total_cost']:,.3f} USD (4418.4 π + 3974) over {c['lay_days']:.3f} lay days. Every value equals its hand closed form in section 5 to a relative 1e-12 [H, S, T]. All rates are synthetic; the module holds no price data, and no figure here is a market estimate.</p>
<p>The code review found two defects, now fixed: <code>estimate_pipeline_capex</code> dropped a <code>mobilisation_cost</code> given without the vessel inputs, and a <code>tie_in_ends</code> given without a per-end cost, so the total left out an input the caller supplied (F1, F2). Both now raise ValueError. Two findings stay open (section 8).</p>
<p>Revision B checks <code>lng_terminal_cost</code> on a synthetic reference class of ten rows built on chosen multipliers. The fit gives back a base of {g['base_usd_per_tpa']:,.3f} USD/tpa and a scale exponent of {g['scale_exponent']:.3f}; the 10 mtpa North American greenfield case is {g['typical']['total_usd_bn']:,.3f} USD bn, and the like-for-like growth quantiles of five completed rows are P50 {q['P50']:.3f} % and P90 {q['P90']:.3f} % [H, S, T]. The review found one defect, now fixed: <code>load_reference_class</code> read a NaN or infinite capacity, and a NaN, zero or negative cost or escalation factor, as given (F5). It now raises ValueError naming the project and the column. No number in revision B is a market cost; the committed public reference class is not re-read here.</p>
<p>Revision F checks <code>ppa_vs_grid_screen</code> on a synthetic two-year contract: 40 USD/MWh escalating 10 % a year at a 10 % real rate levelises to {ps['levelised_contract_usd_per_mwh']:.3f} USD/MWh (88 / 2.1), {abs(ps['premium_over_grid_usd_per_mwh']):.3f} USD/MWh below a flat 50 USD/MWh grid price; the four-hour shapes match {ps['match_pct']:.3f} % of the load and avoid {ps['avoided_tco2e']:.3f} t CO2e at an assumed 0.4 t/MWh [H, S, T]. The review found one defect, now fixed: <code>levelised_escalating_price</code> returned NaN or inf where its direct sums overflowed, so a 2000-year term at 50 % escalation and a 60 % rate, whose geometric series gives 240 USD/MWh, came back as NaN (F9). No price or emission factor in revision F is market data.</p>
<p>Revision G checks <code>energy_tech_screen</code> on a synthetic plant at a zero cost of capital, where the capital recovery factor is 1 / 20 exactly. 1200 USD/kW of capital and 27.6 USD/kW-yr of fixed O&amp;M over 4.38 MWh/kW a year give 20 USD/MWh. With 3 USD/MWh variable O&amp;M and 7.5 × 4 = 30 USD/MWh of fuel, the LCOE is {ts['lcoe_usd_per_mwh']:.3f} USD/MWh. The capacity-factor and WACC rows span {ts['lcoe_band_usd_per_mwh']['low']:.3f} to {ts['lcoe_band_usd_per_mwh']['high']:.3f} USD/MWh [H, S, T]. The review found no defect. No cost in revision G is market data; the cost basis reads "{esc(ts['cost_basis'])}".</p>
<p>Revision I checks <code>interconnection_queue_screen</code> on a synthetic queue of eight records. Five solar records match the state; two of the three that left the queue withdrew, a share of {q1['withdrawal_share_of_exited']:.3f}, and the median study duration is {q1['median_study_duration_days']:.3f} days from three dated agreements. Active requests of all types total {q1['active_mw_any_type']:,.3f} MW, so a 500 MW headroom leaves {q1['remaining_headroom_mw']:,.3f} MW: 100 MW is within it and 150 MW exceeds it [H, S, T]. The review found one defect, now fixed: a county name found in two states of the ISO was screened as one place (F10). No queue record in revision I is published data; the queue basis reads "{esc(q1['queue_basis'])}".</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds {n_modules} modules. Revision A covers <code>pipeline_cost_model</code> (issue #1740): steel mass times a rate per kg, external coating area times a rate per m², connecting welds times a rate per weld, and optional concrete, installation, survey, shore-approach and tie-in categories [S]. A category without inputs is NOT_EVALUATED and is left out of the total, never priced at zero. Revision B covers <code>lng_terminal_cost</code>: a log-linear least-squares fit of unit cost on public LNG projects, with a prediction interval and the cost growth after FID of completed projects [S]. Revision C reviews <code>lng_export_economics</code> from plant output through delivery and fee recovery. Revision F reviews <code>ppa_vs_grid_screen</code> (issue #8068): the levelised price of an escalating contract, the hourly carbon-free match and avoided emissions, all from caller inputs [S]. Revision G reviews <code>energy_tech_screen</code> (issue #8068): the annualised levelised cost of one technology from caller costs [S]. Revision I reviews <code>interconnection_queue_screen</code> (issue #8068): counts, withdrawal shares, study durations and a headroom flag from caller queue records [S]. {screens}</p>
<h2 id="s3">3. Input basis</h2>
<p>All project inputs are synthetic and assumed [H]. Section 6 identifies the separate published annuity check [P].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Length; joint length</td><td>24; 12</td><td>m</td><td>[H]</td></tr>
<tr><td>Outside diameter; wall thickness</td><td>1000.000; 100.000</td><td>mm</td><td>[H]</td></tr>
<tr><td>Steel density</td><td>1000</td><td>kg/m³</td><td>[H]</td></tr>
<tr><td>Steel; coating; weld/NDT rate</td><td>2; 3; 100</td><td>USD/kg; USD/m²; USD/weld</td><td>[H]</td></tr>
<tr><td>Concrete thickness; rate</td><td>100.000 mm; 10</td><td>mm; USD/m³</td><td>[H]</td></tr>
<tr><td>Vessel day rate; lay rate; mobilisation</td><td>1000; 12; 500</td><td>USD/day; m/day; USD</td><td>[H]</td></tr>
<tr><td>Survey fixed; per km</td><td>50; 1000</td><td>USD; USD/km</td><td>[H]</td></tr>
<tr><td>Shore approach; tie-in per end (2 ends)</td><td>700; 300</td><td>USD</td><td>[H]</td></tr>
<tr><td>Wall sweep</td><td>25.000, 50.000, 100.000, 200.000</td><td>mm</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used in revision A, with sources. The steel density of 1000 kg/m³ is chosen for the arithmetic, not carbon steel.</p>
<p>Revision B builds each row's 2026 unit cost as 1000 USD/tpa × (capacity / 10)<sup>−0.25</sup> times the multipliers that apply: brownfield 0.75, floating 1.25, integrated upstream scope 1.5, scope not stated 0.9, Australia 2.0, other regions 1.6 [H]. The FID cost is that unit cost × capacity ÷ the escalation factor. Three further rows are excluded by design: an EPC-only scope, a row without FID cost and a row without a development type [H].</p>
<table><thead><tr><th>Row</th><th>Region</th><th>Development</th><th>Concept</th><th>Scope</th><th>Capacity [mtpa]</th><th>Escalation</th><th>Growth [%]</th></tr></thead><tbody>{lng_rows}</tbody></table>
<p class="caption">Table 3. Synthetic reference class of revision B [H]. All rows are operating; growth is latest against announced cost.</p>
<table><thead><tr><th>Export inputs</th><th>Assumed values with units</th><th>Source</th></tr></thead><tbody>
<tr><td>Capacity, utilisation, energy</td><td>2 mtpa, 80%, 50 MMBtu/t</td><td>[H8]</td></tr>
<tr><td>Fuel share, gas, O&amp;M</td><td>20%, 4 and 0.375 USD/MMBtu, no grid drive</td><td>[H8]</td></tr>
<tr><td>Volume, fill, density</td><td>100,000 m³, 80%, 500 kg/m³</td><td>[H9]</td></tr>
<tr><td>Charter, duration, boil-off, ports</td><td>100,000 USD/day, 1 day each way, 1% per laden day, 56,000 USD</td><td>[H9]</td></tr>
<tr><td>Gas multiplier, fee, destination price</td><td>1.125, 2.50 and 7.10 USD/MMBtu</td><td>[H9]</td></tr>
<tr><td>Capital, share, term, rate, lower fee</td><td>144 million USD, 75%, 2 years, 25%, 2.00 USD/MMBtu</td><td>[H10]</td></tr>
</tbody></table><p class="caption">Table 3a. Assumed export inputs chosen for arithmetic [H].</p>
<table><thead><tr><th>PPA inputs</th><th>Assumed values with units</th><th>Source</th></tr></thead><tbody>
<tr><td>Contract price, term, escalation</td><td>40 USD/MWh, 2 years, 10 %/y</td><td>[H12]</td></tr>
<tr><td>Real discount rate; grid price and escalation</td><td>10 %; 50 USD/MWh, 0 %/y</td><td>[H12]</td></tr>
<tr><td>Hourly load; carbon-free supply</td><td>10, 10, 10, 10 MWh; 0, 5, 15, 20 MWh</td><td>[H13]</td></tr>
<tr><td>Grid emission factor</td><td>0.4 t CO2e/MWh</td><td>[H13]</td></tr>
<tr><td>Long term (F9)</td><td>40 USD/MWh, 2000 years, 50 %/y, 60 %</td><td>[H14]</td></tr>
</tbody></table><p class="caption">Table 3b. Assumed PPA inputs chosen for arithmetic [H]; none is a market price or a published emission rate.</p>
<table><thead><tr><th>Queue record</th><th>ISO; state; county</th><th>Type; MW</th><th>Status</th><th>Queue date; agreement date</th></tr></thead><tbody>{queue_rows}</tbody></table>
<p class="caption">Table 3c. Synthetic queue records of revision I [H17, H18]; request 100 and 150 MW of solar in state SY against a 500 MW headroom. Records 7 and 8 lie in another state and another ISO.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Steel area is π t (OD − t), equal to π/4 (OD² − ID²) with ID = OD − 2t; mass is area × length × density. Coating area is π OD L, without ends or field joints. Sections are ceil(L / joint length); connecting welds are one fewer, computed on exact ratios of the floats. Concrete volume is π t<sub>c</sub> (OD + t<sub>c</sub>) L over the steel OD. Lay days are L / lay rate; installation is days × day rate + mobilisation. Survey is fixed + per-km × L / 1000. Tie-in is per-end × ends. Total and cost per km sum the evaluated categories only [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 4. Public names of <code>pipeline_cost_model</code>.</p>
<p><code>lng_terminal_cost</code> restates each FID cost in 2026 USD with its escalation factor, takes ln(cost / capacity) in USD per tpa and fits ordinary least squares on an intercept, six indicator factors and ln(capacity / 10 mtpa). Each coefficient b is a multiplier exp(b); total cost goes as capacity<sup>1 + b</sup>. The prediction interval uses Student's t on n − p degrees of freedom. Cost growth quantiles use completed rows with a like-for-like basis only [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_B, INVENTORY_B)}</tbody></table>
<p class="caption">Table 5. Public names of <code>lng_terminal_cost</code>.</p>
<p>Free on board (FOB) includes indexed gas and the fee. Freight spreads round-trip charter, port charges and lost FOB value over the energy remaining after compounded laden losses. Margin subtracts landed cost from the delivered-ex-ship price. The plant retains the fixed fee and pays fixed expenses. The fee calculation discounts level end-of-year cash flows and interpolates recovery within the final year [S, P].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_C, INVENTORY_C)}</tbody></table>
<p class="caption">Table 5a. Public names of <code>lng_export_economics</code>.</p>
<p><code>ppa_vs_grid_screen</code> prices year t at P<sub>1</sub> (1 + g)<sup>t − 1</sup> with equal energy each year and end-of-year discounting at the real rate r, and levelises as L = Σ P<sub>t</sub> (1 + r)<sup>−t</sup> / Σ (1 + r)<sup>−t</sup>. The grid price is levelised the same way. The hourly match is 100 Σ min(load<sub>h</sub>, supply<sub>h</sub>) / Σ load<sub>h</sub>, and avoided emissions are the matched energy times the caller's emission factor. Where the direct sums overflow, the ratio is taken in log space with each sum shifted by its largest term [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_D, INVENTORY_D)}</tbody></table>
<p class="caption">Table 5b. Public names of <code>ppa_vs_grid_screen</code>.</p>
<p><code>energy_tech_screen</code> annualises capital with the capital recovery factor CRF = i (1 + i)<sup>n</sup> / ((1 + i)<sup>n</sup> − 1), or 1 / n at i = 0. Energy is E = 8760 CF / 1000 MWh per kW a year, and LCOE = (CRF × capex + fixed O&amp;M) / E + variable O&amp;M + fuel, real and before tax. Each sensitivity row repeats the screen at a low, reference and high capacity factor or WACC, and the band spans every row [S]. Synthetic inputs (revision G): capacity factor 0.5, 1200 USD/kW, 27.6 USD/kW-yr, 3 USD/MWh variable, heat rate 7.5 MMBtu/MWh at 4 USD/MMBtu, WACC 0, 20 years, TRL 6, ranges 0.25 to 1.0 and 0 to 0.1 [H15].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_G, INVENTORY_G)}</tbody></table>
<p class="caption">Table 5c. Public names of <code>energy_tech_screen</code>.</p>
<p><code>interconnection_queue_screen</code> selects the caller's records in the same ISO whose state or county equals the place given, case ignored, and by default of the same resource type. Active MW sums the active records; the withdrawal share of exited records is withdrawn / (withdrawn + operational); a study duration is agreement date − queue date in days, and the median is taken over the records that have both. Remaining headroom is the caller's headroom less the active MW of all resource types in that ISO and place. Headroom is not established without a match, with incomplete active capacity or when the county name matches records in multiple states. For a county selection, an active request in the same ISO and state with no county also leaves headroom not established. Statewide totals include these requests [S]. These are the screen's own definitions, not those of a published queue statistic.</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_I, INVENTORY_I)}</tbody></table>
<p class="caption">Table 5d. Public names of <code>interconnection_queue_screen</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>[H1] ID = 1 − 2 × 0.1 = 0.8 m; area = π/4 (1 − 0.64) = 0.09 π m². Mass = 24 × 1000 × 0.09 π = 2160 π = 6,785.840 kg; at 2 USD/kg the steel costs 4320 π = 13,571.680 USD.</p>
<p>[H2] Coating area = π × 1 × 24 = 24 π m²; at 3 USD/m² it costs 72 π = 226.195 USD. Two 12 m sections give one weld, 100 USD. Subtotal = 4392 π + 100 = 13,897.875 USD; per metre 183 π + 100/24 = 579.078 USD/m.</p>
<p>[H3] Concrete volume = π × 0.1 × 1.1 × 24 = 2.64 π m³; at 10 USD/m³, 26.4 π = 82.938 USD. Lay days = 24/12 = 2; installation = 2 × 1000 + 500 = 2500 USD. Survey = 50 + 1000 × 24/1000 = 74 USD. Tie-in = 2 × 300 = 600 USD. Total = 4392 π + 100 + 26.4 π + 2500 + 74 + 700 + 600 = 4418.4 π + 3974 = 17,854.813 USD; per km, total / 0.024.</p>
<p>[H4] Wall sweep with the base rates only: mass = π t (1 − t) × 24 × 1000 and total = 2 × mass + 72 π + 100, since coating and welds do not depend on the wall.</p>
<p>[H5] The ten synthetic rows lie exactly on the chosen model, and the eight columns of the design matrix are independent (s04 alone carries floating, s06 alone carries scope not stated). Least squares therefore returns the chosen coefficients: base 1000 USD/tpa, the six multipliers of section 3 and a scale coefficient of −0.25, so m = 0.75. Row s02 is stored at 1000 × 2<sup>−0.25</sup> × 20 ÷ 1.25 USD mm, so the fit only returns 0.75 if the escalation is applied first. The residuals fall below 1e-9; the prediction interval is therefore of zero width; H11 checks it on a case with known residuals.</p>
<p>[H6] Typical case, 10 mtpa North America greenfield onshore: 1000 USD/tpa × 10 mtpa = 10 USD bn. Four trains of 20 mtpa: 1000 × 2<sup>−0.25</sup> = 840.896 USD/tpa, total 20 × 2<sup>−0.25</sup> = 16.818 USD bn.</p>
<p>[H7] Growth of s01 to s05 is 0, 10, 20, 30 and 40 %. Linear quantiles at (n − 1) q = 0.4, 2, 3.2 and 3.6 give P10 4, P50 20, P80 32 and P90 36 %; the mean is 20 % and four of five rows grew, a share of 0.8. On the 10 USD bn sanction the outcomes are 10.4, 12, 13.2 and 13.6 USD bn. Exclusions: x01 EPC only, x02 no USD cost at FID, x03 development type not stated.</p>
<p>[H8] Output = 2 million × 0.8 × 50 = 80 million MMBtu/y. Contracted energy = 0.75 × 80 = 60 million MMBtu/y. Fuel = 4 × 0.2 / 0.8 = 1 USD/MMBtu. Fixed expenses = 0.375 × 80 = 30 million USD/y.</p>
<p>[H9] Load = 100,000 × 0.8 × 500 / 1000 × 50 = 2 million MMBtu. One laden day loses 20,000 MMBtu. FOB = 4 × 1.125 + 2.5 = 7 USD/MMBtu. Freight = (2 × 100,000 + 56,000 + 20,000 × 7) / 1,980,000 = 0.20 USD/MMBtu. The cargo loses 1,980,000 × (7.20 − 7.10) = 198,000 USD.</p>
<p>[H10] In million USD, annual cash = 60 × 2.5 − 30 = 120. Discount factors are 1 / 1.25 = 0.8 and 0.8² = 0.64. After year one, 144 − 96 = 48 remains against year two's 76.8. At the lower fee, cash = 60 × 2 − 30 = 90 and its present value is 90 × 1.44 = 129.6. The required fee is (144 / A + 30) / 60 for A = 2 simple or 1.44 discounted.</p>
<p>[H11] Revision E checks the prediction interval on known residuals. Each of the six factors is carried by one row at 10 mtpa, so that row is fitted exactly (leverage 1, residual 0). The intercept and scale term then come only from four base rows at ln(capacity / 10) = −1, −1, +1, +1 with residuals +0.1, −0.1, +0.1, −0.1, which are orthogonal to the intercept and the scale column. So n − p = 10 − 8 = 2 and s² = 4 × 0.01 / 2 = 0.02 (API {li['residual_variance']:.6f}). At the 10 mtpa base case x0′(X′X)<sup>−1</sup>x0 = 1/4, so the prediction variance is 0.02 × 1.25 = 0.025. Student's t on 2 degrees of freedom has the closed form t = (2p − 1) / (2p(1 − p))<sup>0.5</sup>, which is 0.8 / 0.18<sup>0.5</sup> = 1.885618 at p = 0.9. The 80 % half-width is 1.885618 × 0.025<sup>0.5</sup> = 0.298142, so the interval is 1000 e<sup>∓0.298142</sup> = 742.196 to 1347.354 USD/tpa (API {li['low_usd_per_tpa']:.3f} to {li['high_usd_per_tpa']:.3f} USD/tpa about {li['usd_per_tpa']:.3f}).</p>
<p>[H12] Prices are 40 and 40 × 1.1 = 44 USD/MWh; discount factors are 1 / 1.1 and 1 / 1.21. The numerator is 40 / 1.1 + 44 / 1.21 = 80 / 1.1, the denominator (1.1 + 1) / 1.21 = 2.1 / 1.21, so L = 80 × 1.1 / 2.1 = 88 / 2.1 = 41.905 USD/MWh. The flat grid price levelises to 50, so the premium is 88 / 2.1 − 50 = −8.095 USD/MWh. At a zero rate L is the mean, (40 + 44) / 2 = 42 USD/MWh.</p>
<p>[H13] By hour, min(load, supply) = 0, 5, 10 and 10 MWh: 25 of 40 MWh, a match of 62.5 %. Avoided emissions are 25 × 0.4 = 10 t CO2e over the four hours.</p>
<p>[H14] With q = 1.5 / 1.6 = 0.9375 and d = 1 / 1.6 = 0.625, both sums are geometric series: L = 40 [(1 − q<sup>N</sup>) / (1 − q)] / [(1 − d<sup>N</sup>) / (1 − d)]. At N = 2000, q<sup>N</sup> is below 1e-55, so L = 40 × 16 / (8 / 3) = 240 USD/MWh. Before F9 the module returned NaN: 1.5<sup>1999</sup> and 1.6<sup>2000</sup> overflow, and inf × 0 is NaN.</p>
<p>[H15] At i = 0, CRF = 1 / 20 = 0.05, so capital is 1200 × 0.05 = 60 USD/kW a year. E = 8760 × 0.5 / 1000 = 4.38 MWh/kW. Capital and fixed O&amp;M give (60 + 27.6) / 4.38 = 87.6 / 4.38 = 20 USD/MWh. Fuel is 7.5 × 4 = 30 USD/MWh, so LCOE = 20 + 3 + 30 = 53 USD/MWh.</p>
<p>[H16] At CF 0.25, E = 2.19 and 87.6 / 2.19 = 40, so 73 USD/MWh; at CF 1.0, E = 8.76 and 87.6 / 8.76 = 10, so 43 USD/MWh. At 10 % over 20 years, CRF = 0.1 × 1.1<sup>20</sup> / (1.1<sup>20</sup> − 1) = 0.117460, so (1200 × 0.117460 + 27.6) / 4.38 + 33 = 71.482 USD/MWh. The band is 43 to 73 USD/MWh.</p>
<p>[H17] Records 1 to 5 are solar in state SY of the synthetic ISO; record 6 is wind, record 7 is in state ZZ and record 8 in another ISO. Active solar is 200 + 50 = 250 MW. Records 3 and 5 withdrew and record 4 is operational, so the share of exited records is 2 / 3 = 0.667 and of matched records 2 / 5 = 0.400. Durations: record 2, 1 Jan 2021 to 1 Jan 2022, 365 days; record 3, 1 Jan 2019 to 1 Jan 2020, 365 days; record 4, 1 Jan 2018 to 2 Jul 2019, 365 + 182 = 547 days (31 + 28 + 31 + 30 + 31 + 30 + 1 = 182). The median of 365, 365 and 547 is 365 days, and the screen warns that it rests on 3 entries.</p>
<p>[H18] All active requests in SY of the ISO are 200 + 50 + 120 = 370 MW, so a 500 MW headroom leaves 130 MW. A 100 MW request is within it; a 150 MW request exceeds it. With every resource type, 6 records match and active MW is 370; the withdrawal share is unchanged at 2 / 3.</p>
<p>[H19] F10 case: county Twin holds a 10 MW request in state SY and a 20 MW request in state ZZ. Before the fix the screen took 100 − 30 = 70 MW of headroom for a place that is two places. It now warns and returns headroom not established.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/field_development/test_pipeline_cost_model.py</code> covers the base arithmetic, input refusals, weld-count boundaries, the category groups and the sensitivity helper; it now also refuses F1, F2 and F3. <code>tests/reporting/test_economics_module_report.py</code> repeats H1 to H4 on the committed <a href="results.json">results.json</a> and on a fresh run, checks that a wrong value fails, rebuilds the report byte for byte and reads back the manifest digests [T]. For revision B it repeats H5 to H7, and <code>tests/field_development/test_lng_terminal_cost.py</code> covers the fit, the interval, the exclusions, the overrun reference, the sensitivity bars and, new, the F5 refusals [T]. The comparator is hand arithmetic; no second cost model is compared.</p>
<p>Revision C checks H8 to H10 to relative 1e-12 [T]. The independent payment check uses 200,000 USD principal, 180 monthly payments and 7.5% / 12 per period [P]. With assumed unit volume per period and zero operating cost, the fee equals the magnitude of the published payment. This checks the annuity only. <code>tests/field_development/test_lng_export_economics.py</code> checks refusal paths, the term boundary and missing port charges.</p>
<p>Revision F checks H12 to H14 to relative 1e-12, and H14 to 1e-9, on a fresh run and on the committed results [T]. <code>tests/field_development/test_ppa_vs_grid_screen_8068.py</code> covers the docstring hand check, the refusals and, new, F9: the 2000-year case against its geometric series, a 100,000-year term against the perpetuity ratio 400 / 9, refusal of a levelised price above the largest float and a zero price that stays zero [T]. The comparator is hand arithmetic; no second implementation is compared.</p>
<p>Revision G checks H15 and H16 to relative 1e-12 on a fresh run and on the committed results [T]. <code>tests/field_development/test_energy_tech_screen_8068.py</code> covers the docstring hand check (30.706 USD/MWh at 7 % over 30 years), the capital recovery factor near a zero rate and the refusals [T]. The comparator is hand arithmetic; no second implementation is compared.</p>
<p>Revision I checks H17 to H19 exactly (counts and days) and to relative 1e-12 (shares and MW) on a fresh run and on the committed results [T]. <code>tests/field_development/test_interconnection_queue_screen_8068.py</code> covers the docstring hand check, the refusals, the LBNL workbook reader on a fixture and, new, F10 [T]. The comparator is hand arithmetic; no second implementation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Category</th><th>Cost [USD]</th><th>Hand form [USD]</th><th>Status</th></tr></thead><tbody>{breakdown}
<tr><td>Total</td><td>{money(c['total_cost'])}</td><td>4418.4 π + 3974</td><td>-</td></tr>
<tr><td>Cost per km</td><td>{money(c['cost_per_km'])}</td><td>total / 0.024</td><td>-</td></tr></tbody></table>
<p class="caption">Table 6. Installed-cost breakdown of the synthetic pipe [H3, S].</p>
<table><thead><tr><th>Wall thickness [mm]</th><th>Steel mass [kg]</th><th>Base total [USD]</th></tr></thead><tbody>{sweep}</tbody></table>
<p class="caption">Table 7. Wall sweep through <code>capex_sensitivity</code> with no optional category [H4, S].</p>
<table><thead><tr><th>Quantity</th><th>Module</th><th>Hand form</th></tr></thead><tbody>{lng_results}</tbody></table>
<p class="caption">Table 8. Revision B results on the synthetic reference class [H5 to H7, S]. Excluded: {excluded}.</p>
<table><thead><tr><th>Export quantity</th><th>Module</th><th>Independent check</th></tr></thead><tbody>{export_results}</tbody></table>
<p class="caption">Table 9. Export economics [H8 to H10, S, P]. NO_RECOVERY_IN_TERM means discounted receipts fall short by contract expiry.</p>
<table><thead><tr><th>PPA quantity</th><th>Module</th><th>Hand form</th></tr></thead><tbody>{ppa_results}</tbody></table>
<p class="caption">Table 10. PPA against grid screen [H12 to H14, S]. Price and emission bases read "{esc(ps['price_basis'])}" because the inputs name no source.</p>
<table><thead><tr><th>LCOE quantity</th><th>Module</th><th>Hand form</th></tr></thead><tbody>{tech_results}</tbody></table>
<p class="caption">Table 11. Technology LCOE screen [H15, H16, S]; TRL {ts['trl']} is echoed and not scored.</p>
<table><thead><tr><th>Queue quantity</th><th>Module</th><th>Hand form</th></tr></thead><tbody>{queue_results}</tbody></table>
<p class="caption">Table 12. Interconnection queue screen [H17 to H19, S].</p>
<p>Displayed values are rounded to three decimals; <a href="results.json">results.json</a> keeps 13 significant digits.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>estimate_pipeline_capex</code> read <code>mobilisation_cost</code> only inside the vessel group. Given without <code>vessel_day_rate</code> and <code>lay_rate_m_per_day</code>, a mobilisation of 500 USD, or a NaN, was dropped without a note and installation stayed NOT_EVALUATED. A nonzero value is now refused with ValueError [S, T].</li>
<li><b>F2, fixed.</b> <code>tie_in_ends</code> was read only with <code>tie_in_cost_per_end</code>. A count of 4, or of −1, without the per-end cost was dropped. A count other than the default 2 is now refused without the per-end cost [S, T].</li>
<li><b>F3, fixed.</b> <code>capex_sensitivity</code> passed case keys through; a misspelt key such as <code>vesel_day_rate</code> raised TypeError from <code>estimate_pipeline_cost</code>, not the ValueError the other refusals use. A key that neither <code>estimate_pipeline_capex</code> nor <code>estimate_pipeline_cost</code> accepts, in a case or in the common inputs, now raises ValueError naming the key and the case index [S, T].</li>
<li><b>F4, fixed in revision H.</b> Concrete volume was taken over the steel OD, so the anti-corrosion coating thickness was left out of the concrete inner diameter. <code>estimate_pipeline_capex</code> now takes an optional <code>anticorrosion_coating_thickness_m</code> and places the concrete on the bore OD + 2 t<sub>ac</sub>: 0.1 m of concrete over a 0.005 m coat on the synthetic 1.0 m pipe is π × 0.1 × 1.11 × 24 = 8.369 m³, against 8.294 m³ on the bare OD. The default 0 keeps every earlier result; a thickness given without the concrete group, or negative or not finite, is refused [S, T].</li>
<li><b>F5, fixed.</b> <code>load_reference_class</code> refused a capacity only when it was blank or <code>&lt;= 0</code>; NaN passes that test, and costs, escalation factors and growth were read with no check. A NaN capacity or cost gave NaN coefficients with no error, and a zero or negative cost a log domain error that named no row. Capacity, FID and latest cost and escalation must now be positive and finite, and growth finite; the error names the project and the column [S, T].</li>
<li><b>F6, fixed.</b> Numeric text, booleans, fractional terms and excess contracted shares could enter the calculation. Missing source text and partial grid inputs are now refused too [S, T].</li>
<li><b>F7, fixed.</b> The zero-rate path ignored the horizon and fee cases used default years. Recovery at expiry counts. The calculation compares simple payback with the term and discounted receipts with capital, using a relative rounding tolerance of 1e-9 at expiry [S]. The assumed implementation limit of 10,000 periods bounds the cash series [S, T].</li>
<li><b>F8, fixed.</b> An omitted port charge left a potentially positive margin. The margin is now NOT_EVALUATED and the cost excludes that charge [S, T].</li>
<li><b>F9, fixed.</b> <code>levelised_escalating_price</code> summed P<sub>t</sub> (1 + r)<sup>−t</sup> and (1 + r)<sup>−t</sup> directly. A long or steeply escalating term overflowed: 2000 years at 50 % and 60 % returned NaN where the series gives 240 USD/MWh, and 2000 years at 50 % and 0 % returned inf. The direct result is kept wherever it is finite, so every earlier value is unchanged; otherwise the ratio is taken in log space, and a levelised price above the largest float raises ValueError [S, T].</li>
<li><b>F10, revisions I and J.</b> A county was selected by name alone, so a county name found in two states of the ISO, such as a Washington County in each, merged both into one sample and took the active requests of both off one headroom with no warning. Revision I withholds headroom and names both states. Revision J extends that check to a county that shares its state’s name, such as Iowa County in Iowa and Wisconsin [S, T].</li>
<li>NOT_EVALUATED for revision I: any queue record, status mapping or headroom (all caller inputs), the LBNL workbook itself (its reader is covered by a fixture test only) and comparison with any published completion or withdrawal rate.</li>
<li>NOT_EVALUATED for revision G: any capital, operating or fuel cost, capacity factor or cost of capital (all caller inputs), degradation, tax and the cost effect of technology readiness, which the module echoes and does not score.</li>
<li>NOT_EVALUATED for revision F: the basis-risk band (the module needs node and hub price series it does not read), and any market price or published emission rate.</li>
<li>Revision C is an assumed screen. Market validity, construction finance, tax and regulatory compliance are NOT_EVALUATED. A project decision is not established without dated route and contract evidence [H].</li>
<li>NOT_EVALUATED for revision B: the committed public reference class is not re-read against its sources here. The prediction interval is checked by hand in H11 (revision E) on synthetic rows only.</li>
<li>NOT_EVALUATED: every rate and density (the module supplies arithmetic only), waste, procurement allowance, tax, escalation and contingency, field-joint coating{other_text}.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>Project estimates need cited, dated rates.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module sources <code>{MODULE}</code>, <code>{MODULE_B}</code>, <code>{MODULE_C}</code>, <code>{MODULE_D}</code>, <code>{MODULE_G}</code> and <code>{MODULE_I}</code>. The rounding tolerance comes from <code>src/digitalmodel/common/limits.py</code>. Digests appear below.</li>
<li>[P] <a href="{PAYMENT_SOURCE}">NumPy Financial v1.0.0, <code>pmt</code>, Examples</a>, end-of-period payment. No design standard applies to this arithmetic.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">calculation results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Economics module report

The [module report](index.html) reviews `pipeline_cost_model` in
`{PACKAGE}` (revision A). It prices a synthetic 24 m pipe by hand through
the steel, coating and weld base and the eight installed-cost categories,
and sweeps the wall thickness. It records two fixed defects (F1, F2: an
input whose category was not evaluated was dropped) and two open findings;
revision D fixes one of them (F3: a misspelt `capex_sensitivity` key raised
TypeError), and revision H fixes F4 (the concrete bore).

Revision B reviews `lng_terminal_cost` on a synthetic reference class of
ten rows built on chosen multipliers: the fit, the 10 mtpa estimate and the
overrun quantiles are checked by hand. It records one fixed defect (F5: the
reference-class loader read NaN and non-positive numbers as given).

Revision C reviews `lng_export_economics`. An assumed cargo loses
0.100 USD/MMBtu. The fixed fee recovers capital in 1.625 discounted years,
while the lower fee falls short at expiry. Sections 5 and 6 give the hand
checks and the NumPy Financial v1.0.0 `pmt` example. F6 to F8 cover invalid
inputs, term limits and margins without port charges.

Revision E checks the `lng_terminal_cost` prediction interval by hand on a
case with known residuals (2 degrees of freedom): the 80 % interval is
742.196 to 1347.354 USD/tpa about 1000 USD/tpa. No code changed.

Revision F reviews `ppa_vs_grid_screen` on a synthetic two-year contract:
the levelised price is 88 / 2.1 = 41.905 USD/MWh against a flat 50 USD/MWh
grid, the hourly match is 62.5 % and 10 t CO2e are avoided at an assumed
0.4 t/MWh. It fixes F9: the levelised price returned NaN or inf where its
direct sums overflowed; it is now taken in log space there, and a value above
the largest float is refused.

Revision G reviews `energy_tech_screen` on a synthetic plant at a zero cost
of capital: CRF 1 / 20, (60 + 27.6) / 4.38 = 20 USD/MWh of capital and fixed
O&M, 3 USD/MWh variable and 7.5 x 4 = 30 USD/MWh fuel give 53.000 USD/MWh;
the capacity-factor and WACC rows span 43.000 to 73.000 USD/MWh. No code
changed.

Revision H fixes F4: `estimate_pipeline_capex` takes an optional
`anticorrosion_coating_thickness_m` and places the concrete coat on the bore
OD + 2 t_ac (8.369 m3 against 8.294 m3 for 0.1 m of concrete over a 0.005 m
coat on the synthetic 1.0 m pipe). Unset, every earlier result is unchanged.

Revision `I` reviews `interconnection_queue_screen` on a synthetic queue of
eight records: five solar matches, a withdrawal share of 2 / 3 of exited
records, a median study duration of 365 days and 500 - 370 = 130 MW of
remaining headroom. It fixes F10: a county name found in two states of the
ISO was screened as one place; headroom is now not established there.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_economics_module_report.py --output-dir {OUT}
```

The builder calls the public modules in the project environment. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_economics_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
"""


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    data = calculate()
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1,
        "annuity_check": {"source": PAYMENT_SOURCE, "edition": "v1.0.0", "section": "pmt, Examples"},
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "sources": {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in SOURCES},
        "artifacts": {n: hashlib.sha256((output_dir / n).read_bytes()).hexdigest() for n in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
