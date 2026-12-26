# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the subsea manifolds module report (#7871)."""

import argparse
import ast
import dataclasses
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/subsea/manifolds"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, a synthetic four-well gathering "
        "manifold worked by hand through every public screen, and the catalogue "
        "filter. aggregate_flow now refuses a NaN or infinite phase rate and a "
        "NaN or infinite header capacity; a NaN rate had returned a NaN header "
        "total, and an infinite capacity had read as within capacity for any total."
    ),
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "flow_aggregator.py", "pressure_balance.py",
        "design_checks.py", "manifold_catalog.py", "chemical_injection.py",
    )
] + [
    "src/digitalmodel/subsea/umbilicals/chemical_flow.py",
    "docs/subsea/manifold-chemical-distribution.md",
    "scripts/reports/build_manifolds_module_report.py",
    "tests/reporting/test_manifolds_module_report.py",
    "tests/subsea/manifolds/test_aggregate_finite_7871.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "AggregateResult": ("-", "Header phase rates, liquid and total rate, water cut, GOR and the capacity verdict."),
    "aggregate_flow": ("Per-well q_oil, q_gas, q_water; optional header capacity; caller units.", "AggregateResult (sums, eqs. 1-5)."),
    "ManifoldBalanceResult": ("-", "Header pressure, per-well results, balanced flag and infeasible count."),
    "WellBalance": ("-", "Arrival pressure, choke differential, feasible, back-pressured and choke over-ranged flags."),
    "manifold_balance": ("Per-well well_id, p_tree, dp_jumper, dp_choke_max; header pressure; caller units.", "ManifoldBalanceResult."),
    "well_balance": ("One well as above.", "WellBalance (p_arrival = p_tree - dp_jumper; dp_choke = p_arrival - p_header)."),
    "ManifoldCatalog": ("Immutable ManifoldEntry tuple, unique keys; empty by default.", "get(key) and select(kind, slots, pressure [Pa])."),
    "ManifoldEntry": ("Kind, slots, header bore [m], rating [Pa], footprint [m], dry and wet mass [kg], tie-in, public HTTPS source.", "Validated record; no built-in entries."),
    "MudmatScreen": ("-", "Bearing utilisation, settlement [m] and its limit; passed."),
    "HeaderScreen": ("-", "Tensile hoop and external-pressure utilisations; passed."),
    "LoadCaseScreen": ("-", "Installation, trawl and dropped-object utilisations; passed."),
    "mudmat_screen": ("Vertical load [N], area [m²], bearing capacity [Pa], subgrade modulus [Pa/m], settlement limit [m].", "MudmatScreen (q = V/A; s = q/k)."),
    "header_screen": ("Internal and external pressure [Pa], OD and wall [m], allowable hoop [Pa], collapse capacity [Pa].", "HeaderScreen (thin-wall hoop on the outside diameter)."),
    "load_case_screen": ("Installation and trawl force [N], dropped mass [kg] and velocity [m/s], three capacities.", "LoadCaseScreen (E = m v²/2)."),
    "ChemicalDistribution": ("-", "Shared-tube delivery result, node pressure [Pa] and per-well doses; hydraulically_feasible."),
    "InjectionDemand": ("Water rate [m³/s], chemical/water volume ratio, backpressure [Pa], branch resistance [Pa s²/m⁶].", "Validated demand; target_rate_m3_s = W c."),
    "WellDose": ("-", "Rate [m³/s], delivered fraction, dose ratio, balancing restriction and pressure deficit [Pa]."),
    "distribute_chemical": ("Total rate [m³/s], demands, tube, fluid, supply pressure [Pa], vertical drop [m].", "ChemicalDistribution (proportional allocation, Darcy-Weisbach shared tube)."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a product, field or design.
INPUTS = {
    "flow_wells": [
        {"q_oil": 1000.0, "q_gas": 500.0, "q_water": 200.0},
        {"q_oil": 800.0, "q_gas": 400.0, "q_water": 400.0},
        {"q_oil": 600.0, "q_gas": 300.0, "q_water": 600.0},
        {"q_oil": 400.0, "q_gas": 200.0, "q_water": 800.0},
    ],
    "flow_capacity": 6500.0,
    "p_header": 100.0,
    "balance_wells": [
        {"well_id": "W1", "p_tree": 160.0, "dp_jumper": 10.0, "dp_choke_max": 40.0},
        {"well_id": "W2", "p_tree": 140.0, "dp_jumper": 15.0, "dp_choke_max": 40.0},
        {"well_id": "W3", "p_tree": 120.0, "dp_jumper": 5.0, "dp_choke_max": 40.0},
        {"well_id": "W4", "p_tree": 105.0, "dp_jumper": 8.0, "dp_choke_max": 40.0},
    ],
    "mudmat": {"vertical_load_n": 1.2e6, "area_m2": 40.0, "bearing_capacity_pa": 6.0e4,
               "subgrade_modulus_pa_m": 2.0e6, "settlement_limit_m": 0.05},
    "header_operating": {"internal_pressure_pa": 3.45e7, "external_pressure_pa": 1.5e7,
                         "outer_diameter_m": 0.2731, "wall_thickness_m": 0.0254,
                         "allowable_hoop_pa": 2.4e8, "collapse_capacity_pa": 5.0e7},
    "header_shut_in": {"internal_pressure_pa": 0.0, "external_pressure_pa": 1.5e7,
                       "outer_diameter_m": 0.2731, "wall_thickness_m": 0.0254,
                       "allowable_hoop_pa": 2.4e8, "collapse_capacity_pa": 5.0e7},
    "load_case": {"installation_force_n": 8.0e5, "trawl_force_n": 2.0e5,
                  "dropped_mass_kg": 1000.0, "impact_velocity_m_s": 5.0,
                  "installation_capacity_n": 2.0e6, "trawl_capacity_n": 5.0e5,
                  "absorbed_energy_capacity_j": 5.0e4},
    "catalog": [
        {"key": "SYNTHETIC-G4", "kind": "gathering", "slots": 4, "header_bore_m": 0.2223,
         "rating_pa": 3.45e7, "footprint_m": [12.0, 8.0], "dry_mass_kg": 1.2e5,
         "wet_mass_kg": 1.04e5, "tie_in": "vertical", "source": "https://example.org/SYNTHETIC-G4"},
        {"key": "SYNTHETIC-G6", "kind": "gathering", "slots": 6, "header_bore_m": 0.2223,
         "rating_pa": 6.9e7, "footprint_m": [15.0, 9.0], "dry_mass_kg": 1.8e5,
         "wet_mass_kg": 1.56e5, "tie_in": "horizontal", "source": "https://example.org/SYNTHETIC-G6"},
        {"key": "SYNTHETIC-T4", "kind": "template", "slots": 4, "header_bore_m": 0.2223,
         "rating_pa": 6.9e7, "footprint_m": [20.0, 16.0], "dry_mass_kg": 3.0e5,
         "wet_mass_kg": 2.6e5, "tie_in": "vertical", "source": "https://example.org/SYNTHETIC-T4"},
    ],
    "catalog_query": {"kind": "gathering", "slots": 4, "pressure_pa": 5.0e7},
    "chemical": {
        "total_rate_m3_s": 5.0e-5,
        "demands": [
            {"water_rate_m3_s": 0.01, "target_fraction": 1.0e-3, "backpressure_pa": 1.2e7,
             "branch_resistance_pa_s2_m6": 1.0e15},
            {"water_rate_m3_s": 0.02, "target_fraction": 1.0e-3, "backpressure_pa": 1.2e7,
             "branch_resistance_pa_s2_m6": 1.0e15},
            {"water_rate_m3_s": 0.03, "target_fraction": 1.0e-3, "backpressure_pa": 1.45e7,
             "branch_resistance_pa_s2_m6": 1.0e15},
        ],
        "tube_inner_diameter_m": 0.0127, "tube_length_m": 20000.0,
        "fluid_density_kg_m3": 1000.0, "fluid_viscosity_pa_s": 0.01,
        "available_pressure_pa": 2.0e7, "vertical_drop_m": 1000.0,
    },
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def plain(obj):
    """Dataclass result to plain JSON data, with properties that carry verdicts."""
    out = dataclasses.asdict(obj)
    if hasattr(obj, "passed"):
        out["passed"] = obj.passed
    return out


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.subsea.manifolds import (
        InjectionDemand, ManifoldCatalog, ManifoldEntry, aggregate_flow,
        distribute_chemical, header_screen, load_case_screen, manifold_balance,
        mudmat_screen,
    )
    from digitalmodel.subsea.umbilicals import ChemicalFluid, UmbilicalTube

    i = INPUTS
    catalog = ManifoldCatalog(tuple(
        ManifoldEntry(**{**e, "footprint_m": tuple(e["footprint_m"])}) for e in i["catalog"]))
    q = i["catalog_query"]
    c = i["chemical"]
    chem = distribute_chemical(
        c["total_rate_m3_s"], tuple(InjectionDemand(**d) for d in c["demands"]),
        UmbilicalTube(c["tube_inner_diameter_m"], c["tube_length_m"]),
        ChemicalFluid(c["fluid_density_kg_m3"], c["fluid_viscosity_pa_s"]),
        c["available_pressure_pa"], c["vertical_drop_m"])
    chem_out = dataclasses.asdict(chem)
    chem_out["delivery"]["is_feasible"] = chem.delivery.is_feasible
    chem_out["hydraulically_feasible"] = chem.hydraulically_feasible
    return {
        "inputs": i,
        "flow": dataclasses.asdict(aggregate_flow(i["flow_wells"], i["flow_capacity"])),
        "balance": dataclasses.asdict(manifold_balance(i["balance_wells"], i["p_header"])),
        "mudmat": plain(mudmat_screen(**i["mudmat"])),
        "header_operating": plain(header_screen(**i["header_operating"])),
        "header_shut_in": plain(header_screen(**i["header_shut_in"])),
        "load_case": plain(load_case_screen(**i["load_case"])),
        "catalog_selected": [e.key for e in catalog.select(q["kind"], q["slots"], q["pressure_pa"])],
        "chemical": chem_out,
    }


def inventory_rows():
    """Bind the inventory to the package's declared public names."""
    tree = ast.parse((ROOT / PACKAGE / "__init__.py").read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, ast.Assign) and any(
                isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            names = [e.value for e in node.value.elts]
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from __all__")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def yes(flag):
    return "yes" if flag else "no"


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, f, b = data["inputs"], data["flow"], data["balance"]
    m, ho, hs, lc, ch = (data["mudmat"], data["header_operating"], data["header_shut_in"],
                         data["load_case"], data["chemical"])
    dl = ch["delivery"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    flow_rows = "".join(
        f"<tr><td>W{k}</td><td>{w['q_oil']:.0f}</td><td>{w['q_gas']:.0f}</td><td>{w['q_water']:.0f}</td></tr>"
        for k, w in enumerate(i["flow_wells"], 1))
    flow_rows += (f"<tr><td>Header</td><td>{f['q_oil']:.0f}</td><td>{f['q_gas']:.0f}</td>"
                  f"<td>{f['q_water']:.0f}</td></tr>")
    bal_rows = "".join(
        f"<tr><td>{esc(r['well_id'])}</td><td>{w['p_tree']:.0f}</td><td>{w['dp_jumper']:.0f}</td>"
        f"<td>{r['p_arrival']:.0f}</td><td>{r['dp_choke']:.0f}</td><td>{w['dp_choke_max']:.0f}</td>"
        f"<td>{yes(r['back_pressured'])}</td><td>{yes(r['choke_over_ranged'])}</td><td>{yes(r['feasible'])}</td></tr>"
        for w, r in zip(i["balance_wells"], b["wells"]))
    chem_rows = "".join(
        f"<tr><td>C{k}</td><td>{d['water_rate_m3_s']:.3f}</td><td>{d['water_rate_m3_s'] * d['target_fraction'] * 1e6:.1f}</td>"
        f"<td>{w['rate_m3_s'] * 1e6:.4f}</td><td>{w['dose_ratio']:.4f}</td><td>{d['backpressure_pa'] / 1e6:.2f}</td>"
        f"<td>{'-' if w['restriction_pa_s2_m6'] is None else format(w['restriction_pa_s2_m6'], '.4e')}</td>"
        f"<td>{w['pressure_deficit_pa']:.1f}</td></tr>"
        for k, (d, w) in enumerate(zip(i["chemical"]["demands"], ch["wells"]), 1))
    cat_rows = "".join(
        f"<tr><td>{esc(e['key'])}</td><td>{esc(e['kind'])}</td><td>{e['slots']}</td>"
        f"<td>{e['rating_pa'] / 1e6:.1f}</td><td>{yes(e['key'] in data['catalog_selected'])}</td></tr>"
        for e in i["catalog"])
    # Figure: choke differential per well against the 0 floor and the 40-unit authority.
    bars = []
    for k, r in enumerate(b["wells"]):
        x = 110 + 130 * k
        y0 = 150
        h = 2.5 * r["dp_choke"]
        y, hh = (y0 - h, h) if h >= 0 else (y0, -h)
        bars.append(f'<rect x="{x}" y="{y:.1f}" width="60" height="{hh:.1f}" fill="var(--brand)"/>'
                    f'<text x="{x + 15}" y="195">{esc(r["well_id"])}</text>'
                    f'<text x="{x + 10}" y="{(y - 6) if h >= 0 else (y + hh + 16):.1f}">{r["dp_choke"]:.0f}</text>')
    figure = ('<svg viewBox="0 0 720 210" role="img" aria-label="Choke differential per well">'
              '<line x1="80" y1="150" x2="660" y2="150" stroke="currentColor"/>'
              '<line x1="80" y1="50" x2="660" y2="50" stroke="currentColor" stroke-dasharray="4 3"/>'
              '<text x="600" y="44">authority 40</text><text x="600" y="145">header 0</text>'
              + "".join(bars) + "</svg>")
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Subsea manifolds module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Subsea manifolds module report</h1>
<p>Gathering, commingling pressure balance, elementary structural screens, catalogue filter and chemical distribution of a subsea manifold; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic four-well gathering manifold of section 3, the header gathers {f['q_oil']:.0f} oil, {f['q_water']:.0f} water and {f['q_gas']:.0f} gas in caller units, a water cut of {f['water_cut']:.6f} and a gas-oil ratio of {f['gor']:.3f}; the summed total {f['q_total']:.0f} is within the supplied capacity {i['flow_capacity']:.0f} [H, S]. At a header pressure of {i['p_header']:.0f}, {b['n_infeasible']} of 4 wells cannot commingle: W1 needs a choke differential of 50 against an authority of 40, and W4 arrives 3 below the header [H, S]. The mudmat bearing utilisation is {m['bearing_utilisation']:.3f} with a settlement of {m['settlement_m'] * 1000:.3f} mm against 50.000 mm; the operating header hoop utilisation is {ho['hoop_utilisation']:.4f} and the shut-in external utilisation {hs['external_utilisation']:.3f}; the largest load-case utilisation is {max(lc['installation_utilisation'], lc['trawl_utilisation'], lc['impact_utilisation']):.3f}; each against the synthetic capacities supplied [H, S]. The third chemical branch has a pressure deficit of {ch['wells'][2]['pressure_deficit_pa'] / 1000:.3f} kPa, so the distribution is not hydraulically feasible [H, S]. All values agree with the closed forms in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found one defect, now fixed: <code>aggregate_flow</code> accepted a NaN or infinite phase rate and a NaN or infinite header capacity; a NaN rate returned a NaN header total and water cut, and an infinite capacity read as within capacity for any total. Both now raise ValueError. Four findings are recorded in section 8 without a change in method. No clause of API 17P is implemented; every capacity is a caller input.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds five modules: additive flow gathering, a well-to-header nodal pressure balance, mudmat, header and load-case screens against supplied capacities, an empty source-bearing equipment catalogue, and proportional chemical allocation through a shared umbilical tube [S]. This report covers the public names in the package <code>__all__</code> and one worked manifold that passes through every function. The <a href="../../../subsea/manifold-chemical-distribution.md">chemical distribution worked example</a> documents the chemical sources and an independent two-well case [W]; this report adds a three-well case with a pressure deficit.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a product, a field, a code capacity or a design case. Flow rates and pressures in the gathering and balance functions are in consistent caller units; the structural and chemical functions use SI units.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Header capacity (total rate)</td><td>{i['flow_capacity']:.0f}</td><td>caller rate unit</td><td>[H]</td></tr>
<tr><td>Header pressure; choke authority per well</td><td>{i['p_header']:.0f}; 40</td><td>caller pressure unit</td><td>[H]</td></tr>
<tr><td>Mudmat load, area, bearing capacity, subgrade modulus, settlement limit</td><td>1.2e6; 40; 6.0e4; 2.0e6; 0.050</td><td>N; m²; Pa; Pa/m; m</td><td>[H]</td></tr>
<tr><td>Header OD and wall</td><td>273.100; 25.400</td><td>mm</td><td>[H]</td></tr>
<tr><td>Header internal pressure (operating; shut-in) and external pressure</td><td>34.5; 0; 15.0</td><td>MPa</td><td>[H]</td></tr>
<tr><td>Allowable hoop stress; collapse capacity</td><td>240; 50</td><td>MPa</td><td>[H]; not a material grade or code value</td></tr>
<tr><td>Installation and trawl forces; capacities</td><td>8.0e5, 2.0e5; 2.0e6, 5.0e5</td><td>N</td><td>[H]</td></tr>
<tr><td>Dropped mass, velocity; absorbed-energy capacity</td><td>1000, 5.0; 5.0e4</td><td>kg, m/s; J</td><td>[H]</td></tr>
<tr><td>Chemical supply rate; tube bore and length</td><td>5.0e-5; 12.700, 20000</td><td>m³/s; mm, m</td><td>[H]</td></tr>
<tr><td>Chemical density; viscosity</td><td>1000; 0.01</td><td>kg/m³; Pa s</td><td>[H]</td></tr>
<tr><td>Supply pressure; vertical drop</td><td>20.0; 1000</td><td>MPa; m</td><td>[H]</td></tr>
<tr><td>Gravity in the hydrostatic head</td><td>9.81</td><td>m/s²</td><td>[S] umbilicals module constant; finding F4</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources. Per-well inputs are in Tables 4, 5 and 7.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Gathering: q<sub>p</sub> = Σ q<sub>i,p</sub> for each phase, liquid = oil + water, total = liquid + gas, water cut = water / liquid, GOR = gas / oil; within capacity when total ≤ capacity [S]. Balance: p<sub>arrival</sub> = p<sub>tree</sub> − Δp<sub>jumper</sub>, Δp<sub>choke</sub> = p<sub>arrival</sub> − p<sub>header</sub>; a well is back-pressured when p<sub>arrival</sub> &lt; p<sub>header</sub> and over-ranged when Δp<sub>choke</sub> exceeds its authority [S]. Mudmat: q = V / A, utilisation q / q<sub>ult</sub>, settlement q / k. Header: σ<sub>h</sub> = max(p<sub>i</sub> − p<sub>o</sub>, 0) D / (2t), external utilisation max(p<sub>o</sub> − p<sub>i</sub>, 0) / p<sub>c</sub>. Dropped object: E = m v² / 2 [S]. Chemical: demand d = W c, allocation q = Q d / Σ d; shared tube laminar for Re ≤ 2300 with Darcy f = 64 / Re, which reduces to the Hagen-Poiseuille drop Δp = 128 μ L Q / (π d⁴); node pressure = supply + ρ g H − Δp; branch margin = node − backpressure − R q²; restriction = margin / q² when the margin is not negative, else a deficit [S, W].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Gathering: oil 1000 + 800 + 600 + 400 = 2800, gas 500 + 400 + 300 + 200 = 1400, water 200 + 400 + 600 + 800 = 2000. Liquid 4800, total 6200 ≤ 6500. Water cut 2000 / 4800 = 0.416667; GOR 1400 / 2800 = 0.500 [H].</p>
<p>Balance at header 100: arrivals 150, 125, 115, 97; choke differentials 50, 25, 15, −3. W1 exceeds its authority of 40; W4 is back-pressured; 2 wells are infeasible [H].</p>
<p>Mudmat: q = 1.2e6 / 40 = 30 000 Pa; utilisation 30 000 / 60 000 = 0.500; settlement 30 000 / 2.0e6 = 0.015 m ≤ 0.050 m [H]. Header, operating: σ<sub>h</sub> = (34.5 − 15.0) MPa × 0.2731 / (2 × 0.0254) = 104.832 MPa; utilisation 104.832 / 240 = 0.4368. Shut-in: external 15.0 / 50 = 0.300 [H]. Load cases: 8.0e5 / 2.0e6 = 0.400; 2.0e5 / 5.0e5 = 0.400; E = 1000 × 5² / 2 = 12 500 J, 12 500 / 5.0e4 = 0.250 [H].</p>
<p>Chemical: demands 10, 20 and 30 × 10⁻⁶ m³/s sum to 60 × 10⁻⁶; the supply 50 × 10⁻⁶ is allocated 8.3333, 16.6667 and 25.0000 × 10⁻⁶ m³/s, each a dose ratio of 50 / 60 = 0.8333. Tube: v = 5.0e-5 / (π × 0.0127² / 4) = 0.39470 m/s, Re = 1000 × 0.39470 × 0.0127 / 0.01 = 501.3, laminar. Δp = 128 × 0.01 × 20000 × 5.0e-5 / (π × 0.0127⁴) = 15.662 MPa. Head 1000 × 9.81 × 1000 = 9.810 MPa. Node = 20.000 + 9.810 − 15.662 = 14.148 MPa. Branch C3: R q² = 1.0e15 × (2.5e-5)² = 0.625 MPa; margin 14.148 − 14.500 − 0.625 = −0.977 MPa, a deficit [H].</p>
<table><thead><tr><th>Well</th><th>Oil</th><th>Gas</th><th>Water</th></tr></thead><tbody>{flow_rows}</tbody></table>
<p class="caption">Table 4. Gathering inputs and header totals from the public API (caller units).</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_manifolds_module_report.py</code> recomputes every result in section 5 from closed forms written out in the test, including the Hagen-Poiseuille drop, which does not call the Darcy friction factor, and checks them against the committed <a href="results.json">results.json</a> and a fresh API replay. It also rebuilds the report byte for byte and checks the manifest digests. <code>tests/subsea/manifolds/test_aggregate_finite_7871.py</code> pins the input fix [T]. The comparator class is closed-form hand calculation; no measured or cross-solver comparison exists for this module.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Well</th><th>p<sub>tree</sub></th><th>Δp<sub>jumper</sub></th><th>p<sub>arrival</sub></th><th>Δp<sub>choke</sub></th><th>Authority</th><th>Back-pressured</th><th>Over-ranged</th><th>Feasible</th></tr></thead><tbody>{bal_rows}</tbody></table>
<p class="caption">Table 5. Commingling balance at header pressure {i['p_header']:.0f} (caller pressure unit); balanced: {yes(b['balanced'])}.</p>
<figure>{figure}<figcaption>Figure 1. Choke differential per well from the public API, with the header floor at 0 and the authority of 40 dashed [H, S].</figcaption></figure>
<table><thead><tr><th>Screen</th><th>Utilisation</th><th>Passed</th></tr></thead><tbody>
<tr><td>Mudmat bearing; settlement {m['settlement_m'] * 1000:.3f} mm against 50.000 mm</td><td>{m['bearing_utilisation']:.3f}</td><td>{yes(m['passed'])}</td></tr>
<tr><td>Header operating, hoop; external</td><td>{ho['hoop_utilisation']:.4f}; {ho['external_utilisation']:.3f}</td><td>{yes(ho['passed'])}</td></tr>
<tr><td>Header shut-in, hoop; external</td><td>{hs['hoop_utilisation']:.3f}; {hs['external_utilisation']:.3f}</td><td>{yes(hs['passed'])}</td></tr>
<tr><td>Installation; trawl; dropped object</td><td>{lc['installation_utilisation']:.3f}; {lc['trawl_utilisation']:.3f}; {lc['impact_utilisation']:.3f}</td><td>{yes(lc['passed'])}</td></tr>
</tbody></table>
<p class="caption">Table 6. Structural screens against the synthetic capacities of Table 2; not API 17P checks.</p>
<table><thead><tr><th>Branch</th><th>Water [m³/s]</th><th>Demand [10⁻⁶ m³/s]</th><th>Allocated [10⁻⁶ m³/s]</th><th>Dose ratio [-]</th><th>Backpressure [MPa]</th><th>Restriction [Pa s²/m⁶]</th><th>Deficit [Pa]</th></tr></thead><tbody>{chem_rows}</tbody></table>
<p class="caption">Table 7. Chemical distribution: shared tube Re = {dl['reynolds']:.1f} ({esc(dl['flow_regime'])}), friction drop {dl['friction_drop'] / 1e6:.3f} MPa, node pressure {ch['node_pressure_pa'] / 1e6:.3f} MPa; hydraulically feasible: {yes(ch['hydraulically_feasible'])}.</p>
<table><thead><tr><th>Entry</th><th>Kind</th><th>Slots</th><th>Rating [MPa]</th><th>Selected</th></tr></thead><tbody>{cat_rows}</tbody></table>
<p class="caption">Table 8. Catalogue filter for a gathering manifold of at least 4 slots rated at least 50 MPa; entries are SYNTHETIC, not equipment records.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>aggregate_flow</code> checked only that rates were not negative. A NaN rate passed that check and returned a NaN header total and water cut; an infinite capacity reported within capacity for any total, and a NaN capacity reported not within capacity without an error. Non-finite rates and capacity now raise ValueError [S, T].</li>
<li><b>F2, open.</b> <code>q_total</code> adds the gas rate to the liquid rate, and the module docstring gives stb/d with Mscf/d as an example of consistent units. That sum mixes a liquid and a gas volume, so the capacity verdict is meaningful only when the caller states the capacity on the same mixed basis. A change would alter the API; it is left for a decision.</li>
<li><b>F3, open.</b> <code>header_screen</code> takes the hoop stress on the outside diameter, D / (2t), which is larger than the mean-diameter form; for the header of section 5 it is 10.3 % above (D − t) / (2t). Thin-wall applicability is the caller's; the screen does not establish a wall-sizing check [S].</li>
<li><b>F4, open.</b> The chemical head uses g = 9.81 m/s² from the umbilicals module, 0.034 % above standard gravity 9.80665 m/s² [G]. It raises the node pressure of section 5 by 3.350 kPa.</li>
<li><b>F5, open.</b> The catalogue checks that each source is a public HTTPS locator but does not verify it, and it ships empty; equipment ratings, footprints and masses are not established [S].</li>
<li>NOT_EVALUATED: any API 17P clause and edition, multiphase or transient network hydraulics, choke sizing, erosion, header wall sizing and collapse, mudmat eccentric loading and consolidation, dynamic amplification, impact response, trawl interaction and chemical dosage adequacy.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F2 needs a decision: report liquid and gas capacities separately, or document the mixed basis on the capacity argument. Code capacities for the structural screens should come from qualified analyses outside this package and be cited where the screens are called. The balance and gathering functions are candidates for one Deckhand tool once F2 is decided.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[G] <a href="https://physics.nist.gov/cgi-bin/cuu/Value?gn">NIST, standard acceleration of gravity</a>, g = 9.80665 m/s² (exact).</li>
<li>[S] Module source; digests below.</li>
<li>[W] <a href="../../../subsea/manifold-chemical-distribution.md">Manifold chemical distribution worked example</a>, with its OpenStax and DOE-HDBK-1012/3-92 locators.</li>
<li>[T] The two test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Subsea manifolds module report

The [module report](index.html) reviews `src/digitalmodel/subsea/manifolds`
and works one synthetic four-well gathering manifold by hand through flow
gathering, the commingling pressure balance, the mudmat, header and load-case
screens, the catalogue filter and chemical distribution. It records one fixed
defect (non-finite rates and capacity accepted by `aggregate_flow`) and four
open findings. No API 17P clause is implemented.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_manifolds_module_report.py --output-dir docs/reports/modules/manifolds
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_manifolds_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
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
