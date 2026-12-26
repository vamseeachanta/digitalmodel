# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the cathodic protection formula-kernel module report (#7101)."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/cathodic_protection"
KERNEL = f"{PACKAGE}/_kernels.py"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the shared sacrificial-anode formula kernel: "
        "code review, hand-calculated worked example and two sweeps. Anode counts "
        "no longer add an anode when the demand is an exact multiple of the unit "
        "output or mass: binary rounding made 2.1 A at 0.7 A per anode a quotient "
        "of 3.0000000000000004, and the ceiling returned 4 anodes instead of 3."
    ),
}, {
    "revision": "B", "date": "2026-12-25",
    "change": (
        "After-merge review of #7229. Revision A said every sacrificial-anode route "
        "counts anodes through the kernel; three did not. pipeline_cp.anode_spacing, "
        "api_rp_1632.number_of_anodes and the pipeline_anode_bank mass count now use "
        "the kernel ceiling: 2.1 A at 0.7 A per anode gives 3 anodes in anode_spacing, "
        "not 4. Counting sites still outside the kernel are recorded as finding F6. "
        "F3 is answered from DNV-RP-B401 (2010) 6.4.5."
    ),
}]
SOURCES = [
    KERNEL,
    f"{PACKAGE}/__init__.py",
    "scripts/reports/build_cathodic_protection_module_report.py",
    "tests/reporting/test_cathodic_protection_module_report.py",
    "tests/cathodic_protection/test_kernels.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "ANODE_DENSITY_ALZNI": ("-", "2750 kg/m³ default alloy density; no source in the module (finding F2)."),
    "COUNT_RELATIVE_TOLERANCE": ("-", "1e-12; a quotient this close to an integer counts as that integer (finding F1)."),
    "HOURS_PER_YEAR": ("-", "8760 h per year."),
    "MAX_BREAKDOWN_FACTOR": ("-", "1.0, the bare-steel cap on the coating breakdown factor."),
    "PROXIMITY_FACTOR_CLOSE": ("-", "1.3 factor on resistance for a 0.15 to 0.30 m stand-off."),
    "PROXIMITY_FACTOR_FREE_DISTANCE_M": ("-", "0.30 m; at or above it the factor is 1.0."),
    "PROXIMITY_FACTOR_MIN_DISTANCE_M": ("-", "0.15 m; below it the stand-off formulas are refused."),
    "SHORT_FLUSH_COEFFICIENT": ("-", "0.315 in R = 0.315 ρ / √A."),
    "anode_count": ("Total and unit net mass [kg]; round_to_even.", "Anodes by mass, ceil(M / m)."),
    "anode_current_output": ("Driving voltage [V]; resistance [Ω].", "Anode output I = ΔE / R [A]."),
    "anode_mass": ("Mean current [A]; life [yr]; capacity [Ah/kg]; utilisation [-].", "Net mass I t 8760 / (u ε) [kg]."),
    "anode_mass_from_current_years": ("Σ I t [A·yr]; capacity [Ah/kg]; utilisation [-].", "Net mass for mixed design lives [kg]."),
    "anodes_for_current": ("Demand and unit output [A].", "Anodes by current, ceil(I_c / I_a)."),
    "coating_breakdown_final": ("a [-]; b [1/yr]; life [yr].", "a + b t_f, capped at 1."),
    "coating_breakdown_linear": ("a [-]; b [1/yr]; time [yr].", "a + b t, capped at 1."),
    "coating_breakdown_mean": ("a [-]; b [1/yr]; life [yr].", "a + b t_f / 2, capped at 1 (finding F3)."),
    "current_demand": ("Area [m²]; current density [A/m²]; breakdown factor [-].", "Demand A i f [A]."),
    "equivalent_radius_from_mass": ("Net mass [kg]; length [m]; density [kg/m³].", "Radius of a cylinder of equal mass √(m / (π L ρ)) [m]."),
    "equivalent_radius_from_periphery": ("Periphery [m].", "Radius c / (2π) [m]."),
    "long_flush": ("ρ [Ω·m]; length, width, thickness [m].", "R = ρ / (2S), S = (L + W) / 2 [Ω]."),
    "long_slender_standoff": ("ρ [Ω·m]; L, r [m], L ≥ 4r.", "R = ρ / (2πL) (ln(4L/r) − 1) [Ω]."),
    "mass_consumed": ("Mean current [A]; elapsed time [yr]; capacity [Ah/kg].", "Alloy dissolved I t 8760 / ε [kg], no utilisation."),
    "pipeline_steel_area": ("Outside diameter, wall [m].", "Steel area π t (D − t) [m²]."),
    "longitudinal_resistance_per_m": ("Steel resistivity [Ω·m]; D, t [m].", "Line resistance ρ / A [Ω/m]."),
    "parallel_resistance": ("Branch resistances [Ω].", "1 / Σ(1/R) [Ω]."),
    "conservative_metallic_drop": ("R′ [Ω/m]; demand per length [A/m]; length [m].", "Metallic drop R′ q L² [V]."),
    "positive_quadratic_root": ("a, b, c.", "Positive root of a x² + b x + c = 0, else ValueError."),
    "resistance_proximity_factor": ("Anode-to-structure distance [m].", "1.0 or 1.3; ValueError below 0.15 m."),
    "short_flush_or_bracelet": ("ρ [Ω·m]; exposed area [m²].", "R = 0.315 ρ / √A [Ω]."),
    "short_slender_standoff": ("ρ [Ω·m]; L, r [m], L < 4r.", "Short stand-off resistance [Ω]."),
    "slender_standoff": ("ρ [Ω·m]; L, r [m].", "Long or short stand-off form chosen by L / r (finding F4)."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not table values, a
# product or a design case.
INPUTS = {
    "area_m2": 2000.0, "mean_density_A_m2": 0.070, "final_density_A_m2": 0.090,
    "breakdown_a": 0.05, "breakdown_b": 0.02, "life_years": 20.0,
    "capacity_Ah_kg": 2000.0, "utilisation": 0.90,
    "anode_length_m": 2.0, "anode_net_mass_kg": 200.0, "alloy_density_kg_m3": 2700.0,
    "resistivity_ohm_m": 0.30, "driving_voltage_V": 0.25, "close_distance_m": 0.20,
    "flush": {"length_m": 1.0, "width_m": 0.20, "thickness_m": 0.05},
    "bracelet_area_m2": 0.50,
    "pipe": {"outer_diameter_m": 0.5, "wall_m": 0.025, "steel_resistivity_ohm_m": 2.0e-7,
             "demand_A_m": 0.0034, "length_m": 100.0},
    "count_check": {"demand_A": 2.1, "output_A": 0.7},
    "sweep_resistivity_ohm_m": [0.20, 0.25, 0.30, 0.50, 1.00, 1.50],
    "sweep_length_over_radius": [1.0, 2.0, 3.0, 3.999, 4.0, 6.0, 10.0],
    "sweep_radius_m": 0.10,
    "breakdown_check": {"a": 0.10, "b": 0.05, "life_years": 30.0},
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public kernel on the synthetic inputs."""
    from digitalmodel.cathodic_protection import _kernels as k

    i = INPUTS
    a, b, life = i["breakdown_a"], i["breakdown_b"], i["life_years"]
    f_mean = k.coating_breakdown_mean(a, b, life)
    f_final = k.coating_breakdown_final(a, b, life)
    i_mean = k.current_demand(i["area_m2"], i["mean_density_A_m2"], f_mean)
    i_final = k.current_demand(i["area_m2"], i["final_density_A_m2"], f_final)
    mass = k.anode_mass(i_mean, life, i["capacity_Ah_kg"], i["utilisation"])
    radius = k.equivalent_radius_from_mass(
        i["anode_net_mass_kg"], i["anode_length_m"], i["alloy_density_kg_m3"])
    rho, L = i["resistivity_ohm_m"], i["anode_length_m"]
    r_free = k.slender_standoff(rho, L, radius)
    r_close = r_free * k.resistance_proximity_factor(i["close_distance_m"])
    out = k.anode_current_output(i["driving_voltage_V"], r_free)
    fl, p, cc = i["flush"], i["pipe"], i["count_check"]
    r_line = k.longitudinal_resistance_per_m(
        p["steel_resistivity_ohm_m"], p["outer_diameter_m"], p["wall_m"])
    worked = {
        "breakdown_mean": f_mean, "breakdown_final": f_final,
        "demand_mean_A": i_mean, "demand_final_A": i_final,
        "net_mass_kg": mass,
        "consumed_mass_kg": k.mass_consumed(i_mean, life, i["capacity_Ah_kg"]),
        "count_by_mass": k.anode_count(mass, i["anode_net_mass_kg"]),
        "count_by_mass_even": k.anode_count(mass, i["anode_net_mass_kg"], round_to_even=True),
        "equivalent_radius_m": radius,
        "resistance_free_ohm": r_free, "resistance_close_ohm": r_close,
        "anode_output_A": out,
        "count_by_final_current": k.anodes_for_current(i_final, out),
        "long_flush_ohm": k.long_flush(rho, fl["length_m"], fl["width_m"], fl["thickness_m"]),
        "bracelet_ohm": k.short_flush_or_bracelet(rho, i["bracelet_area_m2"]),
        "pipe_steel_area_m2": k.pipeline_steel_area(p["outer_diameter_m"], p["wall_m"]),
        "pipe_line_resistance_ohm_m": r_line,
        "pipe_metallic_drop_V": k.conservative_metallic_drop(r_line, p["demand_A_m"], p["length_m"]),
        "count_check_quotient": cc["demand_A"] / cc["output_A"],
        "count_check_anodes": k.anodes_for_current(cc["demand_A"], cc["output_A"]),
    }
    resistivity_sweep = []
    for rho_s in i["sweep_resistivity_ohm_m"]:
        r_s = k.slender_standoff(rho_s, L, radius)
        o_s = k.anode_current_output(i["driving_voltage_V"], r_s)
        resistivity_sweep.append({"resistivity_ohm_m": rho_s, "resistance_ohm": r_s,
                                  "output_A": o_s, "count": k.anodes_for_current(i_final, o_s)})
    r0 = i["sweep_radius_m"]
    shape_sweep = []
    for ratio in i["sweep_length_over_radius"]:
        L_s = ratio * r0
        row = {"length_over_radius": ratio, "length_m": L_s,
               "selected_ohm": k.slender_standoff(rho, L_s, r0),
               "form": "long" if L_s >= k.SLENDER_LENGTH_RATIO * r0 else "short"}
        shape_sweep.append(row)
    # Finding F4: both forms evaluated at the L = 4r boundary.
    L4 = 4.0 * r0
    ratio4 = r0 / (2.0 * L4)
    short_at_4 = (rho / (2 * math.pi * L4)) * (
        math.log((2 * L4 / r0) * (1 + math.sqrt(1 + ratio4**2))) + ratio4 - math.sqrt(1 + ratio4**2))
    bc = i["breakdown_check"]
    boundary = {"long_ohm": k.long_slender_standoff(rho, L4, r0), "short_form_ohm": short_at_4}
    # Finding F3: kernel mean against the time average of the capped linear model.
    t_cap = (1.0 - bc["a"]) / bc["b"]
    tf = bc["life_years"]
    avg = ((bc["a"] * t_cap + bc["b"] * t_cap**2 / 2) + (tf - t_cap)) / tf if t_cap < tf else None
    breakdown = {"kernel_mean": k.coating_breakdown_mean(bc["a"], bc["b"], tf),
                 "kernel_final": k.coating_breakdown_final(bc["a"], bc["b"], tf),
                 "time_to_bare_years": t_cap, "time_average_capped": avg}
    return {"inputs": i, "worked": worked, "resistivity_sweep": resistivity_sweep,
            "shape_sweep": shape_sweep, "boundary_check": boundary,
            "breakdown_check": breakdown}


def inventory_rows():
    """Bind the inventory to the kernel's declared public names."""
    tree = ast.parse((ROOT / KERNEL).read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, ast.Assign) and any(
                isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            names = [e.value for e in node.value.elts]
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from _kernels.__all__")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w = data["inputs"], data["worked"]
    bnd, bc = data["boundary_check"], data["breakdown_check"]
    bci = data["inputs"]["breakdown_check"]
    step = bnd["short_form_ohm"] / bnd["long_ohm"] - 1
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    rho_rows = "".join(
        f"<tr><td>{s['resistivity_ohm_m']:.2f}</td><td>{s['resistance_ohm']:.5f}</td>"
        f"<td>{s['output_A']:.4f}</td><td>{s['count']}</td></tr>"
        for s in data["resistivity_sweep"])
    shape_rows = "".join(
        f"<tr><td>{s['length_over_radius']:g}</td><td>{s['length_m']:.4f}</td>"
        f"<td>{esc(s['form'])}</td><td>{s['selected_ohm']:.5f}</td></tr>"
        for s in data["shape_sweep"])
    # Figure: resistance against L/r for r = 0.1 m, showing the step at L = 4r.
    pts = [(s["length_over_radius"], s["selected_ohm"]) for s in data["shape_sweep"]]
    r_max = max(v for _, v in pts)

    def xy(x, y):
        return 70 + 560 * (x - 1) / 9, 170 - 140 * y / r_max
    short = " ".join(f"{xy(x, y)[0]:.1f},{xy(x, y)[1]:.1f}" for x, y in pts if x < 4)
    long_ = " ".join(f"{xy(x, y)[0]:.1f},{xy(x, y)[1]:.1f}" for x, y in pts if x >= 4)
    dots = "".join(f'<circle cx="{xy(x, y)[0]:.1f}" cy="{xy(x, y)[1]:.1f}" r="4" fill="var(--brand)"/>'
                   for x, y in pts)
    x4 = xy(4, 0)[0]
    figure = (f'<svg viewBox="0 0 720 210" role="img" aria-label="Stand-off anode resistance against L over r">'
              f'<line x1="{x4:.1f}" y1="20" x2="{x4:.1f}" y2="170" stroke="currentColor" stroke-dasharray="4 3"/>'
              f'<text x="{x4 + 6:.1f}" y="30">L = 4r</text>'
              f'<polyline points="{short}" fill="none" stroke="var(--brand)" stroke-width="2"/>'
              f'<polyline points="{long_}" fill="none" stroke="var(--brand)" stroke-width="2"/>{dots}'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<text x="60" y="195">L/r = 1</text><text x="580" y="195">L/r = 10</text>'
              f'<text x="10" y="{xy(1, r_max)[1] + 4:.1f}">{r_max:.3f} Ω</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Cathodic protection formula kernel module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Cathodic protection formula kernel module report</h1>
<p>Current demand, anode mass, coating breakdown, anode resistance and anode counts for sacrificial-anode design; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic coated surface of 2000 m² over 20 years, the kernel gives a mean current demand of {w['demand_mean_A']:.3f} A, a final demand of {w['demand_final_A']:.3f} A and a net anode mass of {w['net_mass_kg']:.3f} kg, which needs {w['count_by_mass']} anodes of 200 kg net by mass [H, S]. A 2.000 m stand-off anode of equivalent radius {w['equivalent_radius_m'] * 1e3:.3f} mm in water of 0.30 Ω·m has a resistance of {w['resistance_free_ohm']:.5f} Ω and delivers {w['anode_output_A']:.4f} A at a 0.25 V driving voltage; the final demand then needs {w['count_by_final_current']} anodes by current, with the initial geometry [H, S]. Every value agrees with the closed forms written out in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found one defect (F1): an anode count could exceed the need by one when the demand was an exact multiple of the unit output or mass, because binary rounding pushed the quotient just above the integer. It is fixed in the kernel and, from revision B, in three routes that counted on their own; finding F6 lists the counting sites still outside the kernel. F3 is answered from DNV-RP-B401 (2010) 6.4.5; F2, F4, F5 and F6 are open, and none of them changes a method in this report. The kernel computes formulas only; table values (current densities, capacities, breakdown constants, driving voltages) come from the edition-keyed table modules and are outside this report.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> has about 70 modules: edition-keyed DNV-RP-B401 and DNV-RP-F103 table lookups, ISO 15589-2 and API RP 1632 routes, ship, tank-bottom, impressed-current, survey and reporting workflows [S]. The B401, F103, ISO 15589-2, anode-sizing, ABS ship, marine-structure and pipeline-end bank routes take the terms they use from one formula kernel, <code>_kernels.py</code> (#2211): current demand, anode mass, the linear coating breakdown model, anode output, the anode resistance forms and the pipeline-end bank terms [S]. <code>api_rp_1632</code> is the exception: it computes its own current demand, Dwight rod resistance and anode output, the output as ΔE / (2 R), half the kernel's ΔE / R for the same ΔE and R, and takes only the anode count from the kernel [S]. Anode counts go through the kernel in the B401, F103, anode-sizing, ABS ship and marine-structure routes and, from revision B, in <code>pipeline_cp.anode_spacing</code>, <code>api_rp_1632.number_of_anodes</code> and the <code>pipeline_anode_bank</code> mass count, which took their own ceiling before; the counting sites that still do are listed in finding F6 [S, T]. This report covers that kernel: the names in its <code>__all__</code>, one worked example and two sweeps. The table modules and workflows are listed for follow-up reports on issue #7101.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not values read from a DNV, ISO or API table, a product data sheet or a design case. The module default alloy density is not used; the density is given explicitly.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Surface area A</td><td>{i['area_m2']:.0f}</td><td>m²</td><td>[H]</td></tr>
<tr><td>Mean and final current density</td><td>{i['mean_density_A_m2']:.3f}; {i['final_density_A_m2']:.3f}</td><td>A/m²</td><td>[H]</td></tr>
<tr><td>Coating breakdown constants a, b</td><td>{i['breakdown_a']:.2f}; {i['breakdown_b']:.2f}</td><td>-; 1/yr</td><td>[H]</td></tr>
<tr><td>Design life t<sub>f</sub></td><td>{i['life_years']:.0f}</td><td>yr</td><td>[H]</td></tr>
<tr><td>Electrochemical capacity ε; utilisation u</td><td>{i['capacity_Ah_kg']:.0f}; {i['utilisation']:.2f}</td><td>Ah/kg; -</td><td>[H]</td></tr>
<tr><td>Anode length; net mass; alloy density</td><td>{i['anode_length_m']:.3f}; {i['anode_net_mass_kg']:.0f}; {i['alloy_density_kg_m3']:.0f}</td><td>m; kg; kg/m³</td><td>[H]</td></tr>
<tr><td>Water resistivity ρ</td><td>{i['resistivity_ohm_m']:.2f}</td><td>Ω·m</td><td>[H]</td></tr>
<tr><td>Driving voltage ΔE</td><td>{i['driving_voltage_V']:.2f}</td><td>V</td><td>[H]</td></tr>
<tr><td>Close stand-off distance</td><td>{i['close_distance_m']:.2f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Flush anode length, width, thickness</td><td>{i['flush']['length_m']:.3f}; {i['flush']['width_m']:.3f}; {i['flush']['thickness_m']:.3f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Bracelet exposed area</td><td>{i['bracelet_area_m2']:.2f}</td><td>m²</td><td>[H]</td></tr>
<tr><td>Pipe D, wall t, steel resistivity, demand, length</td><td>{i['pipe']['outer_diameter_m']:.3f}; {i['pipe']['wall_m']:.3f}; {i['pipe']['steel_resistivity_ohm_m']:.1e}; {i['pipe']['demand_A_m']:.4f}; {i['pipe']['length_m']:.0f}</td><td>m; m; Ω·m; A/m; m</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>The kernel docstring attributes its formulas to DNV-RP-B401 Sec. 7 and Table 10-7, and states that they are identical in ISO 15589-2 and DNV-RP-F103 [S]. Current demand I<sub>c</sub> = A i<sub>c</sub> f<sub>c</sub>. Net anode mass M = I<sub>cm</sub> t<sub>f</sub> 8760 / (u ε). Coating breakdown f<sub>c</sub>(t) = a + b t, mean a + b t<sub>f</sub> / 2 and final a + b t<sub>f</sub>, each capped at 1. Anode output I<sub>a</sub> = ΔE / R<sub>a</sub>. Resistance: long slender stand-off (L ≥ 4r) R = ρ / (2πL) (ln(4L/r) − 1); short slender stand-off (L &lt; 4r) R = ρ / (2πL) [ln((2L/r)(1 + √(1 + (r/2L)²))) + r/(2L) − √(1 + (r/2L)²)]; long flush R = ρ / (2S), S = (L + W) / 2; short flush and bracelet R = 0.315 ρ / √A; a factor of 1.3 for a stand-off of 0.15 to 0.30 m [S]. The clause, table and equation numbers are those written in the module; they are not checked against a publisher copy in this report (finding F5).</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of <code>_kernels.py</code> (<code>__all__</code>); the package re-exports the functions with a <code>kernel_</code> prefix.</p>
<h2 id="s5">5. Worked example</h2>
<p>Coating breakdown: f<sub>cm</sub> = 0.05 + 0.02 × 20 / 2 = 0.25; f<sub>cf</sub> = 0.05 + 0.02 × 20 = 0.45. Demand: I<sub>cm</sub> = 2000 × 0.070 × 0.25 = 35.000 A; I<sub>cf</sub> = 2000 × 0.090 × 0.45 = 81.000 A [H].</p>
<p>Mass: M = 35 × 20 × 8760 / (0.90 × 2000) = 6 132 000 / 1800 = 3406.667 kg. By mass, 3406.667 / 200 = 17.03, so 18 anodes; 18 is already even. The alloy dissolved over the life at the mean current is 35 × 20 × 8760 / 2000 = 3066.000 kg, which is u × M [H].</p>
<p>Resistance: r = √(200 / (π × 2.0 × 2700)) = √(0.0117893) = 0.108579 m; L / r = 18.42 ≥ 4, so the long form applies. R = 0.30 / (4π) × (ln(8 / 0.108579) − 1) = 0.0238732 × (4.29975 − 1) = 0.078775 Ω; at a 0.20 m stand-off 1.3 × R = 0.102408 Ω. Output I<sub>a</sub> = 0.25 / 0.078775 = 3.1736 A; by final current 81 / 3.1736 = 25.52, so 26 anodes. The final-current count here uses the initial anode geometry; end-of-life geometry is applied by the anode sizing routes, not by the kernel [H, S].</p>
<p>Other forms: long flush S = (1.0 + 0.2) / 2 = 0.6 m and R = 0.30 / 1.2 = 0.25000 Ω; bracelet R = 0.315 × 0.30 / √0.5 = 0.13364 Ω. Pipe: A = π × 0.025 × (0.5 − 0.025) = 0.0373064 m², R′ = 2.0e-7 / 0.0373064 = 5.36101e-6 Ω/m and R′ q L² = 5.36101e-6 × 0.0034 × 100² = 1.82274e-4 V [H].</p>
<p>Count check (F1): 2.1 A of demand at 0.7 A per anode needs 3 anodes. In binary floating point 2.1 / 0.7 = {w['count_check_quotient']!r}; the kernel now returns {w['count_check_anodes']} [H, S, T].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/cathodic_protection/test_kernels.py</code> holds hand-derived values for every kernel function and the F1 count cases, including a demand one part in a million above an exact multiple, which still adds an anode. <code>tests/reporting/test_cathodic_protection_module_report.py</code> recomputes every worked value and both sweeps from the closed forms written out with numbers, on the committed <a href="results.json">results.json</a> and on a fresh call of the public API; it rebuilds the report byte for byte and checks the manifest digests [T]. The comparator is closed-form hand arithmetic only; no cited worked example, measured anode output or other program is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Quantity</th><th>Value</th><th>Unit</th></tr></thead><tbody>
<tr><td>Mean and final breakdown factor</td><td>{w['breakdown_mean']:.3f}; {w['breakdown_final']:.3f}</td><td>-</td></tr>
<tr><td>Mean and final current demand</td><td>{w['demand_mean_A']:.3f}; {w['demand_final_A']:.3f}</td><td>A</td></tr>
<tr><td>Net anode mass; alloy dissolved</td><td>{w['net_mass_kg']:.3f}; {w['consumed_mass_kg']:.3f}</td><td>kg</td></tr>
<tr><td>Anodes by mass (plain; even)</td><td>{w['count_by_mass']}; {w['count_by_mass_even']}</td><td>-</td></tr>
<tr><td>Equivalent radius</td><td>{w['equivalent_radius_m'] * 1e3:.3f}</td><td>mm</td></tr>
<tr><td>Stand-off resistance (free; 0.20 m)</td><td>{w['resistance_free_ohm']:.5f}; {w['resistance_close_ohm']:.5f}</td><td>Ω</td></tr>
<tr><td>Anode output; anodes by final current</td><td>{w['anode_output_A']:.4f}; {w['count_by_final_current']}</td><td>A; -</td></tr>
<tr><td>Long flush; bracelet resistance</td><td>{w['long_flush_ohm']:.5f}; {w['bracelet_ohm']:.5f}</td><td>Ω</td></tr>
<tr><td>Pipe steel area; line resistance; metallic drop</td><td>{w['pipe_steel_area_m2']:.7f}; {w['pipe_line_resistance_ohm_m']:.5e}; {w['pipe_metallic_drop_V']:.5e}</td><td>m²; Ω/m; V</td></tr>
</tbody></table>
<p class="caption">Table 4. Worked-example results from the public kernel.</p>
<table><thead><tr><th>ρ [Ω·m]</th><th>R [Ω]</th><th>I<sub>a</sub> [A]</th><th>Anodes for 81 A</th></tr></thead><tbody>{rho_rows}</tbody></table>
<p class="caption">Table 5. Resistivity sweep, other inputs as the worked example. Resistance and count scale with ρ; the count by final current rises from 18 to 128 over the range.</p>
<table><thead><tr><th>L / r</th><th>L [m]</th><th>Form</th><th>R [Ω]</th></tr></thead><tbody>{shape_rows}</tbody></table>
<p class="caption">Table 6. Stand-off resistance against L / r at r = 0.100 m and ρ = 0.30 Ω·m, through <code>slender_standoff</code>.</p>
<figure>{figure}<figcaption>Figure 1. Stand-off anode resistance against L / r from the public kernel; the line breaks at L = 4r where the form changes (finding F4) [H, S].</figcaption></figure>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>anode_count</code> and <code>anodes_for_current</code> took <code>math.ceil</code> of a floating-point quotient. For an exact multiple the quotient can round just above the integer: 2.1 / 0.7 = 3.0000000000000004 gave 4 anodes, 4.2 / 0.6 gave 8 instead of 7. A quotient within a relative 1e-12 of an integer is now taken as that integer; a real excess, such as one part in a million, still adds an anode [S, T]. The 3936 package tests pass unchanged. Revision A said this covered every sacrificial-anode route; three routes counted on their own and kept the defect: <code>pipeline_cp.anode_spacing</code> gave 4 anodes for 2.1 A at 0.7 A and 8 for 4.2 A at 0.6 A, and its recount by pitch gave 28 for 7000 / (7000 / 27) = 27.000000000000004; <code>api_rp_1632.number_of_anodes</code> and the <code>pipeline_anode_bank</code> mass count did the same. From revision B they use the kernel ceiling and give 3, 7 and 27; <code>tests/cathodic_protection/test_route_anode_counts_7229.py</code> holds the cases [S, T].</li>
<li><b>F2, open.</b> <code>ANODE_DENSITY_ALZNI</code> = 2750 kg/m³ is the default of <code>equivalent_radius_from_mass</code>; the module calls it typical and states that B401 does not tabulate it. No source is cited [S]. Callers should supply the alloy density from the anode data sheet; the radius scales with ρ<sup>−1/2</sup>, so a 2 % density error moves r by about 1 %.</li>
<li><b>F3, answered.</b> <code>coating_breakdown_mean</code> caps a + b t<sub>f</sub> / 2 at 1 after averaging. When the linear model reaches 1 during the life, this is larger than the time average of the capped model: a = 0.10, b = 0.05, t<sub>f</sub> = 30 yr gives {bc['kernel_mean']:.3f} against a time average of {bc['time_average_capped']:.3f} (bare at {bc['time_to_bare_years']:.0f} yr), {100 * (bc['kernel_mean'] / bc['time_average_capped'] - 1):.1f} % more mean current and anode mass [H, S]. DNV-RP-B401 (October 2010) 6.4.5 answers this: a value from 6.4.4 above 1 is replaced by f<sub>cf</sub> = 1, and when the design life of the CP system exceeds the calculated life of the coating, f<sub>cm</sub> may be calculated as 1 − (1 − a)² / (2 b t<sub>f</sub>), here 1 − {(1 - bci['a'])**2:.2f} / {2 * bci['b'] * bci['life_years']:.0f} = {1 - (1 - bci['a'])**2 / (2 * bci['b'] * bci['life_years']):.3f}, the capped time average [R]. The clause permits this ("may") and does not require it, so the kernel value is permitted; it gives the larger mean current and anode mass. No method is changed.</li>
<li><b>F4, open.</b> The long and short stand-off forms do not meet at L = 4r. At r = 0.100 m and ρ = 0.30 Ω·m, the long form gives {bnd['long_ohm']:.5f} Ω and the short form {bnd['short_form_ohm']:.5f} Ω, a step of {100 * step:.1f} % (Table 6, L / r 3.999 and 4) [H, S]. The step belongs to the formula pair as written in the module, not to the code; an anode near the boundary should be reported with both values.</li>
<li><b>F5, open.</b> The clause, table and equation numbers in the kernel (B401 Sec. 7.4 Eq. 1, Sec. 7.7 Eq. 2, Sec. 7.8, Table 10-7 notes 1 and 2; F103 Eqs. 12, 15 and 20) are not checked against publisher copies in this report. The B401 numbering differs between editions, and the kernel takes no edition argument [S].</li>
<li><b>F6, open.</b> These counting sites still take their own <code>math.ceil</code> of a floating-point quotient, so an exact multiple can add an anode there: <code>engine_adapter._run_f103</code>, the count by project maximum pitch (its guard adds an anode when length / pitch rounds down, but none is removed when it rounds up: 7000 / (7000 / 27) = 27.000000000000004 gives 28); <code>engine_adapter._run_abs_ships_legacy</code>, the ceiling of the legacy solver's count; and <code>report_verification._quantity_rows</code>, the recount table for the published examples [S]. <code>pipeline_cp.calculate_anode_spacing</code> counts in exact decimal fractions and <code>fuel_system_cp</code> divides by 2.0, which is exact in binary, so neither adds an anode for an exact multiple [S]. Impressed-current counts (<code>iccp_design</code>) are outside this report.</li>
<li>NOT_EVALUATED: table values (current densities, capacities, utilisation factors, breakdown constants, closed-circuit potentials), end-of-life anode geometry, anode distribution, attenuation along a pipeline beyond the kernel terms, impressed-current systems, interference and any code acceptance check. Those belong to the table modules and workflows.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F5 needs a reading of the held DNV-RP-B401 and DNV-RP-F103 editions before any result changes: the clause numbers by edition. The counting sites of F6 are recommended to use the kernel ceiling. Whether to adopt the 6.4.5 capped average of F3 is a design choice for the route owners. F2 is recommended to become a required input or a cited value. Follow-up module reports should cover the edition-keyed table modules (<code>b401_tables</code>, <code>f103_tables</code>), the design routes (<code>dnv_rp_b401</code>, <code>dnv_rp_f103</code>, <code>iso_15589_2</code>, <code>api_rp_1632</code>, <code>anode_sizing</code>) and the ship, tank-bottom and impressed-current workflows.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in sections 5 and 8.</li>
<li>[S] Module source; digests below. Formula attributions are the module's own (DNV-RP-B401, ISO 15589-2, DNV-RP-F103) and are not checked here.</li>
<li>[T] The two test files named in section 6, and <code>tests/cathodic_protection/test_route_anode_counts_7229.py</code> for the routes of F1.</li>
<li>[R] DNV-RP-B401, Cathodic protection design, October 2010, 6.4.5, p. 14 (DNV publisher copy, read in the after-merge review of #7229, not in this report).</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Cathodic protection formula kernel module report

The [module report](index.html) reviews the shared sacrificial-anode formula
kernel `src/digitalmodel/cathodic_protection/_kernels.py`, works one synthetic
anode design by hand (demand, mass, resistance, output and counts), and sweeps
water resistivity and anode length over radius. It records one fixed defect
(an extra anode for an exact multiple, fixed in the kernel and in three
routes that counted on their own), one finding answered from DNV-RP-B401
(2010) 6.4.5 and four open findings. The table modules and workflows of the
package are outside this report.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_cathodic_protection_module_report.py --output-dir docs/reports/modules/cathodic_protection
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_cathodic_protection_module_report.py` checks the hand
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
