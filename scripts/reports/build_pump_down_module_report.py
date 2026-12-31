# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the well completion pump-down module report (#7861)."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/well/completion/pump_down"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: public API inventory, a synthetic plug-and-perf "
        "pump-down stage worked by hand (bypass geometry, lumped lateral "
        "resistance, solved line speed, idealized cable tension and stretch), "
        "a rate and lateral-position table, the nominal drift screen and open "
        "findings F1 to F5. No change in method."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": (
        "The buoyancy factor now rejects fluid density at or above the material "
        "density because the hanging weight must remain positive. The worked "
        "example uses supplied buoyed weights and its results are unchanged."
    ),
}, {
    "revision": "C", "date": "2026-12-26",
    "change": "Convert angle quantities to degrees and enforce the stall, open-bore, static-loss and tool geometry limits.",
}, {
    "revision": "D", "date": "2026-12-27",
    "change": "Show the calculated stall boundary between the first two lateral positions in Figure 1.",
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "_validation.py", "geometry.py", "restriction.py",
        "kinematics.py", "force_balance.py", "friction.py", "envelope.py",
        "transients.py",
    )
] + [
    "scripts/reports/build_pump_down_module_report.py",
    "tests/reporting/test_pump_down_module_report.py",
    "tests/well/completion/test_pump_down.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "BypassGeometry": (
        "Casing, plug and bypass areas [m²]; bypass ratio β [-].",
        "Validated record: Ab = Ac − Ap and β = Ab / Ac to 1e-12.",
    ),
    "api_drift": (
        "Casing ID [in, or a quantity].",
        "Nominal drift [in] = ID − 0.125 in (API Spec 5CT mandrel allowance below 9-5/8 in OD).",
    ),
    "bypass": (
        "Casing ID and plug OD [in, or quantities].",
        "BypassGeometry from circle areas.",
    ),
    "runnable": (
        "Tool OD, drift and minimum radial clearance [in]; clearance default 0.10 in (task criterion).",
        "True when (drift − OD) / 2 ≥ clearance.",
    ),
    "rate_position_table": (
        "Rates [m³/s]; lateral positions [m]; BypassGeometry; density [kg/m³]; buoyed BHA [N] and cable [N/m] weights; vertical cable length [m]; EA [N]; weak point [N]; μ, e, K.",
        "One row per rate and position: β, bypass velocity, Δp, driving and static force, resistance, line speed, slip, stall, tensions, weak-point margin, stretch.",
    ),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a well, tool or job.
INPUTS = {
    "casing_id_in": 4.0, "plug_od_in": 3.0, "density_kg_m3": 1000.0,
    "k": 2.0, "mu": 0.30, "eccentricity": 0.12,
    "buoyed_bha_weight_N": 2000.0, "buoyed_cable_weight_N_m": 3.0,
    "vertical_length_m": 3000.0, "cable_axial_stiffness_N": 5.0e6,
    "weak_point_N": 40000.0, "tight_tool_od_in": 3.7,
    "worked_rate_m3_s": 0.08, "worked_position_m": 1000.0,
    "rates_m3_s": [0.04, 0.08, 0.12],
    "lateral_positions_m": [0.0, 500.0, 1000.0, 2000.0],
}
UNITS = {
    "rate": ("rate_m3_s", "m**3/s"), "lateral_position": ("lateral_position_m", "m"),
    "bypass_velocity": ("bypass_velocity_m_s", "m/s"), "pressure_drop": ("pressure_drop_Pa", "Pa"),
    "driving_force": ("driving_force_N", "N"), "static_driving_force": ("static_driving_force_N", "N"),
    "resisting_force": ("resisting_force_N", "N"), "line_speed": ("line_speed_m_s", "m/s"),
    "surface_tension": ("surface_tension_N", "N"), "cable_head_tension": ("cable_head_tension_N", "N"),
    "max_tension": ("max_tension_N", "N"), "weak_point_margin": ("weak_point_margin_N", "N"),
    "stretch": ("stretch_m", "m"),
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def plain(row):
    """Strip Pint quantities to SI magnitudes with unit-named keys."""
    out = {"beta": row["beta"], "stall": row["stall"],
           "slip_fraction": row["slip_fraction"], "tension_basis": row["tension_basis"]}
    for key, (name, unit) in UNITS.items():
        out[name] = float(row[key].to(unit).magnitude)
    return out


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.well.completion.pump_down import (
        api_drift, bypass, rate_position_table, runnable)

    i = INPUTS
    geometry = bypass(i["casing_id_in"], i["plug_od_in"])
    common = dict(
        geometry=geometry, density=i["density_kg_m3"],
        buoyed_bha_weight=i["buoyed_bha_weight_N"],
        buoyed_cable_weight=i["buoyed_cable_weight_N_m"],
        vertical_length=i["vertical_length_m"],
        cable_axial_stiffness=i["cable_axial_stiffness_N"],
        weak_point=i["weak_point_N"], mu=i["mu"], eccentricity=i["eccentricity"], k=i["k"])
    worked = rate_position_table(rates=[i["worked_rate_m3_s"]],
                                 lateral_positions=[i["worked_position_m"]], **common)
    table = rate_position_table(rates=i["rates_m3_s"],
                                lateral_positions=i["lateral_positions_m"], **common)
    drift = api_drift(i["casing_id_in"])
    return {
        "inputs": i,
        "geometry": {
            "casing_area_m2": float(geometry.casing_area.to("m**2").magnitude),
            "plug_area_m2": float(geometry.plug_area.to("m**2").magnitude),
            "bypass_area_m2": float(geometry.bypass_area.to("m**2").magnitude),
            "beta": geometry.beta,
        },
        "drift": {
            "api_drift_in": drift,
            "runnable_plug": runnable(i["plug_od_in"], drift),
            "runnable_tight_tool": runnable(i["tight_tool_od_in"], drift),
        },
        "worked": plain(worked[0]),
        "citations": [dict(c) for c in worked[0]["citations"]],
        "table": [plain(r) for r in table],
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


def row_cells(r):
    state = "stall" if r["stall"] else "moving"
    return (f"<td>{r['rate_m3_s']:.2f}</td><td>{r['lateral_position_m']:.0f}</td>"
            f"<td>{r['resisting_force_N']:.1f}</td><td>{r['static_driving_force_N']:.1f}</td>"
            f"<td>{r['slip_fraction']:.4f}</td><td>{r['line_speed_m_s']:.4f}</td>"
            f"<td>{r['pressure_drop_Pa'] / 1e3:.3f}</td><td>{r['max_tension_N']:.1f}</td>"
            f"<td>{r['stretch_m']:.4f}</td><td>{state}</td>")


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, g, w, d = data["inputs"], data["geometry"], data["worked"], data["drift"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    cites = "".join(
        f"<li>{esc(c['method'])}: {esc(c['source'])}"
        + (f' (<a href="{esc(c["url"])}">link</a>)' if "url" in c else "") + "</li>"
        for c in data["citations"])
    head = ("<thead><tr><th>Q [m³/s]</th><th>L<sub>lat</sub> [m]</th><th>F<sub>res</sub> [N]</th>"
            "<th>F<sub>static</sub> [N]</th><th>σ [-]</th><th>v<sub>t</sub> [m/s]</th><th>Δp [kPa]</th>"
            "<th>T<sub>max</sub> [N]</th><th>Stretch [m]</th><th>State</th></tr></thead>")
    table_rows = "".join(f"<tr>{row_cells(r)}</tr>" for r in data["table"])
    # Figure: line speed against lateral position, one line per rate.
    xmax, ymax = 2000.0, 15.0

    def xy(x, y):
        return 70 + 560 * x / xmax, 170 - 140 * y / ymax
    # Horizontal resistance grows linearly with deployed cable length.
    first = data["table"][0]
    slope = i["mu"] * (1 + i["eccentricity"]) * i["buoyed_cable_weight_N_m"]
    stall = (first["static_driving_force_N"] - first["resisting_force_N"]) / slope
    lines = []
    for rate in i["rates_m3_s"]:
        pts = [xy(r["lateral_position_m"], r["line_speed_m_s"]) for r in data["table"]
               if r["rate_m3_s"] == rate]
        curve = pts
        if rate == first["rate_m3_s"]:
            # Resolve the square-root speed curve before stall (section 4).
            curve = []
            for length in range(0, math.ceil(stall), 20):
                load = first["resisting_force_N"] + slope * length
                slip = math.sqrt(load / first["static_driving_force_N"])
                curve.append(xy(length, rate / g["casing_area_m2"] * (1 - slip)))
            curve.extend([xy(stall, 0), *pts[1:]])
        poly = " ".join(f"{x:.1f},{y:.1f}" for x, y in curve)
        dots = "".join(f'<circle cx="{x:.1f}" cy="{y:.1f}" r="3" fill="var(--brand)"/>' for x, y in pts)
        lines.append(f'<polyline points="{poly}" fill="none" stroke="var(--brand)" stroke-width="2"/>{dots}'
                     f'<text x="{pts[0][0] + 6:.1f}" y="{pts[0][1] - 6:.1f}">Q = {rate:.2f} m³/s</text>')
    figure = (f'<svg viewBox="0 0 720 215" role="img" aria-label="Line speed against lateral position">'
              f'{"".join(lines)}<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<line x1="70" y1="30" x2="70" y2="170" stroke="currentColor"/>'
              f'<text x="10" y="35">15 m/s</text><text x="30" y="174">0</text>'
              f'<text x="62" y="190">0</text><text x="600" y="190">2000 m</text>'
              f'<text x="260" y="208">lateral cable position [m]</text></svg>')
    ac, ab = g["casing_area_m2"], g["bypass_area_m2"]
    q, L = i["worked_rate_m3_s"], i["worked_position_m"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Pump-down conveyance module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Pump-down conveyance module report</h1>
<p>Steady plug-and-perf pump-down screen of <code>well/completion/pump_down</code>; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic 3.000 in plug in a 4.000 in casing bore, 1000 m along a horizontal lateral and pumped with water at {q:.2f} m³/s, the public API gives a lumped resistance of {w['resisting_force_N']:.1f} N, a static driving force of {w['static_driving_force_N']:.1f} N and a solved line speed of {w['line_speed_m_s']:.4f} m/s with a bypass fraction σ = {w['slip_fraction']:.4f} [H, S]. The moving driving force equals the resistance, as the force balance requires. The idealized maximum cable tension is {w['max_tension_N']:.1f} N at surface, a margin of {w['weak_point_margin_N']:.1f} N to the synthetic 40 000 N weak point, and the cable stretch is {w['stretch_m']:.4f} m [H, S]. Every value agrees with the closed forms in section 5 to a relative tolerance of 1e-9 [T].</p>
<p>The code review found no defect that changes a result. Five findings are recorded in section 8: the package <code>__all__</code> exposes five of the implemented functions, the coefficients μ, e and K and the 0.10 in clearance are task assumptions without a field calibration, the weak-point margin uses the maximum tension along the cable, and the premature-set margin and pumpability envelope are not built (#3820). The screen is steady and idealized; no time-domain, build-section or vendor qualification is made.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p><code>well/completion</code> holds one sub-package, <code>{PACKAGE}</code>: the steady conveyance core for pumping a wireline plug and gun string along a cased lateral [S]. This report covers the names in the package <code>__all__</code>, one worked stage and a rate and position table. The sub-modules also implement a minimum-curvature tension profile, Darcy and power-law friction gradients, the steady surface treating pressure and a Joukowsky pressure-step screen; these are checked by the existing tests in <code>tests/well/completion/</code> and are listed, not worked, here (finding F1).</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a casing size, a tool, a cable certificate or a job record. The coefficients μ, e and K take the module defaults, which the module describes as representative task assumptions requiring field calibration [S].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Casing bore ID; plug OD</td><td>{i['casing_id_in']:.3f}; {i['plug_od_in']:.3f}</td><td>in</td><td>[H]</td></tr>
<tr><td>Fluid density</td><td>{i['density_kg_m3']:.0f}</td><td>kg/m³</td><td>[H]</td></tr>
<tr><td>Loss coefficient K</td><td>{i['k']:.1f}</td><td>-</td><td>[S] module default; task assumption, bracket 1.5 to 2.5</td></tr>
<tr><td>Friction μ; eccentricity multiplier e</td><td>{i['mu']:.2f}; {i['eccentricity']:.2f}</td><td>-</td><td>[S] module defaults; task assumptions</td></tr>
<tr><td>Buoyed BHA weight; buoyed cable weight</td><td>{i['buoyed_bha_weight_N']:.0f}; {i['buoyed_cable_weight_N_m']:.1f}</td><td>N; N/m</td><td>[H]</td></tr>
<tr><td>Vertical cable length</td><td>{i['vertical_length_m']:.0f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Cable axial stiffness EA; weak point</td><td>{i['cable_axial_stiffness_N']:.3g}; {i['weak_point_N']:.0f}</td><td>N</td><td>[H]</td></tr>
<tr><td>Worked rate; lateral position</td><td>{q:.2f}; {L:.0f}</td><td>m³/s; m</td><td>[H]</td></tr>
<tr><td>Tight tool OD (drift screen)</td><td>{i['tight_tool_od_in']:.3f}</td><td>in</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Areas: A<sub>c</sub> = π D<sub>c</sub>² / 4, A<sub>p</sub> = π D<sub>p</sub>² / 4, A<sub>b</sub> = A<sub>c</sub> − A<sub>p</sub>, β = A<sub>b</sub> / A<sub>c</sub> (circle geometry; continuity) [S, D]. Continuity at the moving plug gives the bypass velocity v<sub>b</sub> = (Q − v<sub>t</sub> A<sub>c</sub>) / A<sub>b</sub>; the minor loss gives Δp = K ρ v<sub>b</sub>² / 2 and the piston-screen driving force F = Δp A<sub>c</sub> [S, D].</p>
<p>Resistance of the lumped string at inclination θ from vertical: F<sub>res</sub> = μ (1 + e)(W<sub>bha</sub> sin θ + w<sub>c</sub> L) − (W<sub>bha</sub> + w<sub>c</sub> L) cos θ; at θ = 90° the gravity term vanishes [S, O]. With the static force F<sub>s</sub> = K ρ (Q / A<sub>b</sub>)² A<sub>c</sub> / 2, setting F = F<sub>res</sub> gives σ = √(F<sub>res</sub> / F<sub>s</sub>) and v<sub>t</sub> = (Q / A<sub>c</sub>)(1 − σ); the plug stalls when F<sub>res</sub> ≥ F<sub>s</sub> [S].</p>
<p>Tension in <code>rate_position_table</code>: a vertical cable carrying w<sub>c</sub> from a massless heel at zero tension, so T<sub>surface</sub> = w<sub>c</sub> L<sub>v</sub>; along the lateral the cable-head tension μ (1 + e) w<sub>c</sub> L decays linearly to zero at the heel during payout. Stretch is ∫ T ds / EA; for the two linear profiles it is (½ T<sub>surface</sub> L<sub>v</sub> + ½ T<sub>head</sub> L) / EA [S, O].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Areas: A<sub>c</sub> = π × 4² / 4 = 12.5664 in² = {ac:.6e} m²; A<sub>p</sub> = π × 3² / 4 = 7.0686 in²; A<sub>b</sub> = 5.4978 in² = {ab:.6e} m²; β = 7 / 16 = 0.4375 [H].</p>
<p>Resistance at L = 1000 m: F<sub>res</sub> = 0.30 × 1.12 × (2000 + 3 × 1000) = 0.336 × 5000 = 1680.0 N [H]. Static bypass velocity Q / A<sub>b</sub> = 0.08 / {ab:.6e} = {q / ab:.4f} m/s; F<sub>s</sub> = 2.0 × 1000 × {q / ab:.4f}² × {ac:.6e} / 2 = {w['static_driving_force_N']:.1f} N. σ = √(1680.0 / {w['static_driving_force_N']:.1f}) = {w['slip_fraction']:.4f}; Q / A<sub>c</sub> = {q / ac:.4f} m/s; v<sub>t</sub> = {q / ac:.4f} × (1 − {w['slip_fraction']:.4f}) = {w['line_speed_m_s']:.4f} m/s [H].</p>
<p>At that speed v<sub>b</sub> = σ Q / A<sub>b</sub> = {w['bypass_velocity_m_s']:.4f} m/s, Δp = 1000 × {w['bypass_velocity_m_s']:.4f}² = {w['pressure_drop_Pa'] / 1e3:.3f} kPa and Δp A<sub>c</sub> = {w['driving_force_N']:.1f} N, equal to F<sub>res</sub> [H].</p>
<p>Tension and stretch: T<sub>surface</sub> = 3 × 3000 = 9000 N; T<sub>head</sub> = 0.336 × 3 × 1000 = 1008 N; T<sub>max</sub> = 9000 N; margin 40 000 − 9000 = 31 000 N. Stretch = (0.5 × 9000 × 3000 + 0.5 × 1008 × 1000) / 5 × 10⁶ = 14 004 000 / 5 000 000 = 2.8008 m [H].</p>
<p>Drift screen: <code>api_drift(4.0)</code> = 4.000 − 0.125 = {d['api_drift_in']:.3f} in. The 3.000 in plug has radial clearance 0.4375 in and is runnable ({d['runnable_plug']}); a 3.700 in tool has 0.0875 in, below the 0.10 in criterion, and is not ({d['runnable_tight_tool']}) [H, S].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_pump_down_module_report.py</code> recomputes every worked and table value from the closed forms in section 4, written without calling the package, and compares them with the committed <a href="results.json">results.json</a> and with a fresh API call; it also checks that a 0.1 % change in one value fails, that the report rebuilds byte for byte and that the manifest digests hold [T]. <code>tests/well/completion/test_pump_down.py</code> holds the existing method tests. The comparator class is a closed-form hand calculation; no measured job data or cross-solver comparison exists for this module.</p>
<h2 id="s7">7. Results</h2>
<table>{head}<tbody>{table_rows}</tbody></table>
<p class="caption">Table 4. Rate and lateral-position table from <code>rate_position_table</code>; other inputs as the worked example. A stalled row reports σ = 1 and zero speed.</p>
<figure>{figure}<figcaption>Figure 1. Solved line speed against lateral cable position for the three rates of Table 4 [S]. Q = 0.04 m³/s stalls at {stall:.2f} m where resistance reaches {first["static_driving_force_N"]:.2f} N. It moves at shorter lengths and remains stalled beyond that point.</figcaption></figure>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs in SI units.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, open.</b> <code>__all__</code> lists five names, while the sub-modules implement about twenty public functions (tension profile, friction gradients, surface pressure, transients). <code>from … import *</code> therefore omits most of the method; callers import from the sub-modules [S].</li>
<li><b>F2, open.</b> μ = 0.30, e = 0.12, K = 2.0 and the 0.10 in radial clearance are module defaults that the source itself calls representative task assumptions. A result that uses them is a screen; line speed and stall are not established for a real plug until K is calibrated with <code>calibrate_k</code> against measured Δp and μ against a job record [S].</li>
<li><b>F3, open.</b> The weak-point margin compares the weak-point limit with the maximum tension anywhere on the cable, not the tension at the weak point. The docstring states this; the margin should not be read as the load at the cable head [S].</li>
<li><b>F4, open.</b> The table idealizes the well as a vertical section, a massless right-angle heel at zero tension and a straight lateral. Build-section capstan friction is excluded; <code>tension_profile</code> with a survey is the route for a real well path [S].</li>
<li><b>F5, open.</b> The premature-set margin, the pumpability envelope and the workflow route are not built; the governing transient event is an open question on #3820 [S].</li>
<li>NOT_EVALUATED: transient surge at the plug, build-section and dogleg tension, cable certificate checks, gun-string bending through doglegs, vendor pumpability limits, perforation friction, formation injectivity, and any acceptance against an operator procedure.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F1 is recommended to be closed by adding the sub-module functions to <code>__all__</code> once their signatures are agreed, so that a Deckhand tool can bind to one import path. F2 needs a calibration data set (measured Δp and line speed for one plug and fluid) before the screen can report a design line speed. F5 is tracked on #3820.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the derivations in sections 4 and 5.</li>
<li>[D] DOE-HDBK-1012/3-92, Fluid Flow: continuity equation and head loss (minor loss).</li>
<li>[O] OpenStax University Physics vol. 1, sections 6.2 (friction), 12.3 (tensile strain) and 14.4 (Archimedes), as cited in the module.</li>
<li>[S] Module source; digests below. Public basis returned with every table row:<ul>{cites}</ul></li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Pump-down conveyance module report

The [module report](index.html) reviews `src/digitalmodel/well/completion/pump_down`,
the only sub-package of `well/completion`. It works one synthetic plug-and-perf
stage by hand (bypass geometry, lateral resistance, solved line speed, cable
tension and stretch), tabulates three rates against four lateral positions and
checks the nominal drift screen. It records five open findings and no change in
method. It is a steady screen, not a job qualification.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_pump_down_module_report.py --output-dir docs/reports/modules/pump_down
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_pump_down_module_report.py` checks the hand calculation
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
