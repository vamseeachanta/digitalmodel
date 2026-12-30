# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the jumper installation module report (#8000)."""

import argparse
import ast
import copy
import hashlib
import html
import json
from pathlib import Path
import re
from types import SimpleNamespace

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/installation/jumper_installation"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review of the five-phase load screen, a "
        "synthetic jumper worked by hand phase by phase, and Hs and water-depth "
        "sweeps. A negative water depth made the wire self-weight term negative, "
        "so the lowering tension fell and the phase could read GO; a zero Hs "
        "divided by a zero peak period; booleans were read as 1. Each now "
        "raises ValueError."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": "Include submerged steel rigging in static lowering tension. Use unrounded "
              "utilisations for decisions and reject invalid inputs before export.",
}, {
    "revision": "C", "date": "2026-12-29",
    "change": "Require finite, nonnegative rigging mass in the workflow and lowering calculation. Check numeric inputs before conversion.",
}, {
    "revision": "D", "date": "2026-12-30",
    "change": "Bending requires finite positive mass per metre and gravity. Rigging cannot substitute for jumper mass. Splash requires positive jumper mass and gravity, and permits zero lowering speed.",
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in ("__init__.py", "calculations.py", "workflow.py")
] + [
    "src/digitalmodel/lifting_lug/code_checks.py",
    "src/digitalmodel/common/limits.py",
    "src/digitalmodel/common/validate.py",
    "scripts/reports/build_jumper_installation_module_report.py",
    "tests/reporting/test_jumper_installation_module_report.py",
    "tests/installation/test_review_findings_8000.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "calc_phase_1_liftoff": (
        "Jumper length [m]; mass per length in air [kg/m]; crane SWL [te]; lift DAF or lift location; rigging mass [kg].",
        "Static mass [kg], hook load [te], DAF and its basis, utilisation of the crane SWL.",
    ),
    "calc_phase_2_inair_bending": (
        "Finite positive air mass per length [kg/m] and gravity [m/s²]; OD [m]; second moment I [m⁴]; SMYS [Pa]; horizontal span [m]; lift-span model.",
        "Lift span [m], moment [kN·m], bending stress and allowable [MPa], utilisation.",
    ),
    "calc_phase_3_splash": (
        "Positive length and OD [m], air mass [kg/m], gravity [m/s²], Hs [m], period coefficient, water density [kg/m³], splash DAF and crane SWL [te]. Nonnegative rigging mass [kg], submerged length [m], slamming and drag coefficients and lowering speed [m/s].",
        "Slamming and drag force [kN], wave and relative velocity [m/s], hook load [te], utilisation of the crane SWL.",
    ),
    "calc_phase_4_lowering": (
        "Submerged weight per length [N/m], nonnegative rigging mass [kg], water depth [m], wire submerged weight [N/m], Hs [m], heave RAO [m/m] and wire MBL [te].",
        "Static and dynamic tension [kN], maximum tension and allowable [te], utilisation.",
    ),
    "calc_phase_5_tiein": (
        "OD [m]; I [m⁴]; E [Pa]; horizontal span [m]; current speed [m/s]; drag coefficient; tie-in tolerance [mm].",
        "Unsupported span [m], line load [N/m], deflection [mm], utilisation of the tolerance.",
    ),
    "governing_phase": ("Phase utilisations.", "Name of the phase with the largest utilisation."),
    "hs_to_tp": ("Finite positive Hs [m] and Tp coefficient.", "Peak period Tp = c √Hs [s]."),
    "run_parametric_sweep": (
        "Vessel and jumper catalogues; depths [m]; Hs values [m]; screen settings.",
        "Every case result, and a table of status, maximum utilisation and governing phase.",
    ),
    "run_single_case": (
        "One vessel, jumper, depth [m] and Hs [m]; screen settings.",
        "The five phase results, overall status (GO, MARGINAL, NO_GO), governing phase and maximum utilisation.",
    ),
    "status_from_utils": (
        "Phase utilisations; NO_GO and MARGINAL thresholds.",
        "GO, MARGINAL or NO_GO; undefined utilisations are refused.",
    ),
    "router": (
        "Workflow YAML with catalogues, sweep, constants and optional metrology.",
        "Case CSV, summary JSON and screening status; outside this report's scope (section 2).",
    ),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a product, vessel or design.
COMMON = {
    "od_m": 0.25,
    "i_steel_m4": 5.0e-5,
    "smys_pa": 4.5e8,
    "youngs_modulus_pa": 2.0e11,
    "mass_per_meter": {"total_air_kg_per_m": 100.0},
    "weight_per_meter": {"air_n_per_m": 980.665, "submerged_n_per_m": 500.0},
}
JUMPER = {"id": "SYN-J20", "name": "Synthetic 20 m jumper", "length_m": 20.0,
          "configuration": {"horizontal_span_m": 16.0}}
VESSEL = {
    "id": "SYN-V1", "name": "Synthetic vessel",
    "crane_main": {"swl_max_te": 100.0, "main_wire_mbl_te": 200.0},
    "motion_characteristics": {"heave_rao": {"peak_amplitude_m_per_m": 0.5}},
}
SETTINGS = {
    "daf_liftoff": 1.2, "lift_location": None, "rigging_mass_kg": 1000.0,
    "daf_splash": 1.3, "cs_slamming": 3.0, "cd_cylinder": 1.2, "ca_cylinder": 1.0,
    "v_lowering": 0.5, "v_current": 0.5, "splash_submerged_length_m": 10.0,
    "wire_allowable_factor": 0.85, "bending_allowable": 0.6,
    "cable_unit_weight_sub_n_per_m": 50.0, "tie_in_tolerance_mm": 50.0,
    "tp_coefficient": 4.0, "go_marginal_threshold": 0.85, "nogo_utilisation": 1.0,
    "seawater_density_kg_m3": 1025.0, "gravity_m_s2": 9.80665,
    "lift_span_fraction": 0.5, "lift_span_m": None, "lift_moment_coeff": 8.0,
    "tiein_unsupported_span_fraction": 0.28, "tiein_unsupported_span_m": None,
    "tiein_include_self_weight": False, "tiein_deflection_coeff": 76.8,
}
CASE = {"depth_m": 1000.0, "hs_m": 2.0}
SWEEP_HS = [1.0, 1.5, 2.0, 2.5, 3.0]
SWEEP_DEPTH = [500.0, 1000.0, 1500.0, 2000.0, 2500.0, 3000.0]


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.installation.jumper_installation import run_single_case

    config = SimpleNamespace(**SETTINGS)

    def case(depth, hs):
        return run_single_case(copy.deepcopy(VESSEL), copy.deepcopy(JUMPER),
                               copy.deepcopy(COMMON), depth, hs, config=config)

    return {
        "inputs": {"common": COMMON, "jumper": JUMPER, "vessel": VESSEL,
                   "settings": SETTINGS, "case": CASE,
                   "sweep_hs_m": SWEEP_HS, "sweep_depth_m": SWEEP_DEPTH},
        "worked": case(CASE["depth_m"], CASE["hs_m"]),
        "hs_sweep": [case(CASE["depth_m"], hs) for hs in SWEEP_HS],
        "depth_sweep": [case(depth, CASE["hs_m"]) for depth in SWEEP_DEPTH],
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


PHASES = ("lift_off", "in_air_bending", "splash_zone", "lowering", "tie_in")


def util_cells(result):
    u = result["phase_utilisations"]
    return "".join(f"<td>{u[p]:.4f}</td>" for p in PHASES) + (
        f"<td>{html.escape(result['governing_phase'])}</td><td>{html.escape(result['overall_status'])}</td>")


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    w = data["worked"]
    p1, p2, p3, p4, p5 = (w["phases"][p] for p in PHASES)
    s = SETTINGS
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    util_head = ("<thead><tr><th>Case</th><th>Lift-off</th><th>In-air bending</th><th>Splash zone</th>"
                 "<th>Lowering</th><th>Tie-in</th><th>Governing</th><th>Status</th></tr></thead>")
    hs_rows = "".join(f"<tr><td>Hs = {r['hs_m']:.1f} m (Tp = {r['tp_s']:.2f} s)</td>{util_cells(r)}</tr>"
                      for r in data["hs_sweep"])
    depth_rows = "".join(f"<tr><td>{r['water_depth_m']:.0f} m</td>{util_cells(r)}</tr>"
                         for r in data["depth_sweep"])
    # Figure: lowering and splash-zone utilisation against Hs, from the public API.
    hs_pts = [(r["hs_m"], r["phase_utilisations"]["lowering"], r["phase_utilisations"]["splash_zone"])
              for r in data["hs_sweep"]]
    top = max(max(a, b) for _, a, b in hs_pts) * 1.1

    def xy(hs, u):
        return 70 + 560 * (hs - 1.0) / 2.0, 170 - 140 * u / top

    def line(index, colour):
        pts = [xy(h, v[index]) for h, *v in hs_pts]
        poly = " ".join(f"{x:.1f},{y:.1f}" for x, y in pts)
        dots = "".join(f'<circle cx="{x:.1f}" cy="{y:.1f}" r="4" fill="{colour}"/>' for x, y in pts)
        return f'<polyline points="{poly}" fill="none" stroke="{colour}" stroke-width="2"/>{dots}'
    figure = (f'<svg viewBox="0 0 720 215" role="img" aria-label="Utilisation against Hs">'
              f'{line(0, "var(--brand)")}{line(1, "currentColor")}'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<line x1="70" y1="30" x2="70" y2="170" stroke="currentColor"/>'
              f'<text x="60" y="190">Hs = 1.0 m</text><text x="580" y="190">Hs = 3.0 m</text>'
              f'<text x="5" y="34">{top:.5f}</text><text x="40" y="174">0</text>'
              f'<text x="640" y="{xy(3.0, hs_pts[-1][1])[1] + 4:.1f}">lowering</text>'
              f'<text x="640" y="{xy(3.0, hs_pts[-1][2])[1] + 4:.1f}">splash</text>'
              f'<text x="290" y="210">utilisation [-] against Hs [m]</text></svg>')
    mass = COMMON["mass_per_meter"]["total_air_kg_per_m"] * JUMPER["length_m"] + s["rigging_mass_kg"]
    tp = w["tp_s"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Jumper installation module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Jumper installation module report</h1>
<p>Five-phase installation load screen of a rigid jumper (lift-off, in-air bending, splash zone, lowering, tie-in); draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic 20 m jumper at 1000 m water depth and Hs 2.0 m, the public API gives phase utilisations of {p1['utilisation']:.4f} (lift-off), {p2['utilisation']:.4f} (in-air bending), {p3['utilisation']:.4f} (splash zone), {p4['utilisation']:.4f} (lowering) and {p5['utilisation']:.4f} (tie-in). The governing phase is {esc(w['governing_phase'])} and the screen status is {esc(w['overall_status'])} against the MARGINAL threshold 0.85 and the NO_GO threshold 1.0 that the synthetic settings supply [H, S]. Every phase value agrees with the hand calculation in section 5 within the module's own display rounding [T].</p>
<p>The code review found one defect, now fixed (F1): a negative water depth gave a negative wire self-weight, so the lowering tension fell and the phase could read GO; a zero Hs divided by a zero peak period; booleans were read as 1. Phase 2 uses the same mass per metre as lift-off. The splash calculation requires a nonnegative lowering speed. Section 8 records the rigging and export corrections and four open findings. The screen is a set of closed-form estimates; it is not a dynamic lift analysis, and no code acceptance is established by it.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> screens the installation of a rigid jumper by a crane vessel in five phases and reports a utilisation per phase, the governing phase and a GO, MARGINAL or NO_GO status [S]. This report covers the load screen in <code>calculations.py</code>, which holds every public name except <code>router</code>. The headless workflow (<code>workflow.py</code>, the <code>router</code>) and the connector fit-up check (<code>metrology.py</code>) are outside this report and are listed as follow-up on the issue.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a catalogue jumper, a vessel, or a design case. Every screen setting is passed explicitly; no module default is used. The lift dynamic factor is given by the caller, so the DNVGL-ST-N001 table in <code>lifting_lug.code_checks</code> is not exercised.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Jumper length L; horizontal span</td><td>{JUMPER['length_m']:.1f}; {JUMPER['configuration']['horizontal_span_m']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Mass per length in air; air weight per length</td><td>{COMMON['mass_per_meter']['total_air_kg_per_m']:.1f}; {COMMON['weight_per_meter']['air_n_per_m']:.3f}</td><td>kg/m; N/m</td><td>[H]; air weight = mass × g</td></tr>
<tr><td>Submerged weight per length</td><td>{COMMON['weight_per_meter']['submerged_n_per_m']:.1f}</td><td>N/m</td><td>[H]</td></tr>
<tr><td>Outside diameter D; second moment I</td><td>{COMMON['od_m']:.3f}; {COMMON['i_steel_m4']:.1e}</td><td>m; m⁴</td><td>[H]</td></tr>
<tr><td>SMYS; Young's modulus E</td><td>{COMMON['smys_pa'] / 1e6:.0f}; {COMMON['youngs_modulus_pa'] / 1e9:.0f}</td><td>MPa; GPa</td><td>[H]</td></tr>
<tr><td>Crane SWL; wire MBL; heave RAO peak</td><td>{VESSEL['crane_main']['swl_max_te']:.0f}; {VESSEL['crane_main']['main_wire_mbl_te']:.0f}; {VESSEL['motion_characteristics']['heave_rao']['peak_amplitude_m_per_m']:.1f}</td><td>te; te; m/m</td><td>[H]</td></tr>
<tr><td>Lift DAF; splash DAF; rigging mass</td><td>{s['daf_liftoff']:.2f}; {s['daf_splash']:.2f}; {s['rigging_mass_kg']:.0f}</td><td>-; -; kg</td><td>[H]</td></tr>
<tr><td>Slamming Cs; drag Cd; added mass Ca</td><td>{s['cs_slamming']:.1f}; {s['cd_cylinder']:.1f}; {s['ca_cylinder']:.1f}</td><td>-</td><td>[H]</td></tr>
<tr><td>Lowering speed; current speed; splash submerged length</td><td>{s['v_lowering']:.1f}; {s['v_current']:.1f}; {s['splash_submerged_length_m']:.1f}</td><td>m/s; m/s; m</td><td>[H]</td></tr>
<tr><td>Wire allowable factor; bending allowable factor</td><td>{s['wire_allowable_factor']:.2f}; {s['bending_allowable']:.2f}</td><td>-</td><td>[H]</td></tr>
<tr><td>Wire submerged weight; tie-in tolerance</td><td>{s['cable_unit_weight_sub_n_per_m']:.0f}; {s['tie_in_tolerance_mm']:.0f}</td><td>N/m; mm</td><td>[H]</td></tr>
<tr><td>Tp coefficient c in Tp = c √Hs</td><td>{s['tp_coefficient']:.1f}</td><td>s/√m</td><td>[H]</td></tr>
<tr><td>Lift span fraction and moment coefficient; tie-in span fraction and deflection coefficient</td><td>{s['lift_span_fraction']:.2f}, {s['lift_moment_coeff']:.0f}; {s['tiein_unsupported_span_fraction']:.2f}, {s['tiein_deflection_coeff']:.1f}</td><td>-</td><td>[H]; 8 and 76.8 = 384/5 are the simply supported beam forms</td></tr>
<tr><td>Water density</td><td>{s['seawater_density_kg_m3']:.0f}</td><td>kg/m³</td><td>[H]</td></tr>
<tr><td>Gravity</td><td>{s['gravity_m_s2']}</td><td>m/s²</td><td>[G]</td></tr>
<tr><td>Water depth; Hs</td><td>{CASE['depth_m']:.0f}; {CASE['hs_m']:.1f}</td><td>m</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Lift-off: static mass m = μL + m<sub>r</sub>; hook load = m × DAF / 1000 [te]; utilisation = hook load / SWL. In-air bending: the jumper is a simply supported beam over the lift span l = f × span under w × DAF, so M = w DAF l² / 8 and σ = M (D/2) / I; utilisation = σ / (k × SMYS). Splash zone: Tp = c √Hs; wave particle velocity amplitude v<sub>w</sub> = π Hs / Tp (that of a regular wave of height Hs); v<sub>rel</sub> = v<sub>lower</sub> + v<sub>w</sub>; slamming F<sub>s</sub> = ½ ρ C<sub>s</sub> A v<sub>rel</sub>² and drag F<sub>d</sub> = ½ ρ C<sub>d</sub> A v<sub>lower</sub>² on the projected area A = D × min(L, l<sub>sub</sub>); hook load = (m g + F<sub>s</sub> + F<sub>d</sub>) × DAF<sub>splash</sub> / (1000 g). Lowering: static tension T<sub>s</sub> = w<sub>sub</sub> L + w<sub>wire</sub> × depth + m<sub>r</sub> g (1 − ρ/7850) for solid steel rigging at 7850 kg/m³. The dynamic load T<sub>d</sub> = (m + m<sub>a</sub>) ω² RAO Hs/2 with m<sub>a</sub> = ρ π D² L C<sub>a</sub> / 4 and ω = 2π / Tp; utilisation = (T<sub>s</sub> + T<sub>d</sub>) / (1000 g × k<sub>wire</sub> × MBL). Tie-in: current line load q = ½ ρ C<sub>d</sub> D v<sub>c</sub>² over the unsupported span l<sub>t</sub> = f<sub>t</sub> × span, deflection δ = 5 q l<sub>t</sub>⁴ / (384 E I); utilisation = δ / tolerance [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Lift-off: m = 100 × 20 + 1000 = {mass:.0f} kg; hook load = 3000 × 1.2 / 1000 = 3.60 te; utilisation = 3.60 / 100 = 0.0360 [H]. In-air bending: l = 0.5 × 16 = 8 m; w DAF = 980.665 × 1.2 = 1176.798 N/m; M = 1176.798 × 64 / 8 = 9414.38 N·m; σ = 9414.38 × 0.125 / 5e-5 = 23.536 MPa; allowable 0.6 × 450 = 270 MPa; utilisation = 0.0872 [H].</p>
<p>Splash zone: Tp = 4 √2 = {tp:.2f} s; v<sub>w</sub> = π × 2 / 5.65685 = 1.1107 m/s; v<sub>rel</sub> = 1.6107 m/s; A = 0.25 × 10 = 2.5 m²; F<sub>s</sub> = 0.5 × 1025 × 3 × 2.5 × 1.6107² = 9.973 kN; F<sub>d</sub> = 0.5 × 1025 × 1.2 × 2.5 × 0.25 = 0.384 kN; weight = 3000 × 9.80665 = 29.420 kN; hook load = (29.420 + 9.973 + 0.384) × 1.3 / 9.80665 = 5.27 te; utilisation = 0.0527 [H].</p>
<p>Lowering: T<sub>s</sub> = (500 × 20 + 50 × 1000 + 1000 × 9.80665 × (1 − 1025/7850)) / 1000 = 68.526 kN; m<sub>a</sub> = 1025 × π × 0.0625 × 20 / 4 = 1006.29 kg; ω = 2π / 5.65685 = 1.1107 rad/s; T<sub>d</sub> = (3000 + 1006.29) × 1.1107² × 0.5 × 1.0 = 2.471 kN; maximum tension = 70.997 / 9.80665 = 7.24 te; allowable 0.85 × 200 = 170 te; utilisation = 0.0426 [H]. Tie-in: l<sub>t</sub> = 0.28 × 16 = 4.48 m; q = 0.5 × 1025 × 1.2 × 0.25 × 0.25 = 38.4375 N/m; δ = 38.4375 × 4.48⁴ / (76.8 × 2e11 × 5e-5) = 0.0202 mm; utilisation = 0.0004 [H].</p>
<p>The governing phase is in-air bending at {p2['utilisation']:.4f}, below 0.85, so the status is GO [H, S]. The verdict uses full precision. The table displays four decimal places for utilisation.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_jumper_installation_module_report.py</code> recomputes every phase of the worked example and of both sweeps from the formulas written out with numbers, independently of the module, and compares them with the committed <a href="results.json">results.json</a> and with a fresh API call; it rebuilds the report byte for byte and checks the manifest digests. <code>tests/installation/test_review_findings_8000.py</code> holds the F1 regression [T]. The comparator class is closed-form hand calculation of the same formulas; no dynamic lift analysis, measured lift record or cross-solver comparison exists for this module, so the screen's agreement with a real lift is not established.</p>
<h2 id="s7">7. Results</h2>
<table>{util_head}<tbody><tr><td>Worked example</td>{util_cells(w)}</tr></tbody></table>
<p class="caption">Table 4. Worked-example phase utilisations from the public API.</p>
<table>{util_head}<tbody>{hs_rows}</tbody></table>
<p class="caption">Table 5. Hs sweep at 1000 m water depth, other inputs as the worked example. Only the splash zone changes.</p>
<figure>{figure}<figcaption>Figure 1. Lowering (brand colour) and splash-zone utilisation against Hs from the public API. The splash zone rises with Hs through the wave particle velocity; lowering is flat, because ω² Hs/2 is constant when Tp = c √Hs (finding F8) [S].</figcaption></figure>
<table>{util_head}<tbody>{depth_rows}</tbody></table>
<p class="caption">Table 6. Water-depth sweep at Hs 2.0 m. Only lowering changes, by 50 N/m of wire per metre of depth.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps the API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>calc_phase_4_lowering</code> accepted a negative water depth; the wire term w<sub>wire</sub> × depth then reduced the static tension (depth −1000 m removed 50 kN in the synthetic case), so the lowering phase could read GO. Hs = 0 divided by a zero Tp in the splash phase; NaN or infinite depth and boolean depth or Hs were accepted. Depth must now be finite and non-negative, and Hs finite and positive, in <code>hs_to_tp</code>, the splash and the lowering phases; booleans are refused [S, T].</li>
<li><b>F2, fixed.</b> The submerged weight of 1000 kg of solid steel rigging adds 8.526 kN to the static tension [H, S].</li>
<li><b>F3, fixed.</b> Phase 2 derives air weight per metre from mass per metre times g. A separate air weight entry cannot reduce bending demand [S].</li>
<li><b>F4, open.</b> The splash drag uses the lowering speed alone, while the slamming term uses lowering plus wave velocity; the drag term on the relative velocity is NOT_EVALUATED [S].</li>
<li><b>F5, open.</b> The module defaults (DAF<sub>splash</sub> 1.30, C<sub>s</sub> = π, C<sub>d</sub> 1.2, C<sub>a</sub> 1.0, wire factor 0.85, bending factor 0.6, Tp = 4 √Hs, 5000 kg rigging) carry no cited source in the module [S]. Callers should supply project values; this report supplies every setting.</li>
<li><b>F6, fixed.</b> The router stops before writing the sweep if a case returns ERROR and reports the calculation error [S].</li>
<li><b>F7, open.</b> The tie-in check compares a current-induced deflection of a simply supported span with a position tolerance; it is not a connector load, stroke or seal check [S].</li>
<li><b>F8, open.</b> The lowering dynamic load uses one peak heave RAO for every sea state and ω = 2π / Tp with Tp = c √Hs, so ω² Hs/2 = 2π² / c² does not depend on Hs: in Table 5 the lowering utilisation stays at the same value from Hs 1.0 m to 3.0 m. The sea-state dependence of the lowered-load dynamics is NOT_EVALUATED; a period-dependent RAO and a response spectrum are needed for it [S, H].</li>
<li>NOT_EVALUATED: dynamic lift analysis, snap loads and slack wire, resonance of the lowered system, crane curve against radius, sling and padeye loads, landing reaction, connector loads, fatigue, and any code acceptance check (DNVGL-ST-N001 is used only for the optional lift DAF table, which this report does not exercise).</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F4 and F8 change reported values and need a decision on intended behaviour before they are fixed. F5 should be closed by citing each default or removing it so the caller must supply it. The workflow and metrology sub-modules should get their own report sections, listed on the issue.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[G] <a href="https://physics.nist.gov/cuu/Constants/Table/allascii.txt">NIST, standard acceleration of gravity</a>, g = 9.80665 m/s² (exact).</li>
<li>[S] Module source; digests below.</li>
<li>[T] The two test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h3>Continual improvement</h3>
<p>Compare predicted lift loads and bending stresses with instrumented lifts across a range of spans.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Jumper installation module report

The [module report](index.html) reviews the load screen of
`src/digitalmodel/installation/jumper_installation` (`calculations.py`),
works one synthetic 20 m jumper by hand through the five installation phases,
and sweeps Hs and water depth. It records the input checks and the
common mass basis for the lift and bending calculations. It is a closed-form screen, not
a dynamic lift analysis or a code acceptance.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_jumper_installation_module_report.py --output-dir docs/reports/modules/jumper_installation
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_jumper_installation_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

Compare predicted lift loads and bending stresses with instrumented lifts across a range of spans.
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
