# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the installation pamphlet splash-zone module report (#7992)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/installation/installation_pamphlet"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report on the closed-form splash-zone core "
        "(compute_splashzone_envelope, compute_splashzone_set): public "
        "inventory of the package, one synthetic structure worked by hand, a "
        "Tp sweep, a submerged-weight sweep and the combined vessel limit. "
        "Fix F1: with no slam or drag area the snap condition is linear and "
        "the function returned Hs 0.00 m; it now returns the linear root. "
        "Fix F2: a zero or negative Tp, a non-positive snap DAF and negative "
        "coefficients, areas or volumes now raise instead of dividing by zero "
        "or returning a limit for a non-physical input."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": (
        "Round inertia-only limits down to whole centimetres before comparing "
        "with the vessel limit. Distinguish the force at 8.45 m from the "
        "balance at the unrounded root and correct the vessel table reference."
    ),
}, {
    "revision": "C", "date": "2026-12-26",
    "change": "Use UTC peak-period forecasts and combined structure limits in the live "
              "monitor. Reject ambiguous vessels and boolean masses, handle single points "
              "and correct the DP references.",
}, {
    "revision": "D", "date": "2026-12-26",
    "change": "Rejects off-grid periods and identifies incomplete hydro records.",
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "calculations.py", "workflow.py", "render.py", "risk_reference.py",
    )
] + [
    "scripts/reports/build_installation_pamphlet_module_report.py",
    "tests/reporting/test_installation_pamphlet_module_report.py",
    "tests/installation/test_splashzone_closed_form.py",
    "tests/installation/test_installation_pamphlet.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
COVERED = {"compute_splashzone_envelope", "compute_splashzone_set"}
PURPOSE = {
    "load_mudmats": "Read the mudmat catalogue JSON, keyed by id.",
    "load_jumpers": "Read the rigid-jumper catalogue JSON, keyed by id.",
    "load_structures": "Read the subsea structure catalogue JSON, keyed by id.",
    "load_rao_set_from_artifact": "Read a vessel RAO artifact into an RAO set.",
    "resolve_rao_artifact": "Find the RAO artifact of a completed vessel run.",
    "assess_lifts": "Hook load and crane utilisation per item through vessel_suitability.",
    "compute_envelopes": "Limiting Hs against Tp per operation through operation_envelope.",
    "compute_envelope_band": "Envelopes at two roll-damping levels as a band.",
    "compute_splashzone_envelope": "Closed-form splash-zone Hs limit against Tp for one structure.",
    "compute_splashzone_set": "Splash-zone limits for every lift with hydrodynamic data; minimum with the vessel limit.",
    "compute_operability": "Weather-window operability table for Hs limits.",
    "select_rao_basis": "Pick the RAO basis from completed runs.",
    "select_basis_run_id": "Pick the run id behind the RAO basis.",
    "build_provenance": "Assemble the provenance record of the pamphlet.",
    "assemble_result": "Assemble the pamphlet result dictionary.",
    "router": "Engine entry point (basename installation_pamphlet).",
    "scan_completed_runs": "List completed diffraction runs in a results folder.",
    "render_pamphlet_html": "Render the pamphlet HTML from the result.",
    "format_crane_use": "Format a crane utilisation cell.",
    "forecast_cell": "Format a forecast cell with its status.",
}
# [H] synthetic structure, chosen for clean hand arithmetic; not a catalogue item.
INPUTS = {
    "Cs": 3.0, "Cd": 2.0, "Ca": 1.0, "bottom_m2": 10.0, "volume_m3": 2.0,
    "submerged_weight_kn": 500.0, "worked_tp_s": 8.0,
    "sweep_weight_kn": [200.0, 500.0, 1000.0, 2000.0],
    "vessel_heavy_lift_hs_m": {"6.0": 2.0, "8.0": 2.5, "10.0": 12.0, "12.0": 3.0,
                               "14.0": 2.0, "16.0": 1.5},
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def structure(i, **override):
    v = {"Cs": i["Cs"], "Cd": i["Cd"], "Ca": i["Ca"], "bottom_m2": i["bottom_m2"],
         "volume_m3": i["volume_m3"], "submerged_weight_kn": i["submerged_weight_kn"], **override}
    return {
        "id": "SYN-1", "name": "synthetic box",
        "hydrodynamic_coefficients": {
            "slamming_coefficient_Cs": v["Cs"], "drag_coefficient_Cd": v["Cd"],
            "added_mass_coefficient_Ca": v["Ca"],
        },
        "projected_areas": {"bottom_m2": v["bottom_m2"]},
        "mass_properties": {"displaced_volume_m3": v["volume_m3"],
                            "submerged_weight_kn": v["submerged_weight_kn"]},
    }


def refusal(label, call):
    """Record which exception a refused input raises, without its message."""
    try:
        call()
    except Exception as exc:  # noqa: BLE001 - the class is the recorded result
        return {"case": label, "raised": type(exc).__name__}
    return {"case": label, "raised": None}


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.installation.installation_pamphlet import calculations as calc

    i = INPUTS
    grid = list(calc.DEFAULT_TP_GRID_S)
    base = structure(i)
    envelope = calc.compute_splashzone_envelope(base, grid)
    linear = calc.compute_splashzone_envelope(structure(i, bottom_m2=0.0), [i["worked_tp_s"]])
    weights = [calc.compute_splashzone_envelope(structure(i, submerged_weight_kn=w),
                                                [i["worked_tp_s"]]) for w in i["sweep_weight_kn"]]
    combined = calc.compute_splashzone_set(
        [{"item": "SYN-1", "kind": "structure", "catalog_record": base},
         {"item": "no-hydro", "kind": "structure", "catalog_record": {"id": "X"}}],
        grid, heavy_lift_env={"hs_by_tp": i["vessel_heavy_lift_hs_m"]})
    refusals = [
        refusal("Tp of 0 s", lambda: calc.compute_splashzone_envelope(base, [0.0])),
        refusal("negative Tp", lambda: calc.compute_splashzone_envelope(base, [-8.0])),
        refusal("snap DAF of 0", lambda: calc.compute_splashzone_envelope(base, grid, snap_daf=0.0)),
        refusal("negative slamming coefficient",
                lambda: calc.compute_splashzone_envelope(structure(i, Cs=-1.0), grid)),
        refusal("negative displaced volume",
                lambda: calc.compute_splashzone_envelope(structure(i, volume_m3=-1.0), grid)),
        refusal("no bottom area and no volume",
                lambda: calc.compute_splashzone_envelope(
                    structure(i, bottom_m2=0.0, volume_m3=0.0), grid)),
        refusal("boolean Tp", lambda: calc.compute_splashzone_envelope(base, [True])),
    ]
    return {"inputs": i, "constants": {
        "seawater_density_kg_m3": calc.SEAWATER_DENSITY, "v_lowering_ms": calc.SPLASH_V_LOWERING_MS,
        "snap_daf": calc.SPLASH_SNAP_DAF, "tp_grid_s": grid},
        "envelope": envelope, "linear_case": linear, "weight_sweep": weights,
        "combined_set": combined, "refusals": refusals}


def public_names():
    """Public functions of the package modules, bound to the source by AST."""
    names = []
    for module in ("calculations.py", "workflow.py", "render.py"):
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        names += [(module, n.name) for n in tree.body
                  if isinstance(n, ast.FunctionDef) and not n.name.startswith("_")]
    if {n for _, n in names} != set(PURPOSE):
        raise ValueError("Public function inventory has drifted from the package")
    return names


def inventory_rows():
    return "".join(
        f"<tr><td><code>{html.escape(m)}</code></td><td><code>{html.escape(n)}</code></td>"
        f"<td>{html.escape(PURPOSE[n])} [S]</td>"
        f"<td>{'covered here' if n in COVERED else 'not covered; follow-up'}</td></tr>"
        for m, n in public_names())


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, env, k = data["inputs"], data["envelope"], data["constants"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    comb = data["combined_set"][0]
    tp_rows = "".join(
        f"<tr><td>{key}</td><td>{env['hs_by_tp'][key]:.2f}</td><td>{esc(env['gov_by_tp'][key])}</td>"
        f"<td>{i['vessel_heavy_lift_hs_m'][key]:.2f}</td><td>{comb['combined_hs_by_tp'][key]:.2f}</td></tr>"
        for key in env["hs_by_tp"])
    w_rows = "".join(
        f"<tr><td>{w:.0f}</td><td>{e['hs_by_tp']['8.0']:.2f}</td><td>{esc(e['gov_by_tp']['8.0'])}</td></tr>"
        for w, e in zip(i["sweep_weight_kn"], data["weight_sweep"]))
    refusal_rows = "".join(
        f"<tr><td>{esc(r['case'])}</td><td><code>{esc(str(r['raised']))}</code></td></tr>"
        for r in data["refusals"])
    pts = [(float(key), hs) for key, hs in env["hs_by_tp"].items()]
    top = max(hs for _, hs in pts)

    def xy(tp, hs):
        return 70 + 560 * (tp - 6.0) / 10.0, 170 - 140 * hs / top
    poly = " ".join(f"{xy(t, h)[0]:.1f},{xy(t, h)[1]:.1f}" for t, h in pts)
    dots = "".join(f'<circle cx="{xy(t, h)[0]:.1f}" cy="{xy(t, h)[1]:.1f}" r="4" fill="var(--brand)"/>'
                   for t, h in pts)
    figure = (f'<svg viewBox="0 0 720 210" role="img" aria-label="Splash-zone Hs limit against Tp">'
              f'<polyline points="{poly}" fill="none" stroke="var(--brand)" stroke-width="2"/>{dots}'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<line x1="70" y1="30" x2="70" y2="170" stroke="currentColor"/>'
              f'<text x="60" y="195">Tp = 6 s</text><text x="590" y="195">Tp = 16 s</text>'
              f'<text x="5" y="34">{top:.2f} m</text><text x="30" y="174">0</text></svg>')
    lin = data["linear_case"]["hs_by_tp"]["8.0"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Installation pamphlet splash-zone module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Installation pamphlet splash-zone module report</h1>
<p>Closed-form Hs limit for lowering a structure through the wave zone without a slack hoist wire; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic structure with Cs 3.0, Cd 2.0, Ca 1.0, a 10 m² bottom, 2 m³ displaced volume and 500 kN submerged weight, the splash-zone screen gives a limiting Hs of {env['hs_by_tp']['8.0']:.2f} m at Tp 8 s. At 8.45 m, slam, drag and inertia total 384.284 kN. Slam governs. At the unrounded root (about 8.454238 m), the total reaches the submerged weight divided by the snap DAF 1.30, or 384.615 kN [H, S]. Across Tp 6 to 16 s the limit runs from {env['hs_by_tp']['6.0']:.2f} m to {env['hs_by_tp']['16.0']:.2f} m. The public API matches the hand root to the reported 0.01 m, and the force balance at the unrounded root closes to rel 1e-12 [T].</p>
<p>The review found and fixed two defects in <code>compute_splashzone_envelope</code>. F1: with no slam or drag area the condition is linear in Hs, but the function returned 0.00 m; it now returns {lin:.2f} m for the inertia-only case. F2: Zero Tp or DAF caused division by zero. The function now rejects non-positive Tp and DAF and negative coefficients. The screen's basis against DNV-RP-H103 is not established in this report (F3), and the returned Hs has no wave-steepness bound (F4). The rest of the package (lift utilisation, vessel envelopes, RAO basis selection, provenance and rendering) is not covered here and is listed as follow-up work (F5).</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> assembles an installation-vessel pamphlet: crane lift utilisation, vessel operation envelopes, operability, provenance and a per-structure splash-zone limit [S]. The package docstring names <code>workflow.router</code> as its public entry point and the package has no <code>__all__</code>. This report covers the closed-form splash-zone core, the only part that is a calculation of its own; the other steps orchestrate other digitalmodel engines and need their own reports.</p>
<h2 id="s3">3. Input basis</h2>
<p>The structure is synthetic and chosen for clean hand arithmetic [H]. It is not a catalogue mudmat, PLET or manifold, and its coefficients are not taken from a standard. The vessel heavy-lift limits in Table 4 are synthetic too, chosen so that the minimum switches between the two limits [H]. The module constants are listed as the module states them [S].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Slamming, drag and added-mass coefficients Cs, Cd, Ca</td><td>{i['Cs']:.1f}; {i['Cd']:.1f}; {i['Ca']:.1f}</td><td>-</td><td>[H]</td></tr>
<tr><td>Bottom area A</td><td>{i['bottom_m2']:.1f}</td><td>m²</td><td>[H]</td></tr>
<tr><td>Displaced volume V</td><td>{i['volume_m3']:.1f}</td><td>m³</td><td>[H]</td></tr>
<tr><td>Submerged weight W</td><td>{i['submerged_weight_kn']:.0f}</td><td>kN</td><td>[H]</td></tr>
<tr><td>Seawater density ρ</td><td>{k['seawater_density_kg_m3']:.0f}</td><td>kg/m³</td><td>[S] module constant</td></tr>
<tr><td>Lowering speed v</td><td>{k['v_lowering_ms']:.1f}</td><td>m/s</td><td>[S] module "screening value"; no source given (F3)</td></tr>
<tr><td>Snap DAF</td><td>{k['snap_daf']:.2f}</td><td>-</td><td>[S] module "screening value"; no clause given (F3)</td></tr>
<tr><td>Tp grid</td><td>{', '.join(f'{t:.0f}' for t in k['tp_grid_s'])}</td><td>s</td><td>[S] <code>DEFAULT_TP_GRID_S</code></td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public inventory</h2>
<p>The module takes wave amplitude ζ = Hs / 2 and ω = 2π / Tp, so the vertical particle velocity is v<sub>w</sub> = π Hs / Tp and the acceleration a<sub>w</sub> = 2π² Hs / Tp² [S]. The relative velocity is v<sub>r</sub> = v<sub>w</sub> + v. Slam ½ ρ Cs A v<sub>r</sub>², drag ½ ρ Cd A v<sub>r</sub>² and inertia ρ (1 + Ca) V a<sub>w</sub> must not exceed W / DAF [S]. With k<sub>q</sub> = ½ ρ (Cs + Cd) A, k<sub>i</sub> = ρ (1 + Ca) V, c₁ = π / Tp and c₂ = 2π² / Tp², the limit solves a Hs² + b Hs + c = 0 with a = k<sub>q</sub> c₁², b = 2 k<sub>q</sub> c₁ v + k<sub>i</sub> c₂ and c = k<sub>q</sub> v² − W / DAF. The positive root is the limit, or 0 when even calm water exceeds W / DAF. When a = 0 the equation is linear: Hs = −c / b [H].</p>
<table><thead><tr><th>Module</th><th>Public function</th><th>Purpose</th><th>This report</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public functions of the package modules (no <code>__all__</code>; names without a leading underscore).</p>
<h2 id="s5">5. Worked example</h2>
<p>k<sub>q</sub> = 0.5 × 1025 × (3 + 2) × 10 = 25 625 kg/m; k<sub>i</sub> = 1025 × 2 × 2 = 4 100 kg; W / DAF = 500 000 / 1.3 = 384 615.385 N [H].</p>
<p>At Tp = 8 s: c₁ = π / 8 = 0.392699 s⁻¹; c₂ = 2π² / 64 = 0.308425 s⁻². a = 25 625 × 0.392699² = 3 951.697; b = 2 × 25 625 × 0.392699 × 0.5 + 4 100 × 0.308425 = 10 062.91 + 1 264.54 = 11 327.457; c = 25 625 × 0.25 − 384 615.385 = −378 209.135. Hs = (−b + √(b² − 4ac)) / 2a = 8.454 m [H].</p>
<p>Substitution of the unrounded root gives a relative velocity of 3.820 m/s, slam of 224.355 kN, drag of 149.570 kN and inertia of 10.691 kN. The sum is 384.615 kN = W / DAF, and slam governs [H].</p>
<p>Inertia only (A = 0): Hs = 384 615.385 / (4 100 × 0.308425) = 304.154 m. The value comes straight from the formula and is far outside any sea state, which shows the missing steepness bound (F4) [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/installation/test_splashzone_closed_form.py</code> asserts the hand root, the force balance at the root (rel 1e-12), the linear root and the refusals. <code>tests/reporting/test_installation_pamphlet_module_report.py</code> recomputes the committed <a href="results.json">results.json</a> and a fresh API call from the closed form, shows that a 0.1 % error fails the oracle, rebuilds the report byte for byte and checks the manifest digests [T]. The existing <code>tests/installation/test_installation_pamphlet.py</code> splash-zone goldens on the catalogue structures are unchanged [T]. The comparison is with closed-form hand calculation only. No dynamic lowering analysis or measurement is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Tp [s]</th><th>Splash-zone Hs [m]</th><th>Governs</th><th>Vessel heavy-lift Hs [m] (synthetic)</th><th>Combined Hs [m]</th></tr></thead><tbody>{tp_rows}</tbody></table>
<p class="caption">Table 4. Splash-zone limit against Tp from the public API and the combined lowering limit from <code>compute_splashzone_set</code>, the minimum of the two. Periods must lie on the 0.1 s grid. A partial hydro record gives NOT_EVALUATED. A lift with no hydrodynamic data is skipped ({len(data['combined_set'])} of 2 items returned).</p>
<figure>{figure}<figcaption>Figure 1. Splash-zone Hs limit against Tp for the synthetic structure [H, S].</figcaption></figure>
<table><thead><tr><th>Submerged weight [kN]</th><th>Hs at Tp 8 s [m]</th><th>Governs</th></tr></thead><tbody>{w_rows}</tbody></table>
<p class="caption">Table 5. Submerged-weight sweep at Tp 8 s, other inputs as the worked example.</p>
<table><thead><tr><th>Refused input</th><th>Raised</th></tr></thead><tbody>{refusal_rows}</tbody></table>
<p class="caption">Table 6. Inputs the splash-zone function refuses after fix F2, with the exception class raised.</p>
<p>The API reports Hs to 0.01 m in <a href="results.json">results.json</a>. It rounds the linear limit down and the quadratic limit to the nearest centimetre.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> When Cs + Cd = 0 or A = 0 the quadratic coefficient is zero and the function returned Hs = 0.00 m. The condition is then linear and the limit is −c / b; the synthetic case gives {lin:.2f} m [S, T].</li>
<li><b>F2, fixed.</b> Tp = 0 s or DAF = 0 raised ZeroDivisionError. A negative Tp, a negative DAF, negative Cs, Cd, Ca, area or volume and non-finite values returned a limit for a non-physical input. These now raise ValueError (TypeError for a boolean), and a structure with neither area nor volume is refused [S, T].</li>
<li><b>F3, open.</b> The module cites DNV-RP-H103 (2011) Sec 4 for the kinematics, the force terms and the snap criterion. This review did not consult that document, so these choices are not established against its clauses: the characteristic amplitude Hs / 2, Tp as the period, the lowering speed of 0.5 m/s and the snap margin of 1.30 [S].</li>
<li><b>F4, open.</b> The returned Hs has no wave-steepness or breaking bound. The worked limit of {env['hs_by_tp']['6.0']:.2f} m at Tp 6 s and the inertia-only 304.154 m are formula outputs, not sea states. A steepness limit with a cited source is recommended [H].</li>
<li><b>F5, open.</b> Not covered: <code>assess_lifts</code>, <code>compute_envelopes</code>, <code>compute_envelope_band</code>, <code>compute_operability</code>, RAO basis and artifact selection, provenance, result assembly, the workflow router and the renderer (Table 3).</li>
<li>NOT_EVALUATED: dynamic lowering, resonance on a long wire, heave compensation, crane-tip motion, varying submergence, water entry of open frames, and any code acceptance check.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 should be closed by checking each choice against the free DNV-RP-H103 text, with clause numbers and values only. A steepness bound for F4 should come from a cited source. F5 should be split into reports on the lift-utilisation and vessel-envelope steps; those steps call <code>vessel_suitability</code> and <code>operation_envelope</code>, which may need reports of their own first.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the derivations in sections 4 and 5.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Installation pamphlet splash-zone module report

The [module report](index.html) reviews the closed-form splash-zone core of
`src/digitalmodel/installation/installation_pamphlet`. It works one synthetic
structure by hand, sweeps Tp and submerged weight, and shows the combined
vessel and splash-zone limit. It records two fixed defects (linear case
returned 0 m; non-physical inputs accepted) and three open findings, one of
them the rest of the package, which is not covered here.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_installation_pamphlet_module_report.py --output-dir docs/reports/modules/installation_pamphlet
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_installation_pamphlet_module_report.py` checks the hand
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
