# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the installation pamphlet module report: splash-zone core (#7992)."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/installation/installation_pamphlet"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report on the splash-zone core of installation_pamphlet: "
        "code review, a synthetic structure worked by hand at Tp = 8 s, a period "
        "sweep, a submerged-weight sweep and the combined lowering limit. "
        "compute_splashzone_envelope now refuses non-finite, negative or boolean "
        "structure values, a zero or negative period, a negative lowering speed "
        "and a non-positive snap factor; it had returned NaN, 0 or a plausible "
        "but meaningless Hs. Two periods that print as the same 0.1 s key are "
        "refused; the second had overwritten the first. With no bottom area the "
        "inertia-only limit is now solved; it had returned Hs = 0. The module "
        "docstring now names the local splash-zone calculation."
    ),
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "calculations.py", "workflow.py", "render.py", "risk_reference.py",
        "docs/agent-pack.md",
    )
] + [
    "src/digitalmodel/common/validate.py",
    "scripts/reports/build_installation_pamphlet_module_report.py",
    "tests/reporting/test_installation_pamphlet_module_report.py",
    "tests/installation/test_splashzone_envelope_inputs.py",
    "tests/installation/test_installation_pamphlet.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
COVERED = {
    "compute_splashzone_envelope": (
        "Structure record: Cs, Cd, Ca [-]; bottom area [m²]; displaced volume [m³]; submerged weight [kN]. Tp grid [s]; lowering speed [m/s]; snap factor [-].",
        "Limiting Hs [m, 2 d.p.] and governing term (slam, drag or inertia) per 0.1 s Tp key.",
    ),
    "compute_splashzone_set": (
        "Lift items carrying a catalog_record; Tp grid [s]; optional vessel heavy-lift envelope.",
        "One envelope per item with hydrodynamic data; combined_hs_by_tp = min(vessel, structure) per Tp.",
    ),
}
FOLLOW_UP = {
    "load_mudmats": "Catalog loader.", "load_jumpers": "Catalog loader.",
    "load_structures": "Catalog loader.",
    "load_rao_set_from_artifact": "RAO artifact reader.",
    "resolve_rao_artifact": "RAO artifact lookup in completed runs.",
    "assess_lifts": "Crane suitability through marine_ops vessel_suitability.",
    "compute_envelopes": "Vessel-motion envelopes through marine_ops operation_envelope.",
    "compute_envelope_band": "Roll-damping band of those envelopes.",
    "compute_operability": "Operability table through orcaflex weather_window.",
    "select_rao_basis": "RAO basis vocabulary.", "select_basis_run_id": "RAO basis vocabulary.",
    "build_provenance": "Pamphlet provenance table.",
    "assemble_result": "Pamphlet result assembly.",
    "router": "Engine entry point (workflow.py).",
    "scan_completed_runs": "Completed-run scan (workflow.py).",
    "format_crane_use": "HTML formatting (render.py).", "forecast_cell": "HTML formatting (render.py).",
    "render_pamphlet_html": "Pamphlet HTML (render.py).",
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a catalogue structure.
INPUTS = {
    "structure": {
        "id": "SYN-1", "name": "Synthetic flat-bottom frame",
        "hydrodynamic_coefficients": {
            "slamming_coefficient_Cs": 5.0, "drag_coefficient_Cd": 2.5,
            "added_mass_coefficient_Ca": 1.0,
        },
        "projected_areas": {"bottom_m2": 10.0},
        "mass_properties": {"displaced_volume_m3": 2.0, "submerged_weight_kn": 500.0},
    },
    "worked_tp_s": 8.0,
    "tp_grid_s": [6.0, 8.0, 10.0, 12.0, 14.0, 16.0],
    "sweep_weight_kn": [100.0, 250.0, 500.0, 1000.0, 2000.0],
    "vessel_heavy_lift_hs_by_tp": {"6.0": 6.0, "8.0": 6.0, "10.0": 5.5,
                                   "12.0": 5.0, "14.0": 4.5, "16.0": 4.0},
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def with_value(section, key, value):
    record = json.loads(json.dumps(INPUTS["structure"]))
    record[section][key] = value
    return record


def forces(structure, tp, hs, v_low, rho):
    """Unrounded force terms at a given Hs, written out from the method in section 4."""
    hc = structure["hydrodynamic_coefficients"]
    area = structure["projected_areas"]["bottom_m2"]
    volume = structure["mass_properties"]["displaced_volume_m3"]
    v_rel = math.pi * hs / tp + v_low
    a_w = 2 * math.pi ** 2 * hs / tp ** 2
    return {
        "v_rel_ms": v_rel, "a_w_ms2": a_w,
        "f_slam_n": 0.5 * rho * hc["slamming_coefficient_Cs"] * area * v_rel ** 2,
        "f_drag_n": 0.5 * rho * hc["drag_coefficient_Cd"] * area * v_rel ** 2,
        "f_inertia_n": rho * (1 + hc["added_mass_coefficient_Ca"]) * volume * a_w,
    }


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.installation.installation_pamphlet import calculations as calc

    i = INPUTS
    s = i["structure"]
    worked = calc.compute_splashzone_envelope(s, [i["worked_tp_s"]])
    key = f"{i['worked_tp_s']:.1f}"
    lifts = [{"item": "Synthetic frame", "kind": "structure", "catalog_record": s}]
    return {
        "inputs": i,
        "module_constants": {
            "seawater_density_kg_m3": calc.SEAWATER_DENSITY,
            "lowering_speed_ms": calc.SPLASH_V_LOWERING_MS,
            "snap_daf": calc.SPLASH_SNAP_DAF,
        },
        "worked": worked,
        "worked_forces_at_limit": forces(
            s, i["worked_tp_s"], worked["hs_by_tp"][key],
            calc.SPLASH_V_LOWERING_MS, calc.SEAWATER_DENSITY),
        "period_sweep": calc.compute_splashzone_envelope(s, i["tp_grid_s"]),
        "weight_sweep": [
            calc.compute_splashzone_envelope(
                with_value("mass_properties", "submerged_weight_kn", w), [i["worked_tp_s"]])
            for w in i["sweep_weight_kn"]],
        "no_bottom_area": calc.compute_splashzone_envelope(
            with_value("projected_areas", "bottom_m2", 0.0), [i["worked_tp_s"]]),
        "combined_set": calc.compute_splashzone_set(
            lifts, i["tp_grid_s"], {"hs_by_tp": i["vessel_heavy_lift_hs_by_tp"]}),
    }


def public_functions():
    names = []
    for rel in ("calculations.py", "workflow.py", "render.py"):
        tree = ast.parse((ROOT / PACKAGE / rel).read_text(encoding="utf-8"))
        names += [n.name for n in tree.body
                  if isinstance(n, ast.FunctionDef) and not n.name.startswith("_")]
    return names


def inventory_rows():
    """Bind the inventory to the package's public functions."""
    names = public_functions()
    if set(names) != set(COVERED) | set(FOLLOW_UP) or set(COVERED) & set(FOLLOW_UP):
        raise ValueError("Public function inventory has drifted from the package")
    esc = html.escape
    rows = []
    for n in names:
        if n in COVERED:
            rows.append(f"<tr><td><code>{esc(n)}</code></td><td>{esc(COVERED[n][0])}</td>"
                        f"<td>{esc(COVERED[n][1])} [S]</td><td>This report</td></tr>")
        else:
            rows.append(f"<tr><td><code>{esc(n)}</code></td><td>-</td>"
                        f"<td>{esc(FOLLOW_UP[n])} [S]</td><td>Follow-up</td></tr>")
    return "".join(rows)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, s, k = data["inputs"], data["inputs"]["structure"], data["module_constants"]
    hc, mp = s["hydrodynamic_coefficients"], s["mass_properties"]
    key = f"{i['worked_tp_s']:.1f}"
    w, f = data["worked"], data["worked_forces_at_limit"]
    hs_w = w["hs_by_tp"][key]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    ps = data["period_sweep"]
    period_rows = "".join(
        f"<tr><td>{t:.1f}</td><td>{ps['hs_by_tp'][f'{t:.1f}']:.2f}</td><td>{esc(ps['gov_by_tp'][f'{t:.1f}'])}</td></tr>"
        for t in i["tp_grid_s"])
    weight_rows = "".join(
        f"<tr><td>{wt:.0f}</td><td>{e['hs_by_tp'][key]:.2f}</td><td>{esc(e['gov_by_tp'][key])}</td></tr>"
        for wt, e in zip(i["sweep_weight_kn"], data["weight_sweep"]))
    cs = data["combined_set"][0]
    combined_rows = "".join(
        f"<tr><td>{t:.1f}</td><td>{cs['hs_by_tp'][f'{t:.1f}']:.2f}</td>"
        f"<td>{i['vessel_heavy_lift_hs_by_tp'][f'{t:.1f}']:.2f}</td><td>{cs['combined_hs_by_tp'][f'{t:.1f}']:.2f}</td></tr>"
        for t in i["tp_grid_s"])
    nb = data["no_bottom_area"]
    pts = [(t, ps["hs_by_tp"][f"{t:.1f}"]) for t in i["tp_grid_s"]]
    vh = [(t, i["vessel_heavy_lift_hs_by_tp"][f"{t:.1f}"]) for t in i["tp_grid_s"]]
    top = max(v for _, v in pts + vh)

    def xy(t, h):
        return 70 + 560 * (t - 6) / 10, 170 - 140 * h / top

    def line(series, style):
        poly = " ".join(f"{xy(t, h)[0]:.1f},{xy(t, h)[1]:.1f}" for t, h in series)
        return f'<polyline points="{poly}" fill="none" stroke-width="2" {style}/>'
    dots = "".join(f'<circle cx="{xy(t, h)[0]:.1f}" cy="{xy(t, h)[1]:.1f}" r="4" fill="var(--brand)"/>' for t, h in pts)
    solid = line(pts, 'stroke="var(--brand)"')
    dashed = line(vh, 'stroke="currentColor" stroke-dasharray="4 3"')
    figure = (f'<svg viewBox="0 0 720 215" role="img" aria-label="Splash-zone Hs limit against Tp">'
              f'{solid}{dots}{dashed}'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<line x1="70" y1="30" x2="70" y2="170" stroke="currentColor"/>'
              f'<text x="60" y="190">6 s</text><text x="615" y="190">16 s</text>'
              f'<text x="300" y="205">peak period Tp</text>'
              f'<text x="5" y="34">{top:.2f} m</text><text x="30" y="174">0</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Installation pamphlet module report: splash-zone limit</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Installation pamphlet module report: splash-zone limit</h1>
<p>Closed-form slack-sling Hs limit for lowering a structure through the wave zone; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic structure (submerged weight {mp['submerged_weight_kn']:.0f} kN, bottom area {s['projected_areas']['bottom_m2']:.0f} m², displaced volume {mp['displaced_volume_m3']:.0f} m³, Cs = {hc['slamming_coefficient_Cs']:.1f}, Cd = {hc['drag_coefficient_Cd']:.1f}, Ca = {hc['added_mass_coefficient_Ca']:.1f}) lowered at {k['lowering_speed_ms']:.1f} m/s with the module snap factor {k['snap_daf']:.2f}, <code>compute_splashzone_envelope</code> gives a limiting Hs of {hs_w:.2f} m at Tp = {i['worked_tp_s']:.0f} s, governed by slamming [H, S]. The hand solution of the same quadratic in section 5 agrees to the module's 0.01 m display rounding, and at that Hs the three force terms sum to the allowed upward force W<sub>sub</sub> / DAF within the rounding [H, T].</p>
<p>The code review found three calculation defects and one wrong docstring, all now fixed. Non-finite, negative or boolean structure values, a zero or negative period, a negative lowering speed and a non-positive snap factor returned NaN, Hs = 0, a ZeroDivisionError or a plausible but meaningless Hs; each is now refused. Two periods that print as the same 0.1 s key silently overwrote one another; they are now refused. With no bottom area (slam and drag absent) the inertia-only limit is linear in Hs but the code returned Hs = 0; it is now solved. Three further findings are recorded in section 8 without a change in method. This report covers the splash-zone core of the package only; the other public functions are listed as follow-up in Table 3.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> builds an installation-vessel pamphlet: crane lift suitability, vessel-motion operation envelopes, operability and a per-structure splash-zone limit, rendered to HTML [S]. All but the splash-zone limit are delegated to other digitalmodel engines (<code>marine_ops</code> vessel suitability and operation envelope, <code>orcaflex</code> weather window); the splash-zone force balance is the one calculation the package makes itself, as the <a href="../../../../src/digitalmodel/installation/installation_pamphlet/docs/agent-pack.md">knowledge pack</a> also records [S, K]. This report therefore covers <code>compute_splashzone_envelope</code> and <code>compute_splashzone_set</code>; the delegated engines belong in their own module reports.</p>
<h2 id="s3">3. Input basis</h2>
<p>All structure inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a catalogue structure or a design case. The vessel heavy-lift envelope in Table 7 is also synthetic; it stands in for <code>compute_envelopes</code> output only to show the combination rule.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Slamming coefficient Cs</td><td>{hc['slamming_coefficient_Cs']:.1f}</td><td>-</td><td>[H]</td></tr>
<tr><td>Drag coefficient Cd</td><td>{hc['drag_coefficient_Cd']:.1f}</td><td>-</td><td>[H]</td></tr>
<tr><td>Added-mass coefficient Ca</td><td>{hc['added_mass_coefficient_Ca']:.1f}</td><td>-</td><td>[H]</td></tr>
<tr><td>Bottom area A</td><td>{s['projected_areas']['bottom_m2']:.1f}</td><td>m²</td><td>[H]</td></tr>
<tr><td>Displaced volume V</td><td>{mp['displaced_volume_m3']:.1f}</td><td>m³</td><td>[H]</td></tr>
<tr><td>Submerged weight W<sub>sub</sub></td><td>{mp['submerged_weight_kn']:.0f}</td><td>kN</td><td>[H]</td></tr>
<tr><td>Seawater density ρ</td><td>{k['seawater_density_kg_m3']:.0f}</td><td>kg/m³</td><td>[S] module constant</td></tr>
<tr><td>Lowering speed v<sub>low</sub></td><td>{k['lowering_speed_ms']:.1f}</td><td>m/s</td><td>[S] module screening value; finding F6</td></tr>
<tr><td>Snap factor DAF</td><td>{k['snap_daf']:.2f}</td><td>-</td><td>[S] module value, no clause cited; finding F6</td></tr>
<tr><td>Peak periods Tp</td><td>{", ".join(f"{t:.0f}" for t in i['tp_grid_s'])}</td><td>s</td><td>[S] module default grid</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>With ω = 2π / Tp and wave amplitude ζ<sub>a</sub> = Hs / 2, the surface vertical particle velocity and acceleration amplitudes are v<sub>w</sub> = ω ζ<sub>a</sub> = π Hs / Tp and a<sub>w</sub> = ω² ζ<sub>a</sub> = 2π² Hs / Tp² (deep-water linear waves) [S]. The relative velocity is v<sub>rel</sub> = v<sub>w</sub> + v<sub>low</sub>. Slamming F<sub>s</sub> = ½ ρ Cs A v<sub>rel</sub>², drag F<sub>d</sub> = ½ ρ Cd A v<sub>rel</sub>² and inertia F<sub>i</sub> = ρ (1 + Ca) V a<sub>w</sub> [S].</p>
<p>The slack-sling criterion is F<sub>s</sub> + F<sub>d</sub> + F<sub>i</sub> ≤ W<sub>sub</sub> / DAF. Writing k<sub>q</sub> = ½ ρ (Cs + Cd) A, k<sub>i</sub> = ρ (1 + Ca) V, c<sub>1</sub> = π / Tp and c<sub>2</sub> = 2π² / Tp² gives a Hs² + b Hs + c = 0 with a = k<sub>q</sub> c<sub>1</sub>², b = 2 k<sub>q</sub> c<sub>1</sub> v<sub>low</sub> + k<sub>i</sub> c<sub>2</sub> and c = k<sub>q</sub> v<sub>low</sub>² − W<sub>sub</sub> / DAF; the limit is the positive root, or 0 when the lowering speed alone exceeds the allowance. With A = 0, a = 0 and Hs = −c / b. The governing term is the largest of the three forces at the limit [S, H].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th><th>Coverage</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public functions of <code>calculations.py</code>, <code>workflow.py</code> and <code>render.py</code> (the package declares no <code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Tp = 8 s. W<sub>sub</sub> / DAF = 500 000 / 1.30 = 384 615.38 N. k<sub>q</sub> = 0.5 × 1025 × 7.5 × 10 = 38 437.5 N·s²/m². k<sub>i</sub> = 1025 × 2 × 2 = 4100 kg. c<sub>1</sub> = π / 8 = 0.392699 s⁻¹; c<sub>2</sub> = 2π² / 64 = 0.308425 s⁻². a = 38 437.5 × 0.154213 = 5927.5; b = 2 × 38 437.5 × 0.392699 × 0.5 + 4100 × 0.308425 = 15 094.4 + 1264.5 = 16 358.9; c = 38 437.5 × 0.25 − 384 615.38 = −375 006.0. Hs = (−b + √(b² − 4ac)) / (2a) = (−16 358.9 + 95 703.1) / 11 855.1 = 6.693 m, displayed as 6.69 m [H].</p>
<p>At Hs = {hs_w:.2f} m the API values give v<sub>rel</sub> = {f['v_rel_ms']:.4f} m/s and a<sub>w</sub> = {f['a_w_ms2']:.4f} m/s²; F<sub>s</sub> = {f['f_slam_n'] / 1000:.2f} kN, F<sub>d</sub> = {f['f_drag_n'] / 1000:.2f} kN and F<sub>i</sub> = {f['f_inertia_n'] / 1000:.2f} kN, total {(f['f_slam_n'] + f['f_drag_n'] + f['f_inertia_n']) / 1000:.2f} kN against the allowance 384.62 kN. Slamming governs [H, S].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/installation/test_splashzone_envelope_inputs.py</code> checks that each impossible input is refused, that periods sharing a display key are refused and that the A = 0 case equals the inertia-only closed form. <code>tests/reporting/test_installation_pamphlet_module_report.py</code> solves the quadratic independently for every row of the committed <a href="results.json">results.json</a>, checks the force balance at the limit, checks the combined limit as the minimum of the two envelopes, rebuilds the report byte for byte and checks the manifest digests [T]. The existing golden tests in <code>tests/installation/test_installation_pamphlet.py</code> pass unchanged [T]. The comparator class is closed-form hand calculation of the module's own equation; no measured, model-test or cross-solver comparison exists for this limit.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Tp [s]</th><th>Hs limit [m]</th><th>Governing</th></tr></thead><tbody>{period_rows}</tbody></table>
<p class="caption">Table 4. Period sweep for the synthetic structure.</p>
<figure>{figure}<figcaption>Figure 1. Splash-zone Hs limit against Tp from the public API (solid, dots) and the synthetic vessel heavy-lift envelope of Table 7 (dashed) [H, S].</figcaption></figure>
<table><thead><tr><th>W<sub>sub</sub> [kN]</th><th>Hs limit at 8 s [m]</th><th>Governing</th></tr></thead><tbody>{weight_rows}</tbody></table>
<p class="caption">Table 5. Submerged-weight sweep at Tp = 8 s, other inputs as the worked example.</p>
<table><thead><tr><th>Case</th><th>Hs limit at 8 s [m]</th><th>Governing</th></tr></thead><tbody><tr><td>Bottom area 0 m² (inertia only)</td><td>{nb['hs_by_tp'][key]:.2f}</td><td>{esc(nb['gov_by_tp'][key])}</td></tr></tbody></table>
<p class="caption">Table 6. No-bottom-area case: Hs = (W<sub>sub</sub> / DAF) / (k<sub>i</sub> c<sub>2</sub>) = 384 615.38 / (4100 × 0.308425) = 304.15 m. The value lies far outside any wave state and shows only the algebra; a real structure always has projected area.</p>
<table><thead><tr><th>Tp [s]</th><th>Structure [m]</th><th>Vessel heavy lift [m]</th><th>Combined [m]</th></tr></thead><tbody>{combined_rows}</tbody></table>
<p class="caption">Table 7. Combined lowering limit from <code>compute_splashzone_set</code>, the lower of the structure and synthetic vessel limits at each Tp. The structure governs at 6 s and the vessel from 8 s.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps the API outputs, which the module itself rounds to 0.01 m.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> Impossible inputs were accepted. A NaN submerged weight or period returned NaN; a negative area or weight and a negative snap factor returned Hs = 0; a negative volume, a negative period, a negative lowering speed or a boolean coefficient returned a plausible Hs (for the worked structure, Tp = −8 s gave 9.21 m); a zero period or snap factor raised ZeroDivisionError. Each is now refused with the input named [S, T].</li>
<li><b>F2, fixed.</b> Hs is keyed by Tp rounded to 0.1 s. Tp = 8.0 and 8.04 s both map to "8.0", and the second value silently replaced the first (6.73 m reported under 8.0 s instead of 6.69 m). Such grids are now refused [S, T].</li>
<li><b>F3, fixed.</b> With A = 0 the quadratic coefficient is zero and the code returned Hs = 0, the most restrictive answer, instead of the inertia-only linear root [S, T].</li>
<li><b>F4, open.</b> Hs is rounded to the nearest 0.01 m, so a displayed limit can exceed the solved limit by up to 0.005 m. A floor would change every pinned golden value; left for a decision.</li>
<li><b>F5, open.</b> The three force amplitudes are added as if in phase, and the wave amplitude is taken as Hs / 2 with the surface kinematics of the peak period. Whether this matches the simplified method of DNV-RP-H103 is NOT_EVALUATED; the standard's text was not available to this review, so no clause is quoted.</li>
<li><b>F6, open.</b> The snap factor 1.30 is labelled "DNV-RP-H103 splash-zone DAF" in a code comment without a clause, and the 0.5 m/s lowering speed is a module screening value without a source [S]. Callers should state project values.</li>
<li><b>F7, fixed.</b> The module docstring said it only shapes engine outputs, but the splash-zone force balance is computed locally (also noted in the knowledge pack) [S, K]. The docstring now names that calculation.</li>
<li>NOT_EVALUATED: dynamic lowering (OrcaFlex or other time-domain analysis), crane-tip motion, resonance in the lowering line, varying water entry depth, partial submergence, wave-zone added-mass growth, current, and any code acceptance check.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F4 and F5 need a decision before results change: floor rounding of a limit, and a review of the kinematics and force combination against the governing standard by someone holding it. The remaining public functions of the package delegate to other engines and are recommended as follow-up reports: crane suitability (<code>assess_lifts</code>), vessel-motion envelopes and band (<code>compute_envelopes</code>, <code>compute_envelope_band</code>), operability, provenance and rendering.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the derivations in sections 4 and 5.</li>
<li>[S] Module source; digests below.</li>
<li>[K] <a href="../../../../src/digitalmodel/installation/installation_pamphlet/docs/agent-pack.md">Installation pamphlet knowledge pack</a>, section 1.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Installation pamphlet module report: splash-zone limit

The [module report](index.html) reviews the splash-zone core of
`src/digitalmodel/installation/installation_pamphlet`: the closed-form
slack-sling Hs limit for lowering a structure through the wave zone and its
combination with the vessel heavy-lift envelope. It works one synthetic
structure by hand, sweeps period and submerged weight, records three fixed
defects (impossible inputs accepted, duplicate period keys, zero-area limit),
a docstring fix and three open findings. The package's other public functions are listed for
follow-up reports.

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
