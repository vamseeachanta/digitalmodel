# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the wave_loads module report (#7111)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/wave_loads"
OUT = "docs/reports/modules/wave_loads"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, a hand-calculated worked example "
        "(linear dispersion, Airy kinematics, KC, DNV-RP-C205 smooth-cylinder "
        "coefficients and the closed-form Morison base shear and overturning "
        "moment to still water level) and the reference-case code spread. A zero, "
        "negative or non-finite psi_high_kc gave a zero or negative drag "
        "coefficient (psi -2: Cd -1.3) and is now refused; keulegan_carpenter "
        "refuses non-finite, bool and text inputs."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": "Compare coefficient rules on the same 1/7 profile. Reject breaking waves and invalid integration counts. Split quadrature at current profile knots.",
}, {
    "revision": "C", "date": "2026-12-27",
    "change": "Resolve the surface wave load in deep water. Check peak shear and moment with eight points per panel.",
}, {
    "revision": "D", "date": "2026-12-28",
    "change": "Separate chart selections from solver methods, apply design wave ratios to sea state inputs and add a regression test for peak shear and moment with the tabulated current integration from #9079.",
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "theory.py", "coefficients.py", "loads.py", "codes.py", "lookup.py", "sources.py",
        "data/wave_basis_register.yml",
    )
] + [
    "src/digitalmodel/current_loads/codes.py",
    "src/digitalmodel/current_loads/loads.py",
    "scripts/reports/build_wave_loads_module_report.py",
    "tests/reporting/test_wave_loads_module_report.py",
    "tests/wave_loads/test_wave_loads_review_7111.py",
    "tests/wave_loads/test_response_inputs.py",
    "docs/domains/wave/README.md",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "REFERENCE_CASE": ("-", "Reference case: D 1 m, depth 100 m, Hmax 18.6 m, THmax 12.6 s, surface current 1.0 m/s."),
    "WaveBasis": ("-", "One code basis: coefficient rule, F_k, current profile, Doppler, blockage, theory override."),
    "reference_bases": ("psi at KC >= 12 [-].", "Code rows and sensitivity rows; ValueError for psi not finite and > 0."),
    "reference_spread": ("psi [-]; case overrides [m, s, m/s].", "SpreadRow per basis: theory, KC, Cd, Cm, wave-only and combined loads."),
    "spread_by_step": ("Spread rows.", "Ratio caused by each step, others held fixed."),
    "spread_summary": ("Spread rows.", "Minimum, maximum and ratio of base shear and overturning moment over the code rows."),
    "spread_table_markdown": ("Spread rows.", "Markdown table."),
    "Coefficients": ("-", "Cd, Cm and the register keys used."),
    "api_coefficients": ("Surface smooth or rough.", "API RP 2A-WSD storm Cd and Cm from the register."),
    "dnv_cm": ("KC [-]; C_DS [-].", "DNV-RP-C205 C_M = 2.0 for KC < 3, else max(2.0 - 0.044 (KC - 3), 1.6 - (C_DS - 0.65))."),
    "dnv_coefficients": ("KC [-]; roughness k/D [-]; psi at KC >= 12 [-].", "Cd = C_DS psi(KC) and Cm."),
    "dnv_wake_amplification": ("KC [-]; C_DS [-]; psi at KC >= 12 [-].", "psi(KC) for KC < 12; the caller psi at KC >= 12, which must be finite and > 0."),
    "keulegan_carpenter": ("u_m [m/s]; T [s]; D [m].", "KC = u_m T / D; finite real inputs only."),
    "RHO_SEAWATER": ("-", "1025 kg/m3."),
    "WaveLoad": ("-", "Maximum base shear [N] and seabed overturning moment [N m] with their phases, crest velocity and inputs."),
    "morison_member_load": ("Wave; D [m]; Cd; Cm; optional current profile; F_k; blockage; acceleration scale.", "WaveLoad over one cycle, seabed to the instantaneous surface."),
    "CodeValue": ("-", "Register entry: value, document, edition, clause, status."),
    "MissingCodeValue": ("-", "Raised when a calculation needs a null register value."),
    "load_register": ("Optional register path.", "Register entries by key."),
    "AiryWave": ("H [m]; T [s]; d [m]; stretching wheeler or none.", "Linear wave: k, L, surface and kinematics."),
    "StreamFunctionWave": ("H [m]; T [s]; d [m]; order.", "Fenton stream-function wave: surface and kinematics."),
    "TheoryChoice": ("-", "Chart region, steepness, relative depth, Ursell number, H/H_b and H_b."),
    "apparent_period": ("T [s]; d [m]; current [m/s] or profile.", "(T_app [s], k [1/m], V_I [m/s]) from the Doppler-shifted dispersion relation."),
    "effective_inline_current": ("Profile; k [1/m]; d [m].", "API effective in-line current V_I [m/s]."),
    "select_theory": ("H [m]; T [s]; d [m].", "TheoryChoice by the selection-chart rule."),
    "wave_number": ("T [s]; d [m].", "k [1/m] from omega^2 = g k tanh(k d)."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a product or design.
AIRY = {"height": 2.0, "period": 8.0, "depth": 30.0, "diameter": 1.0, "stretching": "none"}


def sig(value, digits=10):
    """Round floats to ``digits`` significant digits.

    The iterative stream-function and phase solutions differ in the 12th digit
    between machines, so the committed files keep 10 digits for the closed-form
    example and 8 for the spread; the hand checks use a relative tolerance of 1e-9
    and 1e-7 respectively.
    """
    if isinstance(value, float):
        return float(f"{value:.{digits}g}")
    if isinstance(value, dict):
        return {k: sig(v, digits) for k, v in value.items()}
    if isinstance(value, (list, tuple)):
        return [sig(v, digits) for v in value]
    return value


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def load_dict(w):
    return {"base_shear_N": w.base_shear, "overturning_moment_Nm": w.overturning_moment,
            "period_s": w.period, "theory": w.theory}


def calculate():
    """Call the public API on the synthetic inputs."""
    import digitalmodel.wave_loads as wl
    from digitalmodel.current_loads.loads import NU_SEAWATER

    a = AIRY
    wave = wl.AiryWave(a["height"], a["period"], a["depth"], a["stretching"])
    u_m = float(wave.kinematics(0.0, [0.0])[0][0])
    kc = wl.keulegan_carpenter(u_m, a["period"], a["diameter"])
    dnv = wl.dnv_coefficients(kc, 0.0)
    api = wl.api_coefficients("rough")
    rows = wl.reference_spread()
    spread = sig([{
            "code": r.basis.code, "surface": r.basis.surface, "sensitivity": r.basis.sensitivity,
            "kinematics_factor": r.basis.kinematics_factor, "current_profile": r.basis.current_profile,
            "combined_chart_region": wl.select_theory(
                r.combined.height, r.period_used, r.combined.depth
            ).region,
            "chart_region": r.choice.region, "period_used_s": r.period_used, "inline_current_m_s": r.inline_current,
            "kc": r.kc, "cd": r.coeff.cd, "cm": r.coeff.cm, "statuses": r.basis.statuses(r.coeff),
            "wave_only": load_dict(r.wave_only), "combined": load_dict(r.combined),
        } for r in rows], 8)
    return {**sig({
        "inputs": {"airy": AIRY, "reference_case": wl.REFERENCE_CASE},
        "worked": {
            "reynolds": u_m * a["diameter"] / NU_SEAWATER,
            "nu_m2_s": NU_SEAWATER,
            "k_per_m": wave.k, "wavelength_m": wave.wavelength, "u_max_m_s": u_m, "kc": kc,
            "dnv_smooth": {"cd": dnv.cd, "cm": dnv.cm,
                           "psi": wl.dnv_wake_amplification(kc, 0.65)},
            "api_rough": {"cd": api.cd, "cm": api.cm},
            "load_dnv_smooth": load_dict(wl.morison_member_load(wave, a["diameter"], dnv.cd, dnv.cm)),
            "drag_only": load_dict(wl.morison_member_load(wave, a["diameter"], dnv.cd, 0.0)),
            "inertia_only": load_dict(wl.morison_member_load(wave, a["diameter"], 0.0, dnv.cm)),
            "theory_reference_case": wl.select_theory(18.6, 12.6, 100.0).region,
        },
    }), "spread": spread, **sig({"summary": wl.spread_summary(rows), "by_step": wl.spread_by_step(rows)}, 8)}


def inventory_rows():
    """Bind the inventory to the package's declared public names."""
    tree = ast.parse((ROOT / PACKAGE / "__init__.py").read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, ast.Assign) and any(
                isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            names = [e.value for e in node.value.elts]
    if set(names) != set(INVENTORY):
        raise ValueError(f"Public API inventory has drifted from __all__: {sorted(set(names) ^ set(INVENTORY))}")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    a, w, s = AIRY, data["worked"], data["summary"]
    ld, dr, ir = w["load_dnv_smooth"], w["drag_only"], w["inertia_only"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    spread = "".join(
        f"<tr><td>{esc(r['code'])}</td><td>{esc(r['surface'])}</td><td>{esc(r['sensitivity'] or '-')}</td>"
        f"<td>{r['kinematics_factor']:.2f}</td><td>{esc(r['current_profile'])}</td>"
        f"<td>{esc(r['chart_region'])} / {esc(r['combined_chart_region'])}</td>"
        f"<td>{esc(r['wave_only']['theory'])} / {esc(r['combined']['theory'])}</td>"
        f"<td>{r['period_used_s']:.3f}</td><td>{r['kc']:.1f}</td><td>{r['cd']:.3f}</td><td>{r['cm']:.2f}</td>"
        f"<td>{r['wave_only']['base_shear_N'] / 1e3:.1f}</td><td>{r['wave_only']['overturning_moment_Nm'] / 1e6:.2f}</td>"
        f"<td>{r['combined']['base_shear_N'] / 1e3:.1f}</td><td>{r['combined']['overturning_moment_Nm'] / 1e6:.2f}</td>"
        f"<td>{esc(', '.join(r['statuses']))}</td></tr>" for r in data["spread"])
    steps = "".join(
        f"<tr><td>{esc(k.replace('_', ' '))}</td><td>{v['shear']:.3f}</td><td>{v['moment']:.3f}</td></tr>"
        for k, v in data["by_step"].items())
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Wave loads module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Wave loads module report</h1>
<p>Morison wave and wave-plus-current load on a vertical circular member, by code basis, with the spread across codes; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the reference case (D 1 m, depth 100 m, Hmax 18.6 m, THmax 12.6 s, surface current 1.0 m/s), the wave-plus-current base shear ranges from {s['combined_shear_min'] / 1e3:.1f} kN to {s['combined_shear_max'] / 1e3:.1f} kN over the code rows, a ratio of {s['combined_shear_ratio']:.3f}; the overturning moment ratio is {s['combined_moment_ratio']:.3f} [S, R]. Roughness and the wave kinematics factor cause most of the spread (section 7). The worked example, a 2 m, 8 s Airy wave in 30 m on a 1 m smooth member, gives a base shear of {ld['base_shear_N'] / 1e3:.4f} kN and a seabed moment of {ld['overturning_moment_Nm'] / 1e3:.3f} kN m, equal to the closed-form Morison integrals to a relative tolerance of 1e-9 [H, T].</p>
<p>The initial review found two defects. A zero, negative or non-finite <code>psi_high_kc</code> passed to <code>dnv_wake_amplification</code> or <code>dnv_coefficients</code> gave a zero or negative drag coefficient (psi -2: Cd -1.3), and <code>keulegan_carpenter</code> returned NaN or infinity for a non-finite input and read a bool as a number. The reference spread passes psi 1.0 through <code>reference_bases</code>, which already refused such values, so those two fixes left the loads unchanged. Depth integration now resolves the surface wave and the current profile even at the minimum point count in the two deep-water tests. The corrected coefficient comparison holds the profile fixed and gives 1.000 for both ratios. Rows marked <code>to verify</code> are not checked against the publisher copy.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> gives the quasi-static Morison base shear and seabed overturning moment of a vertical circular member from the seabed to the surface, for a regular wave alone or with an in-line current, with linear (Airy, Wheeler stretching) or stream-function kinematics, Doppler shift, and the Cd and Cm of each code [S]. Method, reference case and the editions read are in <a href="../../../domains/wave/README.md">the wave domain README</a> [D]. This report covers the names in the package <code>__all__</code>, one worked example and the reference-case spread. The dynamic and combined sub-modules (<code>dynamic.py</code>, <code>combined.py</code> and their report writers) are outside this report.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic [H]. Code values come from the register with their clause and status [R]; no value is added by this report.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Worked wave H; T; d; member D; stretching</td><td>{a['height']:.1f}; {a['period']:.1f}; {a['depth']:.1f}; {a['diameter']:.1f}; none (loads to still water level)</td><td>m; s; m; m; -</td><td>[H]</td></tr>
<tr><td>Seawater density; g</td><td>1025; 9.80665</td><td>kg/m3; m/s2</td><td>[S] <code>RHO_SEAWATER</code>; shared dispersion solver</td></tr>
<tr><td>DNV C_DS smooth; rough</td><td>0.65; 1.05</td><td>-</td><td>[R] <code>dnv.cd.steady_smooth</code>, <code>dnv.cd.steady_rough</code>, DNV-RP-C205 Sec. 6.7.1.5, confirmed</td></tr>
<tr><td>DNV psi(KC) for KC &lt; 12; C_M(KC)</td><td>equations in section 4</td><td>-</td><td>[R] <code>dnv.cd.wake_amplification</code> (Sec. 6.7.2), <code>dnv.cm.kc</code> (Sec. 6.9.1), to verify</td></tr>
<tr><td>DNV psi at KC &ge; 12</td><td>not held; caller input, 1.0 in the reference spread</td><td>-</td><td>[R] <code>dnv.cd.wake_amplification_high_kc</code>, null</td></tr>
<tr><td>API Cd smooth; rough; Cm smooth; rough</td><td>0.65; 1.05; 1.6; 1.2</td><td>-</td><td>[R] <code>api2a.cd.*</code>, <code>api2a.cm.*</code>, API RP 2A-WSD Sec. 2.3.1b(7), to verify</td></tr>
<tr><td>Reference case D; d; H; T; surface current</td><td>1.0; 100; 18.6; 12.6; 1.0</td><td>m; m; m; s; m/s</td><td>[S] <code>REFERENCE_CASE</code></td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Per metre f = 0.5 &rho; Cd D |u| u + &rho; Cm (&pi; D<sup>2</sup>/4) a, with u = F<sub>k</sub> u<sub>w</sub> + b U<sub>c</sub>(s') and a = F<sub>k</sub> (T<sub>app</sub>/T) du<sub>w</sub>/dt. Base shear F = &int; f dz and seabed moment M = &int; f (z + d) dz, each maximised over the cycle (720-point phase scan and a bounded refinement). KC = u<sub>m</sub> T / D at still water level. DNV-RP-C205: Cd = C<sub>DS</sub> &psi;(KC), &psi; = C<sub>&pi;</sub> + 0.10 (KC - 12) for 2 &le; KC &lt; 12, C<sub>&pi;</sub> - 1.0 for 0.75 &le; KC &lt; 2, C<sub>&pi;</sub> - 1.0 - 2.0 (KC - 0.75) below, C<sub>&pi;</sub> = 1.50 - 0.024 (12 / C<sub>DS</sub> - 10); C<sub>M</sub> = 2.0 for KC &lt; 3, else max(2.0 - 0.044 (KC - 3), 1.6 - (C<sub>DS</sub> - 0.65)) [S, R].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p><b>Wave.</b> &omega; = 2&pi; / 8 = 0.785398 rad/s; &omega;<sup>2</sup> = g k tanh(k d) gives k = {w['k_per_m']:.6f} 1/m, L = {w['wavelength_m']:.4f} m, kd = {w['k_per_m'] * 30.0:.6f}. Crest velocity at still water level u<sub>m</sub> = &omega; a cosh(kd) / sinh(kd) = {w['u_max_m_s']:.6f} m/s with a = 1 m; KC = u<sub>m</sub> x 8 / 1 = {w['kc']:.6f} [H].</p>
<p><b>DNV smooth coefficients.</b> C<sub>&pi;</sub> = 1.50 - 0.024 (12 / 0.65 - 10) = 1.296923; &psi; = C<sub>&pi;</sub> + 0.10 (KC - 12) = {w['dnv_smooth']['psi']:.6f}; Cd = 0.65 &psi; = {w['dnv_smooth']['cd']:.6f}. C<sub>M</sub> = max(2.0 - 0.044 (KC - 3), 1.6) = {w['dnv_smooth']['cm']:.6f} [H].</p>
<p><b>Morison to still water level.</b> With s = z + d, &int;<sub>0</sub><sup>d</sup> cosh<sup>2</sup>(ks) ds = sinh(2kd) / (4k) + d / 2 and &int;<sub>0</sub><sup>d</sup> cosh(ks) ds = sinh(kd) / k. The drag amplitude F<sub>D</sub> = 0.5 &rho; Cd D (&omega; a / sinh kd)<sup>2</sup> &int; cosh<sup>2</sup> = {dr['base_shear_N']:.4f} N and the inertia amplitude F<sub>I</sub> = &rho; Cm (&pi; D<sup>2</sup>/4) &omega;<sup>2</sup> a / k = {ir['base_shear_N']:.4f} N. F(&theta;) = F<sub>D</sub> cos&theta; |cos&theta;| + F<sub>I</sub> sin&theta; has its maximum F<sub>I</sub> when F<sub>D</sub> &lt; F<sub>I</sub>/2, else F<sub>D</sub> + F<sub>I</sub><sup>2</sup>/(4 F<sub>D</sub>). Here F<sub>D</sub> &lt; F<sub>I</sub>/2, so inertia governs: {ld['base_shear_N']:.4f} N. The moments use &int; s cosh<sup>2</sup>(ks) ds = d<sup>2</sup>/4 + d sinh(2kd)/(4k) - (cosh(2kd) - 1)/(8k<sup>2</sup>) and &int; s cosh(ks) ds = d sinh(kd)/k - (cosh(kd) - 1)/k<sup>2</sup>: drag {dr['overturning_moment_Nm']:.4f} N m, inertia {ir['overturning_moment_Nm']:.4f} N m, combined {ld['overturning_moment_Nm']:.4f} N m [H].</p>
<p>The 12.6 s reference period selects <code>{esc(w['theory_reference_case'])}</code>. Both Doppler-shifted periods select <code>stokes_5th</code>. The solver uses stream-function kinematics in both chart regions unless the Airy sensitivity overrides the selection (Table 4) [S].</p>
<p>For the worked Airy example, ν = {w['nu_m2_s']:.3g} m²/s gives Re = u<sub>m</sub>D/ν = {w['reynolds']:.0f} [S]. The smooth steady coefficient is extrapolated below the registered Re &gt; 10⁶ range [R].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_wave_loads_module_report.py</code> repeats the section 5 arithmetic on the committed <a href="results.json">results.json</a> and on an API replay, with the dispersion root found by bisection, rebuilds the report byte for byte and checks the manifest digests. <code>tests/wave_loads/test_wave_loads_review_7111.py</code> pins the two fixes. The suites in <code>tests/wave_loads/</code> cover the stream-function solution, Doppler shift, the Dean worked job and the register [T]. The comparator class is closed-form linear theory and hand arithmetic on register values; no measured load or independent solver is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Code</th><th>Surface</th><th>Variation</th><th>F<sub>k</sub></th><th>Current</th><th>Chart (wave / combined)</th><th>Solver (wave / combined)</th><th>T used [s]</th><th>KC</th><th>Cd</th><th>Cm</th><th>Wave shear [kN]</th><th>Wave OTM [MN m]</th><th>Wave + current shear [kN]</th><th>Wave + current OTM [MN m]</th><th>Clause status</th></tr></thead><tbody>{spread}</tbody></table>
<p class="caption">Table 4. Reference-case spread from <code>reference_spread()</code>; psi at KC &ge; 12 is the caller input 1.0 on the DNV rows.</p>
<table><thead><tr><th>Step</th><th>Shear ratio</th><th>Moment ratio</th></tr></thead><tbody>{steps}</tbody></table>
<p class="caption">Table 5. Ratio caused by each step with the others held fixed, wave plus current (<code>spread_by_step</code>).</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps the API outputs to 10 significant digits for the worked example and 8 for the spread.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>dnv_coefficients(15, 0.0, -2.0)</code> returned Cd -1.3; a zero psi gave Cd 0. A psi that is not finite and above zero now raises ValueError, as <code>reference_bases</code> already did [S, T].</li>
<li><b>F2, fixed.</b> <code>keulegan_carpenter</code> returned NaN or infinity for a non-finite input, read True as 1 and raised TypeError for text. It now uses the package's own real-number check (#6378) [S, T].</li>
<li><b>F3, fixed.</b> <code>morison_member_load</code> requires at least eight Gauss points per depth panel and eight phases per cycle, both integer counts. Panels split at current profile knots and at 4, 8, 16 and 32 wave decay lengths (1/k) below the surface where these fall above the bed. The two deep-water cases in <code>tests/wave_loads/test_response_inputs.py</code> check shear and moment against independent integration [S, T].</li>
<li><b>F4, open.</b> psi at KC &ge; 12 is not held (DNV-RP-C205 Figure 6-5 not transcribed); every DNV row of the reference case (KC 57) uses the caller value 1.0 [R].</li>
<li><b>F5, open.</b> The API RP 2A-WSD Cd and Cm, the DNV psi and C<sub>M</sub> equations and the chart boundaries are <code>to verify</code>: not checked against the publisher copies [R].</li>
<li><b>F6, open.</b> <code>WaveLoad.lever_above_seabed</code> returns NaN at zero base shear instead of refusing [S].</li>
<li>NOT_EVALUATED: dynamic amplification (outside this report), diffraction (D/L small assumed), shielding, slamming above the crest, marine growth on D, irregular seas, and any code acceptance of a member.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F4 and F5 need the publisher copies; until then the DNV rows at KC &ge; 12 and the <code>to verify</code> rows are screening values. F6 should be refused with ValueError, in line with the other inputs of <code>morison_member_load</code>.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[R] <code>{PACKAGE}/data/wave_basis_register.yml</code>: document, edition, clause and status of every code value.</li>
<li>[D] <a href="../../../domains/wave/README.md">Wave domain README</a>: method, reference case and editions read.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h2>Continual improvement</h2>
<p>Compare peak shear and moment against independent integration as the regression set expands to more current profiles and water depths.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Wave loads module report

The [module report](index.html) reviews `{PACKAGE}`, works a 2 m, 8 s Airy
wave on a 1 m member in 30 m of water by hand (dispersion, KC, DNV-RP-C205
smooth coefficients, closed-form Morison base shear and moment) and tabulates
the reference-case spread across codes. It records three fixed defects and three
open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_wave_loads_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_wave_loads_module_report.py` checks the hand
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
