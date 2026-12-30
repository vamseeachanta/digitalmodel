# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the viv_screening module report (#7121)."""

import argparse
import ast
import copy
import hashlib
import html
import json
import math
from pathlib import Path
import re
import tempfile

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/viv_screening"
OUT = "docs/reports/modules/viv_screening"
MODULES = ("inputs.py", "in_line_f105.py", "long_riser.py", "workflow.py")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, hand-calculated worked example "
        "(cross-flow envelope screen that fails, DNV-RP-F105 in-line screen that "
        "passes, long-riser unit modal stress) and a current-speed sweep. "
        "InLineResponse.maximum_amplitude gave the amplitude at the wrong end of "
        "a reversed V_R range, below the peak; reversed and non-finite bounds are "
        "now refused. n_modes refused a NumPy integer; it is now accepted."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": "The S-N lookup now rejects missing and non-text identifiers. The worked results for named curves are unchanged.",
}]
SOURCES = [f"{PACKAGE}/{name}" for name in ("__init__.py", *MODULES, "docs/agent-pack.md")] + [
    "src/digitalmodel/orcaflex/viv_screening.py",
    "src/digitalmodel/viv_lock_in_bands.py",
    "src/digitalmodel/fatigue/sn_curves.py",
    "src/digitalmodel/fatigue/c203_sn_tables.py",
    "scripts/reports/build_viv_screening_module_report.py",
    "tests/reporting/test_viv_screening_module_report.py",
    "tests/workflows/test_viv_screening_review_7121.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "inputs.parse_inputs": ("Workflow mapping: structure [m, Pa, kg/m, N], environment [m/s, m2/s, -], life [yr], DFF, S-N selection.",
                            "Checked settings, BeamProperties and VIVScreeningInput; ValueError for a missing, non-numeric or out-of-range input."),
    "inputs.parse_in_line": ("Settings; VIVScreeningInput.", "InLineResponse for a declared in_line block, else None; refuses a DFF below 1/eta."),
    "in_line_f105.InLineResponse": ("Safety class, span type, K_s, eta, gamma_k, gamma_f, R_1, R_2.",
                                    "DNV-RP-F105 (2006) 4.3 in-line response: onset and end V_Rd, A_Y/D, stress range, cross-flow range test."),
    "in_line_f105.stability_parameter": ("Mass ratio m* [-]; total damping ratio [-].", "K_s = pi^2 m* zeta_T (4.1.8)."),
    "in_line_f105.reduction_factors": ("Turbulence intensity [-]; flow angle [deg].", "R_I,theta,1 and R_I,theta,2 (4.3.6), each held in [0, 1]."),
    "in_line_f105.build": ("Safety class; span type; m*; zeta_T; optional turbulence and angle.", "InLineResponse with the Table 2-2 and 2-3 factors."),
    "long_riser.parse": ("Settings; beam; VIV input.", "Checked long_riser block or None; refuses L/D of 100 or less and non-pinned ends."),
    "long_riser.current_profile": ("Environment mapping.", "(depth [m], speed [m/s]) points sorted by depth."),
    "long_riser.unit_modal_stress_mpa": ("Mode n; beam; hydrodynamic diameter D [m].", "E (OD/2) D (n pi / L)^2 [MPa], pinned beam at A/D = 1."),
    "long_riser.power_in": ("f_n [Hz]; D [m]; depth samples [m]; speeds [m/s].", "Length fraction and integral of U^3 dz where 4 <= V_R <= 8."),
    "long_riser.assess": ("Mode rows; settings; beam; VIV input; block; damage function.", "Counted modes, dominant mode, damage share and verdict, with sensitivity."),
    "workflow.router": ("Engine configuration with a viv_screening block.", "Screening status (pass, fail, escalate), per-mode rows, damage and life; CSV outputs."),
    "workflow.save_echo": ("Configuration after router.", "Writes the YAML echo without runtime paths."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a product or design.
CASE = {
    "basename": "viv_screening",
    "viv_screening": {
        "design_life_years": 20.0, "dff": 3.0, "n_modes": 4,
        "sn_curve": {"curve": "F1", "environment": "seawater_cp"},
        "structure": {"length_m": 60.0, "outer_diameter_m": 0.2731, "inner_diameter_m": 0.2287,
                      "youngs_modulus_Pa": 2.07e11, "mass_per_length_kg_m": 180.0,
                      "effective_tension_N": 0.0, "boundary": "pinned_pinned"},
        "environment": {"kinematic_viscosity_m2_s": 1.19e-6, "mass_ratio": 1.8,
                        "damping_ratio": 0.01, "current": {"speed_m_s": 0.22},
                        "exposure_fraction": 0.05},
        "unit_modal_stress_MPa": 45.0,
    },
}
IN_LINE = {"safety_class": "normal", "span_type": "well_defined"}
IN_LINE_SPEED = 0.05
LONG_RISER = {"length_m": 1000.0, "outer_diameter_m": 0.5334, "youngs_modulus_Pa": 207e9,
              "hydrodynamic_diameter_m": 1.3, "modes": [1, 10, 20]}
SWEEP_SPEEDS = [0.05, 0.10, 0.15, 0.20, 0.22, 0.25, 0.30, 0.35]
ROW_KEYS = ("mode", "f_n_Hz", "Vr_lo", "cf_lock_in", "il_lock_in", "A_over_D", "stress_range_MPa",
            "cycles_per_year", "damage_per_year", "il_A_over_D", "il_stress_range_MPa", "il_damage_per_year")
TOTAL_KEYS = ("screening_status", "lock_in_modes", "screening_damage_rate_per_year",
              "screening_life_years", "required_life_years", "dff_margin", "stability_parameter_Ks")


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def finite(value):
    """JSON has no infinity: an infinite life is written as None.

    Floats keep 10 significant digits, so the committed files do not depend on
    the last bits of a machine's maths library; the hand checks use 1e-9.
    """
    if isinstance(value, float):
        return float(f"{value:.10g}") if math.isfinite(value) else None
    return value


def screen(speed, in_line=None):
    """Run the public workflow router on the synthetic case in a scratch folder."""
    from digitalmodel.viv_screening.workflow import router

    cfg = copy.deepcopy(CASE)
    cfg["viv_screening"]["environment"]["current"] = {"speed_m_s": speed}
    if in_line is not None:
        cfg["viv_screening"]["in_line"] = dict(in_line)
    with tempfile.TemporaryDirectory() as folder:
        cfg["_config_dir_path"] = folder
        result = router(cfg)["viv_screening"]
    out = {key: finite(result[key]) for key in TOTAL_KEYS}
    out["escalation_reason"] = result["escalation"]["reason"]
    return out


def calculate():
    """Call the public API on the synthetic inputs."""
    import digitalmodel.viv_screening.workflow as wf
    from digitalmodel.fatigue.c203_sn_tables import BILINEAR
    from digitalmodel.orcaflex.viv_screening import BeamProperties
    from digitalmodel.viv_screening import in_line_f105, long_riser

    # The router returns totals only; the per-mode rows are taken, unrounded, at the
    # point where the router writes its CSV (the CSV itself keeps 12 digits).
    captured = []
    original = wf._write_outputs

    def keep_rows(cfg, settings, rows, totals):
        captured.append([{k: finite(row[k]) for k in ROW_KEYS if k in row} for row in rows])
        original(cfg, settings, rows, totals)

    wf._write_outputs = keep_rows
    try:
        def run(speed, in_line=None):
            captured.clear()
            out = screen(speed, in_line)
            out["rows"] = captured[0]
            return out
        cross_flow = run(CASE["viv_screening"]["environment"]["current"]["speed_m_s"])
        in_line = run(IN_LINE_SPEED, IN_LINE)
        sweep = [{"speed_m_s": u, **{k: v for k, v in run(u).items() if k != "rows"}}
                 for u in SWEEP_SPEEDS]
    finally:
        wf._write_outputs = original
    model = in_line_f105.build(IN_LINE["safety_class"], IN_LINE["span_type"],
                               CASE["viv_screening"]["environment"]["mass_ratio"],
                               CASE["viv_screening"]["environment"]["damping_ratio"])
    lr = LONG_RISER
    beam = BeamProperties(length=lr["length_m"], outer_diameter=lr["outer_diameter_m"],
                          inner_diameter=0.4826, youngs_modulus=lr["youngs_modulus_Pa"],
                          mass_per_length=900.0, effective_tension=4e6, boundary="pinned_pinned")
    f1 = BILINEAR["F1"]
    return {
        "inputs": {"case": CASE, "in_line": IN_LINE, "in_line_speed_m_s": IN_LINE_SPEED,
                   "long_riser": LONG_RISER, "sweep_speeds_m_s": SWEEP_SPEEDS},
        "sn_curve_F1_seawater_cp": {"m1": f1.m1, "log_a1": f1.log_a1_cp, "m2": f1.m2,
                                    "log_a2_table": f1.log_a2, "knee_cycles": 1e6},
        "cross_flow": cross_flow,
        "in_line": {**in_line, "model": {k: finite(v) for k, v in model.echo().items()}},
        "long_riser_unit_modal_stress_MPa": {
            str(n): finite(long_riser.unit_modal_stress_mpa(n, beam, lr["hydrodynamic_diameter_m"]))
            for n in lr["modes"]},
        "speed_sweep": sweep,
    }


def inventory_rows():
    """Bind the inventory to the public functions and classes of each module."""
    names = []
    for module in MODULES:
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        names += [f"{module[:-3]}.{node.name}" for node in tree.body
                  if isinstance(node, (ast.FunctionDef, ast.ClassDef)) and not node.name.startswith("_")]
    if set(names) != set(INVENTORY):
        raise ValueError(f"Public API inventory has drifted: {sorted(set(names) ^ set(INVENTORY))}")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def num(v, fmt="{:.4g}"):
    if v is None:
        return "-"
    if isinstance(v, bool):
        return "yes" if v else "no"
    return fmt.format(v)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    c, il, sn = data["cross_flow"], data["in_line"], data["sn_curve_F1_seawater_cp"]
    m1 = c["rows"][0]
    s = CASE["viv_screening"]
    st, env = s["structure"], s["environment"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)

    def mode_rows(rows, in_line=False):
        return "".join(
            f"<tr><td>{r['mode']}</td><td>{num(r['f_n_Hz'])}</td><td>{num(r['Vr_lo'])}</td>"
            f"<td>{num(r['cf_lock_in'])}</td><td>{num(r['il_lock_in'])}</td>"
            + (f"<td>{num(r['il_A_over_D'])}</td><td>{num(r['il_stress_range_MPa'])}</td><td>{num(r['il_damage_per_year'])}</td>"
               if in_line else
               f"<td>{num(r['A_over_D'])}</td><td>{num(r['stress_range_MPa'])}</td><td>{num(r['damage_per_year'])}</td>")
            + "</tr>" for r in rows)
    sweep = "".join(
        f"<tr><td>{p['speed_m_s']:.2f}</td><td>{esc(p['screening_status'])}</td>"
        f"<td>{esc(', '.join(map(str, p['lock_in_modes'])) or '-')}</td>"
        f"<td>{num(p['screening_damage_rate_per_year'])}</td><td>{num(p['screening_life_years'])}</td>"
        f"<td>{num(p['dff_margin'])}</td><td>{esc((p['escalation_reason'] or '-').split(':')[0])}</td></tr>"
        for p in data["speed_sweep"])
    lr = data["long_riser_unit_modal_stress_MPa"]
    ilm = il["model"]
    il1 = il["rows"][0]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>VIV screening module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>VIV screening module report</h1>
<p>Reduced-velocity lock-in screen of a riser or span with cross-flow and DNV-RP-F105 in-line damage, and the long-riser path; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>The synthetic 60 m pinned-pinned pipe in a uniform 0.22 m/s current fails the screen: mode 1 (f<sub>1</sub> = {m1['f_n_Hz']:.4f} Hz) locks in cross-flow at V<sub>R</sub> = {m1['Vr_lo']:.3f}, A/D = {m1['A_over_D']:.4f}, and the screening life is {c['screening_life_years']:.2f} yr against a required {c['required_life_years']:.1f} yr (20 yr x DFF 3), a margin of {c['dff_margin']:.3f} [H, S]. At 0.05 m/s with a declared DNV-RP-F105 in-line block (normal safety class, well-defined span) the screen passes: in-line damage {il['screening_damage_rate_per_year']:.4g} per year, life {il['screening_life_years']:.4g} yr [H, S]. Every value agrees with the hand arithmetic in section 5 to a relative tolerance of 1e-9 [T].</p>
<p>The code review found two defects, now fixed: <code>InLineResponse.maximum_amplitude</code> gave the amplitude at the wrong end of a reversed V<sub>R</sub> range (0.0191 instead of the 0.1568 peak over V<sub>R</sub> 1 to 5), and <code>n_modes</code> refused a NumPy integer. The workflow always passes the range in order, so no workflow result changes. Five further findings are recorded in section 8. A screen result is not a design acceptance; an escalation names the detailed analysis.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> is the engine workflow <code>basename: viv_screening</code> [S]. It takes a uniform beam and a current envelope, finds the modes whose reduced velocity enters the DNV-RP-C205 (2010) lock-in bands, takes A/D from the screen's simplified cross-flow curve, and gives a narrow-band Miner damage rate on a DNV-RP-C203 S-N curve. A declared <code>in_line</code> block adds the DNV-RP-F105 (2006) Sec. 4.3 in-line response model; a <code>long_riser</code> block replaces the short-span rules for risers longer than 100 diameters. The beam and amplitude functions it calls live in <code>src/digitalmodel/orcaflex/viv_screening.py</code> and are outside this report except where the worked example uses them. A worked workflow input is in <code>examples/workflows/riser-viv-screening/</code>.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. Code factors come from the module constants with their clause [S]; this report adds no value.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Length; OD; ID</td><td>{st['length_m']:.1f}; {st['outer_diameter_m']:.4f}; {st['inner_diameter_m']:.4f}</td><td>m</td><td>[H]</td></tr>
<tr><td>E; mass per length; tension; ends</td><td>{st['youngs_modulus_Pa']:.3g}; {st['mass_per_length_kg_m']:.1f}; {st['effective_tension_N']:.1f}; pinned-pinned</td><td>Pa; kg/m; N; -</td><td>[H]</td></tr>
<tr><td>Current; viscosity; m*; zeta_T; exposure</td><td>{env['current']['speed_m_s']:.2f}; {env['kinematic_viscosity_m2_s']:.3g}; {env['mass_ratio']:.1f}; {env['damping_ratio']:.2f}; {env['exposure_fraction']:.2f}</td><td>m/s; m2/s; -; -; -</td><td>[H]</td></tr>
<tr><td>Design life; DFF; unit modal stress; modes</td><td>{s['design_life_years']:.1f}; {s['dff']:.1f}; {s['unit_modal_stress_MPa']:.1f}; {s['n_modes']}</td><td>yr; -; MPa; -</td><td>[H]</td></tr>
<tr><td>S-N curve F1, seawater with CP: m1; log a1; m2; log a2; knee</td><td>{sn['m1']:.0f}; {sn['log_a1']:.3f}; {sn['m2']:.0f}; {sn['log_a2_table']:.3f}; 1e6</td><td>-; -; -; -; cycles</td><td>[S] <code>fatigue/c203_sn_tables.py</code>, DNV-RP-C203 (October 2011) Table 2-2</td></tr>
<tr><td>Cross-flow lock-in band; in-line band; in-line K<sub>s</sub> limit</td><td>3 to 16; 1 to 4.5; 1.8</td><td>V<sub>R</sub>; V<sub>R</sub>; -</td><td>[S] <code>viv_lock_in_bands.py</code>, DNV-RP-C205 (October 2010) 9.1.7 and 9.6.3.2</td></tr>
<tr><td>F105 eta; gamma_k; gamma_f; gamma_s; gamma_on,IL</td><td>{ilm['eta']}; {ilm['gamma_k']}; {ilm['gamma_f']}; {ilm['gamma_s']}; {ilm['gamma_on_IL']}</td><td>-</td><td>[S] DNV-RP-F105 (February 2006) Tables 2-2 and 2-3, 4.3.3, 4.3.5</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Pinned beam: f<sub>n</sub> = (n<sup>2</sup> pi / (2 L<sup>2</sup>)) sqrt(EI / m) with zero tension; V<sub>R</sub> = U / (f<sub>n</sub> D). K<sub>s</sub> = pi<sup>2</sup> m* zeta<sub>T</sub>. Cross-flow A/D = exp(-0.15 K<sub>s</sub>) (1 - ((V<sub>R</sub> - 6) / 2)<sup>2</sup>) for 4 &le; V<sub>R</sub> &le; 8, else 0 (the screen's simplified curve after DNV-RP-C205 Figure 9-3). Stress range S = 2 &sigma;<sub>unit</sub> A/D; cycles per year f<sub>n</sub> x exposure x 31 557 600 s; damage n / N with N from the bilinear S-N curve. In-line (F105 4.3.3): S<sub>IL</sub> = 2 &sigma;<sub>unit</sub> (A<sub>Y</sub>/D) gamma<sub>s</sub>, A<sub>Y</sub>/D from Figure 4-2 at V<sub>Rd</sub> = V<sub>R</sub> gamma<sub>f</sub>. The life is the smaller of the cross-flow and in-line lives (2.4.8). Status: fail when a locked-in mode gives a life below life x DFF; escalate for any of the rules T1 to T10; else pass [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public functions and classes of the package modules (the package declares no <code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p><b>Cross-flow, 0.22 m/s.</b> I = pi (0.2731<sup>4</sup> - 0.2287<sup>4</sup>) / 64; f<sub>1</sub> = (pi / (2 x 60<sup>2</sup>)) sqrt(2.07e11 I / 180) = {m1['f_n_Hz']:.6f} Hz. V<sub>R</sub> = 0.22 / ({m1['f_n_Hz']:.6f} x 0.2731) = {m1['Vr_lo']:.6f}, inside 3 to 16. K<sub>s</sub> = pi<sup>2</sup> x 1.8 x 0.01 = {c['stability_parameter_Ks']:.6f}. A/D = exp(-0.15 K<sub>s</sub>) (1 - ((V<sub>R</sub> - 6) / 2)<sup>2</sup>) = {m1['A_over_D']:.6f}. S = 2 x 45 x A/D = {m1['stress_range_MPa']:.4f} MPa. Cycles {m1['cycles_per_year']:.6g} per year. The knee stress of F1 in seawater with CP is S<sub>D</sub> = 10<sup>(11.299 - 6) / 3</sup> = 58.389 MPa; S is below it, so N = 10<sup>6</sup> (S<sub>D</sub> / S)<sup>5</sup> and the damage is {m1['damage_per_year']:.6f} per year: life {c['screening_life_years']:.3f} yr, below 60 yr, so the screen fails [H]. Mode 2 (f<sub>2</sub> = 4 f<sub>1</sub>, V<sub>R</sub> = {c['rows'][1]['Vr_lo']:.4f}) is in the in-line band only; with no in-line block it is not assessed, and the failure stands because unassessed damage can only add to it.</p>
<p><b>In-line, 0.05 m/s, F105 normal class, well-defined span.</b> K<sub>sd</sub> = K<sub>s</sub> / 1.15 = {ilm['K_sd']:.6f}, below 0.4, so V<sub>Rd,onset</sub> = 1.0 / 1.1 = {ilm['V_Rd_onset']:.6f}. Mode 1: V<sub>R</sub> = {il1['Vr_lo']:.6f}, V<sub>Rd</sub> = 1.1 V<sub>R</sub> = {il1['Vr_lo'] * 1.1:.6f}; A<sub>Y</sub>/D = (V<sub>Rd</sub> - V<sub>Rd,onset</sub>) / 10 = {il1['il_A_over_D']:.6f}. S<sub>IL</sub> = 2 x 45 x A<sub>Y</sub>/D x 1.3 = {il1['il_stress_range_MPa']:.4f} MPa; damage {il1['il_damage_per_year']:.4g} per year. Design V<sub>Rd</sub> is below 2, so F105 Figure 4-5 gives no cross-flow response, and the screen passes [H].</p>
<p><b>Long-riser unit modal stress.</b> E (OD/2) D (n pi / L)<sup>2</sup> with E 207 GPa, OD 0.5334 m, D 1.3 m, L 1000 m: {lr['1']:.6f} MPa for mode 1, {lr['10']:.5f} MPa for mode 10 and {lr['20']:.4f} MPa for mode 20, growing with n<sup>2</sup> [H].</p>
<table><thead><tr><th>Mode</th><th>f<sub>n</sub> [Hz]</th><th>V<sub>R</sub></th><th>CF lock-in</th><th>IL lock-in</th><th>A/D</th><th>S [MPa]</th><th>Damage [1/yr]</th></tr></thead><tbody>{mode_rows(c['rows'])}</tbody></table>
<p class="caption">Table 4. Cross-flow case, 0.22 m/s, from the public workflow.</p>
<table><thead><tr><th>Mode</th><th>f<sub>n</sub> [Hz]</th><th>V<sub>R</sub></th><th>CF lock-in</th><th>IL lock-in</th><th>A<sub>Y</sub>/D</th><th>S<sub>IL</sub> [MPa]</th><th>IL damage [1/yr]</th></tr></thead><tbody>{mode_rows(il['rows'], True)}</tbody></table>
<p class="caption">Table 5. In-line case, 0.05 m/s, DNV-RP-F105 normal safety class, well-defined span.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_viv_screening_module_report.py</code> repeats the hand arithmetic of section 5 on the committed <a href="results.json">results.json</a> and on an API replay, rebuilds the report byte for byte and checks the manifest digests. <code>tests/workflows/test_viv_screening_review_7121.py</code> pins the two fixes. The existing VIV suites (<code>tests/workflows/test_viv_*</code>, <code>tests/orcaflex/test_viv_*</code>, <code>tests/riser_capability/test_viv_long_riser_4868.py</code>) cover the escalation rules T1 to T10 [T]. The comparator class is hand arithmetic on the module's own equations and constants; no measured VIV response, model test or SHEAR7/VIVANA run is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>U [m/s]</th><th>Status</th><th>Lock-in modes</th><th>Damage [1/yr]</th><th>Life [yr]</th><th>Life / (life x DFF)</th><th>Escalation rule</th></tr></thead><tbody>{sweep}</tbody></table>
<p class="caption">Table 6. Current-speed sweep of the cross-flow case (no in-line block). A dash is no value: an escalated screen gives no damage or life.</p>
<p>The screen is not monotonic in current speed, by design. At 0.05 to 0.10 m/s and at 0.20 m/s an unassessed in-line lock-in escalates (T6). At 0.15 m/s mode 1 sits inside the 3 to 16 lock-in band but outside the 4 to 8 range of the amplitude curve, so A/D is zero and the response is indeterminate (T7). At 0.25 and 0.30 m/s A/D exceeds the 0.8 confidence limit (T2). At 0.22 and 0.35 m/s the cross-flow life is below 60 yr, and a fail stands over the unassessed in-line response [S].</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps the API outputs to 10 significant digits (an infinite life is written as null).</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>InLineResponse.maximum_amplitude(5, 1)</code> returned 0.0191, the amplitude at V<sub>Rd</sub> = 1.1 (the lower bound taken as the upper), while the peak over V<sub>R</sub> 1 to 5 is A<sub>Y,1</sub>/D = 0.1568. Reversed and non-finite bounds now raise ValueError [S, T].</li>
<li><b>F2, fixed.</b> <code>n_modes</code> given as a NumPy integer was refused as "must be a positive integer", unlike the beam functions (#6234). It is now accepted and stored as int [S, T].</li>
<li><b>F3, open.</b> <code>stability_parameter(True, 0.1)</code> accepts a bool as the mass ratio; <code>reduction_factors(None, 10)</code> raises TypeError, not ValueError. The workflow parser checks both inputs first, so only direct callers are affected [S].</li>
<li><b>F4, open.</b> The parser converts numeric strings (<code>dff: "3"</code>) but <code>long_riser.power_in_fraction</code> refuses them. Both refuse non-numeric text, so no wrong value results [S].</li>
<li><b>F5, open.</b> The cross-flow A/D curve is the screen's own simplification after DNV-RP-C205 Figure 9-3; the 2019 edition that defines the current curve is not held and the simplification is not checked against it [S].</li>
<li><b>F6, open.</b> The S-N table numbering follows one DNV-RP-C203 edition and the coefficients were verified in another; edition equivalence is unresolved, as the workflow states in its result [S].</li>
<li><b>F7, open.</b> The default of ten modes is a workflow choice; rule T4 escalates when the last mode has not cleared the lock-in bands, so too few modes cannot pass [S].</li>
<li>NOT_EVALUATED: sheared-current response (the screen uses the envelope), multi-mode interaction, wave-induced VIV, VIV suppression devices, wake interference, in-line response of a long riser, and any acceptance to DNV-RP-F204 or DNV-RP-F105 as a whole.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 and F4 should become a shared numeric check, as in <code>inputs._number</code>. F5 needs the DNV-RP-C205 (2019) copy; until then the cross-flow amplitude is a screening value. A fail or an escalation should go to a SHEAR7/VIVANA-class analysis with measured damping and the sheared profile.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source and the constants it holds, with their clause references; digests below.</li>
<li>[T] The test files named in section 6.</li>
<li>DNV-RP-C205 (October 2010) 9.1.7, 9.1.8, 9.6.3.2; DNV-RP-F105 (February 2006) 2.4.8, 4.1.8, 4.3.3 to 4.3.7, Tables 2-2 and 2-3, Figures 4-2 and 4-5; DNV-RP-C203 (October 2011) Table 2-2. Clause numbers only; no text is reproduced.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# VIV screening module report

The [module report](index.html) reviews `{PACKAGE}`, works a cross-flow
screen that fails (60 m pinned pipe, 0.22 m/s), a DNV-RP-F105 in-line screen
that passes (0.05 m/s) and the long-riser unit modal stress by hand, and sweeps
the current speed. It records two fixed defects and five open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_viv_screening_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_viv_screening_module_report.py` checks the hand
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
