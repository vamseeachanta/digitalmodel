# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the seismic module report, core response and spectra modules (#7124)."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/seismic"
OUT = "docs/reports/modules/seismic"
CORE = ("sdof.py", "spectrum.py", "design_spectra.py")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the core of the seismic package (sdof, spectrum, "
        "design_spectra): code review, hand-calculated worked example and a ground-type "
        "sweep. intensity_measures returned D5-95 = 0.0 s for a non-zero record whose "
        "squared samples underflow, and an infinite Arias intensity with D5-95 = 0.0 s "
        "when they overflow; the Husid curve is now built from the record scaled by its "
        "peak and an Arias intensity outside the float range is refused. Text and "
        "boolean inputs to integrate_sdof, elastic_response_spectrum and "
        "intensity_measures were cast to numbers (True read as a 1 s period or "
        "critical damping) and are now refused."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": (
        "Housner intensity now refines the period grid locally to resolve "
        "resonance between the initial samples."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in ("__init__.py",) + CORE] + [
    "src/digitalmodel/common/validate.py",
    "scripts/reports/build_seismic_module_report.py",
    "tests/reporting/test_seismic_module_report.py",
    "tests/seismic/test_review_findings_7124.py",
    "tests/seismic/test_sdof.py",
    "tests/seismic/test_spectrum.py",
    "tests/seismic/test_design_spectra.py",
    "tests/seismic/test_ec8_spectrum.py",
    "tests/seismic/test_iso19901_spectrum.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "SDOFResult": ("-", "Time [s], relative displacement [m], velocity [m/s], acceleration [m/s²] and absolute acceleration [m/s²]."),
    "integrate_sdof": ("Uniform time [s]; ground acceleration [m/s²]; period T [s]; damping ratio [-]; mass [kg]; initial u [m], v [m/s].", "SDOFResult by the Newmark average-acceleration step."),
    "STANDARD_GRAVITY_M_S2": ("-", "9.80665 m/s², the CGPM (1901) conventional value."),
    "HOUSNER_PERIODS_S": ("-", "Initial grid of 241 periods from 0.1 s to 2.5 s at 0.01 s."),
    "ResponseSpectrum": ("-", "Period [s], damping [-], SD [m], PSV [m/s], PSA [m/s²], SA [m/s²]."),
    "elastic_response_spectrum": ("Time [s]; acceleration [m/s²]; periods [s]; damping ratio [-].", "ResponseSpectrum; refuses dt above T/10."),
    "IntensityMeasures": ("-", "PGA [m/s²], Arias intensity [m/s], CAV [m/s], D5-95 [s]."),
    "intensity_measures": ("Time [s]; acceleration [m/s²]; gravity [m/s²].", "IntensityMeasures from the unfiltered record."),
    "housner_spectrum_intensity": ("Time [s]; acceleration [m/s²]; damping ratio [-].", "Housner SI [m], PSV integrated over 0.1 s to 2.5 s. Bisect each initial interval at least twice. Limit the larger frequency gap to one quarter of the greater of inverse record duration and damping ratio times midpoint frequency. Refine intervals with large local changes. Require the sum of absolute area changes across all intervals to be at most 0.1% of the total area. These sampling rules are numerical assumptions. Refuse if still unconverged after 12 bisections per path."),
    "DesignSpectrum": ("-", "Period [s], Sa [g], T0, TS, TL [s]."),
    "asce7_design_spectrum": ("Periods [s]; SDS [g]; SD1 [g]; TL [s].", "ASCE 7 two-period design spectrum."),
    "Ec8Spectrum": ("-", "Period [s], Se [g], S, TB, TC, TD [s], eta."),
    "ec8_elastic_spectrum": ("Periods [s], 0 to 4 s; ag [g]; ground type A to E; type 1 or 2; damping [%].", "EN 1998-1 horizontal elastic spectrum."),
    "Iso19901Spectrum": ("-", "Period [s], horizontal and vertical Sa [g], T0 [s], damping factor D."),
    "iso19901_site_spectrum": ("Periods [s]; Sa,map(0.2), Sa,map(1.0) [g]; Ca, Cv; damping [%], 0 to 100 exclusive.", "ISO 19901-2 simplified offshore site spectrum."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a site or design.
INPUTS = {
    "step": {"dt_s": 0.005, "samples": 401, "ground_acceleration_m_s2": 1.0,
             "natural_period_s": 1.0, "damping_ratio": 0.05},
    "record": {"dt_s": 0.01, "samples": 1001, "ground_acceleration_m_s2": 2.0},
    "asce7": {"sds_g": 1.0, "sd1_g": 0.6, "long_period_tl_s": 8.0,
              "periods_s": [0.0, 0.06, 0.12, 0.3, 0.6, 1.0, 8.0, 10.0]},
    "ec8": {"ag_g": 0.3, "ground_type": "C", "spectrum_type": 1,
            "periods_s": [0.0, 0.1, 0.2, 0.6, 1.0, 2.0, 3.0, 4.0]},
    "ec8_damped_percent": 10.0,
    "sweep_periods_s": [0.0, 0.5, 1.0, 2.0],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def floats(values):
    return [float(v) for v in values]


def calculate():
    """Call the public API on the synthetic inputs."""
    import numpy as np

    from digitalmodel.seismic.design_spectra import asce7_design_spectrum, ec8_elastic_spectrum
    from digitalmodel.seismic.sdof import integrate_sdof
    from digitalmodel.seismic.spectrum import elastic_response_spectrum, intensity_measures

    i = INPUTS
    s = i["step"]
    time = np.arange(s["samples"]) * s["dt_s"]
    ground = np.full_like(time, s["ground_acceleration_m_s2"])
    undamped = integrate_sdof(time, ground, natural_period_s=s["natural_period_s"])
    spec0 = elastic_response_spectrum(time, ground, [s["natural_period_s"]], damping_ratio=0.0)
    spec5 = elastic_response_spectrum(time, ground, [s["natural_period_s"]],
                                      damping_ratio=s["damping_ratio"])
    r = i["record"]
    rec_t = np.arange(r["samples"]) * r["dt_s"]
    im = intensity_measures(rec_t, np.full_like(rec_t, r["ground_acceleration_m_s2"]))
    a = i["asce7"]
    asce = asce7_design_spectrum(a["periods_s"], sds_g=a["sds_g"], sd1_g=a["sd1_g"],
                                 long_period_tl_s=a["long_period_tl_s"])
    e = i["ec8"]
    ec8 = ec8_elastic_spectrum(e["periods_s"], ag_g=e["ag_g"], ground_type=e["ground_type"],
                               spectrum_type=e["spectrum_type"])
    ec8_10 = ec8_elastic_spectrum([0.3], ag_g=e["ag_g"], ground_type=e["ground_type"],
                                  damping_percent=i["ec8_damped_percent"])
    sweep = []
    for kind in (1, 2):
        for ground_type in "ABCDE":
            sp = ec8_elastic_spectrum(i["sweep_periods_s"], ag_g=e["ag_g"],
                                      ground_type=ground_type, spectrum_type=kind)
            sweep.append({"spectrum_type": kind, "ground_type": ground_type,
                          "soil_factor": sp.soil_factor, "tb_s": sp.tb_s, "tc_s": sp.tc_s,
                          "td_s": sp.td_s, "se_g": floats(sp.sa_g)})
    return {
        "inputs": i,
        "worked": {
            "step_undamped_min_displacement_m": float(undamped.relative_displacement_m.min()),
            "step_undamped_final_displacement_m": float(undamped.relative_displacement_m[-1]),
            "step_undamped_sd_m": float(spec0.sd_m[0]),
            "step_undamped_psa_m_s2": float(spec0.psa_m_s2[0]),
            "step_undamped_sa_m_s2": float(spec0.sa_m_s2[0]),
            "step_damped_sd_m": float(spec5.sd_m[0]),
            "step_damped_psa_m_s2": float(spec5.psa_m_s2[0]),
            "pga_m_s2": im.pga_m_s2,
            "arias_intensity_m_s": im.arias_intensity_m_s,
            "cav_m_s": im.cav_m_s,
            "d5_95_s": im.significant_duration_5_95_s,
            "asce7_sa_g": floats(asce.sa_g), "asce7_t0_s": asce.t0_s, "asce7_ts_s": asce.ts_s,
            "ec8_sa_g": floats(ec8.sa_g), "ec8_eta": ec8.eta,
            "ec8_10pct_sa_g": float(ec8_10.sa_g[0]), "ec8_10pct_eta": ec8_10.eta,
        },
        "ground_sweep": sweep,
    }


def public_names():
    """Module-level public names defined in the core modules, in file order."""
    names = []
    for module in CORE:
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        for node in tree.body:
            if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
                found = [node.name]
            elif isinstance(node, ast.Assign):
                found = [t.id for t in node.targets if isinstance(t, ast.Name)]
            else:
                found = []
            names += [n for n in found if not n.startswith("_")]
    return names


def inventory_rows():
    """Bind the inventory to the public names the core modules define."""
    names = public_names()
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from the core modules")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def f3(v):
    return f"{v:.3f}"


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w = data["inputs"], data["worked"]
    s, a, e = i["step"], i["asce7"], i["ec8"]
    omega = 2.0 * math.pi / s["natural_period_s"]
    theta = 2.0 * math.atan(omega * s["dt_s"] / 2.0)
    static = s["ground_acceleration_m_s2"] / omega ** 2
    zeta = s["damping_ratio"]
    damped_factor = 1.0 + math.exp(-math.pi * zeta / math.sqrt(1.0 - zeta * zeta))
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    asce_rows = "".join(
        f"<tr><td>{t:.2f}</td><td>{v:.4f}</td></tr>" for t, v in zip(a["periods_s"], w["asce7_sa_g"]))
    ec8_rows = "".join(
        f"<tr><td>{t:.2f}</td><td>{v:.5f}</td></tr>" for t, v in zip(e["periods_s"], w["ec8_sa_g"]))
    sweep_rows = "".join(
        f"<tr><td>{p['spectrum_type']}</td><td>{p['ground_type']}</td><td>{p['soil_factor']:.2f}</td>"
        f"<td>{p['tb_s']:.2f}</td><td>{p['tc_s']:.2f}</td><td>{p['td_s']:.1f}</td>"
        + "".join(f"<td>{v:.4f}</td>" for v in p["se_g"]) + "</tr>" for p in data["ground_sweep"])
    sweep_head = "".join(f"<th>Se({t:g} s) [g]</th>" for t in i["sweep_periods_s"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Seismic module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Seismic module report</h1>
<p>Linear SDOF response, elastic response spectrum, ground-motion intensity measures and code design spectra (ASCE 7 two-period, EN 1998-1 elastic); draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a 1.0 m/s² step of ground acceleration on an undamped 1.0 s oscillator, <code>integrate_sdof</code> reproduces the closed-form solution of its own average-acceleration recurrence to 1e-12 m, and the spectral displacement is {w['step_undamped_sd_m']:.6f} m against the continuous value 2 a / &omega;² = {2 * static:.6f} m; with 5 % damping the peak is {w['step_damped_psa_m_s2'] / s['ground_acceleration_m_s2']:.5f} times the static value against the continuous {damped_factor:.5f} [H, T]. A constant 2.0 m/s² record of 10 s gives Arias intensity {w['arias_intensity_m_s']:.4f} m/s, CAV {w['cav_m_s']:.3f} m/s and D5-95 {w['d5_95_s']:.3f} s, each equal to the hand value. The ASCE 7 and EN 1998-1 spectra match the branch formulas at every corner period of section 5 [H].</p>
<p>The code review found two defects, now fixed. <code>intensity_measures</code> returned D5-95 = 0.0 s for a non-zero record whose squared samples underflow and an infinite Arias intensity when they overflow; the Husid curve is now built from the record scaled by its peak, and an Arias intensity outside the float range is refused. Text and boolean inputs to <code>integrate_sdof</code>, <code>elastic_response_spectrum</code> and <code>intensity_measures</code> were cast to numbers (<code>True</code> read as a 1 s period or as critical damping) and are now refused. Four further findings are in section 8. The ASCE 7 and EN 1998-1 clause bases are as the module states them, not checked against the publisher copies.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds strong-motion utilities: an ASCII accelerogram reader, baseline correction, linear SDOF and MDOF response, an inelastic SDOF, elastic and code design spectra, intensity measures, and 1-D site response [S]. This report covers the core response and spectra modules <code>sdof.py</code>, <code>spectrum.py</code> and <code>design_spectra.py</code>. The package <code>__all__</code> exports only the reader; the inventory is bound to the public names these three modules define. The reader, <code>baseline</code>, <code>mdof</code>, <code>inelastic</code>, <code>elastic_layer</code>, <code>site_response</code> and the <code>response_spectrum</code> workflow are listed on issue #7124 as follow-up reports.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. Code coefficients are those the module holds, with the clause it names [S]; no value is added by this report.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Step record: dt; samples; ground acceleration</td><td>{s['dt_s']:.3f}; {s['samples']}; {s['ground_acceleration_m_s2']:.1f}</td><td>s; -; m/s²</td><td>[H]</td></tr>
<tr><td>Oscillator period; damping</td><td>{s['natural_period_s']:.1f}; 0 and {zeta:.2f}</td><td>s; -</td><td>[H]</td></tr>
<tr><td>Intensity record: dt; samples; constant acceleration</td><td>{i['record']['dt_s']:.2f}; {i['record']['samples']}; {i['record']['ground_acceleration_m_s2']:.1f}</td><td>s; -; m/s²</td><td>[H]</td></tr>
<tr><td>Standard gravity</td><td>9.80665</td><td>m/s²</td><td>[S] CGPM (1901) conventional value</td></tr>
<tr><td>ASCE 7: SDS; SD1; TL</td><td>{a['sds_g']:.1f}; {a['sd1_g']:.1f}; {a['long_period_tl_s']:.1f}</td><td>g; g; s</td><td>[H]; spectrum form ASCE/SEI 7-16 Sec. 11.4.6, Fig. 11.4-1, as the module states, to verify</td></tr>
<tr><td>EN 1998-1: ag; ground type; spectrum type</td><td>{e['ag_g']:.1f}; {e['ground_type']}; {e['spectrum_type']}</td><td>g; -; -</td><td>[H]</td></tr>
<tr><td>EN 1998-1 Type 1, ground C: S; TB; TC; TD</td><td>1.15; 0.20; 0.6; 2.0</td><td>-; s; s; s</td><td>[S] EN 1998-1:2004 Table 3.2 recommended values, as the module states, to verify; a National Annex may set others</td></tr>
<tr><td>EN 1998-1 damping correction floor</td><td>0.55</td><td>-</td><td>[S] EN 1998-1:2004 Eq. 3.6, as the module states, to verify</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>SDOF: u'' + 2&zeta;&omega;u' + &omega;²u = -a<sub>g</sub>, &omega; = 2&pi;/T, by the Newmark average-acceleration step (&gamma; = 1/2, &beta; = 1/4). Spectrum: SD = max|u|, PSV = &omega; SD, PSA = &omega;² SD, SA = max|u'' + a<sub>g</sub>|; dt above T/10 is refused. Arias intensity I<sub>a</sub> = &pi;/(2g) &int;a<sub>g</sub>² dt; CAV = &int;|a<sub>g</sub>| dt; D5-95 between 5 % and 95 % of the final Husid value; trapezoidal rule throughout. ASCE 7: T0 = 0.2 SD1/SDS, TS = SD1/SDS; Sa = SDS(0.4 + 0.6 T/T0), SDS, SD1/T, SD1 TL/T² by branch. EN 1998-1: &eta; = max(&radic;(10/(5 + &xi;)), 0.55); Se = ag S (1 + T/TB (2.5&eta; - 1)), 2.5 ag S &eta;, &times; TC/T, &times; TC TD/T² by branch, to 4 s [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of <code>sdof.py</code>, <code>spectrum.py</code> and <code>design_spectra.py</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p><b>Step on an undamped oscillator.</b> &omega; = 2&pi; rad/s, &omega;h = {omega * s['dt_s']:.6f}. The average-acceleration recurrence advances the free response by &theta; = 2 atan(&omega;h/2) = {theta:.8f} rad per step with no amplitude change, so from rest u<sub>n</sub> = -(a/&omega;²)(1 - cos n&theta;), with a/&omega;² = {static:.6f} m. The public API gives a minimum displacement of {w['step_undamped_min_displacement_m']:.6f} m and SD = {w['step_undamped_sd_m']:.6f} m; PSA = {w['step_undamped_psa_m_s2']:.6f} m/s² and SA = {w['step_undamped_sa_m_s2']:.6f} m/s², both against the continuous 2a = 2.000000 m/s² [H]. The comparator is the closed form of the same discrete scheme (a representation check), and the continuous solution (a sampling check); neither is a cross-solver or physical validation.</p>
<p><b>Step with 5 % damping.</b> Continuous peak 1 + exp(-&pi;&zeta;/&radic;(1 - &zeta;²)) = {damped_factor:.6f} times a/&omega;²; the API gives PSA / a = {w['step_damped_psa_m_s2'] / s['ground_acceleration_m_s2']:.6f}, a relative difference of {abs(w['step_damped_psa_m_s2'] / s['ground_acceleration_m_s2'] / damped_factor - 1.0):.1e} at T/dt = 200 [H].</p>
<p><b>Intensity measures.</b> Constant 2.0 m/s² over 10 s: I<sub>a</sub> = &pi;/(2 &times; 9.80665) &times; 4 &times; 10 = {w['arias_intensity_m_s']:.6f} m/s; CAV = 2 &times; 10 = {w['cav_m_s']:.3f} m/s; the Husid curve is linear, so D5-95 = 0.9 &times; 10 = {w['d5_95_s']:.3f} s; PGA = {w['pga_m_s2']:.3f} m/s² [H].</p>
<p><b>ASCE 7.</b> T0 = 0.2 &times; 0.6 / 1.0 = {w['asce7_t0_s']:.3f} s, TS = 0.6 / 1.0 = {w['asce7_ts_s']:.3f} s. Sa(0) = 0.4; Sa(0.06) = 1.0 (0.4 + 0.6 &times; 0.5) = 0.7; plateau 1.0 to 0.6 s; Sa(1.0) = 0.6; Sa(8.0) = 0.075; Sa(10.0) = 0.6 &times; 8 / 100 = 0.048 g [H].</p>
<table><thead><tr><th>T [s]</th><th>Sa [g]</th></tr></thead><tbody>{asce_rows}</tbody></table>
<p class="caption">Table 4. ASCE 7 two-period spectrum from the public API, SDS = 1.0 g, SD1 = 0.6 g, TL = 8 s.</p>
<p><b>EN 1998-1, Type 1, ground C, ag = 0.3 g, 5 %.</b> &eta; = 1; plateau 2.5 &times; 0.3 &times; 1.15 = 0.8625 g; Se(0) = 0.345 g; Se(0.1) = 0.345 (1 + 0.5 &times; 1.5) = 0.60375 g; Se(1.0) = 0.8625 &times; 0.6 = 0.5175 g; Se(3.0) = 0.8625 &times; 0.6 &times; 2 / 9 = 0.115 g. At 10 % damping &eta; = &radic;(10/15) = {w['ec8_10pct_eta']:.6f} and the plateau is {w['ec8_10pct_sa_g']:.6f} g [H].</p>
<table><thead><tr><th>T [s]</th><th>Se [g]</th></tr></thead><tbody>{ec8_rows}</tbody></table>
<p class="caption">Table 5. EN 1998-1 elastic spectrum from the public API, Type 1, ground type C, ag = 0.3 g, 5 % damping.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/seismic/</code> holds 634 tests on main for the package; <code>test_sdof.py</code>, <code>test_spectrum.py</code>, <code>test_design_spectra.py</code>, <code>test_ec8_spectrum.py</code> and <code>test_iso19901_spectrum.py</code> cover the three core modules. <code>tests/seismic/test_review_findings_7124.py</code> pins the two fixes. <code>tests/reporting/test_seismic_module_report.py</code> repeats the hand oracle of section 5 on the committed <a href="results.json">results.json</a>, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is hand arithmetic and closed-form solutions; no recorded accelerogram, second implementation or published spectrum is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Type</th><th>Ground</th><th>S [-]</th><th>TB [s]</th><th>TC [s]</th><th>TD [s]</th>{sweep_head}</tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 6. EN 1998-1 elastic spectrum by ground type, ag = 0.3 g, 5 % damping, recommended S, TB, TC and TD as the module holds them.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>intensity_measures</code> on a constant record of 1e-200 m/s² returned D5-95 = 0.0 s (hand value 9.0 s), and on 1e200 m/s² an infinite Arias intensity with D5-95 = 0.0 s. The Husid curve is now built from the record scaled by its peak; an Arias intensity outside the float range raises ValueError [S, T].</li>
<li><b>F2, fixed.</b> <code>integrate_sdof(natural_period_s="1.0")</code>, <code>damping_ratio=True</code>, <code>elastic_response_spectrum(periods_s=["1.0"])</code> or <code>[True]</code>, and text or boolean samples to <code>intensity_measures</code> were cast to numbers; they now raise, as <code>housner_spectrum_intensity</code> and the design spectra already did [S, T].</li>
<li><b>F3, open.</b> <code>elastic_response_spectrum</code> checks dt &le; T/10 on the first interval only; a non-uniform record is refused later by <code>integrate_sdof</code>, so the message names uniformity, not the step limit [S].</li>
<li><b>F4, open.</b> <code>intensity_measures</code> accepts a non-uniform time vector, while the spectra require a uniform one; a record that passes one may fail the other [S].</li>
<li><b>F5, open.</b> The ASCE 7-16 and EN 1998-1:2004 clause bases, the EN 1998-1 recommended S, TB, TC and TD, and the 0.55 damping floor are stated in the module as not checked against the standard text; they are screening values until checked against the publisher copies [S].</li>
<li><b>F6, open.</b> CAV is computed without the 0.025 g threshold of the standardised CAV, as the module states; it is not the CAV of later EPRI screening criteria [S].</li>
<li>NOT_EVALUATED: site-specific hazard, National Annex values, ASCE 7-22 multi-period spectra, vertical spectra, spectral matching, record processing and filtering, nonlinear response, and any code acceptance of a design.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F5 needs the publisher copies; until then the code spectra are screening values. F3 and F4 are recommended to become one shared record check for the package. The modules outside this report's core are recommended to follow as separate reports (listed on #7124).</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source, its docstrings and their cited references (Chopra, Dynamics of Structures, 4th ed., 2012, Ch. 6; Arias 1970; EPRI NP-5930, 1988; Trifunac and Brady 1975; Housner 1952; ASCE/SEI 7-16 Sec. 11.4.6; EN 1998-1:2004 cl. 3.2.2.2); digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h3>Continual improvement</h3>
<p>Check the period integration against independent fine grids over a wider range of record lengths and damping ratios.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Seismic module report

The [module report](index.html) reviews the core of `{PACKAGE}`
(`sdof.py`, `spectrum.py`, `design_spectra.py`), works a step-loaded
oscillator, the intensity measures of a constant record, an ASCE 7
two-period spectrum and an EN 1998-1 elastic spectrum by hand, and sweeps
the EN 1998-1 ground types. It records two fixed defects and four open
findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_seismic_module_report.py --output-dir {OUT}
```

The builder uses the standard library, NumPy and the public package only. It
writes `index.html`, `results.json`, `changes.json`, `README.md` and
`manifest.json`. `tests/reporting/test_seismic_module_report.py` checks the
hand calculation against `results.json`, a byte-identical rebuild and the
manifest.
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
