# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: screening.py cable and flowline sizing (#7104)."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("screening.py",)
OUT = "docs/reports/modules/field_development_screening"
CHANGES = [{
    "revision": "A", "date": "2026-12-27",
    "change": (
        "Initial module report for field_development/screening.py: public API review of the "
        "API RP 14E erosional velocity, the conductor-loss-only cable screens and the two sizing "
        "sweeps, with an invented 300 kW, 690 V, 200 m cable (120 mm2 selected) and the module's "
        "own 300 m3/d, 2000 m flowline example (NPS 3 selected) worked by hand. No code change and "
        "no published value change; five open findings are recorded."
    ),
}, {
    "revision": "B", "date": "2026-12-29",
    "change": (
        "Limit the cable selection to the configured sizes and identify the oil velocity "
        "screen as an assumption. Both selections are unchanged. Rebuilds protect existing files."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    f"{PACKAGE}/data/screening_defaults.yml",
    f"{PACKAGE}/onshore_layout.py",
    "src/digitalmodel/materials/line_pipe.py",
    "tests/field_development/test_screening.py",
    "scripts/reports/build_field_development_screening_module_report.py",
    "tests/reporting/test_field_development_screening_module_report.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "load_screening_defaults": ("path (optional YAML path).",
                                "Defaults mapping; bundled data/screening_defaults.yml."),
    "erosional_velocity_api_rp_14e": ("density_kg_per_m3 [kg/m3, > 0]; c_factor [field units, > 0].",
                                      "Ve = C / sqrt(rho in lb/ft3) ft/s, converted to m/s."),
    "conductor_resistance_ohm_per_m": ("area_mm2 [mm2, > 0]; temperature_c [deg C]; material; materials.",
                                       "rho20 (1 + alpha20 (theta - 20)) / A [ohm/m]."),
    "cable_ampacity_screening": ("resistance [ohm/m]; max and ambient temperature [deg C]; lumped "
                                 "thermal resistance [K m/W].",
                                 "sqrt(dTheta / (R T)) [A]; dielectric and sheath losses set to zero."),
    "voltage_drop_three_phase_v": ("current [A, > 0]; length [m, >= 0]; R and X [ohm/m]; power factor (0, 1].",
                                   "sqrt(3) I L (R cos phi + X sin phi) [V]."),
    "size_cable": ("load_kw [kW]; line_voltage_v [V]; length_m [m]; power_factor; defaults.",
                   "Load current, configured subset of IEC 60228 sizes screened, smallest passing candidate."),
    "flowline_diameter_sweep": ("rate [m3/d]; length, elevation change, roughness [m]; density "
                                "[kg/m3]; viscosity [Pa s]; inlet and target pressure [kPa]; defaults.",
                                "Darcy-Weisbach and Swamee-Jain drop per NPS, arrival and erosional "
                                "screens, smallest passing size."),
    "sweep_layout_flowlines": ("layout (tracer or layout model); fluid and pressure inputs.",
                               "flowline_diameter_sweep per hydraulic connection in route order "
                               "(not worked in this report)."),
    "screening_report": ("results mapping; output path.",
                         "Deterministic one-page markdown (not worked in this report)."),
}
# [H] invented cable case; the flowline case is the module docstring example.
CABLE_CASE = {"load_kw": 300.0, "line_voltage_v": 690.0, "length_m": 200.0, "power_factor": 0.9}
FLOWLINE_CASE = {"rate_m3_per_day": 300.0, "length_m": 2000.0, "elevation_change_m": 15.0,
                 "roughness_m": 4.5e-5, "density_kg_per_m3": 850.0, "viscosity_pa_s": 2.0e-3,
                 "inlet_pressure_kpa": 2000.0, "target_arrival_pressure_kpa": 1500.0}


def plain(value):
    """JSON-ready copy: NumPy arrays to lists, class keys to strings."""
    if isinstance(value, dict):
        return {str(k): plain(v) for k, v in value.items()}
    if hasattr(value, "tolist"):
        return value.tolist()
    if isinstance(value, (list, tuple)):
        return [plain(v) for v in value]
    return value


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the two cases and the probes of section 7."""
    from digitalmodel.field_development import screening as s

    def number(value):
        return "nan" if isinstance(value, float) and math.isnan(value) else value

    cable = s.size_cable(**CABLE_CASE)
    flowline = s.flowline_diameter_sweep(**FLOWLINE_CASE)
    return {
        "cable_case": CABLE_CASE, "flowline_case": FLOWLINE_CASE,
        "cable": plain(cable), "flowline": plain(flowline),
        "probes": {
            "resistance_nan_area": number(s.conductor_resistance_ohm_per_m(float("nan"), 90.0)),
            "resistance_below_minus_234_5_c": s.conductor_resistance_ohm_per_m(95.0, -300.0),
            "ampacity_nan_temperature": number(s.cable_ampacity_screening(1.0e-4, float("nan"), 30.0, 3.5)),
            "voltage_drop_negative_reactance_v": s.voltage_drop_three_phase_v(100.0, 100.0, 1.0e-4, -5.0e-3, 0.8),
            "size_cable_empty_defaults_selected_mm2": s.size_cable(**CABLE_CASE, defaults={})["selected"]["size_mm2"],
        },
    }


def public_names():
    """Top-level public classes and functions of the core module, in file order."""
    names = []
    for module in CORE:
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        names += [n.name for n in tree.body
                  if isinstance(n, (ast.FunctionDef, ast.ClassDef)) and not n.name.startswith("_")]
    return names


def inventory_rows():
    """Bind the inventory to the core module's public definitions."""
    names = public_names()
    if set(names) != set(INVENTORY) or len(names) != len(INVENTORY):
        raise ValueError("Public API inventory has drifted from the core module")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    cab, fl, p = data["cable"], data["flowline"], data["probes"]
    cc, fc = data["cable_case"], data["flowline_case"]
    crow = {r["size_mm2"]: r for r in cab["candidates"]}
    frow = {r["nps"]: r for r in fl["candidates"]}
    c95, c120 = crow[95.0], crow[120.0]
    f2, f3 = frow[2.0], frow[3.0]

    def flag(ok):
        return "pass" if ok else "fail"

    cable_rows = "".join(
        f"<tr><td>{r['size_mm2']:g}</td><td>{r['resistance_ohm_per_m'] * 1e3:.5f}</td>"
        f"<td>{r['ampacity_a']:.1f}</td><td>{r['voltage_drop_v']:.2f}</td><td>{r['voltage_drop_pct']:.3f}</td>"
        f"<td>{flag(r['passes'])}</td></tr>"
        for r in cab["candidates"] if 70.0 <= r["size_mm2"] <= 150.0)
    flow_rows = "".join(
        f"<tr><td>{r['nps']:g}</td><td>{r['inner_diameter_m'] * 1e3:.2f}</td><td>{r['velocity_m_per_s']:.3f}</td>"
        f"<td>{r['dp_friction_kpa']:.1f}</td><td>{r['dp_elevation_kpa']:.1f}</td>"
        f"<td>{r['arrival_pressure_kpa']:.1f}</td><td>{flag(r['passes'])}</td></tr>"
        for r in fl["candidates"])
    r_coef = 1.7241e-8 * (1.0 + 3.93e-3 * 70.0)
    page = f"""<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: cable and flowline sizing screens</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: cable and flowline sizing screens</h1>
<p>Conductor-loss-only cable sizing and a Darcy-Weisbach flowline diameter sweep with an assumed velocity screen for single-phase oil. The examples use the public API of <code>screening.py</code>. Draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For an invented 300 kW, 690 V, 200 m three-phase feeder at power factor 0.9, <code>size_cable</code> selects {cab['selected']['size_mm2']:g} mm2 copper: the load current is {cab['current_a']:.1f} A, 95 mm2 fails on ampacity ({c95['ampacity_a']:.1f} A) and 120 mm2 passes with {c120['ampacity_a']:.1f} A and a {c120['voltage_drop_pct']:.3f} % drop against the 5 % limit. For the module's own 300 m3/d, 2000 m, +15 m oil flowline example, <code>flowline_diameter_sweep</code> selects NPS {fl['selected']['nps']:g} STD: NPS 2 arrives at {f2['arrival_pressure_kpa']:.1f} kPa against the 1500 kPa target and NPS 3 at {f3['arrival_pressure_kpa']:.1f} kPa. Both velocities fall below the assumed {fl['erosional_velocity_m_per_s']:.3f} m/s threshold, so arrival pressure governs. Both results equal the hand calculation in section 5 [H, S, T].</p>
<p>The cable thermal resistance (3.5 K m/W) and reactance (0.1 ohm/km) are screening assumptions, and the IEC and API values in <code>data/screening_defaults.yml</code> are not re-read against the standards here, so the sizes are screening aids and not rated designs. Five open findings on input refusals and defaults are recorded in section 8.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This report covers <code>screening.py</code> in <code>src/digitalmodel/field_development</code>, one of the follow-up groups listed for issue #7104. It reuses <code>onshore_layout.darcy_weisbach_pressure_drop</code> and the ASME B36.10M catalogue of <code>materials.line_pipe</code>; both are taken as reviewed inputs. <code>sweep_layout_flowlines</code> and <code>screening_report</code> are listed in the inventory but not worked here. No cable rating, multiphase flow or transient model is run.</p>
<h2 id="s3">3. Input basis</h2>
<p>Cable case [H]: {cc['load_kw']:g} kW, {cc['line_voltage_v']:g} V line to line, {cc['length_m']:g} m, power factor {cc['power_factor']:g}, copper. Flowline case [H] (the module docstring example): {fc['rate_m3_per_day']:g} m3/d, {fc['length_m']:g} m, elevation change +{fc['elevation_change_m']:g} m, roughness {fc['roughness_m']:g} m, density {fc['density_kg_per_m3']:g} kg/m3, viscosity {fc['viscosity_pa_s']:g} Pa s, inlet {fc['inlet_pressure_kpa']:g} kPa, target arrival {fc['target_arrival_pressure_kpa']:g} kPa. Constants come from <code>data/screening_defaults.yml</code>: copper rho20 1.7241e-8 ohm m and alpha20 3.93e-3 1/K, conductor limit 90 deg C, ambient 30 deg C, lumped thermal resistance 3.5 K m/W, reactance 1.0e-4 ohm/m, drop limit 5 %, RP 14E C = 100, candidate NPS 2 to 12 STD, grade B [S].</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>The bundled configuration screens a subset of IEC 60228 conductor sizes [S], {len(crow)} sizes from {min(crow):g} to {max(crow):g} mm2. Only these candidates enter the selection.</p>
<p>The API RP 14E two-phase correlation applies to gas-liquid flow [R]. Using it here is an assumed screening criterion for single-phase oil. A code limit for this oil service is not established.</p>
<p>Cable: I = P / (sqrt(3) U pf); for each configured size in ascending order, R(90) = rho20 (1 + alpha20 x 70) / A, ampacity = sqrt(60 / (R x 3.5)) and drop = sqrt(3) I L (R pf + X sin phi); the smallest size passing both screens is selected. Flowline: for each NPS ascending, v = Q / A, Re = rho v D / mu, Swamee-Jain f = 0.25 / [log10(e / 3.7D + 5.74 / Re^0.9)]^2, friction drop f (L/D) rho v^2 / 2, elevation drop rho g dz with g = 9.80665 m/s2; arrival = inlet - drop shall be at least the target and v at most the assumed Ve [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 2. Top-level public names of screening.py.</p>
<h2 id="s5">5. Worked example</h2>
<p>Cable current: 300 000 / (1.7320508 x 690 x 0.9) = {cab['current_a']:.3f} A. Resistance coefficient at 90 deg C: 1.7241e-8 x (1 + 3.93e-3 x 70) = {r_coef:.6e} ohm m. At 95 mm2, R = {r_coef:.6e} / 95e-6 = {c95['resistance_ohm_per_m'] * 1e3:.5f} ohm/km and ampacity sqrt(60 / ({c95['resistance_ohm_per_m']:.6e} x 3.5)) = {c95['ampacity_a']:.1f} A, below {cab['current_a']:.1f} A: fail. At 120 mm2, R = {c120['resistance_ohm_per_m'] * 1e3:.5f} ohm/km and ampacity {c120['ampacity_a']:.1f} A: pass. Its drop is 1.7320508 x {cab['current_a']:.2f} x 200 x ({c120['resistance_ohm_per_m']:.6e} x 0.9 + 1.0e-4 x 0.43589) = {c120['voltage_drop_v']:.2f} V, {c120['voltage_drop_pct']:.3f} % of 690 V, within 5 %: pass [H].</p>
<p>Assumed velocity threshold for single-phase oil, 850 kg/m3 = 850 x 0.3048^3 / 0.45359237 = {850 * 0.3048 ** 3 / 0.45359237:.4f} lb/ft3, Ve = 100 / sqrt({850 * 0.3048 ** 3 / 0.45359237:.4f}) = {fl['erosional_velocity_m_per_s'] / 0.3048:.4f} ft/s = {fl['erosional_velocity_m_per_s']:.4f} m/s [H].</p>
<p>NPS 2 STD, ID 2.067 in = 52.50 mm: Q = 300 / 86 400 = 3.4722e-3 m3/s, v = {f2['velocity_m_per_s']:.4f} m/s, Re = 850 x {f2['velocity_m_per_s']:.4f} x 0.05250 / 0.002 = {850 * f2['velocity_m_per_s'] * f2['inner_diameter_m'] / 0.002:.0f}. The friction drop is {f2['dp_friction_kpa']:.1f} kPa and the elevation drop 850 x 9.80665 x 15 = {f2['dp_elevation_kpa']:.1f} kPa, so arrival = 2000 - {f2['dp_friction_kpa']:.1f} - {f2['dp_elevation_kpa']:.1f} = {f2['arrival_pressure_kpa']:.1f} kPa, below 1500 kPa: fail. NPS 3 STD, ID 3.068 in = 77.93 mm: v = {f3['velocity_m_per_s']:.4f} m/s, friction drop {f3['dp_friction_kpa']:.1f} kPa, arrival {f3['arrival_pressure_kpa']:.1f} kPa: pass, and v is below Ve [H].</p>
<table><thead><tr><th>Size, mm2</th><th>R at 90 deg C, ohm/km</th><th>Ampacity, A</th><th>Drop, V</th><th>Drop, %</th><th>Screen</th></tr></thead><tbody>{cable_rows}</tbody></table>
<p class="caption">Table 3. Cable sweep from the API, 70 to 150 mm2 (load current {cab['current_a']:.1f} A).</p>
<table><thead><tr><th>NPS</th><th>ID, mm</th><th>Velocity, m/s</th><th>Friction drop, kPa</th><th>Elevation drop, kPa</th><th>Arrival, kPa</th><th>Screen</th></tr></thead><tbody>{flow_rows}</tbody></table>
<p class="caption">Table 4. Flowline sweep from the API (target 1500 kPa, assumed Ve {fl['erosional_velocity_m_per_s']:.3f} m/s).</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_screening_module_report.py</code> writes the constants out independently and checks the load current, the 95 and 120 mm2 rows, the erosional velocity and the NPS 2 and NPS 3 rows against the API replay and the committed <a href="results.json">results.json</a>. The NPS inside diameters are taken from ASME B36.10M (2.067 in and 3.068 in) rather than the catalogue. A misread thermal resistance must fail the oracle, the report must rebuild byte for byte and the manifest digests must match [T]. <code>tests/field_development/test_screening.py</code> covers the module's own contract [T]. The comparator is a hand calculation of the same formulas; no published sizing example is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Probe</th><th>API result</th></tr></thead><tbody>
<tr><td><code>conductor_resistance_ohm_per_m(nan, 90)</code></td><td>{esc(str(p['resistance_nan_area']))}</td></tr>
<tr><td><code>conductor_resistance_ohm_per_m(95, -300)</code></td><td>{p['resistance_below_minus_234_5_c']:.4e} ohm/m</td></tr>
<tr><td><code>cable_ampacity_screening(1e-4, nan, 30, 3.5)</code></td><td>{esc(str(p['ampacity_nan_temperature']))}</td></tr>
<tr><td><code>voltage_drop_three_phase_v(100, 100, 1e-4, -5e-3, 0.8)</code></td><td>{p['voltage_drop_negative_reactance_v']:.2f} V</td></tr>
<tr><td><code>size_cable(..., defaults={{}})</code></td><td>{p['size_cable_empty_defaults_selected_mm2']:g} mm2 (bundled defaults used)</td></tr>
</tbody></table>
<p class="caption">Table 5. API probes behind findings F1 to F4.</p>
<p><a href="results.json">results.json</a> keeps every candidate row of both sweeps.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, open.</b> <code>conductor_resistance_ohm_per_m</code> returns NaN for a NaN area (<code>area_mm2 &lt;= 0</code> is false for NaN) and a negative resistance below -234.5 deg C, where 1 + alpha20 (theta - 20) changes sign; it refuses neither [T].</li>
<li><b>F2, open.</b> <code>cable_ampacity_screening</code> returns NaN for a NaN temperature: the <code>delta_theta &lt;= 0</code> refusal is false for NaN [T].</li>
<li><b>F3, open.</b> <code>voltage_drop_three_phase_v</code> accepts a negative reactance (its check is <code>isfinite(v) and True</code>) and returns a negative drop, which then passes the percent limit; the docstring assumes a lagging power factor [S, T].</li>
<li><b>F4, open.</b> <code>size_cable</code> and <code>flowline_diameter_sweep</code> read <code>defaults or load_screening_defaults()</code>, so an empty mapping is replaced by the bundled file without notice [S, T].</li>
<li><b>F5, open.</b> The thermal resistance 3.5 K m/W and reactance 1.0e-4 ohm/m are screening assumptions with no source; the copper and aluminium constants (IEC 60228 / IEC 60287-1-1 Table 1), the 90 deg C XLPE limit (IEC 60502), the 5 % planning limit (IEC 60364-5-52 Annex G) and C = 100 (API RP 14E, 5th ed., 1991, 2.5a) are cited in the YAML but not re-read here, because the standards are not held [S].</li>
<li>NOT_EVALUATED: <code>sweep_layout_flowlines</code> rate resolution and <code>screening_report</code> text; AC skin and proximity effects; dielectric and sheath losses; multiphase flow; sand and corrosion C factors.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F1 to F4 are small refusal changes, each with a test. A cited thermal-resistance build-up and vendor reactance should replace the lumped values before a size is quoted. The remaining #7104 groups include the layout and schematic modules, <code>benchmarks.py</code> and the subsea modules.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Invented cable inputs, the module docstring flowline inputs and the arithmetic in section 5.</li>
<li>[R] <a href="https://www.bsee.gov/sites/bsee.gov/files/tap-technical-assessment-program/131ae.pdf#page=8">Technical report hosted by BSEE, PDF p. 8</a>, scope of the two-phase velocity correlation.</li>
<li>[S] Module source and defaults file; digests below.</li>
<li>[T] The test files named in section 6 and the probes in Table 5.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>"""
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: cable and flowline sizing screens

The [module report](index.html) reviews
`src/digitalmodel/field_development/screening.py`: conductor-loss-only cable
sizing over the configured subset of IEC 60228 sizes and a Darcy-Weisbach
flowline diameter sweep. The API RP 14E two-phase correlation supplies an
assumed screening criterion for single-phase oil. The report checks a 300 kW
cable and the flowline example by hand and through the public API.
The lumped cable thermal resistance and reactance are not established
against a published source.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_screening_module_report.py --output-dir docs/reports/modules/field_development_screening
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
Use a directory with no conflicting files or an intact previous build.
`tests/reporting/test_field_development_screening_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
"""


def _manifest(directory, names, sources):
    return json_text({
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "sources": sources,
        "artifacts": {n: hashlib.sha256((directory / n).read_bytes()).hexdigest() for n in names},
    })


def _check_destination(directory, names):
    """Allow unused targets or a complete, unedited build of this report."""
    manifest = directory / "manifest.json"
    targets = [manifest, *(directory / name for name in names)]
    if directory.is_symlink() or any(path.is_symlink() for path in targets):
        raise ValueError("Report targets cannot be symbolic links")
    if not any(path.exists() for path in targets):
        return
    if any(not path.is_file() or path.stat().st_nlink != 1 for path in targets):
        raise ValueError("Incomplete report or unsafe output file")
    # Recover the previous source hashes so source edits can trigger a rebuild.
    page = (directory / "index.html").read_text(encoding="utf-8")
    sources = dict(re.findall(
        r"<li><code>([^<]+)</code>; SHA-256: <code>([0-9a-f]{64})</code></li>", page))
    if (sources.keys() != set(SOURCES)
            or manifest.read_bytes() != _manifest(directory, names, sources).encode("utf-8")):
        raise ValueError("Refusing to overwrite unrelated or edited report files")


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    if not str(output_dir).strip():
        raise ValueError("--output-dir cannot be blank")
    output_dir = Path(output_dir)
    data = calculate()
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
    _check_destination(output_dir, outputs)
    output_dir.mkdir(parents=True, exist_ok=True)
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    sources = {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in SOURCES}
    (output_dir / "manifest.json").write_text(
        _manifest(output_dir, outputs, sources), encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", required=True)
    try:
        build(parser.parse_args().output_dir)
    except ValueError as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    main()
