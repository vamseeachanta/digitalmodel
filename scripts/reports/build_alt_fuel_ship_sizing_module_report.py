# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the alt_fuel_ship_sizing module report: tonnage and sail forces (#7115)."""

import argparse
import ast
from dataclasses import asdict
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/alt_fuel_ship_sizing"
OUT = "docs/reports/modules/alt_fuel_ship_sizing"
SCOPE = ("tonnage", "sail_forces")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the tonnage and sail_forces modules: code review, "
        "hand-calculated worked example (ITC 1969 gross and net tonnage without and with "
        "passengers and with the Reg 4 floors; apparent wind and sail forces) and a true "
        "wind angle sweep. tonnage took NaN, infinite, fractional and bool passenger "
        "counts (NaN gave NT NaN); they must now be nonnegative integers. apparent_wind "
        "and sail_forces_apparent returned NaN or infinite forces for non-finite inputs "
        "and now refuse them."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in (
    "__init__.py", "tonnage.py", "sail_forces.py", "wind_assist.py", "docs/agent-pack.md")] + [
    "src/digitalmodel/naval_architecture/tonnage.py",
    "scripts/reports/build_alt_fuel_ship_sizing_module_report.py",
    "tests/reporting/test_alt_fuel_ship_sizing_module_report.py",
    "tests/naval_architecture/test_alt_fuel_review_7115.py",
    "tests/naval_architecture/test_tonnage.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "TonnageResult": ("-", "GT, NT, K1, K2, K3, (4d/3D)^2, cargo and passenger terms, floor flags."),
    "gross_tonnage": ("Total enclosed volume V [m3].", "GT = (0.2 + 0.02 log10 V) V, ITC 1969 Annex I Reg 3."),
    "tonnage": ("V, Vc [m3]; d, D [m]; N1, N2 (nonnegative integers).", "TonnageResult with the Reg 4 provisos."),
    "SailCoefficients": ("Rig, AWA [deg], CL, CD, source.", "Polar, interpolated linearly; an angle outside the polar is refused."),
    "ApparentWind": ("-", "AWS [m/s] and AWA [deg off the bow]."),
    "SailForces": ("-", "Lift, drag, thrust, side force [N] and heeling moment [N m]."),
    "apparent_wind": ("V, TWS [m/s]; TWA [deg].", "Apparent wind from the velocity triangle."),
    "sail_forces_apparent": ("Polar; area [m2]; AWS [m/s]; AWA [deg]; rho [kg/m3]; z_ce [m].", "SailForces on ship axes."),
    "sail_forces_true": ("Polar; area; V; TWS; TWA; rho; z_ce.", "SailForces via the apparent wind."),
    "thrust_per_area_table": ("Polar; AWS list; AWA list; rho.", "Thrust per m2 of sail [N/m2]."),
    "thrust_matrix_from_sail": ("Polar; area; V; TWS list; TWA list; rho.", "ThrustMatrix [kN] for one ship speed."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a product or design.
TONNAGE_CASES = {
    "cargo_ship": [50000.0, 30000.0, 10.0, 15.0, 0, 0],
    "with_passengers": [50000.0, 30000.0, 10.0, 15.0, 100, 200],
    "floors": [50000.0, 5000.0, 4.0, 15.0, 0, 0],
}
POLAR = {"rig": "synthetic rig", "awa_deg": [0.0, 30.0, 60.0, 90.0, 120.0, 150.0, 180.0],
         "cl": [0.0, 1.2, 1.6, 1.5, 1.0, 0.5, 0.0], "cd": [0.1, 0.2, 0.3, 0.5, 0.8, 1.0, 1.1],
         "source": "synthetic polar for this report; not a rig"}
SAIL = {"area_m2": 1000.0, "ship_speed_mps": 6.0, "tws_mps": 10.0, "twa_deg": 90.0,
        "air_density_kg_m3": 1.225, "centre_of_effort_m": 30.0}
SWEEP_TWA = [0.0, 30.0, 60.0, 90.0, 120.0, 150.0, 180.0]


def sig(value, digits=10):
    """Round floats to 10 significant digits; the hand checks use 1e-9."""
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


def calculate():
    """Call the public API on the synthetic inputs."""
    import digitalmodel.alt_fuel_ship_sizing as af

    polar = af.SailCoefficients.from_lists(**POLAR)
    s = SAIL

    def forces(twa):
        return asdict(af.sail_forces_true(polar, s["area_m2"], s["ship_speed_mps"], s["tws_mps"], twa,
                                          s["air_density_kg_m3"], s["centre_of_effort_m"]))
    return sig({
        "inputs": {"tonnage_cases": TONNAGE_CASES, "polar": POLAR, "sail": SAIL, "sweep_twa_deg": SWEEP_TWA},
        "tonnage": {k: asdict(af.tonnage(*v)) for k, v in TONNAGE_CASES.items()},
        "apparent_wind": asdict(af.apparent_wind(s["ship_speed_mps"], s["tws_mps"], s["twa_deg"])),
        "sail_forces": forces(s["twa_deg"]),
        "twa_sweep": [{"twa_deg": twa, **forces(twa)} for twa in SWEEP_TWA],
    })


def scope_names():
    """Declared public names imported from the modules in scope, and the rest."""
    tree = ast.parse((ROOT / PACKAGE / "__init__.py").read_text(encoding="utf-8"))
    imported, declared = [], []
    for node in tree.body:
        if isinstance(node, ast.ImportFrom) and node.module.rsplit(".", 1)[-1] in SCOPE:
            imported += [a.name for a in node.names]
        if isinstance(node, ast.Assign) and any(isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            declared = [e.value for e in node.value.elts]
    return [n for n in declared if n in imported], [n for n in declared if n not in imported]


def inventory_rows():
    """Bind the inventory to the package's declared names from the modules in scope."""
    names, _ = scope_names()
    if set(names) != set(INVENTORY):
        raise ValueError(f"Public API inventory has drifted: {sorted(set(names) ^ set(INVENTORY))}")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    t = data["tonnage"]
    c, p, f = t["cargo_ship"], t["with_passengers"], t["floors"]
    aw, sf = data["apparent_wind"], data["sail_forces"]
    _, rest = scope_names()
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(q)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / q).read_bytes()).hexdigest()}</code></li>"
        for q in SOURCES)
    ton_rows = "".join(
        f"<tr><td>{esc(k.replace('_', ' '))}</td><td>{TONNAGE_CASES[k][0]:.0f}; {TONNAGE_CASES[k][1]:.0f}</td>"
        f"<td>{TONNAGE_CASES[k][2]:.1f}; {TONNAGE_CASES[k][3]:.1f}</td><td>{TONNAGE_CASES[k][4]}; {TONNAGE_CASES[k][5]}</td>"
        f"<td>{v['gross_tonnage']:.2f}</td><td>{v['draught_depth_factor']:.6f}</td><td>{v['cargo_term']:.2f}</td>"
        f"<td>{v['passenger_term']:.2f}</td><td>{v['net_tonnage']:.2f}</td>"
        f"<td>{'yes' if v['cargo_term_floor_applied'] else 'no'}; {'yes' if v['nt_floor_applied'] else 'no'}</td></tr>"
        for k, v in t.items())
    sweep = "".join(
        f"<tr><td>{r['twa_deg']:.0f}</td><td>{r['aws_mps']:.3f}</td><td>{r['awa_deg']:.2f}</td><td>{r['cl']:.4f}</td>"
        f"<td>{r['cd']:.4f}</td><td>{r['thrust_n'] / 1e3:.2f}</td><td>{r['side_force_n'] / 1e3:.2f}</td>"
        f"<td>{r['heeling_moment_nm'] / 1e3:.1f}</td></tr>" for r in data["twa_sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Alternative-fuel ship sizing module report: tonnage and sail forces</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Alternative-fuel ship sizing module report: tonnage and sail forces</h1>
<p>ITC 1969 gross and net tonnage and the sail forces of a wind-assist rig, two modules of the concept-design sizing toolkit; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>A synthetic ship with 50 000 m<sup>3</sup> of enclosed volume and 30 000 m<sup>3</sup> of cargo space, 10 m draught and 15 m depth, has GT {c['gross_tonnage']:.2f} and NT {c['net_tonnage']:.2f} by ITC 1969 Annex I Regs 3 and 4; with 100 cabin and 200 other passengers NT is {p['net_tonnage']:.2f}; with 5 000 m<sup>3</sup> of cargo space and 4 m draught both Reg 4 floors govern and NT is 0.30 GT = {f['net_tonnage']:.2f} [H, S]. A synthetic 1 000 m<sup>2</sup> rig on a ship at 6 m/s in a 10 m/s beam true wind sees {aw['aws_mps']:.4f} m/s at {aw['awa_deg']:.4f} deg and gives {sf['thrust_n'] / 1e3:.3f} kN of thrust and {sf['side_force_n'] / 1e3:.3f} kN of side force [H, S]. All values agree with the hand arithmetic in section 5 to a relative tolerance of 1e-9 [T]. These are concept estimates, not an admeasurement and not a performance prediction.</p>
<p>The code review found two defects, now fixed: <code>tonnage</code> took NaN, infinite, fractional and bool passenger counts (NaN gave NT NaN, infinity gave NT infinity), and <code>apparent_wind</code> and <code>sail_forces_apparent</code> returned NaN or infinite forces for non-finite speeds, angles and heights. Three further findings are recorded in section 8. The other modules of the package (fuel chain, wind assist over a wind rose, trade study and workflow) are not covered here; they are listed in section 2.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> is a concept-design sizing toolkit for LH2, NH3 and methanol ships, routed through the engine basename <code>alt_fuel_ship_sizing</code> [S]. This report covers <code>tonnage.py</code> and <code>sail_forces.py</code>, the two modules whose results can be checked by hand arithmetic alone. Not covered, and left for later revisions: {esc(', '.join(rest))}. The <code>naval_architecture.tonnage</code> facade delegates to the same tonnage equations and adds its own input checks [S].</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic [H]. The rig polar is invented for this report and represents no rig; the module holds no rig coefficients and takes air density as a caller input [S].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Enclosed volume V; cargo volume Vc</td><td>50 000; 30 000 (5 000 in the floors case)</td><td>m3</td><td>[H]</td></tr>
<tr><td>Moulded draught d; depth D</td><td>10.0 (4.0 in the floors case); 15.0</td><td>m</td><td>[H]</td></tr>
<tr><td>Passengers N1; N2</td><td>0; 0 or 100; 200</td><td>-</td><td>[H]</td></tr>
<tr><td>Reg 3 and Reg 4 coefficients: 0.2, 0.02, 1.25, 10 000, (4d/3D)<sup>2</sup> &le; 1, 0.25 GT, 0.30 GT, N1 + N2 &lt; 13</td><td>as stated</td><td>-</td><td>[S] ITC 1969 Annex I Regs 3 and 4 (UNTS vol. 1291, I-21264, pp. 15-16, cited in <code>tests/naval_architecture/test_tonnage.py</code>)</td></tr>
<tr><td>Ship speed; true wind speed; true wind angle</td><td>{SAIL['ship_speed_mps']:.1f}; {SAIL['tws_mps']:.1f}; {SAIL['twa_deg']:.0f}</td><td>m/s; m/s; deg</td><td>[H]</td></tr>
<tr><td>Sail area; air density; centre of effort height</td><td>{SAIL['area_m2']:.0f}; {SAIL['air_density_kg_m3']:.3f}; {SAIL['centre_of_effort_m']:.1f}</td><td>m2; kg/m3; m</td><td>[H] caller inputs</td></tr>
<tr><td>Polar AWA; CL; CD</td><td>{', '.join(f'{v:.0f}' for v in POLAR['awa_deg'])}; {', '.join(f'{v:.1f}' for v in POLAR['cl'])}; {', '.join(f'{v:.1f}' for v in POLAR['cd'])}</td><td>deg; -; -</td><td>[H] synthetic</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Reg 3: GT = K1 V, K1 = 0.2 + 0.02 log10 V. Reg 4: NT = K2 Vc (4d/3D)<sup>2</sup> + K3 (N1 + N2/10), K2 = 0.2 + 0.02 log10 Vc, K3 = 1.25 (GT + 10 000)/10 000; (4d/3D)<sup>2</sup> at most 1; the cargo term at least 0.25 GT; N1 and N2 taken as zero when N1 + N2 &lt; 13; NT at least 0.30 GT. Apparent wind: u = V + TWS cos TWA, v = TWS sin TWA, AWS = (u<sup>2</sup> + v<sup>2</sup>)<sup>1/2</sup>, AWA = atan2(v, u). Lift and drag 0.5 &rho; AWS<sup>2</sup> A C<sub>L</sub>, C<sub>D</sub>; thrust X = L sin AWA - D cos AWA; side force Y = |L cos AWA + D sin AWA|; heeling moment Y z<sub>ce</sub> [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>) from the two modules in scope.</p>
<h2 id="s5">5. Worked example</h2>
<p><b>Cargo ship.</b> K1 = 0.2 + 0.02 log10 50 000 = {c['k1']:.6f}; GT = K1 x 50 000 = {c['gross_tonnage']:.4f}. K2 = 0.2 + 0.02 log10 30 000 = {c['k2']:.6f}; (4 x 10 / (3 x 15))<sup>2</sup> = (8/9)<sup>2</sup> = {c['draught_depth_factor']:.6f}; cargo term K2 x 30 000 x 64/81 = {c['cargo_term']:.4f}, above 0.25 GT = {0.25 * c['gross_tonnage']:.4f}; NT = {c['net_tonnage']:.4f}, above 0.30 GT [H].</p>
<p><b>With passengers.</b> K3 = 1.25 (GT + 10 000)/10 000 = {p['k3']:.6f}; passenger term K3 (100 + 200/10) = {p['passenger_term']:.4f}; NT = {p['net_tonnage']:.4f} [H].</p>
<p><b>Floors.</b> Vc 5 000 m<sup>3</sup>, d 4 m: K2 = {f['k2']:.6f}, (16/45)<sup>2</sup> = {f['draught_depth_factor']:.6f}, K2 Vc (4d/3D)<sup>2</sup> = {f['k2'] * 5000 * f['draught_depth_factor']:.4f}, below 0.25 GT, so the cargo term is 0.25 GT = {f['cargo_term']:.4f}; that is below 0.30 GT, so NT = 0.30 GT = {f['net_tonnage']:.4f} [H].</p>
<p><b>Sail.</b> u = 6 + 10 cos 90&deg; = 6 m/s, v = 10 m/s; AWS = 136<sup>1/2</sup> = {aw['aws_mps']:.6f} m/s; AWA = atan2(10, 6) = {aw['awa_deg']:.6f} deg. AWA lies between the 30 and 60 deg points of the polar; with f = (AWA - 30)/30, C<sub>L</sub> = 1.2 + 0.4 f = {sf['cl']:.6f}, C<sub>D</sub> = 0.2 + 0.1 f = {sf['cd']:.6f}. 0.5 x 1.225 x 136 x 1 000 = 83 300 N; L = {sf['lift_n']:.4f} N, D = {sf['drag_n']:.4f} N; thrust L sin AWA - D cos AWA = {sf['thrust_n']:.4f} N; side force = {sf['side_force_n']:.4f} N; heeling moment x 30 m = {sf['heeling_moment_nm']:.3f} N m [H].</p>
<table><thead><tr><th>Case</th><th>V; Vc [m3]</th><th>d; D [m]</th><th>N1; N2</th><th>GT</th><th>(4d/3D)<sup>2</sup></th><th>Cargo term</th><th>Passenger term</th><th>NT</th><th>Floors applied (cargo; NT)</th></tr></thead><tbody>{ton_rows}</tbody></table>
<p class="caption">Table 4. ITC 1969 tonnage of the three synthetic cases from the public API.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_alt_fuel_ship_sizing_module_report.py</code> repeats the section 5 arithmetic on the committed <a href="results.json">results.json</a> and on an API replay, rebuilds the report byte for byte and checks the manifest digests. <code>tests/naval_architecture/test_alt_fuel_review_7115.py</code> pins the two fixes; <code>tests/naval_architecture/test_tonnage.py</code> and <code>test_alt_fuel_ship_sizing_sail_forces.py</code> hold the earlier hand checks [T]. The comparator class is hand arithmetic on the regulation formulae and the velocity triangle; no admeasured ship, wind-tunnel polar or sea-trial thrust is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>TWA [deg]</th><th>AWS [m/s]</th><th>AWA [deg]</th><th>C<sub>L</sub></th><th>C<sub>D</sub></th><th>Thrust [kN]</th><th>Side force [kN]</th><th>Heeling moment [kN m]</th></tr></thead><tbody>{sweep}</tbody></table>
<p class="caption">Table 5. Sail forces of the synthetic rig against true wind angle, ship 6 m/s, true wind 10 m/s. A negative thrust is drag added by the rig.</p>
<p>Head wind (TWA 0) gives AWS 16 m/s at AWA 0 and the rig adds drag; of the angles swept, thrust is largest with the true wind on the beam (TWA 90 deg), where the apparent wind is 59 deg off the bow. Displayed values are rounded; <a href="results.json">results.json</a> keeps 10 significant digits.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>tonnage(50000, 30000, 10, 15, 0, nan)</code> returned NT NaN and <code>inf</code> returned NT infinity; fractional and bool counts were accepted. Counts must now be nonnegative integers, as in the <code>naval_architecture.tonnage</code> facade [S, T].</li>
<li><b>F2, fixed.</b> <code>apparent_wind</code> and <code>sail_forces_apparent</code> passed NaN or infinite speeds, angles and centre-of-effort heights through to NaN or infinite forces; they now raise ValueError [S, T].</li>
<li><b>F3, open.</b> <code>alt_fuel_ship_sizing.tonnage</code> accepts a draught above the moulded depth (the factor is then capped at 1), which the facade refuses as outside concept screening [S].</li>
<li><b>F4, open.</b> The volume and dimension inputs of <code>alt_fuel_ship_sizing.tonnage</code> accept bools (True as 1 m<sup>3</sup>) and very large values that the facade refuses as unrepresentable [S].</li>
<li><b>F5, open.</b> <code>SailCoefficients</code> allows a negative lift coefficient. Angles are folded to [0, 180] deg and the side force is reported as a magnitude, so the sign of the lift is not visible in the result [S].</li>
<li>NOT_EVALUATED: certified admeasurement of V and Vc, exempted spaces, wind gradient and twist over the rig height, rig interaction, hull windage, leeway and the induced resistance of the side force.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 and F4 should move the facade's input checks into the shared tonnage equations so both entry points refuse the same inputs. The remaining modules should be covered by later revisions of this report, the fuel chain first because the trade study and the workflow depend on it.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source and the regulation formulae it states; digests below. ITC 1969 Annex I Regs 3 and 4, formulae only; no text is reproduced.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Alternative-fuel ship sizing module report: tonnage and sail forces

The [module report](index.html) reviews the `tonnage` and `sail_forces`
modules of `{PACKAGE}`, works ITC 1969 gross and net tonnage (with
passengers and with the Reg 4 floors) and the sail forces of a synthetic rig by
hand, and sweeps the true wind angle. It records two fixed defects and three
open findings. The other modules of the package are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_alt_fuel_ship_sizing_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_alt_fuel_ship_sizing_module_report.py` checks the hand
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
