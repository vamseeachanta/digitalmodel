# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the offshore-container screening module report (#3325)."""

import argparse
import ast
from dataclasses import asdict
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/structural/offshore_container"
CHANGES = [{
    "revision": "A", "date": "2026-12-21",
    "change": (
        "Initial module report: code review, hand-calculated worked example and "
        "sweeps. A single pad eye now takes the module's 5 R g factor on a "
        "vertical line; it had been clamped to two pad eyes and took 3 R g."
    ),
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "dnv_2_7_1.py", "docs/worked-shs-sling-geometry.md",
    )
] + [
    "scripts/reports/build_offshore_container_module_report.py",
    "tests/reporting/test_offshore_container_module_report.py",
    "tests/unit/structural/test_offshore_container_dnv271.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "sling_angle_to_vertical": (
        "Plan length and width of the corner attachments [m]; master-link height above them [m].",
        "Sling angle from the vertical [rad] for a centred four-corner lift.",
    ),
    "allowable_stress": (
        "Yield strength Re [Pa]; DesignFactors.",
        "Allowable von Mises stress usage_factor × Re [Pa].",
    ),
    "utilization": (
        "Length, width, link height [m]; rating R [kg]; SHS section; Re [Pa]; factors; pad-eye count; pad-eye net area [m²].",
        "Utilization: top-rail, floor and pad-eye utilizations [-], their maximum, sling angle [deg], sling load per pad eye and FL [kN].",
    ),
    "factor_citations": (
        "Optional knowledge-base root.",
        "Citation sidecars for the design factors; an empty dict with one warning when the wiki page is not available.",
    ),
}
# [H] synthetic inputs. Plan 6.0 m x 2.5 m has half-diagonal 3.25 m exactly.
INPUTS = {
    "length_m": 6.0, "width_m": 2.5, "lift_height_m": 3.25,
    "rating_kg": 10000.0, "shs_b_m": 0.2, "shs_t_m": 0.01, "fy_pa": 355e6,
    "n_padeyes": 4, "padeye_area_m2": 0.002,
    "sweep_ratings_kg": [5000.0, 10000.0, 15000.0, 20000.0, 25000.0],
    "sweep_padeyes": [1, 2, 4],
    "sweep_angles_deg": [20.0, 30.0, 45.0, 60.0],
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
    """Call the public API on the synthetic inputs."""
    import math

    from digitalmodel.structural.offshore_container import SHS, DesignFactors, utilization

    i = INPUTS
    section = SHS(b=i["shs_b_m"], t=i["shs_t_m"])
    base = dict(length=i["length_m"], width=i["width_m"], lift_height=i["lift_height_m"],
                rating_kg=i["rating_kg"], section=section, fy=i["fy_pa"],
                n_padeyes=i["n_padeyes"], padeye_area_m2=i["padeye_area_m2"])
    half_diag = 0.5 * math.hypot(i["length_m"], i["width_m"])
    return {
        "inputs": i,
        "factors": asdict(DesignFactors()),
        "section": {"area_m2": section.area, "inertia_m4": section.inertia,
                    "modulus_m3": section.modulus},
        "worked": asdict(utilization(**base)),
        "rating_sweep": [asdict(utilization(**{**base, "rating_kg": r}))
                         for r in i["sweep_ratings_kg"]],
        "padeye_sweep": [asdict(utilization(**{**base, "n_padeyes": n}))
                         for n in i["sweep_padeyes"]],
        "angle_sweep": [asdict(utilization(**{
            **base, "lift_height": half_diag / math.tan(math.radians(a))}))
            for a in i["sweep_angles_deg"]],
    }


def inventory_rows():
    """Bind the inventory to every public function in the module source."""
    rows, names = [], set()
    tree = ast.parse((ROOT / PACKAGE / "dnv_2_7_1.py").read_text(encoding="utf-8"))
    for node in tree.body:
        if isinstance(node, ast.FunctionDef) and not node.name.startswith("_"):
            names.add(node.name)
            inputs, outputs = INVENTORY[node.name]
            rows.append(f"<tr><td><code>{html.escape(node.name)}</code></td>"
                        f"<td>{html.escape(inputs)}</td><td>{html.escape(outputs)} [S]</td></tr>")
    if names != set(INVENTORY):
        raise ValueError("Public function inventory has drifted")
    return "".join(rows)


def util_row(label, u):
    return (f"<tr><td>{label}</td><td>{u['sling_angle_to_vertical_deg']:.1f}</td>"
            f"<td>{u['rsl_kN']:.1f}</td><td>{u['top_rail']:.3f}</td><td>{u['pad_eye']:.3f}</td>"
            f"<td>{u['floor']:.3f}</td><td>{u['governing']:.3f}</td></tr>")


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, f, w = data["inputs"], data["factors"], data["worked"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    head = ("<thead><tr><th>Case</th><th>v [deg]</th><th>RSL [kN]</th><th>Top rail [-]</th>"
            "<th>Pad eye [-]</th><th>Floor [-]</th><th>Governing [-]</th></tr></thead>")
    rating_rows = "".join(util_row(f"R = {r:,.0f} kg", u)
                          for r, u in zip(i["sweep_ratings_kg"], data["rating_sweep"]))
    padeye_rows = "".join(util_row(f"n = {n}", u)
                          for n, u in zip(i["sweep_padeyes"], data["padeye_sweep"]))
    angle_rows = "".join(util_row(f"v = {a:.0f}°", u)
                         for a, u in zip(i["sweep_angles_deg"], data["angle_sweep"]))
    bars = "".join(
        f'<text x="10" y="{40 + 40 * k}">{name}</text>'
        f'<rect x="130" y="{25 + 40 * k}" width="{500 * w[key]:.1f}" height="22" fill="var(--brand)"/>'
        f'<text x="{140 + 500 * w[key]:.1f}" y="{40 + 40 * k}">{w[key]:.3f}</text>'
        for k, (name, key) in enumerate((("Top rail", "top_rail"), ("Pad eye", "pad_eye"), ("Floor", "floor"))))
    figure = (f'<svg viewBox="0 0 720 170" role="img" aria-label="Worked-example utilizations">'
              f'<line x1="630" y1="15" x2="630" y2="140" stroke="currentColor" stroke-dasharray="4 3"/>'
              f'<text x="600" y="160">1.000</text>{bars}</svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Offshore container module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Offshore container module report</h1>
<p>Reduced-order offshore-lift screening of a container frame; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic 6.0 m × 2.5 m container of rating 10,000 kg on four pad eyes with a 45° sling angle, the floor beam governs at utilization {w['governing']:.3f} against the usage factor 0.85 × Re [H, M, S]. The pad eye is at {w['pad_eye']:.3f} and the top rail at {w['top_rail']:.3f}. All three values agree with the hand calculation in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found one defect, now fixed: a single pad eye was clamped to two pad eyes and took 3 R g instead of the module's single-pad-eye factor of 5 R g, understating the pad-eye load by a factor of 5/3 [S]. Six further findings are recorded in section 8 without a change in method. The screen is not a certification calculation; prototype testing and a full structural analysis remain outside it.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> screens the governing offshore-lift case of a container frame for early sizing [S]. Its docstring traces the load factors to DNVGL-ST-E271, edition August 2017, §4.2.1 and §4.2.3.1 [M]. This report covers the public functions of <code>dnv_2_7_1.py</code>, one worked example and three single-variable sweeps. The existing <a href="../../../../src/digitalmodel/structural/offshore_container/docs/worked-shs-sling-geometry.md">section and sling-geometry worked document</a> covers section properties and the sling angle separately [W].</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a product, a catalogue section or a design case. The plan dimensions give a half-diagonal of 0.5 × √(6.0² + 2.5²) = 3.25 m exactly, so a link height of 3.25 m gives a 45° sling angle.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Plan length × width</td><td>{i['length_m']} × {i['width_m']}</td><td>m</td><td>[H]</td></tr>
<tr><td>Link height above top frame</td><td>{i['lift_height_m']}</td><td>m</td><td>[H]</td></tr>
<tr><td>Rating R</td><td>{i['rating_kg']:,.0f}</td><td>kg</td><td>[H]</td></tr>
<tr><td>Frame section SHS b × t</td><td>{1000 * i['shs_b_m']:.0f} × {1000 * i['shs_t_m']:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>Yield strength Re</td><td>{i['fy_pa'] / 1e6:.0f}</td><td>MPa</td><td>[H]; module default</td></tr>
<tr><td>Pad-eye net area</td><td>{i['padeye_area_m2']}</td><td>m²</td><td>[H]; module default</td></tr>
<tr><td>Primary-structure load factor (FL = 2.5 R g)</td><td>{f['structure_load_factor']}</td><td>-</td><td>[M] §4.2.3.1</td></tr>
<tr><td>Pad-eye load factor (Fp = 3 R g)</td><td>{f['padeye_load_factor']}</td><td>-</td><td>[M] §4.2.3.1</td></tr>
<tr><td>Single pad-eye load factor (5 R g)</td><td>{f['single_padeye_load_factor']}</td><td>-</td><td>[M] §4.2.3.1</td></tr>
<tr><td>Usage factor on Re</td><td>{f['usage_factor']}</td><td>-</td><td>[M] §4.2.1</td></tr>
<tr><td>Tare fraction T/R for the floor load</td><td>{f['tare_fraction']}</td><td>-</td><td>[S] code assumption; no clause cited</td></tr>
<tr><td>Standard gravity g</td><td>9.80665</td><td>m/s²</td><td>[G]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources. [M] values are the module's stated design basis; this report has not re-read them against the standard text.</p>
<h2 id="s4">4. Method and public function inventory</h2>
<p>Sling angle from the vertical: v = atan(r / h), with r the plan half-diagonal and h the link height. Pad-eye load: Fp = 3 R g shared by (n − 1) pad eyes, n capped at 4; a single pad eye takes 5 R g on a vertical line. The sling load per pad eye is RSL = Fp,per / cos v and its inward component is Fp,per × tan v [S, M].</p>
<p>Checks against the allowable stress 0.85 Re: the top rail carries the inward component as axial stress over the section area; the pad eye carries RSL as axial stress over its net area; the floor load Fi = (2.5 R − T) g is shared equally by the two long rails as a uniform load on a simple span equal to the length, M = (Fi / 2) L / 8 [S].</p>
<table><thead><tr><th>Public function</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public functions of <code>dnv_2_7_1.py</code>. Public types: DesignFactors, SHS (with area, inertia, modulus and from_mm), Utilization, SECTION_CATALOGUE.</p>
<h2 id="s5">5. Worked example</h2>
<p>Section, SHS 200 × 10.000 mm: inner width 0.18 m; A = 0.2² − 0.18² = 7.6e-3 m²; I = (0.2⁴ − 0.18⁴) / 12 = 4.5853e-5 m⁴; W = I / 0.1 = 4.5853e-4 m³. Allowable stress 0.85 × 355 = 301.75 MPa [H].</p>
<p>Pad eye: Fp = 3 × 10,000 × 9.80665 = 294,199.5 N shared by three pad eyes gives 98,066.5 N each. RSL = 98,066.5 / cos 45° = 138,687.6 N; stress over 0.002 m² = 69.34 MPa; utilization 69.34 / 301.75 = 0.2298 [H].</p>
<p>Top rail: inward component 98,066.5 × tan 45° = 98,066.5 N; stress over 7.6e-3 m² = 12.90 MPa; utilization 0.0428 [H].</p>
<p>Floor: Fi = (2.5 − 0.25) × 10,000 × 9.80665 = 220,649.6 N; each long rail takes 110,324.8 N over 6.0 m, w = 18,387.5 N/m; M = w L² / 8 = 82,743.6 N·m; stress 82,743.6 / 4.5853e-4 = 180.45 MPa; utilization 0.5980 [H]. The floor governs.</p>
<figure>{figure}<figcaption>Figure 1. Worked-example utilizations from the public API; the dashed line marks utilization 1.000 [H, S].</figcaption></figure>
<h2 id="s6">6. Checks</h2>
<p><code>tests/unit/structural/test_offshore_container_dnv271.py</code> asserts the worked values and the pad-eye arrangements from closed-form expressions written out with numbers, not read from the code. <code>tests/reporting/test_offshore_container_module_report.py</code> repeats the oracle on the committed <a href="results.json">results.json</a>, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is closed-form hand calculation for the arithmetic; the design factors themselves are checked only against the module's own stated basis.</p>
<h2 id="s7">7. Results</h2>
<table>{head}<tbody>{util_row("Worked example", w)}</tbody></table>
<p class="caption">Table 4. Worked example. RSL is the sling load per pad eye.</p>
<table>{head}<tbody>{rating_rows}</tbody></table>
<p class="caption">Table 5. Rating sweep, other inputs as the worked example. All three utilizations are linear in R.</p>
<table>{head}<tbody>{padeye_rows}</tbody></table>
<p class="caption">Table 6. Pad-eye count. One pad eye takes 5 R g on a vertical line, so its top-rail utilization is zero and its pad-eye utilization is 5/√2 = 3.536 times the four-pad-eye value at 45°; the floor does not change.</p>
<table>{head}<tbody>{angle_rows}</tbody></table>
<p class="caption">Table 7. Sling angle, set through the link height. The floor does not depend on the angle.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>n_padeyes = 1</code> was clamped to 2, so a single pad eye took 3 R g although the module defines a single-pad-eye factor of 5 R g. The pad-eye load was understated by 5/3. It now takes 5 R g on a vertical line [S, T].</li>
<li><b>F2, open.</b> <code>DesignFactors.default_sling_angle_to_vertical_deg</code> (45°) is validated but never used: the angle always comes from the geometry. A geometry steeper than 45° is used as given, which the module docstring permits only when a smaller angle is specified. The caller's link height is treated as that specification [S].</li>
<li><b>F3, open.</b> The inward sling pull compresses the top rail, but the check is stress over area only. Flexural buckling of the rail, the split of the pull between side and end rails and bending at the corner are not evaluated [S].</li>
<li><b>F4, open.</b> The pad-eye check is axial stress on a net area with a default of 0.002 m². Bearing, tear-out, the weld and the out-of-plane load are not evaluated [S].</li>
<li><b>F5, open.</b> The floor is a simple span equal to the container length carrying half of Fi. Floor beams, cross members and end fixity are not represented [S].</li>
<li><b>F6, open.</b> The tare fraction T/R = 0.25 that reduces the floor load is a code default with no clause cited. A lighter tare raises Fi and the floor utilization [S].</li>
<li><b>F7, open.</b> More than four pad eyes share as four, (n − 1) = 3, per the module's stated basis [S, M].</li>
<li>NOT_EVALUATED: the remaining DNVGL-ST-E271 load cases, impact and lateral loads, the lifting set, fatigue, corrosion allowance, corner radii, joint design and prototype tests. Certification requires the full analysis and tests the standard specifies; this screen does not replace them [M].</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>Before engineering use, the design factors should be re-read against DNVGL-ST-E271 and the citation wiki page confirmed. A compression-buckling check for the top rail and a pad-eye bearing and tear-out check are recommended as the next additions. F2 and F6 need a decision on intended behaviour before any change in results.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the hand derivations in section 5.</li>
<li>[M] DNVGL-ST-E271, Edition August 2017, §1.6, §4.2.1 and §4.2.3.1, as cited in the module docstring and in <code>digitalmodel.citations.registry</code> (<code>code_id: dnvgl-st-e271</code>). Not re-read for this report.</li>
<li>[G] <a href="https://physics.nist.gov/cgi-bin/cuu/Value?gn">NIST, standard acceleration of gravity</a>, g = 9.80665 m/s² (exact).</li>
<li>[S] Module source; digests below.</li>
<li>[W] <a href="../../../../src/digitalmodel/structural/offshore_container/docs/worked-shs-sling-geometry.md">Worked SHS section and sling geometry example</a>.</li>
<li>[T] The two test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Offshore container module report

The [module report](index.html) reviews `src/digitalmodel/structural/offshore_container`,
works one synthetic offshore-lift case by hand and sweeps rating, pad-eye count
and sling angle. It records one fixed defect (single pad eye load) and six open
findings. It is a screening report, not a certification calculation.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_offshore_container_module_report.py --output-dir docs/reports/modules/offshore_container
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_offshore_container_module_report.py` checks the hand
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
