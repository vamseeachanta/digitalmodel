# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the code_checks module report: storage-tank one-foot shell sizing (#7110)."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/code_checks/storage_tanks"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the code_checks core sub-package, storage_tanks: "
        "public API review, one-foot shell sizing of a synthetic 30 m tank worked "
        "by hand, specific-gravity and diameter sweeps. No correctness defect was "
        "found in the reviewed functions, so no code is changed; five open findings "
        "are recorded."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": (
        "Use the lowest-course floor for the diameter sweep. At 10 m the floor "
        "is 6.000 mm under 5.6.1.1 Note 4 [S]. The selected plate and mass are unchanged."
    ),
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in ("__init__.py", "one_foot.py", "defaults.py")
] + [
    "scripts/reports/build_code_checks_module_report.py",
    "tests/reporting/test_code_checks_module_report.py",
    "tests/code_checks/test_one_foot.py",
    "tests/code_checks/test_api650_defaults.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "CourseResult": ("-", "Per-course heads [m], design and hydrotest thickness [mm], required and selected nominal plate [mm], utilisation [-] and governing case."),
    "MaterialAllowables": ("Name; design and test allowable stress [MPa]; source text; optional Citation.", "Material record; the base class makes no plate-thickness check."),
    "OneFootBasis": ("Coefficient [MPa·mm/m²]; head offset [m]; diameter limit [m]; nominal floor [mm]; source; optional Citations.", "Method record; the base class applies one floor to every course."),
    "ShellResult": ("-", "Inputs, course rows, shell mass [kg], status, NOT_EVALUATED gaps and citations."),
    "TankDesign": ("Diameter [m]; course heights [m]; design and test levels [m]; specific gravity [-]; corrosion allowance [mm]; plate density [kg/m³]; stock plates [mm]; material; basis.", "Input record validated by design_shell."),
    "api650_11th_basis": ("Diameter [m].", "Basis with 4.9, 0.3 m, the 61 m limit and the 5.6.1.1 floor band for that diameter, as recorded in defaults.py."),
    "api650_11th_material": ("SI grade (A36M, A283M C, A516M 485); maximum design temperature [°C].", "Allowables Sd and St [MPa] and the 4.2.2 plate cap [mm], as recorded in defaults.py."),
    "design_shell": ("TankDesign; optional wiki root for Citation checks.", "ShellResult, sized bottom-up."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a product or design.
INPUTS = {
    "diameter_m": 30.0, "course_height_m": 2.4, "n_courses": 8,
    "design_level_m": 18.0, "specific_gravity": 0.9, "corrosion_allowance_mm": 1.5,
    "plate_density_kg_m3": 7850.0, "grade": "A516M 485", "design_temperature_c": 40.0,
    "plates_mm": [float(t) for t in range(6, 42, 2)],
    "sweep_specific_gravity": [0.6, 0.7, 0.8, 0.9, 1.0, 1.1, 1.2],
    "sweep_diameter_m": [10.0, 20.0, 30.0, 40.0, 50.0, 60.0],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def shell(diameter_m=INPUTS["diameter_m"], specific_gravity=INPUTS["specific_gravity"]):
    """Size the synthetic tank through the public API with the edition defaults."""
    from digitalmodel.code_checks.storage_tanks import (
        TankDesign, api650_11th_basis, api650_11th_material, design_shell,
    )

    i = INPUTS
    material = api650_11th_material(i["grade"], design_temperature_c=i["design_temperature_c"])
    return design_shell(TankDesign(
        diameter_m=diameter_m, course_heights_m=(i["course_height_m"],) * i["n_courses"],
        design_level_m=i["design_level_m"], test_level_m=i["design_level_m"],
        specific_gravity=specific_gravity, corrosion_allowance_mm=i["corrosion_allowance_mm"],
        density_kg_m3=i["plate_density_kg_m3"], plate_sizes_mm=tuple(i["plates_mm"]),
        material=material, basis=api650_11th_basis(diameter_m),
    ))


def course_dict(row):
    keys = ("course", "bottom_m", "top_m", "design_head_m", "design_mm", "test_mm",
            "required_mm", "selected_mm", "utilisation", "governing_case")
    return {k: getattr(row, k) for k in keys}


def calculate():
    """Call the public API on the synthetic inputs."""
    worked = shell()
    material = worked.inputs.material
    inputs = dict(INPUTS, design_mpa=material.design_mpa, test_mpa=material.test_mpa)
    return {
        "inputs": inputs,
        "worked": {
            "courses": [course_dict(r) for r in worked.courses],
            "shell_mass_kg": worked.shell_mass_kg, "status": worked.status,
            "not_evaluated": list(worked.not_evaluated),
            "floor_mm": worked.inputs.basis.minimum_nominal_mm,
        },
        "gravity_sweep": [dict(course_dict(shell(specific_gravity=g).courses[0]), specific_gravity=g)
                          for g in INPUTS["sweep_specific_gravity"]],
        "diameter_sweep": [dict(course_dict(r.courses[0]), diameter_m=d, shell_mass_kg=r.shell_mass_kg,
                                floor_mm=r.inputs.basis.nominal_floor_mm(1))
                           for d, r in ((d, shell(diameter_m=d)) for d in INPUTS["sweep_diameter_m"])],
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


def render(data):
    """Render a self-contained report in the existing house typography."""
    # The worked arithmetic and plot axes describe only this fixed case.
    if json_text(data) != json_text(calculate()):
        raise ValueError("Report data do not match the synthetic example")
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w = data["inputs"], data["worked"]
    b = w["courses"][0]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    course_rows = "".join(
        f"<tr><td>{r['course']}</td><td>{r['bottom_m']:.1f}</td><td>{r['design_head_m']:.1f}</td>"
        f"<td>{r['design_mm']:.3f}</td><td>{r['test_mm']:.3f}</td><td>{r['required_mm']:.3f}</td>"
        f"<td>{r['selected_mm']:.3f}</td><td>{r['utilisation']:.3f}</td><td>{esc(r['governing_case'])}</td></tr>"
        for r in w["courses"])
    g_rows = "".join(
        f"<tr><td>{r['specific_gravity']:.1f}</td><td>{r['design_mm']:.3f}</td><td>{r['test_mm']:.3f}</td>"
        f"<td>{r['selected_mm']:.3f}</td><td>{esc(r['governing_case'])}</td></tr>"
        for r in data["gravity_sweep"])
    d_rows = "".join(
        f"<tr><td>{r['diameter_m']:.0f}</td><td>{r['floor_mm']:.3f}</td><td>{r['design_mm']:.3f}</td>"
        f"<td>{r['test_mm']:.3f}</td><td>{r['selected_mm']:.3f}</td><td>{r['shell_mass_kg'] / 1000:.1f}</td></tr>"
        for r in data["diameter_sweep"])
    gaps = "".join(f"<li><code>{esc(g)}</code></li>" for g in w["not_evaluated"])
    head = i["design_level_m"] - 0.3
    g_cross = (4.9 * i["diameter_m"] * head / i["test_mpa"] - i["corrosion_allowance_mm"]) * i["design_mpa"] / (
        4.9 * i["diameter_m"] * head)
    selected_sum = sum(r["selected_mm"] for r in w["courses"])
    # Figure: bottom-course design and hydrotest thickness against specific gravity.
    gs = data["gravity_sweep"]

    def xy(g, t):
        return 70 + 560 * (g - 0.6) / 0.6, 180 - 150 * (t - 8.0) / 14.0
    d_line = " ".join("{:.1f},{:.1f}".format(*xy(r["specific_gravity"], r["design_mm"])) for r in gs)
    t0, t1 = xy(0.6, gs[0]["test_mm"]), xy(1.2, gs[-1]["test_mm"])
    figure = (f'<svg viewBox="0 0 720 220" role="img" aria-label="Bottom-course thickness against specific gravity">'
              f'<polyline points="{d_line}" fill="none" stroke="var(--brand)" stroke-width="2"/>'
              f'<line x1="{t0[0]:.1f}" y1="{t0[1]:.1f}" x2="{t1[0]:.1f}" y2="{t1[1]:.1f}" stroke="currentColor" stroke-dasharray="4 3"/>'
              f'<text x="560" y="40">design td</text><text x="560" y="{t1[1] - 6:.1f}">hydrotest tt</text>'
              f'<line x1="70" y1="180" x2="630" y2="180" stroke="currentColor"/>'
              f'<text x="60" y="200">G = 0.6</text><text x="590" y="200">G = 1.2</text>'
              f'<text x="200" y="215">8.000 mm at the axis, 22.000 mm at the top</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>code_checks module report: storage-tank one-foot shell sizing</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>code_checks module report: storage-tank one-foot shell sizing</h1>
<p>API 650 one-foot method shell courses through the public <code>storage_tanks</code> API; draft for technical review. Screening result. Verify with a qualified engineer before use.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic tank of diameter {i['diameter_m']:.0f} m, design liquid level {i['design_level_m']:.1f} m, specific gravity {i['specific_gravity']:.1f} and corrosion allowance {i['corrosion_allowance_mm']:.3f} mm in {esc(i['grade'])} plate (Sd = {i['design_mpa']} MPa, St = {i['test_mpa']} MPa as recorded in <code>defaults.py</code>), the bottom course needs {b['design_mm']:.3f} mm for the design condition and {b['test_mm']:.3f} mm for the hydrostatic test [H, S]. The design condition governs. The {b['selected_mm']:.3f} mm stock plate gives a margin of {b['selected_mm'] - b['required_mm']:.3f} mm at a utilisation of {b['utilisation']:.3f}. Courses 6 to 8 are set by the 5.6.1.1 nominal floor of {w['floor_mm']:.3f} mm. The shell mass is {w['shell_mass_kg'] / 1000:.1f} t [H, S]. Every thickness agrees with the closed form in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The public result status is <code>{esc(w['status'])}</code>. The edition defaults carry source text but no wiki <code>Citation</code>, so code qualification is not established; section 8, F1. The corrected diameter sweep uses the floor applied by the unchanged engine. The values in <code>defaults.py</code> were not re-checked against the publisher copy in this run: the host was not reachable from the build session (F2). The other code_checks sub-modules are listed in section 9 as follow-up work.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p><code>src/digitalmodel/code_checks</code> holds pipeline wall checks (<code>dnv_os_f101</code>, <code>pipe_bending_capacity</code>), a stored-energy check, a plan-appraisal runner, a workflow wrapper and the <code>storage_tanks</code> sub-package [S]. The package is too large for one report, so this report covers its code-check core with a closed-form method: <code>storage_tanks</code> one-foot shell sizing, being every name in that sub-package's <code>__all__</code>. <code>storage_tanks/ifrt.py</code> and <code>storage_tanks/report.py</code> are not exported and are not covered.</p>
<h2 id="s3">3. Input basis</h2>
<p>The tank is synthetic and chosen for clean hand arithmetic [H]. It is not a project tank. Method coefficients, floors and allowables come from the module's edition defaults, whose recorded source is API 650 eleventh edition (June 2007) with addenda 1 to 3 and the October 2011 errata, in a copy incorporated by reference [S, A].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Diameter D</td><td>{i['diameter_m']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Courses</td><td>{i['n_courses']} × {i['course_height_m']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Design liquid level H (also used for the hydrotest)</td><td>{i['design_level_m']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Specific gravity G</td><td>{i['specific_gravity']:.1f}</td><td>-</td><td>[H]</td></tr>
<tr><td>Corrosion allowance CA</td><td>{i['corrosion_allowance_mm']:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>Plate density</td><td>{i['plate_density_kg_m3']:.0f}</td><td>kg/m³</td><td>[H]</td></tr>
<tr><td>Stock plates</td><td>6.000 to 40.000 in 2.000 steps</td><td>mm</td><td>[H]</td></tr>
<tr><td>Coefficient; head offset</td><td>4.9; 0.3</td><td>MPa·mm/m²; m</td><td>[S, A] 5.6.3.2, p. 5-15</td></tr>
<tr><td>Method diameter limit</td><td>61</td><td>m</td><td>[S, A] 5.6.3.1, p. 5-15</td></tr>
<tr><td>Nominal floor, 15 m ≤ D &lt; 36 m</td><td>{w['floor_mm']:.3f}</td><td>mm</td><td>[S, A] 5.6.1.1, p. 5-12</td></tr>
<tr><td>Sd; St for {esc(i['grade'])}</td><td>{i['design_mpa']}; {i['test_mpa']}</td><td>MPa</td><td>[S, A] Table 5-2a (SI), p. 5-13</td></tr>
<tr><td>Plate cap for {esc(i['grade'])}</td><td>40.000</td><td>mm</td><td>[S, A] 4.2.2(e), p. 4-2</td></tr>
<tr><td>Design temperature</td><td>{i['design_temperature_c']:.0f}</td><td>°C</td><td>[H]; the defaults refuse above 93 °C, 1.1.1</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources. [S, A] values are as recorded in <code>defaults.py</code>; not re-checked in this run (F2).</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Courses are sized from the bottom up. For a course whose bottom lies a height h above the tank bottom, the head is H − h. The design thickness is td = 4.9 D (H − h − 0.3) G / Sd + CA and the hydrostatic test thickness is tt = 4.9 D (H − h − 0.3) / St, in mm with D and heads in m and stresses in MPa; a negative bracket is taken as zero [S]. The required nominal thickness is the largest of td, tt and the nominal floor. The selected plate is the smallest stock plate not below it, with equality judged to a relative 1e-9. The shell mass is π D Σ(course height × selected plate) × density, with plate thickness converted from mm to m, a thin-shell estimate at the specified diameter [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of <code>code_checks.storage_tanks</code> (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Bottom course, h = 0: H − 0.3 = 17.7 m. 4.9 × 30 = 147. td = 147 × 17.7 × 0.9 / 173 + 1.5 = 2341.71 / 173 + 1.5 = 13.536 + 1.5 = 15.036 mm. tt = 147 × 17.7 / 195 = 2601.9 / 195 = 13.343 mm. td governs; the next stock plate is 16.000 mm, and the utilisation is 15.036 / 16 = 0.940 [H].</p>
<p>Course 6, h = 12.0 m: H − h − 0.3 = 5.7 m. td = 147 × 5.7 × 0.9 / 173 + 1.5 = 5.859 mm, below the 6.000 mm floor, so the floor governs [H].</p>
<p>Mass: the selected plates sum to {selected_sum:.0f} mm over eight 2.4 m courses. π × 30 × 2.4 × {selected_sum / 1000:.3f} × 7850 = {w['shell_mass_kg']:.0f} kg [H].</p>
<p>On the bottom course the hydrotest governs only when td &lt; tt. With these inputs that happens below G ≈ {g_cross:.6f}, from (tt − CA) × Sd / (4.9 D (H − 0.3)) [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_code_checks_module_report.py</code> writes the two equations out independently and checks every course of the worked example, both sweeps and the committed <a href="results.json">results.json</a>. A perturbed value must fail the oracle; the report must rebuild byte for byte; the manifest digests must match. <code>tests/code_checks/test_one_foot.py</code> and <code>tests/code_checks/test_api650_defaults.py</code> cover input refusals, the floor bands and the plate caps [T]. The comparator is a closed-form hand calculation of the same equations; no published worked tank and no measured result is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Course</th><th>Bottom [m]</th><th>Head [m]</th><th>td [mm]</th><th>tt [mm]</th><th>Required [mm]</th><th>Selected [mm]</th><th>Utilisation [-]</th><th>Governing</th></tr></thead><tbody>{course_rows}</tbody></table>
<p class="caption">Table 4. Worked-example courses from the public API.</p>
<table><thead><tr><th>G [-]</th><th>td [mm]</th><th>tt [mm]</th><th>Selected [mm]</th><th>Governing</th></tr></thead><tbody>{g_rows}</tbody></table>
<p class="caption">Table 5. Bottom course against specific gravity; other inputs as the worked example.</p>
<figure>{figure}<figcaption>Figure 1. Bottom-course td (solid) and tt (dashed) against G from the public API [S]. The lines cross at G ≈ {g_cross:.6f}.</figcaption></figure>
<table><thead><tr><th>D [m]</th><th>Floor [mm]</th><th>td [mm]</th><th>tt [mm]</th><th>Selected [mm]</th><th>Shell mass [t]</th></tr></thead><tbody>{d_rows}</tbody></table>
<p class="caption">Table 6. Bottom course and shell mass against diameter, with the lowest-course floor at each diameter. For 3.2 m &lt; D &lt; 15 m, the lowest course uses 6.000 mm and the upper courses use 5.000 mm [S, A] 5.6.1.1 Note 4. Other inputs match the worked example.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, open.</b> With the edition defaults the status is always <code>NOT_EVALUATED</code>, because the defaults carry source text but no wiki <code>Citation</code>. The gaps reported for the worked example are:<ul>{gaps}</ul> This is the module's fail-closed design; a qualified result needs Citation records for the method, the material, the diameter limit and the floor [S].</li>
<li><b>F2, open.</b> The coefficients, floors, allowables and plate caps in <code>defaults.py</code> are not re-checked against the incorporated copy in this run; the host returned HTTP 403 through the build session's proxy. Their correctness rests on the module record [S].</li>
<li><b>F3, open.</b> <code>test_level_m</code> enters no thickness: both equations use the design level H, as the module docstring states. A tank hydrotested to a different level is not represented [S].</li>
<li><b>F4, open.</b> The shell mass uses the specified diameter and excludes roof, bottom, wind girders and appurtenances [S].</li>
<li><b>F5, open.</b> The base <code>OneFootBasis</code> applies one floor to every course and the base <code>MaterialAllowables</code> applies no plate cap; only the edition defaults add the bottom-course floor and the cap. A caller-built basis must supply both [S].</li>
<li>NOT_EVALUATED: the variable-design-point method (5.6.4) for D above 61 m, wind and seismic loads, roof and bottom design, nozzle reinforcement, low-temperature toughness, Appendix M service above 93 °C, and tank approval.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F1 should be closed by adding Citation records for the API 650 eleventh edition once the values are checked (F2) against the incorporated copy. Follow-up reports are recommended for the other code_checks sub-modules: <code>storage_tanks/ifrt.py</code> and <code>storage_tanks/report.py</code>, <code>dnv_os_f101.py</code>, <code>pipe_bending_capacity.py</code>, <code>stored_energy.py</code>, <code>plan_appraisal.py</code> with <code>plan_appraisal_report.py</code>, and <code>workflow.py</code>.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[A] API 650 eleventh edition (June 2007), addenda 1 to 3, errata October 2011, as incorporated by reference: <code>https://law.resource.org/pub/us/cfr/ibr/002/api.650.2007.pdf</code>; clause and table numbers only, as recorded in <code>defaults.py</code>.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    if not math.isfinite(g_cross):
        raise ValueError("crossover specific gravity is not finite")
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# code_checks module report: storage-tank one-foot shell sizing

The [module report](index.html) reviews `src/digitalmodel/code_checks/storage_tanks`,
the core of `code_checks`. It sizes the shell courses of one synthetic 30 m tank
by the API 650 one-foot method by hand and through the public API, and sweeps
specific gravity and diameter. Revision B corrects the bottom-course floor
in the diameter sweep. Five open findings are recorded. Other code_checks
modules are outside the scope of this report.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_code_checks_module_report.py --output-dir docs/reports/modules/code_checks
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_code_checks_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
"""


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    if isinstance(output_dir, str) and not output_dir.strip():
        raise ValueError("output_dir must not be empty")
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
    parser.add_argument("--output-dir", required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
