# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the asset_integrity/custom pipe-sizing module report (#7853)."""

import argparse
import ast
import copy
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/asset_integrity/custom"
MODULE = f"{PACKAGE}/PipeSizing.py"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report on the core PipeSizing class: public method "
        "inventory, a synthetic single pipe and pipe-in-pipe section worked by "
        "hand, the coated legacy mass and weight chain worked by hand and a "
        "wall-thickness sweep. Two defects fixed: a pipe-in-pipe system raised "
        "KeyError because the equivalent-pipe record it updated did not exist "
        "(F1), and the coated and buoyancy legacy chain raised NameError on an "
        "unbound sectionProperties call (F2)."
    ),
}]
SOURCES = [
    MODULE, f"{PACKAGE}/MaterialProperties.py", f"{PACKAGE}/PipeCapacity.py",
    "scripts/reports/build_custom_module_report.py",
    "tests/reporting/test_custom_module_report.py",
    "tests/asset_integrity/test_pipe_sizing.py",
    "tests/asset_integrity/test_pipe_sizing_7853.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "evaluate_pipe_system_properties": ("cfg with Outer_Pipe, optional Inner_Pipe and Material records.", "Fills section and stiffness records in cfg."),
    "pipe_properties": ("Pipe flag; two of OD, ID and WT [caller's length unit].", "Derives the third dimension, then section and FEA properties."),
    "pipe_section_properties": ("Pipe flag.", "Ao, Ai, Io, Ii, Jo, Ji and the wall A, I, J."),
    "get_fea_properties": ("Pipe flag; E, ν, ρ and grade SMYS/SMUS from cfg.", "Mass per length ρA, EA, EI and GJ, with G = E / (2(1 + ν)) when G is absent."),
    "system_properties": ("-", "Equivalent pipe: the outer pipe, or the sum of both walls for pipe-in-pipe."),
    "get_pipe_system_properties": ("cfg as above.", "The equivalent-pipe record."),
    "pipeProperties": ("Legacy cfg in inches with coating, optional strakes and buoyancy; contents density [kg/m³].", "Steel, insulation and buoyancy sections; equivalentPipe mass [kg/m] and submerged weight [N/m]."),
    "steelSectionProperties": ("Legacy cfg.", "SteelSection A, Ai, Ao, I [in², in⁴]."),
    "insulationSectionProperties": ("Legacy cfg.", "InsulationSection over the coating."),
    "buoyancySectionProperties": ("Legacy cfg with uniform buoyancy thickness.", "BuoyancySection over the insulation."),
    "sectionProperties": ("OD and ID.", "A, Ai, Ao, I of the annulus."),
    "equivalentPipe": ("Legacy cfg; contents density; buoyancy flag.", "equivalentPipe mass and weight per length."),
    "buoyancyFactorAndDiameter": ("-", "Empty stub; returns None (finding F6)."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a product, grade or design.
INPUTS = {
    "outer_od_m": 0.2, "outer_wt_m": 0.01, "inner_od_m": 0.1, "inner_wt_m": 0.008,
    "E_Pa": 200e9, "poisson": 0.3, "rho_steel": 7800.0,
    "smys_Pa": 400e6, "smus_Pa": 500e6,
    "legacy_od_in": 10.0, "legacy_id_in": 9.0, "legacy_coating_in": 1.0,
    "rho_coating": 900.0, "rho_seawater": 1025.0, "rho_contents": 1000.0, "g": 9.81,
    "sweep_wt_m": [0.005, 0.01, 0.02, 0.05, 0.1],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def _pipe(od, wt):
    return {"Geometry": {"Nominal_OD": od, "Nominal_ID": None, "Design_WT": wt},
            "Material": {"Material": "steel", "Material_Grade": "G1"}}


def _cfg(i, outer_wt=None, inner=True):
    return {
        "Outer_Pipe": _pipe(i["outer_od_m"], outer_wt or i["outer_wt_m"]),
        "Inner_Pipe": _pipe(i["inner_od_m"], i["inner_wt_m"]) if inner else None,
        "Material": {"steel": {"E": i["E_Pa"], "Rho": i["rho_steel"], "Poissionsratio": i["poisson"],
                               "Grades": {"G1": {"SMYS": i["smys_Pa"], "SMUS": i["smus_Pa"]}}}},
    }


def _stiff(rec):
    return {k: float(rec[k]) for k in ("A", "I", "J", "MassPerUnitLength", "EA", "EI", "GJ") if k in rec}


def calculate():
    """Call the public class on the synthetic inputs."""
    from digitalmodel.asset_integrity.custom.PipeSizing import PipeSizing

    i = INPUTS
    single = PipeSizing(_cfg(i, inner=False)).get_pipe_system_properties()["section_properties"]["pipe"]
    pip_cfg = _cfg(i)
    system = PipeSizing(pip_cfg).get_pipe_system_properties()["section_properties"]["pipe"]
    legacy = {
        "geometry": {"NominalOD": i["legacy_od_in"], "NominalID": i["legacy_id_in"],
                     "ExternalCoating": {"Thickness": i["legacy_coating_in"]},
                     "Strakes": {"BaseThickness": None}},
        "Material": {"Steel": {"Rho": i["rho_steel"]}, "ExternalCoating": {"Rho": i["rho_coating"]},
                     "SeaWater": {"Rho": i["rho_seawater"]}},
        "default": {"Constants": {"g": i["g"]}},
    }
    out = PipeSizing({}).pipeProperties(copy.deepcopy(legacy), i["rho_contents"])
    sweep = [_stiff(PipeSizing(_cfg(i, outer_wt=t, inner=False)).get_pipe_system_properties()
                    ["section_properties"]["pipe"]) for t in i["sweep_wt_m"]]
    return {
        "inputs": i,
        "single": _stiff(single),
        "inner": _stiff(pip_cfg["Inner_Pipe"]["section_properties"]["pipe"]),
        "system": _stiff(system),
        "legacy": {
            "steel_area_in2": out["SteelSection"]["A"], "steel_bore_in2": out["SteelSection"]["Ai"],
            "steel_I_in4": out["SteelSection"]["I"],
            "coating_area_in2": out["InsulationSection"]["A"],
            "outer_area_in2": out["InsulationSection"]["Ao"],
            "mass_kg_m": out["equivalentPipe"]["massPerUnitLength"],
            "weight_N_m": out["equivalentPipe"]["weightPerUnitLength"],
        },
        "sweep": sweep,
    }


def inventory_rows():
    """Bind the inventory to the public methods of the PipeSizing class."""
    tree = ast.parse((ROOT / MODULE).read_text(encoding="utf-8"))
    cls = next(n for n in tree.body if isinstance(n, ast.ClassDef) and n.name == "PipeSizing")
    names = [n.name for n in cls.body if isinstance(n, ast.FunctionDef) and not n.name.startswith("_")]
    if set(names) != set(INVENTORY):
        raise ValueError("Public method inventory has drifted from PipeSizing")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def cells(r):
    def fmt(key, scale, spec):
        return f"<td>{r[key] * scale:{spec}}</td>" if key in r else "<td>-</td>"
    return (fmt("A", 1e4, ".3f") + fmt("I", 1e6, ".4f") + fmt("J", 1e6, ".4f")
            + fmt("MassPerUnitLength", 1, ".3f") + fmt("EA", 1e-6, ".2f")
            + fmt("EI", 1e-3, ".2f") + fmt("GJ", 1e-3, ".2f"))


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, s, n, y, L = data["inputs"], data["single"], data["inner"], data["system"], data["legacy"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    head = ("<thead><tr><th>Case</th><th>A [cm²]</th><th>I [10⁻⁶ m⁴]</th><th>J [10⁻⁶ m⁴]</th>"
            "<th>m [kg/m]</th><th>EA [MN]</th><th>EI [kN·m²]</th><th>GJ [kN·m²]</th></tr></thead>")
    sweep_rows = "".join(
        f"<tr><td>t = {t * 1e3:.3f} mm (D/t = {i['outer_od_m'] / t:.0f})</td>{cells(r)}</tr>"
        for t, r in zip(i["sweep_wt_m"], data["sweep"]))
    pts = [(i["outer_od_m"] / t, r["EI"] / 1e3) for t, r in zip(i["sweep_wt_m"], data["sweep"])]
    emax = max(p[1] for p in pts)

    def xy(dt, e):
        x = 70 + 560 * (math.log10(dt) - math.log10(2)) / (math.log10(40) - math.log10(2))
        return x, 170 - 140 * e / emax
    poly = " ".join(f"{xy(*p)[0]:.1f},{xy(*p)[1]:.1f}" for p in pts)
    dots = "".join(f'<circle cx="{xy(*p)[0]:.1f}" cy="{xy(*p)[1]:.1f}" r="4" fill="var(--brand)"/>' for p in pts)
    figure = (f'<svg viewBox="0 0 720 210" role="img" aria-label="Bending stiffness against D/t">'
              f'<polyline points="{poly}" fill="none" stroke="var(--brand)" stroke-width="2"/>{dots}'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<line x1="70" y1="30" x2="70" y2="170" stroke="currentColor"/>'
              f'<text x="8" y="35">{emax:.0f} kN·m²</text><text x="60" y="190">D/t = 2</text>'
              f'<text x="580" y="190">D/t = 40</text><text x="300" y="205">log scale</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Asset integrity custom pipe-sizing module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Asset integrity custom pipe-sizing module report</h1>
<p>Section, mass and stiffness properties of single and pipe-in-pipe walls from <code>asset_integrity/custom/PipeSizing.py</code>; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic 0.200 m by 10.000 mm outer pipe around a 0.100 m by 8.000 mm inner pipe, both steel with E = 200 GPa, ν = 0.3 and ρ = 7800 kg/m³, <code>PipeSizing</code> gives a pipe-in-pipe mass of {y['MassPerUnitLength']:.3f} kg/m, EA = {y['EA'] / 1e6:.2f} MN, EI = {y['EI'] / 1e3:.2f} kN·m² and GJ = {y['GJ'] / 1e3:.2f} kN·m² [H, S]. The coated legacy chain gives {L['mass_kg_m']:.3f} kg/m in air with contents and a submerged weight of {L['weight_N_m']:.2f} N/m for a 10.000 in by 9.000 in steel pipe with a 1.000 in coating [H, S]. All values agree with the closed forms in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found two defects, now fixed. A pipe-in-pipe system raised KeyError because <code>system_properties</code> updated an equivalent-pipe record that did not exist (F1). The coated and buoyancy legacy chain raised NameError on an unbound <code>sectionProperties</code> call (F2). Neither path could have returned a value before this revision. Four further findings are recorded in section 8 without a change in method. The class computes section and stiffness properties only; no pressure, collapse or code check is made here.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p><code>{PACKAGE}</code> holds 16 Python files and no package <code>__init__.py</code>. <code>PipeSizing.py</code> is the core: <code>asset_integrity/common/pipe_components.py</code>, <code>fracture_mechanics_components.py</code> and <code>PipeCapacity.py</code> all read its section and stiffness records [S]. This report covers the public methods of the <code>PipeSizing</code> class. <code>MaterialProperties.py</code> (derating and mass routing), <code>PipeCapacity.py</code> (burst, collapse and propagation code checks) and the <code>API579/</code> and <code>ASMEB31/</code> plotting helpers are left to follow-up reports, listed on the issue.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a catalogue pipe, a material grade or a design case. The grade strengths only pass through the record; no check uses them here.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Outer pipe OD; wall</td><td>{i['outer_od_m']:.3f}; {i['outer_wt_m'] * 1e3:.3f}</td><td>m; mm</td><td>[H]</td></tr>
<tr><td>Inner pipe OD; wall</td><td>{i['inner_od_m']:.3f}; {i['inner_wt_m'] * 1e3:.3f}</td><td>m; mm</td><td>[H]</td></tr>
<tr><td>E; ν; steel density</td><td>{i['E_Pa'] / 1e9:.0f}; {i['poisson']:.1f}; {i['rho_steel']:.0f}</td><td>GPa; -; kg/m³</td><td>[H]</td></tr>
<tr><td>SMYS; SMUS (record only)</td><td>{i['smys_Pa'] / 1e6:.0f}; {i['smus_Pa'] / 1e6:.0f}</td><td>MPa</td><td>[H]</td></tr>
<tr><td>Legacy steel OD; ID; coating thickness</td><td>{i['legacy_od_in']:.3f}; {i['legacy_id_in']:.3f}; {i['legacy_coating_in']:.3f}</td><td>in</td><td>[H]</td></tr>
<tr><td>Coating; seawater; contents density</td><td>{i['rho_coating']:.0f}; {i['rho_seawater']:.0f}; {i['rho_contents']:.0f}</td><td>kg/m³</td><td>[H]</td></tr>
<tr><td>Gravity in the legacy weight</td><td>{i['g']:.2f}</td><td>m/s²</td><td>[H], passed through cfg</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public method inventory</h2>
<p>Each wall is a concentric annulus: A = π (D² − d²) / 4, I = π (D⁴ − d⁴) / 64 and J = π (D⁴ − d⁴) / 32 = 2 I. Mass per length is ρA, EA = E A, EI = E I and GJ = G J with G = E / (2 (1 + ν)) when no G is given [S, H]. For pipe-in-pipe the two walls are summed: m = m<sub>o</sub> + m<sub>i</sub> and EA, EI and GJ likewise. That treats the walls as parallel members bending about one axis, with no composite action or annulus contents [S].</p>
<p>The legacy chain works in inches: section areas in in² are converted with 0.0254² m²/in². The mass is m = ρ<sub>s</sub> A<sub>s</sub> + ρ<sub>c</sub> A<sub>c</sub> + ρ<sub>f</sub> A<sub>bore</sub>, and the submerged weight is w = (m − ρ<sub>w</sub> A<sub>outer</sub>) g [S].</p>
<table><thead><tr><th>Public method</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public methods of <code>PipeSizing</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Outer pipe: d = 0.200 − 2 × 0.010 = 0.180 m. A = π (0.04 − 0.0324) / 4 = 5.96903e-3 m²; I = π (0.0016 − 0.00104976) / 64 = 2.70098e-5 m⁴; J = 5.40197e-5 m⁴. m = 7800 × 5.96903e-3 = 46.558 kg/m; EA = 1193.81 MN; EI = 5401.97 kN·m²; G = 200 / 2.6 = 76.923 GPa; GJ = 4155.36 kN·m² [H].</p>
<p>Inner pipe: d = 0.100 − 2 × 0.008 = 0.084 m. A = π (0.01 − 0.007056) / 4 = 2.31221e-3 m²; I = π (1e-4 − 4.9787e-5) / 64 = 2.46482e-6 m⁴. m = 18.035 kg/m; EA = 462.44 MN; EI = 492.96 kN·m² [H].</p>
<p>Pipe-in-pipe: m = 46.558 + 18.035 = 64.594 kg/m; EA = 1656.25 MN; EI = 5894.93 kN·m²; GJ = 4155.36 + 379.20 = 4534.56 kN·m², the inner GJ being 76.923 GPa × 4.92964e-6 m⁴ [H].</p>
<p>Legacy coated pipe: steel A = π (100 − 81) / 4 = 14.9226 in², bore 63.6173 in², coating π (144 − 100) / 4 = 34.5575 in², outer 113.0973 in². m = (14.9226 × 7800 + 34.5575 × 900 + 63.6173 × 1000) × 6.4516e-4 = {L['mass_kg_m']:.3f} kg/m; displaced 113.0973 × 1025 × 6.4516e-4 = 74.790 kg/m; w = ({L['mass_kg_m']:.3f} − 74.790) × 9.81 = {L['weight_N_m']:.2f} N/m [H].</p>
<table>{head}<tbody><tr><td>Outer pipe</td>{cells(s)}</tr><tr><td>Inner pipe</td>{cells(n)}</tr><tr><td>Pipe-in-pipe</td>{cells(y)}</tr></tbody></table>
<p class="caption">Table 4. Worked-example section and stiffness properties from the public class. The pipe-in-pipe record carries only the summed m, EA, EI and GJ; it has no A, I or J.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/asset_integrity/test_pipe_sizing_7853.py</code> asserts the pipe-in-pipe sums and the coated legacy mass and weight from closed forms written out with numbers. Both tests failed on the unfixed code, with KeyError and NameError. <code>tests/reporting/test_custom_module_report.py</code> repeats the oracle on the committed <a href="results.json">results.json</a>, checks that a 0.1 % change in one value fails, rebuilds the report byte for byte and checks the manifest digests [T]. <code>tests/asset_integrity/test_pipe_sizing.py</code> holds the existing section-property tests. The comparator class is a closed-form hand calculation; there is no measured or cross-solver comparison for this module.</p>
<h2 id="s7">7. Results</h2>
<table>{head}<tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 5. Wall sweep of the single outer pipe at D = 0.200 m. The last row, t = D / 2, is a solid bar.</p>
<figure>{figure}<figcaption>Figure 1. Bending stiffness EI against D / t for the single outer pipe from the public class [S].</figcaption></figure>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded outputs in the units of the inputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>system_properties</code> with an inner pipe updated <code>cfg['equivalent_pipe']['section_properties']['pipe']</code>, which was never created, so every pipe-in-pipe call raised KeyError. The record is now created before the sums are written [S, T].</li>
<li><b>F2, fixed.</b> <code>insulationSectionProperties</code> and <code>buoyancySectionProperties</code> called a bare <code>sectionProperties</code>, not the method, so <code>pipeProperties</code> raised NameError for every input. Both now call <code>self.sectionProperties</code> [S, T].</li>
<li><b>F3, open.</b> The nesting check compares the inner OD with the outer bore. Individual pipe dimensions remain unchecked. An ID at or above the OD, a negative wall or two missing dimensions give negative areas or a TypeError, not a ValueError. Callers in <code>common/</code> pass configured records, so the change is left for a decision with those callers.</li>
<li><b>F4, open.</b> <code>get_fea_properties</code> writes a derived G into the shared material record when G is absent. A misspelt key still triggers derivation [S].</li>
<li><b>F5, open.</b> In the legacy chain the buoyancy branch ignores strakes, and the strakes branch ignores buoyancy. A pipe with both is not represented [S].</li>
<li><b>F6, open.</b> <code>buoyancyFactorAndDiameter</code> is an empty stub that returns None [S].</li>
<li>NOT_EVALUATED: composite action between the walls of a pipe-in-pipe, annulus contents and centralisers, the mass of contents in the new-style records, and every pressure, collapse and code check (in <code>PipeCapacity.py</code>, outside this report).</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 should be closed with a ValueError on impossible geometry once the two <code>common/</code> callers are checked. The duplicated pipe-section code in <code>structural/pipe_capacity/custom/PipeSizing.py</code> should be compared with this file, and one copy should be retired. Follow-up reports are recommended for <code>MaterialProperties.py</code> and <code>PipeCapacity.py</code>.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the derivations in sections 4 and 5.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Asset integrity custom pipe-sizing module report

The [module report](index.html) reviews the core of `src/digitalmodel/asset_integrity/custom`,
the `PipeSizing` class. It works a synthetic single pipe, a pipe-in-pipe and a
coated legacy pipe by hand and sweeps wall thickness. It records two fixed
defects (pipe-in-pipe KeyError; legacy chain NameError) and four open findings.
It computes section, mass and stiffness properties only, not code capacity.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_custom_module_report.py --output-dir docs/reports/modules/custom
```

The builder uses the standard library and the public class only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_custom_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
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
