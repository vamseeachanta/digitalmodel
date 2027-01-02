# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the pipe cross-section module report (#3310)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/structural/pipe_cross_section"
CHANGES = [{
    "revision": "A", "date": "2026-12-21",
    "change": (
        "Initial module report: code review, hand-calculated section-property "
        "worked example and sweeps. Impossible geometry (a wall thicker than "
        "the radius, negative coating thickness, invalid layer "
        "densities) now raises ValueError; it had produced a negative bore and "
        "a positive, meaningless mass. Steel-only section properties promised "
        "by the calculator docstring are added."
    ),
},
   {"revision": "B", "date": "2026-12-27", "change":
    "Correct the density limits and displacement units. Freeze the layer geometry and plot solid steel without a bore."},
   {"revision": "C", "date": "2027-01-01", "change":
    "Include bore contents in mass and buoyancy. The empty-bore example is unchanged."}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "calculator.py", "models.py", "visualization.py",
        "docs/worked-layered-pipe-buoyancy.md",
    )
] + [
    "scripts/reports/build_pipe_cross_section_module_report.py",
    "tests/reporting/test_pipe_cross_section_module_report.py",
    "tests/structural/pipe_cross_section/test_section_properties.py",
    "tests/structural/pipe_cross_section/test_mass_inputs.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "PipeLayer": (
        "Name; inner and outer diameter [mm]; density [kg/m³].",
        "Layer thickness [mm], area [m²], mass per length [kg/m] and weight per length [kN/m, g = 9.81].",
    ),
    "PipeCrossSectionConfig": (
        "Steel OD and wall [mm]; coating and concrete thickness [mm]; densities [kg/m³].",
        "Configuration record with from_inches, from_dict and to_dict.",
    ),
    "BuoyancyResult": (
        "Displaced volume, buoyancy and submerged values.",
        "Result record; to_dict rounds for display.",
    ),
    "CoatingType": ("-", "Layer classification enum."),
    "InternalContents": ("-", "Contents label. The supplied fluid density determines mass (F4)."),
    "inch_to_mm": ("Length [in].", "Length [mm], 1 in = 25.4 mm exactly."),
    "mm_to_inch": ("Length [mm].", "Length [in]."),
    "PipeCrossSection": (
        "As PipeCrossSectionConfig; validated on construction.",
        "Layers; bore and outer diameter [mm]; displaced volume [m³/m], dry mass, buoyancy and submerged mass [kg/m] and force [kN/m]; steel section properties [m², m⁴, m³, m].",
    ),
    "PipeCrossSectionVisualizer": (
        "A PipeCrossSection.",
        "Plotly figures, an HTML page, a static image and a CSV of the layer table.",
    ),
    "generate_html_report": ("PipeCrossSection; output path.", "Interactive HTML page path."),
    "export_static_image": ("PipeCrossSection; output path.", "PNG or SVG path, or None without kaleido."),
    "export_csv": ("PipeCrossSection; output path.", "CSV path of the layer table."),
    "cli_main": ("Command-line arguments or a YAML file.", "Console summary and report files."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a product or design.
INPUTS = {
    "steel_od_mm": 200.0, "steel_wt_mm": 10.0, "steel_density": 7800.0,
    "lpp_thickness_mm": 3.0, "lpp_density": 900.0,
    "concrete_thickness_mm": 40.0, "concrete_density": 2400.0,
    "seawater_density": 1025.0, "internal_fluid_density": 0.0,
    "sweep_wall_mm": [2.0, 5.0, 10.0, 20.0, 50.0, 100.0],
    "sweep_concrete_mm": [0.0, 20.0, 40.0, 60.0, 80.0],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def pipe_kwargs(inputs, **override):
    keys = ("steel_od_mm", "steel_wt_mm", "steel_density", "lpp_thickness_mm",
            "lpp_density", "concrete_thickness_mm", "concrete_density",
            "seawater_density", "internal_fluid_density")
    return {**{k: inputs[k] for k in keys}, **override}


def summary(pipe):
    """Unrounded API outputs for one cross-section."""
    out = dict(pipe.get_section_properties())
    out["shape_factor"] = (pipe.steel_plastic_section_modulus_m3
                           / pipe.steel_elastic_section_modulus_m3)
    out.update({
        "inner_diameter_mm": pipe.inner_diameter_mm,
        "outer_diameter_mm": pipe.outer_diameter_mm,
        "layers": [{"name": layer.name, "area_m2": layer.cross_sectional_area_m2,
                    "mass_kg_m": layer.weight_per_meter_kg} for layer in pipe.layers],
        "dry_mass_kg_m": pipe.total_weight_in_air_kg_m,
        "displaced_volume_m3_m": pipe.displaced_volume_m3_m,
        "displaced_mass_kg_m": pipe.buoyancy_force_kg_m,
        "submerged_mass_kg_m": pipe.submerged_weight_kg_m,
        "submerged_weight_kN_m": pipe.submerged_weight_kN_m,
        "is_buoyant": pipe.is_buoyant,
    })
    return out


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.structural.pipe_cross_section import PipeCrossSection

    i = INPUTS
    return {
        "inputs": i,
        "worked": summary(PipeCrossSection(**pipe_kwargs(i))),
        "wall_sweep": [summary(PipeCrossSection(**pipe_kwargs(i, steel_wt_mm=t)))
                       for t in i["sweep_wall_mm"]],
        "concrete_sweep": [summary(PipeCrossSection(**pipe_kwargs(i, concrete_thickness_mm=c)))
                           for c in i["sweep_concrete_mm"]],
    }


def inventory_rows():
    """Bind the inventory to the package's declared public names."""
    tree = ast.parse((ROOT / PACKAGE / "__init__.py").read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, ast.Assign) and any(
                isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            names = [e.value for e in node.value.elts if e.value != "__version__"]
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from __all__")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def prop_cells(s):
    return (f"<td>{s['steel_area_m2'] * 1e4:.3f}</td><td>{s['steel_second_moment_m4'] * 1e6:.4f}</td>"
            f"<td>{s['steel_elastic_section_modulus_m3'] * 1e6:.2f}</td>"
            f"<td>{s['steel_plastic_section_modulus_m3'] * 1e6:.2f}</td>"
            f"<td>{s['shape_factor']:.4f}</td><td>{s['steel_radius_of_gyration_m'] * 1e3:.2f}</td>")


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w = data["inputs"], data["worked"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    prop_head = ("<thead><tr><th>Case</th><th>A [cm²]</th><th>I [10⁻⁶ m⁴]</th><th>Z [cm³]</th>"
                 "<th>Zp [cm³]</th><th>Zp/Z [-]</th><th>r [mm]</th></tr></thead>")
    wall_rows = "".join(
        f"<tr><td>t = {t:.3f} mm (D/t = {i['steel_od_mm'] / t:.0f})</td>{prop_cells(s)}</tr>"
        for t, s in zip(i["sweep_wall_mm"], data["wall_sweep"]))
    conc_rows = "".join(
        f"<tr><td>{c:.0f} mm</td><td>{s['outer_diameter_mm']:.1f}</td><td>{s['dry_mass_kg_m']:.2f}</td>"
        f"<td>{s['displaced_mass_kg_m']:.2f}</td><td>{s['submerged_mass_kg_m']:.2f}</td>"
        f"<td>{'floats' if s['is_buoyant'] else 'sinks'}</td></tr>"
        for c, s in zip(i["sweep_concrete_mm"], data["concrete_sweep"]))
    layer_rows = "".join(
        f"<tr><td>{esc(L['name'])}</td><td>{L['area_m2']:.6f}</td><td>{L['mass_kg_m']:.3f}</td></tr>"
        for L in w["layers"])
    # Figure: shape factor against D/t, with the thin-wall and solid-bar limits.
    pts = [(i["steel_od_mm"] / t, s["shape_factor"]) for t, s in zip(i["sweep_wall_mm"], data["wall_sweep"])]

    def xy(dt, f):
        import math
        x = 70 + 560 * (math.log10(dt) - math.log10(2)) / (math.log10(100) - math.log10(2))
        y = 170 - 140 * (f - 1.2) / (1.75 - 1.2)
        return x, y
    poly = " ".join(f"{xy(dt, f)[0]:.1f},{xy(dt, f)[1]:.1f}" for dt, f in pts)
    dots = "".join(f'<circle cx="{xy(dt, f)[0]:.1f}" cy="{xy(dt, f)[1]:.1f}" r="4" fill="var(--brand)"/>'
                   for dt, f in pts)
    y_thin, y_solid = xy(2, 4 / 3.141592653589793)[1], xy(2, 16 / (3 * 3.141592653589793))[1]
    figure = (f'<svg viewBox="0 0 720 210" role="img" aria-label="Shape factor against D/t">'
              f'<line x1="70" y1="{y_thin:.1f}" x2="630" y2="{y_thin:.1f}" stroke="currentColor" stroke-dasharray="4 3"/>'
              f'<text x="640" y="{y_thin + 4:.1f}">4/π</text>'
              f'<line x1="70" y1="{y_solid:.1f}" x2="630" y2="{y_solid:.1f}" stroke="currentColor" stroke-dasharray="4 3"/>'
              f'<text x="640" y="{y_solid + 4:.1f}">16/(3π)</text>'
              f'<polyline points="{poly}" fill="none" stroke="var(--brand)" stroke-width="2"/>{dots}'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<text x="60" y="195">D/t = 2</text><text x="590" y="195">D/t = 100</text>'
              f'<text x="300" y="205">log scale</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Pipe cross-section module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Pipe cross-section module report</h1>
<p>Geometry, mass, buoyancy and steel section properties of a coated pipe; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic steel pipe of outside diameter 200.000 mm and wall 10.000 mm, the public API gives a steel area of {w['steel_area_m2'] * 1e4:.3f} cm², a second moment of area of {w['steel_second_moment_m4'] * 1e6:.4f} × 10⁻⁶ m⁴, an elastic section modulus of {w['steel_elastic_section_modulus_m3'] * 1e6:.2f} cm³ and a plastic section modulus of {w['steel_plastic_section_modulus_m3'] * 1e6:.2f} cm³ [H, S]. With a 3.000 mm coating and a 40.000 mm concrete layer the pipe sinks with a submerged mass of {w['submerged_mass_kg_m']:.2f} kg/m in water of 1025 kg/m³ [H, S]. All values agree with the closed forms in section 5 to a relative tolerance of 1e-12, and the section properties also agree with an independent numerical integration over the annulus [T].</p>
<p>The code review found two defects, now fixed. A wall thicker than the radius gave a negative bore and, because the annulus area squares the radii, a positive mass for a section that cannot exist; a negative coating thickness was silently dropped. Both now raise ValueError. The calculator docstring listed section properties that did not exist; steel-only properties are added. Four further findings are recorded in section 8 without a change in method. The module computes geometry and mass only; no pressure containment, collapse, bending capacity or on-bottom stability check is made.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> builds a steel pipe with an optional anti-corrosion coating and an optional concrete layer, and reports layer geometry, mass per length, displaced volume and submerged mass [S]. This report covers the public names in the package <code>__all__</code>, one worked example and two single-variable sweeps. The existing <a href="../../../../src/digitalmodel/structural/pipe_cross_section/docs/worked-layered-pipe-buoyancy.md">layered pipe buoyancy worked example</a> derives mass and displacement by circle integrals for a bare and a coated pipe [W]; this report adds the section properties.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a catalogue pipe, a material grade or a design case. No module default density is used.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Steel outside diameter D</td><td>{i['steel_od_mm']:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>Steel wall t</td><td>{i['steel_wt_mm']:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>Steel density</td><td>{i['steel_density']:.0f}</td><td>kg/m³</td><td>[H]</td></tr>
<tr><td>Coating thickness and density</td><td>{i['lpp_thickness_mm']:.3f}; {i['lpp_density']:.0f}</td><td>mm; kg/m³</td><td>[H]; entered through the <code>lpp_*</code> fields</td></tr>
<tr><td>Concrete thickness and density</td><td>{i['concrete_thickness_mm']:.3f}; {i['concrete_density']:.0f}</td><td>mm; kg/m³</td><td>[H]</td></tr>
<tr><td>Water density</td><td>{i['seawater_density']:.0f}</td><td>kg/m³</td><td>[H]</td></tr>
<tr><td>Internal fluid density</td><td>{i['internal_fluid_density']:.0f}</td><td>kg/m³</td><td>[H]; sealed, empty bore</td></tr>
<tr><td>Gravity in kN/m outputs</td><td>9.81</td><td>m/s²</td><td>[S] module constant; finding F3</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Each layer is a concentric annulus of inner diameter d and outer diameter D. Area A = π (D² − d²) / 4 and mass per length m = ρ A. Displaced volume per length is the full outer disk, π D<sub>out</sub>² / 4, for a fully immersed pipe with a sealed bore; submerged mass is dry mass less displaced water mass [S, W].</p>
<p>Steel section properties, coatings excluded. Second moment of area about a diameter: I = ∫ y² dA = ∫₀²π ∫<sub>r</sub><sup>R</sup> s² sin²θ · s ds dθ = π (R⁴ − r⁴) / 4 = π (D⁴ − d⁴) / 64. Polar moment J = 2 I by the perpendicular-axis theorem. Elastic section modulus Z = I / (D / 2). Plastic section modulus Zp = 2 × first moment of the half annulus about the diameter = 2 ∫₀^π ∫<sub>r</sub><sup>R</sup> s sinθ · s ds dθ = (4 / 3)(R³ − r³) = (D³ − d³) / 6. Radius of gyration r<sub>g</sub> = √(I / A). These are derived here from the integrals; no tabulated value is used [H].</p>
<p>Two limits check the shape factor Zp / Z: a thin wall tends to 4 / π = 1.2732 and a solid bar (d = 0) gives 16 / (3π) = 1.6977, both from the formulas above [H].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>, excluding <code>__version__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Steel: d = 200 − 2 × 10 = 180 mm. A = π (0.2² − 0.18²) / 4 = π × 0.0076 / 4 = 5.96903e-3 m². I = π (0.2⁴ − 0.18⁴) / 64 = π × 5.5024e-4 / 64 = 2.70098e-5 m⁴. J = 5.40197e-5 m⁴. Z = 2.70098e-5 / 0.1 = 2.70098e-4 m³. Zp = (0.2³ − 0.18³) / 6 = 0.002168 / 6 = 3.61333e-4 m³. Zp / Z = 1.3378. r<sub>g</sub> = √(2.70098e-5 / 5.96903e-3) = 0.067268 m [H].</p>
<p>Mass: steel 5.96903e-3 × 7800 = 46.558 kg/m. Coating, 200 to 206 mm: π (0.206² − 0.2²) / 4 = 1.91322e-3 m², × 900 = 1.722 kg/m. Concrete, 206 to 286 mm: π (0.286² − 0.206²) / 4 = 3.09132e-2 m², × 2400 = 74.192 kg/m. Dry mass 122.472 kg/m. Displaced volume π × 0.286² / 4 = 6.42424e-2 m³/m, displaced mass 65.848 kg/m; submerged mass 56.624 kg/m; the pipe sinks [H].</p>
<table><thead><tr><th>Layer</th><th>Area [m²]</th><th>Mass [kg/m]</th></tr></thead><tbody>{layer_rows}</tbody></table>
<p class="caption">Table 4. Worked-example layers from the public API.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/structural/pipe_cross_section/test_section_properties.py</code> asserts the worked values from closed forms written out with numbers, compares A, I and Zp with an independent midpoint integration over the annulus (a quadrature that does not call the formulas), checks the two shape-factor limits and checks that impossible inputs raise ValueError. <code>tests/reporting/test_pipe_cross_section_module_report.py</code> repeats the oracle on the committed <a href="results.json">results.json</a>, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator classes are closed-form hand calculation and an independent numerical integral; no measured or cross-solver comparison exists for this module.</p>
<h2 id="s7">7. Results</h2>
<table>{prop_head}<tbody><tr><td>Worked example</td>{prop_cells(w)}</tr></tbody></table>
<p class="caption">Table 5. Worked-example steel section properties.</p>
<table>{prop_head}<tbody>{wall_rows}</tbody></table>
<p class="caption">Table 6. Wall sweep at D = 200.000 mm. The last row, t = D / 2, is a solid bar.</p>
<figure>{figure}<figcaption>Figure 1. Shape factor Zp / Z against D / t from the public API, with the thin-wall limit 4/π and the solid-bar value 16/(3π) dashed [H, S].</figcaption></figure>
<table><thead><tr><th>Concrete</th><th>Outer diameter [mm]</th><th>Dry mass [kg/m]</th><th>Displaced mass [kg/m]</th><th>Submerged mass [kg/m]</th><th>State</th></tr></thead><tbody>{conc_rows}</tbody></table>
<p class="caption">Table 7. Concrete thickness sweep, other inputs as the worked example; sealed empty bore, fully immersed.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> A wall thicker than the radius gave a negative bore; the annulus area squares the radii, so the steel mass came out positive for a section that cannot exist (OD 100 mm, wall 60 mm gave a bore of −20 mm and 59.19 kg/m). A negative coating thickness was silently omitted, and <code>from_dict</code> without an OD or wall built a zero pipe. The calculator requires finite densities. Steel and present coatings require positive density. Fluid densities may be zero but cannot be negative. Coating densities for absent layers need only be finite. A wall of exactly D / 2 is accepted as a solid bar [S, T].</li>
<li><b>F2, fixed.</b> The calculator docstring listed section properties (area, moment of inertia) that no function returned. Steel-only A, I, J, Z, Zp and r<sub>g</sub> are added with <code>get_section_properties()</code> [S, T].</li>
<li><b>F3, open.</b> The kN/m outputs use g = 9.81 m/s², 0.034 % above standard gravity 9.80665 m/s² [G]. The kg/m mass-equivalent outputs are unaffected. A change would move every kN/m value and existing pinned tests, so it is left for a decision.</li>
<li><b>F4, fixed.</b> The mass per unit length now includes bore area times <code>internal_fluid_density</code>. The contents label alone selects no density. With 500 mm steel OD, 10.000 mm wall and 1025 kg/m³ inside and outside, the synthetic submerged mass is 105.063 kg/m [T].</li>
<li><b>F5, open.</b> The default densities (steel 7850, coating 1100, concrete 3000, water 1025 kg/m³) carry no cited source in the module [S]. Callers should supply project values.</li>
<li><b>F6, open.</b> The package docstring lists DNV-ST-F101, API 5L and ISO 21809 under "Standards Compliance", but no clause of any of them is implemented; the module computes geometry and mass only [S].</li>
<li>NOT_EVALUATED: pressure containment, collapse, local buckling, bending capacity, ovality, corrosion allowance, fabrication tolerance, coating stiffness contribution, water absorption of concrete, on-bottom stability and any code acceptance check.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 remains open pending a decision on standard gravity for kN/m outputs. F6 is recommended to be reworded to a context statement. Code checks that need the section properties (bending, combined loading) belong in the structural analysis modules, which should read them from this module rather than recompute them.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the derivations in sections 4 and 5.</li>
<li>[G] <a href="https://physics.nist.gov/cgi-bin/cuu/Value?gn">NIST, standard acceleration of gravity</a>, g = 9.80665 m/s² (exact).</li>
<li>[S] Module source; digests below.</li>
<li>[W] <a href="../../../../src/digitalmodel/structural/pipe_cross_section/docs/worked-layered-pipe-buoyancy.md">Layered pipe buoyancy worked example</a>.</li>
<li>[T] The two test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Pipe cross-section module report

The [module report](index.html) reviews `src/digitalmodel/structural/pipe_cross_section`,
works one synthetic coated pipe by hand, including steel section properties,
and sweeps wall thickness and concrete thickness. It records two fixed defects
(impossible geometry accepted; section properties missing) and four open
findings. It computes geometry and mass only, not code capacity.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_pipe_cross_section_module_report.py --output-dir docs/reports/modules/pipe_cross_section
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_pipe_cross_section_module_report.py` checks the hand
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
