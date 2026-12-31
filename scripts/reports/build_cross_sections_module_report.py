# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the subsea cross-sections module report (#7866)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/subsea/cross_sections"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: public API inventory, a three-layer bonded "
        "section worked by hand (area, dry mass, axial rigidity EA and "
        "equivalent modulus), the five bundled fixtures validated. The schema "
        "now refuses a wall thicker than the radius (F1: OD 10 mm with a 6 mm "
        "wall had a -2 mm bore and was reported valid), two dimensions in "
        "different units (F2: 100 mm + 2 x 0.01 m was added as 100.02 mm) and "
        "a boolean value (F3: True was read as 1.0)."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": "Compare redundant dimensions relative to wall thickness. Identify the "
              "missing fixture properties and packed-component model in F4. "
              "The worked example is unchanged.",
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "schema.py", "calculations.py", "validation.py", "io.py", "reporting.py",
    )
] + [
    "scripts/reports/build_cross_sections_module_report.py",
    "tests/reporting/test_cross_sections_module_report.py",
    "tests/subsea/cross_sections/test_schema_review_7866.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "CrossSectionDefinition": (
        "Id, name, family, duty, radial layers, packed components, provenance list.",
        "Validated definition; layer sources declared, radial layers contiguous within 1e-6 in their own unit.",
    ),
    "RadialLayer": (
        "Name, role, material; two or three of inner diameter, outer diameter, thickness [mm, m or inch]; density [kg/m^3]; provenance.",
        "Validated layer with derived diameters. When all three dimensions are given, "
        "the wall inferred from the diameters must match the stated thickness within 1e-6 relative.",
    ),
    "PackedComponent": (
        "Name, type, service role, material, count; diameter and wall [length]; pressure [bar, MPa]; voltage [kV, V].",
        "Validated umbilical bundle element; no packing geometry is computed.",
    ),
    "Provenance": ("Source id and type; citation, path, note, derived_from.", "Traceability record."),
    "UnitValue": ("Finite number and a controlled unit string.", "Value record; no unit conversion."),
    "ValidationIssue": ("Code, path, message, severity.", "Issue record."),
    "ValidationReport": ("Validity flag, errors, warnings, summary.", "Report record."),
    "validate_cross_section": ("Definition object or mapping.", "ValidationReport; never raises for a schema error."),
    "load_cross_section_fixture": ("YAML or JSON path.", "CrossSectionDefinition."),
    "dump_cross_section_fixture": ("Definition and output path.", "Stable YAML or JSON file."),
    "CrossSectionReport": ("-", "Fixtures, de-duplicated provenance and caveats."),
    "ReportFixture": ("-", "Definition, SVG sketch and caveat tags."),
    "build_report_model": ("Fixture paths, or the bundled fixtures.", "CrossSectionReport."),
    "render_markdown_report": ("CrossSectionReport.", "Markdown comparison text."),
    "render_html_report": ("CrossSectionReport.", "HTML comparison page."),
}
# [H] synthetic inputs in metres, chosen for clean hand arithmetic; not a product.
INPUTS = {
    "layers": [
        {"name": "core", "inner_m": 0.0, "outer_m": 0.02, "density": 8000.0, "modulus_pa": 1.0e11},
        {"name": "insulation", "inner_m": 0.02, "outer_m": 0.04, "density": 1000.0, "modulus_pa": 1.0e9},
        {"name": "sheath", "inner_m": 0.04, "outer_m": 0.05, "density": 1000.0, "modulus_pa": 1.0e9},
    ],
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
    """Call the public API on the synthetic inputs and the bundled fixtures."""
    from digitalmodel.subsea.cross_sections import RadialLayer, validate_cross_section
    from digitalmodel.subsea.cross_sections.calculations import (
        BondedAxialLayer, bonded_axial_stiffness, calculate_annular_layer)
    from digitalmodel.subsea.cross_sections.io import load_cross_section_fixture
    from digitalmodel.subsea.cross_sections.reporting import fixture_paths

    source = {"source_id": "report-7866", "source_type": "project_assumption"}
    rows, bonded = [], []
    for spec in INPUTS["layers"]:
        layer = RadialLayer(
            name=spec["name"], role=spec["name"], material="synthetic", provenance=source,
            inner_diameter={"value": spec["inner_m"], "unit": "m"},
            outer_diameter={"value": spec["outer_m"], "unit": "m"},
            density={"value": spec["density"], "unit": "kg/m^3"})
        props = calculate_annular_layer(layer)
        rows.append({"name": spec["name"], "area_m2": props.area_m2,
                     "mass_kg_m": props.mass_per_length_kg_m})
        bonded.append(BondedAxialLayer(layer=layer, youngs_modulus_pa=spec["modulus_pa"],
                                       modulus_unit="Pa", modulus_provenance=source))
    ea = bonded_axial_stiffness(bonded)
    fixtures = []
    for path in fixture_paths():
        definition = load_cross_section_fixture(path)
        report = validate_cross_section(definition)
        fixtures.append({"file": path.name, "id": definition.id, "family": definition.family,
                         "radial_layers": len(definition.radial_layers),
                         "packed_components": len(definition.packed_components),
                         "is_valid": report.is_valid})
    return {
        "inputs": INPUTS,
        "layers": rows,
        "bonded": {"axial_stiffness_n": ea.axial_stiffness_n, "area_m2": ea.area_m2,
                   "equivalent_modulus_pa": ea.equivalent_modulus_pa},
        "dry_mass_kg_m": sum(r["mass_kg_m"] for r in rows),
        "fixtures": fixtures,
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
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    b = data["bonded"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    input_rows = "".join(
        f"<tr><td>{esc(s['name'])}</td><td>{s['inner_m'] * 1000:.3f}</td><td>{s['outer_m'] * 1000:.3f}</td>"
        f"<td>{s['density']:.0f}</td><td>{s['modulus_pa']:.3e}</td><td>[H]</td></tr>"
        for s in data["inputs"]["layers"])
    layer_rows = "".join(
        f"<tr><td>{esc(r['name'])}</td><td>{r['area_m2']:.6e}</td><td>{r['mass_kg_m']:.6f}</td>"
        f"<td>{s['modulus_pa'] * r['area_m2']:.6e}</td></tr>"
        for r, s in zip(data["layers"], data["inputs"]["layers"]))
    fixture_rows = "".join(
        f"<tr><td><code>{esc(f['file'])}</code></td><td>{esc(f['family'])}</td><td>{f['radial_layers']}</td>"
        f"<td>{f['packed_components']}</td><td>{'valid' if f['is_valid'] else 'invalid'}</td></tr>"
        for f in data["fixtures"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Subsea cross-sections module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Subsea cross-sections module report</h1>
<p>Schema, validation, layer mass and bonded axial rigidity of cable, umbilical and pipeline cross-sections; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic three-layer bonded section of outside diameter 50.000 mm, the module gives a material area of {b['area_m2']:.6e} m², a dry mass of {data['dry_mass_kg_m']:.6f} kg/m and an axial rigidity EA of {b['axial_stiffness_n']:.6e} N, an equivalent modulus of {b['equivalent_modulus_pa']:.6e} Pa [H, S]. These agree with the closed forms of section 5 to a relative tolerance of 1e-12 [T]. The five bundled fixtures validate [S, T].</p>
<p>The code review found three schema defects, now fixed. A wall thicker than the radius gave a negative derived bore and the definition was reported valid (F1). Two dimensions in different units were combined without conversion (F2). A boolean was read as 1.0 (F3). Each now raises a validation error. Three findings stay open (section 8). The module computes geometry, mass and elementary axial rigidity only; no strength, bending, buoyancy, thermal, electrical or code acceptance check is made.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> defines source-backed cross-sections for offshore wind cables, umbilicals and rigid flowlines, validates them and renders a fixture comparison [S]. <code>calculations.py</code> adds the area and mass of one annular layer and the equal-strain axial rigidity of fully bonded layers; these two functions are not in the package <code>__all__</code> and are imported from the submodule. This report covers the public names, the two calculation functions, one worked example and the bundled fixtures.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a catalogue cable, a material grade or a design case. The calculation functions accept metres and Pa only; no unit conversion or material lookup is made [S].</p>
<table><thead><tr><th>Layer</th><th>Inner diameter [mm]</th><th>Outer diameter [mm]</th><th>Density [kg/m³]</th><th>E [Pa]</th><th>Source</th></tr></thead><tbody>{input_rows}</tbody></table>
<p class="caption">Table 2. Numbers used, with sources. Dimensions are entered in metres; millimetres are shown.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Each layer is a concentric annulus: A = π (D² − d²) / 4 and m/L = ρ A (circle area and density, OpenStax Prealgebra 2e §9.5 and University Physics Vol. 1 §14.1, as cited in the module) [S]. Fully bonded layers under one axial strain carry additive forces, so EA = Σ E<sub>i</sub> A<sub>i</sub> and E<sub>eq</sub> = Σ E<sub>i</sub> A<sub>i</sub> / Σ A<sub>i</sub> (University Physics Vol. 1 §12.3) [S]. Layers must touch exactly; gaps and overlaps are refused.</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Core, 0 to 20 mm: A = π × 0.02² / 4 = π × 1.0e-4 = 3.141593e-4 m²; m/L = 8000 × A = 2.513274 kg/m; EA = 1.0e11 × A = 3.141593e7 N. Insulation, 20 to 40 mm: A = π (0.04² − 0.02²) / 4 = 3π × 1.0e-4 = 9.424778e-4 m²; m/L = 0.942478 kg/m; EA = 9.424778e5 N. Sheath, 40 to 50 mm: A = π (0.05² − 0.04²) / 4 = 2.25π × 1.0e-4 = 7.068583e-4 m²; m/L = 0.706858 kg/m; EA = 7.068583e5 N [H].</p>
<p>Totals: A = 6.25π × 1.0e-4 = 1.963495e-3 m², the full 50 mm disk; dry mass 4.162610 kg/m; EA = (10.0 + 0.3 + 0.225)π × 1.0e6 = 3.306525e7 N; E<sub>eq</sub> = 3.306525e7 / 1.963495e-3 = 1.684000e10 Pa. The core carries 95.0 % of EA with 16.0 % of the area [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_cross_sections_module_report.py</code> checks the committed <a href="results.json">results.json</a> and a fresh API call against the closed forms above written with numbers, shows that a 0.1 % error fails that check, rebuilds the report byte for byte and checks the manifest digests. <code>tests/subsea/cross_sections/test_schema_review_7866.py</code> holds the F1 to F3 counterexamples [T]. The comparator class is closed-form hand calculation; no measured or cross-solver comparison exists for this module.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Layer</th><th>Area [m²]</th><th>Mass [kg/m]</th><th>E A [N]</th></tr></thead><tbody>{layer_rows}</tbody></table>
<p class="caption">Table 4. Worked-example layers from the public API.</p>
<table><thead><tr><th>Fixture</th><th>Family</th><th>Radial layers</th><th>Packed components</th><th>Validation</th></tr></thead><tbody>{fixture_rows}</tbody></table>
<p class="caption">Table 5. Fixture validation checks geometry and metadata. Mass and EA for complete fixtures remain NOT_EVALUATED (F4).</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> A layer given by outer diameter and thickness accepted a wall thicker than the radius: OD 10 mm with a 6 mm wall derived a −2 mm bore, and <code>validate_cross_section</code> reported the definition valid. The schema now requires the derived inner diameter to be non-negative; a wall of exactly D / 2 is a solid core [S, T].</li>
<li><b>F2, fixed.</b> With only two dimensions the unit check was skipped: an inner diameter of 100 mm and a thickness of 0.01 m derived an outer diameter of 100.02 mm instead of 120 mm. All given dimensions of a layer must now share one unit [S, T].</li>
<li><b>F3, fixed.</b> <code>UnitValue</code> read <code>True</code> as 1.0. A boolean is now refused [S, T].</li>
<li><b>F4, open.</b> After conversion to metres, 11 of 12 radial layers still lack density and none supplies Young’s modulus. Only the concrete coating gives a mass per length, 3040π(0.430² − 0.330²)/4 = 181.4584 kg/m. Both umbilicals contain packed components and no radial layers [S, T].</li>
<li><b>F5, open.</b> Text such as "1e2" is accepted as a number by Pydantic's lax mode [S]. YAML fixtures give numbers, so no fixture is affected; strict mode is left for a decision.</li>
<li><b>F6, open.</b> The contiguity tolerance is a fixed 1e-6 in the layer's own unit, so it is 25.4 times wider in inches than in millimetres [S].</li>
<li>NOT_EVALUATED: submerged weight, bending stiffness, packed-bundle geometry, armour and unbonded-layer behaviour, thermal and electrical ratings, and any code acceptance check.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>For F4, convert radial dimensions to metres and supply each layer’s density for mass. For EA, supply Young’s modulus for each layer and verify that the bonding supports equal axial strain. The umbilicals require a separate packed-component model for mass and load sharing. F5 and F6 need a decision on intended behaviour before results change.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source; digests below. The OpenStax citations are those in <code>calculations.py</code>.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Subsea cross-sections module report

The [module report](index.html) reviews `src/digitalmodel/subsea/cross_sections`,
works one synthetic three-layer bonded section by hand (area, dry mass, axial
rigidity) and validates the five bundled fixtures. It records three fixed
schema defects (negative derived bore, mixed units, boolean values) and three
open findings. It computes geometry, mass and axial rigidity only.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_cross_sections_module_report.py --output-dir docs/reports/modules/cross_sections
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_cross_sections_module_report.py` checks the hand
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
