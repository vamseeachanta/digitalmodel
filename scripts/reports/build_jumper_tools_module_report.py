# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the subsea jumper tools module report (#7865)."""

import argparse
import ast
import dataclasses
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/subsea/jumper_tools"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, a synthetic coated jumper section "
        "carried by hand into a flexible catenary, a catenary mesh, an "
        "inverted-U polyline mesh and tangent-arc bends. bend_geometry now "
        "refuses a vertex with a NaN or infinite coordinate, which had given a "
        "zero-angle bend and a NaN length, and a line that mixes two- and "
        "three-coordinate vertices, which had been truncated by zip."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": "A zero-density coating contributes neither mass nor displacement. The coated example is unchanged.",
}, {
    "revision": "C", "date": "2026-12-29",
    "change": "Added the MJ02 M-jumper example and its comparison tests to the API inventory. F4 now records MJ02 as the cited M example and the check of its eight corners. The Table 1 lengths are straights between bend tangents, as Figure 1 of the paper draws them, so the bent length is 41.0893801 m.",
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "_validation.py", "jumper_section_properties.py",
        "jumper_catenary_config.py", "jumper_fe_model.py", "jumper_cases.py",
        "f06_example_spool.py", "workbook_formulas.py",
    )
] + [
    "docs/domains/subsea/jumper_tools.html",
    "scripts/reports/build_jumper_tools_module_report.py",
    "tests/reporting/test_jumper_tools_module_report.py",
    "tests/subsea/jumper_tools/test_bend_vertices_7865.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "CatenaryConfig": ("-", "Catenary parameter, suspended length and span, grounded length, rise [m]; horizontal, vertical and top tension [N]; hang-off angles [rad]."),
    "JumperMesh": ("-", "Nodes [m], one-based connectivity and chord lengths [m]; geometry only."),
    "SectionInputs": ("OD, wall, coating [m]; pipe, coating, contents and water density [kg/m³]; E [Pa]; g [m/s²]; no defaults.", "Input record."),
    "SectionProperties": ("-", "Bore and coated diameter [m]; areas [m²]; I [m⁴]; Z [m³]; dry and filled mass [kg/m]; submerged weight [N/m]; EA [N]; EI [N m²]."),
    "calculate_catenary_config": ("H [N], submerged weight w > 0 [N/m], rise [m], total length [m].", "CatenaryConfig (S = sqrt(h (h + 2a)), x = a asinh(s/a))."),
    "calculate_section_properties": ("SectionInputs.", "SectionProperties of a sealed, fully submerged coated annulus."),
    "mesh_catenary": ("CatenaryConfig; element count.", "JumperMesh of the suspended arc at equal arc-length steps, x-z plane."),
    "mesh_polyline": ("3-D vertices [m]; elements per segment.", "JumperMesh with sharp corners, shared corners kept once."),
}
# Public functions outside the package __all__, reviewed but not worked here.
OTHER = {
    "jumper_cases.bend_geometry": "Tangent-arc bends of one radius at interior vertices; worked in section 5.",
    "jumper_cases.mesh_bent_centreline": "Mesh of the straights and tangent arcs; covered by tests/subsea/jumper_tools.",
    "jumper_cases.family_vertices, load_families, expand_cases": "Rigid jumper family templates (data/rigid_jumpers) into neutral case specs; covered by tests/subsea/jumper_tools/test_jumper_cases_7301.py.",
    "jumper_cases.mj02_case": "Public MJ02 M-jumper geometry and tangent bends. See tests/subsea/jumper_tools/test_mj02_case_7301.py for the hand and model comparisons.",
    "f06_example_spool.read_f06_spool, f06_section": "Orcina F06 example spool reader; covered by tests/subsea/jumper_tools/test_f06_example_spool_7301.py.",
    "workbook_formulas.extract_formulas": "Workbook formula reader (openpyxl, optional); comparison status NOT_EVALUATED.",
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a product, field or design.
INPUTS = {
    "section": {
        "outer_diameter_m": 0.25, "wall_thickness_m": 0.02, "coating_thickness_m": 0.005,
        "pipe_density_kg_m3": 7800.0, "coating_density_kg_m3": 900.0,
        "contents_density_kg_m3": 800.0, "water_density_kg_m3": 1025.0,
        "youngs_modulus_pa": 2.0e11, "gravity_m_s2": 9.80665,
    },
    "horizontal_tension_n": 50000.0,
    "rise_m": 20.0,
    "total_length_m": 150.0,
    "catenary_elements": 4,
    "polyline_vertices_m": [[0.0, 0.0, 0.0], [0.0, 0.0, 5.0], [20.0, 0.0, 5.0], [20.0, 0.0, 0.0]],
    "polyline_elements": [2, 4, 2],
    "bend_radius_m": 1.0,
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def mesh_dict(mesh):
    return {"nodes_m": [list(p) for p in mesh.nodes_m],
            "elements": [list(e) for e in mesh.elements],
            "chord_lengths_m": list(mesh.chord_lengths_m)}


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.subsea.jumper_tools import (
        SectionInputs, calculate_catenary_config, calculate_section_properties,
        mesh_catenary, mesh_polyline,
    )
    from digitalmodel.subsea.jumper_tools.jumper_cases import bend_geometry

    i = INPUTS
    section = calculate_section_properties(SectionInputs(**i["section"]))
    config = calculate_catenary_config(i["horizontal_tension_n"], section.submerged_weight_n_m,
                                       i["rise_m"], i["total_length_m"])
    vertices = [tuple(v) for v in i["polyline_vertices_m"]]
    return {
        "inputs": i,
        "section": dataclasses.asdict(section),
        "catenary": dataclasses.asdict(config),
        "catenary_mesh": mesh_dict(mesh_catenary(config, i["catenary_elements"])),
        "polyline_mesh": mesh_dict(mesh_polyline(vertices, i["polyline_elements"])),
        "bends": bend_geometry(vertices, i["bend_radius_m"]),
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
    i, s, c, cm, pm, bd = (data["inputs"], data["section"], data["catenary"],
                           data["catenary_mesh"], data["polyline_mesh"], data["bends"])
    si = i["section"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    other_rows = "".join(f"<tr><td><code>{esc(k)}</code></td><td>{esc(v)}</td></tr>" for k, v in OTHER.items())
    node_rows = "".join(
        f"<tr><td>{k + 1}</td><td>{p[0]:.3f}</td><td>{p[2]:.3f}</td>"
        f"<td>{'-' if k == 0 else format(cm['chord_lengths_m'][k - 1], '.3f')}</td></tr>"
        for k, p in enumerate(cm["nodes_m"]))
    bend_rows = "".join(
        f"<tr><td>{b['vertex_index']}</td><td>{b['deflection_deg']:.3f}</td>"
        f"<td>{b['tangent_length_m']:.3f}</td><td>{b['arc_length_m']:.4f}</td></tr>" for b in bd["bends"])
    # Figure: the catenary nodes in the x-z plane, with the grounded length on the seabed.
    xs = [p[0] for p in cm["nodes_m"]]
    zs = [p[2] for p in cm["nodes_m"]]
    x_max = max(xs)

    def xy(x, z):
        return 60 + 600 * x / x_max, 180 - 150 * z / max(zs)
    poly = " ".join(f"{xy(x, z)[0]:.1f},{xy(x, z)[1]:.1f}" for x, z in zip(xs, zs))
    dots = "".join(f'<circle cx="{xy(x, z)[0]:.1f}" cy="{xy(x, z)[1]:.1f}" r="4" fill="var(--brand)"/>'
                   for x, z in zip(xs, zs))
    figure = ('<svg viewBox="0 0 720 210" role="img" aria-label="Catenary nodes in the x-z plane">'
              f'<line x1="60" y1="180" x2="{xy(c["grounded_length_m"], 0)[0]:.1f}" y2="180" stroke="currentColor" stroke-width="3"/>'
              '<line x1="60" y1="181" x2="660" y2="181" stroke="currentColor" stroke-dasharray="4 3"/>'
              f'<polyline points="{poly}" fill="none" stroke="var(--brand)" stroke-width="2"/>{dots}'
              f'<text x="60" y="200">x = 0</text><text x="590" y="200">x = {x_max:.1f} m</text>'
              f'<text x="70" y="170">grounded {c["grounded_length_m"]:.1f} m</text>'
              f'<text x="600" y="24">z = {max(zs):.1f} m</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Subsea jumper tools module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Subsea jumper tools module report</h1>
<p>Jumper section properties, flexible catenary configuration, solver-neutral meshes and tangent-arc bends; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic coated pipe of outside diameter 250.000 mm, wall 20.000 mm and coating 5.000 mm, filled with contents of 800 kg/m³, the public API gives a steel area of {s['pipe_area_m2'] * 1e4:.3f} cm², a second moment of area of {s['second_moment_m4'] * 1e6:.3f} × 10⁻⁶ m⁴ and a submerged weight of {s['submerged_weight_n_m']:.3f} N/m [H, S]. Hung as a flexible catenary with a horizontal tension of 50 kN and a rise of 20 m, the suspended length is {c['suspended_length_m']:.3f} m over a span of {c['suspended_span_m']:.3f} m, the top tension is {c['top_tension_n'] / 1000:.3f} kN and the hang-off angle is {math.degrees(c['hangoff_angle_from_vertical_rad']):.3f} deg from vertical; {c['grounded_length_m']:.3f} m of the 150 m length lies on the seabed [H, S]. Two 90 deg bends of radius 1 m shorten a 30 m inverted-U centreline to {bd['length_m']:.4f} m [H, S]. All values agree with the closed forms in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found one defect, now fixed: <code>bend_geometry</code> accepted a vertex with a NaN or infinite coordinate and returned a zero-angle bend and a NaN length, and a two-coordinate vertex among three-coordinate ones was truncated by <code>zip</code>. Both now raise ValueError. Three open findings are recorded in section 8. No bending, soil reaction, stress or code acceptance check is made.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> computes the section properties and submerged weight of a sealed coated annulus, the geometry and tensions of a uniform inextensible catenary with a horizontal seabed tangent, and solver-neutral polyline and catenary meshes [S]. Its <a href="../../../domains/subsea/jumper_tools.html">calculation basis</a> (S1, S2, C1, F1) derives every equation [W]. This report covers the eight names in the package <code>__all__</code> and the bend function of <code>jumper_cases</code>; the other public functions are listed in Table 4 with the tests that cover them.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a catalogue pipe, a material grade, a field or a design case. The package supplies no default density, modulus or gravity; standard gravity is used [G].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Outside diameter; wall; coating</td><td>250.000; 20.000; 5.000</td><td>mm</td><td>[H]</td></tr>
<tr><td>Pipe, coating, contents and water density</td><td>{si['pipe_density_kg_m3']:.0f}; {si['coating_density_kg_m3']:.0f}; {si['contents_density_kg_m3']:.0f}; {si['water_density_kg_m3']:.0f}</td><td>kg/m³</td><td>[H]</td></tr>
<tr><td>Young's modulus</td><td>2.0e11</td><td>Pa</td><td>[H]</td></tr>
<tr><td>Gravity</td><td>{si['gravity_m_s2']}</td><td>m/s²</td><td>[G]</td></tr>
<tr><td>Horizontal tension; rise; total length</td><td>{i['horizontal_tension_n']:.0f}; {i['rise_m']:.0f}; {i['total_length_m']:.0f}</td><td>N; m; m</td><td>[H]</td></tr>
<tr><td>Catenary elements</td><td>{i['catenary_elements']}</td><td>-</td><td>[H]</td></tr>
<tr><td>Inverted-U vertices; elements per segment; bend radius</td><td>(0,0,0), (0,0,5), (20,0,5), (20,0,0); 2, 4, 2; 1.000</td><td>m; -; m</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Section (S1, S2): d = D − 2t, D<sub>c</sub> = D + 2c; A<sub>pipe</sub> = π t (D − t), A<sub>bore</sub> = π d² / 4, A<sub>coat</sub> = π c (D + c), A<sub>disp</sub> = π D<sub>c</sub>² / 4; I = π (D⁴ − d⁴) / 64, Z = 2I / D; m<sub>dry</sub> = ρ<sub>p</sub> A<sub>pipe</sub> + ρ<sub>c</sub> A<sub>coat</sub>, m<sub>filled</sub> = m<sub>dry</sub> + ρ<sub>i</sub> A<sub>bore</sub>, w = g (m<sub>filled</sub> − ρ<sub>w</sub> A<sub>disp</sub>) [S, W]. Catenary (C1): a = H / w, s = √(h (h + 2a)), x = a asinh(s / a), V = w s, T = H + w h, θ<sub>v</sub> = atan2(H, V), grounded length L − s [S, W]. Mesh (F1): equal arc-length nodes x = L<sub>g</sub> + a asinh(s<sub>i</sub> / a), z = √(a² + s<sub>i</sub>²) − a; polyline nodes by linear interpolation. Bends: a deflection θ trims R tan(θ / 2) from each adjacent leg and adds R θ of arc [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<table><thead><tr><th>Function</th><th>Role and coverage</th></tr></thead><tbody>{other_rows}</tbody></table>
<p class="caption">Table 4. Public functions of the package modules outside <code>__all__</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Section: d = 0.25 − 0.04 = 0.21 m, D<sub>c</sub> = 0.26 m. A<sub>pipe</sub> = π × 0.02 × 0.23 = 1.44513e-2 m². A<sub>bore</sub> = π × 0.21² / 4 = 3.46361e-2 m². A<sub>coat</sub> = π × 0.005 × 0.255 = 4.00553e-3 m². A<sub>disp</sub> = π × 0.26² / 4 = 5.30929e-2 m². I = π (0.25⁴ − 0.21⁴) / 64 = π × 1.96144e-3 / 64 = 9.62820e-5 m⁴; Z = 7.70256e-4 m³. m<sub>dry</sub> = 7800 × 1.44513e-2 + 900 × 4.00553e-3 = 116.325 kg/m; m<sub>filled</sub> = 116.325 + 800 × 3.46361e-2 = 144.034 kg/m; w = 9.80665 × (144.034 − 1025 × 5.30929e-2) = {s['submerged_weight_n_m']:.3f} N/m [H].</p>
<p>Catenary: a = 50 000 / {s['submerged_weight_n_m']:.3f} = {c['parameter_m']:.4f} m. s = √(20 × (20 + 2a)) = {c['suspended_length_m']:.4f} m; x = a asinh(s / a) = {c['suspended_span_m']:.4f} m. V = w s = {c['top_vertical_force_n']:.1f} N; T = 50 000 + 20 w = {c['top_tension_n']:.1f} N; θ<sub>v</sub> = atan2(50 000, V) = {math.degrees(c['hangoff_angle_from_vertical_rad']):.3f} deg. Grounded length 150 − s = {c['grounded_length_m']:.4f} m [H].</p>
<p>Bends: the two corners of the inverted U deflect 90 deg. Each trims R tan 45 deg = 1.000 m from each adjacent leg and adds π / 2 = 1.5708 m of arc. Straights 5 − 1 = 4, 20 − 2 = 18 and 4 m; bent length 26 + π = 29.1416 m against the sharp-corner length of 30 m [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_jumper_tools_module_report.py</code> recomputes every result from closed forms written out in the test. It checks the catenary through the vertex form z = a (cosh(x / a) − 1) at the top node, which the module does not use. It also checks the committed <a href="results.json">results.json</a> and a fresh API replay, a byte-identical rebuild and the manifest digests. <code>tests/subsea/jumper_tools/test_bend_vertices_7865.py</code> pins the input fix [T]. The comparator class is closed-form hand calculation; no measured or cross-solver comparison exists for this module.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Quantity</th><th>Value</th><th>Unit</th></tr></thead><tbody>
<tr><td>Bore; coated diameter</td><td>{s['inner_diameter_m'] * 1000:.3f}; {s['coated_diameter_m'] * 1000:.3f}</td><td>mm</td></tr>
<tr><td>Steel area; I; Z</td><td>{s['pipe_area_m2'] * 1e4:.3f}; {s['second_moment_m4'] * 1e6:.3f}; {s['section_modulus_m3'] * 1e6:.2f}</td><td>cm²; 10⁻⁶ m⁴; cm³</td></tr>
<tr><td>Dry; filled mass</td><td>{s['dry_mass_kg_m']:.3f}; {s['filled_mass_kg_m']:.3f}</td><td>kg/m</td></tr>
<tr><td>Submerged weight</td><td>{s['submerged_weight_n_m']:.3f}</td><td>N/m</td></tr>
<tr><td>EA; EI</td><td>{s['axial_stiffness_n']:.4e}; {s['bending_stiffness_n_m2']:.4e}</td><td>N; N m²</td></tr>
<tr><td>Catenary parameter; suspended length; span; grounded length</td><td>{c['parameter_m']:.3f}; {c['suspended_length_m']:.3f}; {c['suspended_span_m']:.3f}; {c['grounded_length_m']:.3f}</td><td>m</td></tr>
<tr><td>Top vertical force; top tension</td><td>{c['top_vertical_force_n'] / 1000:.3f}; {c['top_tension_n'] / 1000:.3f}</td><td>kN</td></tr>
<tr><td>Hang-off angle from horizontal; from vertical</td><td>{math.degrees(c['hangoff_angle_from_horizontal_rad']):.3f}; {math.degrees(c['hangoff_angle_from_vertical_rad']):.3f}</td><td>deg</td></tr>
</tbody></table>
<p class="caption">Table 5. Section and catenary results from the public API.</p>
<table><thead><tr><th>Node</th><th>x [m]</th><th>z [m]</th><th>Chord to previous [m]</th></tr></thead><tbody>{node_rows}</tbody></table>
<p class="caption">Table 6. Catenary mesh nodes (suspended arc only; each chord is shorter than its arc of {c['suspended_length_m'] / i['catenary_elements']:.3f} m).</p>
<figure>{figure}<figcaption>Figure 1. Catenary mesh nodes in the x-z plane from the public API; the heavy line is the grounded length on the seabed [H, S].</figcaption></figure>
<table><thead><tr><th>Vertex</th><th>Deflection [deg]</th><th>Tangent [m]</th><th>Arc [m]</th></tr></thead><tbody>{bend_rows}</tbody></table>
<p class="caption">Table 7. Tangent-arc bends of radius {bd['bend_radius_m']:.3f} m on the inverted U; straight lengths {', '.join(f'{v:.3f}' for v in bd['straight_lengths_m'])} m; bent length {bd['length_m']:.4f} m. The sharp-corner mesh has {len(pm['nodes_m'])} nodes and {len(pm['elements'])} elements.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>bend_geometry</code> converted vertices with <code>float</code> but did not check them. A NaN corner made the deflection cosine NaN, which the clamp turned into 1, so the corner read as straight and the length came out NaN; an infinite coordinate behaved the same way. A two-coordinate vertex was paired by <code>zip</code> with the first two coordinates of its neighbours. Every vertex now needs finite coordinates, all with two or all with three [S, T].</li>
<li><b>F2, open.</b> The catenary is inextensible and has a horizontal tangent at a frictionless flat seabed. Axial stretch, seabed slope and friction, bending stiffness and current loading are not modelled, so it is a configuration screen for a flexible jumper and not a rigid-jumper method [S, W].</li>
<li><b>F3, fixed.</b> <code>mesh_polyline</code> keeps sharp corners while <code>bend_geometry</code> reports bent lengths. <code>jumper_cases.mesh_bent_centreline</code> now meshes the straights and the tangent arcs; it is covered by tests/subsea/jumper_tools and not worked here [S].</li>
<li><b>F4, partly closed under #7301.</b> The M family now carries the MJ02 example (Zhu et al. 2022, Table 1; Figure 1 gives L1–L4 as straight lengths between bend tangents and D as the external diameter), and the catalogue refuses an M template that does not give its eight corners. The other family templates remain the repository's geometric convention, not published dimensions; end connections and insulation from a published source are not established [S].</li>
<li><b>F5, open.</b> The original workbooks named in the calculation basis are absent from the checkout, so <code>extract_formulas</code> has been run on synthetic workbooks only; workbook equivalence is NOT_EVALUATED [W].</li>
<li>NOT_EVALUATED: bending and combined stress, code checks (for example pipeline or riser design codes), fatigue, VIV, soil reaction, thermal expansion, end-connection loads and any FE solution of the meshes.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F4 is the next step for the other families: MJ02 gives the M family a cited example, and the inverted-U, U and Z spool templates still need published dimensions before their case specs can carry a source. The section and catenary functions are candidates for a Deckhand tool once a stated use (for example, a flexible jumper configuration screen) is chosen.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[G] <a href="https://physics.nist.gov/cgi-bin/cuu/Value?gn">NIST, standard acceleration of gravity</a>, g = 9.80665 m/s² (exact).</li>
<li>[S] Module source; digests below.</li>
<li>[W] <a href="../../../domains/subsea/jumper_tools.html">Jumper tools calculation basis</a>, sections S1, S2, C1 and F1, with its Engineering Statics (2020), OpenStax University Physics (2016) and Catenary Curve (2019) locators.</li>
<li>[T] The two test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Subsea jumper tools module report

The [module report](index.html) reviews `src/digitalmodel/subsea/jumper_tools`
and works one synthetic coated jumper section by hand into a flexible
catenary, a catenary mesh, an inverted-U polyline mesh and tangent-arc bends.
It records one fixed defect (non-finite and mixed-dimension vertices accepted
by `bend_geometry`), one gap since closed and three open findings. It computes geometry, weight and
tension only, not stress or code capacity.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_jumper_tools_module_report.py --output-dir docs/reports/modules/jumper_tools
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_jumper_tools_module_report.py` checks the hand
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
