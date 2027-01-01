# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the structural finite-element workflow module report (#3324)."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re
import tempfile

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/structural/fe"
ELEMENT = "src/digitalmodel/infrastructure/base_solvers/structural/elements/beam_element.py"
CHANGES = [{
    "revision": "A", "date": "2026-12-21",
    "change": (
        "Initial module report. Bending stress now comes from the element end "
        "moments, and the spurious axial term is removed: a 2 m cantilever under "
        "a 1 kN tip force had reported 3,375 MPa against the hand value of "
        "100 MPa. Load direction 'y' is now a transverse force and 'moment' a "
        "nodal moment ('y' had acted as a moment); inclined or reversed "
        "elements and ignored boundary-condition keys are refused."
    ),
}, {
    "revision": "B", "date": "2026-12-24",
    "change": (
        "The Euler relative error is derived from the stored 10-significant-"
        "figure loads, so eigensolver round-off on another platform no longer "
        "changes the rebuilt bytes (#6946). Stored errors move in their 5th "
        "to 10th significant figure; the displayed percentages are unchanged."
    ),
}, {
    "revision": "C", "date": "2026-12-25",
    "change": (
        "Sections 7 and 10 no longer call the stored relative errors workflow "
        "outputs or unrounded: each error is computed from the stored "
        "10-significant-figure loads (revision B), so a fine-mesh row carries "
        "fewer meaningful figures, about four for the eight-element fixed-free "
        "column. The buckling rows refuse a workflow load that is not a finite "
        "positive real number. No stored or displayed number changes."
    ),
}, {
    "revision": "D", "date": "2026-12-27",
    "change": "Require an explicit static section, reject rigid modes and infer K = 2 for a cantilever. Correct the mode limit and round the Euler error bounds upward.",
}, {
    "revision": "E", "date": "2026-12-28",
    "change": "Scale the stiffness rank check for uneven element lengths. Use the same restrained degrees of freedom for the solve and the Euler default.",
}, {
    "revision": "F", "date": "2026-12-29",
    "change": "Check restraints on each beam and build the elastic stiffness from element factors, so a short element anywhere on a graded mesh keeps its accuracy. Accept YAML scientific notation for beam quantities.",
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "model_builder.py", "von_mises_workflow.py",
        "elastic_buckling_workflow.py",
    )
] + [
    ELEMENT,
    "src/digitalmodel/infrastructure/base_solvers/structural/stress/von_mises.py",
    "src/digitalmodel/infrastructure/base_solvers/structural/buckling/elastic_buckling.py",
    "scripts/reports/build_structural_fe_module_report.py",
    "tests/reporting/test_structural_fe_module_report.py",
    "tests/structural/fe/test_fe_hand_calculations.py",
    "tests/structural/fe/test_elastic_buckling_workflow.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "model_builder.py": {
        "build_beam_model": (
            "Workflow block: nodes [m], elements (node1, node2, I [m⁴], A [m²], optional E [Pa]), boundary conditions, loads, material (E, nu, sigma_y [Pa]).",
            "BeamModel with BeamElement objects; refuses elements not along +x, unknown load directions and unread boundary-condition keys.",
        ),
        "results_csv_path": ("Engine config and workflow block.", "Path of the per-workflow CSV next to the input file."),
        "display_path": ("Path.", "Repository-relative path when inside the repository, else absolute."),
    },
    "von_mises_workflow.py": {
        "router": (
            "cfg['von_mises']: beam model with section=solid_rectangle on each element; loads 'y' (transverse force [N]) or 'moment' [N·m]; fixed_nodes only.",
            "Linear static solve; max bending stress [Pa], min yield ratio sigma_y / stress [-], overstressed count, max nodal coordinate, element CSV.",
        ),
    },
    "elastic_buckling_workflow.py": {
        "router": (
            "cfg['elastic_buckling']: beam model; axial_force [N] on every element; num_modes; reference (length, effective_length_factor, euler_tolerance).",
            "Load factors, critical loads [N], Euler reference π² E I / (K L)² [N] and its relative error; mode CSV.",
        ),
    },
}
# [H] synthetic inputs: solid rectangle 60 mm x 100 mm, so I = 5.0e-6 m^4 and E I = 1.0e6 N m^2.
INPUTS = {
    "E_pa": 2.0e11, "b_m": 0.06, "h_m": 0.10, "length_m": 2.0, "tip_force_n": 1000.0,
    "tip_moment_nm": 500.0, "sigma_y_pa": 355e6, "n_elements": 4,
    "stress_mesh": [1, 2, 4, 8], "buckling_mesh": [1, 2, 4, 8],
}
# Recorded on origin/main f45d6ff4 before this change with the probe in
# section 8 (P = 1 kN, L = 2 m, I = 1e-6 m^4, A = 1.2e-3 m^2, 4 elements) [P].
BEFORE = {
    "stress_x_load_pa": 3.375e9, "stress_hand_pa": 1.0e8,
    "tip_y_load_m": 0.0100, "tip_hand_m": 0.013333, "vertical_tip_m": 0.004092,
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def _sig(value):
    """Round floats to 10 significant figures so that last-digit differences
    between linear-algebra builds do not change the committed bytes."""
    if isinstance(value, float):
        return float(f"{value:.10g}")
    if isinstance(value, dict):
        return {k: _sig(v) for k, v in value.items()}
    if isinstance(value, list):
        return [_sig(v) for v in value]
    return value


def _section():
    i = INPUTS
    return {"I_m4": i["b_m"] * i["h_m"] ** 3 / 12.0, "A_m2": i["b_m"] * i["h_m"]}


def _block(n, loads, bcs, out):
    i, s = INPUTS, _section()
    return {
        "nodes": [{"id": k, "x": i["length_m"] * k / n, "y": 0.0} for k in range(n + 1)],
        "elements": [{"id": k, "node1": k, "node2": k + 1, "I": s["I_m4"], "A": s["A_m2"]}
                     for k in range(n)],
        "boundary_conditions": bcs, "loads": loads,
        "material": {"E": i["E_pa"], "nu": 0.3, "sigma_y": i["sigma_y_pa"]},
        "output_dir": str(out),
    }


def calculate():
    """Call the public workflow routers on the synthetic inputs."""
    from digitalmodel.common import validate
    from digitalmodel.structural.fe import elastic_buckling_workflow, von_mises_workflow

    i = INPUTS
    keep_vm = ("max_stress", "min_safety_factor", "n_critical", "max_displacement", "num_elements")
    keep_eb = ("first_critical_load", "euler_reference_load", "euler_relative_error", "num_elements")

    def vm(n, loads):
        with tempfile.TemporaryDirectory() as out:
            cfg = {"basename": "report", "von_mises": _block(n, loads, {"fixed_nodes": [0]}, out)}
            for element in cfg["von_mises"]["elements"]:
                element["section"] = "solid_rectangle"
            s = von_mises_workflow.router(cfg)["von_mises"]
        return _sig({k: s[k] for k in keep_vm})

    def eb(n, bcs, k_factor):
        with tempfile.TemporaryDirectory() as out:
            block = _block(n, [{"node": n, "direction": "x", "magnitude": -1.0}], bcs, out)
            block.update(axial_force=1.0, num_modes=2,
                         reference={"effective_length_factor": k_factor})
            s = elastic_buckling_workflow.router({"basename": "report", "elastic_buckling": block})
        out = s["elastic_buckling"]
        row = _sig({k: out[k] for k in keep_eb})
        # Accepted domain: both loads finite positive real scalars [N]; booleans,
        # NaN, None, complex, timedelta and text are refused (#6968 read).
        for key in ("first_critical_load", "euler_reference_load"):
            row[key] = _sig(validate.positive(key, out[key]))
        # The error is a difference of near-equal loads: derive it from the
        # stored loads, so eigensolver round-off cannot change its digits (#6946).
        # It then carries fewer meaningful figures than the loads (section 7).
        first, euler = row["first_critical_load"], row["euler_reference_load"]
        row["euler_relative_error"] = _sig(abs(first - euler) / euler)
        return row

    n = i["n_elements"]
    force = [{"node": n, "direction": "y", "magnitude": -i["tip_force_n"]}]
    moment = [{"node": n, "direction": "moment", "magnitude": i["tip_moment_nm"]}]
    return {
        "inputs": i, "section": _sig(_section()), "before_fix": BEFORE,
        "tip_force": vm(n, force),
        "tip_moment": vm(n, moment),
        "stress_mesh": [vm(m, [{**force[0], "node": m}]) for m in i["stress_mesh"]],
        "fixed_free": [eb(m, {"fixed_nodes": [0]}, 2.0) for m in i["buckling_mesh"]],
        "pinned_pinned": [eb(m, {"pinned_nodes": [0, m]}, 1.0) for m in i["buckling_mesh"]],
    }


def inventory_rows():
    """Bind the inventory to every public function in the package source."""
    rows = []
    for name, entries in INVENTORY.items():
        tree = ast.parse((ROOT / PACKAGE / name).read_text(encoding="utf-8"))
        found = {n.name for n in tree.body if isinstance(n, ast.FunctionDef) and not n.name.startswith("_")}
        if found != set(entries):
            raise ValueError(f"Public function inventory has drifted in {name}")
        for fn, (inputs, outputs) in entries.items():
            rows.append(f"<tr><td><code>{html.escape(name)}: {html.escape(fn)}</code></td>"
                        f"<td>{html.escape(inputs)}</td><td>{html.escape(outputs)} [S]</td></tr>")
    return "".join(rows)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, s, f, m, b = data["inputs"], data["section"], data["tip_force"], data["tip_moment"], data["before_fix"]
    ei = i["E_pa"] * s["I_m4"]
    L = i["length_m"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    mesh_rows = "".join(
        f"<tr><td>{n}</td><td>{r['max_stress'] / 1e6:.3f}</td><td>{r['max_displacement'] * 1e3:.4f}</td></tr>"
        for n, r in zip(i["stress_mesh"], data["stress_mesh"]))
    buck_rows = "".join(
        f"<tr><td>{n}</td><td>{ff['first_critical_load'] / 1e3:.2f}</td><td>{100 * ff['euler_relative_error']:.4f}</td>"
        f"<td>{pp['first_critical_load'] / 1e3:.2f}</td><td>{100 * pp['euler_relative_error']:.4f}</td></tr>"
        for n, ff, pp in zip(i["buckling_mesh"], data["fixed_free"], data["pinned_pinned"]))
    errs = [max(r["euler_relative_error"], 1e-9) for r in data["pinned_pinned"]]
    top = math.log10(max(errs)) + 0.2
    span = top - math.log10(min(errs)) + 0.2
    pts = " ".join(f"{80 + 160 * k:.0f},{20 + 140 * (top - math.log10(e)) / span:.1f}" for k, e in enumerate(errs))
    marks = "".join(
        f'<circle cx="{80 + 160 * k}" cy="{20 + 140 * (top - math.log10(e)) / span:.1f}" r="4" fill="var(--brand)"/>'
        f'<text x="{80 + 160 * k - 10}" y="190">n = {n}</text>'
        f'<text x="{80 + 160 * k + 8}" y="{16 + 140 * (top - math.log10(e)) / span:.1f}">{100 * e:.3g} %</text>'
        for k, (n, e) in enumerate(zip(i["buckling_mesh"], errs)))
    figure = (f'<svg viewBox="0 0 720 200" role="img" aria-label="Pinned-pinned buckling error against mesh">'
              f'<polyline points="{pts}" fill="none" stroke="var(--brand)" stroke-width="2"/>{marks}</svg>')
    pcr_ff = math.pi ** 2 * ei / (2 * L) ** 2
    pcr_pp = math.pi ** 2 * ei / L ** 2
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Structural FE module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Structural FE module report</h1>
<p>Beam finite-element model builder, linear static stress workflow and elastic buckling workflow; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Findings</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic 2.0 m steel cantilever (solid 60 × 100 mm, E = 200 GPa) under a 1.000 kN tip force, the static workflow returns a root bending stress of {f['max_stress'] / 1e6:.3f} MPa and a tip deflection of {f['max_displacement'] * 1e3:.4f} mm. Both equal the closed-form values P L c / I = 20.000 MPa and P L³ / (3 E I) = 2.6667 mm to a relative tolerance of 1e-9 [H, T]. The yield ratio 355 / 20 = {f['min_safety_factor']:.3f} is a stress ratio, not a code utilization.</p>
<p>The buckling workflow returns the Euler load of the fixed-free column within {math.ceil(1e7 * data['fixed_free'][-1]['euler_relative_error']) / 1e5:.5f} % with eight elements and of the pinned-pinned column within {math.ceil(1e7 * data['pinned_pinned'][-1]['euler_relative_error']) / 1e5:.5f} % [H, T].</p>
<p>The code review found three defects in the static path, now fixed (F1 to F3). Before the fix the same workflow reported {b['stress_x_load_pa'] / 1e6:,.0f} MPa where the hand value is {b['stress_hand_pa'] / 1e6:.0f} MPa, applied a load labelled <code>y</code> as a moment, and returned a wrong deflection for an inclined member [P]. Section 8 records the remaining limits.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> turns a YAML workflow block into a 2-node Euler-Bernoulli beam model and runs either the linear static solver (<code>von_mises</code>) or the elastic buckling eigen-solver (<code>elastic_buckling</code>) from <code>digitalmodel.infrastructure.base_solvers.structural</code> [S]. Each node carries a transverse displacement and a rotation; there is no axial degree of freedom. The scope is straight, prismatic beams on the x axis under nodal loads. Frames, distributed loads, shear deformation and code checks are outside it.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a product, a catalogue section or a design case.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Young's modulus E</td><td>{i['E_pa'] / 1e9:.0f}</td><td>GPa</td><td>[H]</td></tr>
<tr><td>Solid rectangle b × h</td><td>{1000 * i['b_m']:.0f} × {1000 * i['h_m']:.0f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>Second moment I = b h³ / 12</td><td>{s['I_m4']:.4e}</td><td>m⁴</td><td>[H]</td></tr>
<tr><td>Area A = b h</td><td>{s['A_m2']:.4e}</td><td>m²</td><td>[H]</td></tr>
<tr><td>Extreme fibre c = h / 2</td><td>{500 * i['h_m']:.0f}</td><td>mm</td><td>[H]; the element takes 0.5 √(12 I / A), exact for a solid rectangle</td></tr>
<tr><td>Length L</td><td>{L}</td><td>m</td><td>[H]</td></tr>
<tr><td>Tip force P</td><td>{i['tip_force_n']:,.0f}</td><td>N</td><td>[H]</td></tr>
<tr><td>Tip moment M0</td><td>{i['tip_moment_nm']:,.0f}</td><td>N·m</td><td>[H]</td></tr>
<tr><td>Yield strength σy</td><td>{i['sigma_y_pa'] / 1e6:.0f}</td><td>MPa</td><td>[H]</td></tr>
<tr><td>Elements in the worked example</td><td>{i['n_elements']}</td><td>-</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public function inventory</h2>
<p>Element stiffness: the 4 × 4 Euler-Bernoulli matrix in (v1, θ1, v2, θ2) with entries 12 EI / L³, 6 EI / L², 4 EI / L and 2 EI / L [S, R]. Static solve: K u = F with clamped <code>fixed_nodes</code>. Stress: the end moments of each element are the rotation entries of K u; the bending stress is M c / I at the larger end moment. For nodal loads these end moments are exact, so the peak stress does not depend on the mesh. Buckling: (K − λ K_G) φ = 0 with the consistent geometric stiffness for the reference axial force; the critical load is λ times that force [S, R].</p>
<table><thead><tr><th>Public function</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public functions of <code>{PACKAGE}</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>E I = 2.0e11 × 5.0e-6 = 1.0e6 N·m² [H].</p>
<p>Tip force: δ = P L³ / (3 E I) = 1,000 × 8 / 3.0e6 = 2.6667 mm. Root moment P L = 2,000 N·m; σ = 2,000 × 0.05 / 5.0e-6 = 20.000 MPa. Workflow: {f['max_displacement'] * 1e3:.4f} mm and {f['max_stress'] / 1e6:.3f} MPa [H, T].</p>
<p>Tip moment: the moment is M0 = 500 N·m along the whole span; σ = 500 × 0.05 / 5.0e-6 = 5.000 MPa; δ = M0 L² / (2 E I) = 1.000 mm and θ = M0 L / (E I) = 1.000e-3 rad. Workflow: {m['max_stress'] / 1e6:.3f} MPa and largest nodal coordinate {m['max_displacement'] * 1e3:.4f} (mm or mrad) [H, T].</p>
<p>Euler column: fixed-free, P_cr = π² E I / (2 L)² = {pcr_ff / 1e3:.2f} kN; pinned-pinned, P_cr = π² E I / L² = {pcr_pp / 1e3:.2f} kN [H, R].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/structural/fe/test_fe_hand_calculations.py</code> asserts the worked values from closed-form expressions written out with numbers, the mesh independence of the root stress, the fixed-free Euler load and the refusals of F2 and F3. <code>tests/reporting/test_structural_fe_module_report.py</code> repeats the oracle on the committed <a href="results.json">results.json</a>, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is closed-form for every value; no other solver was run.</p>
<p>The graded cantilever test checks the first load and nodal displacements with the short element at either end. Releasing the rotation at the clamp leaves a mechanism in both cases. <code>tests/structural/fe/test_elastic_buckling_workflow.py</code> loads the base YAML with scientific notation in coordinates, density, load magnitude, axial force, mode count and Euler inputs. The same finite, sign and integer limits apply after parsing [T].</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Elements</th><th>Root stress [MPa]</th><th>Tip deflection [mm]</th></tr></thead><tbody>{mesh_rows}</tbody></table>
<p class="caption">Table 4. Cantilever under the 1 kN tip force against mesh. Hand values 20.000 MPa and 2.6667 mm.</p>
<table><thead><tr><th>Elements</th><th>Fixed-free P_cr [kN]</th><th>Error [%]</th><th>Pinned-pinned P_cr [kN]</th><th>Error [%]</th></tr></thead><tbody>{buck_rows}</tbody></table>
<p class="caption">Table 5. First critical load against mesh; error relative to the Euler load with K = 2 and K = 1.</p>
<figure>{figure}<figcaption>Figure 1. Pinned-pinned first critical load: relative error to the Euler load against element count (logarithmic vertical scale) [H, S].</figcaption></figure>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps the static workflow outputs and the buckling loads to 10 significant figures. Each relative error is computed from those stored loads (revision B), so a fine-mesh row carries fewer meaningful figures: about four for the eight-element fixed-free column, whose two loads differ by {data['fixed_free'][-1]['first_critical_load'] - data['fixed_free'][-1]['euler_reference_load']:.4f} N.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>BeamElement.compute_element_stresses</code> took an "axial stress" as E v1 / L, a transverse displacement divided by length, and bending from the element-mean curvature. On main f45d6ff4 a 2 m cantilever (I = 1e-6 m⁴, A = 1.2e-3 m²) under 1 kN reported {b['stress_x_load_pa'] / 1e6:,.0f} MPa; the hand value is {b['stress_hand_pa'] / 1e6:.0f} MPa [P]. Axial stress is now zero and bending uses the end moments.</li>
<li><b>F2, fixed.</b> The solver's per-node coordinates are transverse displacement and rotation, but they were addressed as <code>x</code> and <code>y</code>. A <code>y</code> load acted as a moment: tip deflection {b['tip_y_load_m'] * 1e3:.2f} mm where a force gives {b['tip_hand_m'] * 1e3:.2f} mm [P]. The workflow now takes <code>y</code> as a transverse force and <code>moment</code> as a nodal moment, and refuses <code>x</code>. Inputs that used <code>x</code> for a transverse force are refused rather than reinterpreted.</li>
<li><b>F3, fixed.</b> The coordinate change rotates (v, θ) as if they were (ux, uy), so an inclined member was wrong: a vertical cantilever returned {b['vertical_tip_m'] * 1e3:.2f} mm against {b['tip_hand_m'] * 1e3:.2f} mm [P]. Elements must now run along +x. <code>pinned_nodes</code> and <code>fixed_dofs</code>, which the static solver ignored, are refused by the static workflow.</li>
<li><b>F4, fixed.</b> The static workflow requires <code>section: solid_rectangle</code> on each element for the extreme fibre 0.5 √(12 I / A). Other sections are outside its scope [S].</li>
<li><b>F5, fixed.</b> The Euler reference defaults to K = 2 when the only restrained degrees of freedom are transverse displacement and rotation at one end [E]. A <code>fixed_nodes</code> clamp, equivalent <code>fixed_dofs</code>, or a pin with rotation restrained give the same result. Other cases default to K = 1. An explicit positive <code>effective_length_factor</code> takes precedence. Reference length and factor must be finite and positive. A supplied relative tolerance must be finite and nonnegative. Each connected beam needs transverse restraint at two distinct positions or a transverse restraint and a rotation restraint. A lone pin leaves a rigid rotation. The solver writes each element stiffness as M<sub>e</sub><sup>T</sup>M<sub>e</sub> on the end rotations relative to the chord, factors the stacked rows by QR with column pivoting and solves the symmetric problem for 1/λ. A pivot at or below n·ε of the largest is refused as a singular stiffness. The assembled stiffness is not used in the solve, so a short element does not cancel against its neighbours. It returns mode shapes in nodal coordinates [S, T].</li>
<li><b>F6, open.</b> The static workflow labels its result "von Mises" and "safety factor". With no axial or shear stress it is the bending stress and the ratio σy / σ; it is not a code utilization and carries no load or material factor [S].</li>
<li><b>F7, open.</b> <code>max_displacement</code> is the largest nodal coordinate, so it mixes metres and radians [S].</li>
<li><b>F8, open.</b> Only nodal loads are applied; there is no distributed load, self weight (rho is not read) or axial load path. The second computed load, when present, must strictly exceed the first. Nearly equal modes can pass because the comparison has no tolerance [S].</li>
<li>NOT_EVALUATED: frames and inclined members, shear deformation, plastic or nonlinear behaviour, lateral-torsional and local buckling, and any code check (for example API RP 2A, AISC 360 or Eurocode 3).</li>
</ul>
<p>Probe for the [P] values: check out f45d6ff4 and run the cantilever of F1 with 4 elements, <code>fixed_nodes: [0]</code> and a tip load in <code>x</code> (stress), in <code>y</code> (deflection), and on nodes along the y axis (inclined member).</p>
<h2 id="s9">9. Way forward</h2>
<p>An extreme-fibre or section-modulus input (F4) is recommended before the stress output is used for anything other than a solid rectangle. A 3-DOF frame element would remove the +x restriction of F3. F7 requires separate translation and rotation outputs.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the hand derivations in section 5.</li>
<li>[E] California State University, Northridge, <a href="https://www.csun.edu/sites/default/files/EXP5.pdf#page=3">AM 317, Experiment 5, Column Behavior, p. 3</a> (fixed-free effective length 2L).</li>
<li>[R] S. P. Timoshenko and J. M. Gere, <i>Theory of Elastic Stability</i>, 2nd ed., McGraw-Hill, 1961, §2.1 to §2.2 (section references assumed for the Euler column and effective length). The Euler-Bernoulli beam stiffness and cantilever deflections are standard strength-of-materials results.</li>
<li>[P] Observation on <code>origin/main</code> f45d6ff4 before this change, by the probe stated in section 8.</li>
<li>[S] Module and solver source; digests below.</li>
<li>[T] The tests named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">stored results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h3>Continual improvement</h3>
<p>Extend the mesh checks to columns with varying flexural rigidity and independent reference solutions.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Structural FE module report

The [module report](index.html) reviews `src/digitalmodel/structural/fe`, works a
synthetic cantilever and two Euler columns by hand and sweeps the mesh. It
records the required solid rectangle declaration and the fixed-free Euler
reference. Section 8 lists the remaining limits.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_structural_fe_module_report.py --output-dir docs/reports/modules/structural_fe
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_structural_fe_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

Extend the mesh checks to columns with varying flexural rigidity and independent
reference solutions.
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
