# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the vertical-riser component module report (#3320)."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/subsea/vertical_riser"
CHANGES = [{
    "revision": "A", "date": "2026-12-21",
    "change": (
        "Initial module report: code review, hand-calculated worked example of the "
        "joint properties. The auxiliary-line bore area is now summed from the "
        "auxiliary-line rows; it had always been zero, so the effective internal "
        "diameter left out the auxiliary-line contents. A joint whose Weight Method "
        "is neither measured nor calculated is now refused with its name; it had "
        "failed later on an unbound variable."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": "Include auxiliary steel once in calculated stack masses and distinguish component and assembly results.",
}, {
    "revision": "C", "date": "2026-12-28",
    "change": "Reject missing joint measurements and invalid component masses before they enter a carrier load.",
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "vertical_riser.py", "vertical_riser_components.py",
        "docs/agent-pack.md",
    )
] + [
    "src/digitalmodel/specialized/custom/PipeSizing.py",
    "src/digitalmodel/infrastructure/base_solvers/marine/typical_riser_stack_up_calculations.py",
    "src/digitalmodel/base_configs/modules/vertical_riser/vertical_riser.yml",
    "scripts/reports/build_vertical_riser_module_report.py",
    "tests/reporting/test_vertical_riser_module_report.py",
    "tests/subsea/vertical_riser/test_joint_properties_3320.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
# Method -> (what it does, evidence in this report).
INVENTORY = {
    "set_up_pipe_properties": ("Starts an empty list of joint property records.", "worked example"),
    "prepare_riser_model": ("Runs the data preparation chain in order: read, key properties, flexible joints, tensioners, geotechnical rows, joint filter, auxiliary lines, joint properties, stack-up.", "order read from source"),
    "read_riser_input_data": ("Reads each configured spreadsheet table into an attribute named by its label.", "not exercised"),
    "assign_key_properties_to_self": ("Sets host, well, riser shape and type, support spring, stroke settings, water depth (ft to m) and the geotechnical application type.", "not exercised"),
    "calculate_joint_properties": ("Checks measured rows before calling get_fea_properties for each joint.", "worked example"),
    "delete_unwanted_joint_rows": ("Promotes the first spreadsheet row to the header, drops two rows and keeps rows of this host or well.", "not exercised"),
    "get_fea_properties": ("Section, mass, wet mass, buoyancy and drag diameters, hydrodynamic coefficients and internal fluid diameter of one joint, in SI.", "worked example"),
    "calculated_wet_mass_per_length": ("Flooded submerged mass per length: dry mass less the water displaced by the wall [kg/m].", "worked example; #5434 test"),
    "update_property_dictionary_to_si_units": ("Converts areas, inertias, stiffnesses, E, SMYS and SMUS from inch and psi to m and kPa, in place.", "worked example; unit test"),
    "prepare_flexible_joint_data": ("Selects flexible-joint rows of this host and FEA type.", "not exercised"),
    "prepare_tensioner_data": ("Selects tensioner rows of this host.", "not exercised"),
    "prepare_geotechnical_data": ("Selects and sorts p-y rows of this well and application type.", "not exercised"),
    "prepare_report_tables": ("Empty placeholder.", "not applicable"),
    "evaluate_stack_up_properties": ("Delegates the stack-up table to TypicalRiserStackUpCalculations.", "not exercised; delegate outside package"),
    "calculate_auxiliary_line_properties": ("Sums the bore areas of the auxiliary-line rows [m²].", "worked example; fixed F1"),
    "prepare_fea_model": ("Delegates model data to OrcaflexModelComponents.", "not exercised; solver builder"),
    "prepare_plots_and_save_data": ("Runs prepare_plots, then save_data.", "not exercised"),
    "build_fea_model": ("Delegates model building, optionally for Shear7.", "not exercised; solver builder"),
    "prepare_shear7_model": ("Delegates the Shear7 model and saves it.", "not exercised; solver builder"),
    "save_data": ("Writes the stack-up table to CSV.", "not exercised"),
    "prepare_plots": ("Plots each configured stack-up view to PNG.", "not exercised"),
    "alter_properties_for_Shear7_software": ("Sets every FEA segment length to the smallest one below the first row.", "not exercised"),
}
# [H] synthetic joints; [C] material values copied from the module base configuration.
MATERIAL = {
    "Steel": {"E": 30000000.0, "Rho": 0.2817929, "Poissionsratio": 0.3,
              "Grades": {"API 5L X80": {"SMYS": 80000, "SMUS": 95000}}},
    "SeaWater": {"Rho": 1025.0},
    "Fluid": {"Rho": 1025.0},
}
JOINT_COLUMNS = [
    "Component", "Joint Type", "Weight Method", "Pipe OD", "Pipe WT", "Length",
    "Dry wt.", "Wet wt.", "Drag Diameter",
    "Lateral Drag Coefficient, Fatigue, Cd", "Axial Drag Coefficient, Fatigue, Cd",
    "Lateral Added mass, Ca", "Axial Added mass, Ca",
]
NAN = float("nan")
JOINTS = [
    ["Bare joint", "riser_joint", "calculated", 21.0, 0.875, 75.0, NAN, NAN, NAN, 1.0, 0.0, 1.0, 0.0],
    ["Buoyancy joint", "riser_joint", "measured", 21.0, 0.875, 75.0, 30.0, 5.0, 54.0, 1.0, 0.0, 1.0, 0.0],
    ["Choke line", "auxiliary_line", "calculated", 4.5, 0.5, 75.0, NAN, NAN, NAN, 1.0, 0.0, 1.0, 0.0],
    ["Kill line", "auxiliary_line", "calculated", 4.5, 0.5, 75.0, NAN, NAN, NAN, 1.0, 0.0, 1.0, 0.0],
]
KEYS = ("MassPerUnitLength", "wet_weight_per_unit_length", "ID", "OD", "buoyancy_diameter",
        "drag_diameter", "internal_fluid_ID", "A", "Ai", "I", "EA", "EI", "E", "SMYS")


def json_text(value):
    """Stable UTF-8 JSON with LF termination; NaN inputs are written as null."""
    return json.dumps(clean(value), indent=2, sort_keys=True, ensure_ascii=False,
                      allow_nan=False) + "\n"


def clean(value):
    if isinstance(value, float) and math.isnan(value):
        return None
    if isinstance(value, dict):
        return {k: clean(v) for k, v in value.items()}
    if isinstance(value, (list, tuple)):
        return [clean(v) for v in value]
    return value


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(clean(value), sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026").replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Run the public joint-property methods on the synthetic joints."""
    import copy

    import pandas as pd

    from digitalmodel.subsea.vertical_riser.vertical_riser_components import VerticalRiser

    from digitalmodel.infrastructure.base_solvers.marine.typical_riser_stack_up_calculations import (
        TypicalRiserStackUpCalculations,
    )

    riser = VerticalRiser({"Material": copy.deepcopy(MATERIAL)})
    riser.fea_type = "Fatigue"
    riser.riser_joints = pd.DataFrame(JOINTS, columns=JOINT_COLUMNS)
    riser.stack_up_table = pd.DataFrame({
        "Component": ["Bare joint", "Buoyancy joint"], "Aux Lines Present": [1, 1],
    })
    riser.calculate_auxiliary_line_properties()
    riser.calculate_joint_properties()
    stack = TypicalRiserStackUpCalculations(riser)
    stack.stack_up_properties_df = pd.DataFrame()
    stack.assign_key_properties_to_df()
    carrier = stack.stack_up_properties_df.iloc[0]
    joints = []
    for record in riser.pipe_properties:
        pipe = record["section_properties"]["pipe"]
        joints.append({"Name": pipe["Name"], **{k: float(pipe[k]) for k in KEYS}})
    return {
        "inputs": {"material": MATERIAL, "joint_columns": JOINT_COLUMNS, "joints": JOINTS,
                   "fea_type": "Fatigue", "aux_lines_present": 1},
        "auxiliary_bore_area_m2": float(riser.auxiliary_lines_properties["Ai"]),
        "joints": joints,
        "bare_assembly_kg_m": {
            kind: float(carrier[f"{kind}_weight_per_unit_length"]) * 1000 / 9.81
            for kind in ("dry", "wet")
        },
    }


def inventory_rows():
    """Bind the inventory to every public method of VerticalRiser."""
    tree = ast.parse((ROOT / PACKAGE / "vertical_riser_components.py").read_text(encoding="utf-8"))
    cls = next(n for n in tree.body if isinstance(n, ast.ClassDef) and n.name == "VerticalRiser")
    names = [n.name for n in cls.body
             if isinstance(n, ast.FunctionDef) and not n.name.startswith("_")]
    if set(names) != set(INVENTORY):
        raise ValueError("Public method inventory has drifted")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])}</td></tr>" for n in names)


def joint_row(j):
    return (f"<tr><td>{html.escape(j['Name'])}</td><td>{j['MassPerUnitLength']:.2f}</td>"
            f"<td>{j['wet_weight_per_unit_length']:.2f}</td><td>{j['ID']:.5f}</td>"
            f"<td>{j['buoyancy_diameter']:.4f}</td><td>{j['drag_diameter']:.4f}</td>"
            f"<td>{j['internal_fluid_ID']:.4f}</td><td>{j['EA']:.4g}</td><td>{j['EI']:.4g}</td></tr>")


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    bare, buoy = data["joints"][0], data["joints"][1]
    assembly = data["bare_assembly_kg_m"]
    aux = data["auxiliary_bore_area_m2"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    joint_inputs = "".join(
        f"<tr><td>{esc(r[0])}</td><td>{esc(r[1])}</td><td>{esc(r[2])}</td><td>{r[3]}</td><td>{r[4]:.3f}</td>"
        f"<td>{r[5]}</td><td>{'-' if math.isnan(r[6]) else r[6]}</td><td>{'-' if math.isnan(r[7]) else r[7]}</td>"
        f"<td>{'-' if math.isnan(r[8]) else r[8]}</td></tr>" for r in JOINTS)
    joint_rows = "".join(joint_row(j) for j in data["joints"])
    bore_only = bare["ID"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Vertical riser module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} table {{ display: block; overflow-x: auto; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Vertical riser module report</h1>
<p>Joint property preparation for a vertical riser stack-up; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic 21 in × 0.875 in steel riser joint carrying two 4.5 in × 0.500 in auxiliary lines, the stack assembly has a dry mass of {assembly['dry']:.2f} kg/m, a flooded submerged mass of {assembly['wet']:.2f} kg/m and an effective internal fluid diameter of {bare['internal_fluid_ID']:.4f} m [H, S]. The masses in Table 5 are component values. The auxiliary fluid diameters remain subject to F3 [T].</p>
<p>The code review found two defects, both fixed. F1: the auxiliary-line bore area was always zero in the workflow, so the effective internal diameter was the main bore alone ({bore_only:.4f} m instead of {bare['internal_fluid_ID']:.4f} m) and the stack-up left out the auxiliary-line contents. F2: a joint with an unknown Weight Method failed later on an unbound variable; it is now refused with its name. Six findings remain open (section 8). The stack-up tensions, the OrcaFlex and Shear7 model builders and the spreadsheet reader are not evaluated in this report.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> prepares a vertical riser model from spreadsheet tables: joint section and mass properties, hydrodynamic coefficients, flexible joints, tensioners and p-y rows, then delegates the stack-up to <code>TypicalRiserStackUpCalculations</code> and model writing to the OrcaFlex and Shear7 builders [S]. This report covers the joint-property methods of <code>VerticalRiser</code> and stack mass assignment, which run without a spreadsheet or a solver. The <a href="../../../../src/digitalmodel/subsea/vertical_riser/docs/agent-pack.md">knowledge pack</a> describes the inputs and outputs of the whole workflow [W].</p>
<h2 id="s3">3. Input basis</h2>
<p>The joints are synthetic and chosen for clean hand arithmetic [H]. They are not a vendor joint or a design case. Steel properties are the module's base configuration values [C]; its file marks the X80 grade values "Assumed". Hydrodynamic coefficients are passed through unchanged and are set to 1 and 0 only to fill the columns.</p>
<table><thead><tr><th>Joint</th><th>Type</th><th>Weight Method</th><th>OD [in]</th><th>WT [in]</th><th>Length [ft]</th><th>Dry wt. [kip]</th><th>Wet wt. [kip]</th><th>Drag diameter [in]</th></tr></thead><tbody>{joint_inputs}</tbody></table>
<p class="caption">Table 2. Synthetic joint rows [H]. A dash marks an empty spreadsheet cell, read as NaN.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Steel modulus E</td><td>30,000,000</td><td>psi</td><td>[C]</td></tr>
<tr><td>Steel density</td><td>0.2817929 (7,800.0 kg/m³)</td><td>lb/in³</td><td>[C]</td></tr>
<tr><td>Poisson's ratio</td><td>0.30</td><td>-</td><td>[C]</td></tr>
<tr><td>API 5L X80 SMYS / SMUS</td><td>80,000 / 95,000</td><td>psi</td><td>[C], marked "Assumed"</td></tr>
<tr><td>Sea water density</td><td>1,025</td><td>kg/m³</td><td>[C]</td></tr>
<tr><td>Pound to kilogram, as coded</td><td>0.4536</td><td>kg/lb</td><td>[S]; exact value 0.45359237 [N]</td></tr>
<tr><td>Inch to metre</td><td>0.0254</td><td>m/in</td><td>[N], exact</td></tr>
<tr><td>psi to kPa</td><td>6.894757</td><td>kPa/psi</td><td>[N]</td></tr>
</tbody></table>
<p class="caption">Table 3. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public method inventory</h2>
<p>Calculated weight: the steel area A = π/4 (OD² − ID²), ID = OD − 2 WT, times the steel density in lb/in³ gives lb/in, converted to kg/m by 0.4536 / 0.0254. The flooded submerged mass subtracts the water displaced by the wall, ρ<sub>w</sub> π/4 (OD² − ID²), and the buoyancy diameter is the steel OD [S].</p>
<p>Before the stack is built, each measured joint needs a positive length in ft, a positive dry weight in kip and a signed wet weight in kip. All three must be finite. Calculated rows can leave the weight cells blank. The stack adds auxiliary masses once to calculated carriers flagged with a numeric 1. A numeric 0 excludes them. Measured carrier weights are assumed to include attached lines [S, T].</p>
<p>The measured dry and wet joint weights in kip are converted to kg by 0.4536 × 1000 and divided by the joint length in m. The buoyancy diameter is recovered from (dry − wet) = ρ<sub>w</sub> π/4 (D² − ID²) [S]. A blank drag diameter takes the buoyancy diameter.</p>
<p>Internal fluid diameter: with auxiliary lines present, d<sub>eff</sub> = √(4/π (A<sub>i,main</sub> + ΣA<sub>i,aux</sub>)), with each auxiliary bore area π/4 (OD − 2 WT)² from its own row [S]. Stiffnesses EA, EI and GJ are taken from <code>PipeSizing</code> in lbf and inch and converted to kN and m [S].</p>
<table><thead><tr><th>Public method of VerticalRiser</th><th>What it does</th><th>Evidence here</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 4. Public methods of <code>VerticalRiser</code>. The module function <code>vertical_riser(cfg)</code> runs the whole chain and, for VIV loading, a second Shear7 model.</p>
<h2 id="s5">5. Worked example</h2>
<p>Main pipe alone: ID = 21 − 2 × 0.875 = 19.25 in = 0.48895 m; OD = 0.5334 m. A = π/4 (21² − 19.25²) = 55.321 in². Dry mass = 55.321 × 0.2817929 = 15.589 lb/in; × 0.4536 / 0.0254 = {bare['MassPerUnitLength']:.2f} kg/m. Wall displacement = 1,025 × π/4 × (0.5334² − 0.48895²) = 36.58 kg/m; submerged mass = {bare['wet_weight_per_unit_length']:.2f} kg/m [H].</p>
<p>Each auxiliary wall adds π/4 × (4.5² − 3.5²) in² of steel. Applying the same density and displacement gives {data['joints'][2]['MassPerUnitLength']:.4f} kg/m dry and {data['joints'][2]['wet_weight_per_unit_length']:.4f} kg/m submerged per line. Adding both to the main pipe gives {assembly['dry']:.4f} and {assembly['wet']:.4f} kg/m respectively. The measured buoyancy joint weights already represent its assembly [H, S].</p>
<p>Auxiliary lines: bore 4.5 − 2 × 0.5 = 3.5 in = 0.0889 m; area π/4 × 0.0889² = 6.2072e-3 m² each, 1.2414e-2 m² for two (module: {aux:.4e} m²). d<sub>eff</sub> = √(0.48895² + 2 × 0.0889²) = {bare['internal_fluid_ID']:.4f} m, against {bore_only:.4f} m for the main bore alone [H].</p>
<p>Buoyancy joint: length 75 ft = 22.86 m. Dry = 30 × 453.6 / 22.86 = {buoy['MassPerUnitLength']:.2f} kg/m; wet = 5 × 453.6 / 22.86 = {buoy['wet_weight_per_unit_length']:.2f} kg/m. D = √((595.28 − 99.21) × 4 / π / 1,025 + 0.48895²) = {buoy['buoyancy_diameter']:.4f} m. The drag diameter is the supplied 54 in = {buoy['drag_diameter']:.4f} m [H].</p>
<p>Stiffness, bare joint: EA = 30e6 psi × 55.321 in² = 1.6596e9 lbf = {bare['EA']:.4g} kN; EI = 30e6 × π/64 (21⁴ − 19.25⁴) in⁴ = {bare['EI']:.4g} kN·m² [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/subsea/vertical_riser/test_joint_properties_3320.py</code> checks bore area, effective internal diameter and submerged carrier load against hand calculations. It also checks that an unknown Weight Method, missing measured weights or invalid component masses stop the calculation. <code>tests/reporting/test_vertical_riser_module_report.py</code> repeats the hand calculation on the committed <a href="results.json">results.json</a> and on a fresh API run, shows that a 1 % error fails it, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is closed-form hand calculation; the material values are checked only against the module's own configuration.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Joint</th><th>Dry [kg/m]</th><th>Submerged [kg/m]</th><th>ID [m]</th><th>Buoyancy D [m]</th><th>Drag D [m]</th><th>Internal fluid D [m]</th><th>EA [kN]</th><th>EI [kN·m²]</th></tr></thead><tbody>{joint_rows}</tbody></table>
<p class="caption">Table 5. Component masses before stack assembly. Measured weights are used directly. Because the stack-up table flags auxiliary lines, every joint row takes √(4/π (its own bore area + all auxiliary bore areas)) as its internal fluid diameter; the auxiliary lines therefore count their own bore twice (finding F3).</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>prepare_riser_model</code> calls <code>calculate_auxiliary_line_properties</code> before <code>calculate_joint_properties</code>, and the method looked the auxiliary rows up in the still-empty property list; it also added the first entry's area for every match. The auxiliary bore area was therefore always zero and the effective internal diameter equalled the main bore, so the stack-up contents term omitted the auxiliary-line contents. The area is now summed from the auxiliary rows' own OD and WT [S, T].</li>
<li><b>F2, fixed.</b> A Weight Method other than "measured" or "calculated" was logged and the method continued to an unbound <code>buoyancy_diameter</code>. It now raises <code>ValueError</code> naming the joint [S, T].</li>
<li><b>F3, open.</b> If any stack-up row has "Aux Lines Present" equal to 1, every joint row adds all auxiliary bore areas to its own: joints that carry no auxiliary lines receive them, and each auxiliary line counts its own bore twice (Table 5). A per-component rule needs a decision on the intended spreadsheet contract [S].</li>
<li><b>F4, open.</b> The analysis type is fixed to Fatigue, so the Extreme and Axial geotechnical branches cannot be reached; no riser type is set when all three type flags are false [S].</li>
<li><b>F5, open.</b> Every joint is given material grade API 5L X80 and zero corrosion allowance; the base configuration marks the X80 strengths "Assumed" [S, C].</li>
<li><b>F6, open.</b> The pound-to-kilogram factor is coded as 0.4536 instead of 0.45359237, which overstates masses by 0.0017 %; the measured branch also assumes the spreadsheet weights are in kip without a unit tag [S, N].</li>
<li><b>F7, open.</b> <code>save_data</code> and <code>prepare_plots</code> join the result folder and file name without a separator, as the knowledge pack records [S, W].</li>
<li><b>F8, open.</b> The joint measurement checks do not establish that OD and wall thickness give a physically possible bore [S].</li>
<li>NOT_EVALUATED: the stack-up tensions and stroke, tensioner and flexible-joint data, p-y selection, the spreadsheet reader, the OrcaFlex and Shear7 model builders and any comparison with a riser analysis or a code check. These need a public stack-up case and, for the builders, a licensed solver run.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>A public stack-up example with hand-checked effective tension is recommended as the next step, since F1 changes the contents weight in every riser with auxiliary lines. F3 and F5 need a decision on the spreadsheet contract before any change in results. Results computed before this revision for risers with auxiliary lines should be re-run.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the hand derivations in section 5.</li>
<li>[C] <code>src/digitalmodel/base_configs/modules/vertical_riser/vertical_riser.yml</code>, section Material.</li>
<li>[N] <a href="https://www.nist.gov/pml/special-publication-811/nist-guide-si-appendix-b-conversion-factors/nist-guide-si-appendix-b8">NIST SP 811, Appendix B.8</a>: pound (avoirdupois) = 0.45359237 kg, inch = 0.0254 m, psi = 6.894757 kPa.</li>
<li>[S] Module source; digests below.</li>
<li>[W] <a href="../../../../src/digitalmodel/subsea/vertical_riser/docs/agent-pack.md">Vertical riser knowledge pack</a>.</li>
<li>[T] The two test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Vertical riser module report

The [module report](index.html) reviews `src/digitalmodel/subsea/vertical_riser`
and works the joint properties of a synthetic riser joint, a buoyancy joint and
two auxiliary lines by hand. It records two fixed defects (auxiliary-line bore
area, unknown Weight Method) and six open findings. The stack-up tensions and
the solver model builders are not evaluated.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_vertical_riser_module_report.py --output-dir docs/reports/modules/vertical_riser
```

The builder uses the standard library, pandas and the public package; no solver.
It writes `index.html`, `results.json`, `changes.json`, `README.md` and
`manifest.json`. `tests/reporting/test_vertical_riser_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the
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
