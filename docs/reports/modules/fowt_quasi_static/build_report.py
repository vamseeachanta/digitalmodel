# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Build the module report for ``marine_ops.fowt_quasi_static`` (#3318).

Every number in the report is computed here from committed code and the
attributed public-reference basis, or is copied from that basis with its
source. The panel (BEM) solution is not run: natural periods, RAOs and
wave-frequency tensions are reported as NOT_EVALUATED and pointed to the case
report that runs them.

Rebuild from the repository root with the ``fowt`` extra installed:
    PYTHONPATH=src python docs/reports/modules/fowt_quasi_static/build_report.py
"""
from __future__ import annotations

import argparse
import html
import json
import math
import re
from hashlib import sha256
from pathlib import Path

import numpy as np

from digitalmodel.marine_ops.fowt_quasi_static.basis import aggregate
from digitalmodel.marine_ops.fowt_quasi_static.geometry import analytical_volume
from digitalmodel.marine_ops.fowt_quasi_static.mooring import (
    equilibrate,
    forces,
    line_results,
    mooring_system,
    stiffness,
)
from digitalmodel.marine_ops.fowt_quasi_static.response import mass_matrix, spectrum, wave_statistics
from digitalmodel.marine_ops.fowt_quasi_static.workflow import load_basis

ROOT = Path(__file__).resolve().parents[4]
HERE = Path(__file__).resolve().parent
REPORT_ID = "fowt-quasi-static-module-report"
REVISION = "01"
DATE = "2026-12-27"
STYLE_SOURCE = "docs/reports/pipeline-ffs-assessment.html"
BASIS = "docs/domains/orcaflex/wind/fowt-volturnus/basis.yml"
INPUT = "examples/workflows/fowt-volturnus-mooring/input.yml"
CASE_REPORT = "docs/reports/fowt-volturnus-mooring-analysis.html"
REBUILD = "PYTHONPATH=src python docs/reports/modules/fowt_quasi_static/build_report.py"
DELIVERABLES = ("index.html", "results.json", "changes.json")
BOUND_SOURCES = (
    "src/digitalmodel/marine_ops/fowt_quasi_static/basis.py",
    "src/digitalmodel/marine_ops/fowt_quasi_static/geometry.py",
    "src/digitalmodel/marine_ops/fowt_quasi_static/mooring.py",
    "src/digitalmodel/marine_ops/fowt_quasi_static/response.py",
    "src/digitalmodel/marine_ops/fowt_quasi_static/workflow.py",
    "docs/reports/modules/fowt_quasi_static/build_report.py",
    "tests/marine_ops/fowt_quasi_static/test_module_report.py",
    BASIS,
    INPUT,
    STYLE_SOURCE,
)
# Analysis frequency band of the case input, rad/s; spectral moments below are
# taken on this band so that the energy outside it is visible.
BAND_POINTS = 2001

CHANGES = {
    "report": REPORT_ID,
    "revision": REVISION,
    "date": DATE,
    "changes": [
        "Reject grounded solutions beyond lift-off, promote integer RAOs before "
        "squaring and distinguish the fixed-draft reaction from the applied load.",
        "First issue: public-method inventory, code review, worked example on the "
        "public VolturnUS-S basis, comparisons with published values and "
        "NOT_EVALUATED limits for the panel solution and code checks.",
    ],
}


def sig(value: float, digits: int = 6) -> float:
    """Round to significant figures so the record rebuilds across platforms."""
    value = float(value)
    if abs(value) < 1e-6:
        return 0.0  # solver round-off (sway offset, residual) is not a result
    if not math.isfinite(value):
        return value
    return float(f"{value:.{digits}g}")


def tidy(node):
    """Apply :func:`sig` through nested results."""
    if isinstance(node, dict):
        return {key: tidy(item) for key, item in node.items()}
    if isinstance(node, (list, tuple)):
        return [tidy(item) for item in node]
    if isinstance(node, (float, np.floating)):
        return sig(node)
    if isinstance(node, np.integer):
        return int(node)
    return node


def _value(basis: dict, path: str) -> dict:
    node = basis
    for key in path.split("."):
        node = node[key]
    return {"value": node["value"], "unit": node["unit"], "source": node["source"]}


def calculate() -> dict:
    """Call the public module functions and keep inputs and outputs together."""
    basis = load_basis(ROOT)
    environment = basis["environment"]
    rho = environment["water_density"]["value"]
    gravity = environment["gravity"]["value"]
    inputs = {key: _value(basis, path) for key, path in {
        "water_depth": "environment.water_depth",
        "water_density": "environment.water_density",
        "gravity": "environment.gravity",
        "draft": "geometry.draft",
        "central_column_diameter": "geometry.central_column_diameter",
        "outer_column_diameter": "geometry.outer_column_diameter",
        "outer_column_radius": "geometry.outer_column_radius",
        "pontoon_width": "geometry.pontoon_width",
        "pontoon_height": "geometry.pontoon_height",
        "line_mass": "mooring.mass_per_length",
        "line_volume_diameter": "mooring.volume_equivalent_diameter",
        "line_axial_stiffness": "mooring.axial_stiffness",
        "line_length": "mooring.unstretched_length",
        "minimum_breaking_load": "mooring.minimum_breaking_load",
        "rated_rotor_thrust": "turbine.rated_rotor_thrust",
        "hub_height": "turbine.hub_height",
        "intact_tension_factor": "analysis.intact_tension_factor",
    }.items()}
    published = {key: _value(basis, path) for key, path in {
        "system_mass": "published.system_mass",
        "displacement": "published.displacement",
        "pretension": "mooring.published_pretension",
    }.items()}

    rigid = aggregate(basis, basis["system"]["adopted_reading"])
    volume = analytical_volume(basis)
    buoyancy = rho * gravity * volume
    weight = rigid["mass"] * gravity
    mass6 = mass_matrix(basis, basis["system"]["adopted_reading"])

    intact = mooring_system(basis)
    still = forces(intact, np.zeros(6))
    pretensions = [float(line.TB) for line in intact.lineList]
    zero_stiffness = stiffness(intact, np.zeros(6))
    imbalance = buoyancy - weight + still[2]

    cases = {}
    for name, removed in (("intact", None), ("line_1_removed", 0)):
        system = mooring_system(basis, removed=removed)
        result = equilibrate(system, basis, 0.0)
        cases[name] = {
            "heading_deg": 0.0,
            "offset_m": result["offset"][:2].tolist(),
            "horizontal_residual_within_1_n": bool(np.linalg.norm(result["residual"][:2]) < 1.0),
            "lines": line_results(system, result["offset"], basis, removed is not None),
        }
    anchors = basis["mooring"]["anchors"]["value"]
    anchor_x = [float(anchor[0]) for anchor in anchors]

    band = basis["analysis"]["wave_frequency_range"]["value"]
    omega = np.linspace(band[0], band[1], BAND_POINTS)
    seas = {}
    for name in ("operating", "extreme"):
        sea = environment[name]
        hs = sea["significant_wave_height"]["value"]
        density = spectrum(omega, hs, sea["peak_period"]["value"], sea["jonswap_gamma"]["value"])
        stats = wave_statistics(omega, np.ones_like(omega), density,
                                basis["analysis"]["duration"]["value"])
        seas[name] = {"hs_m": hs, "tp_s": sea["peak_period"]["value"],
                      "gamma": sea["jonswap_gamma"]["value"],
                      "m0_band_m2": stats["m0"], "m0_total_m2": hs**2 / 16,
                      "band_fraction": stats["m0"] / (hs**2 / 16),
                      "wave_maximum_band_m": stats["maximum"]}

    line = basis["mooring"]
    submerged_weight = (line["mass_per_length"]["value"]
                        - rho * math.pi * line["volume_equivalent_diameter"]["value"]**2 / 4) * gravity
    return tidy({
        "report": REPORT_ID,
        "revision": REVISION,
        "basis": BASIS,
        "input": INPUT,
        "inputs": inputs,
        "published": published,
        "rigid_body": {
            "mass_kg": rigid["mass"],
            "cg_m": rigid["cg"].tolist(),
            "mass_difference_percent": 100 * (rigid["mass"] / published["system_mass"]["value"] - 1),
            "surge_pitch_coupling_kg_m": mass6[0, 4],
        },
        "hydrostatics": {
            "volume_m3": volume,
            "volume_difference_percent": 100 * (volume / published["displacement"]["value"] - 1),
            "buoyancy_n": buoyancy,
            "weight_n": weight,
            "mooring_vertical_n": still[2],
            "vertical_imbalance_n": imbalance,
            "vertical_imbalance_percent_of_weight": 100 * imbalance / weight,
            "balancing_mass_kg": (buoyancy + still[2]) / gravity,
            "balancing_mass_difference_percent":
                100 * ((buoyancy + still[2]) / gravity / published["system_mass"]["value"] - 1),
        },
        "mooring": {
            "submerged_weight_n_per_m": submerged_weight,
            "fairlead_pretension_n": pretensions,
            "pretension_difference_percent": [100 * (t / published["pretension"]["value"] - 1)
                                              for t in pretensions],
            "zero_offset_stiffness": {"surge_n_per_m": zero_stiffness[0, 0],
                                      "sway_n_per_m": zero_stiffness[1, 1],
                                      "yaw_nm_per_rad": zero_stiffness[5, 5]},
            "anchor_x_m": anchor_x,
            "cases": cases,
        },
        "spectra": seas,
        "analysis_band_rad_s": list(band),
        "not_evaluated": [
            "Panel (BEM) added mass, damping and excitation; natural periods; RAOs",
            "Wave-frequency and slow-drift tensions and offsets",
            "Design-code checks of line strength, offset or anchor capacity",
        ],
    })


def lookup(record: dict, locator: str):
    """Resolve a dotted binding such as ``mooring.cases.intact.offset_m.0``."""
    value = record
    for key in locator.split("."):
        value = value[int(key)] if isinstance(value, list) else value[key]
    return value


def fmt(value: float, digits: int = 4) -> str:
    """Display four significant figures with a true minus sign."""
    value = float(value)
    if value == 0:
        return "0"
    magnitude = math.floor(math.log10(abs(value)))
    decimals = max(0, digits - 1 - magnitude)
    text = f"{value:,.{decimals}f}" if abs(value) >= 1e4 else f"{value:.{decimals}f}"
    return text.replace("-", "\u2212")


def table(headers, rows, caption) -> str:
    """Render a table with its caption below it."""
    head = "".join(f'<th scope="col">{html.escape(h)}</th>' for h in headers)
    body = "".join("<tr>" + "".join(f"<td>{cell}</td>" for cell in row) + "</tr>" for row in rows)
    return (f'<div class="table-wrap"><table><thead><tr>{head}</tr></thead>'
            f'<tbody>{body}</tbody></table><p class="caption">{caption}</p></div>')


def build(record: dict) -> str:
    """Write the ten-section report from one calculation record."""
    def n(key, digits=4, scale=1.0):
        return (f'<span data-value="{key}" data-scale="{scale:g}">'
                f'{fmt(lookup(record, key) * scale, digits)}</span>')

    def ref(number):
        return f'[<a href="#ref-{number}">{number}</a>]'

    inputs = record["inputs"]
    style = re.search(r"<style>(.*?)</style>", (ROOT / STYLE_SOURCE).read_text(encoding="utf-8"), re.S)[1]
    contents = ["Executive Summary", "Introduction", "Data Basis", "Theory and Equations",
                "Worked Example", "Validation Evidence", "Limits of Use", "Recommendations",
                "References", "Appendix"]
    nav = "".join(f'<li><a href="#section-{i}">{t}</a></li>' for i, t in enumerate(contents, 1))
    intact = "mooring.cases.intact"
    damaged = "mooring.cases.line_1_removed"

    revisions = table(["Revision", "Date", "What changed and why"],
                      [["00", "2026-12-23", html.escape(CHANGES["changes"][1])],
                       [REVISION, DATE, html.escape(CHANGES["changes"][0])]],
                      "Table 1. Revision history.")
    api = table(["Function", "File", "Purpose", "Evidence in this report"], [
        ["<code>parallel_axis</code>, <code>aggregate</code>", "basis.py",
         "Rigid-body mass, centre of gravity and inertia of platform, tower and RNA", "Table 4"],
        ["<code>analytical_volume</code>", "geometry.py",
         "Submerged volume of the column and pontoon union by exact chords", "Table 4"],
        ["<code>hull_mesh</code>", "geometry.py", "Panel mesh for the BEM solver", "Not run (Section 7)"],
        ["<code>solve_hydrodynamics</code>, <code>coefficient_arrays</code>", "hydrodynamics.py",
         "Capytaine radiation and diffraction solution", "Not run (Section 7)"],
        ["<code>grounded_horizontal_tension</code>", "mooring.py",
         "Inextensible grounded catenary, closed form", "Section 6, hand check"],
        ["<code>mooring_system</code>, <code>forces</code>, <code>stiffness</code>, "
         "<code>equilibrate</code>, <code>line_results</code>", "mooring.py",
         "MoorPy three-chain system, fixed-attitude horizontal equilibrium, line results",
         "Tables 4 to 7"],
        ["<code>spectrum</code>, <code>wave_statistics</code>", "response.py",
         "JONSWAP density and narrow-band statistics", "Table 8, Section 6"],
        ["<code>mass_matrix</code>", "response.py", "Six-degree rigid-body mass matrix", "Section 6"],
        ["<code>natural_periods</code>, <code>response_operators</code>", "response.py",
         "Coupled natural periods and RAOs from BEM coefficients", "Not run (Section 7)"],
        ["<code>load_basis</code>, <code>summarise</code> and helpers", "workflow.py",
         "Case input, retained panel provenance and the case report", "Inputs only"],
    ], "Table 2. Public functions of <code>marine_ops.fowt_quasi_static</code>.")
    data_rows = []
    for key, label in (("water_depth", "Water depth"), ("water_density", "Water density"),
                       ("gravity", "Gravity"), ("draft", "Draft"),
                       ("central_column_diameter", "Central column diameter"),
                       ("outer_column_diameter", "Outer column diameter"),
                       ("outer_column_radius", "Outer column radius from centre"),
                       ("pontoon_width", "Pontoon width"), ("pontoon_height", "Pontoon height"),
                       ("line_mass", "Chain mass per length"),
                       ("line_volume_diameter", "Chain volume-equivalent diameter"),
                       ("line_axial_stiffness", "Chain axial stiffness"),
                       ("line_length", "Unstretched line length"),
                       ("minimum_breaking_load", "Minimum breaking load"),
                       ("rated_rotor_thrust", "Rated rotor thrust"), ("hub_height", "Hub height"),
                       ("intact_tension_factor", "Screening tension factor")):
        item = inputs[key]
        data_rows.append([label, n(f"inputs.{key}.value"), html.escape(item["unit"]),
                          html.escape(item["source"])])
    data = table(["Quantity", "Value", "Unit", "Source"], data_rows,
                 f"Table 3. Inputs read from <code>{BASIS}</code> through <code>{INPUT}</code>. "
                 "The screening factor is an assumption of the case input, not a code value.")
    published = record["published"]
    compare = table(["Quantity", "Module", "Published", "Difference", "Published source"], [
        ["System mass (kg)", n("rigid_body.mass_kg"), n("published.system_mass.value"),
         n("rigid_body.mass_difference_percent", 3) + " %",
         html.escape(published["system_mass"]["source"])],
        ["Displaced volume (m³)", n("hydrostatics.volume_m3"), n("published.displacement.value"),
         n("hydrostatics.volume_difference_percent", 2) + " %",
         html.escape(published["displacement"]["source"])],
        ["Fairlead pretension, line 1 (N)", n("mooring.fairlead_pretension_n.0"),
         n("published.pretension.value"), n("mooring.pretension_difference_percent.0", 2) + " %",
         html.escape(published["pretension"]["source"])],
        ["Fairlead pretension, lines 2 and 3 (N)", n("mooring.fairlead_pretension_n.1"),
         n("published.pretension.value"), n("mooring.pretension_difference_percent.1", 2) + " %",
         html.escape(published["pretension"]["source"])],
    ], "Table 4. Module results against the published reference platform. "
       "Mass and volume differences are representation checks; the pretension is an "
       "independent published value for the same line definition.")
    vertical = table(["Term", "Value (MN)", "Basis"], [
        ["Buoyancy ρgV", n("hydrostatics.buoyancy_n", 5, 1e-6), "Table 4 volume, Table 3 ρ and g"],
        ["Weight mg", n("hydrostatics.weight_n", 5, 1e-6), "Table 4 module mass"],
        ["Mooring vertical force at zero offset", n("hydrostatics.mooring_vertical_n", 4, 1e-6),
         "<code>forces</code> at the still-water position"],
        ["Net vertical force", n("hydrostatics.vertical_imbalance_n", 4, 1e-6),
         n("hydrostatics.vertical_imbalance_percent_of_weight", 3) + " % of weight"],
    ], "Table 5. Vertical balance at the fixed published draft. A negative net force is "
       "a downward resultant held by the fixed-draft constraint.")

    def line_rows(case):
        rows = []
        for index, line in enumerate(lookup(record, f"{case}.lines")):
            base = f"{case}.lines.{index}"
            rows.append([str(line["line"]), n(f"{base}.tension", 4, 1e-6),
                         n(f"{base}.utilisation", 3), n(f"{base}.grounded_length"),
                         n(f"{base}.anchor_angle", 2)])
        return rows
    lines_intact = table(["Line", "Tension (MN)", "Factored utilisation", "Grounded length (m)",
                          "Anchor uplift angle (°)"], line_rows(intact),
                         f"Table 6. Intact system under rated thrust at 0° heading: surge offset "
                         f"{n(intact + '.offset_m.0')} m. Utilisation is tension × "
                         f"{n('inputs.intact_tension_factor.value')} / MBL.")
    lines_damaged = table(["Line", "Tension (MN)", "Factored utilisation", "Grounded length (m)",
                           "Anchor uplift angle (°)"], line_rows(damaged),
                          f"Table 7. Line 1 removed, rated thrust at 0° heading: surge offset "
                          f"{n(damaged + '.offset_m.0')} m.")
    seas = table(["Sea state", "Hs (m)", "Tp (s)", "γ", "m₀ in band (m²)", "Hs²/16 (m²)",
                  "Fraction in band"], [
        [name.title(), n(f"spectra.{name}.hs_m", 3), n(f"spectra.{name}.tp_s", 3),
         n(f"spectra.{name}.gamma", 3), n(f"spectra.{name}.m0_band_m2"),
         n(f"spectra.{name}.m0_total_m2"), n(f"spectra.{name}.band_fraction")]
        for name in ("operating", "extreme")],
        "Table 8. JONSWAP zeroth moment inside the case analysis band against the "
        "full-axis value Hs²/16. Sea states from Allen et al. (2020) Table 12 " + ref(1) + ".")
    locators = table(["Record", "Repository locator"], [[html.escape(t), f"<code>{p}</code>"] for t, p in (
        ("Module source", "src/digitalmodel/marine_ops/fowt_quasi_static/"),
        ("Attributed public basis", BASIS), ("Case input", INPUT),
        ("Source register", "docs/domains/orcaflex/wind/fowt-volturnus/SOURCES.md"),
        ("Case report with the panel solution", CASE_REPORT),
        ("Existing module tests", "tests/marine_ops/fowt_quasi_static/"),
        ("Report tests and hand checks", "tests/marine_ops/fowt_quasi_static/test_module_report.py"),
        ("Report builder", "docs/reports/modules/fowt_quasi_static/build_report.py"))],
        "Table 9. Repository records.")
    changes = f'<li>{html.escape(CHANGES["changes"][0])}</li>'
    not_evaluated = "".join(f"<li>{html.escape(item)}: NOT_EVALUATED.</li>" for item in record["not_evaluated"])
    return f'''<!DOCTYPE html>
<html lang="en"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>FOWT quasi-static module report</title>
<style>{style}</style>
<style>.caption{{font-size:.9em;margin:.4em 0 1.2em}}.formula{{font-family:monospace}}</style>
</head>
<body class="hs-doc" id="{REPORT_ID}" data-revision="{REVISION}">
<header><h1>Module report: floating wind quasi-static mooring and response
(<code>marine_ops.fowt_quasi_static</code>)</h1>
<p>Draft for maintainer review</p><p>Revision {REVISION} · {DATE}</p></header>
<div class="layout"><nav aria-label="Contents"><ol>{nav}</ol></nav><main>
<section id="section-1"><h2>1. Executive Summary</h2>
<p>The module reproduces the published static properties of the public VolturnUS-S
reference platform. The fairlead pretension differs from the published
{n("published.pretension.value", 4, 1e-3)} kN by {n("mooring.pretension_difference_percent.0", 2)} %
and the displaced volume from the published value by
{n("hydrostatics.volume_difference_percent", 2)} % {ref(1)}.
The system mass aggregated from the reference turbine repository components {ref(2)} exceeds the
published system mass by {n("rigid_body.mass_difference_percent", 3)} %. The published mass
balances buoyancy less the mooring load within
{n("hydrostatics.balancing_mass_difference_percent", 2)} %. At zero offset the downward resultant
(Table 5) requires an upward reaction of {n("hydrostatics.vertical_imbalance_n", 6, -1e-6)} MN
to hold draft fixed. The source of the mass difference is not established; the
component-by-component comparison with the definition report has not been made.</p>
<ul>
<li>Under rated thrust at 0° heading the intact surge offset is {n(intact + ".offset_m.0")} m
and the highest factored utilisation is {n(intact + ".lines.0.utilisation", 3)} against the
utilisation limit of 1.0 set in the case input.</li>
<li>With line 1 removed the platform moves {n(damaged + ".offset_m.0")} m downwind, beyond the
anchors of the two remaining lines at x = {n("mooring.anchor_x_m.1")} m. The static model
finds an equilibrium only after the remaining lines reverse direction. The factored
utilisation is {n(damaged + ".lines.0.utilisation", 3)}, so the governing damaged-case
consequence is the excursion, not line strength.</li>
<li>The code review found no correctness defect in the public functions; no source change is made.
Natural periods, RAOs, wave-frequency tensions and any design-code check are NOT_EVALUATED here.</li>
</ul>
</section>
<div id="revision-history"><h3>Revision history</h3>{revisions}</div>
<section id="section-2"><h2>2. Introduction</h2>
<p>The module computes the static and quasi-static response of a three-column
semi-submersible floating wind turbine held by three catenary chains. It aggregates the rigid
body, builds the submerged hull, solves first-order panel hydrodynamics with Capytaine, solves
mooring equilibrium with MoorPy and combines them into linear response statistics. The
workflow and the finished case report are in <code>workflow.py</code> and <code>report.py</code>;
the case report is <code>{CASE_REPORT}</code>.</p>
<p>This report documents the public functions (Table 2), checks the parts that run without the
panel solver against published values and hand calculations, and states what remains unchecked.</p>
{api}
</section>
<section id="section-3"><h2>3. Data Basis</h2>
<p>All inputs come from the attributed public basis. Each value keeps its source and locator in
the basis file; the sources are the platform definition report {ref(1)}, the turbine definition
report and the reference turbine repository at a pinned commit {ref(2)}. Table 3 lists the inputs
used here.</p>
{data}
</section>
<section id="section-4"><h2>4. Theory and Equations</h2>
<p>The rigid body is aggregated with the parallel-axis identity
<span class="formula">I_O = I_G + m[(r·r)I − r⊗r]</span>; the tower is integrated piecewise with
three-point Gauss–Legendre quadrature.</p>
<p>The submerged volume is the pontoon height times the plan area of the union of the four
circular columns and three rectangular pontoons, plus the column area over the remaining
draft. The union area is integrated over x from exact chord lengths.</p>
<p>The inextensible grounded catenary follows Irvine (1981) {ref(3)}: with catenary parameter
a = H/w, suspended length <span class="formula">s = √(z² + 2az)</span> and horizontal span of the
suspended part <span class="formula">x_s = a·acosh(1 + z/a)</span>, the line length L and the
horizontal anchor distance X satisfy <span class="formula">L − X = s − x_s</span>.
At lift-off, s = L gives a = (L² − z²)/(2z). The grounded solution includes
X = a·acosh(1 + z/a) at this limit and rejects larger spans. The system
solution uses the elastic catenary with seabed contact of MoorPy 1.3.0 {ref(4)}. Equilibrium is
solved in surge and sway only, at the published draft and zero heel; the vertical force and
moments are reported as constraint reactions.</p>
<p>The JONSWAP density uses peak shape σ = 0.07 below and 0.09 above the peak frequency
{ref(5)} and is normalised so that its zeroth moment over the full positive frequency axis is
Hs²/16. The most probable maximum of a narrow-band response is
<span class="formula">√(2m₀ ln N)</span> with <span class="formula">N = T/(2π√(m₀/m₂))</span> {ref(6)}.</p>
</section>
<section id="section-5"><h2>5. Worked Example</h2>
<p>The VolturnUS-S platform with the IEA 15 MW turbine is loaded by the rated rotor thrust of
{n("inputs.rated_rotor_thrust.value", 4, 1e-6)} MN applied at hub height {n("inputs.hub_height.value")} m,
at 0° heading (wind and thrust toward +x). Line 1 lies upwind, with its anchor at
x = {n("mooring.anchor_x_m.0")} m.</p>
{compare}
{vertical}
<p>The zero-offset restoring stiffness is {n("mooring.zero_offset_stiffness.surge_n_per_m", 4, 1e-3)} kN/m
in surge and {n("mooring.zero_offset_stiffness.sway_n_per_m", 4, 1e-3)} kN/m in sway; equal values
follow from the three-fold symmetry of the line layout.</p>
{lines_intact}
{lines_damaged}
<p>The horizontal equilibrium residual is below 1 N in both cases; <code>equilibrate</code>
refuses a residual above 100 N.</p>
{seas}
</section>
<section id="section-6"><h2>6. Validation Evidence</h2>
<p>Comparator classes are kept apart. Table 4 compares module results with published values:
the pretension is an independent published value; volume and mass compare the module's
representation with the same reference platform. The hand checks below are closed-form and
are asserted in <code>tests/marine_ops/fowt_quasi_static/test_module_report.py</code>:</p>
<ul>
<li>Grounded catenary: for a = 1000 m, z = 186 m, L = 850 m and w = 5,846 N/m the closed form gives
s = 637.649 m, x_s = 600.839 m and X = 813.191 m. <code>grounded_horizontal_tension</code> returns
H = 5.846 MN at that X.</li>
<li>Narrow-band statistics: a unit RAO on a constant density of 2 m²·s/rad over 0.5–1.0 rad/s gives
m₀ = 1 m², m₂ = 0.58333 m²/s², N = 1312.8 cycles in 3 h and a most probable maximum of 3.7894 m.</li>
<li>Rigid-body mass matrix: the surge–pitch term equals m·z_G
({n("rigid_body.surge_pitch_coupling_kg_m", 4)} kg·m) and the matrix is symmetric.</li>
<li>Submerged volume: the exact-chord integral is compared with an independent polygon union of
finely segmented circles.</li>
<li>Vertical balance (Table 5): a conservation check. The net downward force is
{n("hydrostatics.vertical_imbalance_percent_of_weight", 3, -1)} % of weight. The mass that balances
buoyancy less the mooring load, {n("hydrostatics.balancing_mass_kg")} kg, differs from the published
system mass by {n("hydrostatics.balancing_mass_difference_percent", 2)} %; the module holds draft
fixed and reports the difference as a constraint reaction.</li>
</ul>
<p>The existing module suite covers the closed-form catenary against MoorPy, line-removal
equilibrium, mesh closure and volume, the BEM phasor convention, low-frequency radiation,
coupled natural periods and the case report rebuild.</p>
</section>
<section id="section-7"><h2>7. Limits of Use</h2>
<ul>{not_evaluated}</ul>
<p>Offsets are static, at fixed draft and attitude, under mean rated thrust only. No current,
wind drag on the hull, wave drift or dynamic amplification is included. The seabed friction of
MoorPy is zero {ref(4)}. The screening factor 1.953125 (= 1.25³) is an assumption of the case
input and does not establish compliance with any design code. The JONSWAP band of
{n("analysis_band_rad_s.0", 2)}–{n("analysis_band_rad_s.1", 2)} rad/s holds
{n("spectra.operating.band_fraction", 4, 100)} % of the operating-sea energy and
{n("spectra.extreme.band_fraction", 4, 100)} % of the extreme-sea energy (Table 8).</p>
</section>
<section id="section-8"><h2>8. Recommendations</h2>
<ul>
<li>The damaged-line excursion of {n(damaged + ".offset_m.0")} m should be treated as the governing
result of the static screen; a transient line-break simulation is recommended before any
redundancy conclusion is drawn.</li>
<li>The {n("rigid_body.mass_difference_percent", 3)} % mass excess should be resolved against the
platform definition report before draft-sensitive results are used, since it appears directly
in the net vertical force in Table 5.</li>
<li>Code checks of line strength, offset and anchor load should be added with the governing code
named in the case input; none is applied here.</li>
</ul>
</section>
<section id="section-9"><h2>9. References</h2>
<ol>
<li id="ref-1">Allen, C., et al. (2020). Definition of the UMaine VolturnUS-S Reference Platform
Developed for the IEA Wind 15-Megawatt Offshore Reference Wind Turbine. NREL/TP-5000-76773.
Tables 1, 2, 6 and 12. <a href="https://docs.nlr.gov/docs/fy20osti/76773.pdf">docs.nlr.gov/docs/fy20osti/76773.pdf</a></li>
<li id="ref-2">Gaertner, E., et al. (2020). IEA Wind TCP Task 37: Definition of the IEA 15-Megawatt
Offshore Reference Wind Turbine. NREL/TP-5000-75698; and the IEA-15-240-RWT repository at
commit e4993d63de10f165389534461dd544006750fe60,
<a href="https://github.com/IEAWindTask37/IEA-15-240-RWT">github.com/IEAWindTask37/IEA-15-240-RWT</a>.</li>
<li id="ref-3">Irvine, H. M. (1981). Cable Structures. MIT Press. Catenary equations as cited in
<code>mooring.py</code>.</li>
<li id="ref-4">MoorPy 1.3.0, <code>moorpy/Catenary.py</code> and <code>moorpy/line.py</code>,
<a href="https://github.com/NatLabRockies/MoorPy/releases/tag/v1.3.0">release v1.3.0</a>.</li>
<li id="ref-5">Hasselmann, K., et al. (1973). Measurements of wind-wave growth and swell decay
during the Joint North Sea Wave Project (JONSWAP). Deutsche Hydrographische Zeitschrift,
Reihe A, Nr. 12.</li>
<li id="ref-6">Longuet-Higgins, M. S. (1952). On the statistical distribution of the heights of
sea waves. Journal of Marine Research 11(3), 245–266.</li>
</ol>
{locators}
</section>
<section id="section-10"><h2>10. Appendix</h2>
<h3>10.1 Code review</h3>
<p>The public functions in Table 2 were read against their stated equations. The catenary
residual, the JONSWAP normalisation, the narrow-band maximum, the parallel-axis shift, the
rigid-body mass matrix sign convention and the thrust moment arm are consistent with the
references. One observation is recorded without a change: <code>hull_mesh</code> sizes the
column facet count from a literal 12.5 m diameter instead of the basis value. The basis value
is 12.5 m, so results are unaffected; changing the line would also change the retained panel
provenance digests that the case report verifies.</p>
<h3>10.2 Rebuild</h3>
<p><code>{REBUILD}</code>. The results record stores six significant figures so that the
rebuild is byte-stable across platforms; the report displays four.</p>
<details id="engineering-changes"><summary>Engineering changes in this revision</summary><ul>{changes}</ul></details>
</section></main></div>
<script type="application/json" id="calculation-record">{json.dumps(record, ensure_ascii=False, sort_keys=True)}</script>
</body></html>
'''


def digest(path: Path) -> str:
    return sha256(path.read_bytes()).hexdigest()


def write(output: Path) -> None:
    """Write the deliverables and a manifest binding them to their sources."""
    output.mkdir(parents=True, exist_ok=True)
    record = calculate()
    (output / "index.html").write_text(build(record), encoding="utf-8", newline="\n")
    (output / "results.json").write_text(
        json.dumps(record, ensure_ascii=False, indent=2, sort_keys=True) + "\n",
        encoding="utf-8", newline="\n")
    (output / "changes.json").write_text(
        json.dumps(CHANGES, ensure_ascii=False, indent=2) + "\n", encoding="utf-8", newline="\n")
    manifest = {
        "artifacts": {name: digest(output / name) for name in DELIVERABLES},
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "schema_version": 1,
        "sources": {name: digest(ROOT / name) for name in BOUND_SOURCES},
    }
    (output / "manifest.json").write_text(
        json.dumps(manifest, indent=2, sort_keys=True) + "\n", encoding="utf-8", newline="\n")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, default=HERE)
    write(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
