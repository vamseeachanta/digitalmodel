# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the materials module report (#7119)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/materials"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review of the grade matrix and the line-pipe "
        "catalog, a hand-calculated X52 NPS 10 STD worked example and a wall "
        "sweep. A boolean NPS or dimension is now refused (nps=True had found "
        "NPS 1); a hull, structural or stainless grade is now refused by "
        "line_pipe (it had been labelled API 5L line pipe); the plain-end "
        "weight coefficient in the docstring is corrected from 10.68 to the "
        "code's own 10.691."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": (
        "For 3.000 mm ≤ t ≤ 16.000 mm the EN 10025-2 tensile minima are "
        "410 MPa for S275 and 470 MPa for S355 (#5999). S420 is counted "
        "separately because its product standard is unresolved."
    ),
}, {
    "revision": "C", "date": "2026-12-25",
    "change": (
        "Follow-up to the after-merge read of revision A. LinePipe now checks "
        "its own nps field: nps=True had been labelled NPS 1 and nps=nan NPS "
        "nan; nps must now be a finite, positive catalog size whose OD equals "
        "od_in. Every numeric input of LinePipe and the four NPS lookups is "
        "checked with digitalmodel.common.validate, which also refuses "
        "np.timedelta64, masked entries and complex values; LinePipe refuses a "
        "grade that is not a MaterialGrade and a schedule that is not "
        "non-blank text. Before revision A, math.isfinite rejected text and "
        "None dimensions without naming the field. "
        "No computed value changes."
    ),
}, {
    "revision": "D", "date": "2026-12-26",
    "change": (
        "The second read found that a direct LinePipe could still label a "
        "structural grade as API 5L or give a wall the wrong schedule. Both "
        "construction paths now check the grade and the schedule against the "
        "product. The catalog rejects rounding onto another NPS. Dimensions "
        "must give finite, positive weight and bore volume. The report clarifies "
        "optional NPS and the weight conversion tolerance. Calculated results "
        "are unchanged."
    ),
}, {
    "revision": "E", "date": "2026-12-26",
    "change": (
        "Exact comparisons rejected valid dimensions converted from millimetres. "
        "LinePipe now accepts a relative difference up to 1e-9 in the catalog "
        "OD and scheduled wall and stores the tabulated dimensions. The NPS "
        "key remains exact. The worked example and wall sweep are unchanged."
    ),
}, {
    "revision": "F", "date": "2026-12-28",
    "change": (
        "For A25/L175 the assumed registry limit of nominal 141.3 mm includes "
        "NPS 5. Catalog and explicit outside diameters may reach 5.563 in "
        "(141.3002 mm). Confirmation from the API 5L text is not established. "
        "The sweep covers catalog entries only."
    ),
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in ("__init__.py", "grades.py", "line_pipe.py")
] + [
    "scripts/reports/build_materials_module_report.py",
    "tests/reporting/test_materials_module_report.py",
    "tests/materials/test_review_findings_7119.py",
    "tests/materials/test_line_pipe.py",
    "tests/materials/test_grade_matrix.py",
    "docs/domains/materials/line-pipe-validation-2026-06-28.md",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
_ADAPTER = ("-", "Legacy strength dict snapshot, kept verbatim for zero-change routing (issue 1089).")
INVENTORY = {
    "MaterialGrade": ("Name, standard, SMYS and SMTS [MPa], E [MPa], ν, ρ [kg/m³].",
                      "Frozen grade record with psi views."),
    "GRADES": ("-", "Registry: 14 API 5L, 16 IACS UR W11, 2 EN 10025-2, 1 S420 (product standard unresolved), 5 ASTM A312 and 2 ASTM A790 grades."),
    "get": ("Grade name, ISO L-grade, UNS number or alias.", "MaterialGrade; KeyError if unknown."),
    "all_grades": ("-", "All MaterialGrade records in registry order."),
    "by_standard": ("Standard text (substring, case ignored).", "Matching MaterialGrade records (finding F4)."),
    "smys_mpa": ("Grade name.", "SMYS [MPa]."),
    "smts_mpa": ("Grade name; psl PSL1 or PSL2 for API 5L.", "SMTS [MPa]; ValueError if the level is not listed."),
    "smys_psi": ("Grade name.", "SMYS [psi] = MPa × 145.0377."),
    "smts_psi": ("Grade name; psl.", "SMTS [psi]."),
    "smys_kn_m2": ("Grade name.", "SMYS [kN/m²]."),
    "smts_kn_m2": ("Grade name; psl.", "SMTS [kN/m²]."),
    "smys_pa": ("Grade name.", "SMYS [Pa]."),
    "smts_pa": ("Grade name; psl.", "SMTS [Pa]."),
    "legacy_smys_psi_dict": ("-", "SMYS [psi] = grade number × 1000 for X42 to X80."),
    "legacy_smts_psi_dict": ("-", "PSL2 SMTS [psi], rounded to 100 psi, X42 to X80."),
    "legacy_smys_table_mpa": _ADAPTER,
    "legacy_pipe_db_grades_mpa": _ADAPTER,
    "legacy_pipe_db_grades_pa": _ADAPTER,
    "legacy_riser_pipe_grades_mpa": _ADAPTER,
    "legacy_pipeline_material_library_mpa": _ADAPTER,
    "MPA_PER_PSI": ("-", "1 / 145.0377 MPa per psi."),
    "PSI_PER_MPA": ("-", "145.0377 psi per MPa (finding F5)."),
    "LinePipe": ("OD and wall [in], an API 5L MaterialGrade, NPS, schedule.",
                 "ID, D/t, metal and bore area [in²], OD/wall/ID [mm], plain-end weight [kg/m, lb/ft], bore volume [m³/m, bbl/ft], product reference."),
    "line_pipe": ("API 5L grade; NPS or OD [in]; schedule or wall [in].", "LinePipe; ValueError for a non-API grade or a missing or doubled input."),
    "NPS_OD_IN": ("-", "NPS 1/8 to 80 → OD [in], ASME B36.10M."),
    "SCHEDULE_WT_IN": ("-", "NPS → schedule → wall [in], ASME B36.10M."),
    "UNSCHEDULED_WT_IN": ("-", "NPS 2 to 36 → walls [in] without a schedule name."),
    "list_nps": ("-", "Catalog NPS values, ascending."),
    "od_for_nps": ("NPS.", "OD [in]; KeyError if not listed, TypeError for a boolean."),
    "available_schedules": ("NPS.", "Schedule labels listed for that NPS."),
    "available_walls": ("NPS.", "Distinct walls [in], named and unnamed."),
    "wt_for_schedule": ("NPS; schedule label (SCH 40, sch40, 40, STD, XS, XXS).", "Wall [in]; KeyError if not listed."),
}
# [H] worked-example selection; a catalog product, not a design.
INPUTS = {"grade": "X52", "nps": 10.0, "schedule": "STD", "sweep_nps": 10.0}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def pipe_summary(pipe):
    """Unrounded LinePipe outputs."""
    return {
        "od_in": pipe.od_in, "wt_in": pipe.wt_in, "id_in": pipe.id_in,
        "d_over_t": pipe.d_over_t, "metal_area_in2": pipe.metal_area_in2,
        "bore_area_in2": pipe.bore_area_in2, "od_mm": pipe.od_mm,
        "wt_mm": pipe.wt_mm, "id_mm": pipe.id_mm,
        "weight_kg_m": pipe.weight_kg_m, "weight_lb_ft": pipe.weight_lb_ft,
        "internal_volume_m3_per_m": pipe.internal_volume_m3_per_m,
        "internal_volume_bbl_per_ft": pipe.internal_volume_bbl_per_ft,
        "reference": pipe.api_5l_reference, "schedule": pipe.schedule,
    }


def calculate():
    """Call the public API on the worked-example selection."""
    from digitalmodel import materials as m

    i = INPUTS
    g = m.get(i["grade"])
    worked = pipe_summary(m.line_pipe(i["grade"], nps=i["nps"], schedule=i["schedule"]))
    worked["grade"] = {
        "smys_mpa": m.smys_mpa(i["grade"]), "smts_psl2_mpa": m.smts_mpa(i["grade"]),
        "smts_psl1_mpa": m.smts_mpa(i["grade"], psl="PSL1"),
        "smys_psi": m.smys_psi(i["grade"]), "legacy_smys_psi": m.legacy_smys_psi_dict()[i["grade"]],
        "E_mpa": g.E_mpa, "rho_kg_m3": g.rho_kg_m3, "designation": g.designation,
        "source": g.source, "source_psl1": g.source_psl1,
    }
    walls = []
    for label in m.available_schedules(i["sweep_nps"]):
        row = pipe_summary(m.line_pipe(i["grade"], nps=i["sweep_nps"], schedule=label))
        walls.append(row)
    walls.sort(key=lambda r: (r["wt_in"], r["schedule"]))
    api = [{"name": x.name, "designation": x.designation, "smys_mpa": x.smys_mpa,
            "smts_psl1_mpa": x.smts_psl1_mpa, "smts_psl2_mpa": x.smts_mpa}
           for x in m.by_standard("API 5L")]
    counts = {}
    for x in m.all_grades():
        counts[x.standard] = counts.get(x.standard, 0) + 1
    return {"inputs": i, "worked": worked, "wall_sweep": walls, "api_5l": api,
            "grade_counts": counts}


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


def _num(v, fmt):
    return "—" if v is None else format(v, fmt)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    w, gr = data["worked"], data["worked"]["grade"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    wall_rows = "".join(
        f"<tr><td>{esc(r['schedule'])}</td><td>{r['wt_in']:.3f}</td><td>{r['wt_mm']:.3f}</td>"
        f"<td>{r['d_over_t']:.2f}</td><td>{r['metal_area_in2']:.4f}</td><td>{r['weight_lb_ft']:.3f}</td>"
        f"<td>{r['weight_kg_m']:.3f}</td><td>{r['internal_volume_bbl_per_ft']:.5f}</td></tr>"
        for r in data["wall_sweep"])
    api_rows = "".join(
        f"<tr><td>{esc(r['name'])}</td><td>{esc(r['designation'])}</td><td>{r['smys_mpa']:.0f}</td>"
        f"<td>{_num(r['smts_psl1_mpa'], '.0f')}</td><td>{_num(r['smts_psl2_mpa'], '.0f')}</td></tr>"
        for r in data["api_5l"])
    count_rows = "".join(f"<tr><td>{esc(k)}</td><td>{v}</td></tr>" for k, v in data["grade_counts"].items())
    # Figure: plain-end weight against wall for NPS 10, all named schedules.
    pts = sorted({(r["wt_in"], r["weight_lb_ft"]) for r in data["wall_sweep"]})
    t_max, w_max = 1.2, 120.0

    def xy(t, wt):
        return 70 + 560 * t / t_max, 170 - 140 * wt / w_max
    poly = " ".join(f"{xy(t, v)[0]:.1f},{xy(t, v)[1]:.1f}" for t, v in pts)
    dots = "".join(f'<circle cx="{xy(t, v)[0]:.1f}" cy="{xy(t, v)[1]:.1f}" r="4" fill="var(--brand)"/>'
                   for t, v in pts)
    figure = (f'<svg viewBox="0 0 720 215" role="img" aria-label="Plain-end weight against wall, NPS 10">'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<line x1="70" y1="30" x2="70" y2="170" stroke="currentColor"/>'
              f'<polyline points="{poly}" fill="none" stroke="var(--brand)" stroke-width="2"/>{dots}'
              f'<text x="60" y="190">0</text><text x="600" y="190">1.200 in</text>'
              f'<text x="280" y="208">wall thickness t [in]</text>'
              f'<text x="5" y="34">120 lb/ft</text><text x="20" y="174">0</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Materials module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Materials module report</h1>
<p>Steel grade strengths and API 5L line-pipe products: grade matrix and line-pipe catalog; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For API 5L X52 line pipe, NPS 10 STD (outside diameter {w['od_in']:.3f} in, wall {w['wt_in']:.3f} in = {w['wt_mm']:.3f} mm), the public API gives an inside diameter of {w['id_in']:.3f} in, D/t = {w['d_over_t']:.3f}, a metal area of {w['metal_area_in2']:.4f} in² and a plain-end weight of {w['weight_lb_ft']:.3f} lb/ft ({w['weight_kg_m']:.3f} kg/m) at a density of 7850 kg/m³ [H, S]. The grade record gives SMYS {gr['smys_mpa']:.0f} MPa and SMTS {gr['smts_psl2_mpa']:.0f} MPa, both cited by the module to API 5L 46th edition Tables 6 and 7 [S]. The worked geometry and weight checks use relative tolerances of 1e-7 for lb/ft (rounded conversion factor) and 1e-12 for the other calculated values [T]. The comparator is hand arithmetic on the module's own tabulated dimensions and density; it is a representation check. The tabulated strengths and dimensions have not been checked here against the publisher copies.</p>
<p>Four findings are fixed (section 8). A boolean NPS or dimension was read as a number: <code>nps=True</code> returned NPS 1 (OD 1.315 in) because <code>True</code> hashes as 1.0. <code>line_pipe</code> accepted a hull, structural or stainless grade and labelled it "API 5L … line pipe". The docstring weight coefficient 10.68 differed by 0.11 % from the 10.691 that the code computes from its own density. Four findings stay open (section 8). The module stores strengths and geometry; it makes no pressure, collapse or code check.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds one reconciled record per steel grade (<code>grades.py</code>) and an API 5L line-pipe catalog that crosses ASME B36.10M sizes and walls with those grades (<code>line_pipe.py</code>) [S]. This report covers every name in the package <code>__all__</code>. Out of scope, for follow-up reports: <code>database.py</code> and <code>database_schema.py</code> (the material database loader) and <code>ffs_material_library.py</code> (fitness-for-service toughness and material data). They are not exported by the package <code>__init__</code>.</p>
<table><thead><tr><th>Standard in the registry</th><th>Grades</th></tr></thead><tbody>{count_rows}</tbody></table>
<p class="caption">Table 2. Grade records per standard, from <code>all_grades()</code>.</p>
<h2 id="s3">3. Input basis</h2>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Grade</td><td>X52 (ISO 3183 {esc(gr['designation'])})</td><td>-</td><td>[H] selection</td></tr>
<tr><td>Nominal pipe size and schedule</td><td>NPS 10, STD</td><td>-</td><td>[H] selection</td></tr>
<tr><td>Outside diameter</td><td>{w['od_in']:.3f}</td><td>in</td><td>[S] <code>NPS_OD_IN</code>, ASME B36.10M</td></tr>
<tr><td>Wall thickness</td><td>{w['wt_in']:.3f}</td><td>in</td><td>[S] <code>SCHEDULE_WT_IN</code>, ASME B36.10M</td></tr>
<tr><td>Steel density</td><td>{gr['rho_kg_m3']:.0f}</td><td>kg/m³</td><td>[S] module constant; finding F6</td></tr>
<tr><td>SMYS</td><td>{gr['smys_mpa']:.0f}</td><td>MPa</td><td>[S] {esc(gr['source'])}</td></tr>
<tr><td>SMTS, PSL2 and PSL1</td><td>{gr['smts_psl2_mpa']:.0f}; {gr['smts_psl1_mpa']:.0f}</td><td>MPa</td><td>[S] {esc(gr['source'])}; {esc(gr['source_psl1'])}</td></tr>
<tr><td>Young's modulus</td><td>{gr['E_mpa']:.0f}</td><td>MPa</td><td>[S] module constant; finding F6</td></tr>
<tr><td>Inch</td><td>25.4</td><td>mm</td><td>[N] exact</td></tr>
<tr><td>1 kg/m in lb/ft</td><td>0.671969</td><td>(lb/ft)/(kg/m)</td><td>[N] 0.3048 / 0.45359237</td></tr>
</tbody></table>
<p class="caption">Table 3. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>A grade is looked up by name, ISO L-grade, UNS number or alias; strengths are stored in MPa and converted to psi, kN/m² and Pa on request [S]. For API 5L grades, <code>smts_mpa</code> returns the PSL2 minimum by default and the PSL1 minimum with <code>psl="PSL1"</code>, and refuses a product level that is not listed [S]. A line pipe takes an outside diameter D and wall t: inside diameter d = D − 2t, metal area A = π (D² − d²) / 4 = π t (D − t), bore area π d² / 4, plain-end weight w = ρ A and bore volume per length = bore area [H]. With D and t in inches and ρ = 7850 kg/m³, w = π × 0.0254² × 7850 × 0.671969 × t (D − t) = 10.691 t (D − t) lb/ft [H].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 4. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>X52, NPS 10 STD: D = 10.750 in, t = 0.365 in. d = 10.750 − 2 × 0.365 = 10.020 in. D/t = 10.750 / 0.365 = 29.452. A = π × 0.365 × (10.750 − 0.365) = π × 3.790525 = 11.9083 in². Weight = 10.6914 × 3.790525 = 40.526 lb/ft; in SI, 11.9083 × 0.00064516 m² × 7850 = 60.310 kg/m. Bore area π × 10.020² / 4 = 78.8543 in² = 0.050874 m², so the bore holds 0.050874 m³ per metre, or 0.050874 × 6.28981 × 0.3048 = 0.097532 bbl/ft [H].</p>
<p>Strength: SMYS 360 MPa × 145.0377 = 52,213.6 psi; the legacy view <code>legacy_smys_psi_dict</code> gives 52 × 1000 = 52,000 psi from the grade number. The two differ by 0.41 %, as the module documents [S, H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_materials_module_report.py</code> repeats the arithmetic of section 5 on the committed <a href="results.json">results.json</a>, checks every wall-sweep row against A = π t (D − t) and w = ρ A, rebuilds the report byte for byte and checks the manifest digests. <code>tests/materials/test_review_findings_7119.py</code> holds the tests for F1 to F3; they failed on the unfixed code (15 failed, 2 passed). Of the 144 tests added in revision C, 72 failed on revision A. All 20 additional regression cases in revision D failed before their fixes. The existing <code>tests/materials/test_line_pipe.py</code> compares computed weights with published ASME B36.10M weights quoted in <a href="../../../domains/materials/line-pipe-validation-2026-06-28.md">the line-pipe validation note</a> [T]. No cross-solver or measured comparison applies to a catalog.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Schedule</th><th>t [in]</th><th>t [mm]</th><th>D/t</th><th>A [in²]</th><th>w [lb/ft]</th><th>w [kg/m]</th><th>Bore [bbl/ft]</th></tr></thead><tbody>{wall_rows}</tbody></table>
<p class="caption">Table 5. NPS 10 (D = 10.750 in), every schedule label the catalog lists, X52. Equal walls appear under each of their labels.</p>
<figure>{figure}<figcaption>Figure 1. Plain-end weight against wall for NPS 10, from the public API. The curve is w = 10.691 t (10.750 − t), a parabola in t [H, S].</figcaption></figure>
<table><thead><tr><th>Grade</th><th>ISO 3183</th><th>SMYS [MPa]</th><th>SMTS PSL1 [MPa]</th><th>SMTS PSL2 [MPa]</th></tr></thead><tbody>{api_rows}</tbody></table>
<p class="caption">Table 6. API 5L grade records as stored, with the module's citation of API 5L 46th edition Tables 6 and 7 [S]. A dash means the product level is not listed; <code>smts_mpa</code> raises ValueError for it.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> A boolean was read as a number. <code>od_for_nps(True)</code> returned 1.315 in, so <code>line_pipe("X52", nps=True, schedule="STD")</code> built an NPS 1 pipe, and <code>LinePipe(od_in=True, …)</code> built a 1 in pipe. Revision A refused booleans in the four NPS lookups and in the <code>LinePipe</code> dimensions, but not in the <code>LinePipe</code> <code>nps</code> field: <code>LinePipe(…, nps=True, schedule="STD")</code> was still labelled "NPS 1 STD" and <code>nps=nan</code> "NPS nan STD". Revision C applies <code>digitalmodel.common.validate</code> to dimensions and supplied sizes. Booleans, masked entries, time values, complex values and text raise TypeError. <code>None</code> raises TypeError for dimensions and lookup sizes. On <code>LinePipe</code>, <code>nps=None</code> is valid for explicit dimensions without a schedule. Before revision A, <code>math.isfinite</code> rejected text and missing dimensions without naming the field. NaN, infinities, zero and negative inputs raise ValueError. A supplied NPS must match the catalog OD. Revision D also rejects rounding onto a different catalog size and dimensions giving zero or non-finite weight or bore volume [S, T].</li>
<li><b>F2, fixed.</b> <code>line_pipe("S355", nps=10, schedule="STD")</code> returned a product labelled "API 5L S355 line pipe, NPS 10 STD". Hull, structural and stainless grades are not API 5L line pipe; <code>line_pipe</code> now raises ValueError for a grade whose standard is not API 5L. The one caller in <code>src/</code>, the field-development flowline sweep, uses grade B and is unchanged [S, T].</li>
<li><b>F3, fixed.</b> The <code>line_pipe</code> docstring and the validation note gave w = 10.68 t (D − t); the code's own density gives 10.691. The text is corrected; no computed value changes [S, T].</li>
<li><b>F4, open.</b> <code>by_standard</code> matches a substring, so <code>by_standard("")</code> returns all 40 grades and <code>by_standard("A")</code> returns the 37 API 5L, IACS and ASTM grades. An exact-name match would change the documented behaviour; it is left for a decision.</li>
<li><b>F5, open.</b> <code>PSI_PER_MPA</code> = 145.0377 against 1 / 0.006894757293168 = 145.037738 [N], a relative difference of 2.6e-7. Below display precision; recorded only.</li>
<li><b>F6, open.</b> Young's moduli (207, 206, 210, 193 and 200 GPa) and densities (7850, 8000, 7800 kg/m³) carry no clause citation in the module [S]. Callers should supply project values where these govern.</li>
<li><b>F7, open.</b> The strength tables cite API 5L 46th ed., IACS UR W11, EN 10025-2 (3.000 mm ≤ t ≤ 16.000 mm), ASTM A312 and ASTM A790 without an edition check against the publisher copies, which are licensed and not held here. The values are therefore as stored, not established in this report. The module comment on the legacy pipe-database snapshot also names "canonical PSL1 values 530 / 620" for X65 and X80; the stored values are 535 and not listed. The comment is left for the reconciliation in issue 1089.</li>
<li><b>F8, fixed.</b> Revision C checked the grade type, but direct construction could still label S355 as API 5L or a 0.500 in wall as NPS 10 STD (catalog wall 0.365 in). Both construction paths now require an API 5L grade. A supplied schedule requires an NPS and its tabulated wall [S, T].</li>
<li>NOT_EVALUATED: pressure containment, collapse, propagation buckling, wall tolerance, corrosion allowance, temperature derating, toughness and weldability, and any code acceptance check; the database and FFS library files.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F4 needs a decision on intended behaviour. F6 and F7 should be closed by a source record per constant and per table, checked against a held copy. Follow-up reports are recommended for the material database loader and the FFS material library.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Worked-example selection and the derivations in sections 4 and 5.</li>
<li>[N] <a href="https://www.nist.gov/pml/special-publication-811/nist-guide-si-appendix-b-conversion-factors">NIST SP 811, Appendix B</a>: 1 in = 0.0254 m, 1 ft = 0.3048 m, 1 lb = 0.45359237 kg (exact); 1 psi = 6.894757 kPa.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Materials module report

The [module report](index.html) reviews `src/digitalmodel/materials` (the
grade matrix and the API 5L line-pipe catalog), works X52 NPS 10 STD by hand
and sweeps the NPS 10 schedules listed in the catalog. It records four fixed
findings on input validation, grade selection, the weight coefficient and
product labels, and four open findings. It stores strengths and geometry only,
not code capacity.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_materials_module_report.py --output-dir docs/reports/modules/materials
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_materials_module_report.py` checks the hand calculation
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
