# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the hull_wastage_screen module report: core thickness screen and pitting (#7120)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/hull_wastage_screen"
OUT = "docs/reports/modules/hull_wastage_screen"
CORE = "screen.py"
PITTING = "pitting.py"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the core thickness screen of hull_wastage_screen "
        "(screen.py local screen and decision): code review, CSR BC&OT and UR Z7 "
        "thickness screens worked by hand and a measured-thickness sweep. The review "
        "found no defect that changes a status; four open findings are recorded."
    ),
}, {
    "revision": "B", "date": "2026-12-25",
    "change": (
        "Adds pitting.py: four 20-cell grids worked by hand (5 % scattered, 10 % at the "
        "selected limit with adjacent and diagonal cells, and a deep pit to renewal) and "
        "the missing-grid path. Corrects finding F1: revision A said the pitting check "
        "returns NOT_EVALUATED for a reading above as-built; it returns ACCEPT, and only "
        "the buckling check refuses such a reading."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in ("__init__.py", CORE, PITTING, "buckling.py")] + [
    "src/digitalmodel/common/limits.py",
    "src/digitalmodel/asset_integrity/assessment/pitting.py",
    "scripts/reports/build_hull_wastage_screen_module_report.py",
    "tests/reporting/test_hull_wastage_screen_module_report.py",
    "tests/asset_integrity/hull_wastage_screen/test_screen.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "CSR_SOURCE": ("-", "Citation text: IACS CSR BC&OT, 01 July 2025, Pt 1 Ch 13 Sec 2 [2.1, 2.2]."),
    "Z7_SOURCE": ("-", "Citation text: IACS UR Z7 Rev.21 (2014), 1.2.8."),
    "number": ("Mapping; key; positive flag.", "Finite real value; ValueError for booleans, text, NaN or a negative (or zero, if positive)."),
    "source": ("Mapping.", "Non-blank source text naming the selected limits; ValueError otherwise."),
    "fraction": ("Mapping; key.", "Value in (0, 1]."),
    "not_evaluated": ("Reason text.", "NOT_EVALUATED record with its reason."),
    "csr_deviations": ("Limits; section block.", "Notes where a selected value differs from the CSR constant (0.5 mm reserve, 0.9 modulus, 0.5 neutral-axis corrosion)."),
    "age_applicability": ("Section block (age [yr], special survey flag).", "Age-threshold status; applicable only above 10 years at a special survey."),
    "thickness_status": ("Lower bound; renewal; monitor boundary [mm].", "RENEW below renewal, MONITOR below the boundary, otherwise ACCEPT; equality judged to 1e-9 relative."),
    "governing_status": ("Statuses.", "First of RENEW, NOT_EVALUATED, MONITOR, ACCEPT present."),
    "decimal": ("Number.", "Decimal of its text form, so 9.0 - 0.5 is exactly 8.5."),
    "lower_bound_mm": ("Measured; uncertainty [mm].", "max(0, measured - uncertainty) [mm]."),
    "local_screen": ("Element; rule family; limits.", "Renewal, monitor boundary, lower bound, margins [mm] and status."),
    "global_screen": ("Section block; elements; local rows; family.", "Hull-girder modulus and neutral-axis area check, CSR family only."),
    "assess": ("Input mapping (rule family, limits, elements, optional global, buckling, pitting).", "Governing status, verdict, decision and every check."),
}
PITTING_INVENTORY = {
    "pitting_screen": ("Pitting block (source, pit threshold fraction, scattered limit fraction, grids [mm] keyed by element ID); local rows.",
                       "Per-grid pit count, pitted cells, intensity [%], class, grid minimum and its lower bound [mm], status; overall status with missing grids NOT_EVALUATED."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a vessel or survey.
INPUTS = {
    "csr": {"as_built_mm": 12.0, "corrosion_mm": 3.0, "voluntary_mm": 1.0,
            "measured_mm": 9.0, "uncertainty_mm": 0.2, "reserve_mm": 0.5},
    "z7": {"as_built_mm": 10.0, "renewal_mm": 7.0, "measured_mm": 7.6,
           "uncertainty_mm": 0.1, "substantial_fraction": 0.75},
    "sweep_measured_mm": [7.0, 7.5, 7.75, 8.0, 8.25, 8.5, 8.75, 9.0],
    # Revision B: one CSR element (renewal 8 mm, boundary 8.5 mm) and 4 x 5 grids.
    "pitting": {"representative_mm": 10.0, "rows": 4, "columns": 5,
                "pit_threshold_fraction": 0.9, "scattered_limit_fraction": 0.1,
                # case: [(row, column, reading mm), ...] on a 10.000 mm background
                "cells": {"scattered": [[1, 1, 8.9], [2, 3, 9.0]],
                          "adjacent_at_limit": [[1, 1, 8.9], [1, 2, 8.9]],
                          "diagonal_at_limit": [[0, 0, 8.9], [1, 1, 8.9]],
                          "deep_pit": [[1, 1, 7.9]]},
                "over_nominal_mm": 14.0},
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")



def csr_case(measured):
    c = INPUTS["csr"]
    return {"rule_family": "csr", "limits": {"reserve_mm": c["reserve_mm"], "source": "[H] synthetic"},
            "elements": [{"id": "plate", "as_built_mm": c["as_built_mm"], "corrosion_mm": c["corrosion_mm"],
                          "voluntary_mm": c["voluntary_mm"], "measured_mm": measured,
                          "uncertainty_mm": c["uncertainty_mm"]}]}


def z7_case(measured):
    z = INPUTS["z7"]
    return {"rule_family": "percentage",
            "limits": {"substantial_fraction": z["substantial_fraction"], "source": "[H] synthetic"},
            "elements": [{"id": "plate", "as_built_mm": z["as_built_mm"], "renewal_mm": z["renewal_mm"],
                          "measured_mm": measured, "uncertainty_mm": z["uncertainty_mm"]}]}


def pitting_grid(cells):
    q = INPUTS["pitting"]
    grid = [[q["representative_mm"]] * q["columns"] for _ in range(q["rows"])]
    for row, column, reading in cells:
        grid[row][column] = reading
    return grid


def pitting_case(grids, measured=None, extra=()):
    q = INPUTS["pitting"]
    case = csr_case(q["representative_mm"] if measured is None else measured)
    for name in extra:
        case["elements"].append({**case["elements"][0], "id": name})
    case["pitting"] = {"source": "[H] synthetic selected fractions",
                       "pit_threshold_fraction": q["pit_threshold_fraction"],
                       "scattered_limit_fraction": q["scattered_limit_fraction"],
                       "grids_mm": grids}
    return case


def calculate_pitting():
    """Call assess() with a pitting block for each hand-worked grid."""
    from digitalmodel.hull_wastage_screen.screen import assess

    q = INPUTS["pitting"]
    cases = {name: assess(pitting_case({"plate": pitting_grid(cells)}))["checks"]["pitting"]["fields"]["plate"]
             for name, cells in q["cells"].items()}
    missing = assess(pitting_case({"plate": pitting_grid(q["cells"]["scattered"])},
                                  extra=("q",)))["checks"]["pitting"]
    high = q["over_nominal_mm"]
    over = pitting_case({"plate": [[high] * 2] * 2}, measured=high)
    over["buckling"] = {"source": "[H] synthetic", "element_id": "plate", "length_mm": 2400.0,
                        "width_mm": 800.0, "sigma_x_mpa": 100.0, "sigma_y_mpa": 0.0,
                        "tau_mpa": 0.0, "gamma_m": 1.15,
                        "material": {"yield_strength": 235.0, "ultimate_strength": 400.0,
                                     "youngs_modulus": 206000.0, "density": 7850.0,
                                     "poissons_ratio": 0.3}}
    result = assess(over)
    return {"cases": cases,
            "missing_grid": {"status": missing["status"], "missing_grids": missing["missing_grids"]},
            "over_nominal": {"local": result["elements"][0]["status"],
                             "buckling": result["checks"]["buckling"]["status"],
                             "pitting": result["checks"]["pitting"]["status"]}}


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.hull_wastage_screen.screen import assess

    i = INPUTS
    csr = assess(csr_case(i["csr"]["measured_mm"]))
    z7 = assess(z7_case(i["z7"]["measured_mm"]))
    keep = ("status", "governing", "verdict", "decision")
    return {
        "inputs": i,
        "worked": {
            "csr_element": csr["elements"][0], "csr_decision": {k: csr[k] for k in keep},
            "z7_element": z7["elements"][0], "z7_decision": {k: z7[k] for k in keep},
            "missing_checks": {k: csr["checks"][k]["status"] for k in ("global", "buckling", "pitting")},
        },
        "sweep": [{"measured_mm": m,
                   "csr_status": assess(csr_case(m))["elements"][0]["status"],
                   "z7_status": assess(z7_case(m))["elements"][0]["status"]}
                  for m in i["sweep_measured_mm"]],
        "pitting": calculate_pitting(),
    }


def public_names(module=CORE):
    """Module-level public names defined in a package module, in file order."""
    tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
            found = [node.name]
        elif isinstance(node, ast.Assign):
            found = [t.id for t in node.targets if isinstance(t, ast.Name)]
        else:
            found = []
        names += [n for n in found if not n.startswith("_")]
    return names


def inventory_rows(module=CORE, inventory=INVENTORY):
    """Bind the inventory to the public names the module defines."""
    names = public_names(module)
    if set(names) != set(inventory):
        raise ValueError(f"Public API inventory has drifted from {module}")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(inventory[n][0])}</td>"
        f"<td>{html.escape(inventory[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w = data["inputs"], data["worked"]
    c, z = i["csr"], i["z7"]
    ce, ze = w["csr_element"], w["z7_element"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)

    def element_row(name, e):
        return (f"<tr><td>{name}</td><td>{e['as_built_mm']:.3f}</td><td>{e['measured_mm']:.3f}</td>"
                f"<td>{e['lower_bound_mm']:.3f}</td><td>{e['renewal_mm']:.3f}</td>"
                f"<td>{e['monitor_boundary_mm']:.3f}</td><td>{e['allowable_margin_mm']:.3f}</td>"
                f"<td>{e['renewal_margin_mm']:.3f}</td><td>{esc(e['status'])}</td></tr>")
    sweep_rows = "".join(
        f"<tr><td>{p['measured_mm']:.3f}</td><td>{esc(p['csr_status'])}</td><td>{esc(p['z7_status'])}</td></tr>"
        for p in data["sweep"])
    missing = ", ".join(f"{k} {v}" for k, v in w["missing_checks"].items())
    cd, zd = w["csr_decision"], w["z7_decision"]
    q, pc = i["pitting"], data["pitting"]
    pf = pc["cases"]
    labels = {"scattered": "1 cell at 8.900 mm, 1 cell at 9.000 mm",
              "adjacent_at_limit": "2 side-by-side cells at 8.900 mm",
              "diagonal_at_limit": "2 corner-touching cells at 8.900 mm",
              "deep_pit": "1 cell at 7.900 mm"}
    pit_rows = "".join(
        f"<tr><td>{esc(labels[n])}</td><td>{f['pit_count']}</td><td>{f['pitted_cells']} of {f['total_cells']}</td>"
        f"<td>{f['intensity_percent']:.1f}</td><td>{esc(f['intensity_class'])}</td><td>{f['minimum_mm']:.3f}</td>"
        f"<td>{f['lower_bound_mm']:.3f}</td><td>{esc(f['status'])}</td></tr>" for n, f in pf.items())
    on = pc["over_nominal"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Hull wastage screen module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Hull wastage screen module report</h1>
<p>Plate thickness screen against IACS CSR BC&amp;OT renewal criteria and the IACS UR Z7 percentage alternative, the governing decision and the pitting-intensity screen; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic 12.000 mm plate with a 3.000 mm corrosion addition and a 1.000 mm voluntary addition, the CSR BC&amp;OT renewal thickness is {ce['renewal_mm']:.3f} mm and the substantial-corrosion boundary {ce['monitor_boundary_mm']:.3f} mm; a 9.000 mm reading with 0.200 mm uncertainty gives a lower bound of {ce['lower_bound_mm']:.3f} mm, status {esc(ce['status'])}, {ce['renewal_margin_mm']:.3f} mm above renewal [H, S]. For a 10.000 mm plate with a 7.000 mm renewal thickness, the UR Z7 75 % boundary is {ze['monitor_boundary_mm']:.3f} mm; a 7.600 mm reading with 0.100 mm uncertainty gives {ze['lower_bound_mm']:.3f} mm, status {esc(ze['status'])} [H, S]. Each value equals the hand arithmetic of section 5. With elements only, the overall status is {esc(cd['status'])} ({missing}); a thickness pass alone does not clear the structure.</p>
<p>Revision B adds the pitting-intensity screen of <code>pitting.py</code>. On a 20-cell grid with a 10.000 mm representative reading and a selected pit threshold of 0.9, a cell is a pit below {pf['scattered']['threshold_mm']:.3f} mm. One pit cell gives {pf['scattered']['intensity_percent']:.1f} % intensity, class {esc(pf['scattered']['intensity_class'])}, status {esc(pf['scattered']['status'])}. Two pit cells reach the selected 10 % limit, and the status becomes {esc(pf['adjacent_at_limit']['status'])} whether the cells form one pit or two. A 7.900 mm pit gives a lower bound of {pf['deep_pit']['lower_bound_mm']:.3f} mm, below the 8.000 mm renewal thickness, so {esc(pf['deep_pit']['status'])} [H, S]. Each value equals the hand count of section 5.</p>
<p>The code review found no defect that changes a status. Four open findings are in section 8; revision B corrects the statement in F1 about the pitting check. The CSR and UR Z7 clause references are as the module states them; the 0.5 mm reserve and the 75 % fraction are inputs the caller selects, or opt-in defaults, and are not verified here against the publisher copies.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> screens hull-structure wastage from representative thickness readings: a local thickness screen, a hull-girder modulus and neutral-axis area check, plate and stiffened-panel buckling, a pitting-intensity screen, a CSV reader and an offline HTML workflow [S]. This report covers the core, <code>screen.py</code>: the local thickness screen, the opt-in defaults and the governing decision. Revision B adds <code>pitting.py</code>. The global check is shown on its NOT_EVALUATED path only. <code>buckling.py</code>, <code>tm_csv.py</code>, <code>workflow.py</code> and the worked global check are listed on issue #7120 as follow-up reports.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. No value is added by this report.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>CSR plate: as-built; corrosion addition; voluntary addition</td><td>{c['as_built_mm']:.3f}; {c['corrosion_mm']:.3f}; {c['voluntary_mm']:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>CSR reading; uncertainty</td><td>{c['measured_mm']:.3f}; {c['uncertainty_mm']:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>CSR substantial-corrosion reserve</td><td>{c['reserve_mm']:.3f}</td><td>mm</td><td>[S] CSR BC&amp;OT Pt 1 Ch 13 Sec 2, Symbols, as the module states; selected input</td></tr>
<tr><td>UR Z7 plate: as-built; renewal thickness</td><td>{z['as_built_mm']:.3f}; {z['renewal_mm']:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>UR Z7 reading; uncertainty</td><td>{z['measured_mm']:.3f}; {z['uncertainty_mm']:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>UR Z7 substantial-corrosion fraction of the allowable margin</td><td>{z['substantial_fraction']:.2f}</td><td>-</td><td>[S] IACS UR Z7 Rev.21 (2014) 1.2.8, as the module states; selected input</td></tr>
<tr><td>Pitting: representative reading; background cell reading</td><td>{q['representative_mm']:.3f}; {q['representative_mm']:.3f}</td><td>mm</td><td>[H]; the CSR plate above, renewal 8.000 mm, boundary 8.500 mm, u = 0.200 mm</td></tr>
<tr><td>Pitting grid: rows &times; columns of equal-area cells</td><td>{q['rows']} &times; {q['columns']}</td><td>-</td><td>[H]</td></tr>
<tr><td>Pit threshold fraction of the representative reading; scattered-pitting limit fraction</td><td>{q['pit_threshold_fraction']:.2f}; {q['scattered_limit_fraction']:.2f}</td><td>-</td><td>[H] selected inputs; the module asks the caller for both and holds no default. Neither is a value taken from IACS Rec. 84 or UR Z10.4</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Lower bound t<sub>lb</sub> = max(0, t<sub>m</sub> - u). CSR (Pt 1 Ch 13 Sec 2 [2.1.1, 2.1.3]): t<sub>ren</sub> = t<sub>as-built</sub> - t<sub>c</sub> - t<sub>vol</sub>; boundary t<sub>ren</sub> + reserve. UR Z7 1.2.8: boundary t<sub>as-built</sub> - f (t<sub>as-built</sub> - t<sub>ren</sub>). Status RENEW if t<sub>lb</sub> &lt; t<sub>ren</sub>, MONITOR if t<sub>lb</sub> &lt; boundary, otherwise ACCEPT; equality is judged to 1e-9 relative and passes. Subtractions use decimal arithmetic so that a decimal boundary is kept exactly. The overall status is the first of RENEW, NOT_EVALUATED, MONITOR, ACCEPT across the elements and the global, buckling and pitting checks; a missing check is NOT_EVALUATED [S].</p>
<p><b>Pitting (revision B).</b> For each grid the cutoff is t<sub>rep</sub> &times; f<sub>pit</sub> in decimal arithmetic, where t<sub>rep</sub> is the element's representative reading, not its as-built thickness, so uniform general corrosion does not turn every cell into a pit. A cell is a pit candidate below the cutoff; a reading equal to the cutoff is not a pit. Pit candidates that share a side form one pit (4-connectivity); cells that touch only at a corner are two pits. Intensity is pitted cells over valid cells, so it assumes equal-area cells. The class is NONE at 0 %, SCATTERED below the limit and AT_OR_ABOVE_LIMIT at or above it. The grid minimum less the element's uncertainty is screened against the general renewal thickness and boundary, without local pit credit. At or above the limit, any status other than RENEW becomes NOT_EVALUATED, for survey review. An element without a grid makes the pitting check NOT_EVALUATED [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}{inventory_rows(PITTING, PITTING_INVENTORY)}</tbody></table>
<p class="caption">Table 3. Public names of <code>screen.py</code>, then <code>pitting.py</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p><b>CSR.</b> t<sub>ren</sub> = 12.000 - 3.000 - 1.000 = 8.000 mm; boundary 8.000 + 0.500 = 8.500 mm; t<sub>lb</sub> = 9.000 - 0.200 = 8.800 mm, at or above 8.500 mm, so ACCEPT. Allowable margin 12.000 - 8.000 = 4.000 mm; renewal margin 8.800 - 8.000 = 0.800 mm [H].</p>
<p><b>UR Z7.</b> Allowable margin 10.000 - 7.000 = 3.000 mm; boundary 10.000 - 0.75 &times; 3.000 = 7.750 mm; t<sub>lb</sub> = 7.600 - 0.100 = 7.500 mm, below 7.750 mm and at or above 7.000 mm, so MONITOR. Renewal margin 0.500 mm [H].</p>
<table><thead><tr><th>Case</th><th>As-built [mm]</th><th>Measured [mm]</th><th>Lower bound [mm]</th><th>Renewal [mm]</th><th>Boundary [mm]</th><th>Allowable margin [mm]</th><th>Renewal margin [mm]</th><th>Status</th></tr></thead><tbody>{element_row("CSR", ce)}{element_row("UR Z7", ze)}</tbody></table>
<p class="caption">Table 4. Local screen rows from the public API.</p>
<p><b>Decision.</b> CSR case: status {esc(cd['status'])}, governing {esc(", ".join(cd['governing']))}, decision {esc(cd['decision']['verdict'])}. UR Z7 case: status {esc(zd['status'])}, governing {esc(", ".join(zd['governing']))}, decision {esc(zd['decision']['verdict'])}. The missing global, buckling and pitting checks outrank the element result unless an element is RENEW [S].</p>
<p><b>Pitting.</b> Cutoff 10.000 &times; 0.9 = 9.000 mm. One 8.900 mm cell: 1 of 20 cells = 5.0 %, below 10 %, so SCATTERED; the 9.000 mm cell equals the cutoff and is not a pit. Lower bound 8.900 - 0.200 = 8.700 mm, at or above 8.500 mm, so ACCEPT. Two 8.900 mm cells: 2 of 20 = 10.0 %, at the limit, so the ACCEPT from the thickness becomes NOT_EVALUATED; side-by-side cells count as 1 pit and corner-touching cells as 2, with the same intensity. One 7.900 mm cell: 5.0 %, lower bound 7.700 mm, below 8.000 mm, so RENEW [H].</p>
<table><thead><tr><th>Grid on a 10.000 mm background</th><th>Pits</th><th>Pitted cells</th><th>Intensity [%]</th><th>Class</th><th>Grid minimum [mm]</th><th>Lower bound [mm]</th><th>Status</th></tr></thead><tbody>{pit_rows}</tbody></table>
<p class="caption">Table 5. Pitting fields from the public API, cutoff {pf['scattered']['threshold_mm']:.3f} mm, limit 10 %.</p>
<p>With a second measured element and no grid for it, the pitting check is {esc(pc['missing_grid']['status'])} and lists the element as missing [S].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/asset_integrity/hull_wastage_screen/</code> holds the module tests; <code>test_screen.py</code> asserts the CSR boundaries at 9.000, 8.500, 8.490, 8.000 and 7.990 mm by hand. <code>tests/reporting/test_hull_wastage_screen_module_report.py</code> repeats the hand oracle of section 5 (thickness and pitting) and the sweep on the committed <a href="results.json">results.json</a>, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is hand arithmetic on selected limits; no survey record or class-society calculation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Measured [mm]</th><th>CSR status (renewal 8.000 mm, boundary 8.500 mm, u = 0.200 mm)</th><th>UR Z7 status (renewal 7.000 mm, boundary 7.750 mm, u = 0.100 mm)</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 6. Element status against the measured reading. The CSR status changes at readings of 8.200 mm (lower bound 8.000 mm) and 8.700 mm (8.500 mm); the UR Z7 status at 7.100 mm and 7.850 mm.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, open.</b> <code>local_screen</code> accepts a reading above the as-built thickness (14.000 mm on 12.000 mm gives ACCEPT and a diminution of -2.000 mm), while the buckling check returns NOT_EVALUATED for such a reading. Revision A also named the pitting check here; it does not refuse the reading: a 14.000 mm reading on the 12.000 mm plate gives local {esc(on['local'])}, buckling {esc(on['buckling'])} and pitting {esc(on['pitting'])}. A reading above nominal can be rolling tolerance or a gauging error; a flag in the element row is recommended rather than a refusal [S].</li>
<li><b>F2, open.</b> With corrosion and voluntary additions both zero, the CSR renewal thickness equals the as-built thickness and an as-built reading screens MONITOR. The input is accepted without a flag [S].</li>
<li><b>F3, open.</b> The percentage family takes a caller-supplied renewal thickness per element; the module does not derive it from a rule table, and the global check returns NOT_EVALUATED for that family [S].</li>
<li><b>F4, open.</b> The CSR and UR Z7 clause references, the 0.5 mm reserve and the 75 % fraction are as the module states them; they are not checked here against the publisher copies [S].</li>
<li><b>Pitting limits.</b> The pit threshold and the scattered-pitting limit are caller inputs. The module cites IACS Rec. 84 Rev.1 and UR Z10.4 Rev.18 1.2.16, Fig. 1 and 8.2.1 as the reference; the fractions used here are synthetic and are not checked against the publisher copies. Intensity by cell count is valid only for equal-area cells; grid pitch and pit depth do not enter the class [S].</li>
<li>NOT_EVALUATED: class acceptance, survey applicability, selection of representative readings, zone membership, local pitting and grooving relaxations, and any strength check beyond the supplied section and load cases.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F1 and F2 are recommended to become warnings in the element row. F4 needs the publisher copies. The follow-up reports listed on #7120 should cover the global, buckling, CSV and workflow modules, each with its own worked example.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source and its stated bases: IACS CSR BC&amp;OT, 01 July 2025, Pt 1 Ch 13 Sec 2 [2.1, 2.2]; IACS UR Z7 Rev.21 (2014) 1.2.8; IACS Rec. 84 Rev.1 and UR Z10.4 Rev.18 1.2.16, Fig. 1 and 8.2.1 (pitting); digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Hull wastage screen module report

The [module report](index.html) reviews the core of `{PACKAGE}`
(`screen.py`): the CSR BC&OT and IACS UR Z7 local thickness screens worked by
hand, the governing decision and a measured-thickness sweep. Revision B adds the
pitting-intensity screen (`pitting.py`) worked by hand on four 20-cell grids.
It records four open findings and no status-changing defect.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_hull_wastage_screen_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_hull_wastage_screen_module_report.py` checks the hand
calculations against `results.json`, a byte-identical rebuild and the manifest.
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
