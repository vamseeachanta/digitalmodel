# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the BEMRosetta module report by calling the public module functions.

Run from the repository root with source imports available, for example:

    PYTHONPATH=src python scripts/reports/build_bemrosetta_module_report.py \
        --scratch <external-scratch> --output-dir docs/reports/modules/bemrosetta

Every number in the report is computed here from synthetic inputs defined in
this file, or is a hand-calculation stated next to it. No solver output, licensed
publication or measured data is used. Issue #3315.
"""
import argparse
import hashlib
import html
import json
import math
import re
from pathlib import Path
from types import SimpleNamespace

import numpy as np

ROOT = Path(__file__).resolve().parents[2]
DESTINATION = ROOT / "docs/reports/modules/bemrosetta"
PACKAGE = "src/digitalmodel/hydrodynamics/bemrosetta"
REBUILD = ("PYTHONPATH=src python scripts/reports/build_bemrosetta_module_report.py "
           "--scratch <external-scratch> --output-dir docs/reports/modules/bemrosetta")
CHANGES = [
    {"revision": "A", "date": "2026-12-19", "change":
     "First issue. The module inventory, code-review findings, four worked "
     "examples and their limits are presented for initial review (issue #3315)."},
    {"revision": "B", "date": "2026-12-19", "change":
     "The mesh check reports a mesh with inconsistent, inward or opposed normals, "
     "zero-area panels, non-finite vertices or no panels as invalid (issue #4979, "
     "AQ-09). The normal check uses the panel winding and the enclosed volume."},
    {"revision": "C", "date": "2026-12-19", "change":
     "The GDF reader stores the mirrored axes as the symmetry label (x, y or xy) "
     "and refuses malformed vertex lines and panel-count mismatches (issue #4979, "
     "AQ-20). Section 5.3 and the findings give the corrected labels."},
    {"revision": "D", "date": "2026-12-27", "change":
     "Use half or quarter wetted surfaces for GDF symmetry examples, read packed coordinates and invalidate failed open-surface orientation checks."},
    {"revision": "E", "date": "2026-12-28", "change":
     "Read each panel separately and ignore comments after its last coordinate."},
]
SOURCES = {
    "A": (f"{PACKAGE}/validators/causality_checker.py",
          "Kramers-Kronig indicator, its tail treatment and the documented "
          "accuracy statements (Ogilvie 1964 relation as cited in that file)."),
    "B": (f"{PACKAGE}/mesh/gdf_handler.py",
          "GDF reader and writer, including the ISX/ISY symmetry mapping."),
    "C": (f"{PACKAGE}/models/mesh_models.py",
          "Panel normals, areas and centres; quadrilaterals are split on the "
          "first-to-third vertex diagonal."),
    "D": (f"{PACKAGE}/mesh/mesh_handler.py",
          "Mesh quality report: degenerate panels, duplicate vertices, aspect "
          "ratio, normal orientation, validity and the 0-100 score."),
    "E": (f"{PACKAGE}/validators/coefficient_validator.py",
          "Added-mass and damping checks: symmetry, diagonal sign with a "
          "per-block tolerance, and non-finite values."),
    "F": ("src/digitalmodel/hydrodynamics/diffraction/mesh_orientation.py",
          "Repository convention for GDF flags: ISX mirrors about x = 0 and "
          "ISY about y = 0 (comment at the ISX/ISY record parser)."),
    "G": ("tests/hydrodynamics/diffraction/test_mesh_preflight.py",
          "Repository citation of WAMIT User Manual v7.4, section 6.1, for "
          "ISX/ISY as x = 0 and y = 0 cut flags (manual text not reproduced)."),
    "H": ("scripts/reports/build_bemrosetta_module_report.py",
          "This builder: synthetic inputs and hand calculations."),
    "I": ("tests/reporting/test_bemrosetta_module_report.py",
          "Rebuild test and independent value checks of every reported number."),
}

# --- Worked example 1: a causal added-mass/damping pair ----------------------
# Retardation function K(t) = exp(-a t) (cos b t + c sin b t), the pair quoted
# in the causality_checker module docstring [A]. With L(s) = 1 / (a - i s), the
# closed forms below follow from the integral of exp(-a t) exp(i s t) over
# t >= 0 and product-to-sum identities.
KK_PAIR = {"a_per_s": 0.3, "b_rad_s": 0.6, "c": 0.5}
KK_GRIDS = [{"w_min": 0.05, "w_max": 5.0, "n": 100, "docstring_value": 0.007},
            {"w_min": 0.3, "w_max": 1.5, "n": 13, "docstring_value": 0.15}]
KK_TOLERANCE = 0.10  # CausalityChecker default [A]


def causal_pair(w):
    """Return A(w) - A(inf) and B(w) for the K(t) above (A(inf) = 0 here)."""
    a, b, c = KK_PAIR["a_per_s"], KK_PAIR["b_rad_s"], KK_PAIR["c"]
    w = np.asarray(w, dtype=float)

    def lap(s):
        return 1.0 / (a - 1j * s)

    damping = (0.5 * (lap(b + w).real + lap(b - w).real)
               + 0.5 * c * (lap(b + w).imag + lap(b - w).imag))
    k_sin = (0.5 * (lap(w + b).imag + lap(w - b).imag)
             + 0.5 * c * (lap(b - w).real - lap(b + w).real))
    return -k_sin / w, damping


# --- Worked example 2: open box wetted surface --------------------------------
BOX = {"length_m": 4.0, "beam_m": 2.0, "draft_m": 1.0}


def box_faces(inward_sides=False, *, mirror_x=False, mirror_y=False):
    """Bottom and four sides of a box below z = 0; normals out of the body."""
    x0, x1 = -BOX["length_m"] / 2, BOX["length_m"] / 2
    y0, y1 = -BOX["beam_m"] / 2, BOX["beam_m"] / 2
    if mirror_x:
        x0 = 0.0
    if mirror_y:
        y0 = 0.0
    t = -BOX["draft_m"]
    bottom = [(x0, y0, t), (x0, y1, t), (x1, y1, t), (x1, y0, t)]
    sides = [[(x0, y0, 0), (x0, y0, t), (x1, y0, t), (x1, y0, 0)],
             [(x0, y1, 0), (x1, y1, 0), (x1, y1, t), (x0, y1, t)],
             [(x0, y0, 0), (x0, y1, 0), (x0, y1, t), (x0, y0, t)],
             [(x1, y0, 0), (x1, y0, t), (x1, y1, t), (x1, y1, 0)]]
    # Symmetry cuts expose no additional wetted panels.
    if mirror_x:
        del sides[2]
    if mirror_y:
        del sides[0]
    if inward_sides:
        sides = [face[::-1] for face in sides]
    return [bottom] + sides


def gdf_text(faces, flags="0 0"):
    lines = ["synthetic open box", "1.0 9.80665", flags, str(len(faces))]
    lines += [f"{x:.6f} {y:.6f} {z:.6f}" for face in faces for x, y, z in face]
    return "\n".join(lines) + "\n"


# --- Worked example 3: coefficient validator diagonal tolerance ---------------
VALIDATOR_DIAGONAL = [2.0e6, 1.0e6, None, 1.0e9, 2.0e9, 1.0e9]
VALIDATOR_HEAVE_CASES = [-1.5e4, -2.5e4]
VALIDATOR_TOLERANCE = 0.01  # CoefficientValidator default [E]


def coefficient_results(added_mass, damping):
    """Duck-typed DiffractionResults with one frequency and no RAOs."""
    def coefficient_set(matrix):
        return SimpleNamespace(matrices=[SimpleNamespace(frequency=0.5, matrix=matrix)])
    return SimpleNamespace(added_mass=coefficient_set(added_mass),
                           damping=coefficient_set(damping), raos=None)


def sig(value, digits=12):
    """Store floats at 12 significant digits so bytes do not depend on CPU roundoff."""
    value = float(value)
    if not math.isfinite(value):
        raise ValueError("Report output has a non-finite value")
    return float(f"{value:.{digits}g}")


def calculate(scratch):
    from digitalmodel.hydrodynamics.bemrosetta import CoefficientValidator, GDFHandler
    from digitalmodel.hydrodynamics.bemrosetta.validators.causality_checker import (
        kramers_kronig_error,
    )

    scratch = Path(scratch).resolve()
    if scratch == ROOT or ROOT in scratch.parents:
        raise ValueError("Calculation scratch must be outside the checkout")
    scratch.mkdir(parents=True, exist_ok=True)

    kk_rows = []
    for grid in KK_GRIDS:
        w = np.linspace(grid["w_min"], grid["w_max"], grid["n"])
        added, damping = causal_pair(w)
        error = kramers_kronig_error(w, added, damping)
        kk_rows.append({**grid, "indicator": sig(error),
                        "exceeds_tolerance": bool(error > KK_TOLERANCE)})

    handler = GDFHandler()
    mesh_rows = []
    for label, inward in (("outward", False), ("inward sides", True)):
        path = scratch / f"box_{label.replace(' ', '_')}.gdf"
        path.write_text(gdf_text(box_faces(inward)), encoding="utf-8")
        mesh = handler.read(path)
        quality = handler.validate_mesh(mesh)
        out = scratch / f"box_{label.replace(' ', '_')}_rewritten.gdf"
        handler.write(mesh, out)
        mesh_rows.append({
            "winding": label, "n_panels": mesh.n_panels, "n_vertices": mesh.n_vertices,
            "total_area_m2": sig(mesh.total_area),
            "rewritten_area_m2": sig(handler.read(out).total_area),
            "aspect_ratio_max": sig(quality.aspect_ratio_max),
            "consistent_normals": bool(quality.has_consistent_normals),
            "quality_score": sig(quality.quality_score),
            "warnings": list(quality.warnings),
        })

    symmetry_rows = []
    for flags, mirrored in (("1 0", "x = 0"), ("0 1", "y = 0"), ("1 1", "x = 0 and y = 0")):
        path = scratch / f"box_flags_{flags.replace(' ', '')}.gdf"
        faces = box_faces(mirror_x=flags[0] == "1", mirror_y=flags[-1] == "1")
        path.write_text(gdf_text(faces, flags), encoding="utf-8")
        supplied = handler.read(path)
        symmetry_rows.append({"flags": flags, "mirror_planes": mirrored,
                              "supplied_area_m2": sig(supplied.total_area),
                              "reader_label": supplied.symmetry_plane})

    validator = CoefficientValidator()
    diag = [v for v in VALIDATOR_DIAGONAL if v is not None]
    threshold = VALIDATOR_TOLERANCE * max(abs(v) for v in VALIDATOR_DIAGONAL[:3] if v)
    validator_rows = []
    for heave in VALIDATOR_HEAVE_CASES:
        added = np.diag([v if v is not None else heave for v in VALIDATOR_DIAGONAL])
        report = validator.validate(coefficient_results(added, np.eye(6)))
        validator_rows.append({"heave_added_mass_kg": heave,
                               "threshold_kg": sig(threshold),
                               "errors": list(report.errors), "valid": bool(report.is_valid)})
    damping = np.eye(6)
    damping[0, 1] = damping[1, 0] = 2.0
    report = validator.validate(coefficient_results(np.diag(diag[:2] + [1.0e6] + diag[2:]),
                                                    damping))
    psd = {"damping_surge_sway_block": [[1.0, 2.0], [2.0, 1.0]],
           "min_eigenvalue": sig(np.linalg.eigvalsh(damping).min()),
           "errors": list(report.errors), "valid": bool(report.is_valid)}

    return {
        "inputs": {"kk_pair": KK_PAIR, "kk_tolerance": KK_TOLERANCE, "box": BOX,
                   "validator_diagonal": VALIDATOR_DIAGONAL,
                   "validator_tolerance": VALIDATOR_TOLERANCE},
        "kramers_kronig": kk_rows,
        "box_hand_area_m2": sig(BOX["length_m"] * BOX["beam_m"]
                                + 2 * BOX["draft_m"] * (BOX["length_m"] + BOX["beam_m"])),
        "mesh": mesh_rows,
        "gdf_symmetry": symmetry_rows,
        "validator_tolerance": validator_rows,
        "damping_definiteness": psd,
    }


def table(head, rows, caption):
    cells = "".join(f"<th>{html.escape(h)}</th>" for h in head)
    body = "".join("<tr>" + "".join(f"<td>{html.escape(str(c))}</td>" for c in row)
                   + "</tr>" for row in rows)
    return (f"<table><thead><tr>{cells}</tr></thead><tbody>{body}</tbody></table>"
            f'<p class="caption">{html.escape(caption)}</p>')


def render(data):
    kk = table(["Grid (rad/s)", "Points", "Indicator", "Docstring value", "Exceeds 0.10"],
               [[f'{r["w_min"]}-{r["w_max"]}', r["n"], f'{r["indicator"]:.4f}',
                 r["docstring_value"], "yes" if r["exceeds_tolerance"] else "no"]
                for r in data["kramers_kronig"]],
               "Table 1. Kramers-Kronig indicator on an exactly causal pair [A, H].")
    mesh = table(["Winding", "Panels", "Vertices", "Area (m2)", "Area after write (m2)",
                  "Max aspect ratio", "Normals consistent", "Score"],
                 [[r["winding"], r["n_panels"], r["n_vertices"], f'{r["total_area_m2"]:.3f}',
                   f'{r["rewritten_area_m2"]:.3f}', f'{r["aspect_ratio_max"]:.3f}',
                   "yes" if r["consistent_normals"] else "no", f'{r["quality_score"]:.1f}']
                  for r in data["mesh"]],
                 f'Table 2. Open-box GDF read, quality report and write; hand area '
                 f'{data["box_hand_area_m2"]:.3f} m2 [B-D, H].')
    sym = table(["ISX ISY", "Mirror planes per WAMIT v7.4 s6.1 [G]", "Reader label [B]", "Supplied area (m2)"],
                [[r["flags"], r["mirror_planes"], r["reader_label"], r["supplied_area_m2"]]
                 for r in data["gdf_symmetry"]],
                "Table 3. GDF symmetry flags and the label the reader stores [B, F, G].")
    val = table(["Heave added mass (kg)", "Tolerated below zero (kg)", "Result"],
                [[f'{r["heave_added_mass_kg"]:.3e}', f'{r["threshold_kg"]:.3e}',
                  "valid" if r["valid"] else "; ".join(r["errors"])]
                 for r in data["validator_tolerance"]],
                "Table 4. Diagonal-sign tolerance of the coefficient validator [E, H].")
    psd = data["damping_definiteness"]
    numbers = table(
        ["Quantity", "Value", "Source"],
        [["Causality indicator tolerance", f'{data["inputs"]["kk_tolerance"]}',
          "[A] CausalityChecker default"],
         ["Coefficient validator relative tolerance", f'{data["inputs"]["validator_tolerance"]}',
          "[E] CoefficientValidator default"],
         ["Retardation function a, b, c", ", ".join(str(v) for v in KK_PAIR.values()),
          "[A] module docstring example"],
         ["Box length, beam, draft (m)", ", ".join(f"{v:.3f}" for v in BOX.values()),
          "[H] synthetic input"],
         ["Box wetted area by hand (m2)", f'{data["box_hand_area_m2"]:.3f}',
          "[H] L B + 2 T (L + B)"],
         ["Gravity written to GDF headers (m/s2)", "9.80665 (input); 9.81 (writer)",
          "[B, H]"],
         ["Damping minimum eigenvalue, counterexample", f'{psd["min_eigenvalue"]:.3f}',
          "[H] eigenvalues of [[1, 2], [2, 1]] are 3 and -1"]],
        "Table 5. Numbers used in this report and their sources.")
    history = table(["Revision", "Date", "Change and cause"],
                    [[c["revision"], c["date"], c["change"]] for c in CHANGES],
                    "Table 6. Revision history.")
    refs = "".join(f"<li>[{key}] <code>{html.escape(path)}</code>: {html.escape(text)}</li>"
                   for key, (path, text) in SOURCES.items())
    k1, k2 = data["kramers_kronig"]
    m_out, m_in = data["mesh"]
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text()
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(),
                   flags=re.S)
    payload = json.dumps(data, sort_keys=True, allow_nan=False).replace("<", "\\u003c")
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>BEMRosetta module analysis</title><style>{brand}
{layout}
.caption{{font-size:0.9em;margin-top:0.25em}}</style></head>
<body class="hs-doc"><main class="wrap">
<header><h1>BEMRosetta module analysis</h1><p>Draft for review, revision {CHANGES[-1]["revision"]}</p>
<p>Diffraction-coefficient reading, checking and conversion in <code>digitalmodel.hydrodynamics.bemrosetta</code>.</p></header>

<h2 id="s1">1. Executive Summary</h2>
<ul>
<li>The module reads AQWA listing and QTF files and GDF, AQWA DAT and STL panel meshes, checks added mass and damping, and writes OrcaFlex vessel data. The optional BEMRosetta executable is not required for any function in this report [A-E].</li>
<li>The Kramers-Kronig causality indicator reproduces the accuracy statements in its own documentation: {k1["indicator"]:.4f} against the documented 0.007 on the 0.05-5 rad/s grid and {k2["indicator"]:.4f} against the documented 0.15 on the 0.3-1.5 rad/s grid, for an exactly causal pair. The second value exceeds the 0.10 tolerance, so an exceedance on a short grid is not evidence of non-causal data; the module reports it as a warning [A, H].</li>
<li>The open-box mesh area is {m_out["total_area_m2"]:.3f} m2 against the hand value {data["box_hand_area_m2"]:.3f} m2, and is unchanged after a GDF write and re-read [B, C, H].</li>
<li>The GDF reader stores ISX = 1 as the label <code>{data["gdf_symmetry"][0]["reader_label"]}</code> and ISY = 1 as <code>{data["gdf_symmetry"][1]["reader_label"]}</code>. The label names the mirrored axis, as <code>mesh_orientation</code> and <code>curvature_screen</code> read it [B, F, G]. Revision B recorded a different mapping as a defect (AQ-20 of issue #4979); it is corrected.</li>
<li>The coefficient validator checks diagonal signs only. A damping matrix with a negative eigenvalue ({psd["min_eigenvalue"]:.3f}) and positive diagonal passes without error [E, H].</li>
<li>Physical accuracy of parsed coefficients against an independent solver is not established; no solver output or measured data is used in this report.</li>
</ul>

<h2 id="s2">2. Introduction</h2>
<p>This report reviews the public functions of the module, states what the existing tests establish, and computes four worked examples from synthetic inputs. Scope follows issue #3315. The report does not cover the command-line interface beyond its inventory, the AQWA listing parser beyond its grid checks, or the BEMRosetta executable wrapper.</p>
<p>Public entry points: <code>AQWAParser</code>, <code>QTFParser</code>, <code>OrcaFlexConverter</code> and <code>convert_to_orcaflex</code>, <code>GDFHandler</code>, <code>DATHandler</code>, <code>STLHandler</code> and <code>convert_mesh</code>, <code>CoefficientValidator</code> and <code>validate_coefficients</code>, <code>CausalityChecker</code> and <code>check_causality</code>, and the data models <code>PanelMesh</code>, <code>QTFData</code>, <code>BEMSolverMetadata</code> and <code>ConversionResult</code>.</p>

<h2 id="s3">3. Design Data and Basis</h2>
<p>All inputs are synthetic and defined in the builder [H]. The causal pair uses the retardation function quoted in the causality checker documentation [A]. The box is 4.000 m long, 2.000 m wide and 1.000 m deep, with the top open at the waterline z = 0. The coefficient matrices are diagonal apart from the stated off-diagonal terms. These inputs exercise the software; they do not represent a vessel.</p>
{numbers}

<h2 id="s4">4. Analysis Methodology</h2>
<p>Causality [A]. For K(t) = e<sup>-at</sup>(cos bt + c sin bt), B(&omega;) = &int; K(t) cos &omega;t dt and A(&omega;) - A(&infin;) = -(1/&omega;) &int; K(t) sin &omega;t dt over t &ge; 0. Both integrals have closed forms from &int; e<sup>-at</sup> e<sup>ist</sup> dt = 1/(a - is). The module evaluates (2/&pi;) P.V. &int; B(&omega;')/(&omega;'<sup>2</sup> - &omega;<sup>2</sup>) d&omega;' on the tabulated grid with assumed tails, fits A(&infin;) as the mean offset, and divides the largest residual by the variation of A. End frequencies are excluded.</p>
<p>Mesh [B-D]. A quadrilateral area is the sum of the triangles (v0, v1, v2) and (v0, v2, v3); the normal is the unit cross product of the first two edges from v0. The normal check requires that adjacent panels traverse each shared edge in opposite directions and that the enclosed volume is positive; a mesh that fails is reported as invalid. The hand area of the open box is L B + 2 T (L + B).</p>
<p>Coefficients [E]. A diagonal entry is an error when it is below minus the tolerance times the largest absolute entry of its own 3 by 3 block: translations (surge, sway, heave) or rotations (roll, pitch, yaw). Symmetry uses <code>numpy.allclose</code> with the same relative tolerance and gives a warning.</p>

<h2 id="s5">5. Detailed Results</h2>
<h3>5.1 Causality indicator</h3>
{kk}
<h3>5.2 Open-box mesh</h3>
{mesh}
<p>Reversing the four side panels changes the normal check to inconsistent, makes the mesh invalid and lowers the score from {m_out["quality_score"]:.1f} to {m_in["quality_score"]:.1f}; area is unchanged because it uses the cross-product magnitude [C, D].</p>
<h3>5.3 GDF symmetry flags</h3>
<p>Each flag halves the supplied wetted area by retaining the positive side of its axis. The cuts add no end panels [G].</p>
{sym}
<h3>5.4 Coefficient validator</h3>
{val}
<p>The threshold is 0.01 &times; 2.000e+06 kg = 2.000e+04 kg, set by surge in the translation block; the rotational entries of 1e+09 kg m2 do not widen it. A damping matrix with surge-sway block [[1, 2], [2, 1]] has eigenvalues 3 and -1. The validator result for that matrix is: {html.escape("; ".join(psd["errors"]) or "no errors")} [E, H].</p>

<h2 id="s6">6. Key Findings</h2>
<ol>
<li>GDF symmetry label (AQ-20 in #4979, corrected). ISX = 1 is stored as <code>x</code>, ISY = 1 as <code>y</code> and both as <code>xy</code>. The earlier labels <code>xz</code> and <code>yz</code> made consumers mirror a half-body mesh about z as well. The GDF writer uses the same convention, so a GDF to GDF round trip keeps the flags.</li>
<li>GDF reader (AQ-20 in #4979, corrected). Each panel starts on a new line. Its twelve finite coordinates may span lines. The reader ignores the rest of the line after the last coordinate and rejects incomplete panels. See WAMIT 7.4 <a href="https://www.wamit.com/manualv7.4/wamit_v74manualch4.html">§4.10</a> and <a href="https://www.wamit.com/manualv7.4/wamit_v74manualch6.html">§6.1</a>.</li>
<li>Code review, coefficient validator. The check named positive definiteness tests diagonal entries only (Table 4 and section 5.4).</li>
<li>Code review, GDF writer. The writer records gravity as 9.81 m/s2 and unit length 1.0 regardless of the source file [B].</li>
<li>The causality indicator behaves as documented. Its value depends on the assumed tails and grid extent (Table 1).</li>
<li>Existing tests in <code>tests/hydrodynamics/bemrosetta/</code> cover parsing of synthetic listings, error paths, the fail-open findings of the PRO-05 audit and mesh round trips; the tests added with this report assert the numbers in Tables 1 to 4 against independent values.</li>
</ol>

<h2 id="s7">7. Limitations and Not Covered</h2>
<p>Parsed AQWA coefficients are not compared with an independent solver run; accuracy of the parser against AQWA output is not established because no licensed listing is used. The OrcaFlex export is checked for structure by existing tests, not loaded into OrcaFlex. Non-planar quadrilateral areas depend on the split diagonal. Where the surface has holes away from the waterline and symmetry planes, the enclosed volume is undefined; the report then warns and falls back to the vertex mean as an interior point, which is unreliable for non-convex hulls. The causality indicator is a rough indicator by its own documentation [A].</p>

<h2 id="s8">8. Recommendations</h2>
<ul>
<li>The damping check should test the smallest eigenvalue of the symmetric part, since non-negative radiated power requires a positive semi-definite damping matrix, and should keep the diagonal test as a fallback message.</li>
<li>The GDF writer should carry ULEN and gravity from the source mesh when they are known.</li>
<li>Causality exceedances on grids shorter than about 20 points should be reported with the grid extent, so that a user can tell a tail effect from a data defect.</li>
</ul>

<h2 id="s9">9. References and Appendices</h2>
<ol type="A" style="list-style:none;padding-left:0">{refs}</ol>
<p>Ogilvie, T. F. (1964), "Recent progress toward the understanding and prediction of ship motions", 5th Symposium on Naval Hydrodynamics, Bergen; cited by [A], page locator not verified in this repository.</p>
<p>Rebuild: <code>{html.escape(REBUILD)}</code>. The manifest records SHA-256 digests of the delivered files, the builder and sources A-G at build time.</p>
{history}
<details id="changes-panel"><summary>Engineering changes</summary><p>{html.escape(CHANGES[-1]["change"])}</p></details>

<h2 id="s10">10. Acronyms</h2>
<p>BEM: boundary element method. GDF: WAMIT geometric data file. QTF: quadratic transfer function. RAO: response amplitude operator. ISX, ISY: GDF symmetry flags for the x = 0 and y = 0 planes. P.V.: Cauchy principal value.</p>
</main><script id="calculation" type="application/json">{payload}</script></body></html>
'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# BEMRosetta module analysis

[index.html](index.html) reviews `digitalmodel.hydrodynamics.bemrosetta`: module
inventory, code-review findings, four worked examples from synthetic inputs and
their limits (issue #3315). Physical accuracy of parsed coefficients is not
established; no solver output or measured data is used.

## Rebuild

From the repository root, with the package dependencies installed:

```sh
{REBUILD}
```

Scratch must be outside the checkout; the synthetic GDF files are written there.
[results.json](results.json) holds every reported number at 12 significant digits.
[changes.json](changes.json) matches the revision history.
[manifest.json](manifest.json) records SHA-256 digests of the delivered files, the
builder and the module sources at build time. A change to the module that alters a
reported number makes `tests/reporting/test_bemrosetta_module_report.py` fail until
the report is rebuilt.
"""


def write(output_dir, scratch):
    data = calculate(scratch)
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {
        "index.html": render(data),
        "results.json": json.dumps(data, indent=2, sort_keys=True, allow_nan=False) + "\n",
        "changes.json": json.dumps(CHANGES, indent=2) + "\n",
        "README.md": README,
    }
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings.",
        "generator": Path(__file__).resolve().relative_to(ROOT).as_posix(),
        "generator_sha256": hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
        "sources_at_build": {path: hashlib.sha256((ROOT / path).read_bytes()).hexdigest()
                             for key, (path, _) in SOURCES.items() if key not in "HI"},
        "artifacts": {name: hashlib.sha256(text.encode("utf-8")).hexdigest()
                      for name, text in outputs.items()},
    }
    (output_dir / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n",
                                              encoding="utf-8", newline="\n")
    return data


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--scratch", type=Path, required=True)
    parser.add_argument("--output-dir", type=Path, default=DESTINATION)
    args = parser.parse_args()
    write(args.output_dir, args.scratch)


if __name__ == "__main__":
    main()
