# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the installation/pipelay stress and integrity module report.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions are executed; no licensed solver is run.
"""
import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/installation/pipelay"
REVIEWED_REVISION = "fe4bb075bdc4083a4575e97f42841e3a53be3b15"
REVIEWED_MODULES = ["stress", "integrity"]
STRESS_TEST = "tests/installation/test_pipelay_stress_finite_inputs.py"
INTEGRITY_TEST = "tests/installation/test_pipelay_integrity.py"
FIX_TEST = "tests/installation/test_review_fixes_3312.py"
REPORT_TEST = "tests/reporting/test_pipelay_module_report.py"
PACK = f"{PACKAGE}/docs/agent-pack.md"
STYLE = ["docs/api/_assets/brand.css", "docs/api/cfd/turbulent-flat-plate-verification.html"]
SOURCES = [f"{PACKAGE}/{name}.py" for name in ["__init__", *REVIEWED_MODULES]] + [
    "src/digitalmodel/common/limits.py", PACK, STRESS_TEST, INTEGRITY_TEST, FIX_TEST,
    REPORT_TEST, *STYLE,
]
CHANGES = [{"revision": "A", "date": "2026-12-22", "change":
            "Initial module report for #3312: public stress and integrity API inventory, "
            "hand-checked synthetic S-lay values, and review finding F1 (compressive wall "
            "force subtracted from the bending stress) corrected."},
           {"revision": "B", "date": "2026-12-27", "change":
            "Use touchdown tension for the route, isolate the compression regression "
            "and state the concrete strain assumption."},
           {"revision": "C", "date": "2026-12-28", "change":
            "Reject infeasible weld repairs, crushing factors below one and boolean stress "
            "inputs. Clarify conversion from effective tension to wall force."},
           {"revision": "D", "date": "2026-12-28", "change":
            "Pin the reviewed package on main and record the shared limit checks used to rebuild it. Worked values are unchanged."}]
# Synthetic S-lay case in SI units (N, m, Pa reported as MPa); not a project pipe.
INPUTS = {
    "outer_diameter_m": 0.3239,
    "wall_thickness_m": 0.0159,
    "youngs_modulus_MPa": 207000.0,
    "smys_MPa": 450.0,
    "overbend_radius_m": 150.0,
    "overbend_fraction": 0.85,
    "overbend_wall_force_N": 400000.0,
    "sagbend_radius_m": 600.0,
    "sagbend_fraction": 0.72,
    "sagbend_wall_force_N": -400000.0,
    "coated_diameter_m": 0.4239,
    "dry_weight_N_per_m": 2600.0,
    "water_density_kg_m3": 1025.0,
    "gravity_m_s2": 9.80665,
    "water_depth_m": 50.0,
    "concrete_crushing_strain": 0.002,
    "strain_concentration_factor": 1.2,
    "crushing_factor_of_safety": 1.0,
    "lateral_friction": 0.5,
    "planned_route_radius_m": 1000.0,
    "weld_repair_fraction": 0.30,
    "weld_repair_length_m": 0.25,
}


def json_text(value):
    """Canonical evidence encoding; no paths, clocks or non-finite numbers."""
    return json.dumps(value, sort_keys=True, indent=2, ensure_ascii=False, allow_nan=False) + "\n"


def calculate(scratch):
    """Run the public stress and integrity functions on the synthetic case."""
    scratch = Path(scratch).resolve()
    if scratch == ROOT or ROOT in scratch.parents:
        raise ValueError("Calculation scratch must be outside the checkout")
    scratch.mkdir(parents=True, exist_ok=True)
    from digitalmodel.installation import pipelay as p

    i = INPUTS
    od, wt = i["outer_diameter_m"], i["wall_thickness_m"]
    area = math.pi / 4.0 * (od**2 - (od - 2.0 * wt) ** 2)
    e, smys = i["youngs_modulus_MPa"], i["smys_MPa"]

    def check(radius, fraction, force):
        # Force in MN over area in m^2 gives MPa, consistent with E and SMYS.
        c = p.smys_stress_check(od, radius, e, smys, fraction,
                                axial_force=force / 1e6, steel_area=area)
        return {"axial_stress_MPa": p.axial_stress(force / 1e6, area),
                "bending_stress_MPa": p.bending_stress_from_radius(od, radius, e),
                "longitudinal_stress_MPa": c.longitudinal_stress,
                "allowable_stress_MPa": c.allowable_stress, "utilisation": c.utilisation,
                "percent_smys": c.percent_smys, "passes": c.passes}

    crush = p.concrete_crushing_check(od, i["overbend_radius_m"], i["concrete_crushing_strain"],
                                      i["strain_concentration_factor"],
                                      i["crushing_factor_of_safety"])
    wsub = p.submerged_weight_per_length(i["dry_weight_N_per_m"], i["coated_diameter_m"],
                                         i["water_density_kg_m3"], i["gravity_m_s2"])
    horizontal = p.horizontal_lay_tension(wsub, i["sagbend_radius_m"])
    rmin = p.minimum_route_radius(horizontal, i["lateral_friction"], wsub)
    weld_total = math.pi * od
    data = {
        "inputs": INPUTS,
        "steel_area_m2": area,
        "overbend": check(i["overbend_radius_m"], i["overbend_fraction"],
                          i["overbend_wall_force_N"]),
        "sagbend": check(i["sagbend_radius_m"], i["sagbend_fraction"],
                         i["sagbend_wall_force_N"]),
        "overbend_minimum_radius_m": p.allowable_bend_radius(od, e, smys, i["overbend_fraction"]),
        "sagbend_minimum_radius_m": p.allowable_bend_radius(od, e, smys, i["sagbend_fraction"]),
        "crushing": {"bending_strain": crush.bending_strain,
                     "concrete_strain": crush.concrete_strain,
                     "allowable_strain": crush.allowable_strain,
                     "utilisation": crush.utilisation, "passes": crush.passes},
        "weight": {"displaced_N_per_m": p.displaced_weight_per_length(
                       i["coated_diameter_m"], i["water_density_kg_m3"], i["gravity_m_s2"]),
                   "submerged_N_per_m": wsub},
        "tension": {"horizontal_N": horizontal,
                    "top_N": p.top_lay_tension(wsub, i["water_depth_m"], i["sagbend_radius_m"])},
        "route": {"minimum_radius_m": rmin,
                  "factor_of_safety": p.route_radius_factor_of_safety(
                      i["planned_route_radius_m"], rmin)},
        "weld": {"total_length_m": weld_total,
                 "allowable_length_m": p.weld_repair_allowable_length(
                     weld_total, i["weld_repair_fraction"]),
                 "repair_accepted": p.is_weld_repair_acceptable(
                     i["weld_repair_length_m"], weld_total, i["weld_repair_fraction"])},
    }
    (scratch / "calculation.json").write_text(json_text(data), encoding="utf-8", newline="\n")
    return data


def canonical_results(data):
    """Encode computed floats to 13 significant digits; keep flags and inputs."""
    def walk(value):
        if isinstance(value, bool) or isinstance(value, (int, str)) or value is None:
            return value
        if isinstance(value, float):
            if not math.isfinite(value):
                raise ValueError("Computed results must be finite")
            return float(f"{value:.13g}")
        if isinstance(value, dict):
            return {key: walk(item) for key, item in value.items()}
        raise TypeError(f"unexpected result type {type(value).__name__}")

    out = {key: walk(value) for key, value in data.items() if key != "inputs"}
    out["inputs"] = data["inputs"]
    return out


def source_link(path, label=None):
    """Link a repository file from the delivered report folder."""
    return f'<a href="../../../../{html.escape(path, quote=True)}">{html.escape(label or path)}</a>'


def inventory():
    """Read public functions and parameters from source without executing them."""
    units = {
        "stress": "diameter and radius m (or any length), E and SMYS in one stress unit, "
                  "force over area in that stress unit → stress, utilisation, %SMYS, radius",
        "integrity": "diameter, radius, depth, lengths m; weights N/m; tensions N; "
                     "density kg/m³; g m/s² → strains, utilisations, radii, tensions, verdicts",
    }
    rows = []
    for name in REVIEWED_MODULES:
        path = f"{PACKAGE}/{name}.py"
        tree = ast.parse((ROOT / path).read_text(encoding="utf-8"))
        callables = []
        for node in tree.body:
            if isinstance(node, ast.FunctionDef) and not node.name.startswith("_"):
                args = ", ".join(arg.arg for arg in [*node.args.args, *node.args.kwonlyargs])
                callables.append(f"{node.name}({args}) [line {node.lineno}]")
            elif isinstance(node, ast.ClassDef) and not node.name.startswith("_"):
                callables.append(f"{node.name} [line {node.lineno}]")
        entries = "<br>".join(html.escape(item) for item in callables)
        rows.append(f'<tr><td>{source_link(path, name)}</td><td><code>{entries}</code></td>'
                    f'<td>{html.escape(units[name])}</td></tr>')
    return "".join(rows)


def _rows(values):
    """Table rows of (label, value, unit, basis); values shown to three decimals."""
    return "".join(f'<tr><td>{html.escape(label)}</td><td>{value:.3f}</td>'
                   f'<td>{html.escape(unit)}</td><td>{basis}</td></tr>'
                   for label, value, unit, basis in values)


def _verdict(flag):
    return "PASS" if flag else "FAIL"


def render(data):
    """Render every result cell from the canonical results."""
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / STYLE[0]).read_text(encoding="utf-8"), flags=re.S)
    exemplar = (ROOT / STYLE[1]).read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = "\n".join(line.rstrip() for line in brand.splitlines())
    layout = "\n".join(line.rstrip() for line in layout.splitlines())
    history = "".join("<tr>" + "".join(f"<td>{html.escape(row[key])}</td>"
                      for key in ("revision", "date", "change")) + "</tr>" for row in CHANGES)
    i, ob, sb = data["inputs"], data["overbend"], data["sagbend"]
    cr, w, t, r, wd = data["crushing"], data["weight"], data["tension"], data["route"], data["weld"]
    stress_rows = _rows([
        ("Steel area π/4 (OD² − ID²)", data["steel_area_m2"] * 1e4, "cm²", "[S, H1]"),
        ("Overbend axial stress N/A", ob["axial_stress_MPa"], "MPa", "[S, H1]"),
        ("Overbend bending stress E (OD/2)/R", ob["bending_stress_MPa"], "MPa", "[S, H1]"),
        ("Overbend governing stress |N/A| + E (OD/2)/R", ob["longitudinal_stress_MPa"], "MPa", "[S, H1]"),
        ("Overbend allowable 0.85 SMYS", ob["allowable_stress_MPa"], "MPa", "[S, H1]"),
        ("Overbend utilisation", ob["utilisation"], "dimensionless", "[S, H1]"),
        ("Overbend minimum radius, pure bending", data["overbend_minimum_radius_m"], "m", "[S, H1]"),
        ("Compression regression, sagbend axial stress N/A", sb["axial_stress_MPa"], "MPa", "[S, H2]"),
        ("Sagbend bending stress", sb["bending_stress_MPa"], "MPa", "[S, H2]"),
        ("Sagbend governing stress", sb["longitudinal_stress_MPa"], "MPa", "[S, H2]"),
        ("Sagbend allowable 0.72 SMYS", sb["allowable_stress_MPa"], "MPa", "[S, H2]"),
        ("Sagbend utilisation", sb["utilisation"], "dimensionless", "[S, H2]"),
        ("Sagbend minimum radius, pure bending", data["sagbend_minimum_radius_m"], "m", "[S, H2]"),
    ])
    integrity_rows = _rows([
        ("Overbend steel bending strain", cr["bending_strain"] * 100, "%", "[I, H3]"),
        ("Estimated concrete strain, assumed multiplier × steel strain", cr["concrete_strain"] * 100, "%", "[I, H3]"),
        ("Crushing utilisation", cr["utilisation"], "dimensionless", "[I, H3]"),
        ("Displaced weight of the coated pipe", w["displaced_N_per_m"], "N/m", "[I, H4]"),
        ("Submerged weight", w["submerged_N_per_m"], "N/m", "[I, H4]"),
        ("Horizontal lay tension w R", t["horizontal_N"] / 1000, "kN", "[I, H4]"),
        ("Top lay tension w (R + d)", t["top_N"] / 1000, "kN", "[I, H4]"),
        ("Minimum stable route radius F/(S w)", r["minimum_radius_m"], "m", "[I, H5]"),
        ("Planned route radius factor of safety", r["factor_of_safety"], "dimensionless", "[I, H5]"),
        ("Girth-weld length π OD", wd["total_length_m"], "m", "[I, H6]"),
        ("Allowable weld-repair length", wd["allowable_length_m"], "m", "[I, H6]"),
    ])
    references = "".join(f'<li>{source_link(path)}; SHA-256: '
                         f'<code>{hashlib.sha256((ROOT / path).read_bytes()).hexdigest()}</code></li>'
                         for path in SOURCES)
    payload = json_text(data).replace("<", "\\u003c").replace("&", "\\u0026")
    inputs = "".join(f"<tr><td><code>{html.escape(k)}</code></td><td>{v}</td></tr>"
                     for k, v in i.items())
    return f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Pipelay stress and integrity module analysis</title><style>{brand}\n{layout}</style></head>
<body class="hs-doc"><main class="wrap">
<header><h1>Pipelay stress and integrity module analysis</h1><p>S-lay overbend and sagbend %SMYS, concrete crushing, lay tension, route radius and weld repair</p></header>
<nav aria-label="Evidence"><a href="results.json">Canonical results</a> · <a href="manifest.json">Byte manifest</a> · <a href="README.md">Rebuild instructions</a> · <a href="#changes-panel">Change history</a></nav>
<h2 id="s1">1. Summary</h2>
<p>The {i["planned_route_radius_m"]:g} m route {"fails" if r["factor_of_safety"] < 1 else "passes"} the equilibrium screen at {t["horizontal_N"]/1000:.3f} kN touchdown tension. The minimum radius is {r["minimum_radius_m"]:.3f} m and the radius factor is {r["factor_of_safety"]:.3f} against 1. The public stress and integrity functions of <code>installation/pipelay</code> reproduce independent hand values for every number in this report [H1 to H6]. In the synthetic S-lay case the overbend governing stress is {ob["longitudinal_stress_MPa"]:.3f} MPa against the 0.85 SMYS screening allowable of {ob["allowable_stress_MPa"]:.3f} MPa ({_verdict(ob["passes"])}, utilisation {ob["utilisation"]:.3f}). A separate compression regression at the sagbend radius gives {sb["longitudinal_stress_MPa"]:.3f} MPa against {sb["allowable_stress_MPa"]:.3f} MPa ({_verdict(sb["passes"])}, utilisation {sb["utilisation"]:.3f}). The code review corrected one defect, F1: <code>smys_stress_check</code> subtracted a compressive wall force from the bending stress, which under-reported the compression fibre and could pass a failing section (section 8). The 0.85 and 0.72 SMYS fractions are screening inputs, not a cited clause; DNV-ST-F101 installation criteria are NOT_EVALUATED.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<h2 id="s2">2. Context and scope</h2>
<p>Reviewed source revision: <code>{REVIEWED_REVISION}</code> with the correction of this report. The manifest binds the exact source bytes. Scope is the closed-form stress check [S] and the integrity screening functions [I] exported by <code>digitalmodel.installation.pipelay</code>. The lay report, lay table, as-laid, screening and ILS sub-modules are outside this report; they carry their own tests and documentation. No OrcaFlex or other licensed solver is run.</p>
<table><thead><tr><th>Source</th><th>Public functions and classes (parameter names)</th><th>Input → output and units</th></tr></thead><tbody>{inventory()}</tbody></table>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and in SI units: a 323.9 mm × 15.9 mm steel line pipe with 50 mm of concrete coating, laid in 50 m of sea water. Wall forces are passed in MN with the area in m² so that stresses are in MPa, consistent with E and SMYS. The 0.85 and 0.72 SMYS fractions are the package defaults, described in [S] as typical values; the crushing strain, assumed concrete-strain multiplier, friction coefficient and weld fraction are screening inputs, not measured or cited values.</p>
<table><thead><tr><th>Input</th><th>Value</th></tr></thead><tbody>{inputs}</tbody></table>
<h2 id="s4">4. Method</h2>
<p>[S] Bending stress E (OD/2)/R; axial stress N/A; governing outer-fibre stress |N/A| + E (OD/2)/R, compared with f × SMYS; minimum pure-bending radius E (OD/2)/(f SMYS). [I] Steel bending strain (OD/2)/R scaled by the assumed concrete-strain multiplier and compared with crushing strain / FoS (strict inequality); displaced weight ρ g π/4 D²; submerged weight w_dry − displaced; catenary horizontal tension H = w R and top tension w (R + d); minimum stable route radius F/(S w); weld-repair length between 50 mm and f π OD when that interval exists.</p>
<h2 id="s5">5. Worked calculation</h2>
<p>[H1] ID = 0.3239 − 2 × 0.0159 = 0.2921 m; A = π/4 (0.3239² − 0.2921²) m². Overbend: N/A = 0.4/A MPa; E (OD/2)/R = 207000 × 0.16195/150 MPa; governing stress is their sum; allowable 0.85 × 450 = 382.5 MPa; R_min = 207000 × 0.16195/382.5 m.</p>
<p>[H2] The sagbend wall force of −400 kN tests compression independently of the H4 catenary. Wall force at touchdown is not established because the pressure conditions are unspecified. N/A = −0.4/A MPa; E (OD/2)/R = 207000 × 0.16195/600 MPa; governing stress 0.4/A + 207000 × 0.16195/600 MPa at the compression fibre (F1); allowable 0.72 × 450 = 324 MPa; R_min = 207000 × 0.16195/324 m.</p>
<p>[H3] Steel strain 0.16195/150; estimated concrete strain 1.2 × 0.16195/150; allowable 0.002/1.0; utilisation 1.2 × 0.16195/(150 × 0.002).</p>
<p>[H4] Displaced weight 1025 × 9.80665 × π/4 × 0.4239² N/m; submerged weight 2600 minus that; H = w × 600 N; top tension w × 650 N.</p>
<p>[H5] At touchdown H = 600 w from H4. R_min = H/(0.5 w) = 1200 m. The factor of safety is 1000/1200 = 0.833.</p>
<p>[H6] Weld length π × 0.3239 m; maximum 0.30 × π × 0.3239 m; a 0.25 m repair lies between 0.05 m and the fractional limit, so it is accepted.</p>
<h2 id="s6">6. Checks</h2>
<p>The report tests [Q] compare the canonical results and a fresh run of the public functions with H1 to H6 at relative tolerance 1e-12, which covers floating-point and 13-digit serialization roundoff; absolute tolerance is zero. A negative control changes a delivered value, regenerates an internally consistent report and manifest, and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. Finding F1 has its own tests [F], which fail on the reviewed revision.</p>
<h2 id="s7">7. Results</h2>
<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href="results.json">results.json</a> and are shown here to three decimals.</p>
<table><thead><tr><th>Stress quantity</th><th>Value</th><th>Unit</th><th>Basis</th></tr></thead><tbody>{stress_rows}</tbody></table>
<table><thead><tr><th>Integrity quantity</th><th>Value</th><th>Unit</th><th>Basis</th></tr></thead><tbody>{integrity_rows}</tbody></table>
<p>Verdicts against the screening criteria of [S] and [I]: overbend {_verdict(ob["passes"])}, separate compression regression {_verdict(sb["passes"])}, concrete crushing {_verdict(cr["passes"])}, weld repair of {i["weld_repair_length_m"]} m {"accepted" if wd["repair_accepted"] else "rejected"}.</p>
<details><summary>Canonical calculation data</summary><pre>{html.escape(json_text(data))}</pre></details>
<h2 id="s8">8. Limits / NOT_EVALUATED and review findings</h2>
<p>Corrected in revision A, with a test that fails on the reviewed revision [F]:</p>
<ul><li>F1. <code>smys_stress_check</code> formed <code>N/A + E (OD/2)/R</code> with the signed wall force. A compressive force therefore reduced the reported stress, although it adds to the bending stress at the compression fibre. With 300 MPa of bending and −200 MPa of axial stress the function reported 100 MPa and a pass against 0.72 × 450 = 324 MPa; the compression fibre carries 500 MPa. The check now uses |N/A| + E (OD/2)/R. The existing test that pinned the signed sum was corrected with it. No other package caller passes a compressive force.</li></ul>
<p>Open items: the 0.85 and 0.72 SMYS fractions and the 30 % / 20 % / 50 mm weld-repair figures have no verified standard edition and clause in the package, so DNV-ST-F101 compliance is not established. A fractional maximum below the specified minimum leaves no feasible repair [T2]. The crushing check uses the steel outer-fibre strain and an input strain concentration factor; the composite-section derivation of that factor is NOT_EVALUATED. The catenary tension ignores bending stiffness and stinger reaction. Strain-based, displacement-controlled and local-buckling checks are outside these functions (see the screening module).</p>
<h2 id="s9">9. Way forward</h2>
<p>A verified edition and clause for the installation %SMYS fractions and the weld-repair limits should be bound to the defaults by a citation sidecar before they carry a compliance verdict. The Verley and O. B. Ness field-joint curvature ratio relates local curvature to average curvature [V]. Project concrete strain requires separate sectional analysis or measurements.</p>
<h2 id="s10">10. References and evidence</h2>
<ul><li>[V] EP2006-5161, sections 1–2 and Figure 2.3, field-joint curvature.</li>
<li>[S] {source_link(f"{PACKAGE}/stress.py")}: overbend and sagbend %SMYS check.</li>
<li>[I] {source_link(f"{PACKAGE}/integrity.py")}: crushing, route radius, weld repair and lay tension.</li>
<li>[T1] {source_link(STRESS_TEST)}: stress-check hand values, including the corrected signed-force row.</li>
<li>[T2] {source_link(INTEGRITY_TEST)}: integrity hand values and infeasible weld-repair checks.</li>
<li>[F] {source_link(FIX_TEST)}: tests of finding F1.</li>
<li>[A] {source_link(PACK)}: module knowledge pack.</li>
<li>[Q] {source_link(REPORT_TEST)}: hand checks, negative control, links and byte rebuild.</li>
<li>[H1] to [H6]: hand calculations in section 5.</li></ul>
<p>Source register bound by the manifest:</p><ul>{references}</ul>
<details id="changes-panel"><summary>Change history</summary><pre>{html.escape(json_text(CHANGES))}</pre><a href="changes.json">Machine-readable change history</a></details>
<script id="calculation" type="application/json">{payload}</script>
</main></body></html>
'''


def readme():
    """Return the deterministic delivery guide."""
    return """# Pipelay stress and integrity module analysis

[index.html](index.html) inventories the public stress and integrity API of
`src/digitalmodel/installation/pipelay`, checks every reported number against
an independent hand calculation and records review finding F1, which is
corrected. All inputs are synthetic; standard compliance is `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_pipelay_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/pipelay
```

Scratch must be outside the checkout. Both arguments are required. The output
directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder and every source file by SHA-256; it excludes itself.
[changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_pipelay_module_report.py`. Its expected values are
hand calculations, not builder output, so a coherently regenerated wrong value
fails even when every digest matches. A change to a bound source file requires
a rebuild.
"""


def build(scratch, output_dir):
    """Write deterministic deliverables, then bind their exact bytes."""
    data = canonical_results(calculate(scratch))
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": readme()}
    for name, content in outputs.items():
        (output_dir / name).write_text(content, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 delivered bytes with LF line endings; manifest excludes itself.",
        "reviewed_source_revision": REVIEWED_REVISION,
        "generator": Path(__file__).resolve().relative_to(ROOT).as_posix(),
        "generator_sha256": hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
        "sources": {path: hashlib.sha256((ROOT / path).read_bytes()).hexdigest() for path in SOURCES},
        "artifacts": {name: hashlib.sha256((output_dir / name).read_bytes()).hexdigest() for name in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    """Parse explicit calculation and delivery locations."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--scratch", type=Path, required=True)
    parser.add_argument("--output-dir", type=Path, required=True)
    args = parser.parse_args()
    build(args.scratch, args.output_dir)


if __name__ == "__main__":
    main()
