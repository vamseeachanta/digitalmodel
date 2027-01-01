# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the subsea/pipeline pressure, local-buckling and span module report.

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
PACKAGE = "src/digitalmodel/subsea/pipeline"
REVIEWED_REVISION = "9a5884c4697f7dbf6a6c4bada23fc23e76f14670"
REVIEWED = {
    "simplified_checks": f"{PACKAGE}/simplified_checks.py",
    "span_natural_frequency": f"{PACKAGE}/free_span/span_natural_frequency.py",
    "thermal_expansion": f"{PACKAGE}/thermal_expansion.py",
}
TESTS = [
    "tests/subsea/pipeline/test_simplified_checks.py",
    "tests/subsea/pipeline/test_free_span_natural_frequency_5050.py",
    "tests/subsea/pipeline/test_thermal_expansion.py",
]
REPORT_TEST = "tests/reporting/test_subsea_pipeline_module_report.py"
PACK = f"{PACKAGE}/docs/agent-pack.md"
STYLE = ["docs/api/_assets/brand.css", "docs/api/cfd/turbulent-flat-plate-verification.html"]
SOURCES = [*REVIEWED.values(), f"{PACKAGE}/free_span/models.py",
           "src/digitalmodel/common/_screening.py", PACK, *TESTS, REPORT_TEST, *STYLE]
# SHA-256 of the package files at REVIEWED_REVISION. The report can be
# rebuilt without Git history. The review test reads the original blobs.
REVIEWED_SOURCES = {
    "src/digitalmodel/common/_screening.py": "5e4eecbc6695121dd69a2b7ea59916767c4a7ac006f3972684b50b079fb4e4a9",
    PACK: "493bcdff705660432a82cd904ab290b8c443f8b345a0508f44d28cb5d2740574",
    f"{PACKAGE}/free_span/models.py": "526a4562c36456d8442bcc03cad6b3a092a893ec7d99a50f5f07717f08c2fe2e",
    REVIEWED["span_natural_frequency"]: "b03b701904e271f5fea8b327db3ef73d83d6b34fda35100e9ba15e39f2688b54",
    REVIEWED["simplified_checks"]: "fd11f40453debea4f11106fef184d1b22b62109f964c0ff695bdc160bd06c111",
    REVIEWED["thermal_expansion"]: "3628ac26e1485bce830405b72559e02f533e6a9d7a9dfeba00e0c3ad2bba6f2d",
}
CHANGES = [{"revision": "A", "date": "2026-12-22", "change":
            "Initial module report for #3313: public API inventory of the pressure and "
            "local-buckling screen, the free-span natural frequency and free thermal growth, "
            "hand-checked synthetic values; the review found no defect requiring a change."}]
# Synthetic 323.9 mm x 15.9 mm line pipe; not a project pipe. SI units.
INPUTS = {
    "outer_diameter_m": 0.3239,
    "wall_thickness_m": 0.0159,
    "yield_strength_Pa": 450e6,
    "tensile_strength_Pa": 535e6,
    "incidental_pressure_Pa": 20e6,
    "bending_moment_Nm": 300e3,
    "effective_axial_force_N": 500e3,
    "internal_overpressure_Pa": 10e6,
    "longitudinal_stress_Pa": 100e6,
    "hoop_stress_Pa": 200e6,
    "shear_stress_Pa": 20e6,
    "span_length_m": 30.0,
    "span_seabed_gap_m": 0.1,
    "span_sag_m": 0.05,
    "span_effective_axial_force_N": -100e3,
    "span_content_density_kgm3": 900.0,
    "pipeline_length_m": 1000.0,
    "expansion_coefficient_per_K": 1.17e-5,
    "temperature_change_K": 60.0,
}


def json_text(value):
    """Canonical evidence encoding; no paths, clocks or non-finite numbers."""
    return json.dumps(value, sort_keys=True, indent=2, ensure_ascii=False, allow_nan=False) + "\n"


def calculate(scratch):
    """Run the public functions in scope on the synthetic pipe."""
    scratch = Path(scratch).resolve()
    if scratch == ROOT or ROOT in scratch.parents:
        raise ValueError("Calculation scratch must be outside the checkout")
    scratch.mkdir(parents=True, exist_ok=True)
    from digitalmodel.subsea.pipeline import simplified_checks as sc
    from digitalmodel.subsea.pipeline.free_span.models import PipeSpanInput
    from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import (
        SpanNaturalFrequency,
    )
    from digitalmodel.subsea.pipeline.thermal_expansion import free_thermal_expansion

    i = INPUTS
    d, t, fy, fu = (i["outer_diameter_m"], i["wall_thickness_m"], i["yield_strength_Pa"],
                    i["tensile_strength_Pa"])
    span = SpanNaturalFrequency(PipeSpanInput(
        od_m=d, wt_m=t, span_length_m=i["span_length_m"],
        content_density_kgm3=i["span_content_density_kgm3"],
        seabed_gap_m=i["span_seabed_gap_m"], sag_m=i["span_sag_m"],
        effective_axial_force_N=i["span_effective_axial_force_N"]))
    freq = span.compute()
    data = {
        "inputs": INPUTS,
        "pressure": {
            "burst_capacity_Pa": sc.burst_pressure_capacity(d, t, fy, fu),
            "containment_utilisation": sc.pressure_containment_check(
                i["incidental_pressure_Pa"], d, t, fy, fu),
            "local_buckling_utilisation": sc.local_buckling_combined_loading(
                d, t, fy, i["bending_moment_Nm"], i["effective_axial_force_N"],
                i["internal_overpressure_Pa"]),
            "von_mises_Pa": sc.von_mises_equivalent_stress(
                i["longitudinal_stress_Pa"], i["hoop_stress_Pa"], i["shear_stress_Pa"]),
            "buckle_arrest_expression_N": sc.buckle_arrest_capacity(d, t, fy),
        },
        "span": {
            "EI_Nm2": freq.EI_Nm2,
            "effective_mass_kg_per_m": freq.m_effective_kgm,
            "critical_compressive_load_N": span.critical_compressive_load_N,
            "fn_inline_Hz": freq.fn_IL_hz,
            "fn_crossflow_Hz": freq.fn_CF_hz,
        },
        "thermal_growth_m": free_thermal_expansion(
            i["pipeline_length_m"], i["expansion_coefficient_per_K"],
            i["temperature_change_K"]),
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
        "simplified_checks": "D, t m; f_y, f_u, pressures and stresses Pa; M N m; S N; "
                             "factors dimensionless → capacity Pa, utilisation, stress Pa, force N",
        "span_natural_frequency": "PipeSpanInput in m, Pa, kg/m³, N → frequencies Hz, "
                                  "EI N m², effective mass kg/m, Euler load N",
        "thermal_expansion": "length in any unit, coefficient per K, ΔT K → growth in the length unit",
    }
    rows = []
    for name, path in REVIEWED.items():
        tree = ast.parse((ROOT / path).read_text(encoding="utf-8"))
        callables = []
        for node in tree.body:
            if isinstance(node, ast.FunctionDef) and not node.name.startswith("_"):
                args = ", ".join(arg.arg for arg in [*node.args.args, *node.args.kwonlyargs])
                callables.append(f"{node.name}({args}) [line {node.lineno}]")
            elif isinstance(node, ast.ClassDef) and not node.name.startswith("_"):
                callables.append(f"{node.name} [line {node.lineno}]")
                for method in node.body:
                    if isinstance(method, ast.FunctionDef) and not method.name.startswith("_"):
                        if any(isinstance(d, ast.Name) and d.id == "property"
                               for d in method.decorator_list):
                            # A property is read, not called: no parentheses.
                            callables.append(f"{node.name}.{method.name} [line {method.lineno}]")
                            continue
                        args = ", ".join(a.arg for a in method.args.args if a.arg != "self")
                        callables.append(f"{node.name}.{method.name}({args}) [line {method.lineno}]")
        entries = "<br>".join(html.escape(item) for item in callables)
        rows.append(f'<tr><td>{source_link(path, name)}</td><td><code>{entries}</code></td>'
                    f'<td>{html.escape(units[name])}</td></tr>')
    return "".join(rows)


def _rows(values):
    """Table rows of (label, value, unit, basis); values shown to three decimals."""
    return "".join(f'<tr><td>{html.escape(label)}</td><td>{value:.3f}</td>'
                   f'<td>{html.escape(unit)}</td><td>{basis}</td></tr>'
                   for label, value, unit, basis in values)





def render(data):
    """Render the complete calculation mapping with finite real scalar values."""
    from digitalmodel.common import validate

    # Keep the input table in calculation order even when reading sorted JSON.
    fields = {
        "inputs": INPUTS,
        "pressure": ("burst_capacity_Pa", "containment_utilisation", "local_buckling_utilisation",
                     "von_mises_Pa", "buckle_arrest_expression_N"),
        "span": ("EI_Nm2", "effective_mass_kg_per_m", "critical_compressive_load_N",
                 "fn_inline_Hz", "fn_crossflow_Hz"),
    }
    if not isinstance(data, dict) or data.keys() != fields.keys() | {"thermal_growth_m"}:
        raise ValueError("Report data requires inputs, pressure, span and thermal_growth_m")
    for section, keys in fields.items():
        values = data[section]
        if not isinstance(values, dict):
            raise ValueError(f"{section} must be a mapping of field names to numbers")
        if mismatch := values.keys() ^ set(keys):
            raise ValueError(f"Missing or unexpected {section} fields {mismatch}")
    try:
        data = {
            **{section: {key: validate.finite(key, data[section][key]) for key in keys}
               for section, keys in fields.items()},
            "thermal_growth_m": validate.finite("thermal_growth_m", data["thermal_growth_m"]),
        }
    except TypeError as exc:
        raise ValueError(str(exc)) from exc

    brand = re.sub(r"/\*.*?\*/", "", (ROOT / STYLE[0]).read_text(encoding="utf-8"), flags=re.S)
    exemplar = (ROOT / STYLE[1]).read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = "\n".join(line.rstrip() for line in brand.splitlines())
    layout = "\n".join(line.rstrip() for line in layout.splitlines())
    history = "".join("<tr>" + "".join(f"<td>{html.escape(row[key])}</td>"
                      for key in ("revision", "date", "change")) + "</tr>" for row in CHANGES)
    pr, sp = data["pressure"], data["span"]
    pressure_rows = _rows([
        ("Simplified burst capacity P_b", pr["burst_capacity_Pa"] / 1e6, "MPa", "[C, H1]"),
        ("Containment utilisation, P_li = 20 MPa", pr["containment_utilisation"], "dimensionless", "[C, H1]"),
        ("Local-buckling interaction utilisation", pr["local_buckling_utilisation"], "dimensionless", "[C, H2]"),
        ("Von Mises equivalent stress", pr["von_mises_Pa"] / 1e6, "MPa", "[C, H3]"),
        ("Buckle-arrest expression (a force, see section 8)", pr["buckle_arrest_expression_N"] / 1e3, "kN", "[C, H4]"),
    ])
    span_rows = _rows([
        ("Bending stiffness EI", sp["EI_Nm2"] / 1e6, "MN m²", "[F, H5]"),
        ("Effective mass m_e", sp["effective_mass_kg_per_m"], "kg/m", "[F, H5]"),
        ("Euler compressive load, pinned-pinned", sp["critical_compressive_load_N"] / 1e3, "kN", "[F, H5]"),
        ("In-line natural frequency", sp["fn_inline_Hz"], "Hz", "[F, H5]"),
        ("Cross-flow natural frequency", sp["fn_crossflow_Hz"], "Hz", "[F, H5]"),
        ("Free thermal growth over 1000 m", data["thermal_growth_m"], "m", "[X, H6]"),
    ])
    references = "".join(f'<li>{source_link(path)}; SHA-256: '
                         f'<code>{hashlib.sha256((ROOT / path).read_bytes()).hexdigest()}</code></li>'
                         for path in SOURCES)
    payload = json_text(data).replace("<", "\\u003c").replace("&", "\\u0026")
    inputs = "".join(f"<tr><td><code>{html.escape(k)}</code></td><td>{v}</td></tr>"
                     for k, v in data["inputs"].items())
    return f"""<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Subsea pipeline module analysis</title><style>{brand}\n{layout}</style></head>
<body class="hs-doc"><main class="wrap">
<header><h1>Subsea pipeline module analysis</h1><p>Pressure and local-buckling screening, free-span natural frequency and free thermal growth</p></header>
<nav aria-label="Evidence"><a href="results.json">Canonical results</a> · <a href="manifest.json">Byte manifest</a> · <a href="README.md">Rebuild instructions</a> · <a href="#changes-panel">Change history</a></nav>
<h2 id="s1">1. Summary</h2>
<p>The public functions in scope reproduce independent hand values for every number in this report [H1 to H6]. For the synthetic 323.9 mm × 15.9 mm pipe the simplified containment utilisation is {pr["containment_utilisation"]:.3f} and the simplified local-buckling interaction is {pr["local_buckling_utilisation"]:.3f}; both are screening numbers against 1.0, not DNV-OS-F101 (2013) or DNV-ST-F101 checks, because the package states that its expressions and default factors are not the standard's (section 8). A 30 m pinned-pinned span under 100 kN of effective compression has an in-line natural frequency of {sp["fn_inline_Hz"]:.3f} Hz and a cross-flow natural frequency of {sp["fn_crossflow_Hz"]:.3f} Hz. The review found no defect that required a code change; four observations are recorded in section 8. Standard compliance is NOT_EVALUATED.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<h2 id="s2">2. Context and scope</h2>
<p>The original review used revision <code>{REVIEWED_REVISION}</code>. The manifest records its package file digests in <code>reviewed_sources</code>, the files used for this build in <code>sources</code> and the package files that differ in <code>changed_since_review</code>. The current span model rejects boolean and complex inputs. The worked example still uses the product of separate axial and sag factors.</p>
<p><code>subsea/pipeline</code> holds about thirty modules; this report covers the three public entry points named in the issue title for pressure, buckling and span checks that run without a configuration file: the simplified pressure-containment and local-buckling screen [C], the free-span frequency approximation [F] and free thermal growth [X]. The DNV pressure workflow, lateral and upheaval buckling, Hobbs lateral buckling, the rest of the free-span chain (onset, response, fatigue, allowable length) and the legacy configuration classes are outside this revision; each carries its own tests. No licensed solver is run.</p>
<table><thead><tr><th>Source</th><th>Public functions and classes (parameter names)</th><th>Input → output and units</th></tr></thead><tbody>{inventory()}</tbody></table>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic SI values: a 323.9 mm × 15.9 mm line pipe with 450 MPa yield and 535 MPa tensile strength. The partial factors are the package defaults (γ_m = 1.15, γ_SCPC = 1.05, γ_SC = 1.138, α_U = 0.96, α_fab = 0.85), which the package itself marks as not checked against the standard. The span uses the <code>PipeSpanInput</code> defaults for steel (207 GPa, 7850 kg/m³) and sea water (1025 kg/m³).</p>
<table><thead><tr><th>Input</th><th>Value</th></tr></thead><tbody>{inputs}</tbody></table>
<h2 id="s4">4. Method</h2>
<p>[C] f_cb = α_U min(f_y, f_u/1.15); P_b = (2t/D) f_cb α_fab; containment utilisation P_li γ_m γ_SCPC / P_b. Local buckling U = (M/M_c)² + Δp/p_c + |S|/S_c with R = t f_y/(γ_m γ_SC), S_c = π D R, M_c = S_c D/4 and p_c = 2R/D. Von Mises for plane stress √(σ_l² − σ_l σ_h + σ_h² + 3τ²). Buckle-arrest expression 10.7 f_y t² (t/D)^0.4 / γ_m. [F] f_n = C1/(2π L²) √(EI/m_e) √(1 + C_e (δ/D)²) √(1 + S/P_cr), with C1 = 9.87 (pinned-pinned), C_e = 0.4 in-line and 0.2 cross-flow, P_cr = π² EI/L² and m_e = steel + contents + C_a ρ_w π D²/4, C_a = 0.68 + 1.6/(1 + 5 e/D) below e/D = 0.8. [X] ΔL = L α ΔT.</p>
<h2 id="s5">5. Worked calculation</h2>
<p>[H1] 535/1.15 = 465.2 MPa exceeds 450 MPa, so f_cb = 0.96 × 450 = 432 MPa; P_b = 2 × 0.0159/0.3239 × 432 × 0.85 MPa; utilisation 20 × 1.15 × 1.05 / P_b.</p>
<p>[H2] R = 0.0159 × 450×10⁶ / (1.15 × 1.138) N/m; S_c = π × 0.3239 × R; M_c = S_c × 0.3239/4; p_c = 2R/0.3239; U = (300×10³/M_c)² + 10×10⁶/p_c + 500×10³/S_c.</p>
<p>[H3] √(100² − 100 × 200 + 200² + 3 × 20²) = √31200 MPa.</p>
<p>[H4] 10.7 × 450×10⁶ × 0.0159² × (0.0159/0.3239)^0.4 / 1.15 N.</p>
<p>[H5] ID = 0.2921 m; EI = 207×10⁹ × π/64 × (0.3239⁴ − 0.2921⁴); e/D = 0.1/0.3239, C_a = 0.68 + 1.6/(1 + 5 e/D); m_e = 7850 π/4 (0.3239² − 0.2921²) + 900 π/4 × 0.2921² + C_a × 1025 × π/4 × 0.3239²; P_cr = π² EI/30²; f_n = 9.87/(2π × 900) √(EI/m_e) √(1 + C_e (0.05/0.3239)²) √(1 − 100×10³/P_cr).</p>
<p>[H6] 1000 × 1.17×10⁻⁵ × 60 = 0.702 m.</p>
<h2 id="s6">6. Checks</h2>
<p>The report tests [Q] compare the canonical results and a fresh run of the public functions with H1 to H6 at relative tolerance 1e-12, which covers floating-point and 13-digit serialization roundoff; absolute tolerance is zero. A negative control changes a delivered value, regenerates an internally consistent report and manifest, and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The existing module tests [T] carry further hand values and input refusals.</p>
<h2 id="s7">7. Results</h2>
<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href="results.json">results.json</a> and are shown here to three decimals.</p>
<table><thead><tr><th>Pressure and buckling quantity</th><th>Value</th><th>Unit</th><th>Basis</th></tr></thead><tbody>{pressure_rows}</tbody></table>
<table><thead><tr><th>Span and thermal quantity</th><th>Value</th><th>Unit</th><th>Basis</th></tr></thead><tbody>{span_rows}</tbody></table>
<details><summary>Canonical calculation data</summary><pre>{html.escape(json_text(data))}</pre></details>
<h2 id="s8">8. Limits / NOT_EVALUATED and review findings</h2>
<p>The following observations describe the original review. The hand checks in section 6 use the current build.</p>
<ul><li>O1. The module docstring of [C] names its source as DNV-OS-F101 (2013) Section 5, the edition before DNV renamed the standard DNV-ST-F101; clause equivalence between the two editions is not established. Its burst and combined-loading expressions are simplified forms, not that standard's equations, and the default factors are not checked against it; the docstring states this. A utilisation below 1.0 does not show code compliance.</li>
<li>O2. <code>buckle_arrest_capacity</code> returns a force in N, not a pressure, and its coefficient 10.7 has no qualified source; it is reported here only as the value of the expression and should not be compared with a pressure.</li>
<li>O3. [F] codes C1 = 9.87 for pinned-pinned ends where its comment reads π² (9.8696); the coded value is 0.004 % higher, and so is the frequency. The value is kept so that existing results are unchanged.</li>
<li>O4. [F] applies the axial and sag corrections as separate square-root factors. Whether the cited DNV-RP-F105 edition combines them in one root is not established; the licensed edition was not available to this review. For this case the separate roots give an in-line frequency 0.149 % lower and a cross-flow frequency 0.075 % lower than one combined root √(1 + S/P_cr + C_e (δ/D)²).</li></ul>
<p>DNV-ST-F101 pressure containment, collapse and combined loading, and DNV-RP-F105 onset, response and fatigue, are NOT_EVALUATED by this report.</p>
<h2 id="s9">9. Way forward</h2>
<p>The DNV pressure workflow and the free-span onset and fatigue chain should receive their own report revisions with hand-checked values. O4 should be settled against the licensed DNV-RP-F105 edition before the frequency carries a compliance verdict.</p>
<h2 id="s10">10. References and evidence</h2>
<ul><li>[C] {source_link(REVIEWED["simplified_checks"])}: simplified pressure and local-buckling screen.</li>
<li>[F] {source_link(REVIEWED["span_natural_frequency"])}: free-span natural frequency.</li>
<li>[X] {source_link(REVIEWED["thermal_expansion"])}: free thermal growth; OpenStax University Physics Volume 2 (2016), section 1.3, equation 1.2, as cited in the module.</li>
<li>[T] {", ".join(source_link(path) for path in TESTS)}: existing module tests.</li>
<li>[A] {source_link(PACK)}: module knowledge pack.</li>
<li>[Q] {source_link(REPORT_TEST)}: hand checks, negative control, links and byte rebuild.</li>
<li>[H1] to [H6]: hand calculations in section 5.</li></ul>
<p>Source register bound by the manifest:</p><ul>{references}</ul>
<details id="changes-panel"><summary>Change history</summary><pre>{html.escape(json_text(CHANGES))}</pre><a href="changes.json">Machine-readable change history</a></details>
<h3>Continual improvement</h3>
<p>Check the axial and sag coefficients for each support against the February 2006 edition of DNV-RP-F105 before using the approximation for a compliance decision.</p>
<script id="calculation" type="application/json">{payload}</script>
</main></body></html>
"""


def readme():
    """Return the deterministic delivery guide."""
    return """# Subsea pipeline module analysis

[index.html](index.html) inventories the pressure and local-buckling screen,
the free-span natural frequency and free thermal growth of
`src/digitalmodel/subsea/pipeline`, checks every reported number against an
independent hand calculation and records four review observations. All inputs
are synthetic; standard compliance is `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_subsea_pipeline_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/subsea_pipeline
```

Scratch must be outside the checkout. Both arguments are required. The output
directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder and every source file by SHA-256; it excludes itself.
[changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_subsea_pipeline_module_report.py`. Its expected values are
hand calculations, not builder output, so a coherently regenerated wrong value
fails even when every digest matches. A change to a bound source file requires
a rebuild.
"""


def build(scratch, output_dir):
    """Build from a scratch directory outside the checkout into a writable directory."""
    data = canonical_results(calculate(scratch))
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": readme()}
    for name, content in outputs.items():
        (output_dir / name).write_text(content, encoding="utf-8", newline="\n")
    sources = {path: hashlib.sha256((ROOT / path).read_bytes()).hexdigest() for path in SOURCES}
    manifest = {
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 delivered bytes with LF line endings; manifest excludes itself.",
        "reviewed_source_revision": REVIEWED_REVISION,
        "reviewed_sources": REVIEWED_SOURCES,
        "changed_since_review": sorted(p for p, digest in REVIEWED_SOURCES.items() if digest != sources[p]),
        "generator": Path(__file__).resolve().relative_to(ROOT).as_posix(),
        "generator_sha256": hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
        "sources": sources,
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
