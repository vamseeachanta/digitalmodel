# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the wall-thickness code-check module report with external scratch only."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/structural/analysis"
REVIEWED_REVISION = "bedd9be73f52ac124ebb287881fd6b3129226c31"
CHANGES = [{
    "revision": "A", "date": "2026-12-18",
    "change": "Initial module report added to expose the input, method and answer chain of the core wall-thickness checks, with PipeMaterial input-domain validation added for non-finite properties and Poisson's ratio outside (-1, 0.5].",
}, {
    "revision": "B", "date": "2026-12-19",
    "change": "Values refreshed from the corrected checks. #5186 (#5152): the API RP 1111 burst check uses the wall less the corrosion allowance. #5182 (#5141): DNV-ST-F101 collapse uses t1, collapse and propagation use 0.96 SMYS and gamma_sc 1.14, and the API RP 1111 collapse factor is 0.7 for seamless pipe. Those utilisations rise; propagation still governs both codes.",
}, {
    "revision": "C", "date": "2026-12-19",
    "change": "The DNV-ST-F101 pressure containment check includes the system pressure test in safety class low (factor 1.046 x 1.03 = 1.07738). The worked pipe is in class medium, so its values are unchanged.",
}, {
    "revision": "D", "date": "2026-12-23",
    "change": "#6112: the DNV-ST-F101 combined check factors its moment and tension terms by 1.15 x gamma_SC for the other limit states (1.04 / 1.14 / 1.26), not the pressure-containment row. The worked combined utilisation moves from 0.6077700081 to 0.6078881137; propagation still governs.",
}, {
    "revision": "E", "date": "2026-12-26",
    "change": "Rebinds the reviewed source revision to main commit bedd9be7 (the merge of #6529), which holds the bound package bytes of revisions A to D. The historical baseline d962227b is not a commit of main (#8557). No reported value changes.",
}, {
    "revision": "F", "date": "2026-12-27",
    "change": "#8970: PipeGeometry refuses boolean, complex, text, masked, timedelta and datetime fields. The source digests are now the current bytes of the commit that carries this report; bedd9be7 stays the calculation baseline of revisions A to D, and its wall_thickness.py differs from the hashed file by that input validation only. No reported value changes.",
}, {
    "revision": "G", "date": "2026-12-27",
    "change": "#8730: wall_thickness.py now refuses non-real measurements and holds loads as floats, so its bytes differ further from the reviewed revision bedd9be7. Section 10 gives, for each hashed package file that changed since that revision, its SHA-256 there; the manifest records the reviewed package digests and the files changed since review. No reported value changes; the infinite Young's modulus probe message now names the value.",
}, {
    "revision": "H", "date": "2026-12-28",
    "change": "Correct the riser publication dates. The F201 edition selector accepts the edition and amendment years. The worked pipe results are unchanged.",
}]
# Package digests at REVIEWED_REVISION (#8730 review). The hashes under SOURCES
# identify the current calculation source; files that differ from these are
# reported as changed since the reviewed revision.
REVIEWED_PACKAGE_DIGESTS = {
    f"{PACKAGE}/__init__.py": "a95f5b2b56e782ad680b5a3bd51b4194e3f4619190aa51d426e69a0ad6dccb61",
    f"{PACKAGE}/wall_thickness.py": "da08fe882116fa60701aa3386abb168c6551387b387b82361977210b72362ca2",
    f"{PACKAGE}/wall_thickness_codes/__init__.py": "45b027cb06e894b8c9d3d16f7811b206b7d6a93e44536e1f73b9b2d88e36e52e",
    f"{PACKAGE}/wall_thickness_codes/base.py": "caa94f4bb5b869a8db7aaa20b7044b5f51492488c228ab6cd1624be0094becf1",
    f"{PACKAGE}/wall_thickness_codes/dnv_st_f101.py": "9e0407a79ce5e57bca05e22c240c0e3f693ad7d33448489050b9652dbe3eca96",
    f"{PACKAGE}/wall_thickness_codes/api_rp_1111.py": "c39bf35afd87f325b1c4205cbca12d288a78e04087a792777e64ee1093bef8bd",
}
# Hashed files whose bytes differ from REVIEWED_REVISION, with the reason.
# Every other hashed file is byte-identical at REVIEWED_REVISION.
DIFFERS_FROM_BASELINE = {
    f"{PACKAGE}/wall_thickness.py": "#8970 PipeGeometry input validation, #8730 measurement and load checks, #9537 input revalidation and remaining wall checks, and the revision H F201 edition selector",
    "scripts/reports/build_structural_analysis_module_report.py": "report tooling",
    "tests/reporting/test_structural_analysis_module_report.py": "report tooling",
}
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "wall_thickness.py",
        "wall_thickness_codes/__init__.py", "wall_thickness_codes/base.py",
        "wall_thickness_codes/dnv_st_f101.py", "wall_thickness_codes/api_rp_1111.py",
    )
] + [
    "scripts/reports/build_structural_analysis_module_report.py",
    "tests/reporting/test_structural_analysis_module_report.py",
    "tests/structural/analysis/test_wall_thickness_material_domain.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
# Inventory describes implementation, not standards conformance. [S] in the report.
INVENTORY = {
    "CodeEdition": ("Code enum, edition year and label.", "Frozen metadata with display_label."),
    "DesignCode": ("None.", "Enum of the nine registered code identifiers."),
    "SafetyClass": ("None.", "Enum low / medium / high."),
    "FabricationType": ("None.", "Enum seamless / uoe / uo / trb / erw."),
    "wall_tolerance_os_f101_2005": (
        "Nominal wall [m], fabrication type (FabricationType or its value), assume_thick_row flag (default False).",
        "Negative wall tolerance [-] as a fraction of nominal wall, DNV-OS-F101 (2000/2005) Table 6-14 rows (#5704). The third row is printed t <= 20 mm; walls above 20 mm raise unless assume_thick_row=True applies the inferred t >= 20 mm reading. Not evaluated here.",
    ),
    "PipeGeometry": (
        "Outer diameter and wall [m], corrosion allowance [m], fabrication tolerance [-] (default 0.125 as implemented).",
        "Validated geometry; t1 = t(1 - f) - c and t2 = t - c [m]; inner diameter [m]; D/t [-].",
    ),
    "PipeMaterial": (
        "Grade label, SMYS and SMTS [Pa], Young's modulus [Pa] (default 207e9), Poisson's ratio [-] (default 0.3), fabrication type.",
        "Validated material; alpha_fab [-] by fabrication type as implemented.",
    ),
    "DesignLoads": (
        "Internal and external pressure [Pa], bending moment [N m], effective tension [N].",
        "Finite load set; net_internal_pressure [Pa] clamped at zero.",
    ),
    "DesignFactors": (
        "Safety class.", "gamma_sc (pressure containment), gamma_sc_containment (the same with the system pressure test in class low), gamma_sc_other (collapse and propagation), gamma_m and gamma_inc [-] as implemented.",
    ),
    "WallThicknessResult": (
        "Built by perform_analysis.",
        "Per-check utilisation [-], details, is_safe flag, governing check, maximum utilisation, code reference, unevaluated loads.",
    ),
    "WallThicknessAnalyzer": (
        "PipeGeometry, PipeMaterial, DesignLoads, DesignFactors, DesignCode, optional edition year, location zone (pipeline by default; riser for API RP 1111 burst only).",
        "Direct DNV-ST-F101 and API RP 1111 check methods (utilisation, details) and perform_analysis via the registered strategy.",
    ),
}
ANALYZER_METHODS = {
    "check_pressure_containment": "Burst utilisation (p_i - p_e)/p_b,d on t1. Evaluated here through the strategy.",
    "check_collapse": "Collapse utilisation p_e/p_c,d on t1; p_c from a bisected cubic. Evaluated here through the strategy.",
    "check_propagation_buckling": "Propagation utilisation p_e/p_pr,d on t2. Evaluated here through the strategy.",
    "check_combined_loading": "Root-sum-square moment, tension and pressure terms. Simplified form; evaluated here as arithmetic only.",
    "check_api_burst": "API RP 1111 burst utilisation on t2, with a pipeline or riser zone factor. Evaluated here through the strategy.",
    "check_api_collapse": "API RP 1111 collapse utilisation on nominal wall. Evaluated here through the strategy.",
    "check_api_propagation": "Delegates to the API RP 1111 strategy. Evaluated here through the strategy.",
    "perform_analysis": "Runs the registered strategy and aggregates. Evaluated here for two codes.",
}
EVALUATED_CODES = ("DNV-ST-F101", "API-RP-1111")
# Other package modules are inventoried only; nothing in them is evaluated here.
OTHER_MODULES = {
    "cli.py": "Command-line entry for single checks, sweeps, phases and grade listing.",
    "wall_thickness_compare_workflow.py": "Workflow wrapper that writes a comparison calculation note.",
    "wall_thickness_comparison.py": "Runs one pipe through several codes and renders a comparison.",
    "wall_thickness_interactive_report.py": "Interactive multi-code HTML report builder.",
    "wall_thickness_lookup.py": "Moment-tension allowable lookup grid generator.",
    "wall_thickness_mt_report.py": "Moment-tension interaction HTML report generator.",
    "wall_thickness_parametric.py": "Parametric sweep over wall, diameter, grade and loads.",
    "wall_thickness_phases.py": "Operational-phase runner and phase comparison.",
}


def digest(path):
    """SHA-256 of one repository file's exact bytes."""
    return hashlib.sha256((ROOT / path).read_bytes()).hexdigest()


def changed_since_review():
    """Package files whose current bytes differ from the reviewed revision."""
    return [path for path, reviewed in REVIEWED_PACKAGE_DIGESTS.items() if digest(path) != reviewed]


def _provenance_note(path):
    reviewed = REVIEWED_PACKAGE_DIGESTS.get(path)
    if reviewed is None:
        return ""
    if digest(path) == reviewed:
        return ""
    return f"; changed since the reviewed revision, where its SHA-256 was <code>{reviewed}</code>"


def json_text(value):
    """Use stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def _result(result):
    return {
        "checks": dict(result.checks), "details": {k: dict(v) for k, v in result.details.items()},
        "is_safe": result.is_safe, "governing_check": result.governing_check,
        "max_utilisation": result.max_utilisation, "code_reference": result.code_reference,
        "unevaluated_loads": list(result.unevaluated_loads),
    }


def calculate(scratch):
    """Call normal public APIs using explicitly synthetic inputs [H]."""
    from digitalmodel.structural.analysis import (
        DesignCode, DesignFactors, DesignLoads, PipeGeometry, PipeMaterial,
        SafetyClass, WallThicknessAnalyzer,
    )

    scratch = Path(scratch).resolve()
    if scratch == ROOT or ROOT in scratch.parents:
        raise ValueError("Calculation scratch must be outside the checkout")
    scratch.mkdir(parents=True, exist_ok=True)
    # [H] Synthetic arithmetic fixture; not a product specification or project case.
    inputs = {
        "outer_diameter_m": 0.324, "wall_thickness_m": 0.018,
        "corrosion_allowance_m": 0.001, "fabrication_tolerance": 0.125,
        "material_label": "synthetic", "smys_pa": 450e6, "smts_pa": 535e6,
        "youngs_modulus_pa": 207e9, "poissons_ratio": 0.3, "fabrication_type": "seamless",
        "internal_pressure_pa": 30e6, "external_pressure_pa": 7e6,
        "bending_moment_nm": 100e3, "effective_tension_n": 500e3,
        "safety_class": "medium",
        "pressure_reference": "common reference for internal and external pressure; synthetic",
    }
    geometry = PipeGeometry(
        inputs["outer_diameter_m"], inputs["wall_thickness_m"],
        corrosion_allowance=inputs["corrosion_allowance_m"],
        fabrication_tolerance=inputs["fabrication_tolerance"],
    )
    material = PipeMaterial.from_config({
        "grade": inputs["material_label"], "smys": inputs["smys_pa"], "smts": inputs["smts_pa"],
        "youngs_modulus": inputs["youngs_modulus_pa"], "poissons_ratio": inputs["poissons_ratio"],
        "fabrication_type": inputs["fabrication_type"],
    })
    factors = DesignFactors(SafetyClass(inputs["safety_class"]))
    pressure = (inputs["internal_pressure_pa"], inputs["external_pressure_pa"])
    loaded = DesignLoads(*pressure, inputs["bending_moment_nm"], inputs["effective_tension_n"])
    moment_only = DesignLoads(*pressure, inputs["bending_moment_nm"], 0.0)

    def run(code, loads):
        return _result(WallThicknessAnalyzer(geometry, material, loads, factors, code).perform_analysis())

    domain = []
    for field, value in (("poissons_ratio", 1.0), ("youngs_modulus", math.inf)):
        config = {"grade": "synthetic", "smys": inputs["smys_pa"], "smts": inputs["smts_pa"], field: value}
        try:
            PipeMaterial(**config)
            domain.append({"field": field, "value": str(value), "rejected": False, "message": ""})
        except ValueError as error:
            domain.append({"field": field, "value": str(value), "rejected": True, "message": str(error)})
    return {
        "inputs": inputs,
        "geometry": {"t1_m": geometry.t1, "t2_m": geometry.t2, "d_over_t": geometry.d_over_t},
        "dnv_pressure_only": run(DesignCode.DNV_ST_F101, DesignLoads(*pressure)),
        "dnv_loaded": run(DesignCode.DNV_ST_F101, loaded),
        "api_pressure_only": run(DesignCode.API_RP_1111, DesignLoads(*pressure)),
        "api_with_moment": run(DesignCode.API_RP_1111, moment_only),
        "input_domain": domain,
    }


def _public_names(tree):
    return [node.name for node in tree.body
            if isinstance(node, (ast.ClassDef, ast.FunctionDef)) and not node.name.startswith("_")]


def inventory_rows():
    """Bind the human inventory to the public classes and analyzer methods."""
    tree = ast.parse((ROOT / PACKAGE / "wall_thickness.py").read_text(encoding="utf-8"))
    names = _public_names(tree)
    if set(names) != set(INVENTORY):
        raise ValueError("Public class inventory has drifted")
    analyzer = next(n for n in tree.body if isinstance(n, ast.ClassDef) and n.name == "WallThicknessAnalyzer")
    methods = [n.name for n in analyzer.body if isinstance(n, ast.FunctionDef) and not n.name.startswith("_")]
    if set(methods) != set(ANALYZER_METHODS):
        raise ValueError("Analyzer method inventory has drifted")
    escape = html.escape
    rows = "".join(
        f'<tr><td><code>{escape(name)}</code></td><td>{escape(INVENTORY[name][0])}</td>'
        f'<td>{escape(INVENTORY[name][1])} [S]</td></tr>' for name in names
    )
    rows += "".join(
        f'<tr><td><code>WallThicknessAnalyzer.{escape(name)}</code></td><td>Analyzer state.</td>'
        f'<td>{escape(ANALYZER_METHODS[name])} [S]</td></tr>' for name in methods
    )
    return rows


def strategy_rows():
    """List every registered strategy with its check names, from the registry."""
    from digitalmodel.structural.analysis import CODE_REGISTRY

    rows = []
    for code in sorted(CODE_REGISTRY, key=lambda item: item.value):
        cls = CODE_REGISTRY[code]
        module = cls.__module__.rsplit(".", 1)[-1] + ".py"
        status = "Evaluated below" if code.value in EVALUATED_CODES else "NOT_EVALUATED in this report"
        rows.append(
            f'<tr><td><code>{html.escape(cls.__name__)}</code><br>{html.escape(module)}</td>'
            f'<td>{html.escape(code.value)}</td><td>{html.escape(", ".join(cls.check_names))}</td>'
            f'<td>{status} [S]</td></tr>'
        )
    return "".join(rows)


def other_module_rows():
    """Inventory the rest of the package; drift fails the build."""
    present = {p.name for p in (ROOT / PACKAGE).glob("*.py")} - {"__init__.py", "wall_thickness.py"}
    if present != set(OTHER_MODULES):
        raise ValueError("Package module inventory has drifted")
    return "".join(
        f'<tr><td><code>{html.escape(name)}</code></td><td>{html.escape(OTHER_MODULES[name])} NOT_EVALUATED [S]</td></tr>'
        for name in sorted(OTHER_MODULES)
    )


def mpa(value):
    return f"{value / 1e6:.3f}"


def mm(value):
    return f"{value * 1e3:.3f}"


def check_rows(result, keys):
    rows = []
    for check, (capacity_key, label) in keys.items():
        detail = result["details"][check]
        rows.append(
            f'<tr><td>{html.escape(check)}</td><td>{label}</td><td>{mpa(detail[capacity_key])}</td>'
            f'<td>{result["checks"][check]:.3f}</td><td>[H, S]</td></tr>'
        )
    return "".join(rows)


DNV_KEYS = {
    "pressure_containment": ("p_b_design", "p_b / (gamma_sc gamma_m gamma_inc)"),
    "collapse": ("p_c_design", "p_c / (gamma_sc gamma_m gamma_inc)"),
    "propagation_buckling": ("p_pr_design", "p_pr / (gamma_sc gamma_m gamma_inc)"),
}
API_KEYS = {
    "burst": ("p_b_design", "f_d p_b"),
    "collapse": ("p_c_design", "f_c p_c"),
    "propagation": ("p_pr_design", "f_p p_pr"),
}


def render(data):
    """Render a self-contained report using the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    escape = html.escape
    history = "".join(
        f'<tr><td>{escape(row["revision"])}</td><td>{escape(row["date"])}</td><td>{escape(row["change"])}</td></tr>'
        for row in CHANGES
    )
    provenance = "".join(
        f'<li><code>{escape(path)}</code>; SHA-256: <code>{digest(path)}</code>; '
        + (f'differs from the baseline: {escape(DIFFERS_FROM_BASELINE[path])}' if path in DIFFERS_FROM_BASELINE
           else 'byte-identical at the baseline')
        + _provenance_note(path)
        + '</li>'
        for path in SOURCES
    )
    changed = changed_since_review()
    current_source = (
        "The current calculation source is the package files hashed in section 10"
        + (", of which " + ", ".join(f"<code>{escape(Path(p).name)}</code>" for p in changed)
           + " changed since the reviewed revision" if changed else ", all unchanged since the reviewed revision")
    )
    inputs = data["inputs"]
    geo = data["geometry"]
    dnv, dnv_loaded = data["dnv_pressure_only"], data["dnv_loaded"]
    api, api_m = data["api_pressure_only"], data["api_with_moment"]
    pc = dnv["details"]["pressure_containment"]
    col = dnv["details"]["collapse"]
    prop = dnv["details"]["propagation_buckling"]
    comb = dnv_loaded["details"]["combined_loading"]
    comb0 = dnv["details"]["combined_loading"]
    ab, ac, ap = (api["details"][k] for k in ("burst", "collapse", "propagation"))
    domain_rows = "".join(
        f'<tr><td><code>{escape(row["field"])}</code></td><td>{escape(row["value"])}</td>'
        f'<td>{row["rejected"]}</td><td>{escape(row["message"])}</td><td>[T]</td></tr>'
        for row in data["input_domain"]
    )
    numbers = [
        ("t1 (burst wall)", f"{mm(geo['t1_m'])} mm", "[H, S]"),
        ("t2 (corroded wall)", f"{mm(geo['t2_m'])} mm", "[H, S]"),
        ("D/t (nominal)", f"{geo['d_over_t']:.3f}", "[H, S]"),
        ("f_cb", f"{mpa(pc['f_cb'])} MPa", "[H, S]"),
        ("p_b (DNV-ST-F101 form)", f"{mpa(pc['p_b'])} MPa", "[H, S]"),
        ("p_el (DNV-ST-F101 form, on t1)", f"{mpa(col['p_el'])} MPa", "[H, S]"),
        ("p_p (DNV-ST-F101 form, on t1)", f"{mpa(col['p_p'])} MPa", "[H, S]"),
        ("p_c (cubic root, on t1)", f"{mpa(col['p_c'])} MPa", "[H, S]"),
        ("p_c (cubic root, on t2, combined check)", f"{mpa(comb['p_c'])} MPa", "[H, S]"),
        ("p_pr (DNV-ST-F101 form)", f"{mpa(prop['p_pr'])} MPa", "[H, S]"),
        ("M_p", f"{comb['M_p'] / 1e3:.3f} kN m", "[H, S]"),
        ("S_p", f"{comb['S_p'] / 1e3:.3f} kN", "[H, S]"),
        ("Combined utilisation, loaded", f"{dnv_loaded['checks']['combined_loading']:.3f}", "[H, S]"),
        ("p_b (API RP 1111 thin-wall form)", f"{mpa(ab['p_b'])} MPa", "[H, S]"),
        ("p_c (API RP 1111 transition form)", f"{mpa(ac['p_c'])} MPa", "[H, S]"),
        ("p_pr (API RP 1111 form)", f"{mpa(ap['p_pr'])} MPa", "[H, S]"),
        ("Factors gamma_sc 1.138 (burst) and 1.14 (collapse, propagation, combined), gamma_m 1.15, gamma_inc 1.0, f_y = f_u 0.96, f_0 0.005, alpha_fab 1.00", "as implemented", "[S]"),
        ("Factors f_d 0.90 x 0.80 = 0.72 (pipeline zone), f_c 0.70 (seamless), f_p 0.80", "as implemented", "[S]"),
        ("Standards conformance of every factor and form", "NOT_EVALUATED", "-"),
    ]
    number_rows = "".join(
        f'<tr><td>{escape(name)}</td><td>{escape(value)}</td><td>{basis}</td></tr>' for name, value, basis in numbers
    )
    # Bar lengths are presentation coordinates proportional to utilisation, capped at the frame.
    bars = []
    for i, (name, value) in enumerate(list(dnv["checks"].items()) + [("combined_loading (loaded)", dnv_loaded["checks"]["combined_loading"])]):
        width = 400 * min(value, 1.2) / 1.2
        y = 20 + 35 * i
        bars.append(f'<rect x="230" y="{y}" width="{width:.1f}" height="22" fill="var(--brand)"/>'
                    f'<text x="10" y="{y + 16}">{escape(name)} {value:.3f}</text>')
    unity = 230 + 400 / 1.2
    figure = (f'<svg viewBox="0 0 720 210" role="img" aria-label="DNV-ST-F101 utilisations">{"".join(bars)}'
              f'<line x1="{unity:.1f}" y1="10" x2="{unity:.1f}" y2="185" stroke="currentColor" stroke-dasharray="4"/>'
              f'<text x="{unity - 30:.1f}" y="203">U = 1.0</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Wall-thickness code-check module analysis</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Wall-thickness code-check module analysis</h1>
<p>Public API of <code>structural/analysis</code>: DNV-ST-F101 and API RP 1111 pressure checks as implemented; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Calculation</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic pipe below, the public <code>WallThicknessAnalyzer.perform_analysis</code> reproduces the independent hand arithmetic of every DNV-ST-F101 and API RP 1111 check to floating-point roundoff, or to the 1 Pa bisection tolerance for the DNV collapse root [H, S, T]. Propagation buckling governs both codes: DNV-ST-F101 utilisation {dnv['checks']['propagation_buckling']:.3f} and API RP 1111 utilisation {api['checks']['propagation']:.3f} against the implemented criterion U &le; 1.0 [H, S]. These numbers check the arithmetic of the implemented forms and factors; standards conformance is NOT_EVALUATED.</p>
<p>The review found one input-domain defect, now fixed: <code>PipeMaterial</code> accepted non-finite strengths or modulus and a Poisson's ratio of &plusmn;1, which gave a division by zero or a collapse utilisation of order 10<sup>6</sup>. Open findings that need an owner decision are listed in section 8.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<h2 id="s2">2. Context and scope</h2>
<p>The package checks pipeline and riser wall thickness against nine registered design-code strategies, and adds sweeps, phase runs, code comparisons and HTML reports around them. Calculation baseline: <code>{REVIEWED_REVISION}</code> [S], the commit of main that holds the calculation of revisions A to D (D, #6112). {current_source} [S]. The digests in section 10 are the current source bytes of the commit that carries this report. In <code>wall_thickness.py</code>, input validation (#8970, #8730), revalidation and remaining wall checks (#9537), and the F201 edition selector (revision H) differ from the baseline. The reported values are unchanged. This report covers the core public check API in <code>wall_thickness.py</code> and <code>wall_thickness_codes/</code>, and evaluates two strategies; the rest is inventoried in section 4.</p>
<p>Related evidence is linked, not repeated: the <a href="../pipe_capacity/README.md">pipe-capacity worked example</a> covers section properties only and leaves pressure checks NOT_EVALUATED, so it does not overlap; the <a href="../../../examples/wall-thickness-load-example.html">wall-thickness load-interaction example</a> covers the moment-tension grid; the <a href="../../../../src/digitalmodel/structural/analysis/docs/agent-pack.md">module knowledge pack</a> holds the audit history and QA gates; the <a href="../../../domains/structural/reviews/f101-combined-form-review.md">F101 combined-form review</a> records the status of the combined-loading form [W].</p>
<h2 id="s3">3. Input basis</h2>
<p>[H] defines every input as a synthetic arithmetic value for this calculation only. The material is labelled <code>synthetic</code>; no line-pipe grade, product specification or project case is implied. Young's modulus, Poisson's ratio and fabrication tolerance equal the implementation defaults [S]; they are passed explicitly.</p>
<table><thead><tr><th>Input</th><th>Unit</th><th>Basis</th></tr></thead><tbody>
<tr><td>Outer diameter; nominal wall; corrosion allowance</td><td>m</td><td>Synthetic geometry [H]; D/t chosen away from the API RP 1111 branch at D/t = 15.</td></tr>
<tr><td>Fabrication tolerance</td><td>dimensionless</td><td>Implementation default 0.125 [S].</td></tr>
<tr><td>SMYS; SMTS; Young's modulus</td><td>Pa</td><td>Synthetic strengths [H]; modulus at implementation default [S].</td></tr>
<tr><td>Poisson's ratio; fabrication type</td><td>dimensionless</td><td>Implementation defaults [S].</td></tr>
<tr><td>Internal and external pressure</td><td>Pa</td><td>Synthetic, on one common reference [H].</td></tr>
<tr><td>Bending moment; effective tension</td><td>N m; N</td><td>Synthetic, used only for the loaded combined case and the API moment case [H].</td></tr>
<tr><td>Safety class</td><td>-</td><td>medium; selects the implemented gamma_sc [S].</td></tr>
</tbody></table>
<p>Table 1. Input basis. Exact unrounded values follow; suffixes give SI units.</p>
<pre>{escape(json_text(inputs))}</pre>
<h2 id="s4">4. Method and public function inventory</h2>
<p>Walls: t1 = t(1 &minus; f) &minus; c for burst and collapse, and t2 = t &minus; c for propagation and combined loading [S]. With t = {mm(inputs['wall_thickness_m'])} mm, f = 0.125 and c = {mm(inputs['corrosion_allowance_m'])} mm, t1 = {mm(geo['t1_m'])} mm and t2 = {mm(geo['t2_m'])} mm [H].</p>
<p>DNV-ST-F101 strategy, as implemented [S]: f_cb = min(0.96 SMYS, 0.96 SMTS/1.15); p_b = (2 t1/(D &minus; t1))(2/&radic;3) f_cb; U_burst = (p_i &minus; p_e)/(p_b/(&gamma;_sc &gamma;_m &gamma;_inc)), with &gamma;_sc multiplied by 1.03 in safety class low. Collapse: f_y = 0.96 SMYS, p_el = 2E(t1/D)<sup>3</sup>/(1 &minus; &nu;<sup>2</sup>), p_p = 2 f_y &alpha;_fab t1/D, and p_c is the root in (0, min(p_el, p_p)) of (p_c &minus; p_el)(p_c<sup>2</sup> &minus; p_p<sup>2</sup>) = p_c p_el p_p f_0 D/t1, found by bisection to 1 Pa; U = p_e/(p_c/(&gamma;_sc,o &gamma;_m &gamma;_inc)), where &gamma;_sc,o is the safety class factor for limit states other than containment. Propagation: p_pr = 35 f_y &alpha;_fab (t2/D)<sup>2.5</sup>; U = p_e/(p_pr/(&gamma;_sc,o &gamma;_m &gamma;_inc)). Combined: M_p = SMYS &alpha;_fab (D &minus; t2)<sup>2</sup> t2, S_p = SMYS &alpha;_fab &pi;(D &minus; t2) t2, U = &radic;(m<sup>2</sup> + n<sup>2</sup> + q<sup>2</sup>) with m = &gamma;_sc,o &gamma;_m |M|/M_p, n = &gamma;_sc,o &gamma;_m |T|/S_p and q = (p_i &minus; p_e)/p_c, with p_c from the same cubic on t2. The combined form is labelled in the repository as a simplified form not checked against the standard's text [W].</p>
<p>API RP 1111 strategy, as implemented [S]. Burst, on t2: p_b = 0.90(SMYS + SMTS) t2/(D &minus; t2) for D/t2 &gt; 15, otherwise 0.45(SMYS + SMTS) ln(D/(D &minus; 2 t2)); U = (p_i &minus; p_e)/(f_d p_b), with f_d = 0.90 &times; 0.80 in the pipeline zone and 0.75 &times; 0.80 in the riser zone. Collapse and propagation, on the nominal wall t: p_el = 2E(t/D)<sup>3</sup>/(1 &minus; &nu;<sup>2</sup>), p_y = 2 SMYS t/D, p_c = p_el p_y/&radic;(p_el<sup>2</sup> + p_y<sup>2</sup>); U = p_e/(f_c p_c). Propagation: p_pr = 24 SMYS (t/D)<sup>2.4</sup>; U = p_e/(f_p p_pr).</p>
<p><code>perform_analysis</code> takes the maximum utilisation and its check name, and sets <code>is_safe</code> only when that maximum is &le; 1.0 and no nonzero moment or tension is left unevaluated by a pressure-only code [S].</p>
<table><thead><tr><th>Public symbol (wall_thickness.py)</th><th>Inputs and units</th><th>Output and evaluated scope</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p>Table 2. Public classes and analyzer methods, bound to the source by the builder.</p>
<table><thead><tr><th>Strategy / module</th><th>Code</th><th>Checks</th><th>Status</th></tr></thead><tbody>{strategy_rows()}</tbody></table>
<p>Table 3. Registered strategies from <code>CODE_REGISTRY</code>. <code>CodeStrategy</code> is the protocol and <code>register_code</code> the registering decorator [S].</p>
<table><thead><tr><th>Other package module</th><th>Role</th></tr></thead><tbody>{other_module_rows()}</tbody></table>
<p>Table 4. Remaining package modules; inventoried, not evaluated.</p>
<h2 id="s5">5. Worked calculation</h2>
<p>[H] Burst, DNV-ST-F101 form: f_cb = min(0.96 &times; 450, 0.96 &times; 535/1.15) MPa = min(432.000, 446.609) = {mpa(pc['f_cb'])} MPa. p_b = 2 &times; 14.750/(324.000 &minus; 14.750) &times; 1.1547 &times; 432.000 = {mpa(pc['p_b'])} MPa. Design resistance = p_b/(1.138 &times; 1.15 &times; 1.0) = {mpa(pc['p_b_design'])} MPa. U = {mpa(pc["p_net"])}/{mpa(pc['p_b_design'])} = {dnv['checks']['pressure_containment']:.3f}.</p>
<p>[H] Collapse: t1/D = 14.750/324.000; p_el = 2 &times; 207000 &times; (t1/D)<sup>3</sup>/0.91 = {mpa(col['p_el'])} MPa; p_p = 2 &times; 432 &times; 1.00 &times; t1/D = {mpa(col['p_p'])} MPa. Expanding the cubic gives p<sup>3</sup> &minus; p_el p<sup>2</sup> &minus; (p_p<sup>2</sup> + p_el p_p f_0 D/t1) p + p_el p_p<sup>2</sup> = 0; its smallest positive root, from an independent polynomial solver in the test, is {mpa(col['p_c'])} MPa. U = {mpa(col["p_e"])}/({mpa(col['p_c'])}/1.311) = {dnv['checks']['collapse']:.3f}.</p>
<p>[H] Propagation: p_pr = 35 &times; 432 &times; (t2/D)<sup>2.5</sup> = {mpa(prop['p_pr'])} MPa; U = {mpa(col["p_e"])}/({mpa(prop['p_pr'])}/1.311) = {dnv['checks']['propagation_buckling']:.3f}. Combined, loaded: m = 1.311 &times; 100/{comb['M_p'] / 1e3:.3f}, n = 1.311 &times; 500/{comb['S_p'] / 1e3:.3f}, q = {mpa(pc["p_net"])}/{mpa(comb['p_c'])} = {comb['pressure_ratio']:.3f}; U = {dnv_loaded['checks']['combined_loading']:.3f}. With M = T = 0 the combined utilisation reduces to |q| = {comb0['utilisation']:.3f}.</p>
<p>[H] API RP 1111: D/t2 = {ab['d_over_t']:.3f} &gt; 15, so p_b = 0.90 &times; 985 &times; 17.000/307.000 = {mpa(ab['p_b'])} MPa and U = {mpa(pc["p_net"])}/(0.72 p_b) = {api['checks']['burst']:.3f}. p_el = {mpa(ac['p_el'])} MPa, p_y = {mpa(ac['p_y'])} MPa, p_c = {mpa(ac['p_c'])} MPa, U = {mpa(col["p_e"])}/(0.70 p_c) = {api['checks']['collapse']:.3f}. p_pr = 24 &times; 450 &times; (18.000/324.000)<sup>2.4</sup> = {mpa(ap['p_pr'])} MPa, U = {mpa(col["p_e"])}/(0.80 p_pr) = {api['checks']['propagation']:.3f}.</p>
<figure>{figure}<figcaption>Generated DNV-ST-F101 utilisation bars from public API output; dashed line at the implemented criterion U = 1.0 [H, S].</figcaption></figure>
<h2 id="s6">6. Checks</h2>
<p>The dedicated test writes every formula above independently, with the as-implemented factors as literals, and does not call the implementation for expected values. Closed forms use relative tolerance 1e-12 for binary roundoff. The DNV collapse root is solved with <code>numpy.roots</code> and compared within 2 Pa, which covers the 1 Pa bisection stop; dependent utilisations use relative tolerance 1e-7. Decision flags and governing names are compared exactly [T].</p>
<p>Separate checks compare API replay, two clean external rebuilds and committed bytes. Negative controls regenerate a coherent report with a wrong value: the manifest passes and the hand oracle fails. Tampering without regeneration fails the manifest check [T]. These are arithmetic and freshness checks, not physical or standards validation.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>DNV-ST-F101 check</th><th>Design resistance</th><th>[MPa]</th><th>Utilisation [-]</th><th>Basis</th></tr></thead><tbody>{check_rows(dnv, DNV_KEYS)}
<tr><td>combined_loading (M = T = 0)</td><td>root-sum-square</td><td>-</td><td>{dnv['checks']['combined_loading']:.3f}</td><td>[H, S]</td></tr>
<tr><td>combined_loading (M = 100 kN m, T = 500 kN)</td><td>root-sum-square</td><td>-</td><td>{dnv_loaded['checks']['combined_loading']:.3f}</td><td>[H, S]</td></tr></tbody></table>
<p>Table 5. DNV-ST-F101 strategy ({escape(dnv['code_reference'])}). Governing: <code>{escape(dnv['governing_check'])}</code>, maximum {dnv['max_utilisation']:.3f}; <code>is_safe</code> = {dnv['is_safe']} against U &le; 1.0 [S].</p>
<table><thead><tr><th>API RP 1111 check</th><th>Design resistance</th><th>[MPa]</th><th>Utilisation [-]</th><th>Basis</th></tr></thead><tbody>{check_rows(api, API_KEYS)}</tbody></table>
<p>Table 6. API RP 1111 strategy ({escape(api['code_reference'])}). Governing: <code>{escape(api['governing_check'])}</code>, maximum {api['max_utilisation']:.3f}; <code>is_safe</code> = {api['is_safe']} against U &le; 1.0 [S]. With a 100 kN m moment added, the same checks give maximum {api_m['max_utilisation']:.3f} but <code>is_safe</code> = {api_m['is_safe']} and <code>unevaluated_loads</code> = {escape(", ".join(api_m['unevaluated_loads']))}, because this strategy checks pressure only [S].</p>
<table><thead><tr><th>Field</th><th>Value</th><th>Rejected</th><th>Message</th><th>Basis</th></tr></thead><tbody>{domain_rows}</tbody></table>
<p>Table 7. Input-domain probes after the fix; both were accepted or failed with a division error before it [T].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Source</th></tr></thead><tbody>{number_rows}</tbody></table>
<p>Table 8. Numbers and sources. Display values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Limits / NOT_EVALUATED</h2>
<ul><li>Standards conformance: the formulas and factors are reported as implemented [S]. No clause text or table is reproduced and none is checked here; conformance of every form and factor to any edition is NOT_EVALUATED. The API RP 1111 factor values are marked unverified in the source itself.</li>
<li>Open finding F1 (owner decision): <code>DnvStF101Strategy</code> carries edition-specific gamma_SC tables, but every check reads its gamma_SC from <code>DesignFactors</code>, so edition 2007 and 2021 give identical results. Existing tests pin that equality, and the knowledge pack records it as an open item. Which gamma_SC set applies to which limit state is a standards question; no change is made [S, W].</li>
<li>Finding F2 (partly closed by #5182): DNV-ST-F101 collapse and propagation now apply the 0.96 material strength factor. The plastic moment and axial capacities M_p and S_p of the combined check still use plain SMYS; changing them needs a standards decision [S].</li>
<li>Open finding F3: the combined-loading form is a root-sum-square screening form; its pressure term divides the net internal pressure by the characteristic collapse pressure. Its status is held by the linked F101 combined-form review [W].</li>
<li>Finding F4 (partly closed by #5186): the API RP 1111, ASME B31.4 and ASME B31.8 strategies deduct the corrosion allowance in burst, but their collapse and propagation checks still use the nominal wall; the DNV-ST-F101 checks use t1 and t2. Cross-code comparisons of external-pressure checks therefore mix wall bases, and the allowance does not reduce the API and ASME external-pressure capacities [S].</li>
<li>Seven of nine strategies, the sweep, phase, comparison, lookup, report and CLI modules are NOT_EVALUATED here; their own tests are listed in the knowledge pack.</li>
<li>Temperature de-rating, ovality other than the 0.005 default, measured material data, installation and operating load cases and physical validation are NOT_EVALUATED.</li></ul>
<h2 id="s9">9. Way forward</h2>
<p>Finding F1 and the rest of F2 should be settled by the owner against the licensed edition text before either is changed, with value-asserting tests for each change. Finding F4 should be stated in the comparison report output. Before engineering use, the inputs should be replaced by specified pipe, material and load data, and the code forms should be checked against the governing edition by a qualified reviewer.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{escape(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul><li>[H] Independent hand arithmetic in section 5 from the stated synthetic inputs; repeated in the dedicated test without importing implementation constants.</li>
<li>[S] Public package source: calculation baseline <code>{REVIEWED_REVISION}</code>, which holds revisions A to D (D, #6112). The hashes that follow are of the current files, which are the current calculation source, not of the baseline; files that differ from the baseline are marked with the reason, and each package file changed since the reviewed revision also with its SHA-256 there. Docstrings and comments are descriptions of code, not evidence of standards conformance.</li>
<li>[W] Linked repository evidence: pipe-capacity worked example, wall-thickness load-interaction example, module knowledge pack and the F101 combined-form review.</li>
<li>[T] <code>tests/reporting/test_structural_analysis_module_report.py</code> (independent oracle, negative controls, replay, rebuild, manifest and links) and <code>tests/structural/analysis/test_wall_thickness_material_domain.py</code> (input-domain fix). Test outcomes belong to the delivery record; running the builder does not assert a passing test run.</li></ul>
<p>No external source is cited: every number is computed by the builder from the public API, derived by hand above, or marked as implemented or NOT_EVALUATED.</p>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest. Digests are SHA-256 over exact UTF-8 bytes with LF line endings. No runtime timestamps, absolute paths or environment identities enter the evidence.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Wall-thickness code-check module analysis

The [module report](index.html) inventories the public wall-thickness check API
of `structural/analysis` and works one synthetic pipe through the DNV-ST-F101
and API RP 1111 strategies against independent hand arithmetic. Formulas and
factors are reported as implemented; standards conformance is `NOT_EVALUATED`.

Rebuild with normal source imports and caller-selected external scratch:

```sh
PYTHONPATH=src uv run --no-project --with pytest python scripts/reports/build_structural_analysis_module_report.py --scratch "$REPORT_SCRATCH" --output-dir docs/reports/modules/structural_analysis
```

Set `REPORT_SCRATCH` to a writable directory outside the checkout. Both
arguments are required. Only the five small delivery files are written to the
output directory. The builder needs the standard library and the existing
public package, without a solver.

The [results](results.json) keep unrounded inputs and public API outputs.
The [manifest](manifest.json) binds the other delivery files and the exact
source, builder, styles and tests; it excludes itself.
The [change history](changes.json) matches the report revision table.

Run `tests/reporting/test_structural_analysis_module_report.py` with source
imports. Its independent hand calculation is separate from the API replay and
byte-rebuild checks, so coherently regenerated wrong values fail the oracle.
"""


def build(scratch, output_dir):
    """Write deterministic artifacts and bind their actual bytes in a manifest."""
    data = calculate(scratch)
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {
        "index.html": render(data), "results.json": json_text(data),
        "changes.json": json_text(CHANGES), "README.md": README,
    }
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1, "reviewed_source_revision": REVIEWED_REVISION,
        "reviewed_source_revision_role": "calculation baseline of revisions A to D",
        "calculation_source": "The reviewed revision holds the calculation of revisions A to D, including revision D (#6112). The files listed under sources, hashed at the commit that carries this manifest, are the current calculation source; sources_differing_from_baseline lists each hashed file whose bytes differ from the reviewed revision, reviewed_sources holds the package digests at the reviewed revision and changed_since_review lists the package files that differ.",
        "sources_basis": "current bytes at the commit that carries this manifest",
        "sources_differing_from_baseline": DIFFERS_FROM_BASELINE,
        "reviewed_sources": REVIEWED_PACKAGE_DIGESTS,
        "changed_since_review": changed_since_review(),
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "sources": {path: hashlib.sha256((ROOT / path).read_bytes()).hexdigest() for path in SOURCES},
        "artifacts": {name: hashlib.sha256((output_dir / name).read_bytes()).hexdigest() for name in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    """Require explicit calculation scratch and delivery destinations."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--scratch", type=Path, required=True)
    parser.add_argument("--output-dir", type=Path, required=True)
    args = parser.parse_args()
    build(args.scratch, args.output_dir)


if __name__ == "__main__":
    main()
