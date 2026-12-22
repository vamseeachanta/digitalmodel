#!/usr/bin/env python3
"""Generate calculation reports from structured YAML input.

Pipeline: YAML -> Markdown -> HTML (default) or Markdown only.

Usage:
    python3 scripts/reporting/generate_calc_report.py \
        <input.yaml> [--format html|md] [--output <path>]

Inputs: examples/reporting/*.yaml. Schema: config/reporting/calculation-report-schema.yaml.
"""
import argparse
import os
import subprocess
import sys
from html import escape as html_escape
from pathlib import Path

import yaml

# Allow importing sibling modules from the same directory.
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from calc_report_css import FULL_CSS  # noqa: E402
from calc_report_html import (  # noqa: E402
    CHARTJS_CDN, KATEX_AUTO_CDN, KATEX_CSS_CDN, KATEX_JS_CDN,
    build_assumptions_references, build_calculations_card,
    build_changelog_card, build_chart_scripts, build_charts_card,
    build_conclusions_card, build_data_tables_card,
    build_design_basis_card, build_hero,
    output_cells, report_decision,
    build_materials_card, build_methodology_card, build_outputs_card,
    build_scope_card, build_sensitivity_card, build_validation_card,
    build_verification_card, dated_role, person_name, ILLUSTRATIVE_EXAMPLE_LINE,
    printable_status, printable_verification_status, report_signoff,
)

from digitalmodel.common.calculation_sheet import (  # noqa: E402
    SHEET_CSS, front_page, input_cells, numeric,
)

# ── Validation constants ───────────────────────────────────────────────────
VALID_STATUSES = {"draft", "reviewed", "approved"}
METADATA_REQUIRED = {"title", "doc_id", "revision", "date", "status"}
INPUT_REQUIRED = {"name", "symbol", "value", "unit"}
EQUATION_REQUIRED = {"id", "name", "latex", "description"}
OUTPUT_REQUIRED = {"name", "symbol", "value", "unit"}
CHART_REQUIRED = {"id", "title", "type", "x_label", "y_label", "datasets"}
DATASET_REQUIRED = {"label", "data"}
SCOPE_REQUIRED = {"objective", "inclusions", "exclusions"}
DESIGN_BASIS_REQUIRED = {"codes", "design_life"}
MATERIAL_REQUIRED = {"name", "grade", "value", "unit"}
CALCULATION_REQUIRED = {"step", "description"}
SENSITIVITY_REQUIRED = {"parameter", "range", "result"}
VALIDATION_REQUIRED = set()  # all fields optional for backwards compat
VERIFICATION_REQUIRED = {"date", "method"}
CONCLUSIONS_REQUIRED = {"adequacy", "governing_check"}
SOURCE_MODULE_SUFFIXES = {
    ".c",
    ".cc",
    ".cpp",
    ".cs",
    ".go",
    ".java",
    ".js",
    ".jsx",
    ".m",
    ".py",
    ".r",
    ".rs",
    ".ts",
    ".tsx",
}


# ═══════════════════════════════════════════════════════════════════════════
# Validation
# ═══════════════════════════════════════════════════════════════════════════

def _warn_string_roles(meta):
    """Warn once for legacy string roles that cannot carry role dates."""
    for key in ("reviewer", "approver"):
        if isinstance(meta.get(key), str) and meta.get(key).strip():
            print(
                f"Warning: metadata.{key} as a string has no role date; omitting role.",
                file=sys.stderr,
            )


def _repo_root_for_input(source_path):
    """Find the git root for an input file, or None outside a checkout."""
    if source_path is None:
        return None
    path = Path(source_path).resolve().parent
    try:
        result = subprocess.run(
            ["git", "-C", str(path), "rev-parse", "--show-toplevel"],
            check=True,
            capture_output=True,
            text=True,
            env=_git_env(),
        )
    except (OSError, subprocess.CalledProcessError):
        return None
    return Path(result.stdout.strip()).resolve()


def _git_env():
    """Return an environment with inherited git bindings removed."""
    return {
        key: value for key, value in os.environ.items()
        if key not in {"GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR", "GIT_INDEX_FILE"}
    }


def _is_git_tracked(root, rel):
    """Return True when a path is tracked in the input repository index."""
    try:
        subprocess.run(
            ["git", "-C", str(root), "ls-files", "--error-unmatch", "--", rel],
            check=True,
            capture_output=True,
            text=True,
            env=_git_env(),
        )
    except (OSError, subprocess.CalledProcessError):
        return False
    return True


def _validate_computed_by(meta, source_path):
    """Validate metadata.computed_by and return repository-relative paths."""
    if "computed_by" not in meta:
        return []
    value = meta["computed_by"]
    paths = value if isinstance(value, list) else [value]
    root = _repo_root_for_input(source_path)
    if root is None:
        print(
            "Warning: metadata.computed_by not established outside a git checkout.",
            file=sys.stderr,
        )
        return []
    source_resolved = Path(source_path).resolve() if source_path else None
    valid_paths = []
    for item in paths:
        if not isinstance(item, str) or not item.strip():
            raise ValueError(f"metadata.computed_by invalid path: {item}")
        rel = Path(item)
        if rel.is_absolute() or ".." in rel.parts:
            raise ValueError(f"metadata.computed_by invalid path: {item}")
        candidate = (root / rel).resolve()
        try:
            candidate.relative_to(root.resolve())
        except ValueError as exc:
            raise ValueError(f"metadata.computed_by invalid path: {item}") from exc
        if not candidate.is_file():
            raise ValueError(f"metadata.computed_by missing file: {item}")
        if source_resolved is not None and candidate == source_resolved:
            raise ValueError(f"metadata.computed_by invalid path: {item}")
        if candidate.suffix.lower() not in SOURCE_MODULE_SUFFIXES:
            raise ValueError(f"metadata.computed_by invalid path: {item}")
        if not _is_git_tracked(root, item):
            raise ValueError(f"metadata.computed_by untracked path: {item}")
        valid_paths.append(item)
    return valid_paths


def load_and_validate(data, source_path=None):
    """Validate a calculation data dict against the schema.

    Returns the validated data dict with internal rendering keys added.
    Raises ValueError if required fields are missing or invalid.
    """
    if not isinstance(data, dict):
        raise ValueError("Input must be a dict")

    if "metadata" not in data:
        raise ValueError("Missing required section: metadata")
    meta = data["metadata"]
    _warn_string_roles(meta)
    data["_computed_by"] = _validate_computed_by(meta, source_path)
    for field in METADATA_REQUIRED:
        if field not in meta:
            raise ValueError(f"Missing required metadata field: {field}")
    if meta["status"] not in VALID_STATUSES:
        raise ValueError(
            f"Invalid status '{meta['status']}'; must be one of {VALID_STATUSES}"
        )

    if "inputs" not in data or not data["inputs"]:
        raise ValueError("Missing or empty required section: inputs")
    for i, inp in enumerate(data["inputs"]):
        for field in INPUT_REQUIRED:
            if field not in inp:
                raise ValueError(f"Input #{i+1} missing required field: {field}")

    if "methodology" not in data:
        raise ValueError("Missing required section: methodology")
    meth = data["methodology"]
    for field in ("description", "standard", "equations"):
        if field not in meth:
            raise ValueError(f"Missing required methodology field: {field}")
    for j, eq in enumerate(meth["equations"]):
        for field in EQUATION_REQUIRED:
            if field not in eq:
                raise ValueError(f"Equation #{j+1} missing required field: {field}")

    if "outputs" not in data or not data["outputs"]:
        raise ValueError("Missing or empty required section: outputs")
    for k, out in enumerate(data["outputs"]):
        for field in OUTPUT_REQUIRED:
            if field not in out:
                raise ValueError(f"Output #{k+1} missing required field: {field}")

    # ── Optional v2 sections ─────────────────────────────────────────────
    if "scope" in data:
        for field in SCOPE_REQUIRED:
            if field not in data["scope"]:
                raise ValueError(f"Scope missing required field: {field}")

    if "design_basis" in data:
        for field in DESIGN_BASIS_REQUIRED:
            if field not in data["design_basis"]:
                raise ValueError(
                    f"Design basis missing required field: {field}"
                )

    if "materials" in data:
        for m, mat in enumerate(data["materials"]):
            for field in MATERIAL_REQUIRED:
                if field not in mat:
                    raise ValueError(
                        f"Material #{m+1} missing required field: {field}"
                    )

    if "calculations" in data:
        for c, calc in enumerate(data["calculations"]):
            for field in CALCULATION_REQUIRED:
                if field not in calc:
                    raise ValueError(
                        f"Calculation #{c+1} missing required field: {field}"
                    )

    if "sensitivity" in data:
        for s, sens in enumerate(data["sensitivity"]):
            for field in SENSITIVITY_REQUIRED:
                if field not in sens:
                    raise ValueError(
                        f"Sensitivity #{s+1} missing required field: {field}"
                    )

    if "validation" in data:
        for field in VALIDATION_REQUIRED:
            if field not in data["validation"]:
                raise ValueError(
                    f"Validation missing required field: {field}"
                )

    if "verification" in data:
        for field in VERIFICATION_REQUIRED:
            if field not in data["verification"]:
                raise ValueError(
                    f"Verification missing required field: {field}"
                )

    if "conclusions" in data:
        for field in CONCLUSIONS_REQUIRED:
            if field not in data["conclusions"]:
                raise ValueError(
                    f"Conclusions missing required field: {field}"
                )

        conclusions = data["conclusions"]
        ratios = conclusions.get("code_utilisations", {})
        if not isinstance(ratios, dict) or any(
            not isinstance(code, str) or not code.strip() or
            (ratio is not None and not numeric(ratio)) for code, ratio in ratios.items()
        ):
            raise ValueError("code_utilisations requires a number or null per code")
        if conclusions.get("utilisation") is not None and not numeric(conclusions["utilisation"]):
            raise ValueError("utilisation requires a number or null")

    if "charts" in data:
        for c, chart in enumerate(data["charts"]):
            for field in CHART_REQUIRED:
                if field not in chart:
                    raise ValueError(f"Chart #{c+1} missing required field: {field}")
            for d, ds in enumerate(chart["datasets"]):
                for field in DATASET_REQUIRED:
                    if field not in ds:
                        raise ValueError(
                            f"Chart #{c+1} dataset #{d+1} missing: {field}"
                        )

    report_signoff(meta, data["inputs"], data.get("verification"))
    return data


# ═══════════════════════════════════════════════════════════════════════════
# Markdown Generation
# ═══════════════════════════════════════════════════════════════════════════

def _md_table(headers, rows):
    """Build a Markdown table from headers and row lists."""
    lines = ["| " + " | ".join(headers) + " |"]
    lines.append("| " + " | ".join("---" for _ in headers) + " |")
    for row in rows:
        lines.append("| " + " | ".join(str(c) for c in row) + " |")
    return "\n".join(lines)


def render_markdown(data):
    """Render validated calculation data to Markdown with LaTeX math."""
    meta = data["metadata"]
    lines = []

    # Title block
    lines.append(f"# {meta['title']}")
    if not data.get("_computed_by"):
        lines.append(ILLUSTRATIVE_EXAMPLE_LINE)
    parts = [f"**{meta['doc_id']}**", f"Rev {meta['revision']}", meta["date"]]
    author = person_name(meta.get("author"))
    if author:
        parts.append(f"Author: {author}")
    for key, label in (("reviewer", "Reviewer"), ("approver", "Approver")):
        role = dated_role(meta.get(key))
        if role:
            parts.append(f"{label}: {role['name']} ({role['date']})")
    lines.append(" | ".join(parts))
    signoff = report_signoff(meta, data["inputs"], data.get("verification"))
    for label, value in signoff.markdown_rows():
        lines.append(f"**{label}:** {value}  ")
    status = printable_status(meta)
    if status:
        lines.append(f"\n**Status:** {status.upper()}")
    elif meta.get("status") in {"reviewed", "approved"}:
        print(
            "Warning: metadata.status omitted because its role is not printable.",
            file=sys.stderr,
        )
    if meta.get("project"):
        lines.append(f"**Project:** {meta['project']}")
    std = data.get("methodology", {}).get("standard", "")
    if std:
        lines.append(f"**Standard:** {std}")
    lines.append("")

    decision = report_decision(data)
    lines.append(" · ".join(f"**{key}** {value}" for key, value in decision.fields().items()))
    if spread := decision.spread():
        lines.append(f"\n{spread}")
    lines.append("")

    # Scope (v2 optional)
    if data.get("scope"):
        scope = data["scope"]
        lines.append("## Scope")
        lines.append(f"**Objective:** {scope['objective']}")
        lines.append("\n**Inclusions:**\n")
        for item in scope["inclusions"]:
            lines.append(f"- {item}")
        lines.append("\n**Exclusions:**\n")
        for item in scope["exclusions"]:
            lines.append(f"- {item}")
        if scope.get("limitations"):
            lines.append(f"\n**Limitations:** {scope['limitations']}")
        if scope.get("validity_range"):
            lines.append(f"\n**Validity Range:** {scope['validity_range']}")
        lines.append("")

    # Design Basis (v2 optional)
    if data.get("design_basis"):
        db = data["design_basis"]
        lines.append("## Design Basis")
        if db["codes"] and isinstance(db["codes"][0], dict):
            code_rows = []
            for c in db["codes"]:
                code_rows.append([
                    c["code"], str(c["edition"]), c.get("clause", "\u2014")
                ])
            lines.append(_md_table(["Code", "Edition", "Clause"], code_rows))
        else:
            for c in db["codes"]:
                lines.append(f"- {c}")
        lines.append(f"\n**Design Life:** {db['design_life']}")
        if db.get("safety_class"):
            lines.append(f"\n**Safety Class:** {db['safety_class']}")
        if db.get("load_combinations"):
            lines.append("\n**Load Combinations:**\n")
            for lc in db["load_combinations"]:
                lines.append(f"- {lc}")
        if db.get("environment"):
            lines.append(f"\n**Environment:** {db['environment']}")
        lines.append("")

    # Inputs
    lines.append("## Inputs")
    rows = []
    for inp in data["inputs"]:
        name, symbol, value, unit, source = input_cells(inp)
        rows.append([name, f"${symbol}$", value, unit, source])
    lines.append(_md_table(["Name", "Symbol", "Value", "Unit", "Source"], rows))
    lines.append("")

    # Materials (v2 optional)
    if data.get("materials"):
        lines.append("## Materials")
        mat_rows = []
        for mat in data["materials"]:
            mat_rows.append([
                mat["name"], str(mat["grade"]), *input_cells(mat)[2:],
                str(mat.get("partial_factor", "\u2014")),
            ])
        lines.append(_md_table(
            ["Name", "Grade", "Value", "Unit", "Source", "Partial Factor"],
            mat_rows,
        ))
        lines.append("")

    # Methodology
    meth = data["methodology"]
    lines.append("## Methodology")
    lines.append(meth["description"].strip())
    lines.append("")
    for eq in meth["equations"]:
        lines.append(f"### Equation {eq['id']}: {eq['name']}")
        lines.append(f"\n$${eq['latex']}$$\n")
        lines.append(eq["description"])
        if eq.get("variables"):
            lines.append("\n**Variables:**\n")
            for var in eq["variables"]:
                unit = f" [{var['unit']}]" if var.get("unit") else ""
                lines.append(f"- ${var['symbol']}$ \u2014 {var['description']}{unit}")
        lines.append("")

    # Calculations (v2 optional)
    if data.get("calculations"):
        lines.append("## Calculations")
        for calc in data["calculations"]:
            lines.append(f"### Step {calc['step']}: {calc['description']}")
            if calc.get("detail"):
                lines.append(f"\n{calc['detail']}")
            if calc.get("code_clause"):
                lines.append(f"\n*Ref: {calc['code_clause']}*")
            if calc.get("intermediate_results"):
                lines.append("\n**Intermediate Results:**\n")
                for ir in calc["intermediate_results"]:
                    unit = ir.get("unit", "")
                    lines.append(f"- {ir['name']} = {ir['value']} {unit}")
            lines.append("")

    # Outputs
    lines.append("## Outputs")
    rows = []
    for out in data["outputs"]:
        pf = str(out.get("pass_fail")).upper()
        value, unit, limit = output_cells(out)
        rows.append([out["name"], f"${out['symbol']}$", value, unit,
                     pf if pf in ("PASS", "FAIL") else "—", limit])
    lines.append(_md_table(
        ["Name", "Symbol", "Value", "Unit", "Status", "Limit"], rows))
    lines.append("")

    # Sensitivity (v2 optional)
    if data.get("sensitivity"):
        lines.append("## Sensitivity")
        sens_rows = []
        for s in data["sensitivity"]:
            sens_rows.append([s["parameter"], str(s["range"]), str(s["result"])])
        lines.append(_md_table(["Parameter", "Range", "Result"], sens_rows))
        lines.append("")

    # Validation (v2 optional)
    if data.get("validation"):
        val = data["validation"]
        lines.append("## Validation")
        if val.get("method"):
            lines.append(f"**Method:** {val['method']}")
        if val.get("test_file"):
            lines.append(f"\n**Test File:** `{val['test_file']}`")
        if val.get("test_count"):
            lines.append(f"\n**Test Count:** {val['test_count']}")
        if val.get("test_categories"):
            lines.append("\n**Test Categories:**\n")
            for cat in val["test_categories"]:
                lines.append(f"- {cat}")
        if val.get("benchmark_source"):
            lines.append(f"\n**Benchmark Source:** {val['benchmark_source']}")
        lines.append("")

    # Verification (v2 optional)
    if data.get("verification"):
        ver = data["verification"]
        lines.append("## Verification")
        checker = dated_role(ver.get("checker"), ver.get("date"))
        if checker:
            lines.append(f"**Checker:** {checker['name']} ({checker['date']})")
        lines.append(f"\n**Date:** {ver['date']}")
        lines.append(f"\n**Method:** {ver['method']}")
        if ver.get("findings"):
            lines.append(f"\n**Findings:** {ver['findings']}")
        status = printable_verification_status(ver)
        if status:
            lines.append(f"\n**Status:** {status}")
        elif ver.get("status"):
            print(
                "Warning: verification.status omitted because checker is not printable.",
                file=sys.stderr,
            )
        lines.append("")

    # Conclusions (v2 optional)
    if data.get("conclusions"):
        conc = data["conclusions"]
        lines.append("## Conclusions")
        lines.append(f"**Adequacy:** {conc['adequacy']}")
        lines.append(f"\n**Governing Check:** {conc['governing_check']}")
        if conc.get("recommendations"):
            lines.append("\n**Recommendations:**\n")
            for rec in conc["recommendations"]:
                lines.append(f"- {rec}")
        if conc.get("compliance_statement"):
            lines.append(f"\n**Compliance:** {conc['compliance_statement']}")
        lines.append("")

    # Assumptions
    if data.get("assumptions"):
        lines.append("## Assumptions")
        for i, a in enumerate(data["assumptions"], 1):
            lines.append(f"{i}. {a}")
        lines.append("")

    # References
    references = list(data.get("references", []))
    if references:
        lines.append("## References")
        for i, r in enumerate(references, 1):
            lines.append(f"{i}. {r}")
        lines.append("")

    # Change Log
    if meta.get("change_log"):
        lines.append("## Change Log")
        rows = [[cl["rev"], cl["date"], cl["description"]]
                for cl in meta["change_log"]]
        lines.append(_md_table(["Rev", "Date", "Description"], rows))
        lines.append("")

    return "\n".join(lines)


# ═══════════════════════════════════════════════════════════════════════════
# HTML Generation (delegates to calc_report_html)
# ═══════════════════════════════════════════════════════════════════════════

def render_html(data, markdown_str):
    """Render validated data to a complete HTML document."""
    meta = data["metadata"]
    standard = data["methodology"]["standard"]
    charts = data.get("charts", [])

    hero = build_hero(
        meta, standard, show_notice=not data.get("_computed_by"),
        inputs=data["inputs"], verification=data.get("verification"),
    )
    scope_card = build_scope_card(data["scope"]) if data.get("scope") else ""
    design_basis_card = (
        build_design_basis_card(data["design_basis"])
        if data.get("design_basis") else ""
    )
    overview = []
    if data.get("scope"):
        overview.append(f'Scope · {data["scope"]["objective"]}')
    if data.get("design_basis"):
        overview.append(f'Design Basis · {standard}')
    sheet = front_page(report_decision(data), data["inputs"], "  |  ".join(overview))
    materials_card = (
        build_materials_card(data["materials"])
        if data.get("materials") else ""
    )
    meth_card = build_methodology_card(data["methodology"])
    calculations_card = (
        build_calculations_card(data["calculations"])
        if data.get("calculations") else ""
    )
    outputs_card = build_outputs_card(data["outputs"])
    sensitivity_card = (
        build_sensitivity_card(data["sensitivity"])
        if data.get("sensitivity") else ""
    )
    validation_card = (
        build_validation_card(data["validation"])
        if data.get("validation") else ""
    )
    verification_card = (
        build_verification_card(data["verification"])
        if data.get("verification") else ""
    )
    conclusions_card = (
        build_conclusions_card(data["conclusions"])
        if data.get("conclusions") else ""
    )
    charts_card = build_charts_card(charts)
    data_tables_card = build_data_tables_card(data.get("data_tables", []))
    assumptions_refs = build_assumptions_references(data)
    changelog = build_changelog_card(meta.get("change_log", []))

    chartjs_link = ""
    chart_init = ""
    if charts:
        chartjs_link = f'<script src="{CHARTJS_CDN}"></script>'
        chart_init = (
            "<script>\n"
            "document.addEventListener('DOMContentLoaded', function() {\n"
            f"{build_chart_scripts(charts)}\n"
            "});\n</script>"
        )

    return f"""\
<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width,initial-scale=1">
<title>{html_escape(meta['title'])} \u2014 {html_escape(meta['doc_id'])}</title>
<link rel="stylesheet" href="{KATEX_CSS_CDN}">
<script src="{KATEX_JS_CDN}"></script>
<script src="{KATEX_AUTO_CDN}"></script>
{chartjs_link}
<style>
{FULL_CSS}
{SHEET_CSS}
</style>
</head>
<body>

{hero}

<div class="content">
{sheet}

{scope_card}

{design_basis_card}

{materials_card}

{meth_card}

{calculations_card}

{outputs_card}

{sensitivity_card}

{validation_card}

{verification_card}

{conclusions_card}

{charts_card}

{data_tables_card}

{assumptions_refs}

{changelog}

<div class="report-footer">
  Generated by calculation-report skill &middot; {html_escape(meta['doc_id'])} Rev {meta['revision']}
</div>
</div>

<script>
document.addEventListener("DOMContentLoaded", function() {{
  renderMathInElement(document.body, {{
    delimiters: [
      {{left: "$$", right: "$$", display: true}},
      {{left: "$", right: "$", display: false}}
    ],
    throwOnError: false
  }});
}});
</script>
{chart_init}
</body>
</html>"""


# ═══════════════════════════════════════════════════════════════════════════
# Entry Points
# ═══════════════════════════════════════════════════════════════════════════

def generate_report(yaml_path, fmt="html", output_path=None):
    """Generate a report from a YAML file."""
    with open(yaml_path, encoding="utf-8") as f:
        data = yaml.safe_load(f)

    data = load_and_validate(data, source_path=yaml_path)
    md = render_markdown(data)

    if output_path is None:
        stem = Path(yaml_path).stem
        ext = ".html" if fmt == "html" else ".md"
        output_path = str(Path(yaml_path).parent / (stem + ext))

    if fmt == "md":
        with open(output_path, "w", encoding="utf-8") as f:
            f.write(md)
    else:
        html = render_html(data, md)
        with open(output_path, "w", encoding="utf-8") as f:
            f.write(html)

    return output_path


def main():
    parser = argparse.ArgumentParser(
        description="Generate calculation reports from YAML."
    )
    parser.add_argument("input", help="Path to input YAML file")
    parser.add_argument(
        "--format", choices=["html", "md"], default="html",
        help="Output format (default: html)"
    )
    parser.add_argument("--output", help="Output file path (default: next to input)")
    args = parser.parse_args()

    if not os.path.exists(args.input):
        print(f"Error: {args.input} not found", file=sys.stderr)
        sys.exit(1)

    out = generate_report(args.input, fmt=args.format, output_path=args.output)
    print(f"Generated: {out}")


if __name__ == "__main__":
    main()
