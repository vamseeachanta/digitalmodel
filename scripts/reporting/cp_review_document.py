"""Portfolio-only review presentation; never changes shared templates or results."""
from __future__ import annotations

import hashlib
import json
import numbers
import re
from pathlib import Path
from typing import Any

from digitalmodel.reporting.engine import render_html
from digitalmodel.reporting.spec import ReportSpec, Section, StatusBlock, TextBlock

STANDARD_REVISION = "c955b86159acc4f9e9f5964690c24dd1411e5b48"
SECTION_TITLES = (
    "Executive Summary", "Introduction", "Design Data", "Analysis Methodology",
    "Detailed Results", "Key Findings", "Limitations", "Recommendations",
    "References", "Acronyms and Symbols",
)
DECISIONS = {"pending", "accept", "revise", "reject"}
_CONFIG = re.compile(r'<script id="cp-review-config" type="application/json">(.*?)</script>', re.S)


DATA_BASIS = {
    "synthetic": "Worked example on synthetic data, not client work.",
    "published-geometry": ("Worked example on published geometry with synthetic cathodic "
                           "protection inputs, not client work."),
}
_USE_STATUS = ("Use status: approved for client use subject to an engineer-of-record "
               "check of this deliverable.")
_PUBLIC_USE_STATUS = "Use status: worked example only; not for design use."


def _public_control(spec: ReportSpec) -> None:
    document = spec.document
    histories = document.revision_history
    if not histories or any("worked example" not in row.description.lower()
                            for row in histories):
        raise ValueError("Every revision must identify a worked example")
    signoffs = [document.checked_by, document.approved_by]
    signoffs.extend(value for row in histories for value in (row.checked, row.approved))
    if any(value.strip().lower() not in {"", "pending", "not assigned"} for value in signoffs):
        raise ValueError("Review portfolio must not carry completed human signoffs")


def _public_use_status(spec: ReportSpec) -> None:
    """Retain independent validation requirements in the presentation copy."""
    def public(text: str) -> str:
        text = re.sub(r"; install (?=\d+ anodes \(B401 )", "; calculated requirement of ", text)
        return text.replace(_USE_STATUS, _PUBLIC_USE_STATUS).replace(
            "not for client use", "not for design use"
        )

    for section in [*spec.sections, *spec.appendices]:
        for block in section.blocks:
            if isinstance(block, StatusBlock):
                block.detail = public(block.detail)
            elif isinstance(block, TextBlock):
                block.markdown = public(block.markdown)


def _count(value: Any) -> int | None:
    """Return an integer anode count; refuse bools, floats, NaN and text."""
    if isinstance(value, numbers.Integral) and not isinstance(value, bool) and value >= 0:
        return int(value)
    return None


_FLAT_CHECKS = (("count_by_initial_current", "initial current-output"),
                ("count_by_final_current", "final current-output"),
                ("count_by_mass", "anode-mass"))


def _flat_change(check: dict[str, Any]) -> str | None:
    needed = _count(check.get("recommended_anode_count"))
    installed = _count(check.get("anode_count"))
    if check.get("adequate") is not False or needed is None or installed is None \
            or installed < 1 or needed <= installed:
        return None
    governing = []
    for key, label in _FLAT_CHECKS:
        count = _count(check.get(key))
        if count is None or count > needed:
            return None
        if count == needed:
            governing.append(label)
    if not governing:
        return None
    warning = check.get("final_geometry_warning")
    lead = "The calculation gives" if warning else "Use at least"
    text = f"{lead} {needed} anodes instead of {installed} ({needed - installed} more). "
    action = (" Resolve the anode mass and geometry discrepancy and rerun the calculation "
              "before selecting a count." if warning else
              " Rerun the calculation to confirm any other arrangement.")
    if governing == ["anode-mass"]:
        return text + "The anode-mass check sets this count." + action
    current = [label for label in governing if label != "anode-mass"]
    names = " and ".join(label.replace(" current-output", "") for label in current)
    verb = "check sets" if len(current) == 1 else "checks set"
    tail = "" if "anode-mass" in governing else ", not the anode mass"
    return text + f"The {names} current-output {verb} this count{tail}." + action


def _record(value: Any) -> dict[str, Any]:
    return value if isinstance(value, dict) else {}


def _governing(status: dict[str, Any]) -> str:
    """Name the governing check from the verdict record, or say none is named."""
    reason = status.get("reason")
    parts = [f"{key.replace('_', ' ')} {status[key]}"
             for key in ("governing_case", "governing_component")
             if isinstance(status.get(key), str) and status[key].strip()]
    reason = reason if isinstance(reason, str) and reason.strip() else ""
    if reason and parts:
        named = f"{reason} ({', '.join(parts)})"
    else:
        named = reason or ", ".join(parts)
    return (f"The governing check is: {named}." if named else
            "The calculation records name no governing check.")


def _phase_failures(results: dict[str, Any]) -> list[str]:
    """List each life-phase family whose output check fails or that needs anodes."""
    phases = _record(results.get("riser_base_assessment")).get("phases")
    found = []
    for phase in phases if isinstance(phases, list) else []:
        if not isinstance(phase, dict) or not isinstance(phase.get("families"), dict):
            continue
        for name, family in sorted(phase["families"].items()):
            if not isinstance(family, dict):
                continue
            checks = _record(family.get("output_checks"))
            failed = sorted(k.replace("_", " ") for k, v in checks.items()
                            if isinstance(v, dict) and v.get("result") == "FAIL")
            extra = _count(family.get("additional_anode_count"))
            if failed or (extra is not None and extra > 0):
                found.append(f"{phase.get('name', 'unnamed')} phase, {name} family"
                             + (f" ({' and '.join(failed)} fail)" if failed else ""))
    return found


def _family_change(check: dict[str, Any], results: dict[str, Any]) -> str | None:
    """Name the governing check for a family-shaped design; publish no count.

    The family counts are each family checked on its own. A component share or a
    life phase can still fail with them, so they are not a replacement design.
    """
    families = check.get("families")
    if not isinstance(families, dict) or not families:
        return None
    text = _governing(_record(results.get("status")))
    phases = _phase_failures(results)
    if phases:
        text += " Failing life-phase checks: " + "; ".join(phases) + "."
    return (text + " This report does not derive a replacement arrangement: each anode "
            "family is checked separately, and so are component shares and life phases "
            "where the case has them; the per-family counts in the records do not show that every check passes. "
            "See the family, component and phase records in the calculation "
            "appendices, revise the arrangement and rerun the calculation.")


def _passed(checks: Any) -> bool:
    """Family checks may nest individual check verdicts."""
    if isinstance(checks, dict):
        return bool(checks) and all(_passed(value) for value in checks.values())
    return checks is True


def _verification_passed(check: dict[str, Any]) -> bool:
    if "adequate" not in check and "result" not in check:
        return False
    flags = ("adequate", "mass_meets_requirement", "initial_meets_demand", "final_meets_demand")
    return (all(check.get(key, True) is True for key in flags)
            and check.get("result", "PASS") == "PASS"
            and _passed(check.get("checks", True)))


def _recommendation(results: dict[str, Any], *, report_failed: bool = False) -> str:
    """State the design change from the calculated counts; never invent one."""
    results = _record(results)
    status = _record(results.get("status"))
    verdict = status.get("result")
    check = _record(results.get("current_output_verification"))
    if verdict == "PASS":
        if (report_failed or not _passed(status.get("checks", True))
                or ("current_output_verification" in results and not _verification_passed(check))
                or _phase_failures(results)):
            return ("Design adequacy is not established. Resolve failed or unevaluated "
                    "checks before relying on the overall PASS.")
        return "No design change is needed for this worked example."
    if verdict != "FAIL":
        return ("Design adequacy is not established; the calculation records give no PASS "
                "or FAIL verdict. Rerun the calculation before drawing a conclusion.")
    change = _family_change(check, results) if "families" in check else _flat_change(check)
    return change or ("A case-specific design change is not established. The records do "
                      "not support a replacement count. Review the checks and rerun the calculation.")


def _sections(spec: ReportSpec, label: str, recommendation: str) -> list[Section]:
    source_links = "\n".join(f"- [{s.title}](#{s.key})" for s in spec.sections)
    findings = _findings(spec)
    texts = (
        f"{label} No engineering acceptance is implied.\n\n" + findings
        + f"\n\nRecommendation: {recommendation}",
        f"{label} It shows how the repository calculation runs and reports. It is not "
        "a design for a real structure or an installation instruction.",
        "The complete input echo and original design-basis tables below preserve the "
        "calculation inputs. Reproduction files are supplied alongside this report.",
        "The existing CP calculation produces the results; this presentation layer "
        "changes no numbers. Method notes and citations are in the calculation appendices.",
        "The original numerical tables, status records and figures are retained in the "
        "following keyed calculation appendices:\n\n" + source_links,
        _findings(spec, numbered=True) + "\n\nA failed arrangement remains FAIL. Comparator "
        "class: source analytical criterion. Independent validation and numerical "
        "uncertainty bounds are not supplied; plausibility verdict: not evaluated.",
        "The inputs are illustrative and are not qualified for a real structure. "
        "Independent engineering review has not been done. Desktop, mobile and print "
        "layout review is deferred by the owner. Other limitations are in the source records.",
        recommendation + " Comments and open decisions go in the matching JSON sidecar.",
        "Standards citations, edition labels and source provenance below remain the "
        "calculation basis. Presentation standard: proposed engineering reporting "
        f"conventions, revision `{STANDARD_REVISION}` (proposed).",
        "CP: cathodic protection. PASS/FAIL: satisfaction of the specified calculation "
        "checks, not engineering acceptance. A: ampere; kg: kilogram; m: metre; "
        "yr: year. Table units remain explicit in source records.",
    )
    return [Section(key=f"review-{i}", title=title, blocks=[TextBlock(markdown=text)])
            for i, (title, text) in enumerate(zip(SECTION_TITLES, texts), 1)]


def _findings(spec: ReportSpec, *, numbered: bool = False) -> str:
    findings: list[str] = []
    for section in spec.sections:
        for block in section.blocks:
            if isinstance(block, StatusBlock):
                prefix = f"## 6.{len(findings) + 1} {block.label}\n\n" if numbered else "- "
                findings.append(f"{prefix}{block.label}: {block.status}. {block.detail} "
                                f"Governing case: {block.governing_case or 'not specified'}. "
                                f"[Calculation evidence](#{section.key}).")
    return "\n\n".join(findings) or "No quantitative adequacy verdict is supplied by this adapter."


def _result_cards(spec: ReportSpec) -> list[Section]:
    cards = []
    for section in spec.sections:
        for index, block in enumerate(section.blocks):
            if not isinstance(block, StatusBlock):
                continue
            text = (f"Observed source verdict: {block.status}. Evidence: {block.detail}\n\n"
                    f"Governing case: {block.governing_case or 'not specified'}. "
                    f"[Source record](#{section.key}). Comparator class: source analytical "
                    "criterion; criterion values remain in the original check table. "
                    "No additional independent tolerance was supplied or selected.\n\n"
                    "Physical expectation: the qualified physical arrangement should "
                    "satisfy the declared check. Plausibility verdict: not evaluated; "
                    "independent comparator evidence is not supplied. Review focus: "
                    "check criterion applicability, assumptions and governing evidence. "
                    "Preparer recommendation: retain reported failures and use restrictions "
                    "until independently resolved. Reviewer assignment and decision: pending.")
            cards.append(Section(key=f"result-{section.key}-{index}",
                                 title=f"Result review: {block.label}",
                                 blocks=[TextBlock(markdown=text)]))
    return cards


def _review_controls() -> str:
    return '''<section id="cp-review-ui" aria-label="Report comments">
<h2>Review comments</h2><p>Select this HTML and load its matching JSON sidecar.
Re-select the HTML before each Save or Copy. Files remain on your computer.</p>
<label>Current HTML <input id="cp-html" type="file" accept=".html"></label>
<label>Load comments <input id="cp-load" type="file" accept=".json"></label>
<label>Reviewer <input id="cp-reviewer" maxlength="120"></label>
<label>Section <select id="cp-section"></select></label>
<button id="cp-quote" type="button">Capture selected report text</button>
<label>Quoted text <textarea id="cp-quoted" maxlength="10000" readonly></textarea></label>
<label>Decision <select id="cp-decision"><option>pending</option><option>accept</option>
<option>revise</option><option>reject</option></select></label>
<label>Comment <textarea id="cp-comment" maxlength="10000"></textarea></label>
<label>Disposition <select id="cp-disposition"><option>requiring a decision</option>
<option>incorporated</option><option>deferred</option></select></label>
<label>Disposition reason <input id="cp-reason" maxlength="2000"></label>
<button id="cp-add" type="button">Record comment and decision</button>
<button id="cp-save" type="button">Save JSON</button>
<button id="cp-copy" type="button">Copy JSON</button>
<p>Save As is used where supported; otherwise Save uses your browser's Downloads
destination. Re-load the saved JSON to verify the durable copy.</p>
<p id="cp-message" role="status">Not bound to a report file.</p>
<pre id="cp-preview"></pre></section>'''


def render_review(spec: ReportSpec, case_id: str, *, data_basis: str,
                  results: dict[str, Any]) -> str:
    """Render ten worked-example sections and preserve original evidence as appendices."""
    if not re.fullmatch(r"[A-Z][A-Z0-9_-]{0,39}", case_id):
        raise ValueError("case_id must be a bounded public identifier")
    if data_basis not in DATA_BASIS:
        raise ValueError("unknown data basis; label it synthetic or published-geometry")
    _public_control(spec)
    source = spec.model_copy(deep=True)
    _public_use_status(source)
    revised = source.model_copy(deep=True)
    failed = any(isinstance(block, StatusBlock) and block.status == "FAIL"
                 for section in [*source.sections, *source.appendices] for block in section.blocks)
    revised.sections = _sections(source, DATA_BASIS[data_basis],
                                 _recommendation(results, report_failed=failed))
    revised.appendices = [*source.sections, *source.appendices, *_result_cards(source)]
    reserved = {s.key for s in revised.sections}
    if any(s.key in reserved for s in revised.appendices):
        raise ValueError("Source section collides with review section IDs")
    rendered = render_html(revised, pdf_status="not generated; manual print review deferred")
    config = {"report_id": case_id, "revision": spec.document.revision,
              "sections": [{"id": s.key, "title": s.title}
                           for s in [*revised.sections, *revised.appendices]]}
    css = '''<style id="cp-review-layout">body.doc{min-width:0;width:100%}
    .wrap,main,section{min-width:0;max-width:100%;box-sizing:border-box}
    .tbl-wrap{max-width:100%;overflow-x:auto}#cp-review-ui{padding:24px;overflow-wrap:anywhere}
    #cp-review-ui label{display:block;margin:10px 0}#cp-review-ui pre{white-space:pre-wrap}
    #cp-review-ui input,#cp-review-ui select,#cp-review-ui textarea{max-width:100%}
    @media print{#cp-review-ui{display:none}.tbl-wrap{overflow:visible}}
    </style>'''
    core = rendered.replace("</head>", css + "</head>")
    config["content_sha256"] = hashlib.sha256(core.encode("utf-8")).hexdigest()
    encoded = json.dumps(config, ensure_ascii=True).replace("<", "\\u003c")
    script = Path(__file__).with_name("cp_review_ui.js").read_text(encoding="utf-8")
    controls = ('<!--CP_REVIEW_START-->' + _review_controls() +
                '<script id="cp-review-config" type="application/json">' + encoded +
                f'</script><script>{script}</script><!--CP_REVIEW_END-->')
    return core.replace("</body>", controls + "</body>")


def _config(html: str) -> dict[str, Any]:
    match = _CONFIG.search(html)
    if match is None:
        raise ValueError("Missing review configuration")
    return dict(json.loads(match.group(1)))


def comment_seed(html: str, case_id: str, revision: str) -> dict[str, Any]:
    """Bind a fresh pending review to the exact emitted UTF-8 HTML bytes."""
    config = _config(html)
    if (case_id, revision) != (config["report_id"], config["revision"]):
        raise ValueError("Report identity or revision mismatch")
    return {"schema_version": 1, "report_id": case_id, "revision": revision,
            "report_sha256": hashlib.sha256(html.encode("utf-8")).hexdigest(),
            "standard_revision": STANDARD_REVISION, "reviewer_assignment": "pending",
            "visual_review": "deferred by the owner", "comments": [], "prior_rounds": [],
            "decision_conflicts": [],
            "results": [{"id": section["id"], "decision": "pending"}
                        for section in config["sections"]]}


def validate_comments(html: str, sidecar: dict[str, Any]) -> None:
    """Reject stale/misbound sidecars and malformed review records."""
    config = _config(html)
    for key in ("report_id", "revision"):
        if sidecar.get(key) != config[key]:
            raise ValueError(f"Review {key} mismatch")
    if sidecar.get("report_sha256") != hashlib.sha256(html.encode("utf-8")).hexdigest():
        raise ValueError("Review HTML digest mismatch")
    if sidecar.get("schema_version") != 1 or sidecar.get("standard_revision") != STANDARD_REVISION:
        raise ValueError("Unknown review schema or standard revision")
    expected = {section["id"] for section in config["sections"]}
    rows = sidecar.get("results")
    if not isinstance(rows, list) or len(rows) != len(expected):
        raise ValueError("Review results do not cover all sections")
    if any(not isinstance(row, dict) or row.get("decision") not in DECISIONS for row in rows):
        raise ValueError("Invalid review decision")
    if {row.get("id") for row in rows} != expected:
        raise ValueError("Missing or duplicate review section")
    for field in ("comments", "prior_rounds", "decision_conflicts"):
        if not isinstance(sidecar.get(field), list):
            raise ValueError(f"Review {field} must be a list")
    for comment in sidecar["comments"]:
        if (not isinstance(comment, dict) or comment.get("section") not in expected
                or not isinstance(comment.get("text"), str)
                or not isinstance(comment.get("reviewer"), str)
                or not isinstance(comment.get("id"), str)
                or not isinstance(comment.get("quote"), str)
                or comment.get("disposition") not in {
                    "incorporated", "deferred", "requiring a decision"}
                or (comment.get("disposition") == "deferred" and not comment.get("reason"))):
            raise ValueError("Invalid review comment")
