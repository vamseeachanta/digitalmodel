"""Section 8: QA summary — import and display results from orcaflex_example_qa."""
from __future__ import annotations
from pathlib import Path


_QA_DIR = Path(__file__).parents[7] / "docs/domains/orcaflex/examples/qa"


def build_qa_summary(model, config) -> str:
    """Build QA summary section HTML by reading qa JSON results."""
    import json

    json_files = sorted(_QA_DIR.glob("*_qa_results.json")) if _QA_DIR.exists() else []
    if not json_files:
        return (
            "<p>No QA results found. "
            "Run <code>orcaflex_example_qa.py</code> to generate results.</p>"
        )

    rows_html = []
    for jf in json_files:
        try:
            data = json.loads(jf.read_text(encoding="utf-8"))
            example_id = data.get("example_id", jf.stem.replace("_qa_results", ""))
            if data.get("skipped"):
                rows_html.append(
                    f"<tr><td>{example_id}</td>"
                    f'<td colspan="3" class="skip">Skipped: {data.get("skip_reason")}</td></tr>'
                )
                continue
            checks = data.get("checks", [])
            # #5438: a check without a verdict, or a file with no checks, is not
            # evaluated; neither is shown as PASS.
            verdicts = [c.get("passed") for c in checks]
            n_pass = sum(1 for v in verdicts if v is not None and bool(v))
            n_fail = sum(1 for v in verdicts if v is not None and not bool(v))
            n_unevaluated = len(checks) - n_pass - n_fail
            if n_fail:
                status_cls, status_str = "fail", f"FAIL ({n_fail})"
            elif n_unevaluated or not checks:
                status_cls = "skip"
                status_str = f"NOT EVALUATED ({n_unevaluated or 'no checks'})"
            else:
                status_cls, status_str = "pass", "PASS"
            rows_html.append(
                f"<tr><td>{example_id}</td>"
                f"<td>{n_pass}</td>"
                f"<td>{n_fail}</td>"
                f'<td class="{status_cls}">{status_str}</td></tr>'
            )
        except Exception as exc:
            rows_html.append(f"<tr><td>{jf.name}</td><td colspan='3'>Parse error: {exc}</td></tr>")

    header = "<tr><th>Example</th><th>Pass</th><th>Fail</th><th>Status</th></tr>"
    return f'<table class="ofx">{header}{"".join(rows_html)}</table>'
