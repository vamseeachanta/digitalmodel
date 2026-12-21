"""Worked examples of docs/domains/reporting/hse-safety-appendix.md, run on the current code (#5416)."""

# docs/domains/reporting/hse-safety-appendix.md lines 69-79 (fixture as in
# tests/reporting/test_hse_section.py).
from digitalmodel.reporting.hse_section import HSE_BLOCKS, hse_content, with_hse_section
from digitalmodel.reporting.skeleton import ReportSkeleton

DOCUMENT = "docs/domains/reporting/hse-safety-appendix.md"


HEADINGS = [h for _, h in HSE_BLOCKS.values()]


def _markdown():
    parts = ["## Appendix F HSE and safety", "", "Opening sentence.", ""]
    for n, heading in enumerate(HEADINGS, start=1):
        parts += [f"### F.{n} {heading}", ""]
        if n == 1:
            parts += ["| Source | Records |", "|---|---|", "| Synthetic set | 7 |", ""]
        elif n == 6:
            parts += [
                "- [H1] Synthetic set. https://example.org/a.zip (read 2026-01-31).",
                "",
            ]
        else:
            parts += [f"Text of **part {n}**.", ""]
    return "\n".join(parts)


def cases():
    sk = with_hse_section(
        ReportSkeleton.model_validate(
            {
                "title": "Mooring analysis",
                "require_provenance": False,
                "sections": [
                    {
                        "key": "summary",
                        "label": "Summary",
                        "blocks": [{"key": "scope", "label": "Scope"}],
                    }
                ],
            }
        )
    )
    before = sk.completeness({"scope": "<p>x</p>"})
    after = sk.completeness({"scope": "<p>x</p>", **hse_content(_markdown())})
    try:
        hse_content(_markdown().replace("F.2 Incident history", "F.2 History"))
        refused = False
    except ValueError:
        refused = True
    return [
        dict(
            label="before: filled/total",
            stated="1/7",
            computed=f"{before.required_filled}/{before.required_total}",
            tolerance=0,
        ),
        dict(
            label="after: filled/total",
            stated="7/7",
            computed=f"{after.required_filled}/{after.required_total}",
            tolerance=0,
        ),
        dict(label="renamed F.2 refused", stated=True, computed=refused, tolerance=0),
    ]
