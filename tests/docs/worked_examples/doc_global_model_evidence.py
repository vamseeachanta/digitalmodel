"""Worked examples of docs/domains/risers/global-model-evidence-register.md, run on the current code (#5416)."""

# Doc: docs/domains/risers/global-model-evidence-register.md (scalar gate example)
from digitalmodel.drilling_riser.global_model.qualification import evaluate_gate

DOCUMENT = "docs/domains/risers/global-model-evidence-register.md"


def cases():
    r = evaluate_gate(
        "example", demand=104.0, reference=100.0, tolerance=0.05, unit="N"
    )
    z = evaluate_gate("example", demand=104.0, reference=0.0, tolerance=0.05, unit="N")
    m = evaluate_gate("example", demand=104.0, reference=None, tolerance=0.05, unit="N")
    return [
        dict(
            label="L198 deviation",
            stated=0.04,
            computed=r["deviation"],
            tolerance=0.005,
        ),
        dict(
            label="L201 scalar status", stated="PASS", computed=r["status"], tolerance=0
        ),
        dict(
            label="L205 zero reference not PASS",
            stated="NOT_EVALUATED",
            computed=z["status"],
            tolerance=0,
        ),
        dict(
            label="L205 missing reference not PASS",
            stated="NOT_EVALUATED",
            computed=m["status"],
            tolerance=0,
        ),
    ]
