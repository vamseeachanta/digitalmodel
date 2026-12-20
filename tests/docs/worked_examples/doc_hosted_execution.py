"""Worked examples of docs/solvers/hosted-execution.md, run on the current code (#5416)."""

# docs/solvers/hosted-execution.md lines 200-209.
from digitalmodel.workflows.hosted_execution import resource_count, result_locator

DOCUMENT = "docs/solvers/hosted-execution.md"


def cases():
    try:
        resource_count(4, name="ranks", ceilings=(4, 3))
        rej = False
    except (ValueError, TypeError):
        rej = True
    return [
        dict(
            label="resource_count(2, ceilings=(4,3))",
            stated=2,
            computed=resource_count(2, name="ranks", ceilings=(4, 3)),
            tolerance=0,
        ),
        dict(
            label="resource_count(4, ceilings=(4,3)) rejected",
            stated=True,
            computed=rej,
            tolerance=0,
        ),
        dict(
            label="result_locator echo",
            stated="batch/case/result.json",
            computed=result_locator("batch/case/result.json"),
            tolerance=0,
        ),
    ]
