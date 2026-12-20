"""Worked examples of src/digitalmodel/naval_architecture/docs/compliance-inputs-example.md, run on the current code (#5416)."""

# Doc: src/digitalmodel/naval_architecture/docs/compliance-inputs-example.md
from digitalmodel.naval_architecture.compliance import (
    run_compliance_checks,
    check_imo_intact,
)
from digitalmodel.naval_architecture.seakeeping import simple_heave_rao

DOCUMENT = "src/digitalmodel/naval_architecture/docs/compliance-inputs-example.md"


def _d(r, prefix):
    return next(d for d in r["details"] if d["name"].startswith(prefix))


def cases():
    out = []
    a, gz, gm = [0, 30, 40], [0, 0.36, 0.40], 0.6
    r_nl = check_imo_intact(a, gz, gm, downflooding_not_limiting="no opening limits")
    out.append(
        dict(
            label="L43 area 30-40 deg (m.rad)",
            stated=0.0663,
            computed=_d(r_nl, "Area 30")["value"],
            tolerance=0.00005,
        )
    )
    out.append(
        dict(
            label="L43 status with not-limiting reason",
            stated="PASS",
            computed=r_nl["status"],
            tolerance=0,
        )
    )
    r32 = check_imo_intact(a, gz, gm, downflooding_angle_deg=32.0)
    out.append(
        dict(
            label="L44 area 30-32 deg (m.rad)",
            stated=0.0127,
            computed=_d(r32, "Area 30")["value"],
            tolerance=0.00005,
        )
    )
    out.append(
        dict(
            label="L44 downflooding 32 deg status",
            stated="FAIL",
            computed=r32["status"],
            tolerance=0,
        )
    )
    r_none = check_imo_intact(a, gz, gm)
    out.append(
        dict(
            label="L45 no angle -> NOT_EVALUATED (rev 5)",
            stated="NOT_EVALUATED",
            computed=r_none["status"],
            tolerance=0,
        )
    )
    rep = run_compliance_checks({"draft_m": 7.0, "depth_m": 10.0})
    row = next(c for c in rep["checks"] if c["name"] == "Draft/depth ratio")
    out.append(
        dict(
            label="L100 draft/depth value",
            stated=0.7,
            computed=row["value"],
            tolerance=0,
        )
    )
    out.append(
        dict(
            label="L102 status/overall_pass",
            stated=("NOT_EVALUATED", False),
            computed=(rep["status"], rep["overall_pass"]),
            tolerance=0,
        )
    )
    out.append(
        dict(
            label="L104 counts",
            stated=(10, 1, 0, 9),
            computed=(rep["total"], rep["passed"], rep["failed"], rep["not_evaluated"]),
            tolerance=0,
        )
    )
    out.append(
        dict(
            label="L106 empty input status",
            stated="NOT_EVALUATED",
            computed=run_compliance_checks({})["status"],
            tolerance=0,
        )
    )
    out.append(
        dict(
            label="L128 heave RAO zeta 0.05",
            stated=10.0,
            computed=simple_heave_rao(1.0, 1.0, damping_ratio=0.05),
            tolerance=0.05,
        )
    )
    try:
        simple_heave_rao(1.0, 1.0, damping_ratio=0.0)
        msg = "no error"
    except ValueError as e:
        msg = str(e)
    out.append(
        dict(
            label="L132 zeta 0 raises",
            stated="Heave RAO is unbounded at undamped resonance",
            computed=msg,
            tolerance=0,
        )
    )
    return out
