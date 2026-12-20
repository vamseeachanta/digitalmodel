"""Worked examples of docs/domains/asset-integrity/jacket-damaged-member-screen.md, run on the current code (#5416)."""

# Doc: docs/domains/asset-integrity/jacket-damaged-member-screen.md
import yaml
from digitalmodel.structural.jacket_topside.damaged_member_screen import screen_campaign

DOCUMENT = "docs/domains/asset-integrity/jacket-damaged-member-screen.md"


def cases():
    cfg = yaml.safe_load(
        open("examples/workflows/jacket-damaged-member-screen/input.yml", encoding="utf-8")
    )
    r = screen_campaign(cfg)
    dent, corr, sev = r["members"]
    c = corr["corrosion"]
    return [
        dict(
            label="L54 dent capacity % of yield",
            stated=40.8,
            computed=100 * dent["dent"]["capacity_ratio"],
            tolerance=0.05,
        ),
        dict(
            label="L54 dent demand % of capacity",
            stated=49.0,
            computed=100 * dent["dent"]["utilization"],
            tolerance=0.05,
        ),
        dict(
            label="L56 dent decision",
            stated="ESCALATE",
            computed=dent["decision"]["verdict"],
            tolerance=0,
        ),
        dict(label="L87 area in2", stated=14.9, computed=c["area_in2"], tolerance=0.05),
        dict(
            label="L88 section modulus in3",
            stated=33.8,
            computed=c["section_modulus_in3"],
            tolerance=0.05,
        ),
        dict(
            label="L88 axial stress ksi",
            stated=2.0,
            computed=c["axial_stress_ksi"],
            tolerance=0.05,
        ),
        dict(
            label="L88 bending stress ksi",
            stated=0.6,
            computed=c["bending_stress_ksi"],
            tolerance=0.05,
        ),
        dict(
            label="L89 D/t",
            stated=20.000,
            computed=c["diameter_to_thickness"],
            tolerance=0.0005,
        ),
        dict(
            label="L89 KL/r",
            stated=29.732,
            computed=c["slenderness_ratio"],
            tolerance=0.0005,
        ),
        dict(
            label="L93 corrosion status",
            stated="NOT_EVALUATED",
            computed=c["status"],
            tolerance=0,
        ),
        dict(
            label="L100 severed: no local capacity, ESCALATE",
            stated=(None, None, "ESCALATE"),
            computed=(sev["dent"], sev["corrosion"], sev["decision"]["verdict"]),
            tolerance=0,
        ),
        dict(
            label="L4 campaign verdict",
            stated="ESCALATE",
            computed=r["verdict"],
            tolerance=0,
        ),
    ]
