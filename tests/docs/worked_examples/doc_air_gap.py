"""Worked examples of docs/domains/asset-integrity/air-gap-method.md, run on the current code (#5416)."""

# Doc: docs/domains/asset-integrity/air-gap-method.md
from digitalmodel.asset_integrity.air_gap import (
    AirGapBasis,
    Elevation,
    SubsidenceSample,
    evaluate_sampled_air_gap,
)

DOCUMENT = "docs/domains/asset-integrity/air-gap-method.md"


ROWS = [
    (57, 2000, 0, 5, 4, True),
    (58, 2001, 2, 3, 2, True),
    (59, 2002, 4, 1, 0, True),
    (60, 2003, 5, 0, -1, False),
]


def cases():
    basis = AirGapBasis(Elevation(10.0, "SYN"), Elevation(2.0, "SYN"), 3.0, 1.0)
    res = evaluate_sampled_air_gap(
        basis, [SubsidenceSample(y, float(s)) for _, y, s, *_ in ROWS]
    )
    out = []
    for (ln, y, s, cl, mg, ok), r in zip(ROWS, res.samples):
        out.append(
            dict(
                label=f"L{ln} {y} clearance m",
                stated=cl,
                computed=r.air_gap.clearance_m,
                tolerance=1e-9,
            )
        )
        out.append(
            dict(
                label=f"L{ln} {y} margin m",
                stated=mg,
                computed=r.air_gap.margin_m,
                tolerance=1e-9,
            )
        )
        out.append(
            dict(
                label=f"L{ln} {y} meets minimum",
                stated=ok,
                computed=r.air_gap.meets_required_clearance,
                tolerance=0,
            )
        )
    out.append(
        dict(
            label="L62 first sampled breach",
            stated=2003,
            computed=res.first_sampled_breach,
            tolerance=0,
        )
    )
    return out
