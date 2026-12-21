"""Worked examples of docs/domains/asset-integrity/pipeline-inspection-example.md, run on the current code (#5416)."""

# Doc: docs/domains/asset-integrity/pipeline-inspection-example.md
from digitalmodel.asset_integrity.inspection_planning import (
    corrosion_rate_mm_yr,
    plan_inspection,
)

DOCUMENT = "docs/domains/asset-integrity/pipeline-inspection-example.md"


def cases():
    out = []
    rate = corrosion_rate_mm_yr(7.300, 6.400, 3.0)
    out.append(
        dict(label="L49 rate mm/yr", stated=0.300, computed=rate, tolerance=0.0005)
    )
    p = plan_inspection(6.400, 4.500, 3.0, previous_mm=7.300, years_between=3.0)
    out.append(
        dict(
            label="L51 remaining life yr",
            stated=6.333,
            computed=p.remaining_life_years,
            tolerance=0.0005,
        )
    )
    out.append(
        dict(
            label="L52 half-life yr",
            stated=3.167,
            computed=p.half_life_interval_years,
            tolerance=0.0005,
        )
    )
    out.append(
        dict(
            label="L53 interval, 3.0 yr ceiling",
            stated=3.000,
            computed=p.next_inspection_interval_years,
            tolerance=0.0005,
        )
    )
    p38 = plan_inspection(6.400, 4.500, 3.8, previous_mm=7.300, years_between=3.0)
    out.append(
        dict(
            label="L54 interval, 3.8 yr ceiling",
            stated=3.167,
            computed=p38.next_inspection_interval_years,
            tolerance=0.0005,
        )
    )
    pb = plan_inspection(4.500, 4.500, 3.0, previous_mm=7.300, years_between=3.0)
    out.append(
        dict(
            label="L74 boundary rate mm/yr",
            stated=0.933,
            computed=pb.corrosion_rate_mm_yr,
            tolerance=0.0005,
        )
    )
    out.append(
        dict(
            label="L75 boundary margin mm",
            stated=0.000,
            computed=pb.corrosion_allowance_remaining_mm,
            tolerance=0.0005,
        )
    )
    out.append(
        dict(
            label="L77 boundary remaining life yr",
            stated=0.000,
            computed=pb.remaining_life_years,
            tolerance=0.0005,
        )
    )
    out.append(
        dict(
            label="L77 boundary interval yr",
            stated=0.000,
            computed=pb.next_inspection_interval_years,
            tolerance=0.0005,
        )
    )
    out.append(
        dict(
            label="L76 boundary screening",
            stated="fail",
            computed=pb.screening_status,
            tolerance=0,
        )
    )
    out.append(
        dict(
            label="L101 public example screening pass",
            stated="pass",
            computed=p.screening_status,
            tolerance=0,
        )
    )
    return out
