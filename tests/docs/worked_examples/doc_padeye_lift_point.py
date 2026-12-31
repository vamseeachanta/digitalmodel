"""Worked examples of docs/domains/rigging/padeye-lift-point.md, run on the current code (#5416)."""

# docs/domains/rigging/padeye-lift-point.md lines 395-405 (example inputs from
# examples/workflows/lifting-lug-design/padeye_assessment.py).
from dataclasses import replace

from digitalmodel.lifting_lug.abs_lifting_allowables import (
    abs_lifting_appliance_allowables,
)
from digitalmodel.lifting_lug.assessment import (
    DirectWeld,
    PlateGeometry,
    SlingLoad,
    StressLimit,
    assess_padeye,
)

DOCUMENT = "docs/domains/rigging/padeye-lift-point.md"


B = "assumed, based on previous experience"


def _assess(throat):
    return assess_padeye(
        PlateGeometry(
            thickness_mm=20,
            pin_diameter_mm=40,
            hole_diameter_mm=50,
            width_mm=150,
            centre_to_loaded_edge_mm=75,
        ),
        SlingLoad(
            static_load_kn=100, dynamic_amplification=1.5, skew_factor=1.2, basis=B
        ),
        replace(
            abs_lifting_appliance_allowables(355, 490, "shipboard_offshore"),
            weld_direct_shear=StressLimit(100, B),
        ),
        DirectWeld(effective_length_mm=200, effective_throat_mm=throat),
    )


def cases():
    r = _assess(8)
    c = {x.name: x for x in r.checks}
    names = list(c)
    out = [
        dict(
            label="design load kN",
            stated=180.0,
            computed=r.design_load_kn,
            tolerance=0.05,
        )
    ]

    def find(key):
        return next(c[n] for n in names if key in n)

    for key, dem, st in (
        ("bearing", 225.0, "PASS"),
        ("tension", 90.0, "PASS"),
        ("tear", 90.0, "PASS"),
        ("weld", 112.5, "FAIL"),
    ):
        x = find(key)
        out.append(
            dict(
                label=f"{x.name} demand MPa",
                stated=dem,
                computed=x.demand_mpa,
                tolerance=0.05,
            )
        )
        out.append(
            dict(
                label=f"{x.name} status", stated=st, computed=str(x.status), tolerance=0
            )
        )
    for key, allowable in (("bearing", 239.904), ("tension", 116.424), ("tear", 112.7)):
        x = find(key)
        out.append(
            dict(
                label=f"{x.name} ABS allowable MPa",
                stated=allowable,
                computed=x.allowable_mpa,
                tolerance=0.0005,
            )
        )
    out.append(
        dict(
            label="required throat mm",
            stated=9.0,
            computed=r.required_weld_throat_mm,
            tolerance=0.05,
        )
    )
    r9 = _assess(9.0)
    w9 = next(x for x in r9.checks if "weld" in x.name)
    out.append(
        dict(
            label="weld at 9.0 mm status",
            stated="PASS",
            computed=str(w9.status),
            tolerance=0,
        )
    )
    out.append(
        dict(
            label="overall status at 9.0 mm",
            stated="NOT_EVALUATED",
            computed=str(r9.status),
            tolerance=0,
        )
    )
    return out
