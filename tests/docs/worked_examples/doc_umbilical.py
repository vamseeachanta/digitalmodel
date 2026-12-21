"""Worked examples of docs/domains/umbilical/sizing-and-lay-analysis.md, run on the current code (#5416)."""

import math
from digitalmodel.subsea.umbilicals import (
    FunctionalElement,
    LayCase,
    QualifiedLimit,
    RadialBuildLayer,
    UmbilicalSection,
    analyze_lay,
    check_pressure,
    size_umbilical,
)

DOCUMENT = "docs/domains/umbilical/sizing-and-lay-analysis.md"


def cases():
    b = "synthetic"
    el = FunctionalElement(
        name="chemical",
        kind="steel_tube",
        count=2,
        outer_diameter=0.02,
        inner_diameter=0.01,
        wall_density=8000.0,
        contents_density=1000.0,
        burst_limit=QualifiedLimit(2e6, b),
        collapse_limit=QualifiedLimit(1e6, b),
    )
    sec = UmbilicalSection(
        elements=(el,),
        core_diameter=0.04,
        filler_density=1000.0,
        armour=(RadialBuildLayer(0.005, 8000.0, 0.5),),
        sheath=RadialBuildLayer(0.005, 1000.0, 1.0),
    )
    sz = size_umbilical(sec, water_density=1000.0, gravity=10.0)
    p = check_pressure(
        sec.elements, {"chemical": 3e6}, water_depth=100, water_density=1000, gravity=10
    )
    w = sz.weight_in_water
    lay = analyze_lay(
        LayCase(
            configuration="parallel",
            submerged_weight=w,
            horizontal_tension=100 * w,
            vertical_drop=100,
            available_length=200,
            minimum_bend_radius=QualifiedLimit(50, b),
            minimum_residual_tension=QualifiedLimit(5000, b),
        )
    )
    bun = analyze_lay(
        LayCase(
            configuration="bundled",
            submerged_weight=10.0,
            horizontal_tension=1000.0,
            vertical_drop=100.0,
            available_length=200.0,
            minimum_bend_radius=QualifiedLimit(100, b),
            minimum_residual_tension=QualifiedLimit(1000, b),
            companion_weight=10.0,
        )
    )
    sus = analyze_lay(
        LayCase(
            configuration="suspended",
            submerged_weight=10.0,
            horizontal_tension=1000.0,
            vertical_drop=0,
            available_length=400,
            minimum_bend_radius=QualifiedLimit(100, b),
            minimum_residual_tension=QualifiedLimit(1000, b),
            horizontal_span=200 * math.log(2 + math.sqrt(3)),
            lower_support_clearance=150,
        )
    )
    return [
        dict(
            label="mass kg/m", stated=8.2, computed=sz.mass_per_length, tolerance=0.05
        ),
        dict(
            label="OD mm",
            stated=60.0,
            computed=sz.outer_diameter * 1000,
            tolerance=0.05,
        ),
        dict(label="air N/m", stated=82.5, computed=sz.weight_in_air, tolerance=0.05),
        dict(label="water N/m", stated=54.2, computed=w, tolerance=0.05),
        dict(
            label="pext MPa",
            stated=1.0,
            computed=p.external_pressure / 1e6,
            tolerance=0.05,
        ),
        dict(
            label="burst status",
            stated="PASS",
            computed=p.elements[0].burst.status,
            tolerance=0,
        ),
        dict(
            label="collapse status",
            stated="PASS",
            computed=p.elements[0].collapse.status,
            tolerance=0,
        ),
        dict(
            label="pressure std qual",
            stated="NOT_EVALUATED",
            computed=p.standard_qualification.status
            if hasattr(p, "standard_qualification")
            else None,
            tolerance=0,
        ),
        dict(
            label="lay a=min radius",
            stated=100.0,
            computed=lay.minimum_radius,
            tolerance=0.05,
        ),
        dict(
            label="susp length",
            stated=173.2,
            computed=lay.suspended_length,
            tolerance=0.05,
        ),
        dict(
            label="td offset",
            stated=131.7,
            computed=lay.horizontal_span,
            tolerance=0.05,
        ),
        dict(label="top T", stated=10838.5, computed=lay.top_tension, tolerance=0.05),
        dict(
            label="td T", stated=5419.2, computed=lay.touchdown_tension, tolerance=0.05
        ),
        dict(
            label="bend status",
            stated="PASS",
            computed=lay.bend_check.status,
            tolerance=0,
        ),
        dict(
            label="residual status",
            stated="PASS",
            computed=lay.residual_check.status,
            tolerance=0,
        ),
        dict(
            label="length status",
            stated="PASS",
            computed=lay.length_check.status,
            tolerance=0,
        ),
        dict(
            label="bundle a", stated=50.0, computed=bun.minimum_radius, tolerance=1e-6
        ),
        dict(
            label="bundle s",
            stated=100 * math.sqrt(2),
            computed=bun.suspended_length,
            tolerance=1e-6,
        ),
        dict(
            label="bundle top T",
            stated=3000.0,
            computed=bun.top_tension,
            tolerance=1e-6,
        ),
        dict(
            label="bundle bend",
            stated="FAIL",
            computed=bun.bend_check.status,
            tolerance=0,
        ),
        dict(
            label="susp clearance",
            stated=50.0,
            computed=sus.minimum_clearance,
            tolerance=0.05,
        ),
        dict(
            label="susp length",
            stated=346.4,
            computed=sus.suspended_length,
            tolerance=0.05,
        ),
        dict(
            label="susp support T",
            stated=2000.0,
            computed=sus.top_tension,
            tolerance=0.05,
        ),
    ]
