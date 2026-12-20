"""Worked examples of docs/domains/storage-tanks/README.md, run on the current code (#5416)."""

# docs/domains/storage-tanks/README.md lines 51-56 (inputs from
# examples/code_checks/shell_thickness_reports.py example_specs).
from digitalmodel.code_checks.storage_tanks import (
    MaterialAllowables,
    OneFootBasis,
    TankDesign,
    design_shell,
)

DOCUMENT = "docs/domains/storage-tanks/README.md"


A = "assumed, based on previous experience"


def cases():
    r = design_shell(
        TankDesign(
            diameter_m=30,
            course_heights_m=(2.25,) * 8,
            design_level_m=18,
            test_level_m=18,
            specific_gravity=1,
            corrosion_allowance_mm=1.5,
            density_kg_m3=7800,
            plate_sizes_mm=(6, 8, 10, 12, 14, 16, 18, 20),
            material=MaterialAllowables("Illustrative steel", 150, 160, A),
            basis=OneFootBasis(4.9, 0.3, 60, 6, "Public issue 2958 equation; " + A),
        )
    )
    c1, c7 = r.courses[0], r.courses[6]
    return [
        dict(
            label="course 1 design mm",
            stated=18.846,
            computed=c1.design_mm,
            tolerance=5e-4,
        ),
        dict(
            label="course 7 bottom m", stated=13.5, computed=c7.bottom_m, tolerance=0.05
        ),
        dict(
            label="course 7 design mm",
            stated=5.616,
            computed=c7.design_mm,
            tolerance=5e-4,
        ),
    ]
