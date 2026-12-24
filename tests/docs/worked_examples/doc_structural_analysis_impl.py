"""Worked examples of docs/domains/structural/STRUCTURAL_ANALYSIS_IMPLEMENTATION.md, run on the current code (#5416)."""

# docs/domains/structural/STRUCTURAL_ANALYSIS_IMPLEMENTATION.md lines 276-374.
from pathlib import Path

from digitalmodel.structural.structural_analysis import (
    StressState,
    StressCalculator,
    ColumnBucklingAnalyzer,
    PlateBucklingAnalyzer,
    PlateGeometry,
    STEEL_S355,
    STEEL_S420,
)

DOCUMENT = "docs/domains/structural/STRUCTURAL_ANALYSIS_IMPLEMENTATION.md"


def cases():
    out = []
    def add(label, stated, computed, tolerance):
        out.append(dict(label=label, stated=stated, computed=computed, tolerance=tolerance))

    add("Ex1 uniaxial VM MPa", 100.0, StressState(sigma_x=100.0).von_mises(), 0.05)
    add("Ex2 pure shear VM MPa", 173.2, StressState(tau_xy=100.0).von_mises(), 0.05)
    add(
        "Ex3 hoop MPa",
        500.0,
        StressCalculator(STEEL_S355).hoop_stress(10, 0.5, 0.01),
        0.05,
    )
    add(
        "Ex4 Euler MN (E of S355)",
        8.29,
        ColumnBucklingAnalyzer(STEEL_S355).euler_buckling_load(1e8, 5000) / 1e6,
        0.005,
    )
    # Use cases 1 and 2 as corrected on 20 Dec 2026 (#5416); the earlier text stated PASS.
    r = ColumnBucklingAnalyzer(STEEL_S355).check_column_buckling(
        axial_force=10e6, area=50000, I_min=2e8, L_eff=15000, buckling_curve="b"
    )
    add("UC1 critical stress MPa", 33.1, r.critical_stress, 0.05)
    add("UC1 utilisation", 6.041, r.utilization, 0.0005)
    add("UC1 passes", False, bool(r.passes), 0)
    r = PlateBucklingAnalyzer(STEEL_S355).check_plate_buckling(
        plate=PlateGeometry(length=3000, width=800, thickness=12), sigma_x=200, tau=40
    )
    add("UC2 critical stress MPa", 170.8, r.critical_stress, 0.05)
    # 1.389 before 33cdddf9f (#5799): the shear term now uses tau_y = fy/sqrt(3).
    add("UC2 utilisation", 1.428, r.utilization, 0.0005)
    add("UC2 passes", False, bool(r.passes), 0)
    printed = f"Utilization: {r.utilization:.3f} ({100 * r.utilization:.1f}%)"
    text = Path(DOCUMENT).read_text(encoding="utf-8")
    add("UC2 utilisation printed in the document", printed, printed if printed in text else None, 0)
    c = StressCalculator(STEEL_S420)
    h = c.hoop_stress(pressure=15.0, radius=1.5, thickness=0.025)
    lg = c.longitudinal_stress(pressure=15.0, radius=1.5, thickness=0.025)
    vm = StressState(sigma_x=lg, sigma_y=h).von_mises()
    add("UC3 hoop MPa", 900.0, h, 0.5)
    add("UC3 long MPa", 450.0, lg, 0.5)
    add("UC3 VM MPa", 779.4, vm, 0.05)
    add("UC3 SF", 0.54, STEEL_S420.yield_strength / vm, 0.005)
    return out
