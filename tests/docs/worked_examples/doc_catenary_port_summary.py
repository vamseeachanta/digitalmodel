"""Worked examples of docs/domains/catenary/catenary_port_summary.md, run on the current code (#5416)."""

# Doc: docs/domains/catenary/catenary_port_summary.md
# Module moved: marine_engineering.catenary -> digitalmodel.marine_ops.marine_analysis.catenary.simplified
from digitalmodel.marine_ops.marine_analysis.catenary.simplified import (
    SimplifiedCatenarySolver,
    solve_catenary_dict,
)

DOCUMENT = "docs/domains/catenary/catenary_port_summary.md"


def cases():
    s = SimplifiedCatenarySolver()
    out = [
        dict(
            label="L195 solve_from_angle(30, 100).arc_length",
            stated=173.2050808,
            computed=s.solve_from_angle(30.0, 100.0).arc_length,
            tolerance=5e-8,
        ),
        dict(
            label="L130 small angle q=10 d=100 X 'actual'",
            stated=51.195,
            computed=s.solve_from_angle(10.0, 100.0).horizontal_distance,
            tolerance=0.0005,
        ),
        dict(
            label="L131 large angle q=80 d=100 X 'actual'",
            stated=1137.164,
            computed=s.solve_from_angle(80.0, 100.0).horizontal_distance,
            tolerance=0.0005,
        ),
        # F=500000 N, w=981 N/m, d=500 m (test_force_based_realistic_marine_cable), as corrected on 20 Dec 2026
        dict(
            label="realistic cable S (m)",
            stated=509.592,
            computed=s.solve_from_force(500000.0, 981.0, 500.0).arc_length,
            tolerance=0.0005,
        ),
        dict(
            label="realistic cable W (N)",
            stated=499909.7,
            computed=s.solve_from_force(500000.0, 981.0, 500.0).weight_suspended,
            tolerance=0.05,
        ),
    ]
    try:
        solve_catenary_dict({"F": 10000.0, "w": 50.0, "d": 100.0, "q": None, "X": None})
        res = "returns result"
    except ValueError:
        res = "ValueError"
    out.append(
        dict(
            label="drop-in dict example F=10000 w=50 d=100 runs",
            stated="returns result",
            computed=res,
            tolerance=0,
        )
    )
    try:
        s.solve_from_force(force=10000.0, weight_per_length=50, vertical_distance=100)
        res2 = "returns result"
    except ValueError:
        res2 = "ValueError"
    out.append(
        dict(
            label="migration example solve_from_force(10000, 50, 100) runs",
            stated="returns result",
            computed=res2,
            tolerance=0,
        )
    )
    return out
