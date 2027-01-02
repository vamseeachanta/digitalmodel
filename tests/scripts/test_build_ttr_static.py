"""Independent balances, end angles and grid coverage for the saved TTR table."""

import csv
import gzip
import math
import subprocess
import sys
from collections import defaultdict
from itertools import pairwise, product

import numpy as np
import pytest
import yaml
from scipy.integrate import solve_bvp

from scripts.reusable import build_ttr_static as builder


def test_saved_table_and_plot_rebuild():
    subprocess.run([sys.executable, builder.__file__, "--check"], check=True)


@pytest.mark.parametrize("limit", [math.nan, math.inf, -math.inf])
def test_nonfinite_rotation_limit_refused_before_first_row(limit):
    study = yaml.safe_load((builder.OUT / "sources.yml").read_text())["study"]
    study["rotation_limit_deg"] = limit
    with pytest.raises(ValueError, match="rotation_limit_deg"):
        next(builder.rows(study))


def test_sweep_coverage_and_boundaries():
    sweeps = defaultdict(list)
    with gzip.open(builder.OUT / "results.csv.gz", "rt") as stream:
        for row in csv.DictReader(stream):
            depth, od, wall, density, factor, speed = map(float, list(row.values())[:6])
            angle = max(abs(float(row[k])) for k in ("lower_deg", "upper_deg"))
            assert float(row["factor_margin"]) == pytest.approx(factor - 1.25)
            assert float(row["rotation_margin_deg"]) == pytest.approx(5 - angle, abs=1e-7)
            if angle > 10:
                expected = "outside_model"
            elif factor < 1.25:
                expected = "both" if angle > 5 else "low_tension"
            else:
                expected = "rotation" if angle > 5 else "within"
            assert row["status"] == expected
            sweeps[depth, od, wall, density, factor].append((speed, angle))
    sections = [(244.475, 18), (298.45, 22), (339.725, 26)]
    assert set(sweeps) == {
        (depth, od, wall + delta, density, factor)
        for depth, (od, wall), delta, density, factor in product(
            [1000, 1500, 2000], sections, [-2, 0, 2], [600, 850, 1050],
            [1.10, 1.2, 1.24, 1.25, 1.26, 1.4, 1.6],
        )
    }
    counts = {5: 0, 10: 0}
    for sweep in sweeps.values():
        assert {i / 4 for i in range(7)} <= {u for u, _ in sweep}
        for (u, a), (v, b) in pairwise(sweep):
            assert u < v and a < b
            for limit in counts:
                if a <= limit < b:
                    assert v - u == pytest.approx(0.001)
                    counts[limit] += 1
    assert counts == {5: 567, 10: 560}


# Depth, OD, wall, contents, factor, current and hand-calculated top tension (N).
# The three assumed exercise sections carry a 100 x 10 mm inner string.
@pytest.mark.parametrize("depth,od,wall,density,factor,speed,top_n", [
    (1000, 244.475, 18, 850, 1.40, 0, 1389752.883),
    (1000, 298.45, 20, 1050, 1.20, 0.25, 1646870.904),
    (1500, 298.45, 22, 850, 1.40, 0.666, 2909875.203),
    (1500, 298.45, 22, 850, 1.40, 0.667, 2909875.203),
    (1500, 339.725, 28, 1050, 1.26, 1, 3854335.192),
    (2000, 244.475, 16, 600, 1.25, 0.5, 2054753.416),
    (2000, 339.725, 26, 850, 1.60, 0.75, 5752427.777),
])
def test_hand_tensions_and_collocated_angles(depth, od, wall, density, factor, speed, top_n):
    row = builder.lookup(map(str, (depth, od, wall, density, factor, speed)))
    d, t = od / 1000, wall / 1000
    steel = math.pi * (t * (d - t) + 0.010 * 0.090)
    # Start with a solid contents column, replacing the two steel annuli.
    w = 9.80665 * ((7850 - density) * steel + (density - 1025) * math.pi * d**2 / 4)
    assert factor * depth * w == pytest.approx(top_n, abs=0.00051)
    assert float(row["top_tension_n"]) == top_n
    assert float(row["base_tension_n"]) == pytest.approx((factor - 1) * depth * w, abs=0.00051)

    # Integrate horizontal equilibrium once. Unknown base reaction R:
    # EI theta'' = T theta + drag*z - R. Solve by collocation with pinned
    # moments, independently of the production fourth-order difference grid.
    ei = 207e9 * math.pi * (d**4 - (d - 2*t)**4) / 64
    drag = 1025 * d * speed**2 / 2

    def equations(z, y, reaction):
        tension = w * ((factor - 1) * depth + z)
        return np.vstack((y[1], y[2], (tension * y[1] + drag*z - reaction[0]) / ei))

    def ends(a, b, reaction):
        return [a[0], b[0] - 0.02*depth, a[2], b[2]]

    z = np.linspace(0, depth, 101)
    solution = solve_bvp(equations, ends, z, np.zeros((3, len(z))), p=[0.0],
                         tol=1e-9, max_nodes=5000)
    assert solution.success
    for name, i in (("lower_deg", 0), ("upper_deg", -1)):
        expected = math.degrees(solution.y[1, i])
        assert float(row[name]) == pytest.approx(expected, abs=0.0001)


def test_lookup_refuses_unqualified_and_unsampled_keys():
    key = ["1500", "298.450", "22.000", "850", "1.40"]
    assert builder.lookup(key + ["0.666"])["status"] == "within"
    assert builder.lookup(key + ["0.667"])["status"] == "rotation"
    with pytest.raises(ValueError, match="Outside"):
        builder.lookup(key + ["1.121"])
    with pytest.raises(ValueError, match="No exact"):
        builder.lookup(key + ["0.66600000000000001"])
    with pytest.raises(ValueError, match="finite"):
        builder.lookup(key + ["NaN"])
