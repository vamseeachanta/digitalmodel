"""Performance benchmarks for WallThicknessAnalyzer (DNV-ST-F101).

Exercises pressure-containment and collapse checks on a synthetic 12-inch pipeline.
Run with:
    cd digitalmodel && PYTHONPATH=src uv run python -m pytest \
        tests/benchmarks/test_wall_thickness_benchmarks.py --benchmark-only -q
"""

import math

import numpy as np
import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
    SafetyClass,
    WallThicknessAnalyzer,
)

# Synthetic 12-inch export pipeline — representative DNV-ST-F101 inputs.
# The analyzer is Pa-based: strengths and pressures are converted from MPa
# so they share the 207 GPa modulus' unit system (#4277 item 50).
_GEOMETRY = PipeGeometry(outer_diameter=0.3239, wall_thickness=0.0159)
_MATERIAL = PipeMaterial(smys=450.0e6, smts=535.0e6, grade="X65")
_LOADS = DesignLoads(
    internal_pressure=15.0e6,
    external_pressure=10.0e6,
)
_FACTORS = DesignFactors(safety_class=SafetyClass.MEDIUM)


def test_bench_wall_thickness_dnv(benchmark):
    """Benchmark DNV-ST-F101 pressure containment + collapse checks."""

    def _run_checks():
        analyzer = WallThicknessAnalyzer(
            geometry=_GEOMETRY,
            material=_MATERIAL,
            loads=_LOADS,
            factors=_FACTORS,
            code=DesignCode.DNV_ST_F101,
        )
        u_burst, _ = analyzer.check_pressure_containment()
        u_collapse, _ = analyzer.check_collapse()
        return u_burst, u_collapse

    u_burst, u_collapse = benchmark(_run_checks)
    assert u_burst == pytest.approx(_hand_burst_utilisation(), rel=1e-9)
    assert u_collapse == pytest.approx(_hand_collapse_utilisation(), rel=1e-6)
    assert u_collapse == pytest.approx(0.46240, abs=5e-6)  # 0.34981 before t1, alpha_U and Table 5-3 (#5141)


_GAMMA = 1.138 * 1.15  # medium safety class gamma_SC x gamma_m, gamma_inc = 1


def _hand_burst_utilisation():
    """t1 = 0.875 t (no allowance); f_cb = min(0.96 x 450, 0.96 x 535 / 1.15) MPa."""
    t1 = 0.0159 * 0.875
    f_cb = min(0.96 * 450e6, 0.96 * 535e6 / 1.15)
    p_b = 2 * t1 / (0.3239 - t1) * (2 / math.sqrt(3)) * f_cb
    return (15e6 - 10e6) / (p_b / _GAMMA)


def _hand_collapse_utilisation():
    """Smallest positive root of (p - p_el)(p^2 - p_p^2) = p p_el p_p f0 D/t1.

    t1 = 0.875 t, f_y = 0.96 x 450 MPa and gamma_SC = 1.14 (DNV-OS-F101, 2013).
    """
    D, t = 0.3239, 0.0159 * 0.875
    p_el = 2 * 207e9 * (t / D) ** 3 / (1 - 0.3**2)
    p_p = 2 * 0.96 * 450e6 * t / D
    coeff = p_el * p_p * 0.005 * D / t
    roots = np.roots([1.0, -p_el, -(p_p**2 + coeff), p_el * p_p**2])
    p_c = min(r.real for r in roots if abs(r.imag) < 1e-6 and r.real > 0)
    return 10e6 / (p_c / (1.14 * 1.15))
