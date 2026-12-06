"""Performance benchmarks for WallThicknessAnalyzer (DNV-ST-F101).

Exercises pressure-containment and collapse checks on a synthetic 12-inch pipeline.
Run with:
    cd digitalmodel && PYTHONPATH=src uv run python -m pytest \
        tests/benchmarks/test_wall_thickness_benchmarks.py --benchmark-only -q
"""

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

# Synthetic 12-inch export pipeline: representative DNV-ST-F101 inputs.
# The analyzer is SI (Pa); strengths and pressures are given in Pa (#4277 item 50).
_GEOMETRY = PipeGeometry(outer_diameter=0.3239, wall_thickness=0.0159)
_MATERIAL = PipeMaterial(smys=450e6, smts=535e6, grade="X65")
_LOADS = DesignLoads(
    internal_pressure=15e6,
    external_pressure=10e6,
)

# Independent collapse value: p_el = 2E(t/D)^3/(1-nu^2) = 53.817 MPa,
# p_p = 2 fy t/D = 44.180 MPa (alpha_fab = 1, f0 = 0.005), physical root of
# (pc-p_el)(pc^2-p_p^2) = pc p_el p_p f0 D/t is pc = 37.412 MPa; medium class
# gamma_sc = 1.138, gamma_m = 1.15, so u = 10/(37.412/(1.138*1.15)) = 0.34981.
_EXPECTED_COLLAPSE_UTILISATION = 0.3498116
# Reference: DNV-ST-F101, Submarine Pipeline Systems (2021), section 5,
# tables 5-1 (material resistance) and 5-2 (safety class resistance).
# The public implementation description identifies these tables and the
# collapse cubic in section 13.4.7. The benchmark uses the module's assumed
# factors. Their numerical applicability to system collapse is unverified.
# https://www.orcina.com/webhelp/OrcaFlex/Content/html/Codechecks,DNVSTF101.htm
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
    assert 0.0 < u_burst <= 2.0, f"Unexpected burst utilisation: {u_burst}"
    assert u_collapse == pytest.approx(_EXPECTED_COLLAPSE_UTILISATION, rel=1e-6)
