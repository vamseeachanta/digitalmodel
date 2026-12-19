"""Wall-thickness analyzer regressions from the #4277 audit (cloud job PRO-19).

Every expected value is hand arithmetic stated beside the assertion, not the
production output.
"""

import math

import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
    WallThicknessAnalyzer,
)


# -- item 2: remaining wall t1 = t(1 - f) - CA ---------------------------------

def test_remaining_wall_deducts_tolerance_from_nominal_then_allowance():
    # 20 mm x (1 - 0.125) - 4 mm = 17.5 - 4 = 13.5 mm (audit comparator).
    g = PipeGeometry(0.5, 0.020, corrosion_allowance=0.004, fabrication_tolerance=0.125)
    assert g.t1 == pytest.approx(0.0135, rel=1e-12)


def test_remaining_wall_matches_pipeline_module_definition():
    # pipeline_pressure.dnv_burst_resistance uses t1 = t_nom(1 - f/100) - t_corr.
    import digitalmodel.subsea.pipeline.pipeline_pressure as pp

    mat = pp.PipeMaterial(name="X65", SMYS=450.0, SMTS=530.0)
    p_b = pp.dnv_burst_resistance(D=0.5, t_nom=0.020, mat=mat, t_fab_neg=12.5, t_corr=0.004)
    # p_b = 2 t1/D x min(450, 0.9 x 530) = 2 x 0.0135 / 0.5 x 450 = 24.3 MPa
    assert p_b == pytest.approx(24.3, rel=1e-12)
    g = PipeGeometry(0.5, 0.020, corrosion_allowance=0.004, fabrication_tolerance=0.125)
    assert 2 * g.t1 / 0.5 * 450.0 == pytest.approx(p_b, rel=1e-12)


def test_tolerance_alone_can_exhaust_the_wall():
    # 10 mm x (1 - 0.5) - 5 mm = 0: no load-bearing wall remains.
    g = PipeGeometry(0.5, 0.010, corrosion_allowance=0.005, fabrication_tolerance=0.5)
    with pytest.raises(ValueError, match="Remaining wall thickness must be positive"):
        g.t1
