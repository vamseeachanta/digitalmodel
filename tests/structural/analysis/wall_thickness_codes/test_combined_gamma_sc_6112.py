"""Combined loading: moment and tension terms use the "other" gamma_SC (#6112).

DNV-OS-F101 (October 2013) Sec. 5 D605, Eq. 5.28, factors the moment and the
tension terms by gamma_m gamma_SC, with gamma_SC from the row of Table 5-3 for
the limit states other than pressure containment: 1.04 / 1.14 / 1.26. The
pressure-containment row (1.046 / 1.138 / 1.308) belongs to Eq. 5.6 only.
gamma_m is 1.15 (Table 5-2; Table 5-4 holds alpha_U).

With no pressure the check reduces to g M_Sd / M_p (moment only) or
g S_Sd / S_p (tension only), g = gamma_m gamma_SC.

Pipe: D 0.6 m, t 0.02 m, no tolerance or corrosion, so t2 = t.
SMYS 450 MPa, seamless (alpha_fab 1.00):
    M_p = SMYS (D - t)^2 t, S_p = SMYS pi (D - t) t.
"""

import math

import numpy as np
import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    FabricationType,
    PipeGeometry,
    PipeMaterial,
    SafetyClass,
    WallThicknessAnalyzer,
)

D, T, SMYS = 0.6, 0.02, 450e6
GAMMA_M = 1.15
GAMMA_SC_OTHER = {SafetyClass.LOW: 1.04, SafetyClass.MEDIUM: 1.14, SafetyClass.HIGH: 1.26}
M_P = SMYS * (D - T) ** 2 * T
S_P = SMYS * math.pi * (D - T) * T


def run(moment=0.0, tension=0.0, p_e=0.0, p_i=0.0, safety_class=SafetyClass.MEDIUM):
    return WallThicknessAnalyzer(
        PipeGeometry(D, T, fabrication_tolerance=0.0),
        PipeMaterial("X65", SMYS, 535e6, fabrication_type=FabricationType.SEAMLESS),
        DesignLoads(internal_pressure=p_i, external_pressure=p_e,
                    bending_moment=moment, effective_tension=tension),
        DesignFactors(safety_class),
        DesignCode.DNV_ST_F101,
    )


def strategy_util(analyzer):
    return analyzer.perform_analysis().checks["combined_loading"]


@pytest.mark.parametrize("safety_class", list(GAMMA_SC_OTHER))
def test_moment_term_uses_other_row(safety_class):
    a = run(moment=0.4 * M_P, safety_class=safety_class)
    expected = GAMMA_M * GAMMA_SC_OTHER[safety_class] * 0.4
    util, _ = a.check_combined_loading()
    assert util == pytest.approx(expected, rel=1e-9, abs=0)
    assert strategy_util(a) == pytest.approx(expected, rel=1e-9, abs=0)


@pytest.mark.parametrize("safety_class", list(GAMMA_SC_OTHER))
def test_tension_term_uses_other_row(safety_class):
    a = run(tension=0.5 * S_P, safety_class=safety_class)
    expected = GAMMA_M * GAMMA_SC_OTHER[safety_class] * 0.5
    util, _ = a.check_combined_loading()
    assert util == pytest.approx(expected, rel=1e-9, abs=0)
    assert strategy_util(a) == pytest.approx(expected, rel=1e-9, abs=0)


def test_containment_row_unchanged():
    # Eq. 5.6 keeps the pressure-containment row.
    assert DesignFactors(SafetyClass.MEDIUM).gamma_sc == 1.138


def test_negative_moment_and_tension_use_magnitude():
    pos = run(moment=0.3 * M_P, tension=0.2 * S_P)
    neg = run(moment=-0.3 * M_P, tension=-0.2 * S_P)
    assert neg.check_combined_loading()[0] == pytest.approx(
        pos.check_combined_loading()[0], rel=1e-12
    )


def test_numpy_int32_moment_gives_same_result():
    util_int, _ = run(moment=np.int32(100_000)).check_combined_loading()
    util_float, _ = run(moment=100_000.0).check_combined_loading()
    assert util_int == pytest.approx(util_float, rel=1e-12)
    assert util_int == pytest.approx(GAMMA_M * 1.14 * 100_000 / M_P, rel=1e-9, abs=0)


def test_nan_moment_is_rejected():
    with pytest.raises(ValueError):
        run(moment=float("nan"))
