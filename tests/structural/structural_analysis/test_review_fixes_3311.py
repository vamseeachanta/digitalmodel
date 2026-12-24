# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Review fixes F1 and F2 of the structural_analysis module report (#3311).

F1: ColumnBucklingAnalyzer.reduction_factor used curve b for any unknown
curve name, so a typo gave a result for a curve nobody chose.
F2: MemberCapacityChecker.check_combined_loading added the signed moment
ratio, so a hogging (negative) moment reduced the utilization and could turn
a failing member into a pass.
"""
import pytest

from digitalmodel.structural.structural_analysis import (
    STEEL_S355,
    ColumnBucklingAnalyzer,
    MemberCapacityChecker,
)


@pytest.mark.parametrize("curve", ["e", "B", "", "a0 "])
def test_unknown_buckling_curve_is_refused(curve):
    with pytest.raises(ValueError, match="buckling_curve must be one of"):
        ColumnBucklingAnalyzer(STEEL_S355).reduction_factor(1.0, curve)


def test_known_curves_keep_their_imperfection_factor():
    # EN 1993-1-1 Table 6.1: curve c alpha = 0.49; at lambda = 1:
    # phi = 0.5 (1 + 0.49 x 0.8 + 1) = 1.196, chi = 1 / (phi + sqrt(phi^2 - 1)).
    phi = 0.5 * (1 + 0.49 * 0.8 + 1)
    chi = 1 / (phi + (phi**2 - 1) ** 0.5)
    assert ColumnBucklingAnalyzer(STEEL_S355).reduction_factor(1.0, "c") == pytest.approx(chi, rel=1e-12)


def _combined(m_y, m_z=0.0):
    return MemberCapacityChecker(STEEL_S355).check_combined_loading(
        N=500e3, M_y=m_y, M_z=m_z, area=6000.0, W_pl_y=500e3, W_pl_z=200e3,
        N_cr_y=5e6, N_cr_z=4e6)


def test_hogging_moment_counts_like_sagging():
    # 500e3 / (6000 x 355) + 100e6 / (500e3 x 355) = 0.234742 + 0.563380
    expected = 500e3 / (6000 * 355) + 100e6 / (500e3 * 355)
    assert _combined(-100e6).utilization == pytest.approx(expected, rel=1e-12)
    assert _combined(-100e6).utilization == pytest.approx(_combined(100e6).utilization, rel=1e-15)


def test_large_hogging_moment_fails():
    # 0.234742 + 200e6 / 177.5e6 = 1.36 > 1; the signed sum was -0.89, a pass.
    result = _combined(-200e6)
    assert result.utilization > 1.0 and not result.passes
    assert _combined(0.0, -50e6).details["util_Mz"] == pytest.approx(50e6 / (200e3 * 355), rel=1e-12)
