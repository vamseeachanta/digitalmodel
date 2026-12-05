"""#4277 item 39: the unity-limit search needs a feasible bracket.

Plane-stress von Mises with hoop stress h and axial stress s is
sqrt(s^2 - s*h + h^2). Its minimum over s is sqrt(3)/2 * abs(h), at s = h/2.
"""

import math

import pytest

from digitalmodel.structural.analysis.wall_thickness_mt_report import (
    _find_limit_bisection,
)

A = 0.01  # m^2
Z = 0.0002  # m^3
ALLOW = 200e6  # Pa, f_d = 1.0 times SMYS


@pytest.mark.parametrize("vary", ["T", "M"])
@pytest.mark.parametrize("sign", [1, -1])
def test_infeasible_hoop_returns_empty_limit(vary, sign):
    """Hoop 300 MPa, allowable 200 MPa: minimum utilisation 0.866*1.5 = 1.299.

    At main the search reported 45.776 N and 29.297 N*m limits here.
    """
    limit = _find_limit_bisection(
        A, Z, 300e6, ALLOW, 1.0, T_fixed=0.0, M_fixed=0.0, vary=vary, search_sign=sign,
    )
    assert math.isnan(limit)


def test_bracket_starts_at_feasible_minimum():
    """Hoop 220 MPa: zero tension fails (1.1) but tension relieves it.

    s^2 - 220 s + 220^2 = 200^2 gives s = (220 + sqrt(14800)) / 2
    = 170.8276 MPa, so the tension limit is 170.8276e6 * 0.01 = 1.708276 MN.
    Compression only moves s away from h/2, so that direction is empty.
    """
    expected = (220e6 + math.sqrt(220e6**2 - 4 * (220e6**2 - ALLOW**2))) / 2 * A
    t_pos = _find_limit_bisection(
        A, Z, 220e6, ALLOW, 1.0, T_fixed=0.0, M_fixed=0.0, vary="T", search_sign=1,
    )
    t_neg = _find_limit_bisection(
        A, Z, 220e6, ALLOW, 1.0, T_fixed=0.0, M_fixed=0.0, vary="T", search_sign=-1,
    )
    assert t_pos == pytest.approx(expected, abs=100.0)
    assert expected == pytest.approx(1.708276e6, rel=1e-6)
    assert math.isnan(t_neg)


def test_feasible_origin_is_unchanged():
    """Zero hoop: pure tension limit is ALLOW * A = 2.0 MN (100 N tolerance)."""
    t_pos = _find_limit_bisection(
        A, Z, 0.0, ALLOW, 1.0, T_fixed=0.0, M_fixed=0.0, vary="T", search_sign=1,
    )
    m_pos = _find_limit_bisection(
        A, Z, 0.0, ALLOW, 1.0, T_fixed=0.0, M_fixed=0.0, vary="M", search_sign=1,
    )
    assert t_pos == pytest.approx(2.0e6, abs=100.0)
    assert m_pos == pytest.approx(ALLOW * Z, abs=100.0)
