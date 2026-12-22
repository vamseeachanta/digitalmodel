"""Hand-worked checks of the API RP 1111 (2009) wall sizing building blocks."""
import math

import pytest

from digitalmodel.subsea.pipeline import api_rp_1111_wall_sizing as A


def test_pressure_terms():
    # 2 * 450 * 0.025 = 22.5 MPa for D/t = 40
    assert A.api_yield_collapse_pressure(0.4, 0.01, 450.0) == pytest.approx(22.5)
    assert A.api_hydrotest_pressure(20.0) == pytest.approx(25.0)
    assert A.api_burst_test_limit(40.0) == pytest.approx(36.0)
    assert A.api_burst_test_limit(40.0, 0.75) == pytest.approx(30.0)
    lim = A.api_pressure_limits_from_test(25.0)
    assert lim["design"] == pytest.approx(20.0) and lim["incidental"] == pytest.approx(22.5)


def test_tension_terms():
    area = math.pi / 4 * (0.4**2 - 0.38**2)
    ty = A.api_yield_tension(0.4, 0.01, 450.0)
    assert ty == pytest.approx(450e6 * area)
    assert A.api_longitudinal_load_ratio(0.5 * ty, 0.4, 0.01, 450.0) == pytest.approx(0.5)
    assert A.api_combined_load_root(30.0, 0.0, 50.0, 0.8 * ty, ty) == pytest.approx(1.0)
    # a non-unit norm separates the root from the sum of squares: sqrt(0.3^2 + 0.4^2) = 0.5, not 0.25
    assert A.api_combined_load_root(15.0, 0.0, 50.0, 0.4 * ty, ty) == pytest.approx(0.5)
    assert A.api_combined_load_root(25.0, 10.0, 50.0, 0.4 * ty, ty) == pytest.approx(0.5)


def test_bending_terms():
    assert A.api_bending_buckling_strain(0.4, 0.01) == pytest.approx(0.0125)
    g = 1 / (1 + 20 * 0.005)
    fc = A.api_errata_collapse_factor(0.7, g)
    assert fc == pytest.approx(0.77)
    # no net external pressure: limit = eps_b * g
    assert A.api_bending_strain_limit(0.0125, 5.0, 5.0, 20.0, fc, g) == pytest.approx(0.0125 * g)
    assert A.api_bending_strain_limit(0.0125, 10.0, 0.0, 20.0, fc, g) == pytest.approx(0.0125 * (g - 10 / fc / 20))
