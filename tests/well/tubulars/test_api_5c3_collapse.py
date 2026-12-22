"""Checks of the API Bulletin 5C3 collapse steps against the Bulletin's tabulated factors."""
import math

import pytest

from digitalmodel.well.tubulars import api_5c3_collapse as C
from digitalmodel.well.tubulars.casing import collapse_pressure


def test_formula_factors_match_table_for_80_ksi():
    # API Bulletin 5C3 (1994) Tables 2 and 3, grade 80 000 psi: A 3.071, B 0.0667,
    # C 1955 (Formulas 21-23) and F 1.998, G 0.0434 (Formulas 26-27)
    a, b, c = C.formula_factors(80000.0)
    assert (a, b, c) == pytest.approx((3.071, 0.0667, 1955.0), rel=2e-3)
    f, g = C.transition_factors(80000.0, a, b)
    assert (f, g) == pytest.approx((1.998, 0.0434), rel=2e-3)


def test_regime_pressures_and_limits():
    assert C.yield_collapse_pressure(10.0, 80000.0) == pytest.approx(2 * 80000 * 9 / 100)
    assert C.plastic_collapse_pressure(20.0, 80000.0, 3.0, 0.06, 2000.0) == pytest.approx(80000 * (0.15 - 0.06) - 2000)
    assert C.transition_collapse_pressure(25.0, 80000.0, 2.0, 0.04) == pytest.approx(80000 * (0.08 - 0.04))
    assert C.elastic_collapse_pressure(40.0) == pytest.approx(46.95e6 / (40 * 39**2))
    a, b, c = C.formula_factors(80000.0)
    f, g = C.transition_factors(80000.0, a, b)
    lim = C.collapse_regime_limits(80000.0, a, b, c, f, g)
    assert lim["yield_plastic"] < lim["plastic_transition"] < lim["transition_elastic"]
    # tabulated D/t range limits for 80 000 psi: 13.38, 22.47 and 31.02
    assert lim["yield_plastic"] == pytest.approx(13.38, abs=0.01)
    assert lim["plastic_transition"] == pytest.approx(22.47, abs=0.01)
    assert lim["transition_elastic"] == pytest.approx(31.02, abs=0.01)


@pytest.mark.parametrize("od,wt", [(9.625, 0.545), (13.375, 0.48), (20.0, 0.438), (7.0, 0.5)])
def test_rating_agrees_with_one_call_casing_function(od, wt):
    a, b, c = C.formula_factors(80000.0)
    f, g = C.transition_factors(80000.0, a, b)
    p, regime = C.collapse_pressure_from_factors(od / wt, 80000.0, a, b, c, f, g)
    p_ref, regime_ref = collapse_pressure(od, wt, 80000.0)
    assert p == pytest.approx(p_ref, rel=1e-9)
    assert regime == regime_ref


def test_axial_and_burst_terms():
    ao, ai = C.pipe_end_areas(10.0, 0.5)
    assert ao == pytest.approx(25 * math.pi) and ai == pytest.approx(20.25 * math.pi)
    s = C.axial_stress_from_effective_tension(1000.0, 10.0, 0.5, 0.0, 0.0)
    assert s == pytest.approx(1000 / (4.75 * math.pi))
    assert C.axial_stress_equivalent_yield(80000.0, 0.0) == pytest.approx(80000.0)
    # sa / Yp = 0.5: (sqrt(1 - 0.1875) - 0.25) Yp
    assert C.axial_stress_equivalent_yield(80000.0, 40000.0) == pytest.approx((math.sqrt(0.8125) - 0.25) * 80000)
    assert C.equivalent_external_pressure(5000.0, 1000.0, 20.0) == pytest.approx(5000 - 0.9 * 1000)
    assert C.burst_pressure(9.625, 0.545, 80000.0) == pytest.approx(2 * 80000 * 0.875 * 0.545 / 9.625)
    assert C.fluid_column_pressure(1000.0, 100.0) == pytest.approx(981000.0)
