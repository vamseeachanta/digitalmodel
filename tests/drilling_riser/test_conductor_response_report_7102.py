"""conductor_response hand values and F22 refusals (report revision K, #7102)."""
import math

import pytest

from digitalmodel.drilling_riser.conductor_response import solve_conductor_moment

CASE = dict(shear_n=100.0e3, stand_off_m=5.0, soil_modulus_n_per_m2=4.0e5, ei_nm2=1.0e9)


def analytic_peak(h, h_stack, beta):
    """Hetenyi semi-infinite beam: peak where tan(beta x) = 1 / (1 + 2 beta h_stack)."""
    bx = math.atan(1.0 / (1.0 + 2.0 * beta * h_stack))
    m0 = h * h_stack
    return bx / beta, math.exp(-bx) * (m0 * (math.cos(bx) + math.sin(bx)) + h / beta * math.sin(bx))


def test_hand_values_of_the_synthetic_conductor():
    r = solve_conductor_moment(**CASE)
    assert r.beta_per_m == pytest.approx((4.0e5 / (4.0 * 1.0e9)) ** 0.25, rel=1e-12)
    assert r.beta_per_m == pytest.approx(0.1, rel=1e-12)
    assert r.stand_off_moment_nm == pytest.approx(500.0e3, rel=1e-12)
    assert r.moment_nm[0] == pytest.approx(500.0e3, rel=1e-12)
    x_peak, m_peak = analytic_peak(100.0e3, 5.0, 0.1)
    assert x_peak == pytest.approx(10.0 * math.atan(0.5), rel=1e-12)
    assert m_peak == pytest.approx(0.628985 * 1118034.0, rel=1e-6)  # e^-atan(0.5) (M0 (c + s) + H s / b)
    # The grid maximum is a sample: it never exceeds the analytic peak.
    assert r.max_moment_nm <= m_peak
    assert r.max_moment_nm == pytest.approx(m_peak, rel=5e-4)


@pytest.mark.parametrize("kw, word", [
    (dict(CASE, soil_modulus_n_per_m2=1.0e300, ei_nm2=1.0e-10), "beta"),
    (dict(CASE, soil_modulus_n_per_m2=1.0e-300, ei_nm2=1.0e300), "beta"),
    (dict(CASE, shear_n=1.0e200, stand_off_m=1.0e200), "moment"),
])
def test_f22_overflow_and_underflow_raise_value_error(kw, word):
    with pytest.raises(ValueError, match=word):
        solve_conductor_moment(**kw)
