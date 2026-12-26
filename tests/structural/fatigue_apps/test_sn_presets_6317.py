"""Issue #6317: API_WJ_in_air and Eurocode3_80 presets use rounded catalogue intercepts.

Comparators, worked by hand:

* API RP 2A-WSD 21st edition, Table 5.5.1-1, curve WJ in air: log a = 12.48,
  m = 3 to 1e7 cycles, then log a = 16.13, m = 5; no fatigue limit.
  Knee stress 10**((12.48 - 7)/3) = 67.09 MPa. At 100 MPa,
  N = 10**(12.48 - 6) = 3.020e6. At 30 MPa, N = 10**(16.13 - 5*log10 30)
  = 5.551e8 (finite, no fatigue limit).
* EN 1993-1-9 detail category 80: the category is the stress range at 2e6
  cycles, so log a1 = 3*log10 80 + log10 2e6 = 12.010; knee at 5e6 cycles,
  stress 80*(2/5)**(1/3) = 58.945 MPa (58.931 MPa from the rounded log a1); m = 5 below the knee, so
  log a2 = 5*log10 58.94 + log10 5e6 = 15.551; cut-off limit at 1e8 cycles,
  58.94*(5e6/1e8)**(1/5) = 32.37 MPa. At 80 MPa, N = 2.000e6.
"""

from math import inf, log10, nextafter

import pytest

from digitalmodel.structural.fatigue_apps.fatigue_damage import SNCurve


def knee_jump(curve):
    p = curve.parameters
    s_knee = 10 ** ((p["log_a1"] - log10(p["threshold_cycles"])) / p["m1"])
    n2 = 10 ** (p["log_a2"] - p["m2"] * log10(s_knee))
    return s_knee, n2 / p["threshold_cycles"]


def test_api_wj_preset_documents_rounded_knee():
    curve = SNCurve("API_WJ_in_air")
    s_knee, ratio = knee_jump(curve)
    assert s_knee == pytest.approx(67.09, abs=0.01)
    # 10**(16.13 - 5*(12.48 - 7)/3) gives the low-stress limit.
    assert curve.calculate_cycles_to_failure(nextafter(s_knee, 0)) == pytest.approx(
        9_923_541, abs=0.5
    )
    assert curve.calculate_cycles_to_failure(s_knee) == pytest.approx(10_000_000)
    assert 100 * (1 - ratio) == pytest.approx(0.76459, abs=1e-5)
    assert "0.76%" in curve.parameters["description"]
    assert curve.calculate_cycles_to_failure(100.0) == pytest.approx(3.020e6, rel=1e-3)
    assert curve.calculate_cycles_to_failure(30.0) == pytest.approx(5.551e8, rel=1e-3)


def test_eurocode3_cat80_preset_rounded_knee():
    curve = SNCurve("Eurocode3_80")
    p = curve.parameters
    assert p["log_a1"] == pytest.approx(3 * log10(80) + log10(2e6), abs=5e-4)
    s_knee, ratio = knee_jump(curve)
    # Exact knee 80*(2/5)**(1/3) = 58.945 MPa; the curve switches where the
    # rounded log a1 = 12.010 gives (10**12.010/5e6)**(1/3) = 58.931 MPa.
    assert s_knee == pytest.approx(58.931, abs=1e-3)
    assert ratio == pytest.approx(1.0, abs=0.002)
    assert curve.calculate_cycles_to_failure(80.0) == pytest.approx(2.0e6, rel=1e-3)
    assert p["endurance_limit"] == pytest.approx(32.37, abs=0.01)
    assert curve.calculate_cycles_to_failure(32.0) == inf
    assert curve.calculate_cycles_to_failure(40.0) == pytest.approx(
        10 ** (p["log_a2"] - 5 * log10(40.0)), rel=1e-12
    )
