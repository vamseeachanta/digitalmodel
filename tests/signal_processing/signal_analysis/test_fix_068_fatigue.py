"""Hand cases for N = A/S³, S in MPa and Miner damage n/N."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.signal_processing.signal_analysis.fatigue.curves import SNCurve
from digitalmodel.signal_processing.signal_analysis.fatigue.damage import FatigueDamageCalculator
from digitalmodel.signal_processing.signal_analysis.filters.frequency import FrequencyFilter


def damage(rows, params=None, correction=None, method="miners"):
    cycles = pd.DataFrame(rows, columns=["range", "mean", "count"], index=[0] * len(rows))
    return FatigueDamageCalculator(method).calculate_damage(
        cycles, params or {}, correction
    )["total_damage"]


@pytest.mark.parametrize("count", [200000, 200000.0])
def test_duplicate_labels(count):
    # Zero mean leaves both ranges unchanged. 200000 (200³ + 50³) / 10¹².
    assert damage([(200, 0, count), (50, 0, count)], {}, "goodman") == pytest.approx(1.625)


def test_exported_bilinear():
    curve = SNCurve("bilinear", A=1e11, m=3., m2=5., N_transition=1e6)
    # Above the knee, 10¹¹/100³ = 100000 allowable cycles.
    assert damage([(100, 0, 200000)], curve.get_curve_parameters()) == pytest.approx(2)


@pytest.mark.parametrize("extra", [{}, {"curve_id": None}, {"curve_id": "user-curve"}])
def test_exported_bilinear_keeps_curve_defaults(extra):
    # A curve id that names no catalogue record changes nothing. Defaults A = 10¹², m = 3: knee at (10¹²/10⁶)^(1/3) = 100 MPa.
    # Continuity A2 = 10⁶ · 100⁴ = 10¹⁴, N(50) = 10¹⁴/50⁴ = 1.6e7 cycles,
    # D = 2e7 / 1.6e7 = 1.25 (the legacy A2 = 10¹⁵ gave 0.125).
    curve = SNCurve("bilinear", N_transition=1e6, m2=4, **extra)
    assert curve.get_allowable_cycles(50.) == pytest.approx(1.6e7)
    assert damage([(50, 0, 2e7)], curve.get_curve_parameters()) == pytest.approx(1.25)


@pytest.mark.parametrize("method,mean",[("goodman", 1000), ("soderberg", 800),
                                        ("gerber", 1000), ("gerber", -1000)])
def test_singular_mean(method, mean):
    with pytest.raises(ValueError, match="stress"):
        damage([(100., mean, 0.5)], {}, method)


@pytest.mark.parametrize("kind,n", [("power_law", 11), ("basquin", 3)])
def test_fit_observed_failures(kind, n):
    stress = 100. + 10 * np.arange(n)
    data = pd.DataFrame({"stress_range": stress, "cycles_to_failure": 1e12 / stress**3})
    fit = SNCurve.from_test_data(data, kind)
    assert fit.get_allowable_cycles(100.) == pytest.approx(1e6)


def test_wj_reference():
    curve = SNCurve("standard", standard="API", **{"class": "WJ"})
    with pytest.raises(ValueError, match="fatigue_limit"):
        damage([(100, 0, 2000000)], curve.get_curve_parameters(), method="nonlinear")


def test_threshold_split():
    # D = 0.30 + 1.2 (0.95 - 0.30), independent of grouping.
    for n in (1, 95):
        assert damage([(100, 0, 950000 / n)] * n, method="modified_miners") == pytest.approx(1.08)


def test_bandstop_dc():
    # A constant is entirely at 0 Hz, outside the 2 to 5 Hz stop band.
    out = FrequencyFilter().bandstop_filter(np.ones(2000), 2, 5, 1000)
    np.testing.assert_allclose(out, 1., atol=1e-9)


def test_bandstop_response():
    # Response from the sections: unity at 0 Hz (pass band) and a stop-band
    # gain near 1.5e-4 at 3 Hz. The sos2tf polynomial gave 1.46 and 0.44.
    filt = FrequencyFilter()
    filt.bandstop_filter(np.ones(2000), 2, 5, 1000)
    w, h = filt.get_frequency_response(fs=1000, worN=1000)
    assert w[0] == 0 and w[6] == 3  # 0.5 Hz spacing
    assert abs(h[0]) == pytest.approx(1, abs=1e-9)
    assert abs(h[6]) < 1e-3
    # A later polynomial design drops the stored sections.
    filt.design_filter(5, 1000, btype="lowpass")
    assert filt.last_sos is None
