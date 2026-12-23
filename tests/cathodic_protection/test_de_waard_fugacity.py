"""de Waard-Milliams CO2 rate: no step at 10 bar, continuous fugacity (issue #6051)."""

import math

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.cathodic_protection.corrosion_rate import (
    CO2CorrosionInput,
    de_waard_milliams_co2,
)


def _rate(**kw):
    return de_waard_milliams_co2(CO2CorrosionInput(**kw)).corrosion_rate_mm_yr


def test_rate_continuous_across_10_bar():
    """Benchmark co2-dwm-continuous-at-10bar: 60 degC, pH 4, 10.001 vs 10 bar.

    Expected ratio (10.001 / 10)^0.67 = 1.000067; the old step gave 0.900059.
    """
    ratio = _rate(temperature_c=60.0, co2_partial_pressure_bar=10.001, ph=4.0) / _rate(
        temperature_c=60.0, co2_partial_pressure_bar=10.0, ph=4.0
    )
    assert ratio == pytest.approx((10.001 / 10.0) ** 0.67, abs=1e-3)


def test_rate_rises_monotonically_with_pco2():
    pressures = [1.0, 5.0, 9.99, 10.0, 10.01, 20.0, 50.0]
    rates = [_rate(temperature_c=60.0, co2_partial_pressure_bar=p, ph=4.0) for p in pressures]
    assert all(b > a for a, b in zip(rates, rates[1:]))


def test_no_total_pressure_means_no_correction_at_high_pco2():
    """Without total pressure, pCO2 is used directly (a = 1).

    Calculation from the simplified base equation, log10 V = 5.8 - 1710/T + 0.67 log10 pCO2:
    60 degC, 20 bar, pH 4 (no pH adjustment): 10^(5.8 - 1710/333.15) * 20^0.67
    = 34.5833 mm/y.
    """
    r = de_waard_milliams_co2(
        CO2CorrosionInput(temperature_c=60.0, co2_partial_pressure_bar=20.0, ph=4.0)
    )
    assert r.fugacity_correction == 1.0
    assert r.corrosion_rate_mm_yr == pytest.approx(34.5833, abs=5e-4)


def test_fugacity_coefficient_from_total_pressure():
    """de Waard, Lotz & Milliams (1991): log10 a = P (0.0031 - 1.4 / T[K]).

    60 degC, P = 10 bar: log10 a = 10 (0.0031 - 1.4/333.15) = -0.0110231,
    a = 0.974938; the rate takes fCO2 = a pCO2, so it scales by a^0.67 = 0.983138.
    """
    base = _rate(temperature_c=60.0, co2_partial_pressure_bar=2.0, ph=4.0)
    r = de_waard_milliams_co2(
        CO2CorrosionInput(
            temperature_c=60.0, co2_partial_pressure_bar=2.0, ph=4.0, total_pressure_bar=10.0
        )
    )
    assert r.fugacity_correction == pytest.approx(0.974938, abs=1e-6)
    assert r.corrosion_rate_mm_yr / base == pytest.approx(0.983138, abs=1e-4)


def test_numpy_int32_and_int_inputs():
    r = de_waard_milliams_co2(
        CO2CorrosionInput(
            temperature_c=np.int32(60),
            co2_partial_pressure_bar=np.int32(2),
            ph=4.0,
            total_pressure_bar=np.int32(10),
        )
    )
    assert r.fugacity_correction == pytest.approx(0.974938, abs=1e-6)


@pytest.mark.parametrize("bad", [math.nan, 0.0, -5.0, 1.0])
def test_total_pressure_rejects_nan_nonpositive_and_below_pco2(bad):
    with pytest.raises(ValidationError):
        CO2CorrosionInput(
            temperature_c=60.0, co2_partial_pressure_bar=2.0, total_pressure_bar=bad
        )


def test_nan_temperature_rejected():
    with pytest.raises(ValidationError):
        CO2CorrosionInput(temperature_c=math.nan, co2_partial_pressure_bar=2.0)


def test_no_total_pressure_keeps_ph_adjustment():
    """Omitting P still applies the pH adjustment above pH 4.

    Default pH 4.5: 34.583349 / 10^(0.32 * 0.5) = 34.583349 / 1.445440 = 23.9258 mm/y.
    """
    r = de_waard_milliams_co2(CO2CorrosionInput(temperature_c=60.0, co2_partial_pressure_bar=20.0))
    assert r.fugacity_correction == 1.0
    assert r.corrosion_rate_mm_yr == pytest.approx(23.9258, abs=5e-4)
