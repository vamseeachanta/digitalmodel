"""#6212: a calm sea (hs = 0 gives a zero spectrum) is refused with ValueError, not ZeroDivisionError.

The metocean benchmark case ``spectrum-statistics-calm-sea`` found that
``spectrum_statistics`` divided m0 by m2 with both zero. ``energy_period_from_spectrum``
already refused the same spectrum with a ValueError naming m0.
"""

import numpy as np
import pytest

from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra

WS = WaveSpectra()


@pytest.fixture
def calm():
    return WS.jonswap(0.0, 10.0)


@pytest.mark.parametrize("reducer", ["spectrum_statistics", "zero_crossing_period_from_spectrum",
                                     "energy_period_from_spectrum"])
def test_calm_sea_reducers_raise_value_error(calm, reducer):
    with pytest.raises(ValueError, match="zero-energy spectrum"):
        getattr(WS, reducer)(*calm)


def test_calm_sea_height_and_power_stay_zero(calm):
    assert WS.significant_height_from_spectrum(*calm) == 0.0
    assert WS.wave_power(*calm) == 0.0


def test_explicit_zero_spectrum_on_a_grid():
    w = np.linspace(0.02, 9.42, 200)
    with pytest.raises(ValueError, match="m0 = 0"):
        WS.spectrum_statistics(w, np.zeros_like(w))


def test_live_sea_unchanged():
    stats = WS.spectrum_statistics(*WS.pierson_moskowitz(5.0, 10.0))
    assert stats["Hs_m"] == pytest.approx(5.0, rel=1e-9)
    assert stats["Tz_s"] == pytest.approx(7.103707, rel=0.01)  # 0.7103707 Tp, closed form
