"""Input sweep #5364 (PRO-70), motion forecast: NaN and meaningless negatives are refused.

Each case gives a valid call (it must not raise) and the inputs the sweep
showed returning a number. Each bad input must now raise ValueError.
"""

import math

import numpy as np
import pytest

from digitalmodel.motion_forecast import reconstruct, wave_forecast, wave_source

NAN = math.nan
OMEGA = np.linspace(0.2, 2.0, 10)

CASES = {
    "wavenumber": (reconstruct.wavenumber, dict(omega=0.6, water_depth=100.0), [dict(omega=-0.6)]),
    "directional_spread": (wave_forecast.directional_spread,
                           dict(headings=[0.0, 15.0, 30.0], mean_heading=0.0, s=10.0),
                           [dict(headings=[0.0, NAN, 30.0]), dict(s=-10.0)]),
    "synthesize_directional_forecast": (wave_forecast.synthesize_directional_forecast,
                                        dict(hs=2.5, tp=10.0, gamma=3.3, n_dir=3),
                                        [dict(hs=NAN), dict(hs=-2.5), dict(gamma=-3.3), dict(n_dir=-3),
                                         dict(dir_halfwidth=-30.0), dict(spread_s=-10.0), dict(spread_s=NAN)]),
    "jonswap_spectrum": (wave_source.jonswap_spectrum, dict(omega=OMEGA, hs=2.5, tp=10.0),
                         [dict(hs=NAN), dict(tp=-10.0), dict(gamma=-3.3), dict(omega=-OMEGA)]),
    "bin_spectrum": (wave_source.bin_spectrum, dict(omega=OMEGA, d_omega=np.full(10, 0.2), hs=2.5, tp=10.0),
                     [dict(d_omega=np.full(10, -0.2)), dict(hs=-2.5)]),
    "synthesize_forecast": (wave_source.synthesize_forecast, dict(hs=2.5, tp=10.0, n_components=50, horizon=90.0),
                            [dict(hs=NAN), dict(tp=-10.0), dict(gamma=NAN), dict(horizon=-90.0)]),
}


@pytest.mark.parametrize("name", sorted(CASES))
def test_valid_call_runs(name):
    function, kwargs, _ = CASES[name]
    function(**kwargs)


@pytest.mark.parametrize("name, bad", [(n, b) for n in sorted(CASES) for b in CASES[n][2]],
                         ids=lambda v: v if isinstance(v, str) else ",".join(f"{k}" for k in v))
def test_bad_input_is_refused(name, bad):
    function, kwargs, _ = CASES[name]
    with pytest.raises(ValueError):
        function(**dict(kwargs, **bad))


def test_zero_spreading_exponent_gives_uniform_weights():
    # s = 0 is the uniform-spreading limit of cos-2s (Codex review on #5399).
    weights = wave_forecast.directional_spread(np.array([-90.0, 0.0, 90.0]), 0.0, 0.0)
    np.testing.assert_allclose(weights, [1.0 / 3.0] * 3)
    forecast = wave_forecast.synthesize_directional_forecast(hs=2.5, tp=10.0, n_dir=3, spread_s=0.0)
    assert len(forecast.components) == 32 * 3


def test_calm_sea_gives_zero_spectrum():
    # hs = 0 is a calm sea, not an invalid input (Codex review on #5399).
    np.testing.assert_array_equal(wave_source.jonswap_spectrum(OMEGA, 0.0, 10.0), np.zeros_like(OMEGA))
    np.testing.assert_array_equal(
        wave_source.bin_spectrum(OMEGA, np.full(10, 0.2), 0.0, 10.0), np.zeros_like(OMEGA))
    for forecast in (wave_source.synthesize_forecast(hs=0.0, tp=10.0),
                     wave_forecast.synthesize_directional_forecast(hs=0.0, tp=10.0, n_dir=3)):
        assert forecast.components
        assert all(c.amplitude == 0.0 for c in forecast.components)
