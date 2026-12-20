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
                                         dict(dir_halfwidth=-30.0)]),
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
