"""TimeSeriesComponents.sample_window_averaged_fft on its built-in sample series.

The earlier version patched ``digitalmodel.engine.engine`` with a MagicMock,
called the mock with a missing ``sample_window_fft.yml`` and asserted nothing.

Hand values: 1000 samples at dt = 0.02 s split into two 500-sample windows
(10 s each), so the bin width is 1/10 = 0.1 Hz and the 0.2 Hz tone of the
sample series is bin 2. The window average is the arithmetic mean of the two
windows' |X[2]|^2, computed here with numpy.fft.fft on each window.
"""

import numpy as np
import pytest

from digitalmodel.signal_processing.time_series.time_series_components import (
    TimeSeriesComponents,
)

FFT_CFG = {
    "time_step": 0.02,
    "window": {"size": 500, "moving_average": {"flag": False}},
    "filter": {"flag": False, "band_pass": {"flag": False}},
    "peaks": {"flag": False},
}


def test_window_average_is_the_mean_of_the_window_powers():
    cfg = {"fft": dict(FFT_CFG)}
    obj = TimeSeriesComponents(cfg)
    # Only the file and plot output is skipped; the FFT itself runs.
    obj.save_fft_results = lambda cfg, signal_dict, filtered, label=None: cfg
    obj.plot_fft_results = lambda cfg: None
    signal_dict, _ = obj.sample_window_averaged_fft(cfg)
    signal = np.asarray(signal_dict["time_trace"])
    spectrum = signal_dict["fft"]
    assert len(signal) == 1000
    np.testing.assert_allclose(spectrum["fft_freq"], np.arange(251) * 0.1, rtol=1e-12)
    assert np.isfinite(spectrum["power"]).all()
    peak = spectrum["power"].iloc[1:].idxmax()
    assert spectrum.loc[peak, "fft_freq"] == pytest.approx(0.2, rel=1e-12)
    windows = [np.fft.fft(signal[k * 500 : (k + 1) * 500])[2] for k in range(2)]
    expected = np.mean([abs(x) ** 2 for x in windows])
    assert spectrum.loc[peak, "power"] == pytest.approx(expected, rel=1e-9)
