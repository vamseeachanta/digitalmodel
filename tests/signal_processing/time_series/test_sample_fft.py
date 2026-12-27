"""TimeSeriesComponents.sample_fft on its built-in sample series.

The earlier version patched ``digitalmodel.engine.engine`` with a MagicMock,
called the mock with a missing ``sample_fft.yml`` and asserted nothing.

Hand values: the sample series is sin(2 pi t / 5) plus seeded noise, with
dt = 0.02 s on [0, 20) s, so N = 1000, the bin width is 1/(N dt) = 0.05 Hz
and the tone sits at 1/5 = 0.2 Hz (bin 4). The amplitude at that bin is
checked against numpy.fft.fft of the same series, an independent FFT.
"""

import numpy as np
import pytest

from digitalmodel.signal_processing.time_series.time_series_components import (
    TimeSeriesComponents,
)


@pytest.fixture
def components():
    cfg = {"fft": {"time_step": 0.02, "filter": {"flag": False, "band_pass": {"flag": False}}}}
    obj = TimeSeriesComponents(cfg)
    # Only the file and plot output is skipped; the FFT itself runs.
    obj.save_fft_results = lambda cfg, signal_dict, filtered, label=None: cfg
    obj.plot_fft_results = lambda cfg: None
    return obj, cfg


def test_sample_fft_peak_frequency_and_amplitude(components):
    obj, cfg = components
    signal_dict, _ = obj.sample_fft(cfg)
    signal = np.asarray(signal_dict["time_trace"])
    spectrum = signal_dict["fft"]
    assert len(signal) == 1000
    np.testing.assert_allclose(spectrum["fft_freq"], np.arange(500) * 0.05, rtol=1e-12)
    assert np.isfinite(spectrum["power"]).all()
    peak = spectrum["power"].iloc[1:].idxmax()
    assert spectrum.loc[peak, "fft_freq"] == pytest.approx(0.2, rel=1e-12)
    independent = abs(np.fft.fft(signal)[4])
    assert abs(spectrum.loc[peak, "fft"]) == pytest.approx(independent, rel=1e-9)
