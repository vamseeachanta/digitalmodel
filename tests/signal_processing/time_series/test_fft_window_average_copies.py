# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Window averaging in the two remaining ``fft_window_analysis`` copies.

Issue 6004: K window spectra were summed and divided by K + 1. The class in
``signal_processing/time_series/time_series_components.py`` was corrected
earlier (``test_fft_window_average.py``); this file covers the alternate class
``time_series_components_bop.py`` and the infrastructure copy
``infrastructure/utils/time_series_components.py``.

Source: Welch, IEEE Trans. Audio Electroacoust. AU-15 (1967), 70-73; the
average of K segment periodograms divides by K.

Hand values: x[n] = 2 sin(2 pi 10 n / 256), 256-sample windows at
dt = 0.01 s. Bin 10 sits at 10 / (256 * 0.01) = 3.90625 Hz. The sine
completes whole cycles per window, so each window gives
|X[10]| = A N / 2 = 2 * 256 / 2 = 256 and |X[10]|^2 = 65536. The average of
K identical windows keeps these values for any K.
"""

import numpy as np
import pytest

from digitalmodel.infrastructure.utils.time_series_components import (
    TimeSeriesComponents as InfrastructureComponents,
)
from digitalmodel.signal_processing.time_series.time_series_components_bop import (
    TimeSeriesComponents as AlternateComponents,
)

DT = 0.01
WINDOW = 256
PEAK_FREQ = 10 / (WINDOW * DT)

# 4 windows (1024), 1 window (400) and 4 windows with a 76-sample tail (1100).
# Both copies need more than 1.5 windows of signal.
N_SAMPLES = [1024, 400, 1100]


def _cfg():
    return {
        "default": {
            "analysis": {
                "fft": {
                    "time_step": DT,
                    "filter": {"band_pass": {"flag": False}},
                    "window": {"size": WINDOW, "moving_average": {"flag": False}},
                    "peaks": {"flag": False},
                }
            }
        }
    }


def _signal(n):
    return 2.0 * np.sin(2 * np.pi * 10 * np.arange(n) / WINDOW)


def _peak_row(spectrum):
    row = spectrum.loc[np.isclose(spectrum.fft_freq, PEAK_FREQ)]
    assert len(row) == 1
    return row.iloc[0]


@pytest.mark.parametrize("n_samples", N_SAMPLES)
def test_alternate_class_divides_by_window_count(n_samples):
    spectrum = AlternateComponents(_cfg()).fft_window_analysis(_signal(n_samples))
    assert _peak_row(spectrum)["power"] == pytest.approx(65536, rel=1e-12)


@pytest.mark.parametrize("n_samples", N_SAMPLES)
def test_infrastructure_copy_divides_by_window_count(n_samples):
    spectrum = InfrastructureComponents(_cfg()).fft_window_analysis(_signal(n_samples))
    row = _peak_row(spectrum)
    assert np.abs(row["fft"]) == pytest.approx(256, rel=1e-12)
    assert row["power"] == pytest.approx(65536, rel=1e-12)


@pytest.mark.parametrize(
    "components", [AlternateComponents, InfrastructureComponents]
)
def test_average_equals_mean_of_window_powers(components):
    """Unequal windows: the average is the arithmetic mean of the K window powers."""
    signal = _signal(1024) * np.repeat([1.0, 2.0, 3.0, 4.0], WINDOW)
    obj = components(_cfg())
    spectrum = obj.fft_window_analysis(signal)
    expected = np.mean(
        [
            _peak_row(obj.fft_analysis(signal[k * WINDOW : (k + 1) * WINDOW])[0])["power"]
            for k in range(4)
        ]
    )
    # Window powers 65536 * (1, 4, 9, 16); mean 65536 * 7.5.
    assert expected == pytest.approx(65536 * 7.5, rel=1e-12)
    assert _peak_row(spectrum)["power"] == pytest.approx(expected, rel=1e-12)
