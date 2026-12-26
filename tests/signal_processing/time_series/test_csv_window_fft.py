"""TimeSeriesComponents.window_averaged_fft on a CSV time series.

The earlier version patched ``digitalmodel.engine.engine`` with a MagicMock,
called the mock with a missing ``csv_window_fft.yml`` and asserted nothing.

Hand values for x[n] = 3 sin(2 pi 16 n / 256), t[n] = n / 256 s, 1024 rows,
256-sample windows: the time step read from the CSV is 1/256 s, the bin
width is 1 Hz and the tone is at 16 Hz. In each window X[16] = -j A N / 2,
so |X[16]| = 3 x 256 / 2 = 384 and |X[16]|^2 = 147456; the four windows are
identical, so their mean is the same. The 1 to 100 Hz filter keeps the bins
2 to 99 Hz (strict inequalities), 98 rows.
"""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.signal_processing.time_series.time_series_components import (
    TimeSeriesComponents,
)


def test_csv_window_fft_peak(tmp_path):
    n = np.arange(1024)
    pd.DataFrame(
        {"time": n / 256, "tension": 3 * np.sin(2 * np.pi * 16 * n / 256)}
    ).to_csv(tmp_path / "ts.csv", index=False)
    cfg = {
        "Analysis": {"analysis_root_folder": str(tmp_path)},
        "data": {
            "type": "csv",
            "groups": [
                {
                    "file_name": "ts.csv",
                    "label": "g1",
                    "columns": {"time": "time", "signal": "tension"},
                }
            ],
        },
        "fft": {
            "window": {"size": 256, "moving_average": {"flag": False}},
            "filter": {"flag": True, "min_frequency": 1.0, "max_frequency": 100.0},
            "peaks": {"flag": False},
        },
    }
    saved = {}
    obj = TimeSeriesComponents(cfg)

    def keep(cfg, signal_dict, filtered, label=None):
        # Only the file output is skipped; the FFT itself runs.
        saved[label] = signal_dict
        return cfg

    obj.save_fft_results = keep
    obj.window_averaged_fft(cfg)
    spectrum = saved["g1"]["fft"]
    np.testing.assert_array_equal(spectrum["fft_freq"], np.arange(2, 100))
    assert np.isfinite(spectrum["power"]).all()
    peak = spectrum["power"].idxmax()
    assert spectrum.loc[peak, "fft_freq"] == pytest.approx(16.0, rel=1e-12)
    assert spectrum.loc[peak, "power"] == pytest.approx(147456.0, rel=1e-9)
    assert abs(spectrum.loc[peak, "fft"]) == pytest.approx(384.0, rel=1e-9)
