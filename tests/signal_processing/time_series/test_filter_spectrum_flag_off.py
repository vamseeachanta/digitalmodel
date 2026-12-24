# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""``TimeSeriesComponents.filter_spectrum`` with the band-pass filter off (#6332).

Before the fix the bounds were assigned only when ``fft.filter.flag`` was
true, so a false flag raised ``UnboundLocalError`` and a ``filter`` mapping
without ``flag`` raised ``KeyError``. With the filter off or absent the
spectrum is returned unfiltered; with it on, only bins strictly inside
(min_frequency, max_frequency) are kept.
"""

import numpy as np
import pandas as pd
import pandas.testing as pdt
import pytest

from digitalmodel.signal_processing.time_series.time_series_components import (
    TimeSeriesComponents,
)

FREQS = np.array([0.0, 0.5, 1.0, 2.0, 50.0, 100.0, 150.0])


def _spectrum():
    return pd.DataFrame(
        {"fft_freq": FREQS, "power": np.arange(len(FREQS), dtype=float)}
    )


@pytest.mark.parametrize(
    "fft_cfg",
    [
        {"filter": {"flag": False}},
        {"filter": {"flag": False, "min_frequency": 1, "max_frequency": 100}},
        {},
        {"filter": None},
        {"filter": {"band_pass": {"flag": False}}},
    ],
    ids=["flag-false", "flag-false-with-bounds", "no-filter-key", "filter-none", "no-flag-key"],
)
def test_filter_off_returns_spectrum_unfiltered(fft_cfg):
    spectrum = _spectrum()
    result = TimeSeriesComponents().filter_spectrum({"fft": fft_cfg}, spectrum)
    pdt.assert_frame_equal(result, _spectrum())


def test_filter_on_keeps_strict_interior_bins():
    cfg = {"fft": {"filter": {"flag": True, "min_frequency": 1, "max_frequency": 100}}}
    result = TimeSeriesComponents().filter_spectrum(cfg, _spectrum())
    # 1 Hz and 100 Hz are excluded: the band is the open interval.
    assert result["fft_freq"].tolist() == [2.0, 50.0]
    assert result["power"].tolist() == [3.0, 4.0]


def test_csv_window_fft_with_filter_off_writes_full_spectrum(tmp_path):
    """The reproduction in #6332: a CSV group with ``filter.flag`` false."""
    n, window, dt = 1024, 256, 0.001
    time = np.arange(n) * dt
    signal = np.sin(2 * np.pi * 125.0 * time)
    pd.DataFrame({"time": time, "signal": signal}).to_csv(
        tmp_path / "record.csv", index=False
    )
    cfg = {
        "basename": "time_series",
        "Analysis": {
            "analysis_root_folder": str(tmp_path),
            "result_folder": str(tmp_path),
            "file_name_for_overwrite": "case",
        },
        "data": {
            "type": "csv",
            "groups": [
                {
                    "file_name": str(tmp_path / "record.csv"),
                    "label": "_g1",
                    "columns": {"time": "time", "signal": "signal"},
                }
            ],
        },
        "fft": {
            "window": {"size": window, "moving_average": {"flag": False}},
            "filter": {"flag": False},
        },
    }
    TimeSeriesComponents(cfg).window_averaged_fft(cfg)
    written = pd.read_csv(tmp_path / "case_g1_signal_fft.csv")
    unfiltered = TimeSeriesComponents(cfg).fft_window_analysis(cfg, signal.tolist(), dt)
    assert len(written) == len(unfiltered)
    assert written["fft_freq"].min() == pytest.approx(0.0)
    peak = written.loc[written["power"].idxmax(), "fft_freq"]
    assert peak == pytest.approx(125.0)
    assert cfg["time_series"]["csv"]["signal_fft"].endswith("case_g1_signal_fft.csv")
