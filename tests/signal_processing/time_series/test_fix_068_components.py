"""Hand integrals and eight-point DFTs at four samples per second."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.signal_processing.time_series.time_series_components import TimeSeriesComponents
from digitalmodel.signal_processing.time_series.time_series_components_bop import (
    TimeSeriesComponents as Bop,
)


@pytest.fixture
def cfg():
    fft = {"time_step": .25, "filter": {},
           "window": {"size": 8, "moving_average": {"flag": False}}}
    return {"fft": fft, "default": {"analysis": {
        "fft": fft, "integration": {"solver": "trapz", "double": True},
    }}}


@pytest.mark.parametrize("component", [TimeSeriesComponents, Bop])
@pytest.mark.parametrize("times", [[0, 1, 2], [0, .5, 1.5]])
def test_elapsed_seconds(component, cfg, times):
    df = pd.DataFrame({"time": pd.to_datetime(times, unit="s"), "a": [2.] * 3})
    component(cfg).integration_for_df(df, {"label": "case"})
    assert df.single_integration_a.tolist() == pytest.approx(2 * np.array(times))
    assert df.double_integration_a.tolist() == pytest.approx(np.square(times))


@pytest.mark.parametrize("component", [TimeSeriesComponents, Bop])
def test_invalid_window(component, cfg):
    signal = np.tile([1., 0., -1., 0.], 4)
    signal[1] = np.nan
    args = (signal,) if component is Bop else (cfg, signal, .25)
    with pytest.raises(ValueError, match="finite"):
        component(cfg).fft_window_analysis(*args)


@pytest.mark.parametrize("pair,expected", [([3, 3], 3), ([2, 4], np.sqrt(10))])
def test_rms(cfg, pair, expected):
    obj = Bop(cfg)
    obj.fft_analysis_for_df(pd.DataFrame({"t": np.arange(16), "x": pair * 8}), {"label": "a"})
    assert obj.output_rms_signala_x == pytest.approx(expected)
    assert obj.output_rms_filtered_signala_x == pytest.approx(expected)


def test_irregular_csv(cfg, tmp_path, monkeypatch):
    t = np.arange(16) / 4
    t[0] = -.25
    pd.DataFrame({"t": t, "x": [1, 0, -1, 0] * 4}).to_csv(tmp_path / "tone.csv", index=False)
    cfg["Analysis"] = {"analysis_root_folder": str(tmp_path)}
    cfg["data"] = {"type": "csv", "groups": [{"label": "tone", "file_name": "tone.csv",
                                              "columns": {"signal": "x", "time": "t"}}]}
    cfg["fft"]["filter"]["flag"] = False
    obj = TimeSeriesComponents(cfg)
    monkeypatch.setattr(obj, "save_fft_results", lambda *a, **kw: cfg)
    with pytest.raises(ValueError, match="uniform"):
        obj.window_averaged_fft(cfg)


def test_nyquist(cfg):
    raw, _ = TimeSeriesComponents(cfg).fft_analysis(cfg, [1, -1] * 4)
    # All eight terms have the same sign at fs/2.
    assert raw["fft"].iloc[-1].fft_freq == 2
    assert raw["fft"].iloc[-1].power == pytest.approx(64)


def test_complex_average(cfg):
    cfg["fft"]["window"]["moving_average"] = {"flag": True, "window_size": 2}
    result = TimeSeriesComponents(cfg).fft_window_analysis(cfg, [0, 1, 0, -1] * 4, .25)
    assert result.loc[2, "fft"] == pytest.approx(-2j)  # (0 - 4j) / 2


def test_passband_tone(cfg):
    cfg["fft"]["filter"]["band_pass"] = {
        "flag": True, "frequency_minimum": .5, "frequency_maximum": 1.5,
    }
    tone = [1, 0, -1, 0] * 4  # 4 samples per cycle, 1 Hz
    _, filtered = TimeSeriesComponents(cfg).fft_analysis(cfg, tone)
    np.testing.assert_allclose(filtered["time_trace"], tone, atol=1e-12)
