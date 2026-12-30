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


def epoch_csv(cfg, tmp_path, times_text):
    rows = "\n".join(f"{t},{x}" for t, x in zip(times_text, [1, 0, -1, 0] * 4))
    (tmp_path / "tone.csv").write_text("t,x\n" + rows + "\n")
    cfg["Analysis"] = {"analysis_root_folder": str(tmp_path)}
    cfg["data"] = {"type": "csv", "groups": [{"label": "tone", "file_name": "tone.csv",
                                              "columns": {"signal": "x", "time": "t"}}]}
    cfg["fft"]["filter"]["flag"] = False
    return cfg


@pytest.mark.parametrize("rate,places", [(60, 6), (30, 6), (128, 4)])
def test_rounded_csv_clock(cfg, tmp_path, monkeypatch, rate, places):
    times = [f"{k / rate:.{places}f}" for k in range(16)]
    obj = TimeSeriesComponents(epoch_csv(cfg, tmp_path, times))
    saved = {}
    monkeypatch.setattr(obj, "save_fft_results",
                        lambda c, signal, *a, **kw: saved.update(signal) or c)
    obj.window_averaged_fft(cfg)
    fft = saved["fft"]
    # The CSV tone repeats every four samples, including on the rounded clock.
    assert fft.loc[fft.power.idxmax(), "fft_freq"] == pytest.approx(rate / 4, rel=0.002)


def test_epoch_timestamps(cfg, tmp_path, monkeypatch):
    # 1700000000.0 to 1700000001.5 in exact 0.1 s decimals. Doubles round the
    # intervals to 0.0999999 and 0.1000001 s; the record is still uniform.
    times = [f"1700000000.{k}" if k < 10 else f"1700000001.{k - 10}" for k in range(16)]
    cfg = epoch_csv(cfg, tmp_path, times)
    obj = TimeSeriesComponents(cfg)
    saved = {}
    monkeypatch.setattr(obj, "save_fft_results",
                        lambda c, signal, *a, **kw: saved.update(signal) or c)
    obj.window_averaged_fft(cfg)
    fft = saved["fft"]
    # Four samples per cycle at 10 Hz: 2.5 Hz (1.5 s / 15 intervals = 0.1 s).
    assert fft.loc[fft.power.idxmax(), "fft_freq"] == pytest.approx(2.5, rel=1e-9)


@pytest.mark.parametrize("times", [
    ["1700000000.0", "1700000000.1", "1700000000.2", "1700000000.3"] * 4,  # repeats
    [str(1700000000 + k / 10 + (1e-5 if k == 5 else 0)) for k in range(16)],  # 10 µs jitter
])
def test_epoch_irregular(cfg, tmp_path, monkeypatch, times):
    cfg = epoch_csv(cfg, tmp_path, times)
    obj = TimeSeriesComponents(cfg)
    monkeypatch.setattr(obj, "save_fft_results", lambda *a, **kw: cfg)
    with pytest.raises(ValueError, match="uniform"):
        obj.window_averaged_fft(cfg)


@pytest.mark.parametrize("component", [TimeSeriesComponents, Bop])
def test_date_integration(component, cfg):
    from datetime import date
    days = [date(2026, 1, 1), date(2026, 1, 2), date(2026, 1, 3)]
    df = pd.DataFrame({"day": days, "a": [2.] * 3})
    component(cfg).integration_for_df(df, {"label": "case"})
    # One day is 86400 s: 2 × [0, 86400, 172800].
    assert df.single_integration_a.tolist() == pytest.approx([0, 172800, 345600])


@pytest.mark.parametrize("component", [TimeSeriesComponents, Bop])
@pytest.mark.parametrize("times", [[0, np.nan, 2], [True, False, True], ["0", "1", "2"],
                                   [np.timedelta64(0, "s"), 1, 2]])
def test_integration_refuses_bad_times(component, cfg, times):
    df = pd.DataFrame({"t": pd.Series(times, dtype=object), "a": [2.] * 3})
    with pytest.raises((TypeError, ValueError)):
        component(cfg).integration_for_df(df, {"label": "case"})


@pytest.mark.parametrize("component", [TimeSeriesComponents, Bop])
def test_int32_times(component, cfg):
    df = pd.DataFrame({"t": np.array([0, 1, 2], dtype=np.int32), "a": [2.] * 3})
    component(cfg).integration_for_df(df, {"label": "case"})
    assert df.single_integration_a.tolist() == pytest.approx([0, 2, 4])


@pytest.mark.parametrize("component", [TimeSeriesComponents, Bop])
@pytest.mark.parametrize("times", [[0, 1, 2, 0, 1], [0, 1, 1, 2]])
def test_integration_rejects_non_increasing_clock_before_writing(component, cfg, times):
    frame = pd.DataFrame({"t": np.array(times, dtype=np.int32), "a": 2})
    obj = component(cfg)
    with pytest.raises(ValueError, match="increasing"):
        obj.integration_for_df(frame, {"label": "case"})
    assert list(frame) == ["t", "a"]
    assert not hasattr(obj, "output_integration_case")


@pytest.mark.parametrize("component", [TimeSeriesComponents, Bop])
def test_integration_checks_all_measurements_before_writing(component, cfg):
    obj = component(cfg)
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.inf, None,
                np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, "bad"):
        frame = pd.DataFrame({"t": [0, .5, 1.5], "a": np.int32(2),
                              "b": pd.Series([2, bad, 2], dtype=object)})
        with pytest.raises((TypeError, ValueError), match="b"):
            obj.integration_for_df(frame, {"label": "case"})
        assert list(frame) == ["t", "a", "b"]
    frame = pd.DataFrame({"t": [0, .5, 1.5], "a": np.int32(2)})
    obj.integration_for_df(frame, {"label": "case"})
    # a = 2 and zero initial conditions give v = 2t and x = t².
    assert frame.single_integration_a.tolist() == [0, 1, 3]
    assert frame.double_integration_a.tolist() == [0, .25, 2.25]
