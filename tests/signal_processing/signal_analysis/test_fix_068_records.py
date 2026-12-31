"""CSV-to-results checks with hand frequencies, cycles and elapsed seconds."""

import json
import sys
from pathlib import Path
from threading import Barrier

import numpy as np
import pandas as pd
import pytest

from digitalmodel.signal_processing.signal_analysis.core.rainflow import RainflowCounter
from digitalmodel.signal_processing.signal_analysis.orcaflex import __main__ as cli
from digitalmodel.signal_processing.signal_analysis.orcaflex.analyzer import TimeSeriesAnalyzer
from digitalmodel.signal_processing.signal_analysis.orcaflex.batch import BatchProcessor
from digitalmodel.signal_processing.signal_analysis.orcaflex.config import ConfigurationManager
from digitalmodel.signal_processing.signal_analysis.orcaflex.error_handling import SafeAnalyzer
from digitalmodel.signal_processing.signal_analysis.orcaflex.reader import GenericTimeSeriesReader


def record(path, rate=None, values=None):
    path.parent.mkdir(exist_ok=True)
    if values is None:
        values = np.cos(2 * np.pi * np.arange(256) / 8)
    data = {} if rate is None else {"Time": np.arange(len(values)) / rate}
    pd.DataFrame({**data, "Tension": values}).to_csv(path, index=False)
    return path


def peak(result):
    fft = result["columns"]["Tension"]["spectral"]["spectrum"]
    return fft.loc[fft.power.idxmax(), "frequency"]


@pytest.fixture
def config():
    return {"output": {"plots": {"enable": False}, "summary": {"format": "html"}},
            "batch": {"parallel": {"use_threads": True, "max_workers": 2}}}


def test_thread_rates(tmp_path, config, monkeypatch):
    files = [record(tmp_path / f"{rate}.csv", rate) for rate in (20, 40)]
    analyzer = TimeSeriesAnalyzer(config)
    analyze = analyzer._analyze_column
    ready = Barrier(2)

    def synchronized(*args, **kwargs):
        ready.wait(timeout=10)
        return analyze(*args, **kwargs)

    monkeypatch.setattr(analyzer, "_analyze_column", synchronized)
    results = BatchProcessor(analyzer, config).process_files(files)
    # f = sampling rate divided by eight samples per cycle.
    assert [peak(results[str(f)]) for f in files] == pytest.approx([2.5, 5])


def test_rate_override(tmp_path):
    sampling = {"auto_detect": False, "default_rate": 40}
    analyzer = TimeSeriesAnalyzer({"analysis": {"sampling": sampling}})
    assert peak(analyzer.process_file(record(tmp_path / "tone.csv"))) == pytest.approx(5)
    sampling["default_rate"] = 0
    with pytest.raises(ValueError, match="rate"):
        analyzer.process_file(tmp_path / "tone.csv")


def test_same_stems(tmp_path, config):
    files = [record(tmp_path / str(a) / "load.csv", 20, [0, a, 0, -a] * 64) for a in (10, 40)]
    output = tmp_path / "out"
    TimeSeriesAnalyzer(config).batch_process(files, output, parallel=False)
    ranges = [pd.read_csv(p)["range"].max() for p in output.rglob("rainflow_*.csv")]
    assert sorted(ranges) == [20, 80]


def test_corrected_input_refreshes_its_own_exports(tmp_path, config):
    output = tmp_path / "out"
    for directory, amplitude in [("a", 10), ("b", 40), ("a", 50)]:
        path = record(tmp_path / directory / "load.csv", 20, [0, amplitude, 0, -amplitude] * 64)
        TimeSeriesAnalyzer(config).process_file(path, output_dir=output)
    # Peak-to-peak ranges are twice the amplitudes. Only a/load.csv changed.
    assert pd.read_csv(output / "load/rainflow_Tension.csv")["range"].max() == 100
    assert pd.read_csv(output / "load_2/rainflow_Tension.csv")["range"].max() == 80
    assert len(list(output.rglob("rainflow_*.csv"))) == 2


@pytest.mark.parametrize("gap", [20, slice(None)], ids=["one-missing", "all-missing"])
def test_default_plots_export_good_column_after_gap(tmp_path, gap):
    path = tmp_path / "load.csv"
    out = tmp_path / "out"
    folder = out / "load"
    wave = np.tile(np.array([0, 10, 0, -10], dtype=np.int32), 64)
    frame = pd.DataFrame({"Time": np.arange(len(wave)) / 20, "A": wave.astype(float), "B": wave})
    frame.to_csv(path, index=False)
    assert TimeSeriesAnalyzer().process_file(path, output_dir=out)["analysis_complete"]
    assert pd.read_csv(folder / "rainflow_A.csv")["range"].max() == 20
    assert (folder / "analysis_A.png").is_file() and (folder / "fft_A.csv").is_file()
    unrelated = folder / "rainflow_notes.csv"
    unrelated.write_text("keep me", encoding="utf-8")

    frame.loc[gap, "A"] = np.nan
    frame.to_csv(path, index=False)
    result = TimeSeriesAnalyzer().process_file(path, output_dir=out)
    assert not result["analysis_complete"]
    assert not list(folder.glob("*_A.*"))
    assert (folder / "analysis_B.png").stat().st_size > 0
    assert pd.read_csv(folder / "rainflow_B.csv")["range"].max() == 20

    # Five times the original amplitude gives a range of 50 - (-50) = 100.
    frame["A"] = 5 * wave
    frame.to_csv(path, index=False)
    for plots in (True, False):
        analyzer = TimeSeriesAnalyzer({"output": {"plots": {"enable": plots}}})
        result = analyzer.process_file(path, output_dir=out)
        assert result["analysis_complete"]
        assert pd.read_csv(folder / "rainflow_A.csv")["range"].max() == 100
        for name in ("A", "B"):
            exports = result["columns"][name]["exports"]
            assert exports["rainflow"] == str(folder / f"rainflow_{name}.csv")
            assert exports["fft"] == str(folder / f"fft_{name}.csv")
            assert (folder / f"analysis_{name}.png").exists() is plots
        assert not list(folder.glob("*_2.*"))
        assert unrelated.read_text(encoding="utf-8") == "keep me"


@pytest.mark.parametrize("rate,places", [(60, 6), (30, 6), (128, 4)])
def test_rounded_clock_peak(tmp_path, rate, places):
    path = tmp_path / "tone.csv"
    t = np.arange(256)
    pd.DataFrame({"Time": np.round(t / rate, places),
                  "Tension": np.cos(2 * np.pi * t / 8)}).to_csv(path, index=False)
    result = TimeSeriesAnalyzer().process_file(path)
    assert result["analysis_complete"]
    assert peak(result) == pytest.approx(rate / 8, rel=0.002)


def test_cli_failure(tmp_path, monkeypatch, capsys):
    values = np.cos(2 * np.pi * np.arange(256) / 8)
    values[20] = np.nan
    path = record(tmp_path / "gap.csv", 20, values)
    monkeypatch.setattr(sys, "argv", ["analysis", "--file", str(path), "--no-fft",
                                      "--no-plots", "--output", str(tmp_path / "out")])
    assert cli.main() != 0
    out = capsys.readouterr().out
    assert "Analysis Complete" not in out and "Cycles: 0" not in out


def test_chunk_report(tmp_path, config):
    config["batch"]["parallel"]["chunk_size"] = 2
    batch = BatchProcessor(TimeSeriesAnalyzer(config), config)
    bad = tmp_path / "empty.csv"
    bad.touch()
    batch.process_files([record(tmp_path / "tone.csv", 20), bad], tmp_path / "out")
    assert list(batch.errors) == [str(bad)]
    assert "50.0%" in (tmp_path / "out/batch_report.html").read_text()


def test_partial_record(tmp_path):
    path = tmp_path / "bad.csv"
    pd.DataFrame({"Time": np.zeros(256), "Tension": [1, 2, 1, 0] * 64}).to_csv(path, index=False)
    result = TimeSeriesAnalyzer().process_file(path)
    col = result["columns"]["Tension"]
    assert not col["analysis_complete"]
    assert not col["spectral"]["success"]


def test_config_only(tmp_path, monkeypatch, config):
    path = record(tmp_path / "load.csv", 20, [0, 10, 0, -10] * 64)
    config["input"] = {"mode": "single", "file_path": str(path)}
    config["output"]["directory"] = str(tmp_path / "out")
    job = tmp_path / "job.json"
    job.write_text(json.dumps(config))
    monkeypatch.setattr(sys, "argv", ["analysis", "--config", str(job)])
    assert cli.main() == 0
    table, = (tmp_path / "out").rglob("rainflow_*.csv")
    assert pd.read_csv(table)["count"].sum() == 64


def test_fresh_defaults(tmp_path, monkeypatch):
    # Isolate the class defaults even when exercising a faulty implementation.
    from copy import deepcopy
    monkeypatch.setattr(ConfigurationManager, "DEFAULT_CONFIG", deepcopy(ConfigurationManager.DEFAULT_CONFIG))
    ConfigurationManager().set("analysis.rainflow.enable", False)
    fresh = TimeSeriesAnalyzer(ConfigurationManager().to_dict())
    column = fresh.process_file(record(tmp_path / "load.csv", 20, [0, 10, 0]))["columns"]["Tension"]
    assert column["rainflow"]["statistics"]["total_cycles"] == 1


def test_milliseconds(tmp_path):
    path = tmp_path / "ms.csv"
    pd.DataFrame({"Time (ms)": [0, 100, 200, 300], "Tension": [0, 1, 0, 1]}).to_csv(path, index=False)
    reader = GenericTimeSeriesReader()
    stats = reader.validate_data(*reader.read_file(path))["statistics"]
    assert stats["sampling_rate"] == pytest.approx(10)
    assert stats["duration"] == pytest.approx(.3)


def test_column_zero(tmp_path):
    path = tmp_path / "raw.csv"
    path.write_text("0,0\n0.25,1\n0.5,0\n0.75,1\n")
    reader = GenericTimeSeriesReader({"header_row": None})
    stats = reader.validate_data(*reader.read_file(path))["statistics"]
    assert stats["sampling_rate"] == 4
    assert stats["duration"] == .75


def test_elapsed_interpolation():
    df = pd.DataFrame({"Time": [0, 3, 4], "Tension": [10, np.nan, 50]}, index=[3, 4, 7])
    out = GenericTimeSeriesReader().preprocess(df, {"time": "Time", "data_columns": ["Tension"]})
    assert out.index.equals(df.index)
    assert out.Tension.tolist() == [10, 40, 50]  # 10 + 40 * 3/4


@pytest.mark.parametrize("times", [[0, 1, 1, 2], [1, 0], [0, np.inf], [0, np.nan], [], [0]])
def test_bad_times(times):
    report = GenericTimeSeriesReader().validate_data(pd.DataFrame({"Time": times}), {"time": "Time"})
    assert not report["valid"] and report["errors"]
    assert report["statistics"].get("sampling_rate") is None


@pytest.mark.parametrize("values", [[0, np.inf, 2], [np.nan] * 3, [True, False, True]])
def test_bad_measurements(tmp_path, values):
    reader = GenericTimeSeriesReader()
    report = reader.validate_data(*reader.read_file(record(tmp_path / "load.csv", 20, values)))
    assert not report["valid"] and "Tension" not in report["statistics"]
    safe = SafeAnalyzer()
    assert not safe.validate_signal(np.array(values))["valid"]
    assert not safe.safe_rainflow_analysis(np.array(values), RainflowCounter())["success"]


@pytest.mark.parametrize("values", [[], None, [0, None, 2], ["a", "b", "c"]])
def test_error_reporting(values):
    safe = SafeAnalyzer()
    assert not safe.validate_signal(values)["valid"]
    for result in (safe.safe_rainflow_analysis(values, RainflowCounter()),
                   safe.safe_spectral_analysis(values, None, {})):
        assert not result["success"]
        assert result["error"]["error_message"]


def excel_times(n=256):
    # 256 Excel timestamps 100 ms apart: 255 × 0.1 s = 25.5 s at 10 Hz.
    return pd.Timestamp("2026-01-01 08:00") + pd.to_timedelta(np.arange(n) * 100, unit="ms")


@pytest.mark.parametrize("convert", [
    lambda t: t,                                    # datetime64 column
    lambda t: t.tz_localize("UTC"),                 # zone-aware
    lambda t: pd.Series(list(t.to_pydatetime()), dtype=object),  # Python datetimes
    lambda t: t - t[0],                             # timedelta64
])
def test_datetime_times(convert):
    tone = np.cos(2 * np.pi * np.arange(256) / 8)
    df = pd.DataFrame({"Time": convert(excel_times()), "Tension": tone})
    stats = GenericTimeSeriesReader().validate_data(df, {"time": "Time", "data_columns": ["Tension"]})
    assert stats["valid"]
    assert stats["statistics"]["duration"] == pytest.approx(25.5)
    assert stats["statistics"]["sampling_rate"] == pytest.approx(10)


def test_excel_timestamps(tmp_path):
    pytest.importorskip("openpyxl")
    path = tmp_path / "load.xlsx"
    tone = np.cos(2 * np.pi * np.arange(256) / 8)
    pd.DataFrame({"Time": excel_times(), "Tension": tone}).to_excel(path, index=False)
    result = TimeSeriesAnalyzer({"output": {"plots": {"enable": False}}}).process_file(path)
    assert result["validation"]["statistics"]["sampling_rate"] == pytest.approx(10)
    # Eight samples per cycle at 10 Hz: 1.25 Hz.
    assert peak(result) == pytest.approx(1.25)
    assert result["analysis_complete"]


@pytest.mark.parametrize("times", [
    [pd.Timestamp("2026-01-01"), pd.NaT, pd.Timestamp("2026-01-02")],
    [pd.Timestamp("2026-01-01"), None, pd.Timestamp("2026-01-02")],
    [True, False, True], [0, 1j, 2], ["a", "b", "c"], ["0", "1", "2"],
    [np.timedelta64(1, "s"), 2, 3],
])
def test_bad_time_values(times):
    df = pd.DataFrame({"Time": pd.Series(times, dtype=object), "Tension": [0., 1., 0.]})
    report = GenericTimeSeriesReader().validate_data(df, {"time": "Time"})
    assert not report["valid"] and report["statistics"]["sampling_rate"] is None


def stuck_clock(tmp_path):
    path = tmp_path / "stuck.csv"
    pd.DataFrame({"Time": np.zeros(256), "Tension": [0, 10, 0, -10] * 64}).to_csv(path, index=False)
    return path


@pytest.mark.parametrize("fft", [True, False])
def test_invalid_times_fail_the_file(tmp_path, fft):
    config = {"analysis": {"sampling": {"auto_detect": False, "default_rate": 20},
                           "fft": {"enable": fft}},
              "output": {"plots": {"enable": False}}}
    result = TimeSeriesAnalyzer(config).process_file(stuck_clock(tmp_path))
    column = result["columns"]["Tension"]
    assert column["analysis_complete"] is (not fft)
    assert column["rainflow"]["success"]
    if fft:
        assert column["spectral"]["success"] is False
    assert not result["validation"]["valid"]
    assert not result["analysis_complete"]


def test_invalid_times_fail_the_cli(tmp_path, monkeypatch):
    config = {"analysis": {"sampling": {"auto_detect": False, "default_rate": 20}},
              "output": {"plots": {"enable": False}, "directory": str(tmp_path / "out")},
              "input": {"mode": "single", "file_path": str(stuck_clock(tmp_path))}}
    job = tmp_path / "job.json"
    job.write_text(json.dumps(config))
    monkeypatch.setattr(sys, "argv", ["analysis", "--config", str(job)])
    assert cli.main() == 1


def gap_record(path):
    values = np.cos(2 * np.pi * np.arange(256) / 8)
    values[20] = np.nan
    return record(path, 20, values)


@pytest.mark.parametrize("mode", ["list", "directory", "pattern"])
def test_config_batch_failure(tmp_path, monkeypatch, capsys, mode):
    path = gap_record(tmp_path / "data" / "gap.csv")
    job_input = {"list": {"mode": "list", "file_list": [str(path)]},
                 "directory": {"mode": "directory", "directory": str(path.parent)},
                 "pattern": {"mode": "pattern", "pattern": "*.csv",
                             "directory": str(path.parent)}}[mode]
    config = {"input": job_input, "analysis": {"fft": {"enable": False}},
              "output": {"plots": {"enable": False}, "directory": str(tmp_path / "out")}}
    job = tmp_path / "job.json"
    job.write_text(json.dumps(config))
    monkeypatch.setattr(sys, "argv", ["analysis", "--config", str(job)])
    assert cli.main() == 1
    captured = capsys.readouterr()
    assert "successfully" not in captured.out
    assert "Analysis failed for 1 of 1 files" in captured.err


def test_batch_refuses_time_only(tmp_path):
    path = tmp_path / "time.csv"
    pd.DataFrame({"Time": np.arange(256) / 20}).to_csv(path, index=False)
    batch = BatchProcessor(TimeSeriesAnalyzer({"output": {"plots": {"enable": False}}}),
                           {"batch": {"retry_failed": False}})
    assert batch.process_files([path], parallel=False) == {}
    assert list(batch.errors) == [str(path)]


def test_recursive_pattern(tmp_path, monkeypatch, capsys):
    data = tmp_path / "data"
    files = [record(data / "a.csv", 20, [0, 10, 0, -10] * 64),
             record(data / "sub" / "b.csv", 20, [0, 40, 0, -40] * 64)]
    config = {"input": {"mode": "pattern", "pattern": "*.csv", "directory": str(data),
                        "recursive": True},
              "output": {"plots": {"enable": False}, "directory": str(tmp_path / "out")}}
    job = tmp_path / "job.json"
    job.write_text(json.dumps(config))
    monkeypatch.setattr(sys, "argv", ["analysis", "--config", str(job), "--dry-run"])
    assert cli.main() == 0
    assert "Would process 2 files" in capsys.readouterr().out
    monkeypatch.setattr(sys, "argv", ["analysis", "--config", str(job)])
    assert cli.main() == 0
    ranges = [pd.read_csv(p)["range"].max() for p in (tmp_path / "out").rglob("rainflow_*.csv")]
    assert sorted(ranges) == [20, 80]
    assert "Processed 2 files successfully" in capsys.readouterr().out


@pytest.mark.parametrize("values", [[0, np.nan, 10, 0] * 64, [np.nan] * 256,
                                    [True, False] * 128])
def test_failed_rainflow_plots(tmp_path, values):
    path = tmp_path / "load.csv"
    pd.DataFrame({"Time": np.arange(256) / 20, "Tension": values}).to_csv(path, index=False)
    out = tmp_path / "out"
    config = {"analysis": {"fft": {"enable": False}}, "output": {"summary": {"create": False}}}
    result = TimeSeriesAnalyzer(config).process_file(path, output_dir=out)
    assert not result["analysis_complete"]
    assert not list(out.rglob("analysis_*.png"))  # no plot of a failed analysis


def test_summary_text_unavailable():
    from digitalmodel.signal_processing.signal_analysis.orcaflex.analyzer import summary_text
    failed = {"statistics": {"mean": np.nan, "std": None, "max": True},
              "rainflow": {"statistics": {"total_cycles": None, "max_range": None}}}
    text = summary_text(failed)
    assert "0.00" not in text and "Cycles: 0" not in text
    assert text.count("unavailable") == 7
    done = {"statistics": {"mean": np.int32(5), "std": 1.0, "max": 10, "min": -10},
            "rainflow": {"statistics": {"total_cycles": 64.0, "max_range": 20.0,
                                        "mean_range": 20.0}}}
    assert "Mean: 5.00" in summary_text(done) and "Cycles: 64.0" in summary_text(done)


def run_job(tmp_path, monkeypatch, config):
    job = tmp_path / "job.json"
    job.write_text(json.dumps(config))
    monkeypatch.setattr(sys, "argv", ["analysis", "--config", str(job)])
    return cli.main()


PREPROCESS = {"preprocessing": {"enable": True}, "output": {"plots": {"enable": False}}}


def test_preprocess_excel_timestamps(tmp_path):
    pytest.importorskip("openpyxl")
    path = tmp_path / "load.xlsx"
    tone = np.cos(2 * np.pi * np.arange(256) / 8)
    pd.DataFrame({"Time": excel_times(), "Tension": tone}).to_excel(path, index=False)
    result = TimeSeriesAnalyzer(PREPROCESS).process_file(path)
    assert peak(result) == pytest.approx(1.25)  # 10 Hz / 8 samples per cycle
    assert result["analysis_complete"]


def test_preprocess_calendar_dates():
    # Python dates one day apart; the missing middle value is 10 + 40 × 1/2.
    days = pd.Series([pd.Timestamp("2026-01-01").date() + pd.Timedelta(days=d)
                      for d in range(3)], dtype=object)
    df = pd.DataFrame({"Time": days, "Tension": [10, np.nan, 50]})
    out = GenericTimeSeriesReader().preprocess(df, {"time": "Time", "data_columns": ["Tension"]})
    assert out.Tension.tolist() == [10, 30, 50]
    assert out.Time.equals(df.Time)  # the time column is left as read


def nonuniform_record(path):
    # 32 repetitions of the offsets below, 800 ms per repetition; the median
    # step 120 ms gives 8.333 Hz and a false 8.333 / 8 = 1.041667 Hz peak.
    offsets = np.array([0, 120, 240, 360, 480, 600, 660, 720]) / 1000
    t = (offsets + 0.8 * np.arange(32)[:, None]).ravel()
    pd.DataFrame({"Time": t, "Tension": np.cos(2 * np.pi * t / 0.8)}).to_csv(path, index=False)
    return path


@pytest.mark.parametrize("fft", [True, False])
def test_nonuniform_times(tmp_path, fft):
    config = {"analysis": {"fft": {"enable": fft}}, "output": {"plots": {"enable": False}}}
    result = TimeSeriesAnalyzer(config).process_file(nonuniform_record(tmp_path / "n.csv"))
    assert result["validation"]["statistics"]["uniform_sampling"] is False
    assert result["validation"]["statistics"]["sampling_rate"] is None
    # Rainflow alone does not use the time axis; the FFT does.
    assert result["analysis_complete"] is (not fft)


def test_nonuniform_times_fail_the_cli(tmp_path, monkeypatch):
    config = {"input": {"mode": "single", "file_path": str(nonuniform_record(tmp_path / "n.csv"))},
              "output": {"plots": {"enable": False}, "directory": str(tmp_path / "out")}}
    assert run_job(tmp_path, monkeypatch, config) == 1


def test_flat_exports_keep_every_result(tmp_path, monkeypatch, capsys):
    files = [record(tmp_path / str(a) / "load.csv", 20, [0, a, 0, -a] * 64) for a in (10, 40)]
    out = tmp_path / "out"
    config = {"input": {"mode": "list", "file_list": [str(f) for f in files]},
              "output": {"plots": {"enable": False}, "directory": str(out),
                         "organization": {"by_file": False}}}
    assert run_job(tmp_path, monkeypatch, config) == 0
    ranges = [pd.read_csv(p)["range"].max() for p in out.glob("rainflow_*.csv")]
    assert sorted(ranges) == [20, 80]


def test_export_never_replaces_the_input(tmp_path, monkeypatch):
    out = tmp_path / "out"
    path = record(out / "rainflow_Tension.csv", 20, [0, 10, 0, -10] * 64)
    original = path.read_bytes()
    config = {"input": {"mode": "single", "file_path": str(path)},
              "output": {"plots": {"enable": False}, "directory": str(out),
                         "organization": {"by_file": False}}}
    assert run_job(tmp_path, monkeypatch, config) == 0
    assert path.read_bytes() == original
    assert pd.read_csv(out / "rainflow_Tension_2.csv")["range"].max() == 20


def test_same_safe_names(tmp_path):
    path = tmp_path / "two.csv"
    pd.DataFrame({"Time": np.arange(256) / 20, "Tension A": [0, 10, 0, -10] * 64,
                  "Tension_A": [0, 40, 0, -40] * 64}).to_csv(path, index=False)
    mapping = {"time": "Time", "data_columns": ["Tension A", "Tension_A"]}
    config = {"output": {"plots": {"enable": False}}, "analysis": {"fft": {"enable": False}}}
    result = TimeSeriesAnalyzer(config).process_file(path, mapping, tmp_path / "out")
    exports = [result["columns"][c]["exports"]["rainflow"] for c in ("Tension A", "Tension_A")]
    assert [pd.read_csv(p)["range"].max() for p in exports] == [20, 80]


def force_record(path, force):
    pd.DataFrame({"Time": np.arange(256) / 20, "Tension": [0, 10, 0, -10] * 64,
                  **force}).to_csv(path, index=False)
    return path


@pytest.mark.parametrize("column_mapping", [
    # Force present but entirely empty, named by original_name only.
    {"manual": {"time": "Time", "data_columns": ["Tension", {"original_name": "Force"}]}},
    {"manual": {"time": "Time", "data_columns": ["Tension", {"name": None, "original_name": "Force"}]}},
])
def test_original_name_is_validated(tmp_path, monkeypatch, column_mapping):
    path = force_record(tmp_path / "f.csv", {"Force": [np.nan] * 256})
    config = {"input": {"mode": "single", "file_path": str(path)}, "column_mapping": column_mapping,
              "output": {"plots": {"enable": False}, "directory": str(tmp_path / "out")}}
    assert run_job(tmp_path, monkeypatch, config) == 1


@pytest.mark.parametrize("requested", [["Tension", "Force"],
                                       ["Tension", {"name": "Force"}]])
def test_profile_missing_column_fails(tmp_path, monkeypatch, requested):
    path = force_record(tmp_path / "f.csv", {})
    profile = {"time": "Time", "data_columns": requested}
    config = {"input": {"mode": "single", "file_path": str(path)},
              "column_mapping": {"active_profile": "p", "profiles": {"p": profile}},
              "output": {"plots": {"enable": False}, "directory": str(tmp_path / "out")}}
    assert run_job(tmp_path, monkeypatch, config) == 1


def test_optional_missing_column_is_skipped(tmp_path):
    path = force_record(tmp_path / "f.csv", {})
    mapping = {"time": "Time", "data_columns": ["Tension", {"name": "Force", "optional": True}]}
    reader = GenericTimeSeriesReader()
    df, mapping = reader.read_file(path, mapping)
    assert reader.validate_data(df, mapping)["valid"]
    report = reader.validate_data(df, {"time": "Time", "data_columns": ["Tension", "Force"]})
    assert not report["valid"] and "Required column 'Force' not found" in report["errors"]


@pytest.mark.parametrize("time,tension,valid", [
    (np.arange(4, dtype=np.int32), np.array([0, 10, 0, -10], dtype=np.int32), True),
    ([0, np.nan, 2, 3], [0., 10, 0, -10], False),       # bad time: file fails, no crash
    (np.arange(4) / 2, [np.nan] * 4, False),             # wholly missing measurement
    ([True, False, True, False], [0., 10, 0, -10], False),
])
def test_preprocess_unusual_inputs(tmp_path, time, tension, valid):
    path = tmp_path / "u.csv"
    pd.DataFrame({"Time": time, "Tension": tension}).to_csv(path, index=False)
    config = {**PREPROCESS, "analysis": {"fft": {"enable": False}}}
    assert TimeSeriesAnalyzer(config).process_file(path)["analysis_complete"] is valid


def test_uniform_steps_domain():
    from digitalmodel.signal_processing.signal_analysis.orcaflex.reader import uniform_steps
    assert uniform_steps(np.arange(5, dtype=np.int32))
    assert not uniform_steps(np.array([0, 0.12, 0.24, 0.3]))
    # Adjacent tick counts alone are insufficient. A sustained change
    # from 78 to 79 ticks accumulates four ticks of drift at the midpoint.
    assert not uniform_steps(np.cumsum([0] + [78] * 8 + [79] * 8) / 10000)
    for bad in ([0, np.nan, 2], [0], [True, False], [0, 1j], np.ma.masked_array([0, 1, 2], [0, 1, 0])):
        with pytest.raises((TypeError, ValueError)):
            uniform_steps(bad)


def test_uniform_step_validates_seconds_and_tolerance():
    from digitalmodel.signal_processing.time_axis import uniform_step

    stamps = np.arange(3, dtype=np.int32)
    assert uniform_step(stamps, atol=np.int32(0)) == 1.0
    for invalid in (True, np.bool_(True), np.ma.masked, np.nan, np.inf, None,
                    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, "bad"):
        assert uniform_step([0, invalid, 2]) is None
        with pytest.raises((TypeError, ValueError)):
            uniform_step(stamps, atol=invalid)
    assert uniform_step(np.ma.array(stamps, mask=[0, 1, 0])) is None
    with pytest.raises(ValueError):
        uniform_step(stamps, atol=-1)


@pytest.mark.parametrize("failed", [False, True])
def test_pattern_reserves_summary_even_on_error(tmp_path, monkeypatch, failed):
    source = record(tmp_path / "batch_summary.csv", 40)
    if failed:
        source.write_bytes(b"\xffinvalid")
    original = source.read_bytes()
    job = {"input": {"mode": "pattern", "directory": str(tmp_path), "pattern": "*.csv"},
           "analysis": {"fft": {"enable": False}},
           "output": {"directory": str(tmp_path), "organization": {"by_file": False},
                      "plots": {"enable": False}}}
    assert run_job(tmp_path, monkeypatch, job) == int(failed)
    assert source.read_bytes() == original
    if not failed:
        assert pd.read_csv(tmp_path / "batch_summary_2.csv").file.tolist() == [source.name]


def test_batch_reports_preserve_requested_inputs(tmp_path, config):
    files = [record(tmp_path / name, 40) for name in
             ("batch_summary.csv", "batch_report.html", "batch_errors.txt")]
    originals = [path.read_bytes() for path in files]
    bad = tmp_path / "bad.csv"
    bad.touch()
    batch = BatchProcessor(TimeSeriesAnalyzer(config), config)
    batch.process_files([*files, bad], tmp_path, parallel=False)
    assert [path.read_bytes() for path in files] == originals
    assert len(pd.read_csv(tmp_path / "batch_summary_2.csv")) == len(files)
    assert "75.0%" in (tmp_path / "batch_report_2.html").read_text()
    assert bad.name in (tmp_path / "batch_errors_2.txt").read_text()


@pytest.mark.parametrize("by_file", [True, False])
def test_pattern_rerun_refreshes_summary(tmp_path, config, by_file):
    config["output"]["organization"] = {"by_file": by_file}
    source = tmp_path / "in" / "a.csv"
    out = tmp_path / "out"
    n = np.arange(256, dtype=np.int32)
    for period, hz in [(8, 5), (4, 10)]:  # 40 samples/s divided by samples/cycle
        record(source, 40, np.cos(2 * np.pi * n / period))
        results = TimeSeriesAnalyzer(config).process_pattern("*.csv", source.parent, out)
        summary = pd.read_csv(out / "batch_summary.csv")
        assert summary.dominant_freq.tolist() == pytest.approx([hz])
        assert summary.analysis_complete.tolist() == [True]
        fft = pd.read_csv(results[str(source)]["columns"]["Tension"]["exports"]["fft"])
        assert fft.loc[fft.power.idxmax(), "frequency"] == pytest.approx(hz)
    if not by_file:
        # A flat export keeps both generations, unlike the batch summary.
        assert (out / "fft_Tension.csv").exists() and (out / "fft_Tension_2.csv").exists()

    frame = pd.read_csv(source)
    frame.loc[1::2, "Time"] += 0.004  # Alternating 29 ms and 21 ms intervals
    frame.to_csv(source, index=False)
    TimeSeriesAnalyzer(config).process_pattern("*.csv", source.parent, out)
    summary = pd.read_csv(out / "batch_summary.csv")
    assert summary.analysis_complete.tolist() == [False]
    assert "dominant_freq" not in summary or summary.dominant_freq.isna().all()
    assert not list(out.glob("batch_summary_*.csv"))


def test_pattern_rerun_without_matches_clears_previous_pass(tmp_path, config):
    source = record(tmp_path / "in" / "a.csv", 40)
    out = tmp_path / "out"
    analyzer = TimeSeriesAnalyzer(config)
    analyzer.process_pattern("*.csv", source.parent, out)
    assert analyzer.process_pattern("missing*.csv", source.parent, out) == {}
    assert pd.read_csv(out / "batch_summary.csv").empty


@pytest.mark.parametrize("protect_inputs", [False, True])
def test_batch_rerun_refreshes_reports_and_clears_errors(tmp_path, config, protect_inputs):
    out = tmp_path / "out"
    protected = [record(out / name, 40) for name in
                 ("batch_summary.csv", "batch_report.html", "batch_errors.txt")] if protect_inputs else []
    originals = [p.read_bytes() for p in protected]
    suffix = "_2" if protected else ""
    summary = out / f"batch_summary{suffix}.csv"
    report = out / f"batch_report{suffix}.html"
    errors = out / f"batch_errors{suffix}.txt"
    batch = BatchProcessor(TimeSeriesAnalyzer(config), config)
    for name in ("first.csv", "second.csv"):
        failed = record(tmp_path / name, 40, np.full(256, np.nan))
        batch.process_files([*protected, failed], out, parallel=False)
        assert failed.name in errors.read_text()
        assert failed.name in report.read_text()
        assert list(batch.errors) == [str(failed)]
        assert len(pd.read_csv(summary)) == len(protected)

    good = record(tmp_path / "good.csv", 40, np.tile(np.array([0, 1, 0, -1], dtype=np.int32), 64))
    batch.process_files([*protected, good], out, parallel=False)
    assert good.name in pd.read_csv(summary).file.tolist()
    assert "100.0%" in report.read_text()
    assert not errors.read_text() and not batch.errors
    assert [p.read_bytes() for p in protected] == originals
    assert not list(out.glob("batch_*_3.*"))


def test_interrupted_summary_keeps_last_complete_file(tmp_path, config, monkeypatch):
    source = record(tmp_path / "in" / "a.csv", 40)
    out = tmp_path / "out"
    analyzer = TimeSeriesAnalyzer(config)
    analyzer.process_pattern("*.csv", source.parent, out)
    summary = out / "batch_summary.csv"
    original = summary.read_bytes()
    replace = Path.replace

    def interrupt(path, target):
        if target == summary:
            assert path != summary and path.read_bytes() != original
            raise OSError("interrupted publication")
        return replace(path, target)

    monkeypatch.setattr(Path, "replace", interrupt)
    record(source, 20)
    with pytest.raises(OSError, match="interrupted publication"):
        analyzer.process_pattern("*.csv", source.parent, out)
    assert summary.read_bytes() == original
    assert sorted(p.name for p in out.iterdir()) == ["a", "batch_summary.csv"]


def test_recursive_inputs_take_priority_over_previous_exports(tmp_path, config):
    path = record(tmp_path / "load.csv", 40)
    TimeSeriesAnalyzer(config).process_file(path, output_dir=tmp_path)
    # Both names used to be owned by the exporter. One would be replaced,
    # the other retired when the rerun disables FFT.
    inputs = [record(tmp_path / "load" / name, 20) for name in
              ("rainflow_Tension.csv", "fft_Tension.csv")]
    originals = [p.read_bytes() for p in inputs]
    config["analysis"] = {"fft": {"enable": False}}
    results = TimeSeriesAnalyzer(config).process_pattern("*.csv", tmp_path, tmp_path, recursive=True)
    assert [p.read_bytes() for p in inputs] == originals
    assert all(results[str(p)]["analysis_complete"] for p in [path, *inputs])


@pytest.mark.parametrize("extension", ["csv", "xlsx"])
@pytest.mark.parametrize("auto_detect", [True, False])
def test_bad_clock_prevents_fft_and_summary_peak(tmp_path, config, extension, auto_detect, monkeypatch):
    path = nonuniform_record(tmp_path / "tone.csv")
    if extension == "xlsx":
        pytest.importorskip("openpyxl")
        frame = pd.read_csv(path)
        frame["Time"] = pd.Timestamp("2026-01-01") + pd.to_timedelta(frame.Time, unit="s")
        path = path.with_suffix(".xlsx")
        frame.to_excel(path, index=False)
    config["analysis"] = {"sampling": {"auto_detect": auto_detect, "default_rate": 10}}
    out = tmp_path / "out"
    analyzer = TimeSeriesAnalyzer(config)
    monkeypatch.setattr(analyzer.safe_analyzer, "safe_spectral_analysis",
                        lambda *args: pytest.fail("FFT attempted on unequal intervals"))
    result = analyzer.process_pattern(f"*.{extension}", tmp_path, out)[str(path)]
    column = result["columns"]["Tension"]
    assert not result["analysis_complete"] and not column["analysis_complete"]
    assert column["spectral"]["success"] is False and column["errors"]
    assert column["rainflow"]["success"] and (out / "tone/rainflow_Tension.csv").is_file()
    assert not list(out.rglob("fft_*.csv"))
    summary = pd.read_csv(out / "batch_summary.csv")
    assert summary.analysis_complete.tolist() == [False]
    assert "dominant_freq" not in summary or summary.dominant_freq.isna().all()


@pytest.mark.parametrize("name", ["FX", "X Force", "X Tension", "Tension X (kN)"])
def test_preprocess_overlapping_measurement_names(tmp_path, name):
    path = tmp_path / "load.csv"
    n = np.arange(256, dtype=np.int32)
    pd.DataFrame({"Time": n / 40, name: np.cos(2 * np.pi * n / 8)}).to_csv(path, index=False)
    analyzer = TimeSeriesAnalyzer(PREPROCESS)
    result = analyzer.process_file(path)
    assert result["analysis_complete"]
    assert len(analyzer.reader.detected_mappings[str(path)]["data_columns"]) == 1
    fft = result["columns"][name]["spectral"]["spectrum"]
    assert fft.loc[fft.power.idxmax(), "frequency"] == pytest.approx(5)  # 40 / 8 Hz


def test_preprocess_duplicate_resolved_names():
    frame = pd.DataFrame({"Time": [0, 3, 4], "FX": [10, np.nan, 50]})
    mapping = {"time": "Time", "data_columns": ["FX", {"original_name": "FX"}]}
    out = GenericTimeSeriesReader().preprocess(frame, mapping)
    assert out.FX.tolist() == [10, 40, 50]  # 10 + (50 - 10) * 3/4


def test_flat_output_cannot_create_a_missing_requested_input(tmp_path, config):
    source = record(tmp_path / "load.csv", 40)
    missing = tmp_path / "rainflow_Tension.csv"
    config["output"]["organization"] = {"by_file": False}
    results = TimeSeriesAnalyzer(config).batch_process([source, missing], tmp_path, parallel=False)
    assert not missing.exists()
    assert list(results) == [str(source)]
    assert (tmp_path / "rainflow_Tension_2.csv").is_file()


def test_preprocessing_does_not_invent_time_for_bad_clocks():
    reader = GenericTimeSeriesReader()
    mapping = {"time": "Time", "data_columns": ["FX", {"name": "FX"}]}
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.inf, None,
                np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, "bad", 0):
        frame = pd.DataFrame({"Time": pd.Series([0, bad, 2], dtype=object),
                              "FX": [0, np.nan, 2]})
        with pytest.raises((TypeError, ValueError)):
            reader.preprocess(frame, mapping)


def test_preprocessing_requires_positive_outlier_threshold():
    frame = pd.DataFrame({"Time": np.arange(3, dtype=np.int32), "FX": [1, 2, 3]})
    mapping = {"time": "Time", "data_columns": ["FX"]}
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.inf, None,
                np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, "bad", 0):
        reader = GenericTimeSeriesReader({"outlier_threshold": bad})
        with pytest.raises((TypeError, ValueError), match="outlier_threshold"):
            reader.preprocess(frame, mapping, remove_outliers=True)
    reader = GenericTimeSeriesReader({"outlier_threshold": np.int32(2)})
    assert reader.preprocess(frame, mapping, remove_outliers=True).FX.tolist() == [1, 2, 3]
