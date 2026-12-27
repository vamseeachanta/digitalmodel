"""CSV-to-results checks with hand frequencies, cycles and elapsed seconds."""

import json
import sys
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
