# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Exercise real CLI callbacks, CSV parsing and numeric output contracts.

DFT/PSD references: NumPy 1.26 DFT and SciPy 1.14.1 Spectral Analysis
(2024), cited in the worked example. All inputs are synthetic test choices.
An absolute 1e-9 allowance covers FFT, detrending and CSV roundoff.
Known interface mismatches are strict expected failures, not golden outputs.
The rainflow example checks that CSV input preserves both reversals.
"""

import json

import numpy as np
import pandas as pd
import pytest
from click.testing import CliRunner

from digitalmodel.signal_processing.signal_analysis.cli import (
    _csv_signal,
    fft_cmd,
    filter_cmd,
    psd_cmd,
    rainflow_cmd,
)


def _arguments(command, source, output, column="signal"):
    args = [str(source)]
    if column is not None:
        args += ["--column", column]
    if command is filter_cmd:
        args.insert(1, str(output))
        args += ["--sampling-rate", "256", "--cutoff", "32"]
    else:
        args += ["--output", str(output)]
        if command is not rainflow_cmd:
            args += ["--sampling-rate", "256"]
    return args


@pytest.mark.xfail(
    strict=True,
    raises=AssertionError,
    reason="FFT CLI iterates DataFrame labels and expects plural spectrum columns",
)
def test_fft_json_peak_has_hand_amplitude_and_frequency(tmp_path):
    """A symmetric phase-shifted sine has amplitude 4 at 16 Hz, N=fs=256.

    x[n]=4 cos(2 pi 16 (n-127.5)/256) is symmetric about the record
    midpoint. Its mean and linear least-squares slope are both zero,
    so the CLI's default linear detrending leaves the tone unchanged.
    DFT orthogonality gives one-sided amplitude 4 and frequency 16.
    """
    source, output = tmp_path / "tone.csv", tmp_path / "fft.json"
    signal = 4 * np.cos(2 * np.pi * 16 * (np.arange(256) - 127.5) / 256)
    pd.DataFrame({"signal": signal}).to_csv(source, index=False)
    result = CliRunner().invoke(
        fft_cmd,
        _arguments(fft_cmd, source, output) + ["--method", "fft", "--n-peaks", "1"],
    )
    assert result.exit_code == 0, result.output
    data = json.loads(output.read_text())
    assert data["peaks"][0]["frequency"] == pytest.approx(16, rel=0, abs=1e-9)
    assert data["peaks"][0]["amplitude"] == pytest.approx(4, rel=0, abs=1e-9)
    assert max(data["spectrum"]["amplitudes"]) == pytest.approx(4, rel=0, abs=1e-9)


@pytest.mark.xfail(
    strict=True,
    raises=AssertionError,
    reason="PSD CLI reads frequencies but the analyzer returns frequency",
)
def test_psd_json_has_hand_area_and_peak(tmp_path):
    """Four seconds of A=4, f=16 Hz sine: PSD area=A²/2=8.

    Default 256-point periodic Hann at fs=256 has df=1 Hz and bin
    powers 4/3,16/3,4/3 at 15,16,17 Hz. Sum=8; maximum=16/3.
    Derivation: test_spectral_filter_values.test_psd_area_and_exact_bin_distribution.
    """
    source, output = tmp_path / "tone.csv", tmp_path / "psd.json"
    signal = 4 * np.sin(2 * np.pi * 16 * np.arange(1024) / 256)
    pd.DataFrame({"signal": signal}).to_csv(source, index=False)
    result = CliRunner().invoke(psd_cmd, _arguments(psd_cmd, source, output))
    assert result.exit_code == 0, result.output
    data = json.loads(output.read_text())
    assert data["total_power"] == pytest.approx(8, rel=0, abs=1e-9)
    assert data["peak_frequency"] == pytest.approx(16, rel=0, abs=1e-9)
    assert data["peak_psd"] == pytest.approx(16 / 3, rel=0, abs=1e-9)


@pytest.mark.xfail(
    strict=True,
    raises=AssertionError,
    reason="Filter CLI calls TimeSeriesProcessor.filter_signal, which does not exist",
)
def test_filter_csv_preserves_constant_input(tmp_path):
    """A unit-DC-gain lowpass leaves a constant 4 unchanged at every sample.

    This is the exact zero-frequency limiting case of the Butterworth
    response in SciPy 1.14.1 butter and the cited 1997 DSP text.
    Forward-backward application also has DC gain 1²=1.
    """
    source, output = tmp_path / "constant.csv", tmp_path / "filtered.csv"
    pd.DataFrame({"signal": np.full(64, 4)}).to_csv(source, index=False)
    result = CliRunner().invoke(filter_cmd, _arguments(filter_cmd, source, output))
    assert result.exit_code == 0, result.output
    filtered = pd.read_csv(output)["filtered"].to_numpy()
    assert filtered == pytest.approx(np.full(64, 4), rel=0, abs=1e-9)


@pytest.mark.parametrize("command", [rainflow_cmd, fft_cmd, psd_cmd, filter_cmd])
def test_missing_input_has_usage_error(command, tmp_path):
    """Click's exists=True input contract rejects an absent CSV with status 2."""
    result = CliRunner().invoke(
        command, _arguments(command, tmp_path / "missing.csv", tmp_path / "output.json")
    )
    assert result.exit_code == 2
    assert "does not exist" in result.output


@pytest.mark.parametrize("command", [rainflow_cmd, fft_cmd, psd_cmd, filter_cmd])
def test_nonnumeric_column_has_analysis_error(command, tmp_path):
    """Text input is refused with the CLI's documented Error prefix and status 1.

    No cycle count from the known defective rainflow path is evaluated.
    A longer column avoids an unrelated minimum-record-length condition.
    """
    source, output = tmp_path / "text.csv", tmp_path / "output.json"
    pd.DataFrame({"signal": ["high", "low"] * 32}).to_csv(source, index=False)
    result = CliRunner().invoke(command, _arguments(command, source, output))
    assert result.exit_code == 1
    assert "Error:" in result.output
    assert not output.exists()


@pytest.mark.parametrize("command", [rainflow_cmd, fft_cmd, psd_cmd, filter_cmd])
@pytest.mark.parametrize(("record", "error"), [
    ("0\n10\n0\n", "header"),
    ("time,1e1\n0,0\n1,10\n2,0\n", "header"),
    ("signal\n0,1\n10,1\n0,1\n", "fields"),
    ("signal,other\n0,1\n10\n0,1\n", "fields"),
])
def test_csv_rejects_numeric_headers_and_mismatched_widths(command, record, error, tmp_path):
    """Header inference can drop the first reversal or shift the signal column."""
    source, output = tmp_path / "input.csv", tmp_path / "output.json"
    source.write_text(record)
    args = _arguments(command, source, output, column=None)
    result = CliRunner().invoke(command, args)
    assert result.exit_code == 1, result.output
    assert error in result.output, result.output
    assert not output.exists()


@pytest.mark.parametrize("command", [rainflow_cmd, fft_cmd, psd_cmd, filter_cmd])
@pytest.mark.parametrize("header", [" ", "\t"], ids=["space", "tab"])
def test_csv_rejects_whitespace_header(command, header, tmp_path):
    source, output = tmp_path / "input.csv", tmp_path / "output.json"
    source.write_text(f"{header}\n0\n10\n0\n")
    result = CliRunner().invoke(command, _arguments(command, source, output, column=None))
    assert result.exit_code == 1, result.output
    assert "header" in result.output, result.output
    assert "Total Cycles" not in result.output
    assert not output.exists()


@pytest.mark.parametrize("sample", [
    " ", "\t", "NaN", "inf", "True", "None", "--", "1+2j", "2026-01-01", "12:00", "bad",
])
def test_csv_rejects_invalid_sample_without_skipping_it(sample, tmp_path):
    source = tmp_path / "input.csv"
    source.write_text(f"signal\n0\n{sample}\n10\n0\n")
    with pytest.raises(ValueError, match="signal"):
        _csv_signal(source, "0")


def test_csv_rejects_fully_missing_signal_column(tmp_path):
    source = tmp_path / "input.csv"
    source.write_text("time,signal\n0,\n1,\n2,\n")
    with pytest.raises(ValueError, match="signal"):
        _csv_signal(source, "signal")


def test_csv_keeps_both_reversals_and_quoted_column_name(tmp_path):
    # By hand, 0 -> 10 -> 0 gives two half cycles of range 10.
    source = tmp_path / "input.csv"
    source.write_text('time,"load,kN"\n0,0\n1,10\n2,0\n')
    result = CliRunner().invoke(rainflow_cmd, [str(source), "--column", "load,kN"])
    assert result.exit_code == 0, result.output
    assert "Total Cycles:  1.0" in result.output
    assert "Max Range:     10.00" in result.output
