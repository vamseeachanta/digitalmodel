# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Exercise real CLI callbacks, CSV parsing and numeric output contracts.

DFT/PSD references: NumPy 1.26 DFT and SciPy 1.14.1 Spectral Analysis
(2024), cited in the worked example. All inputs are synthetic test choices.
An absolute 1e-9 allowance covers FFT, detrending and CSV roundoff.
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


def test_grouped_rainflow_statistics_and_json(tmp_path):
    source, output = tmp_path / "cycles.txt", tmp_path / "cycles.json"
    np.savetxt(source, [0, 10, 0, 10, 0, 2, 0])
    result = CliRunner().invoke(rainflow_cmd, [str(source), "-o", str(output)])
    assert "7.33" in result.output and "3.77" in result.output
    assert result.exit_code == 0, result.output
    data = json.loads(output.read_text())
    assert sorted((r["range"], r["count"]) for r in data["cycles"]) == [(2, 1), (10, 2)]
    assert data["statistics"]["mean_range"] == pytest.approx(22 / 3)
    assert data["statistics"]["std_range"] == pytest.approx(np.sqrt(128 / 9))


@pytest.mark.parametrize("cmd", [fft_cmd, psd_cmd, filter_cmd])
def test_quarter_rate_tone(cmd, tmp_path):
    source, output = tmp_path / "tone.txt", tmp_path / "result.txt"
    np.savetxt(source, [1, -1, -1, 1] * 256)
    args = [str(source), "--sampling-rate", "64"]
    args += [str(output), "--cutoff", "8"] if cmd is filter_cmd else ["-o", str(output)]
    result = CliRunner().invoke(cmd, args)
    assert result.exit_code == 0, result.output
    if cmd is filter_cmd:
        values = np.loadtxt(output)
        assert len(values) == 1024 and np.max(np.abs(values[50:-50])) < .01
    elif cmd is psd_cmd:
        data = json.loads(output.read_text())
        assert data["peak_frequency"] == 16
        assert data["total_power"] == pytest.approx(1)
    else:
        data = json.loads(output.read_text())
        assert data["peaks"][0]["frequency"] == 16
        assert data["magnitude_units"] == "signal units/sqrt(Hz)"


def test_constant_history_json(tmp_path):
    source, output = tmp_path / "constant.txt", tmp_path / "result.json"
    np.savetxt(source, [3, 3, 3])
    result = CliRunner().invoke(rainflow_cmd, [str(source), "-o", str(output)])
    assert result.exit_code == 0, result.output
    data = json.loads(output.read_text())
    assert data["cycles"] == [] and data["statistics"]["mean_range"] is None


def test_psd_total_power_keeps_nyquist_bin(tmp_path):
    """[1, -1] * 512 at 64 Hz has mean square 1, all at Nyquist (32 Hz).

    Welch with 256-sample Hann segments: df = 64/256 = 0.25 Hz. The last
    two density bins are 4/3 and 8/3; (4/3 + 8/3) * 0.25 = 1. A trapezoid
    halves both endpoint terms and gives 0.666667 instead.
    """
    source, output = tmp_path / "alt.txt", tmp_path / "psd.json"
    np.savetxt(source, [1, -1] * 512)
    result = CliRunner().invoke(psd_cmd, [str(source), "-fs", "64", "-o", str(output)])
    assert result.exit_code == 0, result.output
    data = json.loads(output.read_text())
    assert data["total_power"] == pytest.approx(1, rel=0, abs=1e-12)
    assert data["psd"]["frequencies"][-1] == 32
    assert len(data["psd"]["frequencies"]) == 129


@pytest.mark.parametrize("fs", [500, 1000])
def test_narrow_bandpass_is_stable(fs, tmp_path):
    """60 s of sin(2 pi 1.5 t) through a fourth-order 1-2 Hz Butterworth band.

    The bilinear map prewarps W(f) = 2 fs tan(pi f / fs). The low-pass
    prototype frequency at 1.5 Hz is (W^2 - W1 W2) / (W (W2 - W1)), about
    0.16665, so |H|^2 = 1 / (1 + 0.16665^8) = 0.9999994. Forward-backward
    filtering applies |H|^2, so the steady-state RMS is 0.9999994 / sqrt(2)
    = 0.7071064. The 20-40 s window holds 30 whole periods. The (b, a)
    form gave a 1.42e9 peak at 500 Hz (10 s) and NaN at 1000 Hz.
    """
    source, output = tmp_path / "tone.txt", tmp_path / "out.txt"
    t = np.arange(60 * fs) / fs
    np.savetxt(source, np.sin(2 * np.pi * 1.5 * t))
    result = CliRunner().invoke(filter_cmd, [
        str(source), str(output), "-fs", str(fs), "--filter-type", "bandpass",
        "--cutoff", "1", "--cutoff", "2"])
    assert result.exit_code == 0, result.output
    values = np.loadtxt(output)
    warp = lambda f: 2 * fs * np.tan(np.pi * f / fs)
    w1, w2, w = warp(1), warp(2), warp(1.5)
    gain2 = 1 / (1 + ((w**2 - w1 * w2) / (w * (w2 - w1))) ** 8)
    window = (t >= 20) & (t < 40)
    rms = np.sqrt(np.mean(values[window] ** 2))
    assert rms == pytest.approx(gain2 / np.sqrt(2), rel=0, abs=1e-6)
    assert np.max(np.abs(values)) < 1.2


@pytest.mark.parametrize("extra", [
    ["--cutoff", "nan"], ["--cutoff", "inf"], ["--cutoff", "0"], ["--cutoff", "32"],
    ["--cutoff", "-1"], ["--cutoff", "8", "--sampling-rate", "nan"],
    ["--cutoff", "8", "--order", "0"],
    ["--filter-type", "bandpass", "--cutoff", "9", "--cutoff", "8"],
])
def test_invalid_filter_parameters_write_nothing(extra, tmp_path):
    source, output = tmp_path / "alt.txt", tmp_path / "out.txt"
    np.savetxt(source, [1, -1] * 512)
    args = [str(source), str(output)]
    if "--sampling-rate" not in extra:
        args += ["-fs", "64"]
    result = CliRunner().invoke(filter_cmd, args + extra)
    assert result.exit_code == 1, result.output
    assert "Error:" in result.output and not output.exists()


@pytest.mark.parametrize("cmd", [rainflow_cmd, fft_cmd, psd_cmd, filter_cmd])
@pytest.mark.parametrize("cells", ["one_missing", "all_missing", "infinite"])
def test_nonfinite_samples_are_refused(cmd, cells, tmp_path):
    """One empty cell in 400, an all-empty column or an infinity: no output."""
    source, output = tmp_path / "s.csv", tmp_path / "out.json"
    signal = np.sin(2 * np.pi * np.arange(400) / 16).astype(object)
    if cells == "one_missing":
        signal[200] = ""
    elif cells == "all_missing":
        signal[:] = ""
    else:
        signal[7] = "inf"
    pd.DataFrame({"signal": signal}).to_csv(source, index=False)
    result = CliRunner().invoke(cmd, _arguments(cmd, source, output))
    assert result.exit_code == 1, result.output
    assert "Error:" in result.output and not output.exists()


def test_int32_column_is_accepted(tmp_path):
    """A NumPy int32 record reaches the filter as finite floats: DC 4 stays 4."""
    source, output = tmp_path / "c.csv", tmp_path / "f.csv"
    pd.DataFrame({"signal": np.full(64, 4, dtype=np.int32)}).to_csv(source, index=False)
    result = CliRunner().invoke(filter_cmd, _arguments(filter_cmd, source, output))
    assert result.exit_code == 0, result.output
    assert pd.read_csv(output)["filtered"].to_numpy() == pytest.approx(4, abs=1e-9)


def test_filter_refuses_nonfinite_result(tmp_path, monkeypatch):
    from digitalmodel.signal_processing.signal_analysis import cli
    monkeypatch.setattr(cli.scipy.signal, "sosfiltfilt", lambda sos, x: x * np.nan)
    source, output = tmp_path / "alt.txt", tmp_path / "out.txt"
    np.savetxt(source, [1, -1] * 512)
    result = CliRunner().invoke(filter_cmd, [str(source), str(output), "-fs", "64", "--cutoff", "8"])
    assert result.exit_code == 1 and "non-finite" in result.output
    assert not output.exists()


def test_rainflow_json_lists_every_cycle(tmp_path):
    """History 0,1,0,2,...,0,101,0 gives one cycle of each range 1..101.

    Damage with m = 3 is proportional to sum k^3 = (101*102/2)^2 = 26,532,801;
    dropping range 101 loses 101^3 = 1,030,301, which is 3.88 %.
    """
    history = [0]
    for k in range(1, 102):
        history += [k, 0]
    source, output = tmp_path / "h.txt", tmp_path / "rf.json"
    np.savetxt(source, history)
    result = CliRunner().invoke(rainflow_cmd, [str(source), "-o", str(output)])
    assert result.exit_code == 0, result.output
    cycles = json.loads(output.read_text())["cycles"]
    assert sum(c["count"] for c in cycles) == 101
    assert sorted(c["range"] for c in cycles) == list(range(1, 102))
    assert sum(c["count"] * c["range"] ** 3 for c in cycles) == 26_532_801


def test_fft_json_lists_whole_spectrum(tmp_path):
    """2,048 samples at 64 Hz give 1,025 bins, 0 to 32 Hz in 1/32 Hz steps.

    A unit cosine at 30 Hz is bin 960; its one-sided amplitude is 1
    (linear detrending moves it by under 2e-6).
    """
    source, output = tmp_path / "c.txt", tmp_path / "fft.json"
    np.savetxt(source, np.cos(2 * np.pi * 30 * np.arange(2048) / 64))
    result = CliRunner().invoke(fft_cmd, [str(source), "-fs", "64", "--method", "fft", "-o", str(output)])
    assert result.exit_code == 0, result.output
    spectrum = json.loads(output.read_text())["spectrum"]
    assert len(spectrum["frequencies"]) == 1025 and spectrum["frequencies"][-1] == 32
    peak = int(np.argmax(spectrum["amplitudes"]))
    assert spectrum["frequencies"][peak] == 30
    assert spectrum["amplitudes"][peak] == pytest.approx(1, rel=0, abs=2e-6)


def test_fft_peak_at_nyquist(tmp_path):
    """[1, -1] * 128 at 64 Hz is a unit tone at Nyquist, 32 Hz, an end bin."""
    source, output = tmp_path / "a.txt", tmp_path / "fft.json"
    np.savetxt(source, [1, -1] * 128)
    result = CliRunner().invoke(fft_cmd, [str(source), "-fs", "64", "--method", "fft",
                                          "--n-peaks", "1", "-o", str(output)])
    assert result.exit_code == 0, result.output
    peak = json.loads(output.read_text())["peaks"][0]
    assert peak["frequency"] == 32
    assert peak["amplitude"] == pytest.approx(1, rel=0, abs=1e-3)


@pytest.mark.parametrize("value", [0.0, 4.0])
@pytest.mark.parametrize("method", [[], ["--method", "fft"]])
def test_fft_constant_record_lists_no_peak(tmp_path, value, method):
    """A fixed or idle channel (256 equal samples at 64 Hz) has no real peak.

    The plain FFT path detrends linearly; for 4.0 that can leave a DC
    residue near 8.9e-16, a roundoff peak below 1e-12, not a level.
    """
    source, output = tmp_path / "flat.txt", tmp_path / "fft.json"
    np.savetxt(source, [value] * 256)
    result = CliRunner().invoke(fft_cmd, [str(source), "-fs", "64", "-o", str(output)]
                                + method)
    assert result.exit_code == 0, result.output
    peaks = json.loads(output.read_text())["peaks"]
    if value == 0.0 or not method:
        assert peaks == []
    else:
        assert len(peaks) <= 1 and all(p["amplitude"] < 1e-12 for p in peaks)


def _blank_line_file(tmp_path, suffix):
    """32 ones, one blank line (a missing sample), 32 zeros."""
    source = tmp_path / f"gap{suffix}"
    header = "signal\n" if suffix == ".csv" else ""
    source.write_text(header + "1\n" * 32 + "\n" + "0\n" * 32)
    return source


@pytest.mark.parametrize("cmd", [rainflow_cmd, fft_cmd, psd_cmd, filter_cmd])
@pytest.mark.parametrize("suffix", [".csv", ".txt"])
def test_blank_line_is_refused(cmd, suffix, tmp_path):
    """pandas and loadtxt skip blank lines; the CLI must not lose the sample."""
    source, output = _blank_line_file(tmp_path, suffix), tmp_path / "out.json"
    args = [str(source), "-fs", "64"]
    if cmd is filter_cmd:
        args = [str(source), str(output), "-fs", "64", "--cutoff", "8"]
    elif cmd is rainflow_cmd:
        args = [str(source), "-o", str(output)]
    else:
        args += ["-o", str(output)]
    result = CliRunner().invoke(cmd, args)
    assert result.exit_code == 1, result.output
    assert "Error:" in result.output and not output.exists()


@pytest.mark.parametrize("cmd", [rainflow_cmd, fft_cmd])
def test_txt_row_of_several_values_is_refused(cmd, tmp_path):
    """'0 10 0' on one line is three columns, not a three-sample history."""
    source, output = tmp_path / "row.txt", tmp_path / "out.json"
    source.write_text("0 10 0\n")
    args = [str(source), "-o", str(output)]
    if cmd is fft_cmd:
        args += ["-fs", "64"]
    result = CliRunner().invoke(cmd, args)
    assert result.exit_code == 1, result.output
    assert "one column" in result.output and not output.exists()


@pytest.mark.parametrize("command, options", [
    (fft_cmd, []), (fft_cmd, ["--method", "fft"]), (psd_cmd, []),
])
@pytest.mark.parametrize("suffix, record", [(".csv", "signal\n5\n"), (".txt", "5\n")])
def test_single_sample_has_no_frequency_resolution(tmp_path, command, options, suffix, record):
    source, output = tmp_path / ("one" + suffix), tmp_path / "result.json"
    source.write_text(record, encoding="utf-8")
    args = [str(source), "-c", "signal", "-fs", "64", "-o", str(output), *options]
    result = CliRunner().invoke(command, args)
    assert result.exit_code == 1, result.output
    assert "at least two samples" in result.output
    assert not output.exists()


def test_txt_single_sample_is_one_sample_record(tmp_path):
    """A lone value loads as one sample; rainflow finds no cycle in it."""
    from digitalmodel.signal_processing.signal_analysis import cli
    source = tmp_path / "one.txt"
    source.write_text("5\n")
    signal = cli._load_signal(str(source), "0")
    assert signal.shape == (1,) and signal[0] == 5


@pytest.mark.parametrize("wave", [np.sin, np.cos])
def test_psd_total_power_is_hann_weighted(wave, tmp_path):
    """x = sin or cos(2 pi n/256), 1024 samples at 64 Hz: tone on 0.25 Hz bin.

    The record mean square is 0.5 for both. Each 256-sample segment holds
    one whole period, so mean removal changes nothing and the integrated
    density is sum((w x)^2)/sum(w^2), with periodic Hann
    w = (1 - cos t)/2, t = 2 pi n/256. Over a whole period
    sum(cos^2 t) = 128, sum(cos^4 t) = 96, sum(sin^2 t cos^2 t) = 32 and
    odd powers of cos sum to 0. So sum(w^2) = (256 + 128)/4 = 96;
    sin: (128 + 32)/4 = 40, 40/96 = 5/12; cos: (128 + 96)/4 = 56,
    56/96 = 7/12. Neither equals 0.5.
    """
    source, output = tmp_path / "w.txt", tmp_path / "psd.json"
    np.savetxt(source, wave(2 * np.pi * np.arange(1024) / 256))
    result = CliRunner().invoke(psd_cmd, [str(source), "-fs", "64", "-o", str(output)])
    assert result.exit_code == 0, result.output
    expected = 5 / 12 if wave is np.sin else 7 / 12
    assert json.loads(output.read_text())["total_power"] == pytest.approx(expected, rel=0, abs=1e-9)


def test_psd_idle_channel_has_no_peak(tmp_path):
    """256 zeros at 64 Hz: every density bin is 0, so no peak frequency."""
    source, output = tmp_path / "idle.txt", tmp_path / "psd.json"
    np.savetxt(source, [0.0] * 256)
    result = CliRunner().invoke(psd_cmd, [str(source), "-fs", "64", "-o", str(output)])
    assert result.exit_code == 0, result.output
    data = json.loads(output.read_text())
    assert data["peak_frequency"] is None and data["total_power"] == 0
    assert "no peak found" in result.output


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


@pytest.mark.parametrize(("record", "power"), [
    ([3, 5] * 128, 1.0),
    ([4] * 256, 0.0),
    (np.array([7] * 256, dtype=np.int32), 0.0),
])
def test_psd_total_power_excludes_segment_mean(record, power, tmp_path):
    """Welch's default constant detrend removes each segment's mean first.

    One 256-sample Hann segment at 64 Hz, sum(w^2) = 96, df = 0.25 Hz.
    [3,5]*128 minus its mean 4 is +-1 at Nyquist: |X128| = 128,
    |X127| = 64, densities 8/3 and 4/3, total (8/3 + 4/3) * 0.25 = 1.
    Without the mean removal the DC bins would add 16 (total 17).
    A constant record has zero power.
    """
    source, output = tmp_path / "offset.txt", tmp_path / "psd.json"
    np.savetxt(source, record)
    result = CliRunner().invoke(psd_cmd, [str(source), "-fs", "64", "-o", str(output)])
    assert result.exit_code == 0, result.output
    data = json.loads(output.read_text())
    assert data["total_power"] == pytest.approx(power, rel=0, abs=1e-9)


def test_psd_help_states_segment_mean_removal():
    result = CliRunner().invoke(psd_cmd, ["--help"])
    assert "subtracting each segment's" in " ".join(result.output.split())


@pytest.mark.parametrize("record", ["0\n10\n0\n", "signal\n0,1\n10,1\n0,1\n"])
def test_rainflow_refuses_headerless_or_ragged_csv(record, tmp_path):
    """The second reader's two cases: 0.5 cycles and 0 cycles were exported."""
    source, output = tmp_path / "input.csv", tmp_path / "result.json"
    source.write_text(record)
    result = CliRunner().invoke(rainflow_cmd, [str(source), "-o", str(output)])
    assert result.exit_code == 1, result.output
    assert not output.exists()


def test_headed_csv_and_txt_give_one_full_cycle(tmp_path):
    """0 -> 10 -> 0 is two half cycles of range 10: count 1, sum count*range^3 = 1000."""
    for name, text in [("a.csv", "signal\n0\n10\n0\n"), ("a.txt", "0\n10\n0\n")]:
        source, output = tmp_path / name, tmp_path / (name + ".json")
        source.write_text(text)
        result = CliRunner().invoke(rainflow_cmd, [str(source), "-o", str(output)])
        assert result.exit_code == 0, result.output
        cycles = json.loads(output.read_text())["cycles"]
        assert sum(c["count"] for c in cycles) == pytest.approx(1.0)
        assert sum(c["count"] * c["range"] ** 3 for c in cycles) == pytest.approx(1000.0)
