# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7847)."""

import cmath
import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_signal_processing_module_report.py"
REPORT = ROOT / "docs/reports/modules/signal_processing"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
# ASTM E1049-85 §5.4.4 example counts by range, hand-derived in the report.
ASTM_COUNTS = {3.0: 0.5, 4.0: 1.5, 6.0: 0.5, 8.0: 1.0, 9.0: 0.5}


def builder():
    spec = importlib.util.spec_from_file_location("signal_processing_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def three_point_rainflow(signal):
    """Independent ASTM three-point count: (range, mean, count) rows."""
    rev = [signal[0]]
    for v in signal[1:]:
        if v == rev[-1]:
            continue
        if len(rev) >= 2 and (rev[-1] - rev[-2]) * (v - rev[-1]) > 0:
            rev[-1] = v
        else:
            rev.append(v)
    stack, out = [], []
    for v in rev:
        stack.append(v)
        while len(stack) >= 3:
            x = abs(stack[-1] - stack[-2])
            y = abs(stack[-2] - stack[-3])
            if x < y:
                break
            a, b = stack[-3], stack[-2]
            if len(stack) == 3:
                out.append((y, (a + b) / 2, 0.5))
                stack.pop(0)
            else:
                out.append((y, (a + b) / 2, 1.0))
                del stack[-3:-1]
    for a, b in zip(stack, stack[1:]):
        out.append((abs(b - a), (a + b) / 2, 0.5))
    return out


def dft_amplitude_psd(x, fs):
    """Direct one-sided DFT, no FFT library."""
    n = len(x)
    rows = []
    for m in range(n // 2 + 1):
        xm = sum(v * cmath.exp(-2j * math.pi * m * k / n) for k, v in enumerate(x))
        paired = m != 0 and not (n % 2 == 0 and m == n // 2)
        rows.append(((2 if paired else 1) * abs(xm) / n,
                     (2 if paired else 1) * abs(xm) ** 2 / (n * fs)))
    return rows


def assert_oracle(data):
    i = data["inputs"]
    assert data["astm_signal"] == [-2.0, 1.0, -3.0, 5.0, -1.0, 3.0, -4.0, 4.0, -2.0]
    rows = data["rainflow"]["rows"]
    by_range = {}
    for r in rows:
        by_range[r["range"]] = by_range.get(r["range"], 0.0) + r["count"]
    assert by_range == ASTM_COUNTS
    independent = sorted(three_point_rainflow(data["astm_signal"]))
    assert sorted((r["range"], r["mean"], r["count"]) for r in rows) == independent
    assert data["rainflow"]["total_count"] == 4.0 and data["rainflow"]["self_check"] is True

    fs, n = i["fs_hz"], i["n_samples"]
    assert (fs, n, i["dc"], i["sine_amplitude"], i["sine_hz"]) == (64.0, 64, 1.5, 2.0, 5.0)
    assert (i["cosine_amplitude"], i["cosine_hz"]) == (0.5, 12.0)
    x = [1.5 + 2.0 * math.sin(2 * math.pi * 5 * k / fs) + 0.5 * math.cos(2 * math.pi * 12 * k / fs)
         for k in range(n)]
    dft = dft_amplitude_psd(x, fs)
    for row, hand in zip(data["fft"]["rows"], (1.5, 2.0, 0.5), strict=True):
        assert row["amplitude"] == pytest.approx(hand, rel=1e-12)
        assert row["amplitude"] == pytest.approx(dft[row["bin"]][0], rel=1e-9)
        assert row["psd"] == pytest.approx(dft[row["bin"]][1], rel=1e-9)
    # The constant term of the least-squares line makes residuals sum to zero.
    assert data["fft"]["linear_detrend_dc"] == 0.0
    # Fit the line analytically about the sample midpoint, then evaluate
    # the 5 Hz bin by direct DFT, independent of SciPy's least-squares fit.
    t = [k - (n - 1) / 2 for k in range(n)]
    slope = math.fsum(u * v for u, v in zip(t, x)) / math.fsum(u * u for u in t)
    residual = [v - i["dc"] - slope * u for u, v in zip(t, x)]
    amplitude = dft_amplitude_psd(residual, fs)[5][0]
    assert data["fft"]["linear_detrend_sine_amplitude"] == round(amplitude, 14)
    assert data["fft"]["spectrum_mean_square"] == pytest.approx(4.375, rel=1e-12)
    assert data["fft"]["nyquist_hz"] == 32.0 and data["fft"]["n_bins"] == 33

    st = data["statistics"]
    assert st["mean"] == pytest.approx(1.5, rel=1e-12)
    assert st["rms"] == pytest.approx(math.sqrt(4.375), rel=1e-12)
    assert st["std"] == pytest.approx(math.sqrt(2.125), rel=1e-12)
    signs = [v > 0 for v in x if v != 0]
    assert st["zero_crossings"] == sum(1 for a, b in zip(signs, signs[1:]) if not a and b)

    for s in data["leakage_sweep"]:
        assert s["spectrum_mean_square"] == pytest.approx(s["time_mean_square"], rel=1e-12)
    first, half = data["leakage_sweep"][0], data["leakage_sweep"][-1]
    assert first["peak_amplitude"] == pytest.approx(2.0, rel=1e-12)
    # Half a bin off: the peak drops towards 2/pi of the tone amplitude.
    assert 0.6 < half["peak_amplitude"] / 2.0 < 0.7


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["fft"]["rows"][1]["amplitude"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_independent_counter_reproduces_astm_counts():
    rows = three_point_rainflow([-2, 1, -3, 5, -1, 3, -4, 4, -2])
    by_range = {}
    for r, _, c in rows:
        by_range[float(r)] = by_range.get(float(r), 0.0) + c
    assert by_range == ASTM_COUNTS


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text


@pytest.mark.parametrize("dc, expected", [
    (2.7929047963226594e-16, 0.0),
    (2.688821387764051e-16, 0.0),
    (1.25e-9, 1.25e-9),
])
def test_detrended_dc_rounds_only_numerical_noise(monkeypatch, dc, expected):
    from digitalmodel.signal_processing.signal_analysis.core import SpectralAnalyzer

    compute = SpectralAnalyzer.compute_spectrum

    def with_residual(self, signal, **kwargs):
        spectrum = compute(self, signal, **kwargs)
        if kwargs.get("detrend", "linear") == "linear":
            spectrum.loc[spectrum.index[0], "magnitude"] = dc
        return spectrum

    monkeypatch.setattr(SpectralAnalyzer, "compute_spectrum", with_residual)
    assert builder().calculate()["fft"]["linear_detrend_dc"] == expected


@pytest.mark.parametrize("amplitude", [1.950410587205049, 1.9504105872050492])
def test_detrended_sine_rebuild_agrees_across_platforms(monkeypatch, tmp_path, amplitude):
    from digitalmodel.signal_processing.signal_analysis.core import SpectralAnalyzer

    compute = SpectralAnalyzer.compute_spectrum

    def with_amplitude(self, signal, **kwargs):
        spectrum = compute(self, signal, **kwargs)
        if kwargs.get("detrend", "linear") == "linear":
            spectrum.loc[spectrum.index[5], "magnitude"] = amplitude
        return spectrum

    monkeypatch.setattr(SpectralAnalyzer, "compute_spectrum", with_amplitude)
    builder().build(tmp_path)
    fft = json.loads((tmp_path / "results.json").read_text())["fft"]
    assert fft["linear_detrend_sine_amplitude"] == 1.95041058720505
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_grouped_cycle_count_and_first_pair():
    from digitalmodel.signal_processing.signal_analysis.core import RainflowCounter

    cycles = RainflowCounter().count_cycles([0, 1, 0, 1, 0], extract_info=True)
    assert cycles.values.tolist() == [[1, 0.5, 2, 0, 1]]
    assert "first reversal pair" in builder().INVENTORY["RainflowCounter"][1]


def test_nyquist_sine_depends_on_phase():
    from digitalmodel.signal_processing.signal_analysis.core import SpectralAnalyzer

    analyzer = SpectralAnalyzer(sampling_rate=64)
    for phase, expected in [(0, 0), (math.pi / 2, 2)]:
        signal = [2 * math.sin(math.pi * k + phase) for k in range(64)]
        assert analyzer.compute_spectrum(signal, detrend="none").magnitude.iloc[32] == pytest.approx(expected)
    assert "A|sin(φ)|" in (REPORT / "index.html").read_text(encoding="utf-8")


def test_fixed_half_bin_keeps_negative_frequency_contribution():
    n = 4096
    x = [math.sin(11 * math.pi * k / n) for k in range(n)]
    peak = 2 * abs(sum(v * cmath.exp(-10j * math.pi * k / n) for k, v in enumerate(x))) / n
    assert peak == pytest.approx(2 / math.pi * (1 + 1 / 21), rel=2e-6)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "far from DC and Nyquist" in page
    assert "isolated-tone approximation" in page.split("<figcaption>")[-1]


def test_only_fft_measures_phase():
    from digitalmodel.signal_processing.signal_analysis.core import SpectralAnalyzer

    module = builder()
    signal = module.tone_signal(module.INPUTS)
    for method, expected in [("fft", -math.pi / 2), ("welch", 0), ("periodogram", 0)]:
        analyzer = SpectralAnalyzer(sampling_rate=64, method=method)
        spectrum = analyzer.compute_spectrum(signal, **({"detrend": "none"} if method == "fft" else {}))
        assert spectrum.phase.iloc[5] == pytest.approx(expected)
    assert "zero placeholders" in module.INVENTORY["SpectralAnalyzer"][1]
