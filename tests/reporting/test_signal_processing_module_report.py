# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7847)."""

import cmath
from datetime import datetime, timedelta
import hashlib
import importlib.util
import json
import math
from pathlib import Path

import numpy as np
import pytest
from bs4 import BeautifulSoup

from digitalmodel.common import validate

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_signal_processing_module_report.py"
REPORT = ROOT / "docs/reports/modules/signal_processing"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
# MathWorks rainflow, Cycle Counts with Known Sample Rate. Reversals are
# one second apart, so their times in seconds equal our zero-based indices.
REVERSAL_PAIRS = [(0, 1), (1, 2), (4, 5), (2, 3), (3, 6), (6, 7), (7, 8)]
EXPECTED_COUNTS = {3.0: 0.5, 4.0: 1.5, 6.0: 0.5, 8.0: 1.0, 9.0: 0.5}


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
    """Check the complete worked record with finite real inputs and table cells."""
    i = data["inputs"]
    signal = validate.finite_values("astm_signal", data["astm_signal"]).tolist()
    assert signal == [-2.0, 1.0, -3.0, 5.0, -1.0, 3.0, -4.0, 4.0, -2.0]
    rf, fft, sweep = data["rainflow"], data["fft"], data["leakage_sweep"]
    rows = rf["rows"]
    for table, columns in (
        (rows, ("i_start", "i_end", "range", "mean", "count")),
        (fft["rows"], ("bin", "frequency_hz", "amplitude", "psd")),
        (sweep, ("offset_bins", "tone_hz", "peak_bin", "peak_amplitude",
                 "spectrum_mean_square", "time_mean_square")),
    ):
        for column in columns:
            validate.finite_values(column, [row.get(column) for row in table])

    by_range = {}
    for r, pair, cycle in zip(rows, REVERSAL_PAIRS, three_point_rainflow(signal), strict=True):
        assert (r["i_start"], r["i_end"]) == pair
        assert (r["range"], r["mean"], r["count"]) == cycle
        by_range[r["range"]] = by_range.get(r["range"], 0.0) + r["count"]
    assert by_range == EXPECTED_COUNTS
    validate.non_negative_values("count_by_range", list(rf["count_by_range"].values()))
    assert rf["count_by_range"] == {f"{k:g}": v for k, v in EXPECTED_COUNTS.items()}
    assert validate.non_negative("total_count", rf["total_count"]) == 4.0
    assert rf["self_check"] is True

    fs = validate.positive("fs_hz", i["fs_hz"])
    length = validate.positive("n_samples", i["n_samples"])
    assert (fs, length) == (64.0, 64)
    n = int(length)
    for name, expected in (("dc", 1.5), ("sine_amplitude", 2), ("sine_hz", 5),
                           ("cosine_amplitude", 0.5), ("cosine_hz", 12)):
        assert validate.finite(name, i[name]) == expected
    x = [1.5 + 2.0 * math.sin(2 * math.pi * 5 * k / fs) + 0.5 * math.cos(2 * math.pi * 12 * k / fs)
         for k in range(n)]
    dft = dft_amplitude_psd(x, fs)
    for row, k, hand in zip(fft["rows"], (0, 5, 12), (1.5, 2.0, 0.5), strict=True):
        assert row["bin"] == k
        assert row["frequency_hz"] == k * fs / n
        assert row["amplitude"] == pytest.approx(hand, rel=1e-12)
        assert row["amplitude"] == pytest.approx(dft[k][0], rel=1e-9)
        assert row["psd"] == pytest.approx(dft[k][1], rel=1e-9)
    for key in ("linear_detrend_dc", "linear_detrend_sine_amplitude",
                "spectrum_mean_square", "nyquist_hz", "n_bins"):
        validate.non_negative(key, fft[key])
    # The constant term of the least-squares line makes residuals sum to zero.
    assert fft["linear_detrend_dc"] == 0.0
    # Fit the line analytically about the sample midpoint, then evaluate
    # the 5 Hz bin by direct DFT, independent of SciPy's least-squares fit.
    t = [k - (n - 1) / 2 for k in range(n)]
    slope = math.fsum(u * v for u, v in zip(t, x)) / math.fsum(u * u for u in t)
    residual = [v - i["dc"] - slope * u for u, v in zip(t, x)]
    amplitude = dft_amplitude_psd(residual, fs)[5][0]
    assert fft["linear_detrend_sine_amplitude"] == round(amplitude, 14)
    assert fft["spectrum_mean_square"] == pytest.approx(4.375, rel=1e-12)
    assert fft["nyquist_hz"] == fs / 2 and fft["n_bins"] == n // 2 + 1

    st = data["statistics"]
    validate.finite_values("statistics", list(st.values()))
    assert st["mean"] == pytest.approx(1.5, rel=1e-12)
    assert st["rms"] == pytest.approx(math.sqrt(4.375), rel=1e-12)
    assert st["std"] == pytest.approx(math.sqrt(2.125), rel=1e-12)
    signs = [v > 0 for v in x if v != 0]
    assert st["zero_crossings"] == sum(1 for a, b in zip(signs, signs[1:]) if not a and b)

    offsets = [step / 8 for step in range(5)]
    assert validate.non_negative_values("offsets", i["leakage_offsets_bins"]).tolist() == offsets
    for s, offset in zip(sweep, offsets, strict=True):
        tone = (5 + offset) * fs / n
        assert s["offset_bins"] == offset and s["tone_hz"] == tone
        samples = [1.5 + 2 * math.sin(2 * math.pi * tone * k / fs)
                   + 0.5 * math.cos(2 * math.pi * 12 * k / fs) for k in range(n)]
        spectrum = dft_amplitude_psd(samples, fs)
        # DC exceeds the tone peak at half a bin. Search only the AC bins.
        peak = max(range(1, len(spectrum)), key=lambda k: spectrum[k][0])
        assert s["peak_bin"] == peak
        assert s["peak_amplitude"] == pytest.approx(spectrum[peak][0], rel=1e-12)
        mean_square = math.fsum(v * v for v in samples) / n
        assert s["time_mean_square"] == pytest.approx(mean_square, rel=1e-12)
        assert s["spectrum_mean_square"] == pytest.approx(s["time_mean_square"], rel=1e-12)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["fft"]["rows"][1]["amplitude"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_mislabeled_frequency_fails_after_rebuild(monkeypatch, tmp_path):
    module = builder()
    data = module.calculate()
    data["fft"]["rows"][1]["frequency_hz"] = 50.0
    monkeypatch.setattr(module, "calculate", lambda: data)
    module.build(tmp_path)
    rebuilt = json.loads((tmp_path / "results.json").read_text(encoding="utf-8"))
    with pytest.raises(AssertionError):
        assert_oracle(rebuilt)


@pytest.mark.parametrize("path, wrong", [
    (("fft", "rows", 1, "bin"), -28),  # Still addresses bin 5 by Python indexing.
    (("rainflow", "count_by_range"), {}),
    (("rainflow", "rows", 0, "i_end"), 8),
    (("rainflow", "rows", 2, "i_start"), 3),
    (("leakage_sweep", 2, "tone_hz"), 5.0),
    (("leakage_sweep", 2, "offset_bins"), 0.0),
    (("leakage_sweep", 2, "peak_bin"), 6),
    (("leakage_sweep", 2, "peak_amplitude"), 0.0),
])
def test_incorrect_report_fields_fail_oracle(path, wrong):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    row = data
    for key in path[:-1]:
        row = row[key]
    row[path[-1]] = wrong
    with pytest.raises(AssertionError):
        assert_oracle(data)


@pytest.mark.parametrize("bad", [
    False, np.bool_(False), np.ma.masked, math.nan, math.inf, None,
    timedelta(0), datetime(2026, 1, 1), np.timedelta64(0, "s"),
    np.datetime64("2026-01-01"), 0j, "bad", "0",
])
def test_invalid_frequency_is_refused(bad):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["fft"]["rows"][0]["frequency_hz"] = bad
    with pytest.raises((TypeError, ValueError), match="frequency_hz"):
        assert_oracle(data)
    with pytest.raises((TypeError, ValueError), match="frequency_hz"):
        builder().render(data)


@pytest.mark.parametrize("absent", [False, True], ids=["all-nan", "absent"])
def test_entire_peak_column_missing(absent):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    for row in data["leakage_sweep"]:
        if absent:
            row.pop("peak_amplitude")
        else:
            row["peak_amplitude"] = math.nan
    with pytest.raises(ValueError, match="peak_amplitude"):
        assert_oracle(data)
    with pytest.raises(ValueError, match="peak_amplitude"):
        builder().render(data)


@pytest.mark.parametrize("totals", [{}, {"NaN": 4.0}])
def test_render_requires_range_labels_for_the_reported_cycles(totals):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["rainflow"]["count_by_range"] = totals
    with pytest.raises(ValueError, match="count_by_range"):
        builder().render(data)


def test_numpy_integer_bins_and_indices():
    module = builder()
    data = module.calculate()
    page = module.render(data)
    data["inputs"]["n_samples"] = np.int64(64)
    data["fft"]["rows"][1]["bin"] = np.uint32(5)
    data["rainflow"]["rows"][0]["i_end"] = np.int32(1)
    data["leakage_sweep"][2]["peak_bin"] = np.uint64(5)
    assert_oracle(data)
    assert module.render(data) == page


def test_displayed_tables_match_worked_values():
    page = BeautifulSoup((REPORT / "index.html").read_text(encoding="utf-8"), "html.parser")
    tables = {
        caption.get_text().split(".")[0]: [
            [cell.get_text() for cell in row.select("td")]
            for row in caption.find_previous("table").select("tbody tr")
        ]
        for caption in page.select("p.caption")
    }
    assert [row[0] for row in tables["Table 4"]] == [f"{a} to {b}" for a, b in REVERSAL_PAIRS]
    assert tables["Table 5"] == [[f"{r:g}", f"{c:g}"] for r, c in EXPECTED_COUNTS.items()]
    assert [row[:2] for row in tables["Table 6"]] == [
        ["0", "0.000"], ["5", "5.000"], ["12", "12.000"],
    ]
    assert [row[1:4] for row in tables["Table 8"]] == [
        ["5.000", "5", "2.0000"], ["5.125", "5", "1.9249"], ["5.250", "5", "1.7785"],
        ["5.375", "5", "1.5846"], ["5.500", "5", "1.3281"],
    ]


def test_report_credits_the_published_reversals_and_cycle_rows():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "§5.4.4" not in page
    assert "ASTM E1049-85 worked signal" not in page
    assert 'href="https://www.mathworks.com/help/signal/ref/rainflow.html"' in page
    assert "Cycle Counts with Known Sample Rate" in page


def test_f3_matches_rainflow_method_handling():
    from digitalmodel.signal_processing.signal_analysis.core import RainflowCounter

    for method in ("", " ", None):
        with pytest.raises(ValueError):
            RainflowCounter(method=method)
    signal = builder().ASTM_SIGNAL
    expected = RainflowCounter(method="astm").count_cycles(signal)
    for method in ("unknown", "rainflow"):
        assert RainflowCounter(method=method).count_cycles(signal).equals(expected)
    assert RainflowCounter(method="half_cycle").count_cycles(signal)["count"].eq(0.5).all()
    page = BeautifulSoup((REPORT / "index.html").read_text(encoding="utf-8"), "html.parser")
    finding = page.find("b", string="F3, open.").parent.get_text()
    assert "nonblank string" in finding and "ValueError" in finding
    assert "unknown names" in finding and "'astm'" in finding and "'half_cycle'" in finding
    assert "simplified" not in finding and "full_cycle" not in finding


def test_independent_counter_reproduces_example_counts():
    rows = three_point_rainflow([-2, 1, -3, 5, -1, 3, -4, 4, -2])
    by_range = {}
    for r, _, c in rows:
        by_range[float(r)] = by_range.get(float(r), 0.0) + c
    assert by_range == EXPECTED_COUNTS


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
