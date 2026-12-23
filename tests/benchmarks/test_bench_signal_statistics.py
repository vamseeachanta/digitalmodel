"""Signal processing and extreme statistics benchmark: every case in
benchmarks/signal_statistics/cases.yaml.

Each case runs through the public API (benchmarks/signal_statistics/run.py) and is
compared with a textbook, standard, published or hand-checked value. A case
that disagrees is a finding with an open benchmark-gap issue; it is marked
xfail (strict) here until the module is fixed, so a fix shows up as XPASS.
"""

from __future__ import annotations

import importlib.util
import io
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "signal_statistics" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_signal_statistics_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {
    "fft-dc-constant-record": "#5994: FFT DC bin doubled by the one-sided 2/N scaling (6.0 for 3.0 m)",
    "fft-dc-offset-sine": "#5994: FFT DC bin doubled (3.0 for a 1.5 m mean)",
    "fft-parseval-power-100hz": "#6000: FFT power integrates to fs x mean square (200 for 2.0 m2)",
    "fft-psd-parseval-100hz": "#6000: compute_psd(method='fft') is not a density (2048 for 20.48 m2/Hz)",
    "fft-parseval-nyquist-bin": "#6002: even-length FFT spectrum drops the Nyquist bin (0 for 1.0 m2)",
    "wfft-hann-amplitude": "#6003: window_averaged_fft omits the Hann coherent gain (1.0 for 2.0 m)",
    "wfft-legacy-four-window-average": "#6004: legacy fft_window_analysis divides K windows by K + 1 (204.8 for 256)",
    "spec-find-peaks-min-distance-hz": "#6005: find_peaks reads min_distance in Hz as bins (2 peaks for 1)",
    "ts-zero-sample-up-crossings": "#6006: a zero sample doubles each crossing (4 up-crossings for 2)",
    "ts-zero-sample-all-crossings": "#6006: a zero sample doubles each crossing (6 for 3)",
    "ts-single-crossing-statistics": "#6007: zero_crossings floors sign changes / 2 (0 for 1)",
    "damage-basquin-single-cycle": "#6072: Basquin curve uses the stress range, not the alternating stress (0.001953125 for 1.9073486328125e-06)",
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"fft-": 10, "psd-": 5, "wfft-": 3, "spec-": 5, "filt-": 15, "ts-": 10,
          "rainflow-": 2, "damage-": 2, "uq-": 10, "mf-": 20}

# Modules the benchmark must keep scoring (function prefix -> minimum cases).
MODULES = {"digitalmodel.signal_processing.": 50, "digitalmodel.uncertainty.": 10,
           "digitalmodel.motion_forecast.": 20}


def _param(case):
    marks = []
    if case["id"] in KNOWN_GAPS:
        marks.append(pytest.mark.xfail(reason=KNOWN_GAPS[case["id"]], strict=True))
    return pytest.param(case, id=case["id"], marks=marks)


@pytest.mark.parametrize("case", [_param(c) for c in CASES])
def test_case_matches_reference(case):
    result = run.run_case(case)
    failures = [
        f"{row['output']}: expected {row['expected']!r}, got {row['actual']!r}"
        for row in result["rows"] if not row["passes"]
    ]
    assert result["passes"], "; ".join(failures)


@pytest.mark.parametrize("case", CASES, ids=[c["id"] for c in CASES])
def test_case_is_documented(case):
    source = case["source"]
    assert source["type"] in SOURCE_TYPES
    assert source["ref"].strip()
    assert case.get("hand_calculation", "").strip(), "show the arithmetic"
    assert case["function"].count(":") == 1
    assert case["expected"]
    run._check_units(case)  # every input and output carries a unit


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_modules_are_covered():
    for prefix, minimum in MODULES.items():
        count = sum(c["function"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_scored_case_count_in_range():
    scored = [c for c in CASES if not c.get("assumed")]
    assert 40 <= len(scored) <= 100


def test_known_gaps_name_existing_cases():
    ids = {c["id"] for c in CASES}
    assert set(KNOWN_GAPS) <= ids


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    scored = [c for c in CASES if not c.get("assumed")]
    assert f"{passed}/{len(scored)} cases pass" in out.getvalue()
    assert passed == len(scored) - len(KNOWN_GAPS)


def test_assumed_case_is_reported_but_not_scored():
    case = {"id": "assumed-x", "function": "math:sqrt", "call": "math:sqrt", "args": [4.0],
            "expected": {"r": 3.0}, "units": {"r": "-"}, "assumed": True}
    out = io.StringIO()
    passed = run.report(run.run([case]), out=out)
    assert passed == 0
    assert "0/0 cases pass" in out.getvalue()
    assert "assumed, not scored" in out.getvalue()


def test_refusal_adapter_reports_a_return():
    out = run._refusal({"target": "math:sqrt", "kwargs": {}})
    assert out == {"outcome": "TypeError"}
    out = run._refusal({"target": "builtins:abs", "kwargs": {}})
    assert out["outcome"] == "TypeError"


def test_numpy_scalar_builder():
    import numpy as np

    value = run._build({"numpy": "int64", "value": 3})
    assert isinstance(value, np.int64) and value == 3


def _case(case_id):
    return next(c for c in CASES if c["id"] == case_id)


def test_basquin_reference_uses_alternating_stress():
    # Basquin S_a = sigma_f (2N)^b with S_a = range / 2: 250 MPa -> 2N = 4^10.
    case = _case("damage-basquin-single-cycle")
    s_a = 500.0 / 2
    two_n = (s_a / 1000.0) ** (1 / -0.1)
    assert two_n == pytest.approx(1_048_576.0, rel=1e-12)
    assert case["expected"]["damage"] == pytest.approx(2.0 / two_n, rel=1e-12)
    assert case["expected"]["damage"] == 1.9073486328125e-06


def test_default_detrend_case_separates_linear_from_none():
    # The default (linear) detrend must not pass with detrending disabled.
    case = _case("fft-sine-default-linear-detrend")
    assert "detrend" not in case["inputs"]
    off = dict(case, inputs=dict(case["inputs"], detrend="none"),
               units=dict(case["units"], detrend="-"))
    assert run.run_case(case)["passes"]
    assert not run.run_case(off)["passes"]


class _FakeAnalyzer:
    """SpectralAnalyzer stand-in returning a fixed frame (psd and power differ)."""

    frame = None

    def __init__(self, sampling_rate, method="fft"):
        pass

    def compute_psd(self, x, method="fft", **kwargs):
        return self.frame.copy()

    compute_spectrum = compute_psd


def _psd_frame(power_k, psd_k, n=512, fs=100.0, k=40, psd_dtype=float):
    import numpy as np
    import pandas as pd

    power = np.zeros(n)
    power[k] = power_k
    psd = np.zeros(n, dtype=psd_dtype)
    psd[k] = psd_k
    return pd.DataFrame({"frequency": np.arange(n) * fs / 1024, "magnitude": np.zeros(n),
                         "phase": np.zeros(n), "power": power, "psd": psd})


@pytest.fixture
def fake_analyzer(monkeypatch):
    import digitalmodel.signal_processing.signal_analysis as sig

    monkeypatch.setattr(sig, "SpectralAnalyzer", _FakeAnalyzer)
    return _FakeAnalyzer


def _psd_case():
    return _case("fft-psd-parseval-100hz")


def test_psd_case_scores_the_psd_column(fake_analyzer):
    # Correct density in psd, raw power left wrong: the case passes.
    fake_analyzer.frame = _psd_frame(power_k=2048.0, psd_k=20.48)
    result = run.run_case(_psd_case())
    actual = {r["output"]: r["actual"] for r in result["rows"]}
    assert actual["psd_k"] == pytest.approx(20.48)
    assert actual["mean_square"] == pytest.approx(2.0)
    assert result["passes"]


def test_psd_case_fails_when_only_power_is_corrected(fake_analyzer):
    fake_analyzer.frame = _psd_frame(power_k=20.48, psd_k=2048.0)
    assert not run.run_case(_psd_case())["passes"]


def test_psd_case_without_psd_column_raises(fake_analyzer):
    fake_analyzer.frame = _psd_frame(power_k=20.48, psd_k=20.48).drop(columns="psd")
    with pytest.raises(KeyError):
        run._spectrum(_psd_case()["inputs"])


def test_psd_case_nan_density_fails(fake_analyzer):
    fake_analyzer.frame = _psd_frame(power_k=20.48, psd_k=float("nan"))
    assert not run.run_case(_psd_case())["passes"]


def test_psd_case_integer_density_column(fake_analyzer):
    import numpy as np

    # An int32 psd column (density 20 at bin 40) is read as a number, not rejected.
    fake_analyzer.frame = _psd_frame(power_k=0.0, psd_k=20, psd_dtype=np.int32)
    out = run._spectrum(_psd_case()["inputs"])
    assert out["psd_k"] == 20.0 and isinstance(out["psd_k"], float)
    assert out["mean_square"] == pytest.approx(20 * 100 / 1024)


def test_fft_power_case_still_reads_power(fake_analyzer):
    fake_analyzer.frame = _psd_frame(power_k=20.48, psd_k=0.0)
    out = run._spectrum(_case("fft-parseval-power-100hz")["inputs"])
    assert out["mean_square"] == pytest.approx(2.0)


@pytest.mark.parametrize("u, n, strata", [
    ([0.05, 0.15, 0.25, 0.35, 0.45, 0.55, 0.65, 0.75, 0.85, 0.95], 10, 10),
    ([0.15, 0.25, 0.35, 0.45, 0.55, 0.65, 0.75, 0.85, 0.95, 1.05], 10, 9),   # shifted set
    ([0.05, 0.05, 0.25, 0.35, 0.45, 0.55, 0.65, 0.75, 0.85, 0.95], 10, 8),   # repeat
    ([float("nan"), 0.15, 0.25, 0.35, 0.45, 0.55, 0.65, 0.75, 0.85, 0.95], 10, 9),
    ([-0.05, 0.15, 0.25, 0.35, 0.45, 0.55, 0.65, 0.75, 0.85, 0.95], 10, 9),
])
def test_lhs_strata_requires_indices_zero_to_n_minus_1(u, n, strata):
    import numpy as np

    assert run._strata_with_one_sample(np.asarray(u), np.int32(n)) == strata


def test_numpy_int32_scalar_builder():
    import numpy as np

    value = run._build({"numpy": "int32", "value": 3})
    assert isinstance(value, np.int32) and value == 3


def test_psd_case_nan_in_an_unchecked_bin_fails(fake_analyzer):
    # Bin 40 is still 20.48; a NaN elsewhere must not be skipped by the integral.
    fake_analyzer.frame = _psd_frame(power_k=2048.0, psd_k=20.48)
    fake_analyzer.frame.loc[41, "psd"] = float("nan")
    assert not run.run_case(_psd_case())["passes"]


@pytest.mark.parametrize("ids", [
    ["fft-psd-parseval-fs100"],                              # stale id only
    ["fft-psd-parseval-fs100", "fft-parseval-power-1hz"],    # stale id with a passing one
])
def test_unknown_case_id_is_rejected(ids, capsys):
    argv = ["--strict"] + [a for i in ids for a in ("--id", i)]
    with pytest.raises(SystemExit) as exc:
        run.main(argv)
    assert exc.value.code == 2
    assert "fft-psd-parseval-fs100" in capsys.readouterr().err


@pytest.mark.parametrize("extra", [float("nan"), 1.05])
def test_lhs_strata_rejects_an_extra_row(extra):
    import numpy as np

    u = [(i + 0.5) / 10 for i in range(10)] + [extra]
    with pytest.raises(ValueError):
        run._strata_with_one_sample(np.asarray(u), np.int32(10))
