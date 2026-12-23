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
    "fft-parseval-power-fs100": "#6000: FFT power integrates to fs x mean square (200 for 2.0 m2)",
    "fft-psd-parseval-fs100": "#6000: compute_psd(method='fft') is not a density (2048 for 20.48 m2/Hz)",
    "fft-parseval-nyquist-bin": "#6002: even-length FFT spectrum drops the Nyquist bin (0 for 1.0 m2)",
    "wfft-hann-amplitude": "#6003: window_averaged_fft omits the Hann coherent gain (1.0 for 2.0 m)",
    "wfft-legacy-four-window-average": "#6004: legacy fft_window_analysis divides K windows by K + 1 (204.8 for 256)",
    "spec-find-peaks-min-distance-hz": "#6005: find_peaks reads min_distance in Hz as bins (2 peaks for 1)",
    "ts-zero-sample-up-crossings": "#6006: a zero sample doubles each crossing (4 up-crossings for 2)",
    "ts-zero-sample-all-crossings": "#6006: a zero sample doubles each crossing (6 for 3)",
    "ts-single-crossing-statistics": "#6007: zero_crossings floors sign changes / 2 (0 for 1)",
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
