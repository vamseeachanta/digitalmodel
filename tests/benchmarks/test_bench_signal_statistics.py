"""Signal processing and extreme statistics benchmark: every case in
benchmarks/signal_statistics/cases.yaml.

Each case runs through the public API (benchmarks/signal_statistics/run.py) and is
compared with a textbook, standard, published or hand-checked value.
"""

from __future__ import annotations

import importlib.util
import io
import sys
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "signal_statistics" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_signal_statistics_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"fft-": 10, "psd-": 5, "wfft-": 3, "spec-": 5, "filt-": 15, "ts-": 10,
          "rainflow-": 2, "damage-": 2, "uq-": 10, "mf-": 20}

# Modules the benchmark must keep scoring (function prefix -> minimum cases).
MODULES = {"digitalmodel.signal_processing.": 50, "digitalmodel.uncertainty.": 10,
           "digitalmodel.motion_forecast.": 20}


@pytest.mark.parametrize("case", CASES, ids=[c["id"] for c in CASES])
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


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    scored = [c for c in CASES if not c.get("assumed")]
    assert f"{passed}/{len(scored)} cases pass" in out.getvalue()
    assert passed == len(scored) == 90


def test_assumed_case_is_reported_but_not_scored():
    case = {"id": "assumed-x", "function": "math:sqrt", "call": "math:sqrt", "args": [4.0],
            "expected": {"r": 3.0}, "units": {"r": "-"}, "assumed": True}
    out = io.StringIO()
    passed = run.report(run.run([case]), out=out)
    assert passed == 0
    assert "0/0 cases pass" in out.getvalue()
    assert "assumed, not scored" in out.getvalue()


def test_refusal_adapter_reports_type_errors():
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


def _psd_frame(power_k, psd_k, n=513, fs=100.0, k=40, psd_dtype=float):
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


def test_psd_frequency_alignment(fake_analyzer):
    # Grid shifted by one bin: row 40 holds 20.48 at 4.00390625 Hz, not 3.90625 Hz.
    frame = _psd_frame(power_k=2048.0, psd_k=20.48)
    frame["frequency"] += 100.0 / 1024
    fake_analyzer.frame = frame
    with pytest.raises(ValueError):
        run._spectrum(_psd_case()["inputs"])


@pytest.mark.parametrize("bad", ["scaled", "nan", "int32"])
def test_psd_frequency_grid_unusual_inputs(fake_analyzer, bad):
    import numpy as np

    frame = _psd_frame(power_k=2048.0, psd_k=20.48)
    if bad == "scaled":      # fs / 512 spacing: bin 40 sits at 7.8125 Hz
        frame["frequency"] *= 2
    elif bad == "nan":
        frame.loc[40, "frequency"] = float("nan")
    else:                    # int32 grid 0, 0, 0, 0, ...: truncated, not k fs / N
        frame["frequency"] = frame["frequency"].astype(np.int32)
    fake_analyzer.frame = frame
    with pytest.raises(ValueError):
        run._spectrum(_psd_case()["inputs"])


def test_psd_frequency_grid_accepts_rounding(fake_analyzer):
    import numpy as np

    frame = _psd_frame(power_k=2048.0, psd_k=20.48)
    frame["frequency"] = np.fft.rfftfreq(1024, d=1 / 100.0)
    fake_analyzer.frame = frame
    assert run.run_case(_psd_case())["passes"]


@pytest.mark.parametrize("last, strata", [
    ("below_0.9", 8),   # 0.85 and 0.8999999999999999 share [0.8, 0.9); [0.9, 1) empty
    ("0.9", 10),        # 0.9 opens [0.9, 1); every stratum holds one point
])
def test_lhs_strata_uses_boundaries_not_floor(last, strata):
    import numpy as np

    u = (np.arange(10) + 0.5) / 10
    u[-1] = np.nextafter(0.9, 0.0) if last == "below_0.9" else 0.9
    assert run._strata_with_one_sample(u, np.int32(10)) == strata


def test_one_sided_power_rejects_mirror(fake_analyzer):
    # Two-sided length 1024 > N//2 + 1 = 513. Bin 40 (3.90625 Hz) and its mirror
    # 984 (96.09375 Hz) each hold 1024^2 / (1024 x 100) = 10.24; only bin 40 is in
    # [0, 50] Hz, so the one-sided integral is 10.24 x 100/1024 = 1, not 2.
    frame = _psd_frame(power_k=10.24, psd_k=0.0, n=1024)
    frame.loc[984, "power"] = 10.24
    fake_analyzer.frame = frame
    case = _case("fft-parseval-power-100hz")
    assert not run.run([case])[0]["passes"]


@pytest.mark.parametrize("n, k", [(32, 31), (33, 31), (34, 33)])
def test_nyquist_energy_must_be_at_nyquist(fake_analyzer, n, k):
    # All 64 at a wrong bin sums to 64/64 = 1 m2; the Nyquist bin 32 must hold 64 m2/Hz.
    case = _case("fft-parseval-nyquist-bin")
    frame = _psd_frame(power_k=64.0, psd_k=0.0, n=n, k=k)
    frame["frequency"] = np.arange(n) / 64
    fake_analyzer.frame = frame
    assert not run.run([case])[0]["passes"]


def test_nyquist_control_passes(fake_analyzer):
    # 33 rows (0..N/2) with X_32 = 64 -> endpoint density 64^2 / (64 x 1) = 64 m2/Hz.
    case = _case("fft-parseval-nyquist-bin")
    frame = _psd_frame(power_k=64.0, psd_k=0.0, n=33, k=32)
    frame["frequency"] = np.arange(33) / 64
    fake_analyzer.frame = frame
    assert run.run([case])[0]["passes"]


@pytest.mark.parametrize("np_int", [np.int32, np.int64])
def test_fft_requested_bin_numpy_integer_k(fake_analyzer, np_int):
    # k as a NumPy integer still reads bin 32, and k beyond the rows raises.
    inputs = dict(_case("fft-parseval-nyquist-bin")["inputs"], k=np_int(32))
    frame = _psd_frame(power_k=64.0, psd_k=0.0, n=33, k=32)
    frame["frequency"] = np.arange(33) / 64
    fake_analyzer.frame = frame
    assert run._spectrum(inputs)["psd_k"] == 64.0
    fake_analyzer.frame = frame.iloc[:32]
    with pytest.raises(ValueError):
        run._spectrum(inputs)


def test_parseval_refs_do_not_cite_dct_equation():
    # Oppenheim & Schafer (2010) Eq. 8.159 is the DCT-II pair, not DFT Parseval.
    text = run.DEFAULT_CASES.read_text(encoding="utf-8")
    assert "8.159" not in text and "8.6.4" not in text


def test_nyquist_rejects_negative_power(fake_analyzer):
    # 64 at bin 32 plus +64 at bin 1 and -64 at bin 2: (64 + 64 - 64)/64 = 1 m2
    # would pass, while the positive bins alone hold (64 + 64)/64 = 2 m2.
    frame = _psd_frame(power_k=64.0, psd_k=0.0, n=33, k=32)
    frame["frequency"] = np.arange(33) / 64
    frame.loc[1, "power"] = 64.0
    frame.loc[2, "power"] = -64.0
    fake_analyzer.frame = frame
    assert not run.run([_case("fft-parseval-nyquist-bin")])[0]["passes"]


def test_psd_rejects_negative_density(fake_analyzer):
    # (20.48 + 20.48 - 20.48) x 100/1024 = 2 m2 with bin 40 unchanged.
    frame = _psd_frame(power_k=2048.0, psd_k=20.48)
    frame.loc[41, "psd"] = 20.48
    frame.loc[42, "psd"] = -20.48
    fake_analyzer.frame = frame
    assert not run.run([_psd_case()])[0]["passes"]


def test_psd_rejects_negative_int32_density(fake_analyzer):
    # int32 column: 20 at 40, +20 at 41, -20 at 42 sums to 20 x 100/1024 = 1.953125.
    frame = _psd_frame(power_k=0.0, psd_k=20, psd_dtype=np.int32)
    frame.loc[41, "psd"] = np.int32(20)
    frame.loc[42, "psd"] = np.int32(-20)
    fake_analyzer.frame = frame
    with pytest.raises(ValueError, match="negative"):
        run._spectrum(_psd_case()["inputs"])


def test_zero_record_rejects_cancelling_power(fake_analyzer):
    # N = 16, fs = 10: nine rows on k x 10/16 Hz; +1 and -1 at bins 1, 2 sum to 0.
    frame = _psd_frame(power_k=0.0, psd_k=0.0, n=9, fs=10.0 * 1024 / 16, k=0)
    frame.loc[1, "power"] = 1.0
    frame.loc[2, "power"] = -1.0
    fake_analyzer.frame = frame
    assert not run.run([_case("fft-zero-record")])[0]["passes"]
    frame.loc[[1, 2], "power"] = 0.0
    fake_analyzer.frame = frame
    assert run.run([_case("fft-zero-record")])[0]["passes"]


def test_negative_check_keeps_nan_failing(fake_analyzer):
    # NaN is not negative: the case still fails through the nonfinite sum.
    frame = _psd_frame(power_k=2048.0, psd_k=20.48)
    frame.loc[41, "psd"] = float("nan")
    fake_analyzer.frame = frame
    assert np.isnan(run._spectrum(_psd_case()["inputs"])["mean_square"])


def test_empty_expectations_cannot_pass():
    assert not run.run([dict(_psd_case(), expected={})])[0]["passes"]


@pytest.mark.parametrize("data", ["cases: []", "cases: [{id: bad, assumed: 'false'}]"])
def test_strict_rejects_empty_or_mistyped_manifest(tmp_path, data):
    path = tmp_path / "cases.yaml"
    path.write_text(data, encoding="utf-8")
    with pytest.raises(SystemExit) as error:
        run.main(["--cases", str(path), "--strict"])
    assert error.value.code == 2


@pytest.mark.parametrize("actual, expected", [
    (1, True), (np.bool_(True), 1), (np.complex128(1 + 2j), 1),
])
def test_comparison_does_not_coerce_types(actual, expected):
    assert not run._within(actual, expected, {"abs": 0})[0]


@pytest.mark.parametrize("tol", [{"abs": True}, {"rel": np.inf}, {"abs": 1, "rel": -1},
                                 {"abs": 1, "rel": np.nan}])
def test_invalid_tolerance_cannot_pass(tol):
    case = dict(_psd_case(), tolerance=tol)
    assert not run.run([case])[0]["passes"]


def test_tolerance_includes_exact_limit():
    for tol in ({"abs": 0.25}, {"rel": 0.125}):
        assert run._within(2.25, 2, tol)[0]
        assert not run._within(np.nextafter(2.25, np.inf), 2, tol)[0]


def test_refusal_must_come_from_target():
    case = _case("mf-wavenumber-nan-refused")
    # An invalid array fails during setup, before wavenumber can refuse anything.
    inputs = dict(case["inputs"], kwargs={"omega": {"array": ["bad"]}})
    assert not run.run([dict(case, inputs=inputs)])[0]["passes"]
    assert run._refusal({"target": "builtins:dict", "kwargs": {}}) == {"outcome": "returned"}


@pytest.mark.parametrize("case_id, key, invalid", [
    ("fft-zero-record", "A", False),
    ("fft-zero-record", "N", 1.5),
    ("fft-parseval-power-100hz", "k", 1.5),
    ("wfft-boxcar-amplitude", "window_function", False),
    ("spec-roundtrip-odd", "seed", 1.5),
    ("spec-bandpass-inverse", "low", -1),
    ("spec-find-peaks-min-distance-hz", "f1", -1),
    ("filt-butter-lowpass-cutoff", "order", True),
    ("filt-lowpass-single-pass-at-cutoff", "zero_phase", None),
    ("filt-fft-lowpass", "k_keep", -1),
    ("ts-sine-moments", "k", -1),
    ("uq-lhs-one-per-stratum-10", "seed", False),
    ("mf-jonswap-bin-variance", "n_bins", 1.5),
    ("mf-jonswap-calm-sea", "hs", False),
])
def test_invalid_adapter_inputs_cannot_score(case_id, key, invalid):
    case = _case(case_id)
    inputs = dict(case["inputs"], **{key: invalid})
    assert not run.run([dict(case, inputs=inputs)])[0]["passes"]


@pytest.mark.parametrize("u, n", [([False, 0.75], 2), (["0.1", "0.75"], 2), ([], 0)])
def test_lhs_requires_real_samples_and_positive_count(u, n):
    with pytest.raises((ValueError, TypeError)):
        run._strata_with_one_sample(u, n)


@pytest.mark.parametrize("n", [41, 512])
def test_psd_rejects_truncated_grid_even_with_correct_integral(fake_analyzer, n):
    fake_analyzer.frame = _psd_frame(power_k=0, psd_k=20.48, n=n)
    assert not run.run([_psd_case()])[0]["passes"]


def test_welch_checks_every_frequency(fake_analyzer):
    frame = _psd_frame(5.12, 0, n=129, fs=400)
    frame.loc[41, "frequency"] = np.nan
    fake_analyzer.frame = frame
    # 5.12 x 100/256 = 2 and the peak is at 15.625 Hz even on this broken grid.
    assert not run.run([_case("psd-welch-parseval-sine")])[0]["passes"]


@pytest.mark.parametrize("dtype", [bool, np.int64, complex])
def test_zero_record_rejects_invalid_or_overflowing_density(fake_analyzer, dtype):
    frame = _psd_frame(0, 0, n=9, fs=640, k=0)
    frame["power"] = np.zeros(9, dtype=dtype)
    if dtype is np.int64:
        # Sum is 2**64, which wraps to zero in a signed integer reduction.
        frame.loc[1:4, "power"] = 2**62
    if dtype is complex:
        frame.loc[1, "power"] = 1j
    fake_analyzer.frame = frame
    assert not run.run([_case("fft-zero-record")])[0]["passes"]


def test_peak_threshold_has_fft_density_units():
    for case in CASES:
        if case.get("adapter") == "spectrum_peaks":
            assert case["units"]["threshold"] == "m2/Hz"


def test_jonswap_normalisation_uses_increasing_frequencies(monkeypatch):
    from digitalmodel.motion_forecast import wave_source

    original = wave_source.jonswap_spectrum

    def checked(omega, *args):
        # The normalising trapezoidal integral needs positive frequency increments.
        assert np.all(np.diff(omega) > 0)
        return original(omega, *args)

    monkeypatch.setattr(wave_source, "jonswap_spectrum", checked)
    assert run.run_case(_case("mf-jonswap-shape-above-peak"))["passes"]


def test_psd_frequency_tolerance_boundary(fake_analyzer):
    frame = _psd_frame(0, 20.48, n=513)
    frame.loc[0, "frequency"] = 1e-12 * 100
    fake_analyzer.frame = frame
    assert run.run_case(_psd_case())["passes"]
    frame.loc[0, "frequency"] = np.nextafter(frame.loc[0, "frequency"], np.inf)
    assert not run.run([_psd_case()])[0]["passes"]


def test_integer_comparison_preserves_units_above_float_precision():
    assert not run._within(2**53 + 1, 2**53, {"abs": 0})[0]


def test_unknown_adapter_input_is_not_ignored():
    case = _psd_case()
    typo = dict(case, inputs=dict(case["inputs"], npersegg=16),
                units=dict(case["units"], npersegg="-"))
    assert not run.run([typo])[0]["passes"]


def test_missing_sample_cannot_impersonate_nan_refusal():
    case = _case("mf-directional-nan-refused")
    kwargs = dict(case["inputs"]["kwargs"], headings={"array": [0.0, None]})
    assert not run.run([dict(case, inputs=dict(case["inputs"], kwargs=kwargs))])[0]["passes"]


def test_nan_power_cannot_identify_the_peak(fake_analyzer):
    frame = _psd_frame(np.nan, 0)
    frame.loc[40, ["magnitude", "phase"]] = [2.0, -np.pi / 2]
    fake_analyzer.frame = frame
    assert not run.run([_case("fft-sine-amplitude-phase-k40")])[0]["passes"]


def test_boolean_dc_magnitude_is_not_zero(fake_analyzer):
    frame = _psd_frame(0, 0, n=9, fs=640, k=0)
    frame["magnitude"] = False
    fake_analyzer.frame = frame
    assert not run.run([_case("fft-zero-record")])[0]["passes"]
