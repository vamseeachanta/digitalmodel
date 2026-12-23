"""Metocean benchmark: every case in benchmarks/metocean/cases.yaml.

Each case runs through the public API (benchmarks/metocean/run.py) and is
compared with a closed-form value that a second, independent numerical method
confirms. A case that disagrees is a finding with an open benchmark-gap issue;
it is marked xfail (strict) here until the module is fixed, so a fix shows up
as XPASS. Cases marked ``assumed`` run, but are kept out of the score.
"""

from __future__ import annotations

import importlib.util
import io
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "metocean" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_metocean_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()

# Case id -> issue for a known discrepancy (do not change the module here).
_PERSISTENCE = ("#6210: analyse_persistence accepts a zero, negative or NaN time step and a "
                "NaN limit")
KNOWN_GAPS: dict[str, str] = {
    "persistence-zero-time-step": _PERSISTENCE,
    "persistence-nan-limit": _PERSISTENCE,
    "extreme-gumbel-quantile-nan-p": "#6211: gumbel_quantile returns NaN for p = NaN",
    "spectrum-statistics-calm-sea":
        "#6212: spectrum_statistics raises ZeroDivisionError on a zero-energy spectrum",
    "profile-current-power-law-nan-depth": "#6213: PowerLawProfile.speed returns NaN for a NaN depth",
    "profile-wind-power-law-nan-height": "#6214: power_law and log_law return NaN for a NaN height",
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"spectrum-": 15, "extreme-": 12, "return-": 5, "contour-": 6, "weibull-": 6,
          "persistence-": 4, "profile-": 4}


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


def test_case_count_in_scope():
    assert 40 <= len(CASES) <= 100


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_unusual_inputs_are_covered():
    text = (ROOT / "benchmarks" / "metocean" / "cases.yaml").read_text(encoding="utf-8")
    assert text.count("int64") >= 5
    assert text.count(".nan") >= 4
    assert sum("raises" in c["expected"] for c in CASES) >= 10


def test_known_gaps_name_existing_cases():
    ids = {c["id"] for c in CASES}
    assert set(KNOWN_GAPS) <= ids


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    scored = [c for c in CASES if not c.get("assumed")]
    assert f"{passed}/{len(scored)} cases pass" in out.getvalue()
    assert passed == len(scored) - sum(1 for c in scored if c["id"] in KNOWN_GAPS)


# ---------------------------------------------------------------------------
# Runner behaviour (review round 2)
# ---------------------------------------------------------------------------
def _case(case_id):
    return next(c for c in CASES if c["id"] == case_id)


def test_refusal_credit_needs_the_generator_to_refuse():
    """A generator that accepts Hs < 0 must fail, even if a reducer later raises."""
    from unittest.mock import patch

    import numpy as np

    from digitalmodel.orcawave import wave_spectrum as ow

    case = _case("spectrum-orcawave-negative-hs")
    with patch.object(ow, "pierson_moskowitz", return_value=np.zeros(101)):
        result = run.run_case(case)
    assert not result["passes"]
    assert result["rows"][0]["actual"].startswith("no exception")


def test_refusal_credit_ignores_a_reducer_rejecting_nonfinite_output():
    """WaveSpectra.jonswap returning NaN densities must not pass a refusal case."""
    from unittest.mock import patch

    import numpy as np

    from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra

    w = np.linspace(0.1, 3.0, 50)
    for case_id in ("spectrum-jonswap-nan-hs", "spectrum-jonswap-gamma-above-range"):
        with patch.object(WaveSpectra, "jonswap", return_value=(w, np.full(50, np.nan))):
            assert not run.run_case(_case(case_id))["passes"], case_id


def test_refusal_from_the_generator_still_passes():
    for case_id in ("spectrum-orcawave-negative-hs", "spectrum-jonswap-nan-hs",
                    "spectrum-jonswap-gamma-above-range", "spectrum-pm-zero-tp"):
        assert run.run_case(_case(case_id))["passes"], case_id


@pytest.mark.parametrize("hs", [-1, float("nan")])
def test_refusal_with_unusual_heights(hs):
    """NumPy int32 and NaN heights reach the generator unchanged and are refused there."""
    import numpy as np

    case = dict(_case("spectrum-orcawave-negative-hs"))
    case["inputs"] = dict(case["inputs"], hs=np.int32(hs) if hs == -1 else hs)
    assert run.run_case(case)["passes"]


def test_refusal_case_with_a_missing_input_is_a_crash_not_a_pass():
    case = dict(_case("spectrum-pm-zero-tp"))
    case["inputs"] = {k: v for k, v in case["inputs"].items() if k != "tp"}
    with pytest.raises(RuntimeError, match="input construction failed"):
        run.run_case(case)
    assert not run.run([case])[0]["passes"]


def test_refusal_case_must_name_its_generator():
    case = dict(_case("spectrum-pm-zero-tp"))
    case["function"] = "digitalmodel.hydrodynamics.wave_spectra:WaveSpectra.spectral_moment"
    with pytest.raises(RuntimeError, match="input construction failed"):
        run.run_case(case)


@pytest.mark.parametrize("ids", [
    ["persistence-zero-time-stepp"],
    ["persistence-zero-time-stepp", "spectrum-pm-hs-recovered"],
])
def test_unknown_case_id_is_refused(ids, capsys):
    argv = ["--strict"] + [a for i in ids for a in ("--id", i)]
    with pytest.raises(SystemExit) as stop:
        run.main(argv)
    assert stop.value.code == 2
    assert "persistence-zero-time-stepp" in capsys.readouterr().err


def test_known_case_id_runs():
    assert run.main(["--strict", "--id", "spectrum-pm-hs-recovered"]) == 0
