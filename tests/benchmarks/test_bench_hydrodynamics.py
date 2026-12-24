"""Hydrodynamics benchmark: every case in benchmarks/hydrodynamics/cases.yaml.

Each case runs through the public API (benchmarks/hydrodynamics/run.py) and is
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
RUNNER = ROOT / "benchmarks" / "hydrodynamics" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_hydrodynamics_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {
    "diffraction-cylinder-capytaine-heave-radiation-w3p25":
        "#1825: Capytaine 3.1.0 heave damping on 864 panels is 78.0 N s/m (5.01 % of the "
        "series peak) below the Yeung solution at 3.25 rad/s; it rose 2.8 % from 384 panels",
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"dispersion-": 10, "airy-": 8, "stokes": 5, "doppler-": 3, "morison-": 6,
          "coeff-": 12, "rao-": 6, "response-": 6, "current-": 12, "diffraction-": 7}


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


def test_no_f105_viv_case():
    """DNV-RP-F105 VIV is benchmarked elsewhere."""
    for case in CASES:
        assert "compute_wave_velocity" not in case["function"]
        assert "viv_screening" not in case["function"]


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_known_gaps_name_existing_cases():
    ids = {c["id"] for c in CASES}
    assert set(KNOWN_GAPS) <= ids


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    assert f"{passed}/{len(CASES)} cases pass" in out.getvalue()
    assert passed == len(CASES) - len(KNOWN_GAPS)


# Review round 2 (Codex, 23 Dec 2026), point 5: the diffraction adapter shall not
# return another frequency's coefficients.
_CYL = "cylinder_r1_t0.5_d10/capytaine_fine"


def test_diffraction_adapter_reads_the_requested_frequency():
    out = run._diffraction_result({"result": _CYL, "w": 3.25})
    assert out["A33"] == pytest.approx(1502.584276, abs=1e-6)
    assert out["B33"] == pytest.approx(1249.214921, abs=1e-6)


@pytest.mark.parametrize("w", [float("nan"), float("inf"), -3.25, 0.0, True, "3.25", None])
def test_diffraction_adapter_rejects_an_invalid_frequency(w):
    with pytest.raises(ValueError):
        run._diffraction_result({"result": _CYL, "w": w})


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), 0.0, -1.0, "1.4"])
def test_diffraction_adapter_rejects_an_invalid_period(tmp_path, monkeypatch, bad):
    """A NaN first period won the nearest-frequency search and returned the 4.50 rad/s values."""
    import json

    data = json.loads((run.DIFFRACTION_RESULTS / f"{_CYL}.json").read_text(encoding="utf-8"))
    data["periods_s"][0] = bad
    scratch = tmp_path / f"{_CYL}.json"
    scratch.parent.mkdir(parents=True)
    scratch.write_text(json.dumps(data), encoding="utf-8")
    monkeypatch.setattr(run, "DIFFRACTION_RESULTS", tmp_path)
    with pytest.raises(ValueError):
        run._diffraction_result({"result": _CYL, "w": 3.25})
