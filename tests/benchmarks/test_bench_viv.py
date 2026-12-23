"""VIV and riser dynamics benchmark: every case of benchmarks/viv/cases.yaml.

A case passes when the public function reproduces the independent expected value
within the case tolerance, or raises the expected exception. A case recorded as a
``known_gap`` must still fail in the recorded way: when the module is corrected,
the case is promoted by removing ``known_gap`` in cases.yaml.
"""
from __future__ import annotations

import importlib.util
import sys
from pathlib import Path

import pytest

_RUN = Path(__file__).resolve().parents[2] / "benchmarks" / "viv" / "run.py"
_spec = importlib.util.spec_from_file_location("bench_viv_run", _RUN)
bench = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = bench
_spec.loader.exec_module(bench)

_CASES, _DEFAULTS = bench.load_cases()
_REQUIRED = {"id", "function", "inputs", "expected", "source", "hand_calc"}
_SOURCE_TYPES = {"hand_calculation", "published_table", "standard"}


@pytest.mark.parametrize("case", [pytest.param(c, id=c["id"]) for c in _CASES])
def test_case(case):
    outcome = bench.run_case(case, _DEFAULTS)
    assert outcome.status != "ERROR", outcome.message
    detail = (
        f"{case['id']}: actual {outcome.actual!r}, expected {outcome.expected!r}, "
        f"relative error {outcome.rel_error} {outcome.message}"
    )
    if case.get("known_gap"):
        # The recorded discrepancy must still be there; once the module is
        # corrected the case passes and its known_gap entry is removed.
        assert outcome.status == "GAP", f"recorded gap now passes, promote it: {detail}"
    else:
        assert outcome.status == "PASS", detail


def test_case_count_in_range():
    assert 40 <= len(_CASES) <= 100, len(_CASES)


def test_case_records_are_complete():
    for case in _CASES:
        missing = _REQUIRED - case.keys()
        assert not missing, f"{case['id']} lacks {sorted(missing)}"
        source = case["source"]
        assert source["type"] in _SOURCE_TYPES, case["id"]
        assert source.get("basis"), case["id"]
        if source["type"] == "standard":
            # A code coefficient is either confirmed or says why it is assumed.
            assert source.get("assumed") or source.get("confirmed"), case["id"]
        expected = case["expected"]
        if isinstance(expected, dict) and "raises" not in expected:
            assert "unit" in expected, f"{case['id']} expected value has no unit"
        gap = case.get("known_gap")
        if gap:
            assert isinstance(gap.get("issue"), int) and gap["issue"] > 0, case["id"]
            assert gap.get("observed"), case["id"]


def test_unusual_inputs_are_covered():
    """Zero, NaN and NumPy integer inputs each appear in several cases."""
    text = Path(bench.CASES_FILE).read_text(encoding="utf-8")
    assert text.count(".nan") >= 8
    assert text.count("numpy: int64") >= 8
    assert sum("zero" in c["id"] for c in _CASES) >= 4


def test_every_scored_function_has_a_case():
    covered = {c["function"] for c in _CASES}
    required = {
        "digitalmodel.subsea.viv_analysis.vortex_shedding:VortexSheddingAnalyzer",
        "digitalmodel.subsea.viv_analysis.frequency_calculator:FrequencyCalculator",
        "digitalmodel.subsea.viv_analysis.screening:VIVScreening",
        "digitalmodel.orcaflex.viv_screening:strouhal_number",
        "digitalmodel.orcaflex.viv_screening:VIVScreeningInput",
        "digitalmodel.orcaflex.viv_screening:BeamProperties",
        "digitalmodel.viv_screening.in_line_f105:stability_parameter",
        "digitalmodel.viv_screening.in_line_f105:reduction_factors",
        "digitalmodel.viv_screening.in_line_f105:build",
        "digitalmodel.viv_screening.in_line_f105:InLineResponse",
        "digitalmodel.wind.vortex:shedding_frequency",
        "digitalmodel.wind.vortex:critical_speed",
        "digitalmodel.wind.vortex:scruton_number",
        "digitalmodel.wind.vortex:log_decrement_from_damping_ratio",
        "digitalmodel.wind.vortex:vortex_check",
        "digitalmodel.wind.tubular_vortex:beam_natural_frequency",
        "digitalmodel.wind.tubular_vortex:screen_vortex_bands",
        "digitalmodel.subsea.riser.dynamics:vandiver_added_mass_coefficient",
    } | {
        "digitalmodel.subsea.viv_analysis.tensioned_beam_modes:" + name
        for name in (
            "taut_string_natural_frequency", "tensioned_beam_natural_frequency",
            "wkb_natural_circular_frequency", "pipe_mass_per_length",
        )
    }
    assert not required - covered, sorted(required - covered)


def test_no_free_span_function_is_rescored():
    """benchmarks/pipeline (#5800) scores subsea.pipeline.free_span; this one does not."""
    assert not [c["id"] for c in _CASES if "free_span" in c["function"]]


def test_runner_prints_score(capsys):
    bench.main([])
    out = capsys.readouterr().out
    assert f"/{len(_CASES)} cases pass" in out
