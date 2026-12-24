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

import numpy as np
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


def _case(case_id):
    return next(c for c in _CASES if c["id"] == case_id)


def _patched_outcome(case_id, value):
    from unittest.mock import patch

    case = _case(case_id)
    target = case["function"].replace(":", ".") + "." + case["method"]
    with patch(target, return_value=value):
        return bench.run_case(case, _DEFAULTS)


@pytest.mark.parametrize(
    "value",
    [
        pytest.param(np.complex128(0.4 + 9j), id="numpy-complex"),
        pytest.param(complex(0.4, 9.0), id="python-complex"),
        pytest.param(np.complex128(0.4 + 0j), id="numpy-complex-zero-imag"),
        pytest.param(np.array([0.4, 0.4]), id="array"),
        pytest.param("0.4", id="string"),
        pytest.param(None, id="none"),
    ],
)
def test_non_real_result_does_not_pass(value):
    """Shedding frequency 0.2 x 1 / 0.5 = 0.4 Hz; a non-real return is a FAIL."""
    assert _patched_outcome("st-shedding-typical", value).status == "FAIL"


@pytest.mark.parametrize("value", [True, np.bool_(True)], ids=["bool", "numpy-bool"])
def test_boolean_is_not_scored_as_one(value):
    """A circular cylinder has Ca = 1.0; True must not score as 1.0."""
    case = next(c for c in _CASES if c["function"].endswith("vandiver_added_mass_coefficient"))
    from unittest.mock import patch

    with patch(case["function"].replace(":", "."), return_value=value):
        assert bench.run_case(case, _DEFAULTS).status == "FAIL"


@pytest.mark.parametrize("value", [False, np.bool_(False)], ids=["bool", "numpy-bool"])
def test_boolean_is_not_scored_as_zero(value):
    assert bench._compare(value, 0.0, {"rel": 1e-9})[0] is False


@pytest.mark.parametrize(
    "value",
    [0.4, np.float64(0.4), np.array(0.4)],
    ids=["float", "float64", "0d-array"],
)
def test_real_numpy_scalars_still_pass(value):
    outcome = _patched_outcome("st-shedding-typical", value)
    assert outcome.status == "PASS", outcome


@pytest.mark.parametrize("value", [4, np.int32(4), np.int64(4)], ids=["int", "int32", "int64"])
def test_integer_results_are_scored(value):
    assert bench._compare(value, 4.0, {"rel": 1e-9}) == (True, 0.0)


def test_nan_result_fails_against_finite_expected():
    assert _patched_outcome("st-shedding-typical", np.float64("nan")).status == "FAIL"


@pytest.mark.parametrize(
    "value",
    [np.timedelta64(1, "ns"), np.array(np.timedelta64(1, "ns")), np.timedelta64(1, "s")],
    ids=["timedelta-ns", "timedelta-0d-array", "timedelta-s"],
)
def test_duration_is_not_scored_as_coefficient(value):
    """Ca = 1.0 is a mass ratio; a 1 ns or 1 s duration must FAIL, not PASS or raise."""
    from unittest.mock import patch

    case = _case("rd-added-mass-circular")
    with patch(case["function"].replace(":", "."), return_value=value):
        assert bench.run_case(case, _DEFAULTS).status == "FAIL"


@pytest.mark.parametrize(
    "value",
    [np.timedelta64(4, "ns"), np.datetime64(4, "ns"), np.array(np.timedelta64(4, "s"))],
    ids=["timedelta", "datetime", "timedelta-0d-array"],
)
def test_compare_rejects_time_values(value):
    assert bench._compare(value, 4.0, {"rel": 1e-9}) == (False, None)
