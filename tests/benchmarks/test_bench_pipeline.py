"""Pipeline and riser benchmark: every case of benchmarks/pipeline/cases.yaml.

A case passes when the public function reproduces the independent expected value
within the case tolerance. A case recorded as a ``known_gap`` must still fail
numerically (not crash): when the module is corrected, the case is promoted by
removing ``known_gap`` in cases.yaml.
"""
from __future__ import annotations

import importlib.util
import subprocess
import sys
from pathlib import Path

import pytest

_RUN = Path(__file__).resolve().parents[2] / "benchmarks" / "pipeline" / "run.py"
_spec = importlib.util.spec_from_file_location("bench_pipeline_run", _RUN)
bench = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = bench
_spec.loader.exec_module(bench)

_CASES, _DEFAULTS = bench.load_cases()
_REQUIRED = {"id", "function", "inputs", "expected", "source", "hand_calc"}
_SOURCE_TYPES = {"hand_calculation", "existing_test", "reference_case"}


@pytest.mark.parametrize("case", [pytest.param(c, id=c["id"]) for c in _CASES])
def test_case(case):
    outcome = bench.run_case(case, _DEFAULTS)
    assert outcome.status != "ERROR", outcome.message
    detail = (
        f"{case['id']}: actual {outcome.actual!r}, expected {outcome.expected!r}, "
        f"relative error {outcome.rel_error}"
    )
    if case.get("known_gap"):
        # The recorded discrepancy must still be there; once the module is
        # corrected the case passes and its known_gap entry is removed.
        assert outcome.status == "GAP", f"recorded gap now passes, promote it: {detail}"
    else:
        assert outcome.status == "PASS", detail


@pytest.mark.xfail(strict=True, reason="issue #5797: circular import when pipeline_pressure_dnv loads first")
def test_pipeline_pressure_dnv_imports_first():
    code = "import digitalmodel.subsea.pipeline.pipeline_pressure_dnv as m; m.dnv_collapse_pressure"
    proc = subprocess.run([sys.executable, "-c", code], capture_output=True, text=True, timeout=300)
    assert proc.returncode == 0, proc.stderr[-2000:]


def test_case_records_are_complete():
    for case in _CASES:
        missing = _REQUIRED - case.keys()
        assert not missing, f"{case['id']} lacks {sorted(missing)}"
        assert case["source"]["type"] in _SOURCE_TYPES, case["id"]
        assert case["source"].get("basis"), case["id"]
        expected = case["expected"]
        if isinstance(expected, dict):
            assert "unit" in expected, f"{case['id']} expected value has no unit"
        gap = case.get("known_gap")
        if gap:
            assert isinstance(gap.get("issue"), int) and gap["issue"] > 0, case["id"]


def test_every_public_function_has_a_case():
    covered = {c["function"] for c in _CASES}
    required = {
        "digitalmodel.subsea.pipeline.pipeline_pressure:" + name
        for name in (
            "dnv_wall_thickness", "dnv_burst_resistance", "dnv_pressure_containment_check",
            "dnv_system_pressure_test", "dnv_maop", "dnv_containment_resistance_factor",
            "api_water_pressure", "api_elastic_collapse_pressure", "api_collapse_pressure",
            "api_external_collapse_check", "api_ovality_reduction_factor",
            "api_combined_loading_external_check", "api_combined_loading_internal_check",
            "api_propagating_buckle_pressure", "api_transition_water_depth",
            "api_arrestor_limit", "api_propagating_buckle_check",
        )
    } | {
        "digitalmodel.subsea.pipeline.pipeline_pressure:" + name  # re-export (#5797)
        for name in (
            "dnv_collapse_pressure", "dnv_external_collapse_check",
            "dnv_propagating_buckle_pressure", "dnv_propagating_buckle_check",
            "dnv_combined_loading_check",
        )
    } | {
        "digitalmodel.code_checks.dnv_os_f101:" + name
        for name in (
            "plastic_axial_capacity", "plastic_moment_capacity", "pressure_containment_resistance",
            "local_buckling_lcc", "elastic_collapse_pressure", "plastic_collapse_pressure",
            "collapse_pressure", "propagation_pressure", "propagation_check",
        )
    }
    assert not required - covered, sorted(required - covered)


def test_runner_prints_score(capsys):
    bench.main([])
    out = capsys.readouterr().out
    assert f"/{len(_CASES)} cases pass" in out
