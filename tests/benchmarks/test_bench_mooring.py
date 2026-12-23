"""Scored mooring and station-keeping benchmark (benchmarks/mooring).

Runs every case of benchmarks/mooring/cases.yaml through the public API. A case
with ``known_gap`` (an issue URL) is a recorded discrepancy and must still fail;
it turns into a pass only when the module is fixed and the gap removed.
"""

import copy
import importlib.util
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "mooring" / "run.py"
SOURCE_KINDS = ("textbook", "standard", "hand", "published")


def _runner():
    spec = importlib.util.spec_from_file_location("bench_mooring_run", RUNNER)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module  # dataclasses look the module up
    spec.loader.exec_module(module)
    return module


bench = _runner()
CASES = bench.load_cases()


@pytest.mark.parametrize("case", CASES, ids=[c["id"] for c in CASES])
def test_case(case):
    outcome = bench.run_case(case)
    if case.get("known_gap"):
        assert not outcome.passed, f"{case['id']} now passes: remove known_gap"
        pytest.xfail(case["known_gap"])
    assert outcome.passed, (
        f"got {outcome.actual!r}, expected {outcome.expected!r}, "
        f"rel.err {outcome.error} {outcome.message}"
    )


@pytest.mark.parametrize("case", CASES, ids=[c["id"] for c in CASES])
def test_case_is_sourced_with_units_and_tolerance(case):
    assert case["source"].strip().lower().startswith(SOURCE_KINDS), case["source"]
    expected = case["expected"]
    if isinstance(expected, dict):
        assert expected.get("unit"), "numeric expected value needs a unit"
        assert set(case["tolerance"]) <= {"rel", "abs"} and case["tolerance"]
    if case["source"].lower().startswith("hand"):
        assert case.get("hand_calc") or case.get("reused"), "hand source needs its working"


def test_every_listed_public_function_has_a_case():
    covered = {c["function"] for c in CASES}
    for target in (
        "digitalmodel.subsea.mooring_analysis.catenary:CatenaryAnalyzer.solve_catenary",
        "digitalmodel.subsea.mooring_analysis.catenary:CatenaryAnalyzer.solve_for_horizontal_tension",
        "digitalmodel.subsea.mooring_analysis.catenary:CatenaryAnalyzer.calculate_stiffness",
        "digitalmodel.subsea.mooring_analysis.catenary:CatenaryAnalyzer.check_touchdown",
        "digitalmodel.marine_ops.marine_analysis.catenary:CatenarySolver.solve",
        "digitalmodel.subsea.mooring_analysis.line_strength:ship_design_mbl",
        "digitalmodel.subsea.mooring_analysis.line_strength:head_stern_breast_lines",
        "digitalmodel.subsea.mooring_analysis.line_strength:adjusted_mbl",
        "digitalmodel.subsea.mooring_analysis.screening:harmonic_surge",
        "digitalmodel.subsea.mooring_analysis.screening:api_2sk_strength",
        "digitalmodel.subsea.mooring_analysis.screening:dnv_e301_strength",
        "digitalmodel.subsea.mooring_analysis.screening:dnv_e301_2010_strength",
        "digitalmodel.subsea.mooring_analysis.screening:api_studless_damage",
        "digitalmodel.subsea.mooring_analysis.screening:dnv_studless_damage",
        "digitalmodel.mooring_fatigue.curves:orq_breaking_strength_kN",
        "digitalmodel.geotechnical.anchors:drag_anchor_capacity",
        "digitalmodel.geotechnical.anchors:suction_anchor_capacity",
        "digitalmodel.geotechnical.anchors:check_anchor_fos",
        "digitalmodel.tug.bollard_pull:bollard_pull",
        "digitalmodel.tug.bollard_pull:escort_force",
        "digitalmodel.tug.bollard_pull:required_bollard_pull",
        "digitalmodel.tug.towline:speed_amplification_factor",
        "digitalmodel.tug.towline:towline_load",
        "digitalmodel.tug.towline:snapback_recoil_energy",
        "digitalmodel.tug.towline:bridle_forces",
        "digitalmodel.marine_operations.towing:check_bollard_pull",
        "digitalmodel.marine_operations.towing:check_towing_gear",
        "digitalmodel.marine_operations.towing:solve_towline",
        "digitalmodel.marine_operations.towing:drift_force",
        "digitalmodel.marine_operations.towing:optimize_tow",
        "digitalmodel.marine_operations.towing:simulate_tow",
    ):
        assert target in covered, target


def test_runner_reports_a_wrong_expected_value_as_failure():
    """Negative control: a 1 % error on a 1e-9 case must fail."""
    case = copy.deepcopy(CASES[0])
    case["expected"]["value"] *= 1.01
    assert not bench.run_case(case).passed


def test_runner_main_scores_all_cases(capsys):
    assert bench.main([]) == 0
    out = capsys.readouterr().out
    expected_passes = sum(not c.get("known_gap") for c in CASES)
    assert f"{expected_passes}/{len(CASES)} cases pass" in out
