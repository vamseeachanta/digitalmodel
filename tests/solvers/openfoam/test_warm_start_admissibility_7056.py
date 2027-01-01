"""Warm-start admissibility A1, A6 and A7 use the shared relative_error operator (#7056).

Comparators are hand-derived values of |value - reference| / |reference|
(NIST DLMF 1.2.8, eq. 3.1.9); the limits are the module's own rules from
docs/domains/openfoam/warm_start.md and are unchanged.
"""
from fractions import Fraction
from pathlib import Path

import pytest

from digitalmodel.solvers.openfoam.warm_start import admissibility as adm
from digitalmodel.solvers.openfoam.warm_start.admissibility import (
    CELL_COUNT_MATCH,
    FIT_CYCLE_AGREEMENT,
    cell_count_match,
    evaluate,
    fit_cycle_agreement,
    speed_difference,
    speed_hop_criterion,
)


@pytest.fixture(autouse=True)
def isolated_campaign(tmp_path, monkeypatch):
    monkeypatch.setenv("DM_CFD_ROOT", str(tmp_path))


def _check(verdict, identifier):
    return next(check for check in verdict.checks if check.identifier == identifier)


def _owner(case: Path, cells: int) -> None:
    mesh = case / "constant" / "polyMesh"
    mesh.mkdir(parents=True, exist_ok=True)
    (mesh / "owner").write_text(f'note "nCells:{cells}";\n')


def _cases(tmp_path, source_speed, target_speed, source_cells=1000, target_cells=1000):
    source, target = tmp_path / "source", tmp_path / "target"
    source.mkdir(parents=True)
    target.mkdir(parents=True)
    (source / "case_provenance.json").write_text(f'{{"speed": {source_speed}, "mesh_level": "40"}}')
    (target / "case_provenance.json").write_text(f'{{"speed": {target_speed}, "mesh_level": "40"}}')
    _owner(source, source_cells)
    _owner(target, target_cells)
    return source, target


def test_criteria_record_operator_limit_and_floor_provenance():
    record = FIT_CYCLE_AGREEMENT.to_record()
    assert (record["operator"], record["comparator"], record["response_unit"]) == (
        "relative_error", "<=", "N")
    assert record["limit"] == {"value": "0.02", "unit": "1"}
    assert record["reference_floor"] == {"value": "1E-9", "unit": "N"}
    assert "zero cycle total" in record["floor_source"]
    cells = CELL_COUNT_MATCH.to_record()
    assert cells["limit"] == {"value": "0.10", "unit": "1"}
    assert cells["reference_floor"] is None
    speed = speed_hop_criterion("speed").to_record()
    assert speed["limit"] == {"value": "0.1", "unit": "1"} and speed["response_unit"] == "m/s"
    assert speed_hop_criterion("geometry").to_record()["limit"] == {"value": "0.000001", "unit": "1"}


def test_fit_cycle_agreement_boundary_and_reference_side():
    # |102 - 100| / 100 = 1/50 = 0.02 exactly: inclusive limit passes.
    at = fit_cycle_agreement(102.0, 100.0)
    assert at.metric == Fraction(1, 50) and at.status == "PASS"
    # The cycle total is the reference: |98 - 100| / 100 = 0.02 passes,
    # |100 - 98| / 98 = 1/49 = 0.0204 fails.
    assert fit_cycle_agreement(98.0, 100.0).status == "PASS"
    swapped = fit_cycle_agreement(100.0, 98.0)
    assert swapped.metric == Fraction(1, 49) and swapped.status == "FAIL"


def test_fit_cycle_agreement_floor_missing_and_nonfinite():
    # Zero cycle total: denominator is the 1e-9 N floor, 1e-12 / 1e-9 = 1e-3 passes.
    floored = fit_cycle_agreement(1e-12, 0.0)
    assert floored.metric == Fraction(1, 1000) and floored.status == "PASS"
    assert fit_cycle_agreement(None, 100.0).status == "NOT_EVALUATED"
    assert fit_cycle_agreement(float("nan"), 100.0).status == "NOT_EVALUATED"


def test_a1_refuses_fit_outside_two_percent(tmp_path, monkeypatch):
    source, target = tmp_path / "source", tmp_path / "target"
    source.mkdir()
    target.mkdir()
    (source / "log.solver").write_text("End\n")
    monkeypatch.setattr(adm, "audit_one",
                        lambda *args: {"verdict": "oscillating", "fit_total": 100.0, "cycle_total": 98.0})
    check = _check(evaluate(source, target, "speed"), "A1")
    assert check.passed is False
    assert "criterion=none" in check.detail and "fit-vs-cycle=2.04%" in check.detail


def test_speed_difference_exact_boundary_passes_where_float_division_did_not():
    # Float (1.1 - 1.0) / 1.0 = 0.10000000000000009 > 0.1 refused this hop before #7056;
    # on the shortest decimal text the ratio is exactly 0.1, at the inclusive limit.
    assert (1.1 - 1.0) / 1.0 > 0.1
    check = speed_difference("speed", 1.0, 1.1)
    assert check.metric == Fraction(1, 10) and check.status == "PASS"
    assert speed_difference("speed", 1.0, 1.11).status == "FAIL"


def test_speed_difference_zero_source_is_not_evaluated_and_geometry_limit():
    zero = speed_difference("speed", 0.0, 1.0)
    assert zero.status == "NOT_EVALUATED" and "floor" in zero.reason
    assert speed_difference("geometry", 2.0, 2.0).status == "PASS"
    # 2e-6 / 2 = 1e-6 is at the limit; 3e-6 / 2 = 1.5e-6 is over it.
    assert speed_difference("geometry", 2.0, 2.000002).status == "PASS"
    assert speed_difference("geometry", 2.0, 2.000003).status == "FAIL"


def test_a6_speed_hop_at_ten_percent_passes_and_over_refuses(tmp_path):
    source, target = _cases(tmp_path, 1.0, 1.1)
    check = _check(evaluate(source, target, "speed", level="40"), "A6")
    assert check.passed is True and "|dU/U|=0.1000" in check.detail
    source, target = _cases(tmp_path / "over", 1.0, 1.2)
    check = _check(evaluate(source, target, "speed", level="40"), "A6")
    assert check.passed is False


def test_a6_zero_source_speed_refuses(tmp_path):
    source, target = _cases(tmp_path, 0, 1.0)
    check = _check(evaluate(source, target, "speed", level="40"), "A6")
    assert check.passed is False
    assert "speed difference not evaluated" in check.detail


def test_a6_caller_max_du_is_the_limit(tmp_path):
    source, target = _cases(tmp_path, 1.0, 1.05)
    assert _check(evaluate(source, target, "speed", level="40", max_du=.05), "A6").passed is True
    assert _check(evaluate(source, target, "speed", level="40", max_du=.04), "A6").passed is False


def test_cell_count_match_boundary_and_zero_target():
    # |900 - 1000| / 1000 = 0.1 exactly passes; |899 - 1000| / 1000 = 0.101 fails.
    assert cell_count_match(900, 1000).status == "PASS"
    assert cell_count_match(1100, 1000).status == "PASS"
    assert cell_count_match(899, 1000).status == "FAIL"
    assert cell_count_match(900, 0).status == "NOT_EVALUATED"
    assert cell_count_match(None, 1000).status == "NOT_EVALUATED"


def test_a7_cell_fallback_refuses_outside_ten_percent(tmp_path):
    source, target = tmp_path / "source", tmp_path / "target"
    source.mkdir()
    target.mkdir()
    (source / "case_provenance.json").write_text('{"speed": 1}')
    (target / "case_provenance.json").write_text('{"speed": 1, "mesh_level": "40"}')
    _owner(source, 899)
    _owner(target, 1000)
    check = _check(evaluate(source, target, "speed", level="40"), "A7")
    assert check.passed is False
    _owner(source, 900)
    check = _check(evaluate(source, target, "speed", level="40"), "A7")
    assert check.passed is True and "within 10%" in check.detail
