"""B401 phase peak demand and overall adequacy for audit item 5."""

from pathlib import Path

import pytest
import yaml
from loguru import logger

from digitalmodel.cathodic_protection.b401_structures_phases import _output_checks
from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection
from digitalmodel.cathodic_protection.report_adapters import anode_design_report
from digitalmodel.reporting import StatusBlock, TableBlock


@pytest.mark.parametrize(
    "peaks, expected_initial, expected_final",
    [
        pytest.param(
            {},
            (None, None, "NOT_EVALUATED"),
            (None, None, "NOT_EVALUATED"),
            id="both-missing",
        ),
        pytest.param(
            {"final_current_A": 0},
            (None, None, "NOT_EVALUATED"),
            (0, 0, "PASS"),
            id="initial-missing-final-zero",
        ),
        pytest.param(
            {"initial_current_A": 0},
            (0, 0, "PASS"),
            (None, None, "NOT_EVALUATED"),
            id="initial-zero-final-missing",
        ),
        pytest.param(
            {"initial_current_A": 0, "final_current_A": 0},
            (0, 0, "PASS"),
            (0, 0, "PASS"),
            id="both-zero",
        ),
        pytest.param(
            {"initial_current_A": 2, "final_current_A": 20},
            (2, 1, "PASS"),
            (20, 10, "FAIL"),
            id="both-supplied",
        ),
    ],
)
def test_phase_output_checks(peaks, expected_initial, expected_final):
    checks = _output_checks(
        {"mean_current_A": 1, **peaks},
        {"total_output_initial_A": 2, "total_output_final_A": 2},
    )
    for case, expected in (("initial", expected_initial), ("final", expected_final)):
        check = checks[f"{case}_output"]
        assert check["output_A"] == 2
        assert (check["demand_A"], check["ratio"], check["result"]) == expected


def test_explicit_null_is_rejected_as_a_supplied_nonnumeric_peak():
    with pytest.raises((TypeError, ValueError)):
        _output_checks(
            {"mean_current_A": 1, "initial_current_A": None},
            {"total_output_initial_A": 2, "total_output_final_A": 2},
        )


@pytest.mark.parametrize(
    "family_passes", [True, False], ids=["families-pass", "family-fails"]
)
def test_missing_peak_in_route_and_report(family_passes):
    fixture = (
        Path(__file__).resolve().parents[1]
        / "fixtures/cathodic_protection/workflow_inputs/riser_base_phased.yml"
    )
    cfg = yaml.safe_load(fixture.read_text(encoding="utf-8"))
    inputs = cfg["inputs"]
    if family_passes:
        for family in inputs["anode_families"]:
            family["count"] = 100
    assessment = inputs["riser_base_assessment"]
    del assessment["retrofit"]
    assessment["phases"] = assessment["phases"][:1]
    phase_family = assessment["phases"][0]["families"][0]

    complete_status = run_cathodic_protection(cfg)["results"]["status"]
    assert complete_status["result"] == ("PASS" if family_passes else "FAIL")
    del phase_family["final_current_A"]
    messages = []
    sink = logger.add(
        messages.append, filter=lambda record: " status " in record["message"]
    )
    try:
        routed = run_cathodic_protection(cfg)
    finally:
        logger.remove(sink)
    status = routed["results"]["status"]
    assert status["result"] == "FAIL"
    if family_passes:
        assert status["governing_case"] == "phase_output:not_evaluated"
        assert status["governing_family"] is None
        assert status["governing_ratio"] is None
        assert "missing peak demand" in status["reason"]
    else:
        # The hatch requires 20.6 kg against two installed 5 kg anodes.
        assert status["governing_family"] == "hatch"
        assert status["governing_case"] == "mass"
        assert status == complete_status
    (message,) = messages
    assert message.record["level"].name == "WARNING"
    assert " status FAIL " in message.record["message"]
    assert status["reason"] in message.record["message"]
    blocks = [
        block
        for section in anode_design_report(routed).sections
        for block in section.blocks
    ]
    verdict = next(block for block in blocks if isinstance(block, StatusBlock))
    assert verdict.status == status["result"]
    assert status["reason"] in verdict.detail
    ledger = next(
        block
        for block in blocks
        if isinstance(block, TableBlock) and block.title == "Phase mass ledger"
    )
    cells = dict(zip(ledger.columns, ledger.rows[0], strict=True))
    assert cells["Initial result"] == "PASS"
    assert cells["Final demand [A]"] is None
    assert cells["Final demand/output ratio"] is None
    assert cells["Final result"] == "NOT_EVALUATED"
