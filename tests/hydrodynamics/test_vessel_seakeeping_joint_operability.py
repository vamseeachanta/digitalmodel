"""Joint operability across axes in vessel_seakeeping (issue #9111)."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.vessel_seakeeping import workflow
from digitalmodel.vessel_seakeeping.workflow import router

FREQS = [0.3, 0.5, 0.7, 0.9, 1.1, 1.3, 1.5]
# Heave responds to long waves, roll to short ones.
HEAVE_RAO = [1.0, 0.9, 0.4, 0.1, 0.05, 0.02, 0.01]
ROLL_RAO = [0.1, 0.2, 0.5, 1.5, 3.0, 3.0, 2.0]
# Calm state passes both axes; the 14 s state fails heave only (1.236 m > 1.0 m);
# the 5 s state fails roll only (4.20 deg > 1.0 deg). Each axis: 75 %.
SEA_STATES = [
    {"hs": 0.5, "tp": 8.0, "probability": 0.5},
    {"hs": 3.0, "tp": 14.0, "probability": 0.25},
    {"hs": 3.0, "tp": 5.0, "probability": 0.25},
]


def _cfg(tmp_path, required=70.0, dofs=None, **extra):
    settings = {
        "required_operability_pct": required,
        "output_dir": str(tmp_path),
        "rao_frequency_rad_s": FREQS,
        "sea_states": SEA_STATES,
        "dofs": dofs if dofs is not None else [
            {"name": "heave", "unit": "m", "rao_amplitude": HEAVE_RAO, "criterion": 1.0},
            {"name": "roll", "unit": "deg", "rao_amplitude": ROLL_RAO, "criterion": 1.0},
        ],
    }
    settings.update(extra)
    return {"basename": "joint", "vessel_seakeeping": settings}


def test_disjoint_axis_failures_give_joint_below_each_axis(tmp_path):
    result = router(_cfg(tmp_path))["vessel_seakeeping"]
    per_axis = [d["operability_pct"] for d in result["dofs"]]
    assert per_axis == pytest.approx([75.0, 75.0])
    assert all(d["passes"] for d in result["dofs"])
    assert result["joint_operability_pct"] == pytest.approx(50.0)
    assert result["joint_operability_pct"] < min(per_axis)
    assert [s["operable"] for s in result["joint_sea_states"]] == [True, False, False]
    assert [s["failing_dofs"] for s in result["joint_sea_states"]] == [[], ["heave"], ["roll"]]
    # Every axis meets 70 % alone, but only 50 % of the time do all pass together.
    assert result["screening_status"] == "fail"


def test_joint_requirement_exactly_met_passes(tmp_path):
    result = router(_cfg(tmp_path, required=50.0))["vessel_seakeeping"]
    assert result["joint_operability_pct"] == pytest.approx(50.0)
    assert result["screening_status"] == "pass"


def test_joint_counts_not_evaluated_between_bounds():
    states = [
        [{"operable": True}, {"operable": True}, {"operable": False}, {"operable": None}],
        [{"operable": np.True_}, {"operable": None}, {"operable": True}, {"operable": None}],
    ]
    scatter = [{"hs": 1.0, "tp": 8.0, "probability": p} for p in (0.1, 0.2, 0.3, 0.4)]
    joint = workflow._joint_operability(states, scatter, ["heave", "roll"])
    assert [s["operable"] for s in joint["sea_states"]] == [True, None, False, None]
    assert [s["failing_dofs"] for s in joint["sea_states"]] == [[], [], ["heave"], []]
    # 0.1 + 0.2 built from decimal steps lands on 30.000000000000004.
    assert joint["operability_pct"] == pytest.approx(10.0)
    assert joint["operability_upper_pct"] == pytest.approx(70.0)
    assert math.isclose(joint["operability_upper_pct"] - joint["operability_pct"], 60.0)


def test_joint_status_on_decimal_edges():
    # Joint 0.1 + 0.2 of a total 1.0 is 30.000000000000004 %; 30 % is met.
    states = [[{"operable": True}, {"operable": np.True_}, {"operable": np.False_}]]
    scatter = [{"hs": 1.0, "tp": 8.0, "probability": p} for p in (0.1, 0.2, 0.7)]
    joint = workflow._joint_operability(states, scatter, ["roll"])
    assert joint["sea_states"][-1]["failing_dofs"] == ["roll"]
    assert workflow._status(30.0, joint["operability_pct"], joint["operability_upper_pct"]) == "pass"
    assert workflow._status(30.1, joint["operability_pct"], joint["operability_upper_pct"]) == "fail"
    assert workflow._status(70.0, 10.0, 0.7 / 1.0 * 100.0) == "not_evaluated"


def test_single_dof_joint_equals_its_own_operability(tmp_path):
    dofs = [{"name": "roll", "unit": "deg", "rao_amplitude": ROLL_RAO, "criterion": 1.0}]
    result = router(_cfg(tmp_path, dofs=dofs))["vessel_seakeeping"]
    assert result["joint_operability_pct"] == result["dofs"][0]["operability_pct"] == 75.0
    assert result["screening_status"] == "pass"


def test_report_builder_checks_joint_verdict(tmp_path, monkeypatch):
    import importlib.util
    from pathlib import Path

    import yaml

    script = (Path(__file__).resolve().parents[2]
              / "scripts/reports/build_vessel_seakeeping_module_report.py")
    spec = importlib.util.spec_from_file_location("seakeeping_joint_report", script)
    build = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(build)
    cfg = _cfg(tmp_path)
    cfg["vessel_seakeeping"]["vessel"] = "illustrative"
    source = tmp_path / "input.yml"
    source.write_text(yaml.safe_dump(cfg), encoding="utf-8")
    monkeypatch.setattr(build, "EXAMPLE", str(source))
    assert build.calculate(tmp_path / "scratch")["status"] == "fail"
    rows = [{"dof": "heave", "unit": "m", "hs": 1.0, "tp": 8.0, "probability": 1.0,
             "criterion": 1.0, "significant_amplitude": 0.5, "operable": True,
             "not_evaluated_reason": ""}]
    one = {"sea_states": [{"hs": 1.0, "tp": 8.0, "probability": 1.0}],
           "dofs": [{"name": "heave", "unit": "m", "criterion": 1.0}],
           "required_operability_pct": 70.0}
    summary = [{"dof": "heave", "unit": "m", "criterion": 1.0, "operability_pct": 100.0,
                "operability_upper_pct": 100.0, "not_evaluated_pct": 0.0,
                "not_evaluated_reason": "", "required_operability_pct": 70.0,
                "passes": True, "status": "pass"}]
    with pytest.raises(ValueError, match="stale overall verdict"):
        build.validate_output(one, rows, summary, "fail")


def test_joint_equals_lowest_axis_when_one_axis_fails_in_every_failing_state(tmp_path):
    # Pitch with unit RAO and a 1 deg criterion fails at 14 s and 5 s, the union
    # of the heave and roll failures, so the joint figure equals pitch's 50 %.
    dofs = [
        {"name": "heave", "unit": "m", "rao_amplitude": HEAVE_RAO, "criterion": 1.0},
        {"name": "roll", "unit": "deg", "rao_amplitude": ROLL_RAO, "criterion": 1.0},
        {"name": "pitch", "unit": "deg", "rao_amplitude": [1.0] * 7, "criterion": 1.0},
    ]
    result = router(_cfg(tmp_path, dofs=dofs))["vessel_seakeeping"]
    per_axis = [d["operability_pct"] for d in result["dofs"]]
    assert per_axis == pytest.approx([75.0, 75.0, 50.0])
    assert result["joint_operability_pct"] == pytest.approx(min(per_axis))
    assert [s["failing_dofs"] for s in result["joint_sea_states"]] == [
        [], ["heave", "pitch"], ["roll", "pitch"]]


def test_workflow_doc_says_joint_can_fall_below_lowest_axis():
    doc = " ".join(workflow.__doc__.split())
    assert "can fall below" in doc
    assert "and falls below" not in doc


def test_report_limitation_matches_joint_calculation():
    from pathlib import Path

    root = Path(__file__).resolve().parents[2]
    for rel in ("scripts/reports/build_vessel_seakeeping_module_report.py",
                "docs/reports/modules/vesselseakeeping/index.html"):
        text = (root / rel).read_text(encoding="utf-8")
        assert "simultaneous operability percentage across components" not in text, rel
        assert "instantaneous" in text, rel
