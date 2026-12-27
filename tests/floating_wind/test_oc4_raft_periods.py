"""OC4 natural periods from RAFT against the OpenFAST decays (#5780).

RAFT is not installed in the gate, so ``run_raft`` is replaced by a stand-in
and only the comparison and the recorded file are checked here.
"""

from __future__ import annotations

import datetime
import importlib.util
import json
import math
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "fowt" / "run_oc4_raft_periods.py"
RESULTS = ROOT / "docs" / "domains" / "orcaflex" / "examples" / "fowt" / "oc4-deepcwind"


def _script():
    spec = importlib.util.spec_from_file_location("run_oc4_raft_periods", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


RAFT = {"surge": 110.0, "sway": 110.0, "heave": 17.0, "roll": 25.0, "pitch": 25.0, "yaw": 80.0}
DECAY = {"decays": [{"dof": "surge", "period_s": 100.0}, {"dof": "heave", "period_s": 20.0},
                    {"dof": "pitch", "period_s": 25.0}, {"dof": "yaw", "period_s": 64.0}]}
LIN = {"surge": 100.0, "heave": 17.0, "pitch": 20.0, "yaw": 80.0}


def test_compare_gives_raft_differences_by_motion():
    rows = {row["dof"]: row for row in _script().compare(RAFT, DECAY, LIN)}
    assert list(rows) == ["surge", "heave", "pitch", "yaw"]
    assert rows["surge"]["raft_period_s"] == 110.0
    assert rows["surge"]["difference_from_decay_pct"] == pytest.approx(10.0)
    assert rows["heave"]["difference_from_decay_pct"] == pytest.approx(-15.0)
    assert rows["pitch"]["difference_from_linearisation_pct"] == pytest.approx(25.0)
    assert rows["yaw"]["difference_from_decay_pct"] == pytest.approx(25.0)
    assert rows["yaw"]["difference_from_linearisation_pct"] == pytest.approx(0.0)


def test_compare_accepts_numpy_numbers():
    raft = {dof: np.float32(value) for dof, value in RAFT.items()}
    lin = {dof: np.int32(value) for dof, value in LIN.items()}
    rows = _script().compare(raft, DECAY, lin)
    assert rows[0]["difference_from_linearisation_pct"] == pytest.approx(10.0)


def test_compare_marks_a_missing_decay_not_established():
    decay = {"decays": [row for row in DECAY["decays"] if row["dof"] != "yaw"]}
    rows = {row["dof"]: row for row in _script().compare(RAFT, decay, LIN)}
    assert rows["yaw"]["decay_period_s"] is None
    assert rows["yaw"]["difference_from_decay_pct"] is None


@pytest.mark.parametrize("bad", [math.nan, math.inf, -1.0, 0.0, True, np.bool_(True), None,
                                 "113", 1 + 2j, datetime.timedelta(seconds=5),
                                 datetime.datetime(2026, 1, 1), np.ma.masked])
@pytest.mark.parametrize("where", ["raft", "decay", "lin"])
def test_compare_refuses_a_period_that_is_not_finite_and_positive(bad, where):
    raft, decay, lin = dict(RAFT), {"decays": [dict(r) for r in DECAY["decays"]]}, dict(LIN)
    if where == "raft":
        raft["heave"] = bad
    elif where == "decay":
        decay["decays"][1]["period_s"] = bad
    else:
        lin["heave"] = bad
    with pytest.raises((TypeError, ValueError)):
        _script().compare(raft, decay, lin)


def test_compare_refuses_raft_without_matched_modes():
    with pytest.raises(ValueError, match="RAFT"):
        _script().compare(None, DECAY, LIN)
    with pytest.raises(ValueError, match="RAFT"):
        _script().compare({"surge": 110.0}, DECAY, LIN)


def test_main_writes_the_comparison(tmp_path, monkeypatch):
    script = _script()
    design = tmp_path / "design.yaml"
    design.write_text("site: {water_depth: 200}\n", encoding="utf-8")
    seen = {}

    def fake_run_raft(mapping):
        seen["design"], seen["cwd"] = mapping, Path.cwd()
        return SimpleNamespace(raft_version="2.0.4", periods_s=dict(RAFT))

    monkeypatch.setattr(script, "run_raft", fake_run_raft)
    out = tmp_path / "raft.json"
    assert script.main(["--design", str(design), "--out", str(out)]) == 0
    assert seen == {"design": {"site": {"water_depth": 200}}, "cwd": tmp_path}
    record = json.loads(out.read_text(encoding="utf-8"))
    assert record["raft_version"] == "2.0.4"
    assert [row["dof"] for row in record["periods"]] == ["surge", "heave", "pitch", "yaw"]
    assert record["periods"][0]["raft_period_s"] == 110.0


def test_recorded_file_matches_its_inputs():
    record = json.loads((RESULTS / "raft_periods.json").read_text(encoding="utf-8"))
    decay = json.loads((RESULTS / "openfast_decay.json").read_text(encoding="utf-8"))
    script = _script()
    lin = script.linearisation_periods()
    raft = {row["dof"]: row["raft_period_s"] for row in record["periods"]}
    rows = script.compare({**raft, "sway": 1.0, "roll": 1.0}, decay, lin)
    # Floats to 1e-12 relative, not bit for bit: the recorded values are the
    # correctly rounded ones, and a reordering of the same formula in
    # compare_periods may move the last bit. dof, keys and None fields stay exact.
    assert len(rows) == len(record["periods"])
    for row, recorded in zip(rows, record["periods"]):
        assert row.keys() == recorded.keys()
        for key, value in recorded.items():
            if isinstance(value, float):
                assert row[key] == pytest.approx(value, rel=1e-12, abs=0.0), (row["dof"], key)
            else:
                assert row[key] == value, (row["dof"], key)
    assert record["raft_version"] == script.RAFT_REQUIREMENT.split("==")[1]
