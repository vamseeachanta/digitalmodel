"""The weld-fatigue quick-check runs through ``python -m digitalmodel`` (#818).

Hand check for the registry input (DNV-RP-C203, class F, seawater with
cathodic protection, Table 2-2: knee at 1e6 cycles, m2 = 5, log a2 = 15.091;
thickness exponent k = 0.25 for class F, t_ref = 25 mm):

    S_applied = S * (40 / 25) ** 0.25          (both bins above the knee cycles)
    N         = 10 ** 15.091 / S_applied ** 5
    D         = 25 yr * (1e5 / N(28 MPa) + 1e6 / N(16 MPa)) = 0.101044
"""

from __future__ import annotations

import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.engine import engine
from digitalmodel.workflow_registry import load_registry

REPO_ROOT = Path(__file__).resolve().parents[2]
INPUT = REPO_ROOT / "examples/workflows/weld-fatigue-quickcheck/input.yml"


def _hand_damage() -> float:
    factor = (40.0 / 25.0) ** 0.25
    allowable = [10**15.091 / (s * factor) ** 5 for s in (28.0, 16.0)]
    return 25.0 * (1.0e5 / allowable[0] + 1.0e6 / allowable[1])


def test_engine_runs_weld_fatigue_and_writes_artifacts(tmp_path, monkeypatch):
    case = tmp_path / "input.yml"
    shutil.copy(INPUT, case)
    monkeypatch.chdir(tmp_path)

    cfg = engine(inputfile=str(case))

    result = cfg["weld_fatigue"]["result"]
    assert result["total_damage"] == pytest.approx(_hand_damage(), rel=1e-9)
    assert result["total_damage"] == pytest.approx(0.101044, abs=5e-7)
    assert result["pass_fail"] == "PASS"
    assert result["standard"] == "DNV-RP-C203"
    assert result["weld_class"] == "F"
    assert result["environment"] == "seawater_cp"
    assert cfg["screening_status"] == "pass"

    out = tmp_path / "results" / "weld_fatigue"
    for name in ("weld_fatigue_summary.json", "weld_fatigue_result.csv", "weld_fatigue_result.html"):
        assert (out / name).is_file(), name
    summary = json.loads((out / "weld_fatigue_summary.json").read_text(encoding="utf-8"))
    assert summary["total_damage"] == pytest.approx(result["total_damage"], rel=1e-12)
    assert len(summary["bins"]) == 2


def test_registry_lists_the_weld_fatigue_workflow():
    rows = [row for row in load_registry()["workflows"] if row["id"] == "weld-fatigue-quickcheck"]
    assert len(rows) == 1
    assert rows[0]["basename"] == "weld_fatigue"
    assert (REPO_ROOT / rows[0]["input"]).is_file()
