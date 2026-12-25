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



def _case(tmp_path, monkeypatch, edit):
    import yaml

    data = yaml.safe_load(INPUT.read_text(encoding="utf-8"))
    edit(data["weld_fatigue"])
    case = tmp_path / "input.yml"
    case.write_text(yaml.safe_dump(data), encoding="utf-8")
    monkeypatch.chdir(tmp_path)
    return case


@pytest.mark.parametrize(
    "edit, named",
    [
        # A misspelled block key used to run and PASS as if it were applied (#7048).
        (lambda block: block.update(design_life_yeras=50.0), "design_life_yeras"),
        (lambda block: block.update(zz_misspelled_key=1), "zz_misspelled_key"),
        # A misspelled histogram key was dropped in the same way.
        (lambda block: block["histogram"][0].update(cycle=1.0e9), "cycle"),
    ],
)
def test_engine_refuses_an_unknown_weld_fatigue_key(tmp_path, monkeypatch, edit, named):
    case = _case(tmp_path, monkeypatch, edit)

    with pytest.raises(ValueError, match=named):
        engine(inputfile=str(case))
    assert not (tmp_path / "results" / "weld_fatigue" / "weld_fatigue_summary.json").exists()


def test_engine_still_accepts_every_documented_weld_fatigue_key(tmp_path, monkeypatch):
    def edit(block):
        block.update(t_ref_mm=25.0, thickness_exponent=0.25)

    cfg = engine(inputfile=str(_case(tmp_path, monkeypatch, edit)))

    assert cfg["weld_fatigue"]["result"]["total_damage"] == pytest.approx(_hand_damage(), rel=1e-9)
