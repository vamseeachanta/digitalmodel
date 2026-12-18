"""Offline smoke test for the floating-wind-sizing workflow (issue #1028).

Dispatches the committed example ``input.yml`` through the digitalmodel engine
(basename ``floating_wind_sizing``) and asserts a sane screening summary.
Closed-form / solver-free: no OrcaFlex or OrcaWave licence required.
"""

import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.engine import engine
from digitalmodel.usecase_registry import load_usecases, validate_registry

REPO_ROOT = Path(__file__).resolve().parents[2]
INPUT_YML = (
    REPO_ROOT / "examples" / "workflows" / "floating-wind-sizing" / "input.yml"
)
SUMMARY_JSON = (
    Path("examples")
    / "workflows"
    / "floating-wind-sizing"
    / "results"
    / "floating_wind_sizing_summary.json"
)


def test_floating_wind_sizing_workflow_offline(tmp_path, monkeypatch):
    assert INPUT_YML.exists(), f"missing example input: {INPUT_YML}"

    # Run on a copy: the engine writes logs and results, and the registry tests
    # check in parallel that the committed examples do not change.
    input_path = tmp_path / INPUT_YML.relative_to(REPO_ROOT)
    input_path.parent.mkdir(parents=True)
    shutil.copy(INPUT_YML, input_path)
    monkeypatch.chdir(tmp_path)
    cfg = engine(inputfile=str(input_path))

    result = cfg["floating_wind_sizing"]["result"]
    assert result["n_concepts"] == 3
    assert result["total_variants"] == 12  # 6 semi + 3 spar + 3 barge
    assert 0 < result["total_passed"] <= result["total_variants"]

    archetypes = {c["archetype"] for c in result["concepts"]}
    assert archetypes == {"semi", "spar", "barge"}

    # The spar concept should produce a passing shortlist; the barge (resonant
    # with the wave band) should not.
    by_arch = {c["archetype"]: c for c in result["concepts"]}
    assert by_arch["spar"]["n_passed"] >= 1
    assert by_arch["barge"]["n_passed"] == 0

    # Summary JSON is written and round-trips.
    on_disk = json.loads((tmp_path / SUMMARY_JSON).read_text())
    assert on_disk["total_variants"] == 12


def test_registry_entry_is_valid_and_resolves():
    # The floating-wind-sizing use-case is registered and its template resolves.
    assert validate_registry() == []
    fw = [u for u in load_usecases() if u.id == "floating-wind-sizing"]
    assert len(fw) == 1
    assert fw[0].template_path().exists()
