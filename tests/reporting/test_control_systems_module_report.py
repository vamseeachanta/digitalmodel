# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#8001)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_control_systems_module_report.py"
REPORT = ROOT / "docs/reports/modules/control_systems"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("control_systems_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-15)


def assert_oracle(data):
    # Two parallel umbilicals at 0.8, SCMs at 0.9, everything else always up.
    one_umbilical = 1.0 - 0.2 * 0.2
    assert data["healthy_trees"] == ["tree-1", "tree-2"]
    lost = {r["component_id"]: r["lost_tree_ids"] for r in data["fmea"]}
    assert lost == {"manifold": [], "scm-1": ["tree-1"], "scm-2": ["tree-2"],
                    "ctl-1": ["tree-1"], "ctl-2": ["tree-2"], "umb-a": [], "umb-b": [],
                    "well-1": ["tree-1"], "well-2": ["tree-2"]}
    assert sum(r["single_point"] for r in data["fmea"]) == 6
    sb = data["signal_budget"]
    close(sb["received_level_db"], 10.0 - 0.5 * 30.0 - 3.0)
    close(sb["margin_db"], -8.0 + 20.0)
    close(sb["max_length_km"], (10.0 - 3.0 + 20.0 - 6.0) / 0.5)
    assert sb["passes"] is True
    av = data["availability"]
    for tree in ("tree-1", "tree-2"):
        close(av["tree_availability"][tree], one_umbilical * 0.9)
    close(av["expected_trees_controlled"], 2 * 0.864)
    close(av["all_trees_availability"], 0.7776)
    assert av["enumerated_states"] == 16


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["availability"]["all_trees_availability"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text


def test_fmea_method_distinguishes_non_connectivity_modes():
    module = builder()
    data = module.calculate()
    page = module.render(data)
    method = page.split('id="s4"')[1].split('id="s5"')[0]
    assert "loses_connectivity=True" in method
    assert "Other modes lose no trees" in method
    assert "The package docstring states" not in page
    assert_oracle(data)
