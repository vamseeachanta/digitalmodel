# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the subsea architecture report (#7104)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_subsea_architecture_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_subsea_architecture"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
EXACT = {"rel": 1e-12, "abs": 1e-15}


def builder():
    spec = importlib.util.spec_from_file_location("field_development_subsea_architecture_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_oracle(data):
    # Wells (0, 0) and (6, 0) m, host (3, 8) m.
    s = data["star"]
    totals = dict(s["evaluations"])
    assert totals["centre"] == pytest.approx(5.0 + 5.0 + 4.0, **EXACT)  # (3, 4)
    assert totals["west"] == pytest.approx(4.0 + math.sqrt(52.0) + 5.0, **EXACT)  # (0, 4)
    assert totals["at-host"] == pytest.approx(2.0 * math.sqrt(73.0), **EXACT)  # (3, 8)
    assert s["chosen"] == "centre" and s["units"] == "m"
    assert s["objective"] == pytest.approx(14.0, **EXACT)
    assert [leg[2] for leg in s["well_legs"]] == pytest.approx([5.0, 5.0], **EXACT)
    assert s["host_leg"] == ["centre", "host", pytest.approx(4.0, **EXACT)]
    assert data["star_reversed_input"] == s
    km = data["star_km"]
    assert km["chosen"] == "centre" and km["units"] == "km"
    assert km["objective"] == pytest.approx(0.014, **EXACT)
    # Tie: wells (0, 0) and (2, 0), host (1, 10), both candidates at (1, 1).
    t = data["tie"]
    assert dict(t["evaluations"]) == {"option-a": pytest.approx(2 * math.sqrt(2) + 9, **EXACT),
                                      "option-b": pytest.approx(2 * math.sqrt(2) + 9, **EXACT)}
    assert t["chosen"] == "option-a"
    for key, text in data["refusals"].items():
        assert text.startswith("ValueError"), key


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_west_choice_fails_oracle():
    data = builder().calculate()
    data["star"]["chosen"] = "west"
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_dropped_host_leg_fails_oracle():
    data = builder().calculate()
    data["star"]["evaluations"] = [[n, v - (4.0 if n == "centre" else 0.0)] for n, v in data["star"]["evaluations"]]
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
