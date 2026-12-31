# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7988)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_rov_module_report.py"
REPORT = ROOT / "docs/reports/modules/rov"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("rov_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def assert_oracle(data):
    i = data["inputs"]
    assert (i["hs_m"], i["hs_limit_m"], i["alpha"]) == (1.8, 2.5, 0.8)
    ss = data["seastate"]
    close(ss["hs_oplim"], 2.0)
    close(ss["utilisation"], 0.9)
    close(ss["margin"], 0.2)
    assert ss["operable"] is True
    sc = data["scatter"]
    close(sc["operability_pct"], 80.0)
    assert (sc["n_operable"], sc["n_total"]) == (4, 6)
    # Hand: cells within alpha x 2.5 m; weights 0.10, 0.25, 0.25, 0.20, 0.12, 0.08.
    for alpha, row, pct, n in zip(i["sweep_alpha"], data["alpha_sweep"],
                                  (60.0, 60.0, 80.0, 80.0, 92.0), (3, 3, 4, 4, 5), strict=True):
        close(row["hs_oplim"], alpha * 2.5)
        close(row["operability_pct"], pct)
        assert row["n_operable"] == n
    assert math.hypot(1.2, 0.9) == pytest.approx(1.5, rel=1e-15)
    assert data["interface"] == {"compatible": True, "reasons": []}
    assert data["interface_narrow"] == {"compatible": False, "reasons": ["envelope"]}
    assert data["interface_short_reach"] == {"compatible": False, "reasons": ["reach"]}
    assert data["tools_found"] == ["T-B"]
    p = data["plan"]
    assert [(s["task_id"], s["start_hours"], s["end_hours"]) for s in p["schedule"]] == [
        ("survey", 3.0, 9.0), ("valve", 12.0, 18.0), ("hot-stab", 18.0, 21.0)]
    assert p["complete"] is True and p["unscheduled"] == []
    close(p["campaign_duration_hours"], 21.0)
    close(p["waiting_on_weather_fraction"], 2.0 / 7.0)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_scatter_figure_shows_only_sampled_points():
    from digitalmodel.subsea.rov import scatter_operability

    report = builder()
    data = report.calculate()
    inputs = data["inputs"]
    # At 1.875 and 2.375 m only the first three and four cells qualify.
    for alpha, expected in [(0.75, 60.0), (0.95, 80.0)]:
        result = scatter_operability(inputs["scatter"], inputs["hs_limit_m"], alpha)
        close(result.operability_pct, expected)
    figure = report.render(data).split('aria-label="Scatter operability against alpha"')[1].split("</svg>")[0]
    assert figure.count("<circle ") == 5
    assert "<polyline" not in figure


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["scatter"]["operability_pct"] *= 1.001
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
