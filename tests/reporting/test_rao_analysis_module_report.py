# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7863)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_rao_analysis_module_report.py"
REPORT = ROOT / "docs/reports/modules/rao_analysis"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("rao_analysis_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_oracle(data):
    # T = 40 s, deep water: k = (2 pi / 40)^2 / 9.80665 = 2.516049e-3 rad/m; heading 45 deg.
    k = 0.024674011002723394 / 9.80665
    assert k == pytest.approx(2.516049e-3, rel=1e-6)
    expected = {"surge": math.sqrt(0.5), "sway": math.sqrt(0.5), "heave": 1.0,
                "roll": k * math.sqrt(0.5), "pitch": k * math.sqrt(0.5)}
    rows = {r["dof"]: r for r in data["amplitude_results"]}
    assert set(rows) == set(expected)
    for dof, value in expected.items():
        assert rows[dof]["expected"] == pytest.approx(value, rel=1e-12)
        assert rows[dof]["observed"] == pytest.approx(value, rel=1e-12)
    lags = {r["dof"]: r["expected_lag_deg"] for r in data["phase_results"]}
    assert lags == {"surge": 90.0, "sway": 90.0, "heave": 0.0, "roll": 90.0, "pitch": 270.0}
    # the 10 s row (wavelength 156.077 m < 10 x 50 m) is screened out
    for check in ("amplitudes", "phases"):
        assert data[check] == {"verdict": "not_implausible", "compared": 5,
                               "implausible": 0, "long_wave_periods": 1}
    assert data["heave_error"]["verdict"] == "implausible"
    assert data["heave_error_failures"] == ["heave"]
    assert data["conventions_read"] == 12


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["amplitude_results"][3]["expected"] *= 1.001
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


def test_published_floor_for_small_nonzero_sway():
    from tests.hydrodynamics.rao_analysis.test_rao_checks_36 import HEADER, _following_row, _vessel, rc

    vt = _vessel()
    row = _following_row(40, 5)
    row[3] += 0.010  # 11.47% of sin(5 deg), within 0.05 / 4 x 1.
    vt["Draughts"][0]["DisplacementRAOs"]["RAOs"] = [{"RAODirection": 5, HEADER: [row]}]
    result = rc.check_amplitudes(vt, body_length_m=50, tolerance=0.05)
    assert result["verdict"] == "not_implausible"
    assert result["results"][1]["basis"] == "floor"
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "max(0.05 × max(observed, expected), 0.0125 × full-heading amplitude)" in text
