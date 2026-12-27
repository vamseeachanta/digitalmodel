# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7862)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_vessel_db_module_report.py"
REPORT = ROOT / "docs/reports/modules/vessel_db"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("vessel_db_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def assert_axes(row, kxx, kyy, kzz, mass=20000.0):
    close(row["mass_te"], mass)
    for key, k in (("kxx", kxx), ("kyy", kyy), ("kzz", kzz)):
        close(row["gyradii_m"][key], k)
    close(row["inertia_te_m2"]["Ixx"], mass * kxx**2)
    close(row["inertia_te_m2"]["Iyy"], mass * kyy**2)
    close(row["inertia_te_m2"]["Izz"], mass * kzz**2)


def assert_oracle(data):
    i = data["inputs"]
    assert (i["displacement_t"], i["beam_m"], i["lbp_m"], i["loa_m"]) == (20000.0, 32.0, 160.0, 170.0)
    w = data["worked"]
    # kxx = 0.35 x 32, kyy = 0.25 x 160, kzz = 0.26 x 160 (written out by hand).
    assert_axes(w, 11.2, 40.0, 41.6)
    close(w["inertia_te_m2"]["Ixx"], 2_508_800.0)
    close(w["inertia_te_m2"]["Iyy"], 32_000_000.0)
    close(w["inertia_te_m2"]["Izz"], 34_611_200.0)
    assert w["cog_m"] == [-2.0, 0.0, 10.0]
    assert w["provenance"]["Iyy"] == "estimated:kyy=0.25*length_bp"
    assert_axes(data["cited"], 12.0, 42.0, 43.0)
    assert set(data["cited"]["provenance"][n] for n in ("Ixx", "Iyy", "Izz")) == {"cited"}
    assert_axes(data["loa_fallback"], 11.2, 42.5, 44.2)
    assert data["loa_fallback"]["provenance"]["Izz"] == "estimated:kzz=0.26*loa"
    assert "kxx" in data["no_beam_gaps"] and "kxx" in data["no_beam_body_block_refusal"]
    for b, row in zip(i["sweep_beam_m"], data["beam_sweep"], strict=True):
        assert_axes(row, round(0.35 * b, 3), 40.0, 41.6)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["inertia_te_m2"]["Iyy"] *= 1.001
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


def test_report_refuses_four_impossible_tensors():
    data = builder().calculate()
    cases = [data["worked"], data["loa_fallback"], *data["beam_sweep"], data["cited"]]
    assert [bool(s["body_refusal"]) for s in cases] == [True] * 4 + [False] * 4
    assert data["worked_body_block"] is None


def test_length_and_beam_variants_hold_other_inputs():
    data = builder().calculate()
    assert data["loa_fallback"]["cog_m"] == [-2, 0, 10]
    assert data["no_beam_gaps"] == ["kxx"]


def test_report_bounds_quadratic_rounding_error():
    k = 0.35 * 30.01
    error = (10.504 / k)**2 - 1
    ratio = 0.0005 / k
    assert 2 * ratio < error <= 2 * ratio + ratio**2 + 1e-15
    assert "2δ/k + (δ/k)²" in (REPORT / "index.html").read_text(encoding="utf-8")
