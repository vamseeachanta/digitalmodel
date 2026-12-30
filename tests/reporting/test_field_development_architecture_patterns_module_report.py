# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-count oracle and delivery-integrity checks for the architecture patterns report (#7104)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_architecture_patterns_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_architecture_patterns"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
EMPTY = {"count": 0, "min": None, "max": None, "mean": None}  # F2 fixed in revision B (#7104)


def builder():
    spec = importlib.util.spec_from_file_location("field_development_architecture_patterns_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def described(*values):
    return {"count": len(values), "min": min(values), "max": max(values), "mean": sum(values) / len(values)}


def assert_oracle(data):
    # P1 FPSO 1200 m, P2 fpso 1300 m, P3 Subsea tieback 500 m, P4 Semi 300 m (records in the builder).
    assert data["layout_distribution"] == {"FPSO": {"cluster": 2}, "Subsea Tieback": {"daisy chain": 1},
                                           "Semi": {"cluster": 1}}
    tb = data["tieback"]
    assert tb["by_depth_band"] == {"800-1500m": described(20.0, 30.0), "300-800m": described(10.0)}
    assert tb["by_fluid_type"] == {"oil": described(20.0, 30.0), "gas": described(10.0)}
    assert tb["by_region"] == {"Region A": described(20.0, 30.0), "Region B": described(10.0)}
    assert data["equipment"] == {
        "FPSO": {"trees_per_project": described(4, 6), "manifolds_per_project": described(1, 2)},
        "Semi": {"trees_per_project": EMPTY, "manifolds_per_project": described(3)},
        "Subsea Tieback": {"trees_per_project": described(2), "manifolds_per_project": EMPTY},
    }
    assert data["flowline"] == {
        "300-800m": {"diameter": described(8.0, 14.0), "materials": {"carbon steel": 2}},
        "800-1500m": {"diameter": described(10.0, 12.0), "materials": {"CRA": 1, "carbon steel": 1}},
    }
    assert list(data["flowline"]) == ["300-800m", "800-1500m"]
    assert data["concept_probability_matrix"]["800-1500m"] == {"FPSO": 1.0}


def test_committed_results_match_hand_count():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_count():
    assert_oracle(builder().calculate())


def test_split_concept_spellings_fail_oracle():
    data = builder().calculate()
    data["layout_distribution"] = {"FPSO": {"cluster": 1}, "fpso": {"cluster": 1},
                                   "Subsea Tieback": {"daisy chain": 1}, "Semi": {"cluster": 1}}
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
