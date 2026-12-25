# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7120).

Revision A covers screen.py; revision B adds pitting.py.
"""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_hull_wastage_screen_module_report.py"
REPORT = ROOT / "docs/reports/modules/hull_wastage_screen"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("hull_wastage_screen_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def status(lower, renewal, boundary):
    """Hand rule of the report section 4 (equality passes)."""
    return "RENEW" if lower < renewal else "MONITOR" if lower < boundary else "ACCEPT"


def assert_oracle(data):
    w = data["worked"]
    csr, z7 = w["csr_element"], w["z7_element"]
    # CSR: renewal 12 - 3 - 1 = 8 mm, boundary 8.5 mm, lower bound 9.0 - 0.2 = 8.8 mm.
    close(csr["renewal_mm"], 8.0)
    close(csr["monitor_boundary_mm"], 8.5)
    close(csr["lower_bound_mm"], 8.8)
    close(csr["allowable_margin_mm"], 4.0)
    close(csr["renewal_margin_mm"], 0.8)
    assert csr["status"] == "ACCEPT"
    # UR Z7: boundary 10 - 0.75 x 3 = 7.75 mm, lower bound 7.6 - 0.1 = 7.5 mm.
    close(z7["renewal_mm"], 7.0)
    close(z7["monitor_boundary_mm"], 7.75)
    close(z7["lower_bound_mm"], 7.5)
    close(z7["renewal_margin_mm"], 0.5)
    assert z7["status"] == "MONITOR"
    # Missing global, buckling and pitting checks block an overall pass.
    assert w["missing_checks"] == {"global": "NOT_EVALUATED", "buckling": "NOT_EVALUATED",
                                   "pitting": "NOT_EVALUATED"}
    assert w["csr_decision"]["status"] == w["z7_decision"]["status"] == "NOT_EVALUATED"
    assert w["csr_decision"]["decision"]["verdict"] == "ESCALATE"
    for point in data["sweep"]:
        m = point["measured_mm"]
        assert point["csr_status"] == status(m - 0.2, 8.0, 8.5), m
        assert point["z7_status"] == status(m - 0.1, 7.0, 7.75), m


def assert_pitting_oracle(data):
    """Revision B: pitting.py worked by hand on a 4 x 5 grid of 20 equal cells.

    Representative 10.000 mm and pit threshold 0.9 give a 9.000 mm cutoff;
    a cell is a pit below the cutoff, and 4-connected pit cells are one pit.
    CSR renewal 8.000 mm, boundary 8.500 mm, uncertainty 0.200 mm.
    """
    p = data["pitting"]
    expected = {
        # case: (pit count, pitted cells, intensity %, class, minimum mm, lower bound mm, status)
        "scattered": (1, 1, 5.0, "SCATTERED", 8.9, 8.7, "ACCEPT"),
        "adjacent_at_limit": (1, 2, 10.0, "AT_OR_ABOVE_LIMIT", 8.9, 8.7, "NOT_EVALUATED"),
        "diagonal_at_limit": (2, 2, 10.0, "AT_OR_ABOVE_LIMIT", 8.9, 8.7, "NOT_EVALUATED"),
        "deep_pit": (1, 1, 5.0, "SCATTERED", 7.9, 7.7, "RENEW"),
    }
    assert set(p["cases"]) == set(expected)
    for name, (count, cells, percent, label, minimum, lower, state) in expected.items():
        f = p["cases"][name]
        assert (f["pit_count"], f["pitted_cells"], f["total_cells"]) == (count, cells, 20), name
        close(f["threshold_mm"], 9.0)
        close(f["intensity_percent"], percent)
        close(f["minimum_mm"], minimum)
        close(f["lower_bound_mm"], lower)
        assert (f["intensity_class"], f["status"]) == (label, state), name
    # A grid missing for a measured element blocks a pitting pass.
    assert p["missing_grid"] == {"status": "NOT_EVALUATED", "missing_grids": ["q"]}
    # A 14.000 mm reading on a 12.000 mm plate: buckling refuses it, the
    # local and pitting screens accept it (report finding F1).
    assert p["over_nominal"] == {"local": "ACCEPT", "buckling": "NOT_EVALUATED",
                                 "pitting": "ACCEPT"}


def test_committed_results_match_hand_calculation():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_oracle(data)
    assert_pitting_oracle(data)


def test_api_replay_matches_hand_calculation():
    data = builder().calculate()
    assert_oracle(data)
    assert_pitting_oracle(data)


def test_wrong_pitting_value_fails_oracle():
    data = builder().calculate()
    data["pitting"]["cases"]["scattered"]["intensity_percent"] += 0.001
    with pytest.raises(AssertionError):
        assert_pitting_oracle(data)


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["csr_element"]["renewal_mm"] += 0.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_sweep_crosses_every_status():
    sweep = builder().calculate()["sweep"]
    for key in ("csr_status", "z7_status"):
        assert {p[key] for p in sweep} == {"RENEW", "MONITOR", "ACCEPT"}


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


def test_report_does_not_claim_pitting_refuses_above_nominal():
    """Revision A said pitting returned NOT_EVALUATED above nominal; it returns ACCEPT."""
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "the buckling and pitting checks return NOT_EVALUATED" not in text
