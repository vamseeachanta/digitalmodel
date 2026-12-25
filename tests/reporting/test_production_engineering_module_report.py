# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7109)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_production_engineering_module_report.py"
REPORT = ROOT / "docs/reports/modules/production_engineering"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("production_engineering_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-12):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-12)


@pytest.fixture(scope="module")
def results():
    return json.loads((REPORT / "results.json").read_text(encoding="utf-8"))


def composite_hand(pwf, pr=3000.0, pb=2000.0, pi=1.0):
    q_b = pi * (pr - pb)
    if pwf >= pb:
        return max(0.0, pi * (pr - pwf))
    s = pwf / pb
    return q_b + pi * pb / 1.8 * (1.0 - 0.2 * s - 0.8 * s * s)


def test_worked_example_matches_hand_arithmetic(results):
    w = results["worked"]
    assert w["linear_q_bopd"] == 2000.0
    assert w["composite_q_at_pb_bopd"] == 1000.0
    close(w["composite_q_bopd"], 1000.0 + 2000.0 / 1.8 * 0.7)
    close(w["composite_aof_bopd"], 1000.0 + 2000.0 / 1.8)
    s = (-0.2 + math.sqrt(0.04 + 4 * 0.8 * 0.55)) / 1.6
    assert w["composite_pwf_at_rate_psi"] == pytest.approx(2000.0 * s, abs=0.1)
    close(w["fetkovich_q_bopd"], 1e-3 * 8.0e6 ** 0.8)
    close(w["fetkovich_pwf_round_trip_psi"], 1000.0, rel=1e-9)
    close(w["vogel_qmax_bopd"], 800.0 / (0.4 * 1.48))
    close(w["vogel_q_bopd"], 800.0 / 0.592 * 0.868)
    r = (-0.2 + math.sqrt(0.04 + 4 * 0.8 * 0.26)) / 1.6
    close(w["vogel_pwf_at_rate_psi"], 2000.0 * r)


def test_sweep_rows_follow_the_closed_forms(results):
    for row in results["sweep"]:
        p = row["pwf_psi"]
        close(row["linear_bopd"], max(0.0, 3000.0 - p))
        close(row["composite_bopd"], composite_hand(p))
        close(row["fetkovich_bopd"], 1e-3 * max(0.0, 9.0e6 - p * p) ** 0.8)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_digests_bind_sources_and_artifacts():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name


def test_report_has_ten_sections_and_change_panel():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for n in range(1, 11):
        assert f'id="s{n}"' in page
    assert 'id="changes-panel"' in page
    assert "Revision history" in page
