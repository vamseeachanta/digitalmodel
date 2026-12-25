# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#3324)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_structural_fe_module_report.py"
REPORT = ROOT / "docs/reports/modules/structural_fe"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")

# Closed form for the synthetic beam: E 200 GPa, solid 60 x 100 mm, L 2.0 m.
EI = 2.0e11 * 0.06 * 0.10**3 / 12  # 1.0e6 N m^2
C_OVER_I = 0.05 / 5.0e-6


def builder():
    spec = importlib.util.spec_from_file_location("structural_fe_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_oracle(data):
    i = data["inputs"]
    assert (i["E_pa"], i["b_m"], i["h_m"], i["length_m"]) == (2.0e11, 0.06, 0.10, 2.0)
    assert (i["tip_force_n"], i["tip_moment_nm"], i["sigma_y_pa"]) == (1000.0, 500.0, 355e6)
    f, m = data["tip_force"], data["tip_moment"]
    assert f["max_stress"] == pytest.approx(1000.0 * 2.0 * C_OVER_I, rel=1e-9)
    assert f["max_displacement"] == pytest.approx(1000.0 * 8.0 / (3 * EI), rel=1e-9)
    assert f["min_safety_factor"] == pytest.approx(355e6 / 20e6, rel=1e-9)
    assert m["max_stress"] == pytest.approx(500.0 * C_OVER_I, rel=1e-9)
    assert m["max_displacement"] == pytest.approx(500.0 * 4.0 / (2 * EI), rel=1e-9)
    for row in data["stress_mesh"]:
        assert row["max_stress"] == pytest.approx(20e6, rel=1e-9)
        assert row["max_displacement"] == pytest.approx(1000.0 * 8.0 / (3 * EI), rel=1e-9)
    for rows, k_factor in ((data["fixed_free"], 2.0), (data["pinned_pinned"], 1.0)):
        euler = math.pi**2 * EI / (k_factor * 2.0) ** 2
        for row in rows:
            # Stored values carry 10 significant figures.
            assert row["euler_reference_load"] == pytest.approx(euler, rel=1e-9)
            assert row["euler_relative_error"] == pytest.approx(
                abs(row["first_critical_load"] - euler) / euler, rel=1e-6, abs=1e-9)
        # Eight elements bring both columns within 0.01 % of Euler.
        assert rows[-1]["euler_relative_error"] < 1e-4


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["tip_force"]["max_stress"] *= 1.01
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


def test_buckling_rows_ignore_eigen_round_off(monkeypatch):
    """#6946: an aarch64 runner moved the stored Euler error in its 6th figure.

    A relative change of 2e-12 in the eigenvalue (LAPACK round-off) must not
    change the stored rows: the error is derived from the stored loads.
    """
    from digitalmodel.structural.fe import elastic_buckling_workflow

    module = builder()
    reference = module.calculate()
    router = elastic_buckling_workflow.router

    def perturbed(cfg):
        result = router(cfg)
        block = result["elastic_buckling"]
        load = block["first_critical_load"] * (1.0 + 2e-12)
        block["first_critical_load"] = load
        euler = block["euler_reference_load"]
        block["euler_relative_error"] = abs(load - euler) / euler
        return result

    monkeypatch.setattr(elastic_buckling_workflow, "router", perturbed)
    shifted = module.calculate()
    for key in ("fixed_free", "pinned_pinned"):
        assert shifted[key] == reference[key], key
    for rows in (reference["fixed_free"], reference["pinned_pinned"]):
        for row in rows:
            first, euler = row["first_critical_load"], row["euler_reference_load"]
            assert row["euler_relative_error"] == float(f"{abs(first - euler) / euler:.10g}")
