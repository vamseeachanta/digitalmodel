# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the concept ranking report (#7104)."""

import hashlib
import importlib.util
import json
import re
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_concept_selection_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_concept_selection"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("field_development_concept_selection_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def weighted(depth, reservoir, distance, fluid):
    return 0.40 * depth + 0.30 * reservoir + 0.20 * distance + 0.10 * fluid


# 896 m, 100 MMbbl, 50 km, oil, written out independently of the module.
STANDALONE_RES = 60 + 40 * (100 - 50) / (200 - 50)          # 73.333
HAND = {
    "TLP": weighted(100, STANDALONE_RES, 80, 90),            # 87.000
    "FPSO": weighted(100, STANDALONE_RES, 80, 80),           # 86.000
    "Semi": weighted(60 + 40 * (896 - 600) / (1000 - 600), STANDALONE_RES, 80, 85),  # 82.340
    "Subsea_Tieback": weighted(100, 100 - 50 * (100 - 50) / (150 - 50),
                               60 - 55 * (50 - 30) / (60 - 30), 80),                  # 75.167
    "Spar": 0.0,                                              # 896 m < 1200 m limit
}


def assert_oracle(data):
    b, p = data["base"], data["probes"]
    for host, value in HAND.items():
        assert b["scores"][host] == pytest.approx(value, abs=0.005), host
    assert b["order"] == ["TLP", "FPSO", "Semi", "Subsea_Tieback", "Spar"]
    assert b["selected"] == "TLP"
    # Step of 60 to 80 in the standalone distance part at 10 km: 0.20 x 20 = 4 points.
    assert p["distance_10_km"]["scores"]["TLP"] - p["distance_9p99_km"]["scores"]["TLP"] == pytest.approx(4.0)
    assert p["distance_none"]["scores"]["TLP"] == pytest.approx(weighted(100, STANDALONE_RES, 70, 90))
    assert p["distance_none"]["scores"]["Subsea_Tieback"] == 0.0
    # F3 closed by PR #8964: a boolean depth is refused, not read as 1 m.
    assert p["water_depth_true"]["refused"].startswith("ValueError: water_depth")
    assert p["weights_tlp_0p5"]["scores"]["TLP"] == pytest.approx(0.9 * 87 + 0.1 * 50)
    assert p["weights_unknown_key"]["scores"]["FPSO"] == pytest.approx(0.9 * 86)
    # "Subsea Tieback" weights the tieback: 0.9 x 75.167 + 0.1 x 100 = 77.65.
    tieback = p["weights_tieback_space"]
    assert tieback["scores"]["Subsea_Tieback"] == pytest.approx(0.9 * HAND["Subsea_Tieback"] + 10, abs=0.005)
    assert tieback["scores"]["TLP"] == pytest.approx(0.9 * 87)
    assert tieback["order"][:3] == ["TLP", "Subsea_Tieback", "FPSO"]


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_table_2_distinguishes_benchmark_distance_from_direct_ranking():
    from digitalmodel.field_development.benchmarks import load_projects
    from digitalmodel.field_development.concept_selection import (
        concept_selection,
        concept_selection_with_benchmarks,
    )

    projects = load_projects([dict(name="A", water_depth_m=1000, concept_type="TLP")])
    direct = concept_selection(1000, 120, np.inf, "oil")
    assert direct.selected_host.value == "TLP"
    for distance in (np.inf, -np.inf, np.nan, -1):
        with pytest.raises(ValueError, match="distance_to_infra_km"):
            concept_selection_with_benchmarks(1000, 120, distance, "oil", projects)
    for distance in (None, np.uint8(0)):
        result = concept_selection_with_benchmarks(1000, 120, distance, "oil", projects)
        assert result.selected_host.value == "TLP"

    page = (REPORT / "index.html").read_text(encoding="utf-8")
    inputs = dict(re.findall(r"<tr><td><code>(\w+)</code></td><td>([^<]+)</td>", page))
    wrapper = inputs["concept_selection_with_benchmarks"]
    assert "distance_to_infra_km [km, finite nonnegative real or None]" in wrapper
    assert "infinity" not in wrapper
    assert "positive infinity" in inputs["concept_selection"]


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["base"]["scores"]["Semi"] = 82.36  # depth ramp from the 1000 m band edge read as 90
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    # An independent inventory catches omissions even after regenerating the manifest.
    assert set(manifest["artifacts"]) == set(ARTIFACTS) - {"manifest.json"}
    assert set(manifest["sources"]) == {
        "docs/api/_assets/brand.css",
        "docs/api/cfd/turbulent-flat-plate-verification.html",
        "src/digitalmodel/field_development/benchmarks.py",
        "src/digitalmodel/field_development/capex_estimator.py",
        "src/digitalmodel/field_development/concept_selection.py",
        "tests/field_development/test_concept_selection.py",
        SCRIPT.relative_to(ROOT).as_posix(),
        Path(__file__).resolve().relative_to(ROOT).as_posix(),
    }
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text


def test_distance_step_applies_only_to_depth_feasible_hosts():
    probes = builder().calculate()["probes"]
    before = probes["distance_9p99_km"]["scores"]
    after = probes["distance_10_km"]["scores"]
    for host in ("TLP", "FPSO", "Semi"):
        assert after[host] - before[host] == pytest.approx(0.20 * (80 - 60))
    assert before["Spar"] == after["Spar"] == 0
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    finding = page.split("<b>F2, open.</b>")[1].split("</li>")[0]
    assert "TLP, FPSO and Semi each gain 4.00 points" in finding
    assert "Spar stays at 0.00" in finding


def test_input_basis_cites_function_example():
    from digitalmodel.field_development.concept_selection import concept_selection

    assert 'concept_selection(896, 100, 50, "oil")' in concept_selection.__doc__
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    basis = page.split('<h2 id="s3">')[1].split('<h2 id="s4">')[0]
    assert "docstring of the <code>concept_selection</code> function" in basis
