# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the depth workability report (#7104)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_depth_workability_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_depth_workability"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
# Screening depth bands written out from concept_selection.py (metres, generic GoM, not sourced).
HARD = {"TLP": (300.0, 1800.0), "Spar": (1200.0, 3000.0), "Dry_Tree_Unit": (900.0, 2600.0)}
OPTIMAL = {"TLP": (500.0, 1600.0), "Spar": (1500.0, 2500.0), "Dry_Tree_Unit": (1100.0, 2400.0)}
# Screening CAPEX at 100,000 bopd and 1500 m, and the schedule multipliers (concept_params.yml).
HOST_CAPEX = {"TLP": (2.0, 4.0, 6.0), "Spar": (3.0, 5.0, 7.0)}
SCHEDULE_MULT = {"TLP": 1.00, "Spar": 1.05}


def builder():
    spec = importlib.util.spec_from_file_location("field_development_depth_workability_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand_status(host, depth):
    lo, hi = HARD[host]
    if not lo <= depth <= hi:
        return "outside"
    olo, ohi = OPTIMAL[host]
    return "optimal" if olo <= depth <= ohi else "marginal"


def assert_oracle(data):
    depths = data["inputs"]["map_depths_m"]
    hosts = data["inputs"]["hosts"]
    assert hosts == ["TLP", "Spar", "Dry_Tree_Unit"]
    assert len(data["map"]) == len(hosts) * len(depths)
    for row in data["map"]:
        assert row["status"] == hand_status(row["host_type"], row["water_depth_m"]), row
        assert row["water_depth_ft"] == pytest.approx(row["water_depth_m"] / 0.3048, rel=1e-15)
    # No host optimal at 250 and 400 m (TLP from 500 m) or at 2800 m (Spar to 2500 m).
    assert data["uncovered_optimal_m"] == [250.0, 400.0, 2800.0]
    # Inside a hard band: only 250 m is uncovered (TLP from 300 m).
    assert data["uncovered_inside_m"] == [250.0]
    # 3000 additions of 0.1 m give 299.9999999999997, within rel 1e-9 of the TLP 300 m edge.
    assert data["edge_case"]["depth_m"] == pytest.approx(300.0, rel=1e-12)
    assert data["edge_case"]["depth_m"] != 300.0
    assert data["edge_case"]["status"] == "marginal"
    for e in data["envelope"]:
        host, depth = e["host_type"], e["water_depth_m"]
        assert e["status"] == hand_status(host, depth)
        if e["status"] == "outside":
            assert e["capex_usd_bn"] is None and e["schedule_weeks"] is None
            continue
        factor = 1 + 0.00015 * max(0.0, depth - 1500)
        assert e["capex_usd_bn"] == pytest.approx([round(v * factor, 3) for v in HOST_CAPEX[host]], abs=1e-12)
        assert e["schedule_weeks"] == round(260.0 * SCHEDULE_MULT[host] + 10 * 9.0, 1)
    # Numbers written out. TLP at 1700 m: 1 + 0.00015 x 200 = 1.03 on (2, 4, 6).
    tlp_1700 = next(e for e in data["envelope"] if e["host_type"] == "TLP" and e["water_depth_m"] == 1700.0)
    assert tlp_1700["capex_usd_bn"] == [2.06, 4.12, 6.18] and tlp_1700["schedule_weeks"] == 350.0
    # Spar at 1700 m: 260 x 1.05 + 10 x 9 = 363.0 weeks.
    spar_1700 = next(e for e in data["envelope"] if e["host_type"] == "Spar" and e["water_depth_m"] == 1700.0)
    assert spar_1700["capex_usd_bn"] == [3.09, 5.15, 7.21] and spar_1700["schedule_weeks"] == 363.0
    assert data["table_markdown"].splitlines()[0] == "| Host | 1,000 m (3,281 ft) | 1,700 m (5,577 ft) |"
    assert data["table_markdown"].splitlines()[3] == "| Spar | outside | optimal |"


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_report_distinguishes_tieback_capacity_scaling():
    from digitalmodel.field_development.depth_workability import depth_cost_schedule_envelope

    # capex_estimator.py at 15 km interpolates (0.35 + 0.85) / 2 = USD 0.600 bn.
    rows = depth_cost_schedule_envelope([1000, 2000], 80_000, 6, ["Subsea_Tieback"], 15)
    assert [r.capex_usd_bn[1] for r in rows] == [round(0.600 * 0.8**0.4, 3)] * 2
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    method = page.split('id="s4"')[1].split('id="s5"')[0]
    assert "Floating hosts" in method and "(Q / 100,000)<sup>0.6</sup>" in method
    assert "Subsea tiebacks" in method and "(Q / 100,000)<sup>0.4</sup>" in method
    assert "distance" in method and "no depth multiplier" in method


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["map"][1]["status"] = "optimal"  # TLP at 400 m is marginal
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
