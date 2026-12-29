# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision I of the well_access report: H8, scenario_rig_days on the shipped YAML (#7860, F5).

The hand values are written out here from the YAML's inventory, rates, durations
and new wells; they are not read back from the module.
"""
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/well_access"
INVENTORY_WELLS = 55 + 165 + 333 + 306  # 859, the four decade rows

# low: 859 wells x 0.10 x 37 days, no new wells, every year.
LOW = INVENTORY_WELLS * 0.10 * 37  # 3178.3
# central 2026: 1990s at 0.20 (55); 2000-2006 at 0.20 (7 x 16.5) and 2007-2009 at
# 0.15 (3 x 16.5); 2010-2016 at 0.15 (7 x 33.3) and 2017-2019 at 0.10 (3 x 33.3);
# 2020-2025 and the 33.3 new wells at 0.10.
CENTRAL_2026 = (55 * 0.20 + 115.5 * 0.20 + 49.5 * 0.15 + 233.1 * 0.15 + 99.9 * 0.10
                + 306 * 0.10 + 33.3 * 0.10) * 55  # 120.41 x 55 = 6622.55
# central 2027: 2007 reaches 20 and 2017 reaches 10, a second 33.3 new wells.
CENTRAL_2027 = (55 * 0.20 + 132.0 * 0.20 + 33.0 * 0.15 + 266.4 * 0.15 + 66.6 * 0.10
                + 306 * 0.10 + 2 * 33.3 * 0.10) * 55  # 126.23 x 55 = 6942.65
# high: every well at 0.20, 74 days, 51 new wells a year.
HIGH_2026 = (INVENTORY_WELLS + 51) * 0.20 * 74  # 13468.0
HIGH_2035 = (INVENTORY_WELLS + 10 * 51) * 0.20 * 74  # 20261.2


def check(rows):
    assert [r["year"] for r in rows["low"]] == list(range(2026, 2036))
    assert all(r["rig_days"] == pytest.approx(LOW, rel=1e-12) for r in rows["low"])
    assert rows["central"][0]["rig_days"] == pytest.approx(CENTRAL_2026, rel=1e-12)
    assert rows["central"][1]["rig_days"] == pytest.approx(CENTRAL_2027, rel=1e-12)
    assert rows["central"][0]["wells_in_service"] == pytest.approx(INVENTORY_WELLS + 33.3, rel=1e-12)
    assert rows["high"][0]["rig_days"] == pytest.approx(HIGH_2026, rel=1e-12)
    assert rows["high"][-1]["rig_days"] == pytest.approx(HIGH_2035, rel=1e-12)
    assert rows["high"][-1]["wells_in_service"] == pytest.approx(INVENTORY_WELLS + 510, rel=1e-12)


def test_hand_values_agree_with_the_committed_yaml_curve_to_its_print_step():
    # 6622.55 and 6942.65 lie on the half-step, so the YAML's one-decimal values
    # are compared within 0.05 rather than by round().
    for hand, committed in ((LOW, 3178.3), (CENTRAL_2026, 6622.6), (CENTRAL_2027, 6942.7),
                            (HIGH_2026, 13468.0), (HIGH_2035, 20261.2)):
        assert abs(hand - committed) <= 0.05 + 1e-9, (hand, committed)


def test_delivered_results_match_h8():
    check(json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["scenario_rig_days"])


def test_fresh_run_matches_h8():
    from dataclasses import asdict

    from digitalmodel.well_access import scenario_rig_days

    check({case: [asdict(r) for r in scenario_rig_days(case=case)] for case in ("low", "central", "high")})


def test_report_binds_the_scenario_yaml_as_revision_i():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    assert ("src/digitalmodel/base_configs/modules/well_access/intervention_demand_scenario.yml"
            in manifest["sources"])
    assert "[H8]" in (REPORT / "index.html").read_text(encoding="utf-8")
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert "I" in [entry["revision"] for entry in changes]


def test_delivered_curve_matches_the_committed_yaml_curve_every_year():
    results = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    committed = results["scenario_committed_rig_days"]
    assert set(committed) == {"low", "central", "high"}
    for case, rows in results["scenario_rig_days"].items():
        assert len(rows) == len(committed[case]) == 10
        for row, value in zip(rows, committed[case], strict=True):
            assert abs(row["rig_days"] - value) <= 0.05 + 1e-9, (case, row["year"])


def test_h8_inventory_basis_and_projection_assumptions():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    basis = page.split('id="s3"')[1].split('id="s4"')[0]
    assert "All inputs are assumed and synthetic" not in basis
    assert "BSEE OGOR-A" in basis and f"{INVENTORY_WELLS} wells" in basis
    assert "about 808" in basis and "unresolved" in basis
    assert "assumes an even distribution" in basis
    assert "rates, durations and new wells" in basis
