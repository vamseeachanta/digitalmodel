# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revisions I and M of the well_access report: H8, scenario_rig_days on the shipped YAML (#7860, F5).

Revision I checked the four decade rows (859 wells). Revision M checks the 36
yearly rows (870 wells) that #7331 put in the YAML. The hand values are written
out here from the YAML's inventory, rates, durations and new wells; they are not
read back from the module.
"""
import json
import subprocess
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/well_access"
# Yearly rows by first-production year, summed by hand from the YAML.
WELLS_TO_2006 = 37 + 89  # 1990-1999 and 2000-2006: 126
WELLS_2007_2016 = 266
WELLS_2017_2025 = 478
INVENTORY_WELLS = WELLS_TO_2006 + WELLS_2007_2016 + WELLS_2017_2025  # 870
CENTRAL_NEW = 34.7  # 347 / 10, the 2010-2019 mean
HIGH_NEW = 55  # 330 / 6, the 2020-2025 mean

# low: 870 wells x 0.10 x 37 days, no new wells, every year.
LOW = INVENTORY_WELLS * 0.10 * 37  # 3219.0
# central 2026: to 2006 (age >= 20) at 0.20, 2007-2016 (10-19) at 0.15,
# 2017-2025 (1-9) and the 34.7 new wells at 0.10.
CENTRAL_2026 = (126 * 0.20 + 266 * 0.15 + (478 + 34.7) * 0.10) * 55  # 116.37 x 55 = 6400.35
# central 2027: 2007 (18) reaches 20 and 2017 (39) reaches 10, a second 34.7 new wells.
CENTRAL_2027 = (144 * 0.20 + 287 * 0.15 + (439 + 2 * 34.7) * 0.10) * 55  # 122.69 x 55 = 6747.95
# high: every well at 0.20, 74 days, 55 new wells a year.
HIGH_2026 = (INVENTORY_WELLS + HIGH_NEW) * 0.20 * 74  # 13690.0
HIGH_2035 = (INVENTORY_WELLS + 10 * HIGH_NEW) * 0.20 * 74  # 21016.0


def check(rows):
    assert [r["year"] for r in rows["low"]] == list(range(2026, 2036))
    assert all(r["rig_days"] == pytest.approx(LOW, rel=1e-12) for r in rows["low"])
    assert rows["central"][0]["rig_days"] == pytest.approx(CENTRAL_2026, rel=1e-12)
    assert rows["central"][1]["rig_days"] == pytest.approx(CENTRAL_2027, rel=1e-12)
    assert rows["central"][0]["wells_in_service"] == pytest.approx(INVENTORY_WELLS + CENTRAL_NEW, rel=1e-12)
    assert rows["high"][0]["rig_days"] == pytest.approx(HIGH_2026, rel=1e-12)
    assert rows["high"][-1]["rig_days"] == pytest.approx(HIGH_2035, rel=1e-12)
    assert rows["high"][-1]["wells_in_service"] == pytest.approx(INVENTORY_WELLS + 10 * HIGH_NEW, rel=1e-12)


def test_hand_inventory_matches_the_yaml_rows():
    from digitalmodel.well_access import load_demand_scenario

    rows = load_demand_scenario()["inventory"]
    by_year = {r["first_year"]: r["wells"] for r in rows}
    assert len(rows) == 36 and all(r["first_year"] == r["last_year"] for r in rows)
    assert sum(w for y, w in by_year.items() if y <= 2006) == WELLS_TO_2006
    assert sum(w for y, w in by_year.items() if 2007 <= y <= 2016) == WELLS_2007_2016
    assert sum(w for y, w in by_year.items() if y >= 2017) == WELLS_2017_2025
    assert by_year[2007] == 18 and by_year[2017] == 39


def test_hand_values_agree_with_the_committed_yaml_curve_to_its_print_step():
    # 6400.35 and 6747.95 lie on the half-step, so the YAML's one-decimal values
    # are compared within 0.05 rather than by round().
    for hand, committed in ((LOW, 3219.0), (CENTRAL_2026, 6400.4), (CENTRAL_2027, 6748.0),
                            (HIGH_2026, 13690.0), (HIGH_2035, 21016.0)):
        assert abs(hand - committed) <= 0.05 + 1e-9, (hand, committed)


def test_delivered_results_match_h8():
    check(json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["scenario_rig_days"])


def test_fresh_run_matches_h8():
    from dataclasses import asdict

    from digitalmodel.well_access import scenario_rig_days

    check({case: [asdict(r) for r in scenario_rig_days(case=case)] for case in ("low", "central", "high")})


def test_report_binds_the_scenario_yaml_as_revisions_i_and_m():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    assert ("src/digitalmodel/base_configs/modules/well_access/intervention_demand_scenario.yml"
            in manifest["sources"])
    assert "[H8]" in (REPORT / "index.html").read_text(encoding="utf-8")
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    by_revision = {entry["revision"]: entry["change"] for entry in changes}
    assert len(by_revision) == len(changes)
    assert "H8" in by_revision["I"]
    assert "H8" in by_revision["M"] and "870 wells" in by_revision["M"]


def test_delivered_curve_matches_the_committed_yaml_curve_every_year():
    results = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    committed = results["scenario_committed_rig_days"]
    assert set(committed) == {"low", "central", "high"}
    for case, rows in results["scenario_rig_days"].items():
        assert len(rows) == len(committed[case]) == 10
        for row, value in zip(rows, committed[case], strict=True):
            assert abs(row["rig_days"] - value) <= 0.05 + 1e-9, (case, row["year"])


def test_rendered_h8_states_the_yearly_inventory_values():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    h8 = page.split("[H8]", 1)[1].split("[H9]", 1)[0]
    assert "(revision M)" in h8
    for text in ("870 × 0.10 × 37 = 3219.0", "116.37 × 55 = 6400.35", "122.69 interventions and 6747.95",
                 "(870 + 55) × 0.20 × 74 = 13 690.0", "(870 + 550) × 0.20 × 74 = 21 016.0"):
        assert text in h8, text
    assert "859 × 0.10 × 37" not in h8


def test_readme_passes_the_engineering_register_check():
    # Quality Gates runs this check on changed deliverables; "Revision I" read as first person.
    checker = ROOT / "scripts/enforcement/check-engineering-register.py"
    run = subprocess.run([sys.executable, str(checker), str(REPORT / "README.md")],
                         capture_output=True, text=True, cwd=ROOT)
    assert run.returncode == 0, run.stdout + run.stderr
