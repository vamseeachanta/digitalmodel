# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision F of the well_access report: H5, demand_projection.project_rig_days (#7860, F5).

A synthetic 10-well 2020 cohort plus 2 new wells a year is projected for 2023
to 2026 on a two-band rate curve. The hand values are written out here from the
cohort-age rule; they are not read back from the module.
"""
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/well_access"
SCRIPT = ROOT / "scripts/reports/build_well_access_module_report.py"

# year: (wells in service, interventions, rig-days at 20 days per intervention)
# 2023: ages 3 (10 wells) and 0 (2): 10 x 0.1 + 2 x 0.1 = 1.2
# 2024: ages 4, 1, 0: 1.0 + 0.2 + 0.2 = 1.4
# 2025: the 2020 cohort reaches age 5 (rate 0.2): 2.0 + 3 x 2 x 0.1 = 2.6
# 2026: 2.0 + 4 x 2 x 0.1 = 2.8
HAND_H5 = {2023: (12.0, 1.2, 24.0), 2024: (14.0, 1.4, 28.0),
           2025: (16.0, 2.6, 52.0), 2026: (18.0, 2.8, 56.0)}


def builder():
    spec = importlib.util.spec_from_file_location("well_access_report_f", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def check(rows):
    assert [r["year"] for r in rows] == sorted(HAND_H5)
    for r in rows:
        wells, events, days = HAND_H5[r["year"]]
        assert r["wells_in_service"] == pytest.approx(wells, rel=1e-12)
        assert r["interventions"] == pytest.approx(events, rel=1e-12)
        assert r["rig_days"] == pytest.approx(days, rel=1e-12)
        assert r["basis"] == "scenario"


def test_delivered_results_match_h5():
    results = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    check(results["demand_projection"])


def test_fresh_run_matches_h5():
    from dataclasses import asdict

    from digitalmodel.well_access.demand_projection import project_rig_days
    from digitalmodel.well_access.models import AgeBandRate

    p = builder().DEMAND_PROJECTION
    rows = project_rig_days(
        {int(k): v for k, v in p["cohorts"].items()}, [AgeBandRate(**b) for b in p["age_curve"]],
        p["duration_days"], p["start_year"], p["end_year"], p["new_wells_per_year"])
    check([asdict(r) for r in rows])


def test_report_binds_demand_projection_as_revision_f():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    assert "src/digitalmodel/well_access/demand_projection.py" in manifest["sources"]
    assert "[H5]" in (REPORT / "index.html").read_text(encoding="utf-8")
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert "F" in [entry["revision"] for entry in changes]
