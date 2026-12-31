# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision J of the well_access report: H9, wed_calibration on the shipped snapshot (#7860, F5, F6, F7).

The hand values are written out here from the snapshot's well count, rate, duration,
fleet count and utilisation; they are not read back from the module.
"""
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/well_access"
GOM_RESIDENT = 2 * 365 * 0.7  # 511.0 rig-days per year
GLOBAL = 471 * 365 * 0.7  # 120340.5
DEMAND_500_3000 = 114 * 0.15 * 48  # 820.8 rig-days per year


def test_committed_results_match_hand_calculation_h9():
    w = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["wed_calibration"]
    assert w["gom_resident_days_per_year"] == pytest.approx(GOM_RESIDENT, rel=1e-12)
    assert w["global_days_per_year"] == pytest.approx(GLOBAL, rel=1e-12)
    assert w["pool_days_per_year"] == pytest.approx(GOM_RESIDENT, rel=1e-12)
    band = w["band_500_3000"]
    assert band["demand_rig_days_per_yr"] == pytest.approx(DEMAND_500_3000, rel=1e-12)
    assert band["gap_vs_gom_resident"] == pytest.approx(DEMAND_500_3000 - GOM_RESIDENT, rel=1e-12)
    m = w["m_access"]
    assert m["band_500_3000"]["utilization_ratio"] == pytest.approx(DEMAND_500_3000 / GOM_RESIDENT, abs=5e-4)
    assert m["band_500_3000"]["m_access"] == round(1 / 1.606, 4)  # 0.6227
    assert m["band_5000_10000"]["m_access"] == round(1 / 4.359, 4)  # 0.2294
    assert (m["band_gt_10000"]["utilization_ratio"], m["band_gt_10000"]["m_access"]) == (None, 1.0)
    assert "supply_scope" in w["f6_refusal_misspelt_scope"]
    assert "NaN" in w["f7_refusal_nan_ratio"]


def test_report_names_revision_j_and_the_snapshot():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "[H9]" in text and "Table 8.4" in text
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert [c["revision"] for c in changes].count("J") == 1
    by_revision = {c["revision"]: c["change"] for c in changes}
    assert "H9" in by_revision["J"]
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    assert "src/digitalmodel/well_access/wed_calibration.py" in manifest["sources"]
