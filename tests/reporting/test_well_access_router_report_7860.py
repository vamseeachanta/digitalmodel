# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision K of the well_access report: H10, router on the shipped example (#7860, F5, F8, F9).

The hand values are written out here from the shipped calibration.yml age bands, durations
and multipliers; they are not read back from the module.
"""
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/well_access"
LWI = 8 * (3 * 0.12 + 7 * 0.18 + 15 * 0.26)  # 44.16 events
WORKOVER = 8 * (5 * 0.015 + 10 * 0.035 + 10 * 0.055)  # 7.8
RECOMPLETION = 8 * (10 * 0.008 + 15 * 0.020)  # 3.04
DOWNTIME = LWI * 8 + WORKOVER * 45 + RECOMPLETION * 60  # 886.68 days
WELL_DAYS = 8 * 25 * 365  # 73 000
DEFERRED = LWI * 0.20 + WORKOVER * 0.40 + RECOMPLETION * 0.55  # 13.624 events


def test_committed_results_match_hand_calculation_h10():
    r = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["router"]
    events = r["events"]
    assert events["light_well_intervention"]["realized"] == pytest.approx(LWI, rel=1e-12)
    assert events["workover"]["realized"] == pytest.approx(WORKOVER, rel=1e-12)
    assert events["recompletion"]["realized"] == pytest.approx(RECOMPLETION, rel=1e-12)
    assert all(e["deferred"] == 0.0 for e in events.values())
    assert r["uptime"]["f_intervention"] == round(DOWNTIME / WELL_DAYS, 6)
    assert r["uptime"]["field_uptime"] == round(0.95 * (1 - DOWNTIME / WELL_DAYS), 4)
    assert r["deltas"]["deferred_backlog_delta_events"] == pytest.approx(DEFERRED, rel=1e-12)
    assert "deferred_loss_per_event_days" in r["f8_refusal_deferred_loss_true"]
    assert "facility_availability" in r["f8_refusal_facility_availability_true"]
    assert "whole year" in r["f9_refusal_fractional_year"]
    assert "first_production_year" in r["f9_refusal_year_true"]


def test_report_names_revision_k_and_the_router():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "[H10]" in text and "Table 8.5" in text and "F5 closed" in text
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    by_revision = {c["revision"]: c["change"] for c in changes}
    assert "H10" in by_revision["K"]
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    assert "src/digitalmodel/well_access/router.py" in manifest["sources"]
    assert "examples/workflows/well-access/calibration.yml" in manifest["sources"]


def test_revision_l_states_what_zero_demand_still_means():
    """Revision L must not claim more than the refusal does (#8898, second read s4 point 1).

    Only an empty calibration (no base rates, no age bands) is refused; uncovered ages and
    intervention types still count as zero demand, so the text must say so.
    """
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    by_revision = {c["revision"]: c["change"] for c in changes}
    revision_l = by_revision["L"]
    assert "always rests on established demand" not in revision_l
    assert "still count as zero demand" in revision_l
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "always rests on established demand" not in text
    assert "revision J, K and L source bytes" in text
