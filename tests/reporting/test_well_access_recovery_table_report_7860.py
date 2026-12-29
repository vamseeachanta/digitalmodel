# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision H of the well_access report: H7, field_ooip and recovery_table (#7860, F5).

field_ooip sums three synthetic sands with two more reporting no OIP;
recovery_table renders the revision G comparison. The hand values are written
out here; they are not read back from the module.
"""
import importlib.util
import json
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/well_access"
SCRIPT = ROOT / "scripts/reports/build_well_access_module_report.py"

# 60e6 + 25e6 + 15e6 = 100e6 bbl over 3 reported sands; 2 blank sands make it a lower bound.
HAND_OOIP = {"field_code": "SYN001", "ooip_bbl": 100e6, "reported_sands": 3,
             "unreported_sands": 2, "lower_bound": True}
# Field A: 30e6 bbl = 30.00 MMbbl, 10 wells, 3.00 MMbbl per well, 0.30 MMbbl per
# well-year over 10 years, recovery factor 30e6 / 100e6 = 30.0 %.
HAND_ROW_A = "| A | dry_tree_tlp | Play P | 30.00 | 10 | 3.00 | 0.30 | 30.0% |"
HAND_ROW_C = "| C | subsea_hub_spoke | Play Q | 5.00 | 5 | 1.00 | 0.10 | 10.0% |"
# 9 / 7 = 1.2857, printed to two decimals.
HAND_RATIO_LINE = "Within-play dry/subsea ratio of oil per well: Play P: 1.29"
HAND_CAPTION = ("Table: dry-tree vs subsea recovery comparison, cumulative oil per "
                "well counted as wells, per field.")


def builder():
    spec = importlib.util.spec_from_file_location("well_access_report_h", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def check(ooip, table):
    assert ooip == HAND_OOIP
    lines = table.splitlines()
    assert HAND_ROW_A in lines and HAND_ROW_C in lines
    assert len([line for line in lines if line.startswith("| ") and line.endswith("% |")]) == 4
    assert HAND_CAPTION in lines
    assert HAND_RATIO_LINE in lines
    assert lines.index(HAND_CAPTION) > lines.index(HAND_ROW_A)  # caption below the table
    assert [line for line in lines if line.startswith("- ")] == [
        "- architecture and play are confounded in Play Q: each holds one architecture "
        "only, so its per-well difference against another play mixes architecture with "
        "reservoir quality"]


def test_delivered_results_match_h7():
    results = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    check(results["field_ooip"], results["recovery_table"])


def test_fresh_run_matches_h7():
    from dataclasses import asdict

    from digitalmodel.well_access.models import AccessClass
    from digitalmodel.well_access.recovery_comparison import (
        FieldRecord, compare_recovery, field_ooip, recovery_table,
    )

    b = builder()
    ooip = asdict(field_ooip(**b.FIELD_OOIP))
    fields = [FieldRecord(**{**f, "access_class": AccessClass(f["access_class"])})
              for f in b.RECOVERY_COMPARISON]
    check(ooip, recovery_table(compare_recovery(fields)))


def test_report_binds_field_ooip_and_recovery_table_as_revision_h():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "[H7]" in html
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert "H" in [entry["revision"] for entry in changes]
