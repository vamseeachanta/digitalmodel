# ABOUTME: Pins the API Std 653 edition label (#6191): the current edition is the 5th (November 2014)
# ABOUTME: with addenda; no sixth edition exists, so no label in code or catalog may name one.
"""API Std 653 edition label guards (issue #6191).

PHMSA proposed rule, 91 FR 32921, section III.A (2 June 2026), lists the
November 2014 fifth edition and Addendum 4 (July 2025). This checks publication
metadata only. Annex B acceptance criteria remain unverified.
"""

from __future__ import annotations

import json
from pathlib import Path
import re

import yaml

from digitalmodel.asset_integrity import offering_catalog as oc
from digitalmodel.asset_integrity import tank_settlement, tank_settlement_workflow as tsw

NO_SIXTH = re.compile(r"\b(sixth|6th)\b", re.I)


def test_criteria_gap_names_fifth_edition_2014_not_a_sixth():
    assert not NO_SIXTH.search(tsw.CRITERIA_GAP)
    assert tsw.CRITERIA_GAP.startswith("API 653, 5th edition (November 2014)")
    assert "Addendum 4 (2025)" in tsw.CRITERIA_GAP


def test_module_docstrings_name_no_sixth_edition():
    assert "5th edition, 2014, with Addendum 4, 2025" in tsw.__doc__
    for module in (tsw, tank_settlement):
        assert not NO_SIXTH.search(module.__doc__ or ""), module.__name__


def test_offering_catalog_api653_edition_is_fifth_2014():
    codes = yaml.safe_load(oc.FFS_CATALOG.read_text(encoding="utf-8"))["codes"]
    held = codes["api-653"]["edition_held"]
    assert not NO_SIXTH.search(held)
    assert "5th ed 2014 with Addendum 4 (2025)" in held


def test_report_notes_carry_the_corrected_label(tmp_path):
    root = Path(__file__).resolve().parents[2]
    example = root / "examples/workflows/api653-tank-settlement-screen/input.yml"
    tsw.run_workflow(yaml.safe_load(example.read_text(encoding="utf-8")), tmp_path)

    summary = json.loads((tmp_path / "settlement-summary.json").read_text(encoding="utf-8"))
    assert tsw.CRITERIA_GAP in summary["limitations"]
    assert tsw.CRITERIA_GAP in (tmp_path / "settlement-report.html").read_text(encoding="utf-8")
