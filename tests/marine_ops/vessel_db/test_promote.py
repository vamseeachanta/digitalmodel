"""Tests for raw -> processed promotion."""

from __future__ import annotations

import csv
import json
import shutil

import pytest

from digitalmodel.marine_ops.vessel_db.loader import validate_provenance, vessels_dir
from digitalmodel.marine_ops.vessel_db.promote import promote


@pytest.fixture
def tmp_base(tmp_path):
    """Copy raw/ into an isolated base so promotion side-effects stay in tmp."""
    src = vessels_dir()
    base = tmp_path / "data" / "vessels"
    (base / "raw").mkdir(parents=True)
    for f in (src / "raw").glob("*.json"):
        shutil.copy(f, base / "raw" / f.name)
    return base


def test_promote_writes_all_outputs(tmp_base):
    result = promote(base=tmp_base)
    proc = tmp_base / "processed"
    for fname in ("particulars.csv", "crane_summary.csv", "rao_datasets.csv",
                  "metocean_criteria.csv", "PROVENANCE_REPORT.md"):
        assert (proc / fname).is_file(), f"missing {fname}"
    assert result["particulars"] > 0
    assert result["crane"] > 0
    assert result["rao"] > 0
    assert result["metocean"] > 0


def test_promote_reports_withheld_public_provenance(tmp_base):
    """Private citations must not silently qualify uncited public numeric data."""
    raw = tmp_base / "raw" / "install__crane_deck.json"
    data = json.loads(raw.read_text(encoding="utf-8"))
    data["records"].append({
        "name": "PRIVATE-PROBE",
        "vessel_type": "Monohull crane vessel",
        "fields": {"main_block_swl_t": 1234, "deck_area_m2": "estimated:900 (generic assumption)"},
        "citations": [{"source": "private provenance", "access": "private"}],
    })
    raw.write_text(json.dumps(data), encoding="utf-8")
    result = promote(base=tmp_base)
    violations = validate_provenance(tmp_base)
    assert result["provenance_violations"] == len(violations) == 1
    assert (violations[0].record, violations[0].field_name) == ("PRIVATE-PROBE", "main_block_swl_t")
    report = (tmp_base / "processed" / "PROVENANCE_REPORT.md").read_text(encoding="utf-8")
    assert "PRIVATE-PROBE" in report


def test_withheld_record_marks_uncited_numbers_as_generic(tmp_base):
    """HLV-A has no public source; its numbers are generic assumptions, not cited values."""
    data = json.loads((tmp_base / "raw" / "install__crane_deck.json").read_text(encoding="utf-8"))
    hlv = next(r for r in data["records"] if r["name"] == "HLV-A")
    assert all(c.get("access") == "private" for c in hlv["citations"])
    assert hlv["fields"]["main_block_swl_t"].startswith("estimated:4000 (generic assumption")
    assert validate_provenance(tmp_base) == []


def test_estimated_gyradii_carry_basis(tmp_base):
    promote(base=tmp_base)
    rows = list(csv.DictReader(open(tmp_base / "processed" / "particulars.csv")))
    estimated = [r for r in rows if r["kxx_basis"].startswith("estimated:")]
    assert estimated, "expected some estimated gyradii"
    for r in estimated:
        # An estimated gyradius must have both a numeric value and a relation.
        assert r["kxx"], f"{r['name']}: estimated basis but empty value"
        assert "*beam" in r["kxx_basis"]


def test_no_bare_gyradius_without_basis(tmp_base):
    """Every kxx value present must be either cited or estimated (never bare)."""
    promote(base=tmp_base)
    rows = list(csv.DictReader(open(tmp_base / "processed" / "particulars.csv")))
    for r in rows:
        if r["kxx"]:
            assert r["kxx_basis"] in ("cited",) or r["kxx_basis"].startswith("estimated:")
