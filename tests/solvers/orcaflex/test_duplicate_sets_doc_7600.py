"""DUPLICATE_SETS.md Table 2 states the counts of the tracked tree (#7600)."""

import json
import re
import subprocess
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[3]
DOC = ROOT / "docs/domains/orcaflex/library/DUPLICATE_SETS.md"
SCRIPT = ROOT / "docs/domains/orcaflex/library/duplicate_inventory.py"
FAMILIES = {
    "Buoy": "buoy",
    "Tier-two": "tier2_fast",
    "Examples/model library": "examples_and_model_library",
    "Other": "other",
}


def _table_two():
    section = DOC.read_text(encoding="utf-8").split("## Current inventory", 1)[1]
    section = section.split("Table 2:", 1)[0]
    rows = {}
    for line in section.splitlines():
        cells = [c.strip() for c in line.strip().strip("|").split("|")]
        if len(cells) == 4 and re.fullmatch(r"[\d,]+", cells[1]):
            rows[cells[0]] = tuple(int(c.replace(",", "")) for c in cells[1:])
    return section, rows


def test_table_two_rows_are_consistent():
    _, rows = _table_two()
    assert set(rows) == set(FAMILIES) | {"Total"}
    for sets, files, redundant in rows.values():
        assert redundant == files - sets
    totals = [sum(rows[f][i] for f in FAMILIES) for i in range(3)]
    assert tuple(totals) == rows["Total"]


@pytest.mark.slow
def test_table_two_matches_a_scan_of_the_tracked_tree(tmp_path):
    subprocess.run([sys.executable, str(SCRIPT), "--output-dir", str(tmp_path)],
                   cwd=ROOT, check=True, capture_output=True)
    counts = json.loads((tmp_path / "duplicate_counts.json").read_text(encoding="utf-8"))
    section, rows = _table_two()
    for label, key in FAMILIES.items():
        family = counts["families"][key]
        assert rows[label] == (family["sets"], family["files"], family["redundant"]), label
    assert rows["Total"] == (counts["sets"], counts["files"], counts["redundant"])
    assert f"selects {counts['scanned']:,} candidate YAML files" in " ".join(section.split())
