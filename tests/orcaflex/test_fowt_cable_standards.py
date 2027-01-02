# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Regress publisher metadata and the scope of wind-farm cable citations.

Metadata oracles are the public DNV product pages (URLs below), read
2026-11-05 and re-checked 2026-12-19 through dnv.com search results:
https://www.dnv.com/energy/standards-guidelines/dnv-rp-0360-subsea-power-cables-in-shallow-water/
https://www.dnv.com/energy/standards-guidelines/dnv-st-0359-subsea-power-cables-for-wind-power-plants/
No MBR value, factor or clause is established by those pages.
"""

import hashlib
import json
from pathlib import Path

import pytest

from digitalmodel.orcaflex import mooring_design
from digitalmodel.orcaflex.mooring_design_fowt import (
    DynamicCableConfig,
    check_watch_circle_vs_cable,
)

ROOT = Path(__file__).resolve().parents[2]


def test_dynamic_wind_cable_cites_wind_power_standard_scope(tmp_path):
    """A wind-cable scope reference must not assert an unverified MBR clause."""
    wiki_path = "wikis/engineering-standards/wiki/standards/dnv-st-0359.md"
    page = tmp_path / wiki_path
    page.parent.mkdir(parents=True)
    page.write_text(
        "---\ncode_id: DNV-ST-0359\npublisher: DNV\nrevision: 2025-12\n---\n",
        encoding="utf-8",
        newline="\n",
    )
    cable = DynamicCableConfig(
        suspended_length=250.0,
        hang_off_elevation=80.0,
        nominal_horizontal_span=200.0,
        mbr_limit_m=50.0,
    )
    result = check_watch_circle_vs_cable(20.0, cable, repo_root=tmp_path)
    assert len(result.citations) == 1
    citation = result.citations[0]
    assert citation.code_id == "DNV-ST-0359"
    assert citation.revision == "2025-12"
    assert f"{citation.code_id} ({citation.revision})" in mooring_design.__doc__
    assert "DNV-RP-0360" not in mooring_design.__doc__
    assert citation.wiki_path == wiki_path
    assert citation.section == "Scope (public product page)"
    assert "not established" in citation.note
    assert "caller" in citation.note


@pytest.mark.parametrize("relative", [
    "src/digitalmodel/orcaflex/mooring_design_fowt.py",
    "docs/plans/2026-05-05-issue-574-fowt-wiki-standards-pages.md",
    "docs/plans/2026-05-05-issue-576-fowt-watch-circle-cable-curvature.md",
])
def test_rp0360_metadata_distinguishes_static_shallow_water(relative):
    text = (ROOT / relative).read_text(encoding="utf-8")
    assert "2016-03" in text
    assert "2021-10" in text
    assert "static service in shallow water" in text
    assert "DNV-ST-0359" in text
    assert "2025-12" in text


def test_archived_fowt_corrections_preserve_evidence():
    """Every historical RP-0360 basis has a correction without rewriting evidence."""
    # Each atlas folder holds its own provenance record (atlases/*/*/provenance.json).
    records = [json.loads(path.read_bytes()) for path in sorted(ROOT.glob("atlases/*/*/provenance.json"))]
    index = {
        "atlases": [doc["record"] for doc in records],
        "citation_corrections": {doc["record"]["manifest"]: doc["citation_correction"]
                                 for doc in records if "citation_correction" in doc},
    }
    rows = [
        row for row in index["atlases"]
        if row["workflow_id"] == "fowt-mooring"
        and any(s["id"] == "DNV-RP-0360" for s in row["basis"]["standards"])
    ]
    assert len(rows) == 6
    for row in rows:
        # Adding a field to a published row would mark it for regeneration.
        assert "citation_correction" not in row
        link = index["citation_corrections"][row["manifest"]]
        manifest = Path(row["manifest"])
        assert link == manifest.with_name("citation-correction.json").as_posix()
        correction = json.loads((ROOT / link).read_bytes())
        assert correction["historical_basis_preserved"] is True
        assert correction["corrected_reference"] == {
            "id": "DNV-RP-0360", "edition": "2016-03", "amended": "2021-10",
            "scope": "static service in shallow water",
        }
        assert correction["wind_cable_scope_reference"] == {
            "id": "DNV-ST-0359", "edition": "2025-12",
        }
        assert correction["verification_status"] == "to verify"
        assert correction["historical_manifest"] == row["manifest"]
        # Normalize checkout line endings, matching the retained publication bytes.
        raw = (ROOT / manifest).read_bytes().replace(b"\r\n", b"\n")
        assert hashlib.sha256(raw).hexdigest() == correction["historical_manifest_sha256"]
        assert correction["historical_manifest_sha256"] == row["artifacts"][row["manifest"]]
