# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Contracts for the part 2 multi-source check record (PR #6071)."""

from collections import Counter
from pathlib import Path
import re

import yaml

ROOT = Path(__file__).resolve().parents[2]
RECORD = ROOT / "docs/standards/code-provision-source-check-pipelines-risers-hydro-mooring.yaml"
REGISTERS = [
    ROOT / "src/digitalmodel/current_loads/data/current_basis_register.yml",
    ROOT / "src/digitalmodel/wave_loads/data/wave_basis_register.yml",
]
CHANGELOG = ROOT / "changelog.d/citeverify2-multi-source-check.md"
TAP_258 = "https://www.bsee.gov/sites/bsee.gov/files/tap-technical-assessment-program/258aa.pdf"


def _data():
    return yaml.safe_load(RECORD.read_text(encoding="utf-8"))


def _rows():
    return {row["id"]: row for row in _data()["provisions"]}


def test_counts_match_verdicts():
    data = _data()
    rows = data["provisions"]
    tally = Counter(row["verdict"] for row in rows)
    counts = data["meta"]["counts"]
    assert len({row["id"] for row in rows}) == len(rows) == counts["provisions"]
    assert dict(tally) == {k: counts[k] for k in ("confirmed", "issue", "assumed")}
    assert counts == {"provisions": 52, "confirmed": 6, "issue": 4, "assumed": 42}


def test_verdict_fields():
    for row in _rows().values():
        if row["verdict"] == "issue":
            assert re.fullmatch(r"#\d+", row["issue"]), row["id"]
        if row["verdict"] == "assumed":
            assert row["tried"].strip(), row["id"]


def test_eds_limit_rests_on_one_source():
    # Brekke's 90 s is the yellow-to-red preparation interval, not an EDS limit:
    # red = t - EDS, yellow = red - 90 s, so yellow - red = 90 s for any EDS time.
    t_pod, eds, prep = 300.0, 60.0, 90.0
    red, yellow = t_pod - eds, t_pod - eds - prep
    assert (red, yellow, red - yellow) == (240.0, 150.0, 90.0)
    row = _rows()["riser.api_std_53.eds_90s"]
    assert row["verdict"] == "assumed"
    assert "< 90 s" in row["finding"]
    assert "under 90 s" in row["finding"]
    margin = _rows()["riser.operations.disconnect_sequence_s"]["finding"]
    assert "30 s" in margin and "red trigger" in margin


def test_anchor_factor_is_a_verification_question():
    row = _rows()["mooring.e301.anchor_factor"]
    assert row["verdict"] == "assumed"
    assert "#6067" in row["finding"]
    assert "15.38%" in row["finding"]
    assert abs((1.5 / 1.3 - 1) * 100 - 15.38) < 0.005


def test_roughness_assignment_cites_tap_258_not_csi():
    rows = _rows()
    for rid in ("current.api2a.cd_smooth", "current.api2a.cd_rough", "wave.api2a.cd_smooth",
                "wave.api2a.cd_rough", "wave.api2a.cm_smooth", "wave.api2a.cm_rough"):
        row = rows[rid]
        urls = [s.get("url") for s in row["sources"]]
        assert TAP_258 in urls, rid
        assert "CSI SAP2000" not in row["finding"] or "both" in row["finding"], rid


def test_register_pointers_resolve_with_matching_verdicts():
    rows = _rows()
    kind = {"source": "confirmed", "assumed": "assumed", "issue": "issue"}
    seen = 0
    for path in REGISTERS:
        text = path.read_text(encoding="utf-8")
        for field, ref in re.findall(
            r"^\s+(source|assumed|issue): .*code-provision-source-check-pipelines-risers-hydro-mooring\.yaml \(([\w.]+)\)",
            text, re.M):
            assert rows[ref]["verdict"] == kind[field], ref
            seen += 1
        assert "CSI SAP2000)" not in text, path.name
    assert seen == 40


def test_changelog_states_the_same_tally():
    text = CHANGELOG.read_text(encoding="utf-8")
    assert "52 provisions, 6 confirmed, 4 " in text and "42 still assumed" in text
