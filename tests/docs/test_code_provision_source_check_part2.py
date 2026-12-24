# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Contracts for the part 2 multi-source check record (PR #6071)."""

from collections import Counter
import math
from pathlib import Path
import re

import yaml

ROOT = Path(__file__).resolve().parents[2]
RECORD = ROOT / "docs/standards/code-provision-source-check-pipelines-risers-hydro-mooring.yaml"
REGISTERS = [
    ROOT / "src/digitalmodel/current_loads/data/current_basis_register.yml",
    ROOT / "src/digitalmodel/wave_loads/data/wave_basis_register.yml",
]
FRAGMENT = ROOT / "changelog.d/citeverify2-multi-source-check.md"
CHANGELOG = ROOT / "CHANGELOG.md"
VERDICTS = {"confirmed", "issue", "assumed"}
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
    assert counts == {"provisions": 52, "confirmed": 4, "issue": 4, "assumed": 44}


def test_every_row_has_a_known_verdict():
    # A row with no verdict, a null one or a misspelt one must not drop out of the tally.
    for row in _data()["provisions"]:
        assert row.get("verdict") in VERDICTS, row.get("id")


def test_verdict_fields():
    for row in _rows().values():
        if row["verdict"] == "issue":
            assert re.fullmatch(r"#\d+", row["issue"]), row["id"]
        if row["verdict"] == "assumed":
            assert row["tried"].strip(), row["id"]


def test_eds_limit_rests_on_one_source():
    # Brekke's 90 s is the yellow-to-red preparation interval, not an EDS limit:
    # red = t - EDS, yellow = red - 90 s, so red - yellow = 90 s for any EDS time
    # (yellow - red = 150 - 240 = -90 s).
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


def test_wave_rows_with_one_clause_source_are_assumed():
    # Second reader, round 2: only DNV identifies the C205 clause for these two rows.
    rows = _rows()
    hmax = rows["wave.dnv.hmax_over_hs"]
    kin = rows["wave.dnv.kinematics_factor"]
    for row in (hmax, kin):
        assert row["verdict"] == "assumed", row["id"]
        assert row["tried"].strip(), row["id"]
        assert "Derivation verified" in row["finding"], row["id"]
    assert "1.858461" in hmax["finding"]
    assert round(math.sqrt(math.log(1000) / 2), 6) == 1.858461
    assert round(math.sqrt(math.log(1000) / 2), 2) == 1.86
    fs = [math.sqrt((n + 1) / (n + 2)) for n in (2, 10, 100)]
    assert [round(f, 3) for f in fs] == [0.866, 0.957, 0.995]
    assert all(a < b < 1.0 for a, b in zip(fs, fs[1:]))
    for n in ("0.866", "0.957", "0.995"):
        assert n in kin["finding"]


def test_four_leg_blockage_has_tap_258():
    row = _rows()["wave.api2a.current_blockage"]
    assert row["verdict"] == "assumed"
    assert TAP_258 in [s.get("url") for s in row["sources"]]
    assert "2.3.1b4" in row["finding"] and "3-leg 0.90 has one" in row["finding"]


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


def _changelog_text(fragment=FRAGMENT, changelog=CHANGELOG):
    # After a release scripts/changelog_fragments.py folds the fragment into
    # CHANGELOG.md and deletes it; read the folded entry then.
    if fragment.exists():
        return fragment.read_text(encoding="utf-8")
    return changelog.read_text(encoding="utf-8")


def test_changelog_states_the_same_tally():
    text = _changelog_text()
    assert "52 provisions, 4 confirmed, 4 " in text and "44 still assumed" in text


def test_changelog_read_survives_a_folded_fragment(tmp_path):
    folded = tmp_path / "CHANGELOG.md"
    folded.write_text("- 52 provisions, 4 confirmed, 4 contradicted\n", encoding="utf-8")
    text = _changelog_text(tmp_path / "gone.md", folded)
    assert "4 confirmed" in text
