"""Cross-check the R6 coverage map against the R1, R2, R3 and R5 sources."""

import json
import re
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
MAP = ROOT / "docs/field-development/offshore-hydrodynamics-coverage-map.md"
R1 = ROOT / "docs/standards/hydrodynamics-inventory.yaml"
R2 = ROOT / "docs/research/hydrodynamics-academic-references.md"
R3 = ROOT / "docs/research/hydrodynamics-industry-practice.md"
STATUSES = {"STRONG", "PARTIAL", "GAP", "OUT"}
FIELDS = ("Priority", "Parent", "Scope", "Acceptance", "Standards", "Academic")


@pytest.fixture(scope="module")
def text():
    return MAP.read_text(encoding="utf-8")


def section(text, title):
    return text.split(f"## {title}\n")[1].split("\n## ")[0]


def rows(block):
    out = []
    for line in block.splitlines():
        if line.startswith("| ") and not line.startswith(("| ---", "|---")):
            out.append([c.strip() for c in line.strip("|").split("|")])
    return out[1:]


def ids(cell):
    """R2 ids in a cell; ids written as "R3 Hn" refer to the R3 source list."""
    return re.findall(r"(?<!R3 )\bH\d+\b", cell)


def r2_keys():
    blocks = re.findall(r"^```json\n(.*?)\n```$", R2.read_text(), flags=re.M | re.S)
    return {entry["id"]: entry["key"] for entry in map(json.loads, blocks)}


def r2_ids():
    return set(r2_keys())


def test_map_rows_cite_known_sources(text):
    r1 = {s["code_id"] for s in yaml.safe_load(R1.read_text())["standards"]}
    r2, r3 = r2_ids(), R3.read_text()
    table = rows(section(text, "Coverage map"))
    assert len(table) >= 12
    for cap, code, status, stds, acad, ind, gap in table:
        assert status in STATUSES, cap
        for path in re.findall(r"`([\w./-]+\.py)`", code):
            assert (ROOT / "src/digitalmodel" / path).is_file(), path
        for std in filter(None, (s.strip() for s in stds.split(";"))):
            assert std == "—" or std in r1, std
        assert set(ids(acad)) <= r2, cap
        for h in ids(ind):
            assert f"- [{h}] " in r3, h
        if status == "GAP":
            assert gap != "—", cap


def test_standard_editions_match_r1(text):
    r1 = {s["code_id"]: s for s in yaml.safe_load(R1.read_text())["standards"]}
    table = rows(section(text, "Standards cited"))
    assert table
    for code_id, publisher, edition, verified in table:
        entry = r1[code_id]
        assert publisher == entry["publisher"], code_id
        assert edition in entry["revision"], code_id
        assert verified == str(entry["edition_verified"]).lower(), code_id


def test_every_gap_issue_is_complete(text):
    named = {g for r in rows(section(text, "Coverage map")) for g in re.findall(r"G\d+", r[6])}
    issues = section(text, "Gap issues")
    blocks = dict(re.findall(r"^### (G\d+) — .*?\n(.*?)(?=^### |\Z)", issues, re.M | re.S))
    assert named and named <= set(blocks)
    r2 = r2_ids()
    for gid, body in blocks.items():
        for field in FIELDS:
            assert f"- **{field}:**" in body, (gid, field)
        assert "#1797" in body, gid
        assert re.search(r"\*\*Priority:\*\* P[0-2]\b", body), gid
        assert ids(body) and set(ids(body)) <= r2, gid


def test_wiki_checklist_uses_primary_sources(text):
    items = re.findall(r"^- \[ \] (.*)$", section(text, "llm-wiki ingestion checklist"), re.M)
    assert len(items) >= 8
    r2 = r2_ids()
    for item in items:
        assert ids(item) and set(ids(item)) <= r2, item
        assert "linkedin" not in item.lower(), item


def test_drift_checklist_primary_sources(text):
    checklist = section(text, "llm-wiki ingestion checklist")
    keys = r2_keys()
    drift = {
        topic: [keys[ref] for ref in ids(refs)]
        for topic, refs in re.findall(r"^- \[ \] (.*drift.*?) — (.+)$", checklist, re.M)
    }
    assert drift == {"Mean drift (far-field)": ["newman1967"], "Slow drift": ["pinkster1979"]}


def test_relative_links_resolve(text):
    for link in re.findall(r"\]\((\.\./[^)#]+)", text):
        assert (MAP.parent / link).is_file(), link


def test_every_gap_issue_is_opened(text):
    """Each gap block names its opened issue, and the map row links the same issue."""
    issues = section(text, "Gap issues")
    blocks = dict(re.findall(r"^### (G\d+) — .*?\n(.*?)(?=^### |\Z)", issues, re.M | re.S))
    assert blocks
    opened = {}
    for gid, body in blocks.items():
        m = re.search(r"^- \*\*Issue:\*\* #(\d+)$", body, re.M)
        assert m, gid
        opened[gid] = m.group(1)
    assert len(set(opened.values())) == len(opened)
    for row in rows(section(text, "Coverage map")):
        for gid in re.findall(r"G\d+", row[6]):
            assert f"{gid} (#{opened[gid]})" in row[6], (row[0], gid)
