# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Offline evidence contracts; synthetic mutations are never standards evidence."""

import ast
from collections import Counter
from copy import deepcopy
import json
from pathlib import Path
import re

import pytest

ROOT = Path(__file__).resolve().parents[2]
AUDIT = ROOT / "docs/standards/riser-citation-audit.json"
INPUTS = ["src/digitalmodel/codes.py", "docs/domains/codes-register.md"] + [
    "src/digitalmodel/structural/analysis/wall_thickness_codes/" + name
    for name in ("api_rp_2rd.py", "api_std_2rd.py", "dnv_st_f201.py", "manifest.yaml")
] + ["src/digitalmodel/structural/fatigue/worked_examples.py"]
REGISTER_SOURCE = ROOT / "src/digitalmodel/codes.py"
PLATED_AUDIT = ROOT / "docs/standards/plated-buckling-citation-audit.json"
PLATED_INPUTS = ["src/digitalmodel/structural/structural_analysis/" + name for name in (
    "buckling.py", "capacity.py", "grillage_buckling.py", "panel_buckling.py",
    "girder_web_frame.py", "plate_metal_loss_ffs.py")]
AUDITS = {"riser": (AUDIT, INPUTS), "plated": (PLATED_AUDIT, PLATED_INPUTS)}
CATEGORIES = {"VERSION CONFLICT", "IMPLAUSIBLE CLAUSE", "MISSING VERSION", "DIVERGENT THRESHOLD"}
CITATION = re.compile(
    r"\b(?:DNV(?:GL)?-(?:RP|ST|OS|RU)-[A-Z0-9-]+|DNV CN \d+(?:\.\d+)*|"
    r"API(?:(?: RP| STD| TR)? |-(?:RP|STD)-)\d[A-Z0-9]*(?:-\d+)?|"
    r"ASME[- ](?:B\d+[A-Z]?(?:\.\d+)*|FFS-\d+)|BS \d+|EN \d+(?:-\d+)*|"
    r"ISO \d+(?:-\d+)*|PD \d+(?:-\d+)*|IACS (?:UR [A-Z]\d+[A-Z]?|CSR)|"
    r"Eurocode 3|OTC \d+|(?:RP|STD|Std) 2RD|(?:ST|OS)-F201)\b"
)
CLAUSE = re.compile(r"(?:Sec\.|Cl\.|Table|Fig\.)\s+\d+(?:[.-]\d+)*|S403\.2(?:\.\d+)?")
KEYS = ("designation", "edition", "parameter", "units", "limit_state", "condition", "method")


def canonical(literal):
    aliases = {"RP 2RD": "API RP 2RD", "STD 2RD": "API STD 2RD", "Std 2RD": "API STD 2RD",
               "ST-F201": "DNV-ST-F201", "OS-F201": "DNV-OS-F201",
               "Eurocode 3": "EN 1993-1-1"}
    normal = literal.replace("ASME-", "ASME ").replace("DNVGL-", "DNV-")
    return aliases.get(literal, normal.replace("-", " ") if normal.startswith("API-") else normal)


def _one_to_one(rows, texts):
    """Each source match is claimed by exactly one occurrence through its anchor."""
    matches = {(i, m.start(), m.group()) for i, text in enumerate(texts)
               for m in CITATION.finditer(text)}
    candidates = []
    for row in rows:
        text, anchor, literal = texts[row["input"]], row["anchor"], row["literal"]
        starts = [k for k in range(len(text)) if text.startswith(anchor, k)]
        offsets = [k for k in range(len(anchor)) if anchor.startswith(literal, k)]
        candidates.append({(row["input"], a + o, literal) for a in starts for o in offsets} & matches)
    owner = {}

    def claim(r, seen):
        for match in candidates[r]:
            if match not in seen:
                seen.add(match)
                if match not in owner or claim(owner[match], seen):
                    owner[match] = r
                    return True
        return False

    assert all(claim(r, set()) for r in range(len(rows))) and len(owner) == len(matches), "anchor"


def validate(data, inputs=INPUTS):
    """Reject stale evidence, missing dispositions and unlike threshold claims."""
    assert data["inputs"] == inputs, "inputs"
    register = {}
    for node in ast.walk(ast.parse(REGISTER_SOURCE.read_text(encoding="utf-8"))):
        if isinstance(node, ast.Assign) and isinstance(node.value, ast.Call):
            if isinstance(node.value.func, ast.Name) and node.value.func.id == "CodeReference":
                for literal in CITATION.findall(ast.literal_eval(node.value.args[0])):
                    register[canonical(literal)] = node.targets[0].id
    observed = Counter()
    for index, path in enumerate(inputs):
        assert data["clauses"][str(index)] == sorted(set(CLAUSE.findall((ROOT / path).read_text(encoding="utf-8")))), "clause coverage"
        observed.update((index, match) for match in CITATION.findall((ROOT / path).read_text(encoding="utf-8")))
    rows = data["occurrences"]
    assert Counter((r["input"], r["literal"]) for r in rows) == observed, "occurrence coverage"
    assert len({r["id"] for r in rows}) == len(rows), "occurrence IDs"
    for row in rows:
        text = (ROOT / inputs[row["input"]]).read_text(encoding="utf-8")
        assert row["anchor"] and row["anchor"] in text, "anchor"
        assert row["literal"] in row["anchor"], "literal"
        assert row["designation"] == canonical(row["literal"]), "alias"
        assert row["register_key"] == register.get(row["designation"]), "register"
        assert row["register_key"] or row["unmatched"].strip(), "unmatched disposition"
        assert row["status"] in {"reference", "implementation", "historical", "example"}, "status"
        assert isinstance(row["line"], int) and row["line"] > 0, "line"
        assert row["edition"] is None or re.fullmatch(r"\d{4}", row["edition"]), "edition"
        assert row["edition"] is None or row["edition"] in row["anchor"], "edition evidence"
        assert row["clause"] is None or row["clause"] in text, "clause evidence"
    _one_to_one(rows, [(ROOT / path).read_text(encoding="utf-8") for path in inputs])
    designations = {r["designation"] for r in rows}
    matched = {r["designation"] for r in rows if r["register_key"]}
    assert data["coverage"] == {"matched": len(matched), "total": len(designations),
                                "unmatched": sorted(designations - matched)}, "coverage"
    findings = data["findings"]
    assert {f["category"] for f in findings} == CATEGORIES, "categories"
    assert len({f["id"] for f in findings}) == len(findings), "finding IDs"
    for finding in findings:
        assert finding["evidence"] and set(finding["evidence"]) <= {r["id"] for r in rows}, "finding evidence"
        assert finding["action"].strip() and finding["rationale"].strip(), "disposition"
    missing = {r["id"] for r in rows if r["edition"] is None}
    assert missing <= set().union(*(set(f["evidence"]) for f in findings if f["category"] == "MISSING VERSION")), "missing editions"
    for comparison in data["comparisons"]:
        left, right = comparison["left"], comparison["right"]
        assert all(left[k] and right[k] for k in KEYS), "comparison keys"
        comparable = all(left[k] == right[k] for k in KEYS) and bool(re.fullmatch(r"\d{4}", left["edition"]))
        assert comparison["comparable"] == comparable, "comparability"
        assert comparison["rationale"].strip(), "comparison rationale"


@pytest.fixture
def inventory():
    return json.loads(AUDIT.read_text(encoding="utf-8"))


@pytest.mark.parametrize("audit", sorted(AUDITS))
def test_inventory(audit):
    path, inputs = AUDITS[audit]
    validate(json.loads(path.read_text(encoding="utf-8")), inputs)


@pytest.mark.parametrize("audit", sorted(AUDITS))
def test_report(audit):
    path = AUDITS[audit][0]
    report = path.with_suffix(".md").read_text(encoding="utf-8")
    inventory = json.loads(path.read_text(encoding="utf-8"))
    for category in CATEGORIES:
        assert "## " + category in report
    for finding in inventory["findings"]:
        assert "| " + finding["id"] + " |" in report
    assert "Revision history" in report
    assert "{matched}/{total}".format(**inventory["coverage"]) in report
    assert "transfer-ledger coverage is not established" in report


@pytest.mark.parametrize("mutation, expected", [
    ("anchor", "anchor"), ("input", "inputs"), ("clause", "clause coverage"), ("disposition", "disposition"),
    ("alias", "alias"), ("coverage", "coverage"), ("omission", "occurrence coverage"),
    ("units", "comparability"), ("condition", "comparability"), ("unverified", "comparability"),
    ("historical", "alias"),
])
def test_synthetic_tampering_is_rejected(inventory, mutation, expected):
    data = deepcopy(inventory)
    if mutation == "anchor":
        data["occurrences"][0]["anchor"] = "synthetic absent anchor"
    elif mutation == "input":
        data["inputs"].pop()
    elif mutation == "clause":
        data["clauses"]["5"].pop()
    elif mutation == "disposition":
        data["findings"][0]["action"] = ""
    elif mutation in ("alias", "historical"):
        before, after = ("API RP 2RD", "API STD 2RD") if mutation == "alias" else ("DNV-OS-F201", "DNV-ST-F201")
        row = next(r for r in data["occurrences"] if r["designation"] == before)
        row["designation"] = after
    elif mutation == "coverage":
        data["coverage"]["total"] -= 1
    elif mutation == "omission":
        data["occurrences"].pop()
    else:
        # Synthetic equal cases first, then a single unlike key.
        comparison = data["comparisons"][0]
        comparison["left"]["edition"] = "2000"
        comparison["right"] = deepcopy(comparison["left"])
        if mutation == "unverified": comparison["left"]["edition"] = comparison["right"]["edition"] = "unverified"
        else: comparison["right"][mutation] = "synthetic different " + mutation
        comparison["comparable"] = True
    with pytest.raises(AssertionError, match=expected):
        validate(data)


@pytest.fixture
def plated():
    return json.loads(PLATED_AUDIT.read_text(encoding="utf-8"))


def _row(data, input_index, anchor_part):
    return next(r for r in data["occurrences"]
                if r["input"] == input_index and anchor_part in r["anchor"])


@pytest.mark.parametrize("mutation, expected", [
    ("omission", "occurrence coverage"), ("anchor", "anchor"),
    ("missing edition", "missing editions"), ("redirect", "anchor"),
])
def test_plated_tampering_is_rejected(plated, mutation, expected):
    data = deepcopy(plated)
    if mutation == "omission":
        data["occurrences"].pop()
    elif mutation == "anchor":
        data["occurrences"][0]["anchor"] = "synthetic absent anchor"
    elif mutation == "missing edition":
        unversioned = next(r["id"] for r in data["occurrences"] if r["edition"] is None)
        for finding in data["findings"]:
            if finding["category"] == "MISSING VERSION" and unversioned in finding["evidence"]:
                finding["evidence"].remove(unversioned)
    else:
        # Same literal and file, a genuine anchor of another occurrence: counts still agree.
        row = _row(data, 4, "Primary supporting member buckling")
        row["anchor"] = _row(data, 4, "References: DNV-RP-C201")["anchor"]
    with pytest.raises(AssertionError, match=expected):
        validate(data, PLATED_INPUTS)


def test_plated_family_coverage_is_complete(plated):
    # #4639: the modules stamp register labels, so no literal label is left
    # unversioned and every designation in the family is keyed to codes.py.
    assert plated["coverage"]["unmatched"] == []
    assert plated["coverage"]["matched"] == plated["coverage"]["total"]
    assert not [r["id"] for r in plated["occurrences"] if "CODE_REFERENCE = " in r["anchor"]]
    cn = _row(plated, 4, "DNV CN 30.1 (buckling strength")
    assert (cn["register_key"], cn["edition"]) == ("DNV_CN_30_1", None)
