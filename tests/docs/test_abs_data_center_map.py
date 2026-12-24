"""Checks for the ABS data-centre requirements map (#5850).

Every row of the map names a clause and either a digitalmodel module that
exists in this repository or a gap issue. Numeric rows hold finite figures.
"""

import math
import numbers
import re
from pathlib import Path

import numpy as np
import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
DOC_DIR = ROOT / "docs/research/ai-compute-infrastructure"
STEM = "abs-data-center-requirements-map"
KEYS = {"id", "clause", "topic", "kind", "values", "unit", "module", "gap_issue",
        "area_thresholds_m2", "extinguishers"}
CLAUSE = re.compile(r"^(?:App\.? \d|\d/\d+(?:\.\d+)*(?: [ivx]+)?)$")


def _figure(value):
    """A finite non-negative float from a record value, or ValueError."""
    if value is None or isinstance(value, bool):
        raise ValueError(f"no figure: {value!r}")
    if not isinstance(value, numbers.Real):
        raise ValueError(f"not a number: {value!r}")
    v = float(value)
    if not math.isfinite(v) or v < 0:
        raise ValueError(f"not a finite non-negative figure: {value!r}")
    return v


def _row_problems(row, root=ROOT):
    """List what is wrong with one map row (empty list when it is valid)."""
    problems = [f"unknown key {k!r}" for k in sorted(set(row) - KEYS, key=str)]
    for key in ("id", "clause", "topic"):
        if not row.get(key):
            problems.append(f"missing {key}")
    clauses = str(row.get("clause", "")).split(", ")
    if not all(CLAUSE.match(c) for c in clauses):
        problems.append(f"bad clause {row.get('clause')!r}")
    if row.get("kind") == "numeric":
        values = row.get("values")
        if not values:
            problems.append("numeric row without values")
        for v in values or []:
            try:
                _figure(v)
            except ValueError as exc:
                problems.append(str(exc))
        if not row.get("unit"):
            problems.append("numeric row without unit")
    elif row.get("kind") == "not_set":
        if row.get("values"):
            problems.append("not_set row holds values")
    else:
        problems.append(f"bad kind {row.get('kind')!r}")
    module, gap = row.get("module"), row.get("gap_issue")
    if module is None and gap is None:
        problems.append("neither module nor gap issue")
    if module is not None and not (root / module).is_file():
        problems.append(f"module not found: {module}")
    if gap is not None and (isinstance(gap, bool) or not isinstance(gap, numbers.Integral)):
        problems.append(f"gap issue not an integer: {gap!r}")
    return problems


@pytest.fixture(scope="module")
def mapping():
    rec = yaml.safe_load((DOC_DIR / f"{STEM}.records.yaml").read_text("utf-8"))
    note = (DOC_DIR / f"{STEM}.md").read_text("utf-8")
    return rec, note


def test_source_document_is_recorded(mapping):
    src = mapping[0]["source"]
    assert src["title"] == "Requirements for Data Centers for Marine and Offshore Applications"
    assert src["publisher"] == "American Bureau of Shipping"
    assert src["edition"] == "October 2026"
    assert src["url"].startswith("https://pub-rm20.apps.eagle.org/")
    assert src["retrieved"] == "2026-12-23"


def test_every_row_is_valid_and_mapped(mapping):
    rows = mapping[0]["rows"]
    assert len(rows) >= 20
    bad = {r.get("id"): _row_problems(r) for r in rows if _row_problems(r)}
    assert bad == {}
    ids = [r["id"] for r in rows]
    assert len(ids) == len(set(ids))


def test_note_table_lists_every_row(mapping):
    rec, note = mapping
    table_ids = re.findall(r"^\| (R\d\d|N\d\d) \|", note, flags=re.M)
    assert table_ids == [r["id"] for r in rec["rows"]]


def test_extinguisher_scale_is_monotonic(mapping):
    row = next(r for r in mapping[0]["rows"] if r["clause"] == "1/6.3")
    areas, counts = row["area_thresholds_m2"], row["extinguishers"]
    assert len(counts) == len(areas) + 1
    assert areas == sorted(areas) and counts == sorted(counts)


@pytest.mark.parametrize(
    "value, ok",
    [(20, True), (np.int32(20), True), (np.float64(0.71), True),
     (float("nan"), False), (float("inf"), False), (-1, False),
     (None, False), (True, False), ("20", False)],
)
def test_figure_accepts_only_finite_numbers(value, ok):
    if ok:
        assert _figure(value) == pytest.approx(float(value))
    else:
        with pytest.raises(ValueError):
            _figure(value)


def test_row_problems_catch_unmapped_and_missing_fields(tmp_path):
    base = {"id": "R99", "clause": "2/8", "topic": "t", "kind": "numeric",
            "values": [np.int32(2)], "unit": "pumps", "module": None, "gap_issue": 1}
    assert _row_problems(base, tmp_path) == []
    assert "neither module nor gap issue" in _row_problems({**base, "gap_issue": None}, tmp_path)
    assert "module not found: no/such.py" in _row_problems({**base, "module": "no/such.py"}, tmp_path)
    assert "missing topic" in _row_problems({k: v for k, v in base.items() if k != "topic"}, tmp_path)
    assert any("not a finite" in p for p in _row_problems({**base, "values": [float("nan")]}, tmp_path))
    assert "gap issue not an integer: '12'" in _row_problems({**base, "gap_issue": "12"}, tmp_path)
    assert "unknown key 'threshold'" in _row_problems({**base, "threshold": None}, tmp_path)
    assert "gap issue not an integer: True" in _row_problems({**base, "gap_issue": True}, tmp_path)


def test_records_module_matches_note_table(mapping):
    # Follow-up to #6686: the note table and the records file must name the
    # same module for each row (the records still said null for R01 to R16).
    rec, note = mapping
    table = {}
    for m in re.finditer(r"^\| (R\d\d|N\d\d) \|(.*)$", note, flags=re.M):
        cells = [c.strip() for c in m.group(2).split("|")]
        paths = re.findall(r"`([^`]+\.py)`", cells[4])
        table[m.group(1)] = paths[0] if paths else None
    records = {r["id"]: r["module"] for r in rec["rows"]}
    expected = {k: (f"src/digitalmodel/{v}" if v else None) for k, v in table.items()}
    assert records == expected


def test_r08_takeover_row_excludes_jetty_moored_barge(mapping):
    rec, note = mapping
    row = next(r for r in rec["rows"] if r["id"] == "R08")
    assert "2/17" in row["clause"].split(", ")
    assert "not under 2/21" in row["topic"]
    line = next(ln for ln in note.splitlines() if ln.startswith("| R08 |"))
    assert "not under 2/21" in line
