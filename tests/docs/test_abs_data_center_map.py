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
KINDS = {"numeric", "not_set", "requirement"}
CLAUSE = re.compile(r"^(?:App\.? \d|\d/\d+(?:\.\d+)*(?: [ivx]+)?)$")
MODULE_PREFIX = "src/digitalmodel/"
MODULE_CELL = re.compile(r"^`([^`]+)`(?: \(in part\))?$")
TABLE_ROW = re.compile(r"^\| (?:R|N)\d\d \|.*\|$", flags=re.M)
NO_FIGURE_CELL = {"not_set": "not set", "requirement": "any size"}


class _Loader(yaml.SafeLoader):
    """SafeLoader that refuses YAML 1.1 base-60 numbers such as 12:30 (= 750)."""


def _no_sexagesimal(kind):
    def construct(loader, node):
        if ":" in str(node.value):
            raise yaml.constructor.ConstructorError(
                None, None, f"base-60 {kind} {node.value!r}; quote it", node.start_mark)
        return getattr(yaml.SafeLoader, f"construct_yaml_{kind}")(loader, node)
    return construct


_Loader.add_constructor("tag:yaml.org,2002:int", _no_sexagesimal("int"))
_Loader.add_constructor("tag:yaml.org,2002:float", _no_sexagesimal("float"))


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
    elif row.get("kind") in KINDS - {"numeric"}:
        if row.get("values") != []:
            problems.append(f"{row.get('kind')} row needs values: [], got {row.get('values')!r}")
    else:
        problems.append(f"bad kind {row.get('kind')!r}")
    module, gap = row.get("module"), row.get("gap_issue")
    if module is None and gap is None:
        problems.append("neither module nor gap issue")
    if module is not None and (not isinstance(module, str) or Path(module).is_absolute()
                               or not module.startswith(MODULE_PREFIX)
                               or ".." in Path(module).parts):
        problems.append(f"module not a repo path under {MODULE_PREFIX}: {module!r}")
    elif module is not None and not (root / module).is_file():
        problems.append(f"module not found: {module}")
    if gap is not None and (isinstance(gap, bool) or not isinstance(gap, numbers.Integral)):
        problems.append(f"gap issue not an integer: {gap!r}")
    elif gap is not None and gap <= 0:
        problems.append(f"gap issue not a positive issue number: {gap!r}")
    return problems


def _table_rows(note):
    """Map id -> list of cells for every R/N row of the note's table."""
    rows = {}
    for line in TABLE_ROW.findall(note):
        cells = [c.strip() for c in line.strip().strip("|").split("|")]
        rows[cells[0]] = cells
    return rows


def _value_cell(row):
    """The Value cell the note should show for a record row."""
    kind = row.get("kind")
    if kind in NO_FIGURE_CELL:
        return NO_FIGURE_CELL[kind]
    if "extinguishers" in row:
        areas, counts = row["area_thresholds_m2"], row["extinguishers"]
        steps = [f"<{areas[0]:g}: {counts[0]:g}"]
        steps += [f">{a:g}: {c:g}" for a, c in zip(areas, counts[1:])]
        return "; ".join(steps)
    return None  # numeric figures are compared as numbers, not text


def _cell_problems(row, cells):
    """List where one table row and its record disagree (empty when they match)."""
    rid = row.get("id")
    if len(cells) != 7:
        return [f"{rid}: table row has {len(cells)} cells, expected 7"]
    _, clause, topic, value, unit, module, gap = cells
    problems = []
    if clause != row.get("clause"):
        problems.append(f"{rid} clause: table {clause!r}, record {row.get('clause')!r}")
    if topic != row.get("topic"):
        problems.append(f"{rid} topic: table {topic!r}, record {row.get('topic')!r}")
    want = _value_cell(row)
    if want is not None:
        if value != want:
            problems.append(f"{rid} value: table {value!r}, record {want!r}")
    else:
        try:
            shown = [float(v) for v in value.split(", ")]
            stored = [_figure(v) for v in row.get("values") or []]
        except (ValueError, TypeError) as exc:
            problems.append(f"{rid} value: {exc}")
        else:
            if shown != stored:
                problems.append(f"{rid} value: table {shown}, record {stored}")
    if unit != (row.get("unit") or "-"):
        problems.append(f"{rid} unit: table {unit!r}, record {row.get('unit')!r}")
    rec_module = row.get("module")
    if rec_module is not None:
        rec_module = str(rec_module).removeprefix(MODULE_PREFIX)
    match = MODULE_CELL.match(module)
    table_module = match.group(1) if match else (None if module == "-" else module)
    if table_module != rec_module:
        problems.append(f"{rid} module: table {table_module!r}, record {rec_module!r}")
    rec_gap = row.get("gap_issue")
    if gap != (f"#{rec_gap}" if rec_gap is not None else "-"):
        problems.append(f"{rid} gap: table {gap!r}, record {rec_gap!r}")
    return problems


@pytest.fixture(scope="module")
def mapping():
    rec = yaml.load((DOC_DIR / f"{STEM}.records.yaml").read_text("utf-8"), Loader=_Loader)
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


def test_note_table_cells_match_the_records(mapping):
    rec, note = mapping
    table = _table_rows(note)
    problems = [p for r in rec["rows"] for p in _cell_problems(r, table[r["id"]])]
    assert problems == []


def test_extinguisher_scale_is_monotonic(mapping):
    row = next(r for r in mapping[0]["rows"] if r["clause"] == "1/6.3")
    areas, counts = row["area_thresholds_m2"], row["extinguishers"]
    assert len(counts) == len(areas) + 1
    assert all(a < b for a, b in zip(areas, areas[1:]))
    assert all(a < b for a, b in zip(counts, counts[1:]))
    assert row["values"] == areas


def test_battery_threshold_cites_only_the_clauses_that_set_it(mapping):
    """2/13 sets no energy threshold: it applies to every barge battery."""
    rows = mapping[0]["rows"]
    threshold = next(r for r in rows if r["id"] == "R03")
    assert threshold["clause"] == "1/6.1 viii, 1/8"
    assert threshold["values"] == [20]
    barge = [r for r in rows if "2/13" in r["clause"].split(", ")]
    assert [(r["clause"], r["kind"], r["values"]) for r in barge] == [("2/13", "requirement", [])]
    assert barge[0]["module"] == "src/digitalmodel/power/datacenter/abs_fire_safety.py"


R08 = {"id": "R08", "clause": "1/9 ii", "topic": "t", "kind": "numeric", "values": [45],
       "unit": "s", "module": "src/digitalmodel/power/datacenter/abs_emergency_bilge.py",
       "gap_issue": 6494}
R08_CELLS = ["R08", "1/9 ii", "t", "45", "s", "`power/datacenter/abs_emergency_bilge.py`", "#6494"]


def test_cell_problems_catch_each_disagreement():
    assert _cell_problems(R08, R08_CELLS) == []
    assert _cell_problems({**R08, "values": [np.int64(45)]}, R08_CELLS) == []
    assert _cell_problems(R08, R08_CELLS[:3] + ["30"] + R08_CELLS[4:]) != []
    assert _cell_problems(R08, ["R08", "2/9"] + R08_CELLS[2:]) != []
    assert _cell_problems({**R08, "values": [30]}, R08_CELLS) != []
    assert any("not a finite" in p for p in _cell_problems({**R08, "values": [float("nan")]}, R08_CELLS))
    assert _cell_problems({**R08, "values": None}, R08_CELLS) != []
    assert _cell_problems({**R08, "module": None}, R08_CELLS) != []
    assert _cell_problems({**R08, "gap_issue": None}, R08_CELLS) != []
    assert _cell_problems({**R08, "unit": "min"}, R08_CELLS) != []
    # A fully missing column (a row one cell short) is reported, not skipped.
    assert "R08: table row has 6 cells, expected 7" in _cell_problems(R08, R08_CELLS[:6])
    r05 = {"id": "R05", "clause": "1/6.3", "topic": "t", "kind": "numeric", "unit": "m2",
           "values": [250, 1600], "area_thresholds_m2": [250, 1600],
           "extinguishers": [1, 2, 4], "module": None, "gap_issue": 6494}
    cells = ["R05", "1/6.3", "t", "<250: 1; >250: 2; >1600: 4", "m2", "-", "#6494"]
    assert _cell_problems(r05, cells) == []
    assert _cell_problems({**r05, "extinguishers": [1, 2, 2]}, cells) != []


def test_records_refuse_base_60_numbers():
    with pytest.raises(yaml.constructor.ConstructorError):
        yaml.load("values: [12:30]", Loader=_Loader)
    assert yaml.load("values: [45, 0.71]", Loader=_Loader) == {"values": [45, 0.71]}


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
    assert "module not found: src/digitalmodel/no/such.py" in _row_problems(
        {**base, "module": "src/digitalmodel/no/such.py"}, tmp_path)
    assert "missing topic" in _row_problems({k: v for k, v in base.items() if k != "topic"}, tmp_path)
    assert any("not a finite" in p for p in _row_problems({**base, "values": [float("nan")]}, tmp_path))
    assert "gap issue not an integer: '12'" in _row_problems({**base, "gap_issue": "12"}, tmp_path)
    assert "unknown key 'threshold'" in _row_problems({**base, "threshold": None}, tmp_path)
    assert "gap issue not an integer: True" in _row_problems({**base, "gap_issue": True}, tmp_path)
    assert any("positive" in p for p in _row_problems({**base, "gap_issue": 0}, tmp_path))
    assert any("positive" in p for p in _row_problems({**base, "gap_issue": np.int64(-1)}, tmp_path))
    unset = {**base, "kind": "not_set", "unit": None}
    assert any("values: []" in p for p in _row_problems({**unset, "values": 0}, tmp_path))
    assert any("values: []" in p for p in _row_problems({**unset, "kind": "requirement"}, tmp_path))
    assert any("repo path" in p for p in _row_problems({**base, "module": "/etc/passwd"}, tmp_path))
    outside = {**base, "module": "src/digitalmodel/../../outside.py"}
    (tmp_path / "src/digitalmodel").mkdir(parents=True)
    (tmp_path / "outside.py").write_text("")  # exists, but outside src/digitalmodel/
    assert any("repo path" in p for p in _row_problems(outside, tmp_path))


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


def test_r20_barge_battery_row_excludes_jetty_moored_barge(mapping):
    # 2/21 may replace 2/12 to 2/19 (2/13 included) for a jetty-moored barge.
    rec, note = mapping
    row = next(r for r in rec["rows"] if r["id"] == "R20")
    assert "(not under 2/21)" in row["topic"]
    line = next(ln for ln in note.splitlines() if ln.startswith("| R20 |"))
    assert "(not under 2/21)" in line
    answer = next(ln for ln in note.splitlines() if ln.startswith("**Answer.**"))
    assert "at any energy (not under 2/21)" in answer


def test_r17_module_cell_keeps_in_part():
    # MODULE_CELL treats "(in part)" as optional; R17 covers 2/22 only in part.
    note = (DOC_DIR / f"{STEM}.md").read_text("utf-8")
    assert _table_rows(note)["R17"][5] == "`geotechnical/mudmat.py` (in part)"
