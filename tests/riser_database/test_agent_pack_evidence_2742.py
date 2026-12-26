"""RDB-11 (G5): executable self-check of the riser_database knowledge pack (#2742).

The pack's G5 row used to be a hand audit. These tests make it executable:
every test node the pack names must exist, every ``[path:La-Lb]`` citation
must point at an existing file and a line range inside it at the revision the
pack names for it, and no open item may be routed to an unfiled "issue
pending" placeholder.

Citation revisions follow the pack header: ``(main <sha>)`` right after a
citation, else the code pin. CI clones hold one commit, so the file at each
cited revision is read from ``pack_citation_revisions.json`` (rebuilt by
``scripts/riser_database/pack_citation_revisions.py --write``), never skipped.
"""

from __future__ import annotations

import importlib.util
import json
import math
import re
import subprocess
from collections.abc import Mapping
from pathlib import Path

import pytest

from digitalmodel.common import validate

REPO = Path(__file__).resolve().parents[2]
PACK = REPO / "src" / "digitalmodel" / "riser_database" / "docs" / "agent-pack.md"
TESTS = REPO / "tests" / "riser_database"
RECORD = TESTS / "pack_citation_revisions.json"

_spec = importlib.util.spec_from_file_location(
    "pack_citation_revisions", REPO / "scripts" / "riser_database" / "pack_citation_revisions.py"
)
pcr = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(pcr)

_NODE = re.compile(r"`(?:(tests/riser_database/[A-Za-z0-9_]+\.py)::)?(test_[A-Za-z0-9_]+)`")
_CITE = re.compile(r"\[([A-Za-z0-9_./-]+):L(\d+)-L(\d+)\]")


def missing_nodes(text: str, tests_dir: Path) -> list[str]:
    """Return named test nodes in ``text`` with no matching ``def`` under ``tests_dir``."""
    missing = []
    for path, name in _NODE.findall(text):
        files = [tests_dir.parent.parent / path] if path else sorted(tests_dir.glob("test_*.py"))
        pattern = re.compile(rf"^def {re.escape(name)}\(", re.MULTILINE)
        if not any(f.is_file() and pattern.search(f.read_text(encoding="utf-8")) for f in files):
            missing.append(f"{path}::{name}" if path else name)
    return missing


def _record() -> dict:
    return json.loads(RECORD.read_text(encoding="utf-8"))


def test_pack_named_test_nodes_exist():
    text = PACK.read_text(encoding="utf-8")
    assert len(_NODE.findall(text)) >= 10  # the check must see the section-4/5 nodes
    assert missing_nodes(text, TESTS) == []


def test_pack_citations_resolve_at_their_own_revision():
    """#6729 after-merge read, point 1: the working-tree file is not the cited one."""
    text = PACK.read_text(encoding="utf-8")
    assert len(set(_CITE.findall(text))) >= 50
    assert pcr.bad_citations(text, _record()) == []


def test_pack_citation_record_covers_exactly_the_pack():
    text = PACK.read_text(encoding="utf-8")
    cited = {(rev, path) for _n, path, _a, _b, rev in pcr.pack_citations(text, pcr.pack_pin(text))}
    recorded = {(rev, path) for rev, entry in _record().items() for path in entry["files"]}
    assert recorded == cited, "rebuild: pack_citation_revisions.py --write"
    for rev, entry in _record().items():
        assert re.fullmatch(r"[0-9a-f]{40}", entry["commit"]) and entry["commit"].startswith(rev)


def test_pack_citation_record_matches_git_for_revisions_in_this_clone():
    """The record is pinned to immutable commits; recheck it wherever git has them."""
    present = [
        rev for rev in _record()
        if not subprocess.run(
            ["git", "cat-file", "-e", f"{rev}^{{commit}}"], cwd=REPO, capture_output=True
        ).returncode
    ]
    if not present:
        pytest.skip("no cited revision in this clone; the citation check above still ran")
    stale = [
        f"{path} at {rev[:9]}"
        for rev in present
        for path, entry in _record()[rev]["files"].items()
        if pcr.snapshot(rev, path, REPO) != entry
    ]
    assert stale == []


#: Pack rows that state the registry reconciliation criterion, and the test
#: that asserts it; the row's citation must cover that test at its revision.
_RECONCILIATION_ROWS = ("| RDB-07 |", "| Private stack-up registry |")
_STACKUP = "tests/riser_database/test_stackup_rig.py"
_RECONCILIATION_TEST = "test_registry_reconciliation_bidirectional"


def test_reconciliation_rows_cite_the_reconciliation_test_at_their_revision():
    """#6729 after-merge read, point 2: L237-L250 drops the test at the pin."""
    text = PACK.read_text(encoding="utf-8")
    pin = pcr.pack_pin(text)
    record = _record()
    wrong = []
    for marker in _RECONCILIATION_ROWS:
        rows = [ln for ln in text.splitlines() if ln.startswith(marker)]
        assert len(rows) == 1, f"{marker!r}: {len(rows)} pack rows"
        cites = [c for c in pcr.pack_citations(rows[0], pin) if c[1] == _STACKUP]
        assert cites, f"{marker!r}: no {_STACKUP} citation"
        for _n, path, start, end, rev in cites:
            span = record[rev]["files"][path]["defs"].get(_RECONCILIATION_TEST)
            if span is None or not (start <= span[0] and span[1] <= end):
                wrong.append(f"{marker} [L{start}-L{end}] at {rev[:9]}; test at {span}")
    assert wrong == []


def test_pack_routes_no_open_item_to_an_unfiled_issue():
    text = PACK.read_text(encoding="utf-8")
    assert re.findall(r".{0,60}issue pending.{0,20}", text) == []


def test_checkers_report_a_renamed_node_and_an_out_of_range_citation():
    text = (
        "`tests/riser_database/test_schema.py::test_no_such_node_2742` "
        "`test_loaded_public_table_counts` "
    )
    assert missing_nodes(text, TESTS) == [
        "tests/riser_database/test_schema.py::test_no_such_node_2742"
    ]


_PIN_X = "1" * 40
_REC = {
    _PIN_X: {"commit": _PIN_X, "files": {
        "a.py": {"lines": 213, "defs": {}},
        "gone.py": {"lines": None, "defs": {}},
        "empty.py": {"lines": 0, "defs": {}},
        "b.py": {"lines": 260, "defs": {}},
    }},
    "205ab782a": {"commit": "205ab782a" + "0" * 31, "files": {"b.py": {"lines": 250, "defs": {}}}},
}


@pytest.mark.parametrize(
    ("citation", "expected"),
    [
        ("[a.py:L1-L1]", []),
        ("[a.py:L213-L213]", []),  # last line
        ("[a.py:L1-L213]", []),
        ("[a.py:L213-L214]", ["[a.py:L213-L214] at 111111111: file has 213 lines"]),
        ("[a.py:L214-L214]", ["[a.py:L214-L214] at 111111111: file has 213 lines"]),
        ("[a.py:L0-L1]", ["[a.py:L0-L1] at 111111111: file has 213 lines"]),
        ("[a.py:L3-L2]", ["[a.py:L3-L2] at 111111111: file has 213 lines"]),
        # the marked revision decides, not the pin: 250 lines there
        ("[b.py:L237-L250] (main 205ab782a)", []),
        ("[b.py:L237-L260] (main 205ab782a)", ["[b.py:L237-L260] at 205ab782a: file has 250 lines"]),
        ("[b.py:L237-L260]", []),
        ("[gone.py:L1-L2]", ["[gone.py:L1-L2] at 111111111: file absent"]),
        ("[empty.py:L1-L1]", ["[empty.py:L1-L1] at 111111111: file has 0 lines"]),
        ("[new.py:L1-L2]", ["[new.py:L1-L2] at 111111111: not in the record; rebuild it"]),
        ("[a.py:L1-L2] (main cbf060eea)", ["[a.py:L1-L2] at cbf060eea: not in the record; rebuild it"]),
        ("no citation 2026-12-24 12:00", []),
    ],
)
def test_bad_citations_resolve_each_citation_at_its_own_revision(citation, expected):
    assert pcr.bad_citations(citation, _REC, pin=_PIN_X) == expected


@pytest.mark.parametrize("count", [math.nan, 213.0, "213", True, -1, [213]])
def test_bad_citations_report_a_record_count_that_is_not_a_count(count):
    rec = {_PIN_X: {"commit": _PIN_X, "files": {"a.py": {"lines": count, "defs": {}}}}}
    assert pcr.bad_citations("[a.py:L1-L1]", rec, pin=_PIN_X) == [
        f"[a.py:L1-L1] at 111111111: record line count {count!r} is not a count"
    ]


def test_bad_citations_accept_numpy_integer_counts():
    np = pytest.importorskip("numpy")
    for kind in (np.int64, np.int32, np.uint16):
        rec = {_PIN_X: {"commit": _PIN_X, "files": {"a.py": {"lines": kind(213), "defs": {}}}}}
        assert pcr.bad_citations("[a.py:L213-L213]", rec, pin=_PIN_X) == []
        assert pcr.bad_citations("[a.py:L1-L214]", rec, pin=_PIN_X) == [
            "[a.py:L1-L214] at 111111111: file has 213 lines"
        ]


def test_bad_citations_refuse_a_pack_without_a_pin_and_non_text():
    with pytest.raises(ValueError, match="Code revision"):
        pcr.bad_citations("[a.py:L1-L1]", _REC)
    for text in (math.nan, None):
        with pytest.raises(TypeError):
            pcr.bad_citations(text, _REC, pin=_PIN_X)
    assert pcr.bad_citations("", {}, pin=_PIN_X) == []


# --- Citations resolve at the revision the pack names (#6898 after-merge read) ---
#
# The pack's rule (header): a citation followed by ``(main <sha>)`` was checked
# at that revision; every other citation keeps the code pin. Being inside the
# working-tree file (above) is not enough: #6898 wrote head line numbers with
# no marker, so at the pin they pointed at unrelated code or past the end.

_PIN = re.compile(r"^\| Code revision \| `([0-9a-f]{40})` \|$", re.MULTILINE)
_MARKED_CITE = re.compile(
    r"\[([A-Za-z0-9_./-]+):L(\d+)-L(\d+)\](?:\s*\(main ([0-9a-f]{7,40})\))?"
)
_LOADER = "src/digitalmodel/riser_database/loader.py"
_LABEL = re.compile(r"^\| (S\d\d) `loader\.py:(\d+)(?:–\d+)?`(?: \(main ([0-9a-f]{7,40})\))? \|")

#: Pack rows whose loader.py citations #6898 wrote or moved. Each cited range
#: has its own check (#6984 after-merge read, point 1): joining a row's ranges
#: let a range pointing at unrelated code pass when another range held the
#: anchors. Per range: ``(rule, def, anchors)``. ``rule`` is checked against the
#: committed record, so it runs in CI: ``"head"`` means the top-level ``def``
#: starts inside the range, ``"in"`` that the range lies inside that ``def``.
#: The anchors are code the range must hold, read through git (full clones).
_ROW_RANGES = {
    "No geometry applicability envelope": {
        (50, 71): ("head", "_opt_float", ["_DECIMAL_TEXT = re.compile", "_DECIMAL_TEXT.fullmatch"]),
        (183, 214): ("head", "_load_table", ["def _load_table", "_opt_float("]),
        (282, 289): ("in", "RiserDatabase", ["def _lookup", "unknown key"]),
    },
    "| Manifest |": {
        (98, 111): ("head", "_manifest_rows", ["def _manifest_rows"]),
        (331, 359): ("in", "RiserDatabase", ["_UniqueKeyLoader(manifest_raw", "_manifest_rows(manifest"]),
    },
    "| Configuration numeric cells |": {
        (50, 71): ("head", "_opt_float", ["_DECIMAL_TEXT.fullmatch", "validate.finite"]),
        (200, 209): ("in", "_load_table", ["record[column] = _opt_float("]),
    },
    "| S25 ": {
        (73, 95): ("head", "_UniqueKeyLoader", ["class _UniqueKeyLoader", "def _unique_mapping"]),
        (331, 342): ("in", "RiserDatabase", ["_UniqueKeyLoader(manifest_raw", "malformed manifest"]),
    },
    "| S02 ": {
        (49, 57): ("head", "_opt_float", ["def _opt_float", 'if value == "":', "return None"]),
        (57, 60): ("head", "_opt_float", ["def _opt_float", 'if value == "":', "return None"]),
    },
    "| S03 ": {
        (50, 71): ("head", "_opt_float", ["_DECIMAL_TEXT.fullmatch", "validate.finite"]),
    },
    "| S04 ": {
        (98, 111): ("head", "_manifest_rows", ["def _manifest_rows", "at least 1"]),
        (298, 302): ("in", "_load_table", ["len(rows) != expected_rows", "manifest rows {expected_rows}"]),
    },
}
#: Site label ``loader.py:N`` must name a line holding this code at its revision.
_LABEL_ANCHORS = {
    "S02": 'if value == "":',
    "S03": "_DECIMAL_TEXT.fullmatch",
    "S04": "len(rows) != expected_rows",
    "S25": "_UniqueKeyLoader(manifest_raw",
}


def cited_ranges(line: str, pin: str) -> list[tuple[str, int, int, str]]:
    """``(path, start, end, revision)`` per citation; unmarked ones get ``pin``."""
    return [
        (path, int(a), int(b), rev or pin)
        for path, a, b, rev in _MARKED_CITE.findall(line)
    ]


def _git_lines(rev: str, path: str) -> list[str] | None:
    """The file at ``rev``, or ``None`` when the file is absent there."""
    probe = subprocess.run(
        ["git", "cat-file", "-e", f"{rev}^{{commit}}"], cwd=REPO, capture_output=True
    )
    if probe.returncode:
        pytest.skip(f"revision {rev[:9]} is not in this clone (shallow checkout)")
    shown = subprocess.run(
        ["git", "show", f"{rev}:{path}"], cwd=REPO, capture_output=True
    )
    if shown.returncode:
        return None
    return shown.stdout.decode("utf-8").splitlines()


def test_pack_marker_rule_attaches_only_the_adjacent_revision():
    pin = "1" * 40
    line = (
        "x [a.py:L1-L2] (main cbf060eea) [a.py:L3-L4] [b.py:L5-L5]  (main "
        + "f" * 40
        + ") [c.py:L6-L7] text (main 205ab782a) [d.py:L0-L0] (main xyz)"
    )
    assert cited_ranges(line, pin) == [
        ("a.py", 1, 2, "cbf060eea"),
        ("a.py", 3, 4, pin),
        ("b.py", 5, 5, "f" * 40),
        ("c.py", 6, 7, pin),  # a marker after other text does not attach
        ("d.py", 0, 0, pin),  # "xyz" is not a revision
    ]
    assert cited_ranges("no citation here", pin) == []
    assert _LABEL.match("| S04 `loader.py:298` (main cbf060eea) | x").groups() == (
        "S04", "298", "cbf060eea"
    )
    assert _LABEL.match("| S02 `loader.py:50–51` | x").groups() == ("S02", "50", None)


def _whole(name: str, value: object) -> int:
    """A whole number of at least 1, checked by ``validate.positive``."""
    number = validate.positive(name, value)
    if not number.is_integer():
        raise ValueError(f"{name} must be a whole number, got {value!r}")
    return int(number)


def def_span_mismatch(
    defs: Mapping, start: object, end: object, rule: str, name: str
) -> str | None:
    """Why ``[start, end]`` breaks ``rule`` for top-level ``def`` ``name``; ``None`` if it holds.

    Accepted domain: ``start``, ``end`` and each bound of ``defs[name]`` are whole
    numbers of at least 1 (Python or NumPy integers, or integral floats) with
    ``start <= end``; ``rule`` is ``"head"`` or ``"in"``; ``defs`` maps names to
    ``[first, last]``. Booleans, NaN, None, timedelta, datetime, complex, masked
    and text values are refused by ``validate.positive`` with ``TypeError`` or
    ``ValueError``. A name missing from ``defs`` is reported, not raised.
    """
    if rule not in ("head", "in"):
        raise ValueError(f"rule must be 'head' or 'in', got {rule!r}")
    if not isinstance(defs, Mapping):
        raise TypeError(f"defs must be a mapping, got {type(defs).__name__}")
    lo, hi = _whole("start", start), _whole("end", end)
    if lo > hi:
        raise ValueError(f"start {lo} is after end {hi}")
    span = defs.get(name)
    if span is None:
        return f"no top-level def {name!r}"
    if isinstance(span, (str, bytes)) or len(span) != 2:
        raise TypeError(f"def span must be [first, last], got {span!r}")
    first, last = _whole(f"{name} first", span[0]), _whole(f"{name} last", span[1])
    if first > last:
        raise ValueError(f"{name} span {first}-{last} is reversed")
    if rule == "head" and not lo <= first <= hi:
        return f"def {name} starts at L{first}, outside L{lo}-L{hi}"
    if rule == "in" and not (first <= lo and hi <= last):
        return f"L{lo}-L{hi} is not inside def {name} L{first}-L{last}"
    return None


def _6898_rows(text: str, pin: str) -> list[tuple[str, int, int, str, tuple]]:
    """``(row, start, end, revision, check)`` per loader.py citation of the 6898 rows."""
    lines = text.splitlines()
    found = []
    for marker, ranges in _ROW_RANGES.items():
        rows = [ln for ln in lines if ln.startswith(marker)]
        assert len(rows) == 1, f"{marker!r}: {len(rows)} pack rows"
        cites = [c for c in cited_ranges(rows[0], pin) if c[0] == _LOADER]
        assert sorted((a, b) for _p, a, b, _r in cites) == sorted(ranges), (
            f"{marker!r}: cited loader.py ranges differ from _ROW_RANGES; give each its own check"
        )
        found += [(marker, a, b, rev, ranges[(a, b)]) for _p, a, b, rev in cites]
    return found


def record_mismatches(text: str, record: Mapping) -> list[str]:
    """6898-row loader.py ranges whose ``def`` rule fails at their revision in ``record``."""
    pin = pcr.pack_pin(text)
    wrong = []
    for marker, start, end, rev, (rule, name, _anchors) in _6898_rows(text, pin):
        entry = record.get(rev, {}).get("files", {}).get(_LOADER)
        if entry is None:
            wrong.append(f"{marker} [L{start}-L{end}] at {rev[:9]}: not in the record; rebuild it")
            continue
        why = def_span_mismatch(entry["defs"], start, end, rule, name)
        if why:
            wrong.append(f"{marker} [L{start}-L{end}] at {rev[:9]}: {why}")
    return wrong


def test_6898_loader_citations_hold_their_def_at_the_cited_revision_from_the_record():
    """Each range on its own, from the committed record, so it runs in shallow CI clones."""
    assert record_mismatches(PACK.read_text(encoding="utf-8"), _record()) == []


_S02_MARKED = "[src/digitalmodel/riser_database/loader.py:L57-L60] (main cbf060eea)"


def test_6984_a_range_read_at_the_wrong_revision_fails_beside_a_correct_range():
    """#6984 after-merge read, point 1: drop S02's L57-L60 marker; L49-L57 still holds the anchors."""
    text = PACK.read_text(encoding="utf-8")
    assert text.count(_S02_MARKED) == 1
    mutant = text.replace(_S02_MARKED, "[src/digitalmodel/riser_database/loader.py:L57-L60]")
    assert record_mismatches(mutant, _record()) == [
        "| S02  [L57-L60] at 1dba289c5: def _opt_float starts at L49, outside L57-L60"
    ]


@pytest.mark.parametrize(
    ("start", "end", "rule", "expected"),
    [
        (57, 60, "head", None),
        (49, 57, "head", None),  # last line
        (58, 60, "head", "def f starts at L57, outside L58-L60"),
        (50, 56, "head", "def f starts at L57, outside L50-L56"),
        (57, 70, "in", None),
        (56, 70, "in", "L56-L70 is not inside def f L57-L70"),
        (57, 71, "in", "L57-L71 is not inside def f L57-L70"),
    ],
)
def test_def_span_mismatch_bounds(start, end, rule, expected):
    assert def_span_mismatch({"f": [57, 70]}, start, end, rule, "f") == expected


def test_def_span_mismatch_reports_a_missing_def_and_takes_numpy_integers():
    np = pytest.importorskip("numpy")
    assert def_span_mismatch({}, 1, 2, "head", "f") == "no top-level def 'f'"
    for kind in (np.int64, np.int32, np.uint16):
        assert def_span_mismatch({"f": [kind(57), kind(70)]}, kind(57), kind(60), "head", "f") is None
        assert def_span_mismatch({"f": [kind(57), kind(70)]}, kind(58), kind(60), "head", "f") == (
            "def f starts at L57, outside L58-L60"
        )
    assert def_span_mismatch({"f": [57.0, 70.0]}, 57.0, 60.0, "in", "f") is None


def _bad_values():
    np = pytest.importorskip("numpy")
    import datetime

    return [
        True, np.bool_(True), math.nan, math.inf, None, np.timedelta64(5), np.datetime64("2026-12-24"),
        datetime.timedelta(days=1), datetime.date(2026, 12, 24), 1 + 0j, "57", "L57", np.ma.masked,
        np.ma.array(57, mask=True), 0, -1, 57.5,
    ]


@pytest.mark.parametrize("slot", ["start", "end", "first", "last"])
def test_def_span_mismatch_refuses_a_value_that_is_not_a_line_number(slot):
    for bad in _bad_values():
        args = {"start": 57, "end": 60, "first": 57, "last": 70, slot: bad}
        with pytest.raises((TypeError, ValueError)):
            def_span_mismatch(
                {"f": [args["first"], args["last"]]}, args["start"], args["end"], "head", "f"
            )


def test_def_span_mismatch_refuses_malformed_spans_rules_and_records():
    with pytest.raises(ValueError, match="after end"):
        def_span_mismatch({"f": [1, 2]}, 3, 2, "head", "f")
    with pytest.raises(ValueError, match="reversed"):
        def_span_mismatch({"f": [9, 2]}, 1, 2, "head", "f")
    for span in ([1], [1, 2, 3], "12", b"12"):
        with pytest.raises(TypeError):
            def_span_mismatch({"f": span}, 1, 2, "head", "f")
    for rule in ("HEAD", "", None, True):
        with pytest.raises(ValueError, match="rule"):
            def_span_mismatch({"f": [1, 2]}, 1, 2, rule, "f")
    for defs in (None, math.nan, [["f", [1, 2]]]):
        with pytest.raises(TypeError, match="mapping"):
            def_span_mismatch(defs, 1, 2, "head", "f")


def test_record_mismatches_report_a_loader_file_missing_from_the_record():
    text = PACK.read_text(encoding="utf-8")
    wrong = record_mismatches(text, {})
    assert len(wrong) == sum(len(r) for r in _ROW_RANGES.values())
    assert all(w.endswith("not in the record; rebuild it") for w in wrong)


def test_6898_loader_citations_hold_their_code_at_the_cited_revision():
    text = PACK.read_text(encoding="utf-8")
    pin = _PIN.search(text).group(1)
    lines = text.splitlines()
    wrong = []
    for marker, start, end, rev, (_rule, _name, anchors) in _6898_rows(text, pin):
        source = _git_lines(rev, _LOADER)
        if source is None or not 1 <= start <= end <= len(source):
            n = "absent" if source is None else f"{len(source)} lines"
            wrong.append(f"{marker} [L{start}-L{end}] at {rev[:9]}: file {n}")
            continue
        cited = "\n".join(source[start - 1 : end])
        wrong += [
            f"{marker} [L{start}-L{end}] at {rev[:9]} lacks {a!r}" for a in anchors if a not in cited
        ]
    for site, anchor in _LABEL_ANCHORS.items():
        label = [m for m in map(_LABEL.match, lines) if m and m.group(1) == site]
        assert len(label) == 1, f"{site}: {len(label)} labels"
        _site, number, rev = label[0].groups()
        source = _git_lines(rev or pin, _LOADER)
        n = int(number)
        if source is None or not 1 <= n <= len(source) or anchor not in source[n - 1]:
            wrong.append(f"{site} label loader.py:{n} at {(rev or pin)[:9]} lacks {anchor!r}")
    assert wrong == []


#: Pack citations #6837 added for the private-read recorder, and the code each
#: cited range must hold at its cited revision (the files are absent at the pin).
_6837_ANCHORS = {
    ("tests/riser_database/conftest.py", 1, 15): ['"""Record every private reference file'],
    ("tests/riser_database/conftest.py", 53, 168): [
        "class PrivateReadRecord", "def pytest_sessionfinish", "def pytest_terminal_summary",
    ],
    ("tests/riser_database/test_private_read_record.py", 1, 5): [
        '"""#6726: in-context runs record a digest',
    ],
}


def test_6837_recorder_citations_hold_their_code_at_the_cited_revision():
    text = PACK.read_text(encoding="utf-8")
    pin = _PIN.search(text).group(1)
    cites = [
        c for line in text.splitlines() for c in cited_ranges(line, pin)
        if c[0] in {path for path, _a, _b in _6837_ANCHORS}
    ]
    assert sorted(c[:3] for c in cites) == sorted(_6837_ANCHORS)
    wrong = []
    for path, start, end, rev in cites:
        source = _git_lines(rev, path)
        if source is None or not 1 <= start <= end <= len(source):
            n = "absent" if source is None else f"{len(source)} lines"
            wrong.append(f"{path}:L{start}-L{end} at {rev[:9]}: file {n}")
            continue
        cited = "\n".join(source[start - 1 : end])
        wrong += [
            f"{path}:L{start}-L{end} at {rev[:9]} lacks {a!r}"
            for a in _6837_ANCHORS[(path, start, end)] if a not in cited
        ]
    assert wrong == []


# --- #7205 after-merge read ---------------------------------------------------
#
# Point 1: ``git show <rev>:<dir>`` exits 0 and prints the tree listing, so a
# citation cut short at a directory was recorded with the listing's line count
# and passed RDB-11. Only a blob is a file. These run on a throwaway repository,
# so they need no history and run in CI.


def _git_repo(root: Path) -> str:
    """A one-commit repository with a three-line ``pkg/a.py``; returns the sha."""
    def git(*args):
        return subprocess.run(
            ["git", *args], cwd=root, capture_output=True, check=True, text=True
        ).stdout.strip()

    git("init", "-q")
    (root / "pkg").mkdir()
    (root / "pkg" / "a.py").write_text("def f():\n    return 1\n\n", encoding="utf-8")
    (root / "pkg" / "b.txt").write_text("x\n", encoding="utf-8")
    git("add", "pkg")
    git("-c", "user.name=t", "-c", "user.email=t@example.invalid", "commit", "-qm", "t")
    return git("rev-parse", "HEAD")


@pytest.fixture
def tiny_repo(tmp_path):
    return tmp_path, _git_repo(tmp_path)


def test_7205_snapshot_counts_a_blob_and_refuses_a_tree(tiny_repo):
    root, sha = tiny_repo
    assert pcr.snapshot(sha, "pkg/a.py", root) == {"lines": 3, "defs": {"f": [1, 2]}}
    assert pcr.snapshot(sha, "./pkg/a.py", root)["lines"] == 3
    assert pcr.snapshot(sha[:9], "pkg/b.txt", root) == {"lines": 1, "defs": {}}
    for tree in ("pkg", "pkg/", "./pkg", ".", "./"):
        assert pcr.snapshot(sha, tree, root) == {"lines": None, "defs": {}}, tree
    for gone in ("pkg/none.py", "../x.py", "pkg/a.py/"):
        assert pcr.snapshot(sha, gone, root) == {"lines": None, "defs": {}}, gone
    with pytest.raises(LookupError):
        pcr.snapshot("0" * 40, "pkg/a.py", root)


def test_7205_a_citation_to_a_directory_is_reported_as_absent(tiny_repo):
    root, sha = tiny_repo
    text = f"| Code revision | `{sha}` |\n[pkg:L1-L1] [pkg/:L1-L1] [pkg/a.py:L1-L3]\n"
    record = pcr.build(text, root)
    assert pcr.bad_citations(text, record) == [
        f"[pkg/:L1-L1] at {sha[:9]}: file absent",
        f"[pkg:L1-L1] at {sha[:9]}: file absent",
    ]


def _not_text():
    np = pytest.importorskip("numpy")
    import datetime

    return [
        None, True, False, np.bool_(True), math.nan, 1, np.int64(1), np.timedelta64(5),
        np.datetime64("2026-12-24"), datetime.timedelta(days=1), datetime.date(2026, 12, 24),
        1 + 0j, b"pkg/a.py", np.ma.masked, ["pkg/a.py"],
    ]


def test_7205_snapshot_refuses_a_revision_or_path_that_is_not_text(tiny_repo):
    root, sha = tiny_repo
    for bad in _not_text():
        with pytest.raises(TypeError):
            pcr.snapshot(bad, "pkg/a.py", root)
        with pytest.raises(TypeError):
            pcr.snapshot(sha, bad, root)


@pytest.mark.parametrize(
    "rev", ["", "HEAD", "main", "ABCDEF1", "abcdef", "a" * 41, "abc def1", f"{'a' * 7}\n"]
)
def test_7205_snapshot_refuses_a_malformed_revision(tiny_repo, rev):
    root, _sha = tiny_repo
    with pytest.raises(ValueError, match="revision"):
        pcr.snapshot(rev, "pkg/a.py", root)


@pytest.mark.parametrize("path", ["", "a b.py", "pkg/a.py\n", "pkg\\a.py", "pkg/a.py:L1", "~/x"])
def test_7205_snapshot_refuses_a_malformed_path(tiny_repo, path):
    root, sha = tiny_repo
    with pytest.raises(ValueError, match="path"):
        pcr.snapshot(sha, path, root)


# Point 2: seven getters.py citations in S05 and S12-S17 were written at the
# revision that added the code (31ec08556, 89cff93dd) with no marker, so at the
# pin they pointed at other getters; the range check alone passed them. Each
# range and each ``getters.py:N`` site label must hold its ``def`` at the
# revision it is read at, from the record (runs in CI).

_GETTERS = "src/digitalmodel/riser_database/getters.py"
_GETTERS_LABEL = re.compile(
    r"^\| (S\d\d) `getters\.py:(\d+)`(?: \(main ([0-9a-f]{7,40})\))? \|"
)
#: Row -> ``{(start, end): (rule, def)}`` for its getters.py ranges, and the
#: ``def`` its site label must fall inside (``None``: a module constant, checked
#: through git below).
_GETTERS_ROWS = {
    "S05": ({(124, 163): ("head", "get_riser_dff")}, None),
    "S12": ({(165, 171): ("in", "get_riser_dff")}, "get_riser_dff"),
    "S13": ({(197, 199): ("in", "get_riser_scf")}, "get_riser_scf"),
    "S14": ({(222, 224): ("in", "get_tension_weight_factor")}, "get_tension_weight_factor"),
    "S15": ({(248, 250): ("in", "get_buoyancy_tension_factor")}, "get_buoyancy_tension_factor"),
    "S16": ({(272, 275): ("in", "get_von_mises_design_factor")}, "get_von_mises_design_factor"),
    "S17": ({(307, 309): ("in", "get_flexjoint_angle_limit")}, "get_flexjoint_angle_limit"),
}
#: Code each row's label line and ranges must hold at their revision (full clones).
_GETTERS_ANCHORS = {
    "S05": "RISER_DFF_DEFAULT: Final[float] = 10.0",
    "S12": "if override is not None:",
    "S13": '_v.positive("scf override"',
    "S14": '_v.positive("f_wt override"',
    "S15": '_v.in_range("f_bt override"',
    "S16": "value = _v.in_range(",
    "S17": '_v.in_range("angle override"',
}


def _getters_rows(text: str, pin: str) -> list[tuple[str, int, int, str, str, str | None]]:
    """``(row, start, end, revision, rule, def)`` per getters.py range and label."""
    found = []
    for row, (ranges, label_def) in _GETTERS_ROWS.items():
        lines = [ln for ln in text.splitlines() if ln.startswith(f"| {row} ")]
        assert len(lines) == 1, f"{row}: {len(lines)} pack rows"
        cites = [c for c in cited_ranges(lines[0], pin) if c[0] == _GETTERS]
        assert sorted((a, b) for _p, a, b, _r in cites) == sorted(ranges), (
            f"{row}: cited getters.py ranges differ from _GETTERS_ROWS"
        )
        found += [(row, a, b, rev, *ranges[(a, b)]) for _p, a, b, rev in cites]
        label = _GETTERS_LABEL.match(lines[0])
        assert label, f"{row}: no `getters.py:N` site label"
        n = int(label.group(2))
        found.append((f"{row} label", n, n, label.group(3) or pin, "in", label_def))
    return found


def getters_mismatches(text: str, record: Mapping) -> list[str]:
    """S05/S12-S17 getters.py ranges and labels whose ``def`` rule fails at their revision."""
    wrong = []
    for row, start, end, rev, rule, name in _getters_rows(text, pcr.pack_pin(text)):
        entry = record.get(rev, {}).get("files", {}).get(_GETTERS)
        if entry is None:
            wrong.append(f"{row} [L{start}-L{end}] at {rev[:9]}: not in the record; rebuild it")
        elif name is not None and (why := def_span_mismatch(entry["defs"], start, end, rule, name)):
            wrong.append(f"{row} [L{start}-L{end}] at {rev[:9]}: {why}")
    return wrong


def test_7205_getters_rows_hold_their_def_at_their_revision_from_the_record():
    assert getters_mismatches(PACK.read_text(encoding="utf-8"), _record()) == []


def test_7205_an_unmarked_getters_range_fails_at_the_pin():
    """Drop S13's marker: L197-L199 at the pin is the f_bt signature, not get_riser_scf."""
    text = PACK.read_text(encoding="utf-8")
    marked = f"[{_GETTERS}:L197-L199] (main 89cff93dd)"
    lines = text.splitlines()
    i = next(i for i, ln in enumerate(lines) if ln.startswith("| S13 "))
    assert lines[i].count(marked) == 1
    lines[i] = lines[i].replace(marked, f"[{_GETTERS}:L197-L199]")
    mutant = "\n".join(lines)
    assert getters_mismatches(mutant, _record()) == [
        "S13 [L197-L199] at 1dba289c5: L197-L199 is not inside def get_riser_scf L144-L169"
    ]


def test_7205_getters_rows_hold_their_code_at_their_revision():
    text = PACK.read_text(encoding="utf-8")
    pin = pcr.pack_pin(text)
    wrong = []
    for row, start, end, rev, _rule, _name in _getters_rows(text, pin):
        anchor = _GETTERS_ANCHORS[row.split()[0]]
        if row.startswith("S05") and not row.endswith("label"):
            anchor = "def get_riser_dff("
        source = _git_lines(rev, _GETTERS)
        if source is None or not 1 <= start <= end <= len(source):
            wrong.append(f"{row} [L{start}-L{end}] at {rev[:9]}: out of the file")
        elif anchor not in "\n".join(source[start - 1 : end]):
            wrong.append(f"{row} [L{start}-L{end}] at {rev[:9]} lacks {anchor!r}")
    assert wrong == []


# --- Getter override rows S13-S17 (#6860 after-merge read) ---
#
# #6860 rewrote S13-S17 with main's getters.py line numbers and test names but
# no ``(main <sha>)`` marker, so at the pin 1dba289c5 they pointed at getter
# signatures, docstrings and blank lines, and at tests that did not exist yet.

_GETTER_LABEL = re.compile(
    r"^\| (S\d\d) `getters\.py:(\d+)`(?: \(main ([0-9a-f]{7,40})\))? \|"
)
_MARKED_NODE = re.compile(
    r"`(tests/riser_database/[A-Za-z0-9_]+\.py)::(test_[A-Za-z0-9_]+)`"
    r"(?:\s*\(main ([0-9a-f]{7,40})\))?"
)
_DECLARED_SHA = re.compile(r"`main ([0-9a-f]{7,40})`")


def _declared(text: str) -> set[str]:
    """Revisions named in the pack's ``Accuracy update`` lines."""
    return {
        sha
        for ln in text.splitlines()
        if ln.startswith("Accuracy update")
        for sha in _DECLARED_SHA.findall(ln)
    }

#: Each row's cited getters.py lines, and its site label line, must hold the
#: override check it describes at the cited revision.
_GETTER_ROWS = {
    "S13": 'value = _v.positive("scf override", override)',
    "S14": 'value = _v.positive("f_wt override", override)',
    "S15": 'value = _v.in_range("f_bt override", override, 0.0, 1.0',
    "S16": '"design factor override", override, 0.0, 1.0, low_inclusive=False',
    "S17": 'value = _v.in_range("angle override", override, 0.0, 90.0',
}
#: The site label names the first line of the call.
_GETTER_LABEL_ANCHORS = {**_GETTER_ROWS, "S16": "value = _v.in_range("}


def _getter_row(lines: list[str], site: str) -> str:
    rows = [ln for ln in lines if ln.startswith(f"| {site} ")]
    assert len(rows) == 1, f"{site}: {len(rows)} pack rows"
    return rows[0]


def test_getter_override_rows_mark_every_citation_label_and_node():
    """Static half: needs no git history, so it also runs in a shallow clone."""
    text = PACK.read_text(encoding="utf-8")
    lines = text.splitlines()
    declared = _declared(text)
    unmarked = []
    for site in _GETTER_ROWS:
        row = _getter_row(lines, site)
        label = _GETTER_LABEL.match(row)
        assert label, f"{site}: no getters.py site label"
        cites = [c for c in _MARKED_CITE.findall(row) if c[0] == _GETTERS]
        nodes = _MARKED_NODE.findall(row)
        assert cites and nodes, f"{site}: no getters.py citation or test node"
        revs = [label.group(3)] + [c[3] for c in cites] + [n[2] for n in nodes]
        unmarked += [f"{site} item {i}" for i, rev in enumerate(revs) if not rev]
        unmarked += [f"{site} {rev} undeclared" for rev in revs if rev and rev not in declared]
    assert unmarked == []


def test_every_revision_marker_in_the_pack_is_declared():
    text = PACK.read_text(encoding="utf-8")
    used = set(re.findall(r"\(main ([0-9a-f]{7,40})\)", text))
    assert used <= _declared(text)


def test_getter_override_rows_hold_their_code_at_the_cited_revision():
    text = PACK.read_text(encoding="utf-8")
    pin = _PIN.search(text).group(1)
    lines = text.splitlines()
    wrong = []
    for site, anchor in _GETTER_ROWS.items():
        row = _getter_row(lines, site)
        for path, start, end, rev in cited_ranges(row, pin):
            if path != _GETTERS:
                continue
            source = _git_lines(rev, path)
            if source is None or not 1 <= start <= end <= len(source):
                wrong.append(f"{site} [L{start}-L{end}] at {rev[:9]}: out of file")
            elif anchor not in "\n".join(source[start - 1 : end]):
                wrong.append(f"{site} [L{start}-L{end}] at {rev[:9]} lacks {anchor!r}")
        _site, number, rev = _GETTER_LABEL.match(row).groups()
        source = _git_lines(rev or pin, _GETTERS)
        n = int(number)
        want = _GETTER_LABEL_ANCHORS[site]
        if source is None or not 1 <= n <= len(source) or want not in source[n - 1]:
            wrong.append(f"{site} label getters.py:{n} at {(rev or pin)[:9]} lacks {want!r}")
        for path, name, node_rev in _MARKED_NODE.findall(row):
            source = _git_lines(node_rev or pin, path)
            if source is None or f"def {name}(" not in "\n".join(source):
                wrong.append(f"{site} node {name} absent at {(node_rev or pin)[:9]}")
    for path, start, end, rev in _inputs_cites(lines, pin):
        source = _git_lines(rev, path)
        anchor = _INPUTS_ANCHORS[(start, end)]
        if source is None or not 1 <= start <= end <= len(source):
            wrong.append(f"Inputs [L{start}-L{end}] at {rev[:9]}: out of file")
        elif anchor not in "\n".join(source[start - 1 : end]):
            wrong.append(f"Inputs [L{start}-L{end}] at {rev[:9]} lacks {anchor!r}")
    assert wrong == []


# --- #7202 round 2: the Inputs row, and a record check that runs in shallow CI ---

#: Marked getters.py ranges of the Inputs ``Getter `override``` row, and the
#: override check each must hold at its marked revision.
_INPUTS_ROW = "| Getter `override`"
_INPUTS_ANCHORS = {(197, 199): _GETTER_ROWS["S13"], (307, 309): _GETTER_ROWS["S17"]}
#: The top-level def each S13-S17 label and range, and each marked Inputs range, sits in.
_GETTER_DEFS = {
    "S13": "get_riser_scf",
    "S14": "get_tension_weight_factor",
    "S15": "get_buoyancy_tension_factor",
    "S16": "get_von_mises_design_factor",
    "S17": "get_flexjoint_angle_limit",
}
_INPUTS_DEFS = {(197, 199): "get_riser_scf", (307, 309): "get_flexjoint_angle_limit"}


def _inputs_cites(lines: list[str], pin: str) -> list[tuple[str, int, int, str]]:
    """The Inputs row's getters.py citations that carry a revision marker.

    A dropped marker leaves the range at the pin, so the set no longer matches.
    """
    rows = [ln for ln in lines if ln.startswith(_INPUTS_ROW)]
    assert len(rows) == 1, f"{_INPUTS_ROW!r}: {len(rows)} pack rows"
    cites = [c for c in cited_ranges(rows[0], pin) if c[0] == _GETTERS and c[3] != pin]
    assert sorted((a, b) for _p, a, b, _r in cites) == sorted(_INPUTS_ANCHORS), (
        f"{_INPUTS_ROW!r}: marked getters.py ranges differ from _INPUTS_ANCHORS"
    )
    return cites


def getter_record_mismatches(text: str, record: Mapping) -> list[str]:
    """S13-S17 labels and ranges, and marked Inputs ranges, outside their getter's def.

    Reads the def spans from the committed record, so it needs no git history.
    """
    pin = pcr.pack_pin(text)
    lines = text.splitlines()
    checks = []
    for site, name in _GETTER_DEFS.items():
        row = _getter_row(lines, site)
        label = _GETTER_LABEL.match(row)
        assert label, f"{site}: no getters.py site label"
        n = int(label.group(2))
        checks.append((f"{site} label", n, n, label.group(3) or pin, name))
        checks += [(site, a, b, r, name) for p, a, b, r in cited_ranges(row, pin) if p == _GETTERS]
    checks += [("Inputs", a, b, r, _INPUTS_DEFS[(a, b)]) for _p, a, b, r in _inputs_cites(lines, pin)]
    wrong = []
    for where, start, end, rev, name in checks:
        entry = record.get(rev, {}).get("files", {}).get(_GETTERS)
        if entry is None:
            wrong.append(f"{where} [L{start}-L{end}] at {rev[:9]}: not in the record; rebuild it")
            continue
        why = def_span_mismatch(entry["defs"], start, end, "in", name)
        if why:
            wrong.append(f"{where} [L{start}-L{end}] at {rev[:9]}: {why}")
    return wrong


def test_getter_rows_sit_inside_their_getter_at_the_cited_revision_from_the_record():
    """Runs in shallow CI clones, where the git anchor test above skips."""
    assert getter_record_mismatches(PACK.read_text(encoding="utf-8"), _record()) == []


def test_getter_record_check_reports_a_label_moved_out_of_its_getter():
    text = PACK.read_text(encoding="utf-8")
    old = "| S14 `getters.py:223` (main 89cff93dd) |"
    assert text.count(old) == 1
    mutant = text.replace(old, "| S14 `getters.py:233` (main 89cff93dd) |")
    assert getter_record_mismatches(mutant, _record()) == [
        "S14 label [L233-L233] at 89cff93dd: "
        "L233-L233 is not inside def get_tension_weight_factor L209-L231"
    ]


def test_getter_record_check_reports_a_dropped_inputs_marker():
    text = PACK.read_text(encoding="utf-8")
    lines = text.splitlines()
    i = next(i for i, ln in enumerate(lines) if ln.startswith(_INPUTS_ROW))
    old = "[src/digitalmodel/riser_database/getters.py:L307-L309] (main 89cff93dd)"
    assert lines[i].count(old) == 1
    lines[i] = lines[i].replace(old, "[src/digitalmodel/riser_database/getters.py:L307-L309]")
    mutant = "\n".join(lines)
    with pytest.raises(AssertionError, match="marked getters.py ranges differ"):
        getter_record_mismatches(mutant, _record())
