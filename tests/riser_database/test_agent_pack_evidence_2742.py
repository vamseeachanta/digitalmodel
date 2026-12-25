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
from pathlib import Path

import pytest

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

#: Pack rows whose loader.py citations #6898 wrote or moved, and the code each
#: row's cited lines must hold at the cited revision (all anchors, in any range).
_ROW_ANCHORS = {
    "No geometry applicability envelope": ["_DECIMAL_TEXT.fullmatch", "def _lookup"],
    "| Manifest |": ["def _manifest_rows", "_manifest_rows(manifest"],
    "| Configuration numeric cells |": ["_DECIMAL_TEXT.fullmatch", "validate.finite"],
    "| S25 ": ["class _UniqueKeyLoader", "_UniqueKeyLoader(manifest_raw"],
    "| S02 ": ['if value == "":', "return None"],
    "| S03 ": ["_DECIMAL_TEXT.fullmatch", "validate.finite"],
    "| S04 ": ["def _manifest_rows", "manifest rows {expected_rows}"],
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


def test_6898_loader_citations_hold_their_code_at_the_cited_revision():
    text = PACK.read_text(encoding="utf-8")
    pin = _PIN.search(text).group(1)
    lines = text.splitlines()
    wrong = []
    for marker, anchors in _ROW_ANCHORS.items():
        rows = [ln for ln in lines if ln.startswith(marker)]
        assert len(rows) == 1, f"{marker!r}: {len(rows)} pack rows"
        cites = [c for c in cited_ranges(rows[0], pin) if c[0] == _LOADER]
        assert cites, f"{marker!r}: no loader.py citation"
        cited_text = []
        for path, start, end, rev in cites:
            source = _git_lines(rev, path)
            if source is None or not 1 <= start <= end <= len(source):
                n = "absent" if source is None else f"{len(source)} lines"
                wrong.append(f"{marker} [L{start}-L{end}] at {rev[:9]}: file {n}")
                continue
            cited_text.extend(source[start - 1 : end])
        joined = "\n".join(cited_text)
        wrong += [f"{marker} lacks {a!r}" for a in anchors if a not in joined]
    for site, anchor in _LABEL_ANCHORS.items():
        label = [m for m in map(_LABEL.match, lines) if m and m.group(1) == site]
        assert len(label) == 1, f"{site}: {len(label)} labels"
        _site, number, rev = label[0].groups()
        source = _git_lines(rev or pin, _LOADER)
        n = int(number)
        if source is None or n > len(source) or anchor not in source[n - 1]:
            wrong.append(f"{site} label loader.py:{n} at {(rev or pin)[:9]} lacks {anchor!r}")
    assert wrong == []


# --- Getter override rows S13-S17 (#6860 after-merge read) ---
#
# #6860 rewrote S13-S17 with main's getters.py line numbers and test names but
# no ``(main <sha>)`` marker, so at the pin 1dba289c5 they pointed at getter
# signatures, docstrings and blank lines, and at tests that did not exist yet.

_GETTERS = "src/digitalmodel/riser_database/getters.py"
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
        if source is None or n > len(source) or want not in source[n - 1]:
            wrong.append(f"{site} label getters.py:{n} at {(rev or pin)[:9]} lacks {want!r}")
        for path, name, node_rev in _MARKED_NODE.findall(row):
            source = _git_lines(node_rev or pin, path)
            if source is None or f"def {name}(" not in "\n".join(source):
                wrong.append(f"{site} node {name} absent at {(node_rev or pin)[:9]}")
    assert wrong == []
