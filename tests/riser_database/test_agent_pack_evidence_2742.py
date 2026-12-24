"""RDB-11 (G5): executable self-check of the riser_database knowledge pack (#2742).

The pack's G5 row used to be a hand audit. These tests make it executable:
every test node the pack names must exist, every ``[path:La-Lb]`` citation
must point at an existing file and a line range inside it, and no open item
may be routed to an unfiled "issue pending" placeholder.
"""

from __future__ import annotations

import re
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PACK = REPO / "src" / "digitalmodel" / "riser_database" / "docs" / "agent-pack.md"
TESTS = REPO / "tests" / "riser_database"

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


def bad_citations(text: str, repo: Path) -> list[str]:
    """Return citations whose file is absent or whose line range is not inside it."""
    bad = []
    for path, start, end in set(_CITE.findall(text)):
        target = repo / path
        if not target.is_file():
            bad.append(f"{path}: file absent")
            continue
        n_lines = len(target.read_text(encoding="utf-8").splitlines())
        if not 1 <= int(start) <= int(end) <= n_lines:
            bad.append(f"{path}:L{start}-L{end}: file has {n_lines} lines")
    return sorted(bad)


def test_pack_named_test_nodes_exist():
    text = PACK.read_text(encoding="utf-8")
    assert len(_NODE.findall(text)) >= 10  # the check must see the section-4/5 nodes
    assert missing_nodes(text, TESTS) == []


def test_pack_citations_resolve_inside_their_files():
    text = PACK.read_text(encoding="utf-8")
    assert len(set(_CITE.findall(text))) >= 50
    assert bad_citations(text, REPO) == []


def test_pack_routes_no_open_item_to_an_unfiled_issue():
    text = PACK.read_text(encoding="utf-8")
    assert re.findall(r".{0,60}issue pending.{0,20}", text) == []


def test_checkers_report_a_renamed_node_and_an_out_of_range_citation():
    text = (
        "`tests/riser_database/test_schema.py::test_no_such_node_2742` "
        "`test_loaded_public_table_counts` "
        "[tests/riser_database/test_schema.py:L1-L999999] "
        "[tests/riser_database/no_such_file.py:L1-L2] "
        "[tests/riser_database/test_schema.py:L5-L3]"
    )
    assert missing_nodes(text, TESTS) == [
        "tests/riser_database/test_schema.py::test_no_such_node_2742"
    ]
    bad = bad_citations(text, REPO)
    assert len(bad) == 3
    assert any("no_such_file.py: file absent" in b for b in bad)
