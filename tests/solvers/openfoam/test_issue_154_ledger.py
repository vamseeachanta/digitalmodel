"""The #154 acceptance ledger cites real modules and tests (#6967).

The ledger records, per acceptance item of #154, the module path, the test
node that proves it and a status. This test keeps those citations true.
"""

import re
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[3]
LEDGER = ROOT / "docs/domains/openfoam/issue-154-acceptance-ledger.md"
ITEMS = ("cavity", "dambreak", "box-barge", "convergence-monitor",
         "post-processing", "cli-api", "cylinder-re100")
STATUSES = {"met", "partly met", "open"}


def _rows():
    text = LEDGER.read_text(encoding="utf-8")
    rows = []
    for line in text.splitlines():
        cells = [c.strip() for c in line.strip().strip("|").split("|")]
        if line.startswith("|") and cells and cells[0].strip("`") in ITEMS:
            rows.append(cells)
    return rows


def _code(cell):
    found = re.findall(r"`([^`]+)`", cell)
    assert len(found) == 1, f"expected one code span in {cell!r}"
    return found[0]


@pytest.fixture(scope="module")
def rows():
    assert LEDGER.is_file(), f"missing {LEDGER.relative_to(ROOT)}"
    return _rows()


def test_every_item_has_exactly_one_row(rows):
    keys = [r[0].strip("`") for r in rows]
    assert sorted(keys) == sorted(ITEMS)


def test_cited_module_paths_exist(rows):
    for r in rows:
        assert (ROOT / _code(r[2])).is_file(), r[0]


def test_cited_test_nodes_exist(rows):
    for r in rows:
        node = _code(r[3])
        path, *names = node.split("::")
        source = (ROOT / path).read_text(encoding="utf-8")
        assert names, f"{r[0]}: node has no test name"
        if len(names) == 2:
            assert re.search(rf"^class {re.escape(names[0])}\b", source, re.M), node
        assert re.search(rf"^\s*def {re.escape(names[-1])}\(", source, re.M), node


def test_status_allowed_and_open_rows_name_their_closer(rows):
    for r in rows:
        status = r[4].lower()
        assert status in STATUSES, r[0]
        if status == "open":
            assert re.search(r"slice [2-4]|#\d+", r[5]), f"{r[0]}: open without closer"
