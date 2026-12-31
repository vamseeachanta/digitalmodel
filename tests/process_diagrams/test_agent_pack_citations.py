"""The agent pack's F4 (#8197) rows say which revision their citations resolve at.

The pack reads every citation at its pinned code revision unless the
citation carries a revision tag. F4 changed sheet.py and test_sheet.py after
that pin, so each F4 citation of those files must carry the tag, the header
must name the full tagged revision, and the BASE/AFTER columns must keep the
counts measured at the pin.
"""

from __future__ import annotations

import re
from pathlib import Path

PACK = (Path(__file__).resolve().parents[2]
        / "src/digitalmodel/process_diagrams/docs/agent-pack.md")
TAG = "(#8197 308950485)"
FULL = "3089504857ce62f8bcae73cdeb63742ee9565165"
POST_PIN = re.compile(
    r"\[(?:src/digitalmodel/process_diagrams/sheet\.py"
    r"|tests/process_diagrams/test_sheet\.py):L\d+-L\d+\]( \(#8197 [0-9a-f]+\))?")


def _lines():
    return PACK.read_text(encoding="utf-8").splitlines()


def _row(prefix):
    return next(line for line in _lines() if line.startswith(prefix))


def test_header_names_the_full_tagged_revision():
    update = [line for line in _lines() if line.startswith("Accuracy update")]
    assert len(update) == 1
    assert "`#8197 308950485`" in update[0]
    assert f"`{FULL}`" in update[0]
    assert FULL.startswith(TAG[7:-1])


def test_every_f4_citation_of_a_changed_file_carries_the_tag():
    f4_rows = [_row("| `Sheet.lint()`"), _row("| C08 |"), _row("| S08 |"),
               _row("| `tests/process_diagrams/test_sheet.py` |")]
    tagged = 0
    for row in f4_rows:
        matches = list(POST_PIN.finditer(row))
        assert matches, row
        # In the test-file row the first citation is the pin's own 170 lines.
        if row.startswith("| `tests/"):
            assert matches[0].group(0) == "[tests/process_diagrams/test_sheet.py:L31-L170]"
            matches = matches[1:]
        for m in matches:
            assert m.group(1) == " " + TAG, m.group(0)
            tagged += 1
    assert tagged == 4


def test_base_and_after_keep_the_pin_counts():
    cells = [c.strip() for c in
             _row("| `tests/process_diagrams/test_sheet.py` |").split("|")]
    assert cells[2:5] == ["26", "26 PASS", "26 PASS"]
    # 26 at the pin, plus 4 duplicate-lint tests and 3 pack checks = 33.
    assert "Recount: 33 at `308950485` (#8197): 26 + 4 duplicate-lint tests + 3 pack checks." in cells[5]
    assert 26 + 4 + 3 == 33
    # C02 is the pin's run: 14 + 26 + 27 = 67.
    assert "| 67 passed, 0 failed" in _row("| C02 |")
    assert 14 + 26 + 27 == 67


def test_docs_index_row_states_f4_fixed():
    """docs/README.md's report row must match the report: F4 fixed, F3 and F5 open."""
    index = Path(__file__).resolve().parents[2] / "docs/README.md"
    row = next(line for line in index.read_text(encoding="utf-8").splitlines()
               if "reports/modules/process_diagrams/index.html" in line)
    assert "F3 to F5" not in row
    assert "F4 (repeated tag found by letters and loop)" in row
    assert "open findings F3 and F5" in row
