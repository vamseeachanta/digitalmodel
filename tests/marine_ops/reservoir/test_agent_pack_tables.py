"""Every table row in the reservoir agent pack keeps its cells on GitHub.

GitHub Flavored Markdown splits table cells at each unescaped pipe outside a
code span and ignores cells beyond the header's count, so a bare absolute
value bar such as |m| silently drops the rest of the row (round 5, point 2).
"""

import re
from pathlib import Path

import pytest

PACK = (Path(__file__).resolve().parents[3]
        / "src/digitalmodel/marine_ops/reservoir/docs/agent-pack.md")


def _cell_bars(line: str) -> int:
    """Count pipes that GFM treats as cell separators."""
    no_code = re.sub(r"`[^`]*`", "", line)
    return len(re.findall(r"(?<!\\)\|", no_code))


def _tables(text: str):
    """Yield (header line number, header, body rows) for each pipe table."""
    lines = text.splitlines()
    i = 0
    while i < len(lines) - 1:
        if (lines[i].startswith("|")
                and re.fullmatch(r"\|(\s*:?-{3,}:?\s*\|)+", lines[i + 1].strip())):
            j = i + 2
            rows = []
            while j < len(lines) and lines[j].startswith("|"):
                rows.append((j + 1, lines[j]))
                j += 1
            yield i + 1, lines[i], rows
            i = j
        else:
            i += 1


def test_pack_has_tables():
    assert list(_tables(PACK.read_text(encoding="utf8")))


@pytest.mark.parametrize(
    "start,header,rows",
    [pytest.param(*t, id=f"line{t[0]}") for t in _tables(PACK.read_text(encoding="utf8"))])
def test_rows_match_header_cells(start, header, rows):
    want = _cell_bars(header)
    bad = [n for n, row in rows if _cell_bars(row) != want]
    assert not bad, f"table at line {start}: rows {bad} split into extra cells"


def test_buildup_row_cites_revision_and_tolerance():
    row = next(l for l in PACK.read_text(encoding="utf8").splitlines()
               if l.startswith("| WellTestAnalysis.analyze_buildup_test"))
    assert _cell_bars(row) == 4
    assert "abs(m)" in row and "r_squared" in row and "f6a64ec1d" in row and "TypeError" in row
    assert "the rate, tp, every shut-in time" in row
