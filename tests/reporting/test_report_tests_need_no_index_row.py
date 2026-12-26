"""Report tests must not require a row in the shared docs/README.md table.

Issue #8157 and the note in docs/reports/modules/README.md say a report pull
request adds no row to docs/README.md. A report test that asserts such a row
makes that note false, so report tests check that the report folder holds
index.html instead.
"""
import re
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ROW_ASSERT = re.compile(
    r'reports/modules/[A-Za-z0-9_]+/index\.html"\s*in\s*\(\s*ROOT\s*/\s*"docs/README\.md"')


def row_asserts(text):
    return ROW_ASSERT.findall(text)


def test_pattern_finds_one_line_and_wrapped_asserts():
    one = 'assert "reports/modules/x/index.html" in (ROOT / "docs/README.md").read_text()'
    wrapped = 'assert "reports/modules/x/index.html" in (\n        ROOT / "docs/README.md").read_text()'
    folder = 'assert (ROOT / "docs/reports/modules/x/index.html").is_file()'
    assert len(row_asserts(one)) == 1
    assert len(row_asserts(wrapped)) == 1
    assert row_asserts(folder) == []


def test_no_report_test_requires_a_docs_readme_row():
    offenders = sorted(
        str(path.relative_to(ROOT))
        for path in (ROOT / "tests").rglob("test_*.py")
        if path != Path(__file__).resolve() and row_asserts(path.read_text(encoding="utf-8")))
    assert offenders == []
