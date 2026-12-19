"""No test may look for its data in the retired docs tree (#2008).

``docs/modules/`` moved to ``docs/domains/``. Tests that still pointed at the old
place skipped for months while the suite stayed green.
"""

from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
# Matches docs/modules, docs\modules and "docs" / "modules", but not docs/reports/modules.
RETIRED = re.compile(r"""docs(?:[/\\]+|["']\s*[,/]\s*["'])modules\b""")


def test_pattern_finds_each_way_of_writing_the_path():
    for line in ("docs/modules/a.yml", r"docs\modules\a.yml", 'ROOT / "docs" / "modules"', "'docs', 'modules'"):
        assert RETIRED.search(line), line
    for line in ("docs/domains/a.yml", 'ROOT / "docs" / "reports" / "modules"'):
        assert not RETIRED.search(line), line


def test_no_test_file_references_the_retired_docs_tree():
    hits = [
        f"{path.relative_to(ROOT).as_posix()}:{number}"
        for path in sorted((ROOT / "tests").rglob("*.py"))
        if path != Path(__file__).resolve()
        for number, line in enumerate(path.read_text("utf-8", "replace").splitlines(), 1)
        if RETIRED.search(line)
    ]
    assert hits == []
