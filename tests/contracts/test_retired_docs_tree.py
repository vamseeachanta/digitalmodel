"""Keep tests and reference documentation off the retired docs tree (#2008, #1853).

``docs/modules/`` moved to ``docs/domains/``. Tests that still pointed at the old
place skipped for months while the suite stayed green.
"""

import re
import shutil
import subprocess
import sys
from pathlib import Path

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


def test_reference_docs_use_the_domain_tree():
    references = ROOT / "docs/domains/references"
    assert (references / "_index.md").is_file()
    assert not (ROOT / "docs/modules/references").exists()
    for page in references.rglob("*.md"):
        assert not RETIRED.search(page.read_text(encoding="utf-8")), page


def test_consolidation_moves_references_to_domains(tmp_path):
    script = tmp_path / "scripts/consolidate_docs.py"
    script.parent.mkdir()
    shutil.copyfile(ROOT / "scripts/consolidate_docs.py", script)
    moves = {
        "field_development/notes.md": "field_development/notes.md",
        "ref/overview.md": "overview.md",
        "engineering_data.md": "engineering_data.md",
    }
    for source in moves:
        path = tmp_path / "docs/eng" / source
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(source, encoding="utf-8")

    result = subprocess.run(
        [sys.executable, str(script)], cwd=tmp_path, check=True, capture_output=True, text=True
    )

    assert not (tmp_path / "docs/modules/references").exists()
    for source, target in moves.items():
        destination = tmp_path / "docs/domains/references" / target
        assert not (tmp_path / "docs/eng" / source).exists()
        assert destination.read_text(encoding="utf-8") == source
        assert f" -> domains/references/{target}" in result.stdout
