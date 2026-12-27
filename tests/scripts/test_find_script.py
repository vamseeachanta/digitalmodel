"""Exercise the standalone finder against a small synthetic scripts tree."""

import json
import shutil
import subprocess
import sys
from pathlib import Path

import pytest

FINDER = Path(__file__).resolve().parents[2] / "scripts/reusable/find_script.py"


@pytest.fixture
def finder(tmp_path):
    folder = tmp_path / "scripts/reusable"
    folder.mkdir(parents=True)
    shutil.copy(FINDER, folder)
    script = folder / "check.py"
    script.write_text(
        '"""Check pipe stresses."""\nraise RuntimeError("never import")\n',
        encoding="utf-8",
    )
    record = {
        "name": "check",
        "need": "Check pipe stresses.",
        "replaces": "Reading worksheets by hand.",
        "input": "Load cases",
        "output": "A table",
        "example": "python scripts/reusable/check.py loads.csv",
        "minutes_saved_per_use": 3,
    }
    script.with_suffix(".json").write_text(json.dumps(record), encoding="utf-8")
    return folder / FINDER.name


def run(finder, *args):
    return subprocess.run(
        [sys.executable, str(finder), *args],
        cwd=finder.parent,
        capture_output=True,
        text=True,
        encoding="utf-8",
    )


def test_record_first_then_docstrings_and_repeat(finder):
    folder = finder.parents[1] / "nested"
    folder.mkdir()
    (folder / "loads.py").write_text(
        '"""Pipe stress report.\n\nCompute stresses under bending.\n'
        'python scripts/other.py\npython scripts/nested/loads.py --sample\n"""\n'
        'raise RuntimeError("never import")\n',
        encoding="utf-8",
    )
    (folder / "legacy.py").write_text('"""Pipe tables."""', encoding="utf-8")
    (folder / "broken.py").write_text("def invalid", encoding="utf-8")
    args = ("PIPE stresses bending", "--json")
    first = run(finder, *args)
    assert first.returncode == 0, first.stderr
    assert first.stdout == run(finder, *args).stdout
    rows = json.loads(first.stdout)
    assert [row["name"] for row in rows] == ["check", "loads", "legacy"]
    assert rows[0]["source"] == "record"
    assert rows[1]["source"] == "docstring"
    assert rows[1]["example"] == "python scripts/nested/loads.py --sample"
    assert rows[2]["example"] is None
    assert json.loads(run(finder, "a script for bending", "--json").stdout) == [rows[1]]
    assert rows[0]["example"] in run(finder, "worksheets").stdout
    assert json.loads(run(finder, "--json", "unmatched").stdout) == []


@pytest.mark.parametrize(
    "field",
    [
        "name",
        "need",
        "replaces",
        "input",
        "output",
        "example",
        "minutes_saved_per_use",
    ],
)
def test_missing_field(finder, field):
    path = finder.with_name("check.json")
    record = json.loads(path.read_text(encoding="utf-8"))
    del record[field]
    path.write_text(json.dumps(record), encoding="utf-8")
    result = run(finder, "--check")
    assert result.returncode != 0
    assert "check.json" in result.stderr and field in result.stderr


def test_missing_or_linked_script(finder):
    assert json.loads(run(finder, "--check", "--json").stdout) == {"checked": 1}
    script = finder.with_name("check.py")
    script.unlink()
    result = run(finder, "--check")
    assert result.returncode != 0 and "check.py" in result.stderr
    script.symlink_to(finder)
    assert run(finder, "--check").returncode != 0


@pytest.mark.parametrize(
    "change",
    [
        {"name": "../escape"},
        {"need": "  "},
        {"minutes_saved_per_use": True},
        {"minutes_saved_per_use": -1},
        {"minutes_saved_per_use": float("inf")},
    ],
)
def test_invalid_records_fail_before_search(finder, change):
    path = finder.with_name("check.json")
    record = json.loads(path.read_text(encoding="utf-8"))
    path.write_text(json.dumps(record | change), encoding="utf-8")
    result = run(finder, "--json", "pipe")
    assert result.returncode != 0 and "check.json" in result.stderr
    assert not result.stdout


def test_invalid_json_and_empty_query(finder):
    assert run(finder).returncode != 0
    assert run(finder, "  ").returncode != 0
    finder.with_name("check.json").write_text("{", encoding="utf-8")
    result = run(finder, "--check")
    assert result.returncode != 0 and "check.json" in result.stderr
