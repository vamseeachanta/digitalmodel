"""Exercise the ledger updater with the real inventory and selection guard."""

import json
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from threading import Event

import pytest

from scripts.reusable import update_orphan_exception_ledger as updater


@pytest.fixture
def repo(tmp_path, monkeypatch):
    monkeypatch.setattr(updater, "ROOT", tmp_path)
    files = {
        "pytest.ini": "[pytest]\ntestpaths = tests\n",
        ".github/workflows/check.yml": (
            "on: [push]\njobs:\n  checks:\n    steps:\n      - run: pytest tests/test_chosen.py\n"
        ),
        ".github/workflows/manual.yml": (
            "on: [workflow_dispatch]\njobs:\n  all:\n    steps:\n      - run: pytest tests/\n"
        ),
        ".claude/quality-gates.yaml": "gates: {}\n",
        "tests/test_chosen.py": "",
        "tests/a/test_first.py": "",
        "tests/a/test_last.py": "",
        "tests/b/test_first.py": "",
        "approved-orphans.yaml": "tests/a/test_last.py: 12\n",
    }
    for name, content in files.items():
        path = tmp_path / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")
    ledger = tmp_path / "scripts/ci/orphan_exceptions.toml"
    ledger.parent.mkdir(parents=True)
    ledger.write_text(
        "".join(
            f'[[unselected]]\nissue = 12\nreason = "group {group}"\npaths = [\n'
            f'    "tests/{group}/test_first.py",  # keep\n]\n'
            for group in ("a", "b")
        ),
        encoding="utf-8",
    )
    return ledger, tmp_path / "approved-orphans.yaml"


def test_preview_apply_and_repeat(repo, tmp_path, capsys):
    ledger, source = repo
    (tmp_path / "tests/b/test_before.py").touch()
    source.write_text(
        "tests/b/test_before.py: 12\ntests/a/test_last.py: 12\n", encoding="utf-8"
    )
    before = ledger.read_bytes().replace(b"\r\n", b"\n").replace(b"\n", b"\r\n")
    ledger.write_bytes(before)
    assert updater.main([str(source), "--dry"]) == 0
    assert "Would add tests/a/test_last.py" in capsys.readouterr().out
    assert ledger.read_bytes() == before

    assert updater.main([str(source)]) == 0
    expected = before.replace(
        b"# keep\r\n", b'# keep\r\n    "tests/a/test_last.py",\r\n', 1
    ).replace(b'    "tests/b/', b'    "tests/b/test_before.py",\r\n    "tests/b/')
    assert ledger.read_bytes() == expected
    stamp = ledger.stat().st_mtime_ns
    assert updater.main([str(source)]) == 0
    assert ledger.read_bytes() == expected
    assert ledger.stat().st_mtime_ns == stamp


@pytest.mark.parametrize(
    ("content", "message"),
    [
        ("", "nonempty mapping"),
        ("tests/a/test_last.py: true", "positive issue"),
        ("tests/a/test_last.py: 12\ntests/a/test_last.py: 13", "duplicate"),
        ("tests/a/test_last.py: 13", "found 0"),
        ("tests/a/test_missing.py: 12", "not an exact automatic orphan"),
        ("tests/a/test_*.py: 12", "not an exact automatic orphan"),
        ("tests/a/../a/test_last.py: 12", "not an exact automatic orphan"),
        ("tests/test_chosen.py: 12", "not an exact automatic orphan"),
        ("tests/a/test_last.py: 12\ntests/b/test_typo.py: 12", "test_typo.py"),
    ],
)
def test_bad_approval_rejects_whole_batch(repo, content, message, capsys):
    ledger, source = repo
    source.write_text(content, encoding="utf-8")
    before = ledger.read_bytes()
    with pytest.raises(SystemExit) as error:
        updater.main([str(source)])
    assert error.value.code != 0
    assert message in capsys.readouterr().err
    assert ledger.read_bytes() == before


@pytest.mark.parametrize("dry", [True, False])
def test_undeclared_orphan_blocks_update(repo, tmp_path, dry):
    ledger, source = repo
    (tmp_path / "tests/a/test_unapproved.py").touch()
    before = ledger.read_bytes()
    with pytest.raises(ValueError, match="unselected: tests/a/test_unapproved.py"):
        updater.update(tmp_path, source, dry)
    assert ledger.read_bytes() == before


def test_gate_divergence_blocks_update(repo, tmp_path):
    ledger, source = repo
    (tmp_path / ".claude/quality-gates.yaml").write_text(
        "gates:\n  tests-example:\n    test_roots: [tests/a]\n    command: pytest tests/test_chosen.py\n",
        encoding="utf-8",
    )
    before = ledger.read_bytes()
    with pytest.raises(ValueError, match="tests-example: tests/a/test_last.py"):
        updater.update(tmp_path, source, False)
    assert ledger.read_bytes() == before


def test_ambiguous_siblings_do_not_pick_the_first_group(repo, tmp_path):
    ledger, source = repo
    (tmp_path / "tests/a/test_other.py").touch()
    with ledger.open("a", encoding="utf-8") as stream:
        stream.write(
            '[[unselected]]\nissue = 12\nreason = "another group"\n'
            'paths = [\n    "tests/a/test_other.py",\n]\n'
        )
    before = ledger.read_bytes()
    with pytest.raises(ValueError, match="found 2"):
        updater.update(tmp_path, source, False)
    assert ledger.read_bytes() == before


def test_conflicting_approval_during_replace_fails(repo, tmp_path, monkeypatch):
    ledger, source = repo
    (tmp_path / "tests/a/test_other.py").touch()
    with ledger.open("a", encoding="utf-8") as stream:
        stream.write(
            '[[unselected]]\nissue = 13\nreason = "another group"\n'
            'paths = [\n    "tests/a/test_other.py",\n]\n'
        )
    other = tmp_path / "other.yaml"
    other.write_text("tests/a/test_last.py: 13\n", encoding="utf-8")
    replacing, resume = Event(), Event()
    replace = Path.replace

    def pause_first_writer(path, target):
        if target == ledger and not replacing.is_set():
            replacing.set()
            assert resume.wait(10)
        return replace(path, target)

    monkeypatch.setattr(Path, "replace", pause_first_writer)
    with ThreadPoolExecutor(max_workers=1) as pool:
        first = pool.submit(updater.update, tmp_path, source, False)
        try:
            assert replacing.wait(10)
            with pytest.raises((BlockingIOError, PermissionError)):
                updater.update(tmp_path, other, False)
        finally:
            resume.set()
        assert first.result() == ["tests/a/test_last.py"]
    with pytest.raises(ValueError, match="already belongs"):
        updater.update(tmp_path, other, False)


def test_missing_approval_file(repo, tmp_path):
    ledger, _ = repo
    before = ledger.read_bytes()
    with pytest.raises(ValueError, match="missing approval file"):
        updater.update(tmp_path, tmp_path / "missing.yaml", False)
    assert ledger.read_bytes() == before


def test_metadata_example_matches_script():
    root = Path(__file__).resolve().parents[2]
    metadata = json.loads(
        (root / "scripts/reusable/update_orphan_exception_ledger.json").read_text(
            encoding="utf-8"
        )
    )
    script = "scripts/reusable/update_orphan_exception_ledger.py"
    assert (root / script).samefile(updater.__file__)
    assert metadata["example"] == f"python {script} approved-orphans.yaml --dry"
