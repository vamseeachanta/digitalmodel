"""Exercise fragment creation through its public CLI in isolated directories."""

import subprocess
import sys
from pathlib import Path

import pytest

SCRIPT = (
    Path(__file__).resolve().parents[2]
    / "scripts/reusable/create_changelog_fragment.py"
)
CHANGE = """issue: 123
short_name: sample-check
release_note: >-
  Check `sample` (#123): report
  the limit in °C.
"""
ITEM = "- Check `sample` (#123): report the limit in °C.\n"


@pytest.fixture
def directory(tmp_path: Path) -> Path:
    directory = tmp_path / "changelog.d"
    directory.mkdir()
    (tmp_path / "change.yaml").write_text(CHANGE, encoding="utf-8")
    return directory


def run(directory: Path, *args: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [sys.executable, str(SCRIPT), "--root", ".", *args],
        cwd=directory.parent,
        capture_output=True,
        encoding="utf-8",
        timeout=10,
    )


def test_preview_create_and_reject_second_run(directory: Path) -> None:
    target = directory / "123-sample-check.md"
    preview = run(directory, "change.yaml", "--dry")
    assert preview.returncode == 0, preview.stderr
    assert target.name in preview.stdout and ITEM in preview.stdout
    assert not list(directory.iterdir())

    created = run(directory)
    assert created.returncode == 0, created.stderr
    assert target.read_bytes() == ITEM.encode()
    (directory.parent / "change.yaml").write_text(
        CHANGE.replace("limit", "value"), encoding="utf-8"
    )
    for args in [(), ("--dry",)]:
        duplicate = run(directory, *args)
        assert duplicate.returncode != 0 and "already exists" in duplicate.stderr
        assert target.read_bytes() == ITEM.encode()
    assert list(directory.iterdir()) == [target]


@pytest.mark.parametrize(
    ("old", "new", "error"),
    [
        ("issue: 123", "", "issue"),
        ("123", "true", "issue"),
        ("123", "012", "issue"),
        ("123", "-1", "issue"),
        ("123", "123\nissue: 456", "duplicate"),
        ("sample-check", "../escape", "short_name"),
        ("sample-check", "[", "invalid YAML"),
        ("release_note", "unknown", "release_note"),
        (CHANGE, "issue: 123\nshort_name: example\nrelease_note: '  '", "release_note"),
        (">-", "|", "release_note"),
        (">-", ">-\n  - second bullet", "release_note"),
        (">-", ">-\n  ## heading", "release_note"),
        (">-", ">-\n  <<<<<<< HEAD", "release_note"),
    ],
)
def test_bad_input_writes_nothing(
    directory: Path, old: str, new: str, error: str
) -> None:
    (directory.parent / "input.yaml").write_text(
        CHANGE.replace(old, new, 1), encoding="utf-8"
    )
    result = run(directory, "input.yaml")
    assert result.returncode != 0 and error in result.stderr
    assert not list(directory.iterdir())


def test_missing_input(directory: Path) -> None:
    result = run(directory, "missing.yaml")
    assert result.returncode != 0 and "missing.yaml" in result.stderr
    assert not list(directory.iterdir())


def test_checker_failure_leaves_only_original_file(directory: Path) -> None:
    invalid = directory / "other.md"
    invalid.write_text("# invalid\n", encoding="utf-8")
    result = run(directory)
    assert result.returncode != 0 and "other.md" in result.stderr
    assert list(directory.iterdir()) == [invalid]
    assert invalid.read_bytes() == b"# invalid\n"


def test_checker_failure_preserves_concurrent_replacement(directory: Path, monkeypatch) -> None:
    from scripts.reusable import create_changelog_fragment as creator

    target = directory / "123-sample-check.md"
    replacement = directory.parent / "approved.md"
    approved = b"- Another approved note.\n"
    replacement.write_bytes(approved)
    (directory / "other.md").write_bytes(b"# invalid\n")
    read_fragments = creator.checker.read_fragments

    def replace_during_validation(path):
        replacement.replace(target)
        return read_fragments(path)

    monkeypatch.setattr(creator.checker, "read_fragments", replace_during_validation)
    with pytest.raises(creator.checker.FragmentError, match="other.md"):
        creator.create_fragment(directory.parent, directory.parent / "change.yaml", dry=False)
    assert target.read_bytes() == approved


def test_refuse_redirected_output_directory(directory: Path) -> None:
    outside = directory.rename(directory.parent / "outside")
    directory.symlink_to(outside, target_is_directory=True)
    result = run(directory)
    assert result.returncode != 0 and "symlink" in result.stderr
    assert not list(outside.iterdir())
