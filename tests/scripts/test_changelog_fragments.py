# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Changelog fragments: validation, folding, and the repository's own fragments."""

from __future__ import annotations

import importlib.util
import subprocess
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "changelog_fragments.py"
_spec = importlib.util.spec_from_file_location("changelog_fragments", SCRIPT)
cf = importlib.util.module_from_spec(_spec)
sys.modules["changelog_fragments"] = cf
_spec.loader.exec_module(cf)

CHANGELOG = """# Changelog

Intro.

---

## [Unreleased]

- old (#1): an entry already in the file.

### Fixed
- a fix.

## [2.1.0] - 2026-03-26

- released.
"""


def repo(tmp_path: Path, fragments: dict[str, str], changelog: str = CHANGELOG) -> Path:
    (tmp_path / "changelog.d").mkdir()
    (tmp_path / "changelog.d" / "README.md").write_text("# not a fragment\n")
    for name, text in fragments.items():
        (tmp_path / "changelog.d" / name).write_text(text, encoding="utf-8", newline="")
    (tmp_path / "CHANGELOG.md").write_text(changelog, encoding="utf-8")
    return tmp_path


def run(root: Path, *args: str) -> subprocess.CompletedProcess:
    return subprocess.run([sys.executable, str(SCRIPT), "--root", str(root), *args],
                          capture_output=True, text=True, check=False)


def test_the_repository_fragments_are_valid() -> None:
    """Every pull request runs this (scripts/ci/repo_contract_tests.txt)."""
    cf.read_fragments(ROOT / "changelog.d")
    text = (ROOT / "CHANGELOG.md").read_text(encoding="utf-8")
    assert cf.UNRELEASED in text.split("\n"), "fold needs the [Unreleased] heading"


def test_fold_into_unreleased_sorts_by_name_and_deletes_the_fragments(tmp_path: Path) -> None:
    root = repo(tmp_path, {"5200-b.md": "- b (#5200): second.\n",
                           "5100-a.md": "- a (#5100): first,\n  over two lines.\n"})
    result = run(root, "fold")
    assert result.returncode == 0, result.stderr
    assert "folded 2 fragment(s)" in result.stdout
    text = (root / "CHANGELOG.md").read_text(encoding="utf-8")
    assert text == CHANGELOG.replace(
        "## [Unreleased]\n\n- old",
        "## [Unreleased]\n\n- a (#5100): first,\n  over two lines.\n\n- b (#5200): second.\n\n- old")
    assert sorted(p.name for p in (root / "changelog.d").iterdir()) == ["README.md"]


def test_fold_with_a_version_moves_every_unreleased_entry(tmp_path: Path) -> None:
    root = repo(tmp_path, {"5100-a.md": "- a (#5100): first.\n"})
    assert run(root, "fold", "--version", "2.2.0", "--date", "2027-01-15").returncode == 0
    text = (root / "CHANGELOG.md").read_text(encoding="utf-8")
    assert "## [Unreleased]\n\n## [2.2.0] - 2027-01-15\n\n- a (#5100): first.\n\n- old (#1)" in text
    assert text.index("### Fixed") < text.index("## [2.1.0]")
    assert run(root, "fold", "--version", "2.2.0").returncode == 1, "a version is released once"


def test_an_empty_release_says_so(tmp_path: Path) -> None:
    root = repo(tmp_path, {}, CHANGELOG.replace("- old (#1): an entry already in the file.\n\n### Fixed\n- a fix.\n\n", ""))
    assert run(root, "fold", "--version", "2.2.0", "--date", "2027-01-15").returncode == 0
    assert "## [2.2.0] - 2027-01-15\n\n- No notable changes.\n\n## [2.1.0]" in (root / "CHANGELOG.md").read_text(encoding="utf-8")


def test_no_fragments_leaves_the_changelog_unchanged(tmp_path: Path) -> None:
    root = repo(tmp_path, {})
    assert run(root, "fold").returncode == 0
    assert (root / "CHANGELOG.md").read_text(encoding="utf-8") == CHANGELOG


def test_dry_run_changes_nothing(tmp_path: Path) -> None:
    root = repo(tmp_path, {"5100-a.md": "- a (#5100): first.\n"})
    result = run(root, "fold", "--dry-run")
    assert result.returncode == 0 and "- a (#5100): first." in result.stdout
    assert (root / "CHANGELOG.md").read_text(encoding="utf-8") == CHANGELOG
    assert (root / "changelog.d" / "5100-a.md").exists()


def test_windows_line_endings_are_normalised(tmp_path: Path) -> None:
    root = repo(tmp_path, {"5100-a.md": "- a (#5100): first,\r\n  second line.\r\n"})
    assert run(root, "fold").returncode == 0
    assert "- a (#5100): first,\n  second line.\n\n- old" in (root / "CHANGELOG.md").read_text(encoding="utf-8")


@pytest.mark.parametrize(("name", "text", "message"), [
    ("5100-a.md", "", "empty"),
    ("5100-a.md", "\n  \n", "empty"),
    ("5100-a.md", "a (#5100): no list item\n", "start with a list item"),
    ("5100-a.md", "- a\n### Added\n", "no headings"),
    ("5100-a.md", "- a\n<<<<<<< HEAD\n", "conflict marker"),
    ("5100 a.md", "- a\n", "name a fragment"),
    ("5100-a.txt", "- a\n", "name a fragment"),
])
def test_bad_fragments_are_refused_and_nothing_changes(tmp_path: Path, name: str, text: str, message: str) -> None:
    root = repo(tmp_path, {name: text, "5000-good.md": "- good\n"})
    for command in ("check", "fold"):
        result = run(root, command)
        assert result.returncode == 1 and message in result.stderr, (command, result.stderr)
    assert (root / "CHANGELOG.md").read_text(encoding="utf-8") == CHANGELOG
    assert (root / "changelog.d" / "5000-good.md").exists()


def test_non_utf8_fragment_is_refused(tmp_path: Path) -> None:
    root = repo(tmp_path, {})
    (root / "changelog.d" / "5100-a.md").write_bytes(b"- caf\xe9\n")
    result = run(root, "check")
    assert result.returncode == 1 and "not UTF-8" in result.stderr


def test_every_problem_is_reported_at_once(tmp_path: Path) -> None:
    root = repo(tmp_path, {"1-a.md": "", "2-b.md": "no item\n"})
    result = run(root, "check")
    assert "1-a.md" in result.stderr and "2-b.md" in result.stderr


def test_missing_unreleased_heading_is_refused(tmp_path: Path) -> None:
    root = repo(tmp_path, {"5100-a.md": "- a\n"}, "# Changelog\n\n## [2.1.0]\n")
    result = run(root, "fold")
    assert result.returncode == 1 and "[Unreleased]" in result.stderr
    assert (root / "changelog.d" / "5100-a.md").exists()


@pytest.mark.parametrize("args", [("--version", "two"), ("--version", "2.2.0", "--date", "15/01/2027")])
def test_bad_version_or_date_is_refused(tmp_path: Path, args: tuple[str, ...]) -> None:
    root = repo(tmp_path, {"5100-a.md": "- a\n"})
    assert run(root, "fold", *args).returncode == 1
    assert (root / "CHANGELOG.md").read_text(encoding="utf-8") == CHANGELOG


def test_check_counts_valid_fragments(tmp_path: Path) -> None:
    root = repo(tmp_path, {"5100-a.md": "- a\n", ".hidden.md": "ignored"})
    result = run(root, "check")
    assert result.returncode == 0 and "1 changelog fragment(s) valid" in result.stdout


def test_two_branches_adding_fragments_merge_without_conflict(tmp_path: Path) -> None:
    """The reason for fragments: two branches each add an entry; both merge cleanly."""
    def git(*args: str) -> str:
        return subprocess.run(["git", "-C", str(tmp_path), *args], capture_output=True, text=True,
                              check=True).stdout

    repo(tmp_path, {})
    git("init", "-q", "-b", "main")
    git("-c", "user.name=t", "-c", "user.email=t@example.com", "add", ".")
    git("-c", "user.name=t", "-c", "user.email=t@example.com", "commit", "-qm", "base")
    for branch in ("one", "two"):
        git("checkout", "-q", "-b", branch, "main")
        (tmp_path / "changelog.d" / f"{branch}.md").write_text(f"- {branch}\n")
        git("add", ".")
        git("-c", "user.name=t", "-c", "user.email=t@example.com", "commit", "-qm", branch)
    git("checkout", "-q", "main")
    for branch in ("one", "two"):
        git("-c", "user.name=t", "-c", "user.email=t@example.com", "merge", "-q", "--no-edit", branch)
    assert run(tmp_path, "fold").returncode == 0
    assert "## [Unreleased]\n\n- one\n\n- two\n\n- old" in (tmp_path / "CHANGELOG.md").read_text(encoding="utf-8")
