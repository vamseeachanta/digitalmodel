# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.
"""Issue #8157: two module-report pull requests merge in sequence without a conflict.

The repository's own .gitignore, docs/README.md and inventory files are copied into a
throwaway repository. Two branches each add a different report the way the note in
docs/reports/modules/README.md says, then merge one after the other.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SHARED = (".gitignore", "docs/README.md", "docs/audits/capability-report-inventory.json",
          "docs/audits/capability-report-inventory.html")
KEPT = ("README.md", "index.html", "changes.json", "results.json", "manifest.json",
        "build_report.py", "build_worked_example.py", "generate_report.py",
        "source_register.json", "sources.json")
# Modules that keep files outside the shared set; any other module named in
# .gitignore means a report went back to adding its own lines.
NAMED = {"gis", "riserfatigue", "fender_design", "flexible_pipes"}


def _git(repo: Path, *args: str) -> subprocess.CompletedProcess:
    env = {key: value for key, value in os.environ.items() if not key.startswith("GIT_")}
    env.update(GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM="1")
    return subprocess.run(["git", "-C", str(repo), "-c", "user.name=T",
                           "-c", "user.email=t@example.invalid", "-c", "commit.gpgsign=false", *args],
                          capture_output=True, text=True, env=env)


@pytest.fixture
def repo(tmp_path):
    repo = tmp_path / "repo"
    for name in SHARED:
        (repo / name).parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(ROOT / name, repo / name)
    assert _git(repo, "init", "-q", "-b", "main").returncode == 0
    assert _git(repo, "add", *SHARED).returncode == 0
    assert _git(repo, "commit", "-q", "-m", "base").returncode == 0
    return repo


def _add_report(repo: Path, name: str) -> None:
    folder = repo / "docs/reports/modules" / name
    folder.mkdir(parents=True)
    for kept in KEPT[:5]:
        (folder / kept).write_text(f"{name} {kept}\n")
    (folder / "run.log").write_text("generated output\n")
    (folder / "private").mkdir()
    (folder / "private/input.json").write_text("{}\n")
    builder = repo / f"scripts/reports/build_{name}_module_report.py"
    builder.parent.mkdir(parents=True, exist_ok=True)
    builder.write_text("# builder\n")
    (repo / "scripts/reports/scratch.json").write_text("{}\n")
    fragment = repo / f"changelog.d/9000-{name}.md"
    fragment.parent.mkdir(exist_ok=True)
    fragment.write_text(f"- {name} module report.\n")


def test_two_report_branches_merge_in_sequence_without_conflict(repo):
    for name in ("alpha_report", "beta_report"):
        assert _git(repo, "switch", "-q", "-c", name, "main").returncode == 0
        _add_report(repo, name)
        # A plain add (no -f) takes the report files and nothing else.
        assert _git(repo, "add", "docs", "scripts", "changelog.d").returncode == 0
        staged = set(_git(repo, "diff", "--cached", "--name-only").stdout.split())
        assert staged == {*(f"docs/reports/modules/{name}/{kept}" for kept in KEPT[:5]),
                          f"scripts/reports/build_{name}_module_report.py",
                          f"changelog.d/9000-{name}.md"}
        assert not staged & set(SHARED)
        assert _git(repo, "commit", "-q", "-m", name).returncode == 0
        # The run output, private input and scratch file stay ignored.
        assert _git(repo, "status", "--porcelain").stdout == ""
    assert _git(repo, "switch", "-q", "main").returncode == 0
    for name in ("alpha_report", "beta_report"):
        merged = _git(repo, "merge", "--no-ff", "-q", "-m", f"merge {name}", name)
        assert merged.returncode == 0, merged.stdout + merged.stderr
    files = _git(repo, "ls-files").stdout.split()
    assert {"docs/reports/modules/alpha_report/index.html",
            "docs/reports/modules/beta_report/index.html"} <= set(files)


def test_gitignore_has_no_per_report_lines():
    lines = (ROOT / ".gitignore").read_text(encoding="utf-8").splitlines()
    named = {match.group(1) for line in lines
             if (match := re.search(r"docs/reports/modules/([^/*]+)/", line))}
    assert named <= NAMED
    builders = [line for line in lines
                if re.search(r"scripts/reports/build_[a-z0-9_]+_module_report\.py", line)]
    assert builders == []


def test_every_tracked_report_file_stays_tracked_under_the_shared_patterns():
    tracked = subprocess.run(["git", "-C", str(ROOT), "ls-files", "docs/reports/modules",
                              "scripts/reports"], capture_output=True, text=True, check=True).stdout
    ignored = subprocess.run(["git", "-C", str(ROOT), "check-ignore", "--no-index", "--stdin"],
                             input=tracked, capture_output=True, text=True).stdout
    assert tracked.strip() and ignored == ""
