# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.
"""Issue #8157: two module-report pull requests do not conflict in three shared files.

The repository's own .gitignore, docs/README.md and inventory files are copied into a
throwaway repository. Two branches each add a different report the way the note in
docs/reports/modules/README.md says, then merge one after the other. The fixture holds
only those files, so it shows nothing about the shared files a report still edits;
the note names those, and the last tests here hold the note to the tree and to
scripts/check_generated_html.py.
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
    # NUL-separated bytes, so no platform turns a newline into CRLF on the way in.
    tracked = subprocess.run(["git", "-C", str(ROOT), "ls-files", "-z", "docs/reports/modules",
                              "scripts/reports"], capture_output=True, check=True).stdout
    ignored = subprocess.run(["git", "-C", str(ROOT), "check-ignore", "--no-index", "--stdin",
                              "-z"], input=tracked, capture_output=True).stdout
    assert tracked.strip(b"\0") and ignored == b""


NOTE = ROOT / "docs/reports/modules/README.md"


def _older_folders_named_in(text: str) -> set[str]:
    sentence = re.search(r"Four older reports.*?\.(?:\s|$)", text, re.S)
    assert sentence, "the note no longer names the older reports"
    return set(re.findall(r"`([a-z0-9_]+)`", sentence.group(0))) - {"README", "index"}


def test_the_note_names_every_folder_without_a_readme():
    modules = ROOT / "docs/reports/modules"
    without = {path.name for path in modules.iterdir()
               if path.is_dir() and not (path / "README.md").is_file()}
    assert without, "every folder has a README.md: drop the older-report sentence"
    for text in (NOTE.read_text(encoding="utf-8"),
                 (ROOT / "docs/README.md").read_text(encoding="utf-8")):
        assert _older_folders_named_in(text) == without


def test_older_folders_without_a_readme_have_no_index_row():
    index = (ROOT / "docs/README.md").read_text(encoding="utf-8")
    for name in _older_folders_named_in(NOTE.read_text(encoding="utf-8")):
        assert f"reports/modules/{name}/" not in index


def test_a_new_builder_must_still_be_registered_where_the_note_says(tmp_path, monkeypatch):
    import importlib.util
    import sys
    monkeypatch.syspath_prepend(str(ROOT / "scripts"))
    spec = importlib.util.spec_from_file_location("check_generated_html",
                                                  ROOT / "scripts/check_generated_html.py")
    module = importlib.util.module_from_spec(spec)
    monkeypatch.setitem(sys.modules, "check_generated_html", module)
    spec.loader.exec_module(module)
    for folder in ("scripts", "docs/api", "examples/demos/asset_integrity"):
        (tmp_path / folder).mkdir(parents=True)
    builder = "scripts/reports/build_gamma_report_module_report.py"
    (tmp_path / builder).parent.mkdir()
    # The words a typical builder holds: an API inventory linked to docs, written as HTML.
    (tmp_path / builder).write_text("# API inventory; docs/reports/modules/gamma_report/index.html\n")
    assert builder in module.discover_candidate_generators(tmp_path)
    note = NOTE.read_text(encoding="utf-8")
    still = note.split("A report pull request still edits these shared files:", 1)
    assert len(still) == 2, "the note no longer lists the shared files a report still edits"
    assert "`scripts/generated_html_ownership.py`" in still[1].split("Edit the inventory", 1)[0]
    assert "`scripts/ci/orphan_exceptions.toml`" in still[1].split("Edit the inventory", 1)[0]


def test_a_kit_report_with_no_docs_index_row_passes_check_delivery(tmp_path, monkeypatch):
    """#8157 review round 3: the shared kit must not require a docs/README.md row."""
    import importlib.util
    spec = importlib.util.spec_from_file_location(
        "ovality_report_8157", ROOT / "scripts/reports/build_ovality_module_report.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    index = (ROOT / "docs/README.md").resolve()
    row = "reports/modules/ovality/index.html"
    real_read_text = Path.read_text

    def read_text(self, *args, **kwargs):
        text = real_read_text(self, *args, **kwargs)
        if self.resolve() == index:
            text = "\n".join(line for line in text.splitlines() if row not in line) + "\n"
            assert row not in text
        return text

    monkeypatch.setattr(Path, "read_text", read_text)
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)
