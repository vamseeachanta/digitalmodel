"""Run the CLI in a tiny Git repo with real scans and a synthetic fast gate."""

from __future__ import annotations

import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = "scripts/reusable/pr_prepare.py"
ARGS = ("--fragment", "123-example", "--entry", "Report the selected case.")
FRAGMENT = "changelog.d/123-example.md"

# Keep this test out of recursive PR gate selection. Simulate a prerequisite
# whose output the report builder needs, and check the actual prepared tree.
GATE = """
import json
from pathlib import Path
import sys

REGISTER_RECORD = "register.json"
REGISTER_NODES = ()

def pinned_nodes(changed, root):
    return {"nodes": []}

def recorded_runs(changed, root):
    return {"pages": ["page.py"]}

if __name__ == "__main__":
    args = sys.argv
    out = Path(args[args.index("--out") + 1])
    if args[1] == "select":
        assert "--pr" in args
        assert Path("docs/reports/modules/example/results.json").read_text(encoding="utf-8") == "true"
        data = dict(selected=["tests/test_case.py"], changed=["case.txt"], unrouted=[])
    else:
        assert "--enforce" in args
        data = dict(verdict="pass", selected_count=1, junit={"tests": 2})
    out.write_text(json.dumps(data), encoding="utf-8")
"""

PAGES = """
from types import SimpleNamespace

def select_generators(names):
    return [SimpleNamespace(script=names[0], prerequisites=["input.py"])]

def regenerate(root, entries):
    (root / "page.txt").write_text("true", encoding="utf-8")
    return []

def all_registered_outputs(root, entries):
    return {root / "page.txt"}
"""

BUILDER = """
import sys
from pathlib import Path

dest = Path(sys.argv[sys.argv.index("--output-dir") + 1])
dest.mkdir(parents=True)
(dest / "results.json").write_bytes(Path("page.txt").read_bytes())
(dest / "manifest.json").write_bytes(Path("docs/reports/modules/example/manifest.json").read_bytes())
"""


def command(repo, *args, check=True):
    env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_") and k != "PYTHONPATH"}
    return subprocess.run(args, cwd=repo, capture_output=True, text=True, encoding="utf-8",
                          check=check, env=env)


def commit(repo, message):
    command(repo, "git", "add", ".")
    command(repo, "git", "-c", "user.name=test", "-c", "user.email=test@invalid",
            "-c", "commit.gpgsign=false", "commit", "-qm", message)


@pytest.fixture
def repo(tmp_path):
    command(tmp_path, "git", "init", "-q")
    for name in (SCRIPT, "scripts/ci/pr_legal_scans.py", "scripts/changelog_fragments.py",
                 "scripts/legal/check_identifiers.py", "scripts/legal/check_numeric_text.py",
                 ".legal-deny-list.yaml", ".legal-uninspectable-baseline.txt"):
        (tmp_path / name).parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(ROOT / name, tmp_path / name)
    builder = "scripts/reports/build_example_module_report.py"
    files = {
        "scripts/ci/fast_gate.py": GATE,
        "scripts/check_generated_html.py": PAGES,
        "changelog.d/README.md": "Fragments",
        "page.txt": "false",
        builder: BUILDER,
        "docs/reports/modules/example/manifest.json": json.dumps({
            "sources": {"page.txt": "", builder: ""}, "artifacts": {"results.json": ""}
        }),
        "docs/reports/modules/example/results.json": "false",
        "data.json": "[1]",
    }
    for name, contents in files.items():
        (tmp_path / name).parent.mkdir(parents=True, exist_ok=True)
        (tmp_path / name).write_text(contents, encoding="utf-8")
    commit(tmp_path, "base")
    command(tmp_path, "git", "update-ref", "refs/remotes/origin/main", "HEAD")
    (tmp_path / "case.txt").write_text("new", encoding="utf-8")
    commit(tmp_path, "add example")
    return tmp_path


def prepare(repo, *args):
    return command(repo, sys.executable, SCRIPT, *args, check=False)


def test_preview_build_selection_and_repeat(repo):
    head = command(repo, "git", "rev-parse", "HEAD").stdout
    preview = prepare(repo, *ARGS, "--dry")
    assert preview.returncode == 0, preview.stderr
    assert "Fast gate pending" in preview.stdout
    assert not command(repo, "git", "status", "--porcelain").stdout
    first = prepare(repo, *ARGS)
    assert first.returncode == 0, first.stderr
    assert "input.py`, `page.py`, `scripts/reports/build_example_module_report.py" in first.stdout
    assert "tests/test_case.py" in first.stdout
    assert "Fast gate pass" in first.stdout
    assert (repo / FRAGMENT).read_bytes() == b"- Report the selected case.\n"
    assert (repo / "docs/reports/modules/example/results.json").read_bytes() == b"true"
    second = prepare(repo, *ARGS)
    assert second.returncode == 0, second.stderr
    assert first.stdout == second.stdout
    assert head == command(repo, "git", "rev-parse", "HEAD").stdout
    assert not command(repo, "git", "diff", "--cached", "--name-only").stdout


def test_missing_unsafe_and_conflicting_inputs(repo):
    for args in [(), ("--fragment", "../escape", "--entry", "x"),
                 (*ARGS, "--base=--help"), (*ARGS, "--entry", "one\ntwo")]:
        result = prepare(repo, *args)
        assert result.returncode != 0 and "pr_prepare:" in result.stderr
        assert not (repo / FRAGMENT).exists()
    (repo / FRAGMENT).write_bytes(b"- Keep this.\n")
    result = prepare(repo, *ARGS)
    assert result.returncode != 0 and "refusing to replace" in result.stderr
    assert (repo / FRAGMENT).read_bytes() == b"- Keep this.\n"
    assert (repo / "page.txt").read_bytes() == b"false"


def test_numeric_change_requires_reason_on_tip(repo):
    (repo / "data.json").write_bytes(b"[2]")
    commit(repo, "Update\n\nNumbers-changed: synthetic fixture")
    declared = prepare(repo, *ARGS, "--dry")
    assert declared.returncode == 0, declared.stderr
    (repo / "case.txt").write_bytes(b"newer")
    commit(repo, "another change")
    result = prepare(repo, *ARGS)
    assert result.returncode == 1, result.stderr
    assert "Numbers-changed:\n" in result.stdout and "data.json" in result.stdout
    assert "declaration missing" in result.stdout
    assert not (repo / FRAGMENT).exists()


def test_nested_fragment_is_ignored_by_release(repo):
    nested = repo / "changelog.d/feature/9195-fix.md"
    nested.parent.mkdir()
    nested.write_bytes(b"- Fix the report.\n")
    commit(repo, "add nested fragment")
    result = prepare(repo, "--dry")
    assert result.returncode != 0 and "supply --fragment" in result.stderr


@pytest.mark.parametrize("change", ["edit", "commit", "none"])
def test_in_place_gate_requires_unchanged_checkout(repo, change):
    (repo / FRAGMENT).write_bytes(b"- Fix the report.\n")
    gate = GATE.replace('["page.py"]', '[]')  # No builders, so prepare runs in place.
    gate = gate.replace('== "true"', '== "false"')  # The report stays at its base value.
    if change == "edit":
        gate += """
    if args[1] == "run":
        Path("case.txt").write_bytes(b"changed during tests")
"""
    elif change == "commit":
        gate += """
    if args[1] == "run":
        import subprocess
        subprocess.run(["git", "-c", "user.name=test", "-c", "user.email=test@invalid",
                        "commit", "--allow-empty", "-qm", "move HEAD"], check=True)
"""
    (repo / "scripts/ci/fast_gate.py").write_text(gate, encoding="utf-8")
    commit(repo, "prepare in place")
    result = prepare(repo)
    if change == "none":
        assert result.returncode == 0, result.stderr
    else:
        assert result.returncode != 0 and "changed during" in result.stderr
        assert "Fast gate pass" not in result.stdout
