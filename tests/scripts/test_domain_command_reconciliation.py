# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Issue 2083: a new test path must not silently miss every domain gate command.

The real-tree cases add test files to discovery without writing them. The
fixture cases build a two-domain repository. No engineering values are used.
"""

import json
from pathlib import Path

import pytest

from scripts.ci.domain_command_reconciliation import LEDGER, findings, load_ledger

ROOT = Path(__file__).resolve().parents[2]
READER = '''        run: |
          command=$(python - <<'PY'
          import os
          import yaml
          with open(".claude/quality-gates.yaml", encoding="utf-8") as handle:
              gates = yaml.safe_load(handle)["gates"]
          command = gates[os.environ["GATE_NAME"]]["command"]
{extension}          print(command)
          PY
          )
'''
REASONS = {"owned-unrun": "reviewed", "unowned-unrun": "reviewed", "run-by-another-shard": "reviewed"}


def test_current_configuration_is_reconciled():
    assert findings(ROOT) == []


def test_ledger_reasons_are_stated_and_entries_sorted():
    reasons, paths = load_ledger(ROOT / LEDGER)
    assert set(paths.values()) <= set(reasons)
    assert all(text.strip() for text in reasons.values())
    assert list(paths) == sorted(paths)


@pytest.mark.parametrize("path,kind", [
    # The issue's own case: a new folder beside existing solver tests.
    ("tests/solvers/smoke_2083/test_probe.py", None),
    # The later comment's case: a folder owned by the subsea row but not run.
    ("tests/riser_database/test_probe_2083.py", "owned-unrun"),
    ("tests/probe_2083/test_probe.py", "unowned-unrun"),
])
def test_unregistered_new_test_path_is_rejected(path, kind):
    problems = findings(ROOT, extra_files=(path,))
    assert len(problems) == 1 and problems[0].startswith(path + ": no shard chosen")
    if kind:
        assert f"({kind})" in problems[0]


def test_new_file_under_an_executed_root_passes():
    assert findings(ROOT, extra_files=("tests/subsea/test_probe_2083.py",)) == []


def make_repo(tmp_path, gates, owners, *, sweep_extension=""):
    """Build a repository with the real detector and the given gates and rows."""
    root = tmp_path / "repo"
    for name in ("tests/alpha/test_a.py", "tests/beta/test_b.py", "tests/gamma/test_g.py"):
        (root / name).parent.mkdir(parents=True, exist_ok=True)
        (root / name).write_text("def test_example(): pass\n", encoding="utf-8")
    (root / "pytest.ini").write_text("[pytest]\ntestpaths=tests\npython_files=test_*.py\n",
                                     encoding="utf-8")
    (root / "tests/DOMAINS.md").write_text(
        "".join(f"| {d} | {' '.join(f'`{r}`' for r in rs)} |\n" for d, rs in owners.items()),
        encoding="utf-8",
    )
    detector = root / "scripts/ci/detect_touched_domains.py"
    detector.parent.mkdir(parents=True)
    detector.write_bytes((ROOT / "scripts/ci/detect_touched_domains.py").read_bytes())
    (root / ".claude").mkdir()
    (root / ".claude/quality-gates.yaml").write_text("gates:\n" + "".join(
        f"  tests-{d}:\n    test_roots: {json.dumps(rs)}\n"
        f"    command: {json.dumps('python -m pytest ' + args)}\n"
        for d, (rs, args) in gates.items()
    ), encoding="utf-8")
    workflows = root / ".github/workflows"
    workflows.mkdir(parents=True)
    for name, extension in [("quality-gates-by-domain", ""), ("full-matrix-sweep", sweep_extension)]:
        (workflows / f"{name}.yml").write_text(READER.format(extension=extension), encoding="utf-8")
    return root


BASE_GATES = {"alpha": (["tests/alpha/"], "tests/alpha/"), "beta": (["tests/beta/"], "tests/beta/")}
BASE_OWNERS = {"alpha": ["tests/alpha/"], "beta": ["tests/beta/"]}
EMPTY = (REASONS, {})


def test_fixture_with_unowned_unrun_file_needs_a_ledger_entry(tmp_path):
    root = make_repo(tmp_path, BASE_GATES, BASE_OWNERS)
    problems = findings(root, ledger=EMPTY)
    assert problems == [
        "tests/gamma/test_g.py: no shard chosen for a change to this file runs it "
        f"(unowned-unrun); add it to the owning gate command and test_roots, or list it in {LEDGER}"
    ]
    # An intentional, reviewed exclusion passes.
    assert findings(root, ledger=(REASONS, {"tests/gamma/test_g.py": "unowned-unrun"})) == []


def test_fully_registered_root_passes(tmp_path):
    gates = {**BASE_GATES, "alpha": (["tests/alpha/", "tests/gamma/"], "tests/alpha/ tests/gamma/")}
    owners = {**BASE_OWNERS, "alpha": ["tests/alpha/", "tests/gamma/"]}
    assert findings(make_repo(tmp_path, gates, owners), ledger=EMPTY) == []


def test_ownership_and_test_roots_without_command_are_rejected(tmp_path):
    gates = {**BASE_GATES, "alpha": (["tests/alpha/", "tests/gamma/"], "tests/alpha/")}
    owners = {**BASE_OWNERS, "alpha": ["tests/alpha/", "tests/gamma/"]}
    problems = findings(make_repo(tmp_path, gates, owners), ledger=EMPTY)
    assert problems[0] == (
        "tests-alpha: no command selects 1 test file(s) under test_roots entry tests/gamma, "
        "first tests/gamma/test_g.py"
    )
    assert problems[1].startswith("tests/gamma/test_g.py: no shard chosen") and "(owned-unrun)" in problems[1]
    assert len(problems) == 2


def test_command_outside_test_roots_is_rejected(tmp_path):
    gates = {**BASE_GATES, "alpha": (["tests/alpha/"], "tests/alpha/ tests/gamma/")}
    problems = findings(make_repo(tmp_path, gates, BASE_OWNERS), ledger=EMPTY)
    assert problems == [
        "tests-alpha: command selects 1 test file(s) outside test_roots, first tests/gamma/test_g.py"
    ]


def test_missing_test_root_is_rejected(tmp_path):
    gates = {**BASE_GATES, "beta": (["tests/beta/", "tests/delta/"], "tests/beta/")}
    problems = findings(make_repo(tmp_path, gates, BASE_OWNERS), ledger=(REASONS, {
        "tests/gamma/test_g.py": "unowned-unrun"}))
    assert problems == ["tests-beta: test_roots entry tests/delta/ does not exist"]


def test_missing_command_operand_fails_closed(tmp_path):
    gates = {**BASE_GATES, "beta": (["tests/beta/"], "tests/beta/ tests/delta/")}
    with pytest.raises(ValueError, match="missing pytest operand"):
        findings(make_repo(tmp_path, gates, BASE_OWNERS), ledger=EMPTY)


def test_reviewed_ignore_of_a_file_another_shard_runs_passes(tmp_path):
    gates = {
        "alpha": (["tests/alpha/"], "tests/alpha/ --ignore tests/alpha/test_a.py"),
        "beta": (["tests/beta/", "tests/alpha/test_a.py"], "tests/beta/ tests/alpha/test_a.py"),
    }
    owners = {"alpha": ["tests/alpha/"], "beta": ["tests/beta/", "tests/alpha/test_a.py"]}
    ledger = (REASONS, {"tests/gamma/test_g.py": "unowned-unrun"})
    assert findings(make_repo(tmp_path, gates, owners), ledger=ledger) == []
    # The same exclusion with no other shard running the file is an omission.
    gates["beta"] = (["tests/beta/"], "tests/beta/")
    problems = findings(make_repo(tmp_path / "unrun", gates, owners), ledger=ledger)
    assert problems[0].startswith("tests-alpha: no command selects 1 test file(s) under test_roots")
    assert problems[1].startswith("tests/alpha/test_a.py: no shard chosen") and "(owned-unrun)" in problems[1]


def test_owner_that_does_not_run_its_file_is_rejected(tmp_path):
    owners = {**BASE_OWNERS, "beta": ["tests/beta/", "tests/alpha/test_a.py"]}
    owners["alpha"] = ["tests/alpha/test_other.py"]
    ledger = (REASONS, {"tests/gamma/test_g.py": "unowned-unrun"})
    problems = findings(make_repo(tmp_path, BASE_GATES, owners), ledger=ledger)
    assert len(problems) == 1 and "(run-by-another-shard)" in problems[0]


def test_workflow_specific_command_extension_is_rejected(tmp_path):
    extension = '          if os.environ["GATE_NAME"] == "tests-alpha":\n              command += " tests/gamma/"\n'
    root = make_repo(tmp_path, BASE_GATES, BASE_OWNERS, sweep_extension=extension)
    problems = findings(root, ledger=(REASONS, {"tests/gamma/test_g.py": "unowned-unrun"}))
    assert problems == [
        ".github/workflows/full-matrix-sweep.yml: tests-alpha selects different files from "
        ".github/workflows/quality-gates-by-domain.yml"
    ]


@pytest.mark.parametrize("entry,reason,expected", [
    ("tests/alpha/test_a.py", "unowned-unrun", "tests/alpha/test_a.py is no longer an omission"),
    ("tests/gamma/test_g.py", "owned-unrun", "tests/gamma/test_g.py is listed as owned-unrun but is unowned-unrun"),
    ("tests/gamma/test_g.py", "unexplained", "tests/gamma/test_g.py names unknown reason unexplained"),
])
def test_stale_or_unexplained_exclusions_are_rejected(tmp_path, entry, reason, expected):
    root = make_repo(tmp_path, BASE_GATES, BASE_OWNERS)
    paths = {"tests/gamma/test_g.py": "unowned-unrun", entry: reason}
    problems = findings(root, ledger=(REASONS, paths))
    assert any(problem.startswith(f"{LEDGER}: {expected}") for problem in problems)


def test_guard_runs_in_the_hosted_harness():
    text = (ROOT / ".github/workflows/quality-gates-by-domain.yml").read_text(encoding="utf-8")
    harness = text.split("- name: Run harness tests\n", 1)[1].split("- name:", 1)[0]
    assert Path(__file__).resolve().relative_to(ROOT).as_posix() in harness.split()
