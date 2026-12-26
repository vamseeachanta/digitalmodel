"""Pilot P51: every push to main re-runs the merged commit's fast-gate selection
with slow tests kept, and a red run opens one "main red after <short sha>" issue."""

import os
from pathlib import Path
import subprocess
import sys

import yaml

ROOT = Path(__file__).resolve().parents[2]
WORKFLOW = ROOT / ".github/workflows/main-after-merge.yml"


def load() -> dict:
    return yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))


def steps() -> dict:
    return {step["name"]: step for step in load()["jobs"]["main-tests"]["steps"]}


def test_runs_on_every_push_to_main_with_issue_rights_only():
    workflow = load()
    triggers = workflow["on"] if "on" in workflow else workflow[True]
    assert triggers == {"push": {"branches": ["main"]}}
    assert workflow["permissions"] == {"issues": "write"}
    assert workflow["concurrency"]["cancel-in-progress"] is False
    assert "github.sha" in workflow["concurrency"]["group"]
    assert workflow["jobs"]["main-tests"]["runs-on"] == "ubuntu-latest"


def test_selects_the_merge_as_the_pr_gate_and_keeps_slow_tests():
    found = steps()
    select = found["Select test files"]["run"]
    assert "fast_gate.py select --pr" in select and "--base HEAD^1 --head HEAD" in select
    assert "--slow-seconds inf" in select and "--harness-slow-seconds inf" in select
    run = found["Run the selected tests"]
    assert "fast_gate.py run --enforce" in run["run"]
    assert '--markers ""' in run["run"]
    assert not {"if", "continue-on-error"} & set(run)
    setup = found["Install uv and Python 3.12 (with cache)"]
    pr_setup = next(step for step in yaml.safe_load(
        (ROOT / ".github/workflows/pr-fast.yml").read_text(encoding="utf-8"))["jobs"]["pr-tests"]["steps"]
        if step.get("uses", "").startswith("astral-sh/setup-uv@"))
    assert setup["uses"] == pr_setup["uses"] and setup["with"] == pr_setup["with"]


def test_a_red_run_files_through_the_main_red_issue_script():
    found = steps()
    report, issue = found["Write the main-red report"], found["Open or update the main-red issue"]
    assert report["if"] == issue["if"] == "failure()"
    # P130: tests/workflows/test_main_red_issue.py checks the comment-or-create routing.
    assert 'python scripts/ci/main_red_issue.py --sha "$MERGE_SHA"' in issue["run"]
    assert issue["env"]["GH_TOKEN"] == "${{ github.token }}"


def test_report_names_the_merge_and_the_failing_tests(tmp_path):
    repo = tmp_path / "repo"
    (repo / "reports/fast-gate").mkdir(parents=True)
    git = ["git", "-C", str(repo)]
    subprocess.run([*git, "init", "-q"], check=True)
    subprocess.run([*git, "-c", "user.name=T", "-c", "user.email=t@example.invalid",
                    "commit", "-q", "--allow-empty", "-m", "fix(x): merged change (#1)"], check=True)
    sha = subprocess.run([*git, "rev-parse", "HEAD"], check=True, capture_output=True, text=True).stdout.strip()
    (repo / "reports/fast-gate/junit-1.xml").write_text(
        '<testsuites><testsuite tests="3" failures="1" errors="1">'
        '<testcase classname="tests.a.test_one" name="test_ok"/>'
        '<testcase classname="tests.a.test_one" name="test_bad"><failure message="x"/></testcase>'
        '<testcase classname="tests.b.test_two" name="test_err"><error message="y"/></testcase>'
        "</testsuite></testsuites>", encoding="utf-8")
    script = steps()["Write the main-red report"]["run"]
    code = script.split("<<'PY'\n", 1)[1].rsplit("PY", 1)[0]
    env = {**os.environ, "MERGE_SHA": sha, "RUN_URL": "https://example.invalid/run/1", "RUNNER_TEMP": str(tmp_path)}
    subprocess.run([sys.executable, "-c", code], cwd=repo, env=env, check=True)
    body = (tmp_path / "main-red.md").read_text(encoding="utf-8")
    assert body.startswith(f"Main is red after merge {sha[:7]}: fix(x): merged change (#1)")
    assert "Failing tests (2):" in body
    assert "`tests.a.test_one::test_bad`" in body and "`tests.b.test_two::test_err`" in body
    assert "test_ok" not in body


def test_each_merge_builds_and_publishes_the_full_report_inventory():
    """Issue #8157: discovery counts are built after merge, not stored by report PRs."""
    found = steps()
    names = list(found)
    build = found["Build the capability report inventory"]
    assert "scripts/reporting/capability_report_inventory.py" in build["run"]
    assert "--with-discovery" in build["run"] and '"$RUNNER_TEMP/capability-report-inventory"' in build["run"]
    assert "continue-on-error" not in build and build["if"] == "${{ !cancelled() }}"
    upload = found["Upload the capability report inventory"]
    assert upload["with"]["path"] == "${{ runner.temp }}/capability-report-inventory/"
    assert names.index("Run the selected tests") < names.index("Build the capability report inventory")
    assert names.index("Build the capability report inventory") < names.index("Write the main-red report")
