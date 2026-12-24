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


def test_a_red_run_opens_or_updates_one_issue_named_for_the_merge():
    found = steps()
    report, issue = found["Write the main-red report"], found["Open or update the main-red issue"]
    assert report["if"] == issue["if"] == "failure()"
    assert 'title="main red after ${MERGE_SHA:0:7}"' in issue["run"]
    assert "gh issue comment" in issue["run"] and "gh issue create" in issue["run"]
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


# Follow-up to #6526 (after-merge read): a red run must always file an issue.
GITHUB_BODY_LIMIT = 65536  # "Body is too long (maximum is 65536 characters)", the issues API 422 message


def run_report(tmp_path, reports):
    """Run the report heredoc in a fresh repo with the given JUnit files; return the body."""
    repo = tmp_path / "repo"
    (repo / "reports/fast-gate").mkdir(parents=True, exist_ok=True)
    git = ["git", "-C", str(repo)]
    subprocess.run([*git, "init", "-q"], check=True)
    subprocess.run([*git, "-c", "user.name=T", "-c", "user.email=t@example.invalid",
                    "commit", "-q", "--allow-empty", "-m", "fix(x): merged change (#1)"], check=True)
    sha = subprocess.run([*git, "rev-parse", "HEAD"], check=True, capture_output=True, text=True).stdout.strip()
    for name, text in reports.items():
        (repo / "reports/fast-gate" / name).write_text(text, encoding="utf-8")
    script = steps()["Write the main-red report"]["run"]
    code = script.split("<<'PY'\n", 1)[1].rsplit("PY", 1)[0]
    env = {**os.environ, "MERGE_SHA": sha, "RUN_URL": "https://example.invalid/run/1", "RUNNER_TEMP": str(tmp_path)}
    done = subprocess.run([sys.executable, "-c", code], cwd=repo, env=env, capture_output=True, text=True)
    assert done.returncode == 0, done.stderr
    return (tmp_path / "main-red.md").read_text(encoding="utf-8")


SAMPLE = ('<testsuites><testsuite tests="3" failures="1" errors="1">'
          '<testcase classname="tests.a.test_one" name="test_ok"/>'
          '<testcase classname="tests.a.test_one" name="test_bad"><failure message="x"/></testcase>'
          '<testcase classname="tests.b.test_two" name="test_err"><error message="y"/></testcase>'
          "</testsuite></testsuites>")


def test_report_lists_an_empty_junit_file_as_unreadable(tmp_path):
    body = run_report(tmp_path, {"junit.xml": "", "junit-1.xml": SAMPLE})
    assert "unreadable report junit.xml" in body
    assert "Failing tests (2):" in body and "`tests.b.test_two::test_err`" in body


def test_report_lists_a_truncated_junit_file_as_unreadable(tmp_path):
    body = run_report(tmp_path, {"junit-1.xml": SAMPLE[:60]})
    assert "unreadable report junit-1.xml" in body
    assert "Failing tests (0):" in body


def test_report_caps_the_list_under_the_github_body_limit(tmp_path):
    cases = "".join(f'<testcase classname="tests.domain.module.test_file_{i:04d}" '
                    f'name="test_case_with_a_long_parametrised_id[{"x" * 40}-{i}]"><error message="e"/></testcase>'
                    for i in range(1000))
    body = run_report(tmp_path, {"junit.xml": f"<testsuites><testsuite>{cases}</testsuite></testsuites>"})
    assert len(body) < GITHUB_BODY_LIMIT
    assert "Failing tests (1000):" in body
    assert body.count("\n- `") == 200
    assert "test_file_0199" in body and "test_file_0200" not in body
    assert "... and 800 more; see the main-after-merge artifact" in body


def test_report_with_reports_but_no_failure_says_so(tmp_path):
    body = run_report(tmp_path, {"junit.xml": '<testsuite><testcase classname="c" name="t"/></testsuite>'})
    assert "Failing tests (0):\n- no failing test in the reports; see the run log" in body


def test_issue_step_files_a_fallback_body_when_the_report_is_missing(tmp_path):
    bin_dir = tmp_path / "bin"
    bin_dir.mkdir()
    log = tmp_path / "gh.log"
    gh = bin_dir / "gh"
    # A stand-in gh: "issue list" finds no open issue; "issue create" records its body file's text.
    gh.write_text('#!/usr/bin/env python3\nimport sys, pathlib\nargs = sys.argv[1:]\n'
                  'if args[:2] == ["issue", "create"]:\n'
                  '    body = pathlib.Path(args[args.index("--body-file") + 1]).read_text()\n'
                  f'    pathlib.Path({str(log)!r}).write_text(" ".join(args) + "\\n" + body)\n',
                  encoding="utf-8")
    gh.chmod(0o755)
    env = {**os.environ, "PATH": f"{bin_dir}{os.pathsep}{os.environ['PATH']}", "RUNNER_TEMP": str(tmp_path),
           "MERGE_SHA": "0123456789abcdef", "RUN_URL": "https://example.invalid/run/1"}
    done = subprocess.run(["bash", "-e", "-c", steps()["Open or update the main-red issue"]["run"]],
                          env=env, capture_output=True, text=True)
    assert done.returncode == 0, done.stderr
    filed = log.read_text(encoding="utf-8")
    assert "--title main red after 0123456" in filed
    assert "Main is red after merge 0123456" in filed and "https://example.invalid/run/1" in filed
    assert "report step wrote no report" in filed


def test_report_cuts_very_long_test_ids(tmp_path):
    cases = "".join(f'<testcase classname="c" name="t{i}[{"y" * 5000}]"><failure/></testcase>' for i in range(1000))
    body = run_report(tmp_path, {"junit.xml": f"<testsuite>{cases}</testsuite>"})
    assert len(body) < GITHUB_BODY_LIMIT
    assert body.count("\n- `") == 200 and "...`" in body


def test_report_lists_a_directory_named_like_a_report_as_unreadable(tmp_path):
    (tmp_path / "repo/reports/fast-gate/junit-9.xml").mkdir(parents=True)
    body = run_report(tmp_path, {"junit-1.xml": SAMPLE})
    assert "unreadable report junit-9.xml" in body and "Failing tests (2):" in body
