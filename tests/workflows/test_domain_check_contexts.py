"""Domain check contexts: full-sweep diagnostics stay apart from PR routing (#706).

docs/ci/domain-check-contexts.md records which workflow gives which check
context and which contexts main requires. These tests keep the workflows and
that note in step.
"""

from __future__ import annotations

import json
import os
import re
import subprocess
from pathlib import Path

import pytest

from scripts.ci import domain_aggregate
from tests.workflows.test_ci_triggers import load_workflow, rendered

ROOT = Path(__file__).resolve().parents[2]
NOTE = ROOT / "docs/ci/domain-check-contexts.md"
# Contexts the ruleset protect-main requires on main (read 24 Dec 2026).
REQUIRED = ("Domain test aggregate", "Run Quality Gates")


def triggers(filename: str) -> dict:
    workflow = load_workflow(filename)
    return workflow["on"] if "on" in workflow else workflow[True]


def job_names(filename: str) -> list[str]:
    return [job.get("name", key) for key, job in load_workflow(filename)["jobs"].items()]


def test_routing_workflow_has_no_scheduled_sweep():
    assert "schedule" not in triggers("quality-gates-by-domain.yml")
    assert "schedule" in triggers("full-matrix-sweep.yml")


def test_full_sweep_contexts_differ_from_routing_contexts():
    sweep = set(job_names("full-matrix-sweep.yml"))
    routing = set(job_names("quality-gates-by-domain.yml")) | set(job_names("pr-fast.yml"))
    assert "sweep-tests-${{ matrix.domain }}" in sweep
    assert "Full matrix sweep result" in sweep
    assert not sweep & routing
    assert not any(name.startswith("tests-") for name in sweep)
    assert not sweep & set(REQUIRED)


def test_required_contexts_are_stable_pull_request_aggregates():
    given = {"Domain test aggregate": "pr-fast.yml", "Run Quality Gates": "quality-gates.yml"}
    for context, filename in given.items():
        assert context in job_names(filename)
        assert "pull_request" in triggers(filename)
    for context in REQUIRED:
        assert "${{" not in context and "matrix" not in context


def test_note_records_enforcement_state_and_contexts():
    text = NOTE.read_text(encoding="utf-8")
    assert "no classic branch protection" in text
    assert "protect-main" in text
    for context in (*REQUIRED, "Full matrix sweep result", "sweep-tests-<domain>", "tests-<domain>"):
        assert f"`{context}`" in text
    # Every context named as required in the note is one of the stable aggregates.
    listed = re.findall(r"^\| `([^`]+)` \| required", text, flags=re.MULTILINE)
    assert sorted(listed) == sorted(REQUIRED)


def gate_env(tmp_path, head="a" * 40, run="17", attempt="2", fork=False):
    workflow = load_workflow("pr-fast.yml")
    prefix = rendered(workflow["env"]["REPORT_PREFIX"], {
        "github.run_id": run, "github.run_attempt": attempt, "github.event.pull_request.head.sha": head,
    })
    return {
        "PR_HEAD_SHA": head, "GITHUB_RUN_ID": run, "GITHUB_RUN_ATTEMPT": attempt,
        "REPORT_PREFIX": prefix, "RUNNER_TEMP": str(tmp_path), "RESULT": "success",
        "PARTITIONS": "" if fork else "1 2 3 4", "GITHUB_STEP_SUMMARY": str(tmp_path / "summary"),
    }


def reports(root, env):
    for runner, path in enumerate("abcd", 1):
        folder = root / f"{env['REPORT_PREFIX']}-{runner}"
        folder.mkdir(parents=True)
        (folder / "selection.json").write_text(json.dumps({
            "report_id": folder.name, "selected": [path], "all_selected": list("abcd"),
            "groups": [{"tests": [path]}],
        }))
        (folder / "junit.xml").write_text('<testsuite tests="3"/>')
        (folder / "result.json").write_text(json.dumps({
            "report_id": folder.name, "verdict": "pass", "selected_count": 1,
            "junit": {"tests": 3, "failures": 0, "errors": 0},
        }))
    return folder


@pytest.mark.parametrize("status", ["failure", "cancelled", "skipped", "in_progress", ""])
def test_unsuccessful_runner_blocks_even_with_four_pass_reports(tmp_path, status):
    env = gate_env(tmp_path)
    reports(tmp_path, env)
    with pytest.raises(ValueError, match="did not succeed"):
        domain_aggregate.aggregate(tmp_path, env["REPORT_PREFIX"], status)


@pytest.mark.parametrize("filename,update", [
    ("selection", {"all_selected": ["a", "b", "c"]}),
    ("selection", {"selected": ["a"]}),  # duplicate a and missing d
    ("selection", {"report_id": "old-selection"}),
    ("result", {"report_id": "old-result"}),
    ("result", {"selected_count": 0}),
    ("result", {"verdict": "fail"}),
    ("result", {"verdict": "cancelled"}),
    ("result", {"verdict": "skipped"}),
    ("result", {"junit": {"tests": 3, "failures": 1, "errors": 0}}),
    ("result", {"junit": {"tests": 0, "failures": 0, "errors": 0}}),
    ("result", None), ("selection", None),
])
def test_incomplete_nonpassing_or_stale_report_blocks(tmp_path, filename, update):
    env = gate_env(tmp_path)
    folder = reports(tmp_path, env)
    path = folder / f"{filename}.json"
    if update:
        path.write_text(json.dumps(json.loads(path.read_text()) | update))
    else:
        path.unlink()
    with pytest.raises((ValueError, FileNotFoundError)):
        domain_aggregate.aggregate(tmp_path, env["REPORT_PREFIX"], "success")


def test_lost_junit_file_blocks_even_with_positive_result(tmp_path):
    env = gate_env(tmp_path)
    last = reports(tmp_path, env)
    (last / "junit.xml").unlink()
    with pytest.raises(ValueError, match="Missing JUnit"):
        domain_aggregate.aggregate(tmp_path, env["REPORT_PREFIX"], "success")


@pytest.mark.parametrize("change", [{"attempt": "3"}, {"run": "18"}, {"head": "b" * 40}])
def test_partial_rerun_or_new_push_cannot_reuse_other_three_passes(tmp_path, monkeypatch, change):
    reports(tmp_path, gate_env(tmp_path))
    current = gate_env(tmp_path, **change)
    for key, value in current.items():
        monkeypatch.setenv(key, value)
    last = reports(tmp_path, current)
    last.rename(tmp_path / "held-back")
    with pytest.raises(ValueError, match="one report"):
        domain_aggregate.main()
    assert not (tmp_path / "summary").exists()
    (tmp_path / "held-back").rename(last)
    domain_aggregate.main()
    assert (tmp_path / "summary").read_text() == "4 files or nodes, 12 tests across four runners\n"


@pytest.mark.parametrize("change", [
    {"conclusion": "cancelled"}, {"conclusion": "skipped"}, {"conclusion": "failure"},
    {"status": "in_progress"}, {"run_attempt": 1}, {"run_id": 18}, {"head_sha": "b" * 40},
    {"name": "PR tests (runner 1)"}, None, {},
])
def test_fork_requires_each_current_job_and_its_report(tmp_path, monkeypatch, change):
    env = gate_env(tmp_path, fork=True)
    for key, value in env.items():
        monkeypatch.setenv(key, value)
    reports(tmp_path / "fork-reports", env)
    jobs = [
        {"name": f"PR tests (runner {n})", "status": "completed", "conclusion": "success",
         "run_attempt": 2, "run_id": 17, "head_sha": env["PR_HEAD_SHA"]}
        for n in range(1, 5)
    ]
    if change is None:
        jobs.pop()
    else:
        jobs[-1].update(change)
    (tmp_path / "fork-jobs.json").write_text(json.dumps({"jobs": jobs}))
    if change == {}:
        domain_aggregate.main()
        assert "12 tests" in (tmp_path / "summary").read_text()
    else:
        with pytest.raises(ValueError):
            domain_aggregate.main()
        assert not (tmp_path / "summary").exists()


@pytest.mark.parametrize("failed_worker", ["", "2"])
def test_simultaneous_finishes_are_joined_once_even_if_one_worker_fails(tmp_path, failed_worker):
    gate = load_workflow("pr-fast.yml")["jobs"]["domain-test-aggregate"]
    run = next(step["run"] for step in gate["steps"] if step.get("id") == "tests")
    env = gate_env(tmp_path)
    ready = tmp_path / "ready"
    ready.mkdir()
    (ready / "pyvenv.cfg").touch()
    env["UV_PROJECT_ENVIRONMENT"] = str(ready)
    for step in ("test-budget", "test-env"):
        (tmp_path / f"{step}.status").write_text("0")
        (tmp_path / f"{step}.log").touch()
    # The actual wait loop must collect every exit code. A bare wait would
    # lose the failure. Hold all four workers at a barrier before releasing.
    stub = """
    sudo() {
      test "$1" = mount
      echo "$6 $7" >> "$RUNNER_TEMP/mounts"
    }
    uv() {
      local id=${PWD%/repo}
      id=${id##*-}
      test "$UV_PROJECT_ENVIRONMENT" = "$RUNNER_TEMP/worker-$id/venv"
      touch "$RUNNER_TEMP/ready-$id"
      while [ "$(find "$RUNNER_TEMP" -name 'ready-*' | wc -l)" -lt 4 ]; do sleep 0.02; done
      echo "$id" >> "$RUNNER_TEMP/finished"
      test "$id" != "$FAILED_WORKER"
    }
    """
    proc = subprocess.run(["bash", "-e", "-c", stub + run], cwd=tmp_path, timeout=10,
                          env={**os.environ, **env, "FAILED_WORKER": failed_worker})
    mounts = (tmp_path / "mounts").read_text().splitlines()
    for runner in range(1, 5):
        scratch = tmp_path / f"worker-{runner}"
        assert (f"lowerdir={ready},upperdir={scratch}/venv-upper,workdir={scratch}/venv-work "
                f"{scratch}/venv") in mounts
    assert sorted((tmp_path / "finished").read_text().split()) == list("1234")
    assert proc.returncode == (1 if failed_worker else 0)
