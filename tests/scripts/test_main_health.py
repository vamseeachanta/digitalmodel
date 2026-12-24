"""Exercise the health command offline, including an unrelated green run."""

import importlib.util
import json
import os
import subprocess
import sys
from pathlib import Path

SCRIPT = Path(__file__).resolve().parents[2] / "scripts/ci/main_health.py"


def test_main_health(tmp_path):
    gh = tmp_path / "gh"
    gh.write_text(
        f"#!{sys.executable}\n"
        + """
import datetime, json, os, sys
case = os.environ["CASE"]
endpoint = sys.argv[2]
head = "a" * 40
def run(name, sha=head, result="success"):
    return dict(path=".github/workflows/" + name, id=1, event="push",
                head_sha=sha, status="completed", conclusion=result)
if case == "error":
    sys.exit(1)
if endpoint.endswith("commits/main"):
    print("b"*40 if case == "moving" and os.path.exists("seen") else head)
    if case == "moving": open("seen","wb").close()
elif "event=push" in endpoint and "head_sha="+head in endpoint:
    names = "repo-structure.yml pages.yml".split()
    runs = [run(name) for name in names]
    if case == "missing":
        runs[0]["head_sha"] = "b" * 40
    elif case == "pending":
        runs[0].update(status="queued", conclusion=None)
    else:
        runs[0]["conclusion"] = "success" if case in ("moving","night") else case
    print(json.dumps(dict(workflow_runs=runs)))
elif "event=schedule" in endpoint:
    night = run("full-matrix-sweep.yml")
    if case == "night": night["conclusion"] = "failure"
    night.update(event="schedule", created_at=datetime.datetime.now(datetime.UTC).isoformat())
    print(json.dumps(dict(workflow_runs=[night])))
elif "jobs?" in endpoint:
    print(2)
elif endpoint.endswith("jobs/2/logs"):
    print("FAILED tests/test_value.py::test_case[2] - details")
    print("FAIL tests/js/sample.test.js")
else:
    sys.exit(1)
""",
        encoding="utf-8",
    )
    gh.chmod(0o700)
    ssh = tmp_path / "ssh"
    ssh.write_text("#!/bin/sh\nexit 1\n", encoding="utf-8")
    ssh.chmod(0o700)
    for case in (
        "success",
        "failure",
        "missing",
        "cancelled",
        "pending",
        "moving",
        "night",
        "error",
    ):
        result = subprocess.run(
            [sys.executable, str(SCRIPT), "--dry-run"],
            env={**os.environ, "CASE": case, "PATH": str(tmp_path)},
            cwd=tmp_path,
            capture_output=True,
            text=True,
            timeout=15,
        )
        data = json.loads(result.stdout)
        assert result.returncode == int(case != "success")
        assert data["healthy"] == (case == "success")
        if case != "error":
            assert data["commit"] == "a" * 40
        if case == "failure":
            assert data["failing_tests"] == [
                "tests/js/sample.test.js",
                "tests/test_value.py::test_case[2]",
            ]


def test_main_health_needs_no_per_merge_gate_runs():
    """Neither gate workflow runs on a push to main (22 Dec 2026), so neither is required."""
    spec = importlib.util.spec_from_file_location("main_health", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    assert module.REQUIRED == {"repo-structure.yml"}
