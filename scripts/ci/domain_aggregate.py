"""Validate the four PR fast gate reports before the native check can succeed."""

import json
import os
from pathlib import Path

RUNNERS = range(1, 5)


def check_fork_jobs(jobs, head, run, attempt):
    """Check individual conclusions even when the matrix result says success."""
    names = [f"PR tests (runner {i})" for i in RUNNERS]
    passed = []
    for job in jobs:
        # pr-base-change.yml prefixes names when calling pr-fast.yml.
        name = job["name"].split(" / ")[-1]
        if name not in names:
            continue
        if (job["head_sha"] != head or str(job["run_id"]) != run
                or str(job["run_attempt"]) != attempt or job["status"] != "completed"
                or job["conclusion"] != "success"):
            raise ValueError(f"{name} did not pass for this head and attempt")
        passed.append(name)
    if sorted(passed) != names:
        raise ValueError("Expected exactly four completed fork runners")


def aggregate(root, prefix, status):
    if status != "success":
        raise ValueError(f"PR tests did not succeed ({status})")
    ids = [f"{prefix}-{i}" for i in RUNNERS]
    if sorted(path.name for path in root.glob(f"{prefix}-*")) != ids:
        raise ValueError("Expected one report from each of the four runners")

    expected = None
    combined = []
    tests = 0
    for report_id in ids:
        folder = root / report_id
        selection = json.loads((folder / "selection.json").read_text(encoding="utf-8"))
        result = json.loads((folder / "result.json").read_text(encoding="utf-8"))
        if selection["report_id"] != report_id or result["report_id"] != report_id:
            raise ValueError(f"Stale or misplaced report for {report_id}")
        if expected is None:
            expected = selection["all_selected"]
            if not isinstance(expected, list) or not expected or expected != sorted(set(expected)):
                raise ValueError("Invalid full PR test selection")
        selected = selection["selected"]
        if selection["all_selected"] != expected or not isinstance(selected, list):
            raise ValueError("Inconsistent PR test selections")
        if (result["verdict"] != "pass" or type(result["selected_count"]) is not int
                or result["selected_count"] != len(selected)):
            raise ValueError(f"Incomplete or failed PR tests for {report_id}")
        counts = result["junit"]
        if (type(counts["tests"]) is not int or counts["tests"] <= 0
                or counts["errors"] != 0 or counts["failures"] != 0):
            raise ValueError(f"Invalid or failed JUnit results for {report_id}")
        # A positive total alone could hide a lost report from a later group.
        for index in range(len(selection["groups"]) or 1):
            junit = folder / (f"junit-{index}.xml" if index else "junit.xml")
            if not junit.is_file() or not junit.stat().st_size:
                raise ValueError(f"Missing JUnit report {junit.name} for {report_id}")
        combined.extend(selected)
        tests += counts["tests"]
    if sorted(combined) != expected:
        raise ValueError("Incomplete or overlapping PR test selection")
    return f"{len(expected)} files or nodes, {tests} tests across four runners"


def main():
    env = os.environ
    root = Path(env["RUNNER_TEMP"])
    head, run, attempt = env["PR_HEAD_SHA"], env["GITHUB_RUN_ID"], env["GITHUB_RUN_ATTEMPT"]
    prefix = f"pr-fast-gate-{run}-{attempt}-{head}"
    if not head or not run or not attempt or prefix != env["REPORT_PREFIX"]:
        raise ValueError("Missing or inconsistent PR identity")
    if not env["PARTITIONS"]:
        jobs = json.loads((root / "fork-jobs.json").read_text(encoding="utf-8"))
        check_fork_jobs(jobs["jobs"], head, run, attempt)
        root /= "fork-reports"
    summary = aggregate(root, prefix, env["RESULT"])
    with open(env["GITHUB_STEP_SUMMARY"], "a", encoding="utf-8") as stream:
        print(summary, file=stream)


if __name__ == "__main__":
    main()
