"""Measure completed main-targeted PR workflows using read-only gh API calls."""

import argparse
from collections import Counter, defaultdict
from datetime import datetime, timezone
import json
import math
from pathlib import Path
import statistics
import subprocess


def api(endpoint):
    return json.loads(subprocess.check_output(
        ["gh", "api", "--method", "GET", endpoint], text=True, encoding="utf-8",
        creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0)))


def seconds(start, end):
    return (datetime.fromisoformat(end.replace("Z", "+00:00")) -
            datetime.fromisoformat(start.replace("Z", "+00:00"))).total_seconds()


def stats(values):
    values = sorted(values)
    return (statistics.median(values), values[math.ceil(.9 * len(values)) - 1])


def split_scenario(runs):
    """Sensitivity only: halve test steps, retaining other work and aggregate lag."""
    estimates, critical_steps = [], defaultdict(list)
    for run in runs:
        runners = [j for j in run["jobs"] if j["name"].startswith("PR tests (runner ")
                   and j["completed_at"] and j["conclusion"] != "skipped"]
        gates = [j for j in run["jobs"] if j["name"] == "Domain test aggregate"
                 and j["completed_at"] and j["conclusion"] != "skipped"]
        if len(runners) != 2 or len(gates) != 1:
            continue
        anchor = run["run_started_at"] if run["run_attempt"] > 1 else run["created_at"]
        finishes, adjusted = [], []
        for job in runners:
            finish = seconds(anchor, job["completed_at"])
            test_time = sum(seconds(s["started_at"], s["completed_at"])
                            for s in job["steps"] if s["name"] == "Run the selected tests"
                            and s.get("started_at") and s.get("completed_at"))
            finishes.append(finish)
            adjusted.append(finish - test_time / 2)
        critical = max(runners, key=lambda j: j["completed_at"])
        for step in critical["steps"]:
            if step.get("started_at") and step.get("completed_at") and step["conclusion"] != "skipped":
                critical_steps[step["name"]].append(seconds(step["started_at"], step["completed_at"]))
        estimates.append(seconds(anchor, gates[0]["completed_at"]) - max(finishes) + max(adjusted))
    return estimates, critical_steps


def collect(repo, count):
    root = f"repos/{repo}"
    rules = api(f"{root}/rules/branches/main")
    required = sorted({check["context"] for rule in rules
                       if rule["type"] == "required_status_checks"
                       for check in rule["parameters"]["required_status_checks"]})
    runs, page, associations = [], 1, {}
    cutoff = datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
    seen = set()
    while len(runs) < count:
        batch = api(f"{root}/actions/runs?event=pull_request&created=%3C%3D{cutoff}&per_page=100&page={page}")["workflow_runs"]
        if not batch:
            raise RuntimeError(f"Only {len(runs)} matching runs available")
        for run in batch:
            if run["id"] in seen or run["status"] != "completed" or run["updated_at"] > cutoff:
                continue
            seen.add(run["id"])
            pulls = run["pull_requests"]
            if not pulls:
                sha = run["head_sha"]
                if sha not in associations:
                    associations[sha] = api(f"{root}/commits/{sha}/pulls?per_page=100")
                pulls = associations[sha]
            if not any(pr["base"]["ref"] == "main" for pr in pulls):
                continue
            jobs, job_page = [], 1
            while True:
                payload = api(f"{root}/actions/runs/{run['id']}/attempts/{run['run_attempt']}/jobs?per_page=100&page={job_page}")
                jobs.extend(payload["jobs"])
                if len(jobs) >= payload["total_count"]:
                    break
                job_page += 1
            runs.append({key: run[key] for key in (
                "id", "name", "created_at", "run_started_at", "updated_at", "conclusion", "run_attempt")} | {
                "jobs": [{key: job.get(key) for key in (
                    "name", "created_at", "started_at", "completed_at", "conclusion", "steps")}
                    for job in jobs]})
            print(f"Measured {len(runs)}/{count}: {run['name']}", flush=True)
            if len(runs) == count:
                break
        page += 1
    return {"measured_at": datetime.now(timezone.utc).isoformat(),
            "repo": repo, "required": required, "runs": runs}


def render(data):
    workflows, jobs, steps, paths = (defaultdict(list) for _ in range(4))
    skipped = Counter()
    skipped_jobs = Counter()
    incomplete_jobs = Counter()
    for run in data["runs"]:
        # The API has no rerun enqueue timestamp; run_started_at is a proxy.
        anchor = run["run_started_at"] if run["run_attempt"] > 1 else run["created_at"]
        for job in run["jobs"]:
            if job["conclusion"] == "skipped":
                skipped_jobs[f"{run['name']} / {job['name']}"] += 1
            elif not job["started_at"] or not job["completed_at"]:
                incomplete_jobs[f"{run['id']} / {job['name']}"] += 1
        active = [j for j in run["jobs"] if j["conclusion"] != "skipped"
                  and j["started_at"] and j["completed_at"]]
        if not active:
            skipped[run["name"]] += 1
            continue
        start = min(j["started_at"] for j in active)
        end = max(j["completed_at"] for j in active)
        workflows[run["name"]].append((seconds(anchor, start), seconds(start, end)))
        for job in active:
            key = f"{run['name']} / {job['name']}"
            jobs[key].append((seconds(job["created_at"], job["started_at"]),
                              seconds(job["started_at"], job["completed_at"])))
            if job["name"] in data["required"]:
                paths[key].append(seconds(anchor, job["completed_at"]))
            for step in job["steps"]:
                if step["status"] == "completed" and step["conclusion"] != "skipped" and step.get("started_at") and step.get("completed_at"):
                    steps[f"{key} / {step['name']}"].append(seconds(step["started_at"], step["completed_at"]))
    lines = ["# PR check times", "", f"Measured: {data['measured_at']}", "",
             f"Sample: latest {len(data['runs'])} completed pull_request workflow runs targeting main, newest-created first; latest attempt only.",
             "Required checks from the live main branch rules: " + ", ".join(data["required"]) + ".", "",
             "Method: read-only gh api; paginated runs and attempt jobs. Empty PR associations are resolved through the commit/pulls endpoint (current base).",
             "Base attribution for missing associations is approximate: another PR sharing the commit may match; historical event-time base is unavailable.",
             "For reruns, run_started_at replaces workflow creation as the attempt anchor; rerun enqueue time is unavailable. New collections freeze a creation/completion cutoff and deduplicate IDs.",
             "Workflow queue = creation to first executed job start; runtime = first start to last job completion, including dependent-job waits.",
             "Job queue = job creation to start (may include dependency wait); runtime = completion minus start. GitHub does not expose pure runner queue separately.",
             "Skipped jobs and workflows without executed jobs are excluded from timings, counted below. Failed/cancelled executions remain included; these are not successful-only latency claims.",
             "Seconds; median and nearest-rank p90. No sum of parallel runtimes. Required path = workflow creation to required-job completion, including prerequisites.",
             "Rerun: `python scripts/ci/pr_check_times.py --repo OWNER/REPO`; optional `--snapshot FILE` saves evidence; `--input FILE` renders it offline.", ""]
    for label, groups in (("Workflow", workflows), ("Job", jobs)):
        lines.extend([f"| {label} | n | Queue median | Queue p90 | Run median | Run p90 |",
                      "|---|---:|---:|---:|---:|---:|"])
        for key, values in sorted(groups.items()):
            q, r = stats([v[0] for v in values]), stats([v[1] for v in values])
            lines.append(f"| {key} | {len(values)} | {q[0]:.1f} | {q[1]:.1f} | {r[0]:.1f} | {r[1]:.1f} |")
        lines.append("")
    lines.extend(["| Required completion path | n | Median | p90 |", "|---|---:|---:|---:|"])
    for key, values in sorted(paths.items()):
        a, b = stats(values)
        lines.append(f"| {key} | {len(values)} | {a:.1f} | {b:.1f} |")
    estimates, critical_steps = split_scenario(data["runs"])
    if estimates:
        a, b = stats(estimates)
        lines.extend(["", f"Four-runner sensitivity (n={len(estimates)}): median {a:.1f} s, p90 {b:.1f} s.",
                      "For each original runner, subtract half its selected-test step from its completion; take the later adjusted completion and retain the observed aggregate lag.",
                      "This optimistic estimate holds queues and other work fixed. Extra setup, serial files, generated pages and changed queue contention can erase the saving. It is not a measured speedup.", "",
                      "| Last-finishing test runner step | n | Median | p90 |", "|---|---:|---:|---:|"])
        for name in ("Run the selected tests", "Checkout the merge commit", "Install uv and Python 3.12 (with cache)"):
            values = critical_steps.get(name)
            if values:
                a, b = stats(values)
                lines.append(f"| {name} | {len(values)} | {a:.1f} | {b:.1f} |")
    lines.extend(["", "| Job / step | n | Median | p90 |", "|---|---:|---:|---:|"])
    for key, values in sorted(steps.items()):
        a, b = stats(values)
        lines.append(f"| {key} | {len(values)} | {a:.1f} | {b:.1f} |")
    lines.extend(["", "Workflows with no executed jobs: " + json.dumps(dict(skipped), sort_keys=True), "",
                  "Skipped jobs: " + json.dumps(dict(skipped_jobs), sort_keys=True), "",
                  "Excluded jobs with incomplete timestamps: " + json.dumps(dict(incomplete_jobs), sort_keys=True), "",
                  "Conclusions: " + json.dumps(dict(Counter(r['conclusion'] for r in data['runs'])), sort_keys=True), "",
                  "Run IDs: " + ", ".join(str(r["id"]) for r in data["runs"]), ""])
    return "\n".join(lines)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repo")
    parser.add_argument("--count", type=int, default=100)
    parser.add_argument("--snapshot", type=Path)
    parser.add_argument("--input", type=Path)
    parser.add_argument("--output", type=Path, default=Path("docs/ci/pr-check-times.md"))
    args = parser.parse_args()
    if args.count < 1 or (not args.input and not args.repo):
        parser.error("provide --input or --repo, and a positive --count")
    data = json.loads(args.input.read_text(encoding="utf-8")) if args.input else collect(args.repo, args.count)
    if args.snapshot:
        args.snapshot.write_text(json.dumps(data, indent=2) + "\n", encoding="utf-8", newline="\n")
    args.output.parent.mkdir(parents=True, exist_ok=True)
    args.output.write_text(render(data), encoding="utf-8", newline="\n")


if __name__ == "__main__":
    main()
