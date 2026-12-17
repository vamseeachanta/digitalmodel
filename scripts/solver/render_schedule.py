"""Render the managed cron entry or the Windows registration parameters."""

import argparse
import json
import shlex
import sys
from pathlib import Path, PureWindowsPath

import yaml

SCHEDULE = (
    Path(__file__).resolve().parents[2] / "config/scheduled-tasks/schedule-tasks.yaml"
)
HOSTS = yaml.safe_load(SCHEDULE.read_bytes())
CRON_TAG = "# digitalmodel-solver-queue"


def render(host):
    task = HOSTS[host]
    minutes = task["every_minutes"]
    if task["task"] == "process":
        return json.dumps(
            {
                "directory": str(PureWindowsPath(task["workspace"]) / "digitalmodel"),
                "minutes": minutes,
                "arguments": "-m scripts.solver.poll process --sync",
            }
        )
    repo = Path(task["workspace"]) / "digitalmodel"
    return (
        f"*/{minutes} * * * * cd {shlex.quote(str(repo))} && "
        f"./scripts/solver/ingest-inbox.sh --sync "
        f"--shared-inbox {shlex.quote(task['shared_inbox'])} {CRON_TAG}"
    )


def replace_cron(host, existing):
    """Preserve unrelated cron jobs, environment settings and comments."""
    keep = []
    for line in existing.splitlines():
        legacy = "digitalmodel" in line and "/scripts/solver/ingest-inbox.sh" in line
        if not line.lstrip().startswith("#") and (
            line.rstrip().endswith(CRON_TAG) or legacy
        ):
            continue
        keep.append(line)
    return "\n".join([*keep, render(host)])


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("host", choices=HOSTS, type=str.lower)
    parser.add_argument(
        "--replace-cron",
        action="store_true",
        help="read existing crontab on stdin and emit a replacement",
    )
    args = parser.parse_args()
    if args.replace_cron and HOSTS[args.host]["task"] != "ingest":
        parser.error("--replace-cron requires a Linux ingestion host")
    print(
        replace_cron(args.host, sys.stdin.read())
        if args.replace_cron
        else render(args.host)
    )
