#!/usr/bin/env python3
"""Choose the base for a scoped develop push (PRO-154).

Compare with the last finished push on this branch so an interrupted run
cannot leave a gap. Use the push's own base if that commit is unavailable
or no longer an ancestor. Main always runs the full matrix.

Prints the chosen base SHA. Reads ``GH_TOKEN`` and ``GITHUB_API_URL``; any API failure
falls back to ``--before``, never to a smaller range.
"""

from __future__ import annotations

import argparse
import json
import os
import subprocess
import sys
import urllib.parse
import urllib.request
from collections.abc import Callable, Iterable, Iterator

FINISHED = {"success", "failure", "timed_out"}


def choose_base(runs: Iterable[dict], before: str, head: str,
                is_ancestor: Callable[[str, str], bool]) -> str:
    """Head SHA of the newest finished run that is an ancestor of ``head``, else ``before``.

    ``runs`` are GitHub workflow-run records, newest first.
    """
    for run in runs:
        sha = run.get("head_sha")
        if run.get("status") != "completed" or run.get("conclusion") not in FINISHED or not sha:
            continue
        if sha == head:
            continue
        return sha if is_ancestor(sha, head) else before
    return before


def git_is_ancestor(ancestor: str, head: str) -> bool:
    result = subprocess.run(["git", "merge-base", "--is-ancestor", ancestor, head],
                            capture_output=True, check=False)
    return result.returncode == 0


MAX_PAGES = 10  # 1,000 completed runs; beyond that the push's own range is used


def main_push_runs(repo: str, workflow: str, branch: str,
                   fetch: Callable[[str], dict] | None = None) -> Iterator[dict]:
    """Completed branch pushes, newest first, page by page as they are consumed.

    A long series of cancelled runs can fill a page; the next page is read until a
    finished run is found or ``MAX_PAGES`` pages are read (review of #5487)."""
    api = os.environ.get("GITHUB_API_URL", "https://api.github.com")

    def get(url: str) -> dict:
        request = urllib.request.Request(url, headers={
            "Authorization": f"Bearer {os.environ['GH_TOKEN']}", "Accept": "application/vnd.github+json"})
        with urllib.request.urlopen(request, timeout=30) as response:
            return json.load(response)

    fetch = fetch or get
    for page in range(1, MAX_PAGES + 1):
        query = urllib.parse.urlencode({"branch": branch, "event": "push", "status": "completed",
                                        "per_page": 100, "page": page})
        runs = fetch(f"{api}/repos/{repo}/actions/workflows/{workflow}/runs?{query}")["workflow_runs"]
        yield from runs
        if len(runs) < 100:
            return
    raise RuntimeError(f"no finished run in the newest {MAX_PAGES} pages")


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("--repo", required=True)
    parser.add_argument("--workflow", required=True)
    parser.add_argument("--branch", required=True)
    parser.add_argument("--before", required=True)
    parser.add_argument("--head", required=True)
    args = parser.parse_args(argv)
    try:
        chosen = choose_base(main_push_runs(args.repo, args.workflow, args.branch),
                             args.before, args.head, git_is_ancestor)
    except Exception as error:  # noqa: BLE001 - any failure keeps the push's own range
        print(f"no run list ({type(error).__name__}); using the push's before commit",
              file=sys.stderr)
        chosen = args.before
    print(chosen)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
