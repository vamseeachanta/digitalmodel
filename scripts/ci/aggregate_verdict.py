# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Fail-closed verdict for the domain test aggregate (issue #3346).

``relevant`` prints ``true`` when a diff changes Python under ``tests/`` or
``src/digitalmodel/`` outside the detector's no-domain paths. ``check`` reads
the needed job results from the environment and fails unless detection and
the harness succeeded and the domain jobs either succeeded or were skipped
for an empty matrix on a diff with no test-relevant path.
"""

from __future__ import annotations

import argparse
import os
import subprocess

if __package__:
    from . import detect_touched_domains as detector
else:
    import detect_touched_domains as detector

FLAGS = ("true", "false")


def validate_paths(paths: list[str]) -> None:
    """Reject malformed input before routing or ignoring any changed path."""
    if not isinstance(paths, list):
        raise ValueError("expected a list of changed paths")
    for path in paths:
        if not isinstance(path, str) or "\0" in path or any(
            part in {"", ".", ".."} for part in path.strip().removeprefix("./").split("/")
        ):
            raise ValueError(f"malformed changed path: {path!r}")


def test_relevant(paths: list[str]) -> bool:
    """Return whether the diff contains Python in scope for the matrix."""
    validate_paths(paths)
    return any(
        path.endswith(".py") and path.startswith(("tests/", "src/digitalmodel/"))
        and not detector.is_no_domain_path(path)
        for path in map(detector.normalize_root, paths)
    )


def verdict(results: dict[str, str], has_domains: str, test_relevant: str) -> list[str]:
    """Return the reasons the aggregate fails; an empty list passes."""
    errors = []
    for job in ("detect", "harness"):
        if results.get(job) != "success":
            errors.append(f"{job} job did not succeed: {results.get(job)!r}")
    if has_domains not in FLAGS or test_relevant not in FLAGS:
        errors.append(f"matrix flags missing or malformed: has-domains={has_domains!r}, "
                      f"test-relevant={test_relevant!r}")
        return errors
    domain = results.get("domain")
    if has_domains == "true":
        if domain != "success":
            errors.append(f"domain test jobs did not succeed: {domain!r}")
    elif test_relevant == "true":
        errors.append("the shard matrix is empty for a test-relevant diff; "
                      "route the changed test or source path in tests/DOMAINS.md")
    elif domain != "skipped":
        errors.append(f"domain test jobs ran without a matrix: {domain!r}")
    return errors


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    relevant = commands.add_parser("relevant")
    relevant.add_argument("--base", required=True)
    relevant.add_argument("--head", required=True)
    relevant.add_argument("--diff-from", choices=("base", "merge-base"), default="base")
    commands.add_parser("check")
    args = parser.parse_args(argv)
    if args.command == "relevant":
        try:
            start = (detector.git_merge_base(args.base, args.head)
                     if args.diff_from == "merge-base" else args.base)
            flag = test_relevant(detector.git_changed_files(start, args.head))
        except (subprocess.CalledProcessError, OSError, ValueError):
            flag = True  # An unreadable diff counts as test-relevant.
        print("true" if flag else "false")
        return 0
    env = os.environ
    errors = verdict(
        {"detect": env.get("DETECT_RESULT", ""), "harness": env.get("HARNESS_RESULT", ""),
         "domain": env.get("DOMAIN_RESULT", "")},
        env.get("HAS_DOMAINS", ""), env.get("TEST_RELEVANT", ""),
    )
    for error in errors:
        print(f"::error::{error}")
    if not errors:
        print("Aggregate verdict: needed jobs passed or were skipped for a non-test diff.")
    return 1 if errors else 0


if __name__ == "__main__":
    raise SystemExit(main())
