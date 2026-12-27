#!/usr/bin/env python3
"""Replay committed pytest files against two trusted local Git revisions.

Run from the repository root in a Python environment with the test dependencies.
Only the listed files come from changed (default HEAD) in both runs. Other
files, including fixtures and conftests, come from each respective revision.
Uncommitted changes are excluded. Tests execute code with your permissions.

Example regression.yaml for the mooring stiffness fix
  base: 5c610996ed086c4e9d412e280ad553b3c5e179ce
  changed: 2e3d4c82f0868679ff13bd57bac4abe63f7a6e83
  tests: [tests/floating_wind/test_fowt_mooring_stiffness_7105.py]
  pytest_args: [-q, -k, bad_step]

  python scripts/reusable/replay_regression_tests.py regression.yaml -o evidence.md

Use individual test files and optional -k, -m, verbosity and traceback flags.
Exit 0 for a clean changed run, 1 for changed failures and 2 for invalid
input, an incomplete run (a selected test did not finish) or an exit code that
contradicts the recorded outcomes. Base failures are evidence. Each test phase
(setup, call, teardown) is counted separately, as pytest reports it.

-o replaces only an unedited report from this script, identified by a first
line that holds the SHA-256 of the rest, and refuses to write if the file
appeared or changed while tests ran.
"""

import argparse
from collections import Counter
import hashlib
import html
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile

import yaml

TITLE = "# Regression replay"
MARKER = "<!-- replay_regression_tests"
COLUMNS = (
    "Failed",
    "Collection errors",
    "Passed",
    "Setup/teardown errors",
    "Skipped",
    "XFailed",
    "XPassed",
)


def git(*args, **env):
    result = subprocess.run(
        ["git", *args],
        capture_output=True,
        text=True,
        env={**os.environ, "GIT_NO_LAZY_FETCH": "1", "GIT_LFS_SKIP_SMUDGE": "1", **env},
    )
    if result.returncode:
        raise ValueError(f"git {args[0]} failed: {result.stderr.strip()}")
    return result.stdout


def revision(ref):
    if not isinstance(ref, str) or not re.fullmatch(r"[\w][\w./~^-]*", ref):
        raise ValueError(f"invalid local revision {ref!r}")
    try:
        return git(
            "rev-parse", "--verify", "--end-of-options", ref + "^{commit}"
        ).strip()
    except ValueError as exc:
        raise ValueError(f"cannot resolve local revision {ref!r}: {exc}") from exc


def validate_args(args):
    if not isinstance(args, list) or not all(
        isinstance(a, str) and a.strip() for a in args
    ):
        raise ValueError("pytest_args must be a list of nonempty strings")
    tokens = iter(args)
    for arg in tokens:
        if arg in ("-k", "-m"):
            expr = next(tokens, "")
            if not expr or expr.startswith(("-", "@")) or "\0" in expr:
                raise ValueError(f"expected an expression after {arg}")
        elif not re.fullmatch(
            r"-q{1,3}|-v{1,3}|-s|--disable-warnings|--tb=(auto|long|short|line|native|no)",
            arg,
        ):
            raise ValueError(f"unsupported pytest argument {arg!r}")


def read_plan(path):
    if git("rev-parse", "--show-prefix").strip():
        raise ValueError("run from the repository root")
    data = path.read_text(encoding="utf-8")
    plan = yaml.safe_load(data)
    if not isinstance(plan, dict) or set(plan) - {
        "base",
        "changed",
        "tests",
        "pytest_args",
    }:
        raise ValueError(
            "expected a mapping with base, optional changed, tests and pytest_args"
        )
    if len(yaml.compose(data, Loader=yaml.SafeLoader).value) != len(plan):
        raise ValueError("duplicate regression.yaml keys")
    if "base" not in plan:
        raise ValueError("missing base revision")
    base = revision(plan["base"])
    changed = revision(plan.get("changed", "HEAD"))
    args = plan.get("pytest_args", [])
    validate_args(args)
    tests = plan.get("tests")
    if not isinstance(tests, list) or not tests:
        raise ValueError("tests must be a nonempty list of test file paths")
    for name in tests:
        if not isinstance(name, str) or not re.fullmatch(r"[\w][\w./ -]*\.py", name):
            raise ValueError(f"invalid test path {name!r}")
        if any(part in ("", ".", "..") for part in name.split("/")):
            raise ValueError(f"unsafe test path {name!r}")
        if not (Path(name).match("test_*.py") or Path(name).match("*_test.py")):
            raise ValueError(f"expected a pytest file: {name}")
        if not git("ls-tree", changed, "--", name).startswith(("100644 ", "100755 ")):
            raise ValueError(f"missing or non-regular test in changed revision: {name}")
    if len(set(tests)) != len(tests):
        raise ValueError("duplicate test paths")
    return base, changed, tests, args


def snapshot(commit, folder):
    # A private index avoids changing HEAD, the caller's index or worktree registrations.
    index = str(folder.with_suffix(".index"))
    folder.mkdir()
    git("read-tree", commit, GIT_INDEX_FILE=index)
    git(
        "-c",
        "checkout.workers=4",
        "checkout-index",
        "--all",
        "--prefix=" + str(folder) + os.sep,
        GIT_INDEX_FILE=index,
    )


class Outcomes:
    """Read pytest reports directly, independent of terminal formatting.

    Each node keeps one [outcome, cause] entry per reported phase, so a teardown
    error does not hide the call result. selected and finished let the caller
    reject runs that stopped before every selected test completed.
    """

    def __init__(self):
        self.nodes = {}
        self.causes = {}
        self.selected = []
        self.finished = set()

    def pytest_exception_interact(self, node, call, report):
        # Exception types are useful evidence without machine paths or tracebacks.
        cause = call.excinfo.typename
        if cause == "Failed" and "DID NOT RAISE" in str(call.excinfo.value):
            cause = "DID NOT RAISE"
        if re.fullmatch(r"[\w ]+", cause):
            self.causes[(report.nodeid, getattr(report, "when", "collect"))] = cause

    def add(self, report, outcome):
        when = getattr(report, "when", "collect")
        self.nodes.setdefault(report.nodeid, []).append([outcome, when])

    def pytest_collectreport(self, report):
        if report.failed or report.skipped:
            self.add(report, "Collection errors" if report.failed else "Skipped")

    def pytest_collection_finish(self, session):
        self.selected = [item.nodeid for item in session.items]

    def pytest_runtest_logreport(self, report):
        if report.failed:
            outcome = "Failed" if report.when == "call" else "Setup/teardown errors"
        elif report.skipped:
            outcome = "XFailed" if hasattr(report, "wasxfail") else "Skipped"
        elif report.when == "call":
            outcome = "XPassed" if hasattr(report, "wasxfail") else "Passed"
        else:
            return
        self.add(report, outcome)

    def pytest_runtest_logfinish(self, nodeid, location):
        self.finished.add(nodeid)

    def result(self):
        nodes = {
            node: [
                [outcome, self.causes.get((node, when))] for outcome, when in entries
            ]
            for node, entries in self.nodes.items()
        }
        return dict(nodes=nodes, selected=self.selected, finished=sorted(self.finished))


def worker(result, *args):
    import pytest

    outcomes = Outcomes()
    code = pytest.main(
        [
            "-p",
            "no:randomly",
            "-p",
            "no:cacheprovider",
            "--confcutdir=.",
            "--continue-on-collection-errors",
            *args,
        ],
        plugins=[outcomes],
    )
    Path(result).write_text(json.dumps(outcomes.result()), encoding="utf-8")
    return code


FAILURES = {"Failed", "Setup/teardown errors", "Collection errors"}


def check(name, code, data):
    """Return node outcomes when pytest finished every selected test consistently.

    Accepts pytest exit codes 0 and 1 with a worker result of the form
    {nodes: {id: [[outcome, cause|None], ...]}, selected: [id], finished: [id]}.
    Anything else is an incomplete or contradictory run and raises ValueError.
    """
    if not isinstance(data, dict) or set(data) != {"nodes", "selected", "finished"}:
        raise ValueError(f"{name} pytest result is malformed")
    nodes = data["nodes"]
    finished = set(data["finished"])
    missing = [node for node in data["selected"] if node not in finished]
    if missing:
        raise ValueError(
            f"{name} pytest stopped before {len(missing)} of {len(data['selected'])}"
            f" selected tests finished, first {missing[0]}"
        )
    failed = any(
        outcome in FAILURES for entries in nodes.values() for outcome, _ in entries
    )
    if not nodes:
        raise ValueError(f"{name} pytest returned no conclusive results")
    if failed != (code == 1):
        raise ValueError(f"{name} pytest exit {code} contradicts the recorded outcomes")
    return nodes


def run(folder, tests, args):
    # -S bypasses editable-install .pth files pointing at the live checkout.
    # Use the same interpreter and installed dependencies for both snapshots.
    packages = [
        p for p in sys.path if Path(p).name in ("site-packages", "dist-packages")
    ]
    env = {
        k: v
        for k, v in os.environ.items()
        if not k.startswith(("PYTEST_", "GIT_", "PYTHON"))
    }
    if "PYTEST_DISABLE_PLUGIN_AUTOLOAD" in os.environ:
        env["PYTEST_DISABLE_PLUGIN_AUTOLOAD"] = os.environ[
            "PYTEST_DISABLE_PLUGIN_AUTOLOAD"
        ]
    env.update(
        PYTHONPATH=os.pathsep.join([str(folder / "src"), str(folder), *packages]),
        PYTHONHASHSEED="0",
        PYTHONNOUSERSITE="1",
        GIT_NO_LAZY_FETCH="1",
    )
    result = folder.with_suffix(".json")
    proc = subprocess.run(
        [sys.executable, "-S", "-P", __file__, "--worker", result, *args, "--", *tests],
        cwd=folder,
        env=env,
        capture_output=True,
        text=True,
        errors="replace",
    )
    if proc.returncode not in (0, 1) or not result.is_file():
        detail = (proc.stderr or proc.stdout).strip()[-1200:]
        raise ValueError(f"{folder.name} pytest exit {proc.returncode}: {detail}")
    data = json.loads(result.read_text(encoding="utf-8"))
    return check(folder.name, proc.returncode, data), proc.returncode


def replay(base, changed, tests, args):
    with tempfile.TemporaryDirectory() as tmp:
        before, after = Path(tmp) / "base", Path(tmp) / "changed"
        snapshot(base, before)
        snapshot(changed, after)
        for test in tests:
            target = before / test
            if any(
                (before / part).is_symlink()
                for part in [Path(test), *Path(test).parents]
            ):
                raise ValueError(f"symlink in base test path: {test}")
            target.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(after / test, target)
        old, _ = run(before, tests, args)
        new, code = run(after, tests, args)
    return evidence(base, changed, old, new), code


def evidence(base, changed, old, new):
    rows = [
        TITLE,
        "",
        "| Revision | " + " | ".join(COLUMNS) + " |",
        "| --- |" + " ---: |" * len(COLUMNS),
    ]
    for label, sha, results in [("Base", base, old), ("Changed", changed, new)]:
        totals = Counter(
            outcome for entries in results.values() for outcome, _ in entries
        )
        counts = [str(totals[key]) for key in COLUMNS]
        rows.append(f"| {label} `{sha}` | " + " | ".join(counts) + " |")

    def cell(entries):
        if entries is None:
            return "—"
        parts = [f"{o} ({c})" if c and c != o else o for o, c in entries]
        return "; ".join(parts)

    rows += ["", "| Test or collector | Base | Changed |", "| --- | --- | --- |"]
    for node in sorted(old.keys() | new.keys()):
        name = html.escape(node).replace("|", "&#124;").replace("\n", " ")
        rows.append(
            f"| <code>{name}</code> | {cell(old.get(node))} | {cell(new.get(node))} |"
        )
    body = "\n".join(rows) + "\n"
    return marker(body) + body


def marker(body):
    digest = hashlib.sha256(body.encode("utf-8")).hexdigest()
    return f"{MARKER} sha256:{digest} -->\n"


def generated(text):
    """True only for an unedited report written by this script."""
    head, sep, body = text.partition("\n")
    return bool(sep) and head + sep == marker(body)


def state(out):
    """Fingerprint the destination: None when absent, else its stat and bytes."""
    try:
        info = out.lstat()
    except FileNotFoundError:
        return None
    if not out.is_file() or out.is_symlink():
        raise ValueError("output must be a regular .md path in an existing directory")
    return (info.st_ino, info.st_size, info.st_mtime_ns, out.read_bytes())


def write(out, text, before):
    """Write text to out only if out is still in the state seen before replay."""
    if state(out) != before:
        raise ValueError(
            f"refusing to replace {out}: it appeared or changed during replay"
        )
    with tempfile.TemporaryDirectory(dir=out.parent) as temp:
        pending = Path(temp) / "report.md"
        pending.write_text(text, encoding="utf-8")
        if before is None:
            try:
                os.link(
                    pending, out
                )  # fails instead of replacing a file created meanwhile
            except FileExistsError as exc:
                raise ValueError(
                    f"refusing to replace {out}: it appeared during replay"
                ) from exc
        else:
            pending.replace(out)


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("config", type=Path, nargs="?", default=Path("regression.yaml"))
    parser.add_argument(
        "-o", "--output", type=Path, help="Markdown file (default stdout)"
    )
    parser.add_argument(
        "--dry",
        action="store_true",
        help="validate and print the plan without writing or testing",
    )
    options = parser.parse_args()
    try:
        base, changed, tests, args = read_plan(options.config)
        out = options.output
        if out:
            if out.suffix != ".md" or out.is_symlink() or not out.parent.is_dir():
                raise ValueError(
                    "output must be a regular .md path in an existing directory"
                )
            before = state(out)
            if before is not None and not generated(
                before[3].decode("utf-8", "replace")
            ):
                raise ValueError("refusing to replace unrelated or edited output")
        if options.dry:
            print(
                json.dumps(
                    dict(base=base, changed=changed, tests=tests, pytest_args=args)
                )
            )
            return 0
        table, code = replay(base, changed, tests, args)
        if out:
            write(out, table, before)
        else:
            print(table, end="")
        return code
    except (OSError, ValueError, yaml.YAMLError) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    if sys.flags.no_site and sys.argv[1:2] == ["--worker"]:
        sys.exit(worker(*sys.argv[2:]))
    sys.exit(main())
