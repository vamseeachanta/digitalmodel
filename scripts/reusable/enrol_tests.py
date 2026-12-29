#!/usr/bin/env python3
"""Apply reviewed test enrolments from the repository root. Stage new tests first.

Examples:
  python scripts/reusable/enrol_tests.py domain test-enrolment.yaml --dry
    domain: solver-smoke
    paths: [tests/solvers/elmer/]

  python scripts/reusable/enrol_tests.py domain test_enrollment.yaml --dry
    selectors:
      tests/common/test_optimize.py: tests-infrastructure-core

  python scripts/reusable/enrol_tests.py orphans approved_test_exceptions.yaml --dry
    unselected:
      - issue: 2083
        reason: Only the manual publish workflow selects these files at the baseline. Adding them to automatic CI requires separate runner checks.
        paths: [tests/well_access/test_router_inputs_7860.py]

Copy the exact issue and reason from an existing group. Use unselected: []
for removal only. Review the diff, then omit --dry to apply.
"""

import argparse
from collections import defaultdict
import configparser
import difflib
import json
import os
from pathlib import Path
import re
import shlex
import subprocess
import sys
import tomllib

import yaml

if not __package__:
    sys.path.insert(0, str(Path(__file__).resolve().parents[2]))

from scripts.ci import orphan_tests as audit

GATES = ".claude/quality-gates.yaml"
EXCEPTIONS = "scripts/ci/orphan_exceptions.toml"


class UniqueLoader(yaml.SafeLoader):
    """Never let a later YAML key silently replace an approval."""

    def construct_mapping(self, node, deep=False):
        result = super().construct_mapping(node, deep)
        if len(result) != len(node.value):
            raise ValueError(f"duplicate YAML key near line {node.start_mark.line + 1}")
        return result

    def compose_node(self, parent, index):
        if self.check_event(yaml.AliasEvent):
            raise ValueError("YAML aliases are not supported")
        return super().compose_node(parent, index)


def read_yaml(text):
    data = yaml.load(text, Loader=UniqueLoader)
    if not isinstance(data, dict):
        raise ValueError("expected a YAML mapping")
    return data


def git(root, *args):
    return subprocess.check_output(["git", *args], cwd=root).decode("utf-8")


def checked_path(root, path, files, *, directory=False):
    if not isinstance(path, str) or not re.fullmatch(
        r"tests/(?:[\w-][\w.-]*/)*[\w-][\w.-]*/?", path
    ):
        raise ValueError(f"expected an exact path under tests/: {path!r}")
    target = root / path
    if target.resolve() != target:
        raise ValueError(f"symlink in test path: {path}")
    if directory and target.is_dir():
        if audit.under_roots(files, [path.rstrip("/")]):
            return path.rstrip("/") + "/"
    elif path in files and target.is_file():
        return path
    raise ValueError(f"missing or untracked test: {path}")


def domain_requests(data):
    if set(data) == {"domain", "paths"} and isinstance(data["paths"], list):
        return [(path, data["domain"]) for path in data["paths"]]
    if set(data) == {"selectors"} and isinstance(data["selectors"], dict):
        return list(data["selectors"].items())
    raise ValueError("expected domain and paths, or a selectors mapping")


def additions(existing, paths):
    existing = [Path(item).as_posix() for item in existing]
    missing = []
    for path in paths:
        count = existing.count(path.rstrip("/"))
        if count > 1:
            raise ValueError(f"duplicate selector: {path}")
        if not count:
            missing.append(path)
    return missing


def operands(command):
    """Count path operands only. The CI reader validates the option grammar."""
    tokens = shlex.split(command, comments=True)
    if tokens.count("pytest") != 1:
        raise ValueError("expected one pytest invocation")
    args = iter(tokens[tokens.index("pytest") + 1 :])
    paths = []
    for arg in args:
        if arg in {"-p", "-m", "-k", "--ignore"}:
            if next(args, None) is None:
                raise ValueError(f"missing value for {arg}")
        elif not arg.startswith("-"):
            paths.append(arg)
    return paths


def value_node(mapping, key):
    return next(value for name, value in mapping.value if name.value == key)


def domain(root, data, text, files, ignored):
    expected = read_yaml(text)
    gates = expected["gates"]
    nodes = value_node(yaml.compose(text, Loader=yaml.SafeLoader), "gates")
    requests = defaultdict(list)
    seen = set()
    for path, name in domain_requests(data):
        path = checked_path(root, path, files, directory=True)
        if path in seen:
            raise ValueError(f"duplicate request: {path}")
        seen.add(path)
        if not isinstance(name, str):
            raise ValueError(f"expected a domain name for {path}")
        gate = "tests-" + name.removeprefix("tests-")
        row = gates.get(gate, {})
        if row.get("domain") != gate[6:] or row.get("enabled", True) is not True:
            raise ValueError(f"unknown or disabled domain: {name}")
        for other, config in gates.items():
            if (
                other != gate
                and other.startswith("tests-")
                and config.get("enabled", True)
            ):
                if not additions(config.get("test_roots", []), [path]):
                    raise ValueError(f"{path} already belongs to {other}")
        requests[gate].append(path)
    if not requests:
        raise ValueError("no test paths requested")

    # Edit only the requested source spans. Re-serializing the table would
    # reflow unrelated commands that the workflow inventory reads as JSON.
    edits = []
    for name, paths in requests.items():
        row = gates[name]
        node = value_node(nodes, name)
        roots = row["test_roots"]
        command = row["command"]
        if not isinstance(roots, list) or not isinstance(command, str):
            raise ValueError(f"{name}: expected test_roots and one pytest command")
        extra = additions(roots, paths)
        if extra:
            seq = value_node(node, "test_roots")
            if not seq.value:
                raise ValueError(f"{name}: empty test_roots")
            last = seq.value[-1]
            offset = last.end_mark.index
            separator = (
                ", " if seq.flow_style else "\n" + " " * seq.start_mark.column + "- "
            )
            if seq.flow_style and seq.start_mark.line != seq.end_mark.line:
                separator = ",\n" + " " * last.start_mark.column
            edits.append((offset, "".join(separator + json.dumps(p) for p in extra)))
            roots.extend(extra)

        extra = additions(operands(command), paths)
        if extra:
            cmd = value_node(node, "command")
            match = re.search(r"(?<!\S)pytest(?=\s|$)", command)
            if not match or cmd.style not in ('"', "'", None):
                raise ValueError(f"{name}: unsupported pytest command")
            pos = match.end()
            insert = " " + " ".join(extra)
            edits.append((cmd.start_mark.index + bool(cmd.style) + pos, insert))
            row["command"] = command[:pos] + insert + command[pos:]
        if additions(roots, paths) or additions(operands(row["command"]), paths):
            raise ValueError(f"{name}: incomplete selectors")
        selected = audit.selected_paths(row["command"], files, ignored, root)
        for path in paths:
            if not audit.under_roots(selected, [path.rstrip("/")]):
                raise ValueError(f"{name}: pytest excludes {path}")

    for pos, insert in sorted(edits, reverse=True):
        text = text[:pos] + insert + text[pos:]
    if read_yaml(text) != expected:
        raise ValueError("gate diff exceeds the requested selector additions")
    uncovered = unselected_below(root, gates, files, ignored, requests)
    if uncovered:
        raise ValueError("pytest excludes " + "; ".join(uncovered))
    return text


def unselected_below(root, gates, files, ignored, requests):
    """Run main's gate check on the edited table and keep findings under requests.

    A directory counts only when every eligible file beneath it runs, apart
    from paths a validated [[divergence]] entry for that gate allows.
    """
    inventory = audit.inventory(root, require_base=False)
    if inventory["unknown"]:
        raise ValueError("incomplete CI inventory: " + "; ".join(inventory["unknown"]))
    automatic = set(inventory["selected"]) - set(inventory["automatic_orphans"])
    exceptions = audit.load_exceptions(root / EXCEPTIONS)
    findings = audit.gate_divergence(
        gates, files, ignored, root, exceptions, automatic
    )
    return [
        finding
        for finding in findings
        for name, paths in requests.items()
        if finding.startswith(name + ": ")
        and audit.under_roots(
            {finding[len(name) + 2 :]}, [p.rstrip("/") for p in paths]
        )
    ]


def group_key(group):
    if (
        set(group) != {"issue", "reason", "paths"}
        or type(group["issue"]) is not int
        or not isinstance(group["reason"], str)
        or not isinstance(group["paths"], list)
    ):
        raise ValueError("each unselected group needs an issue, reason and paths list")
    return group["issue"], group["reason"]


def render_groups(text, ledger, changes):
    """Edit TOML text using its parsed ledger and approved path lists by group."""
    parts = re.split(r"(?m)(?=^\[\[)", text)
    groups = iter(ledger.get("unselected", []))
    keep = []
    for i, part in enumerate(parts):
        if not part.startswith("[[unselected]]"):
            continue
        group = next(groups)
        paths = changes[group_key(group)]
        if not paths:
            # Drop through the last field, keeping trailing notes and blank lines.
            lines = part.splitlines(keepends=True)
            for j in reversed(range(len(lines))):
                if lines[j].strip() and not lines[j].lstrip().startswith("#"):
                    parts[i] = "".join(lines[j + 1 :])
                    break
            continue
        keep.append(group)
        if paths != group["paths"]:
            group["paths"] = paths
            array = "[\n" + "".join(f"    {json.dumps(p)},\n" for p in paths) + "]"
            parts[i], count = re.subn(
                r"(?m)^paths\s*=\s*\[[^]#]*\]", lambda _: "paths = " + array, part
            )
            if count != 1:
                raise ValueError("unsupported or commented paths array")
    if keep:
        ledger["unselected"] = keep
    else:
        ledger.pop("unselected", None)
    result = "".join(parts)
    if tomllib.loads(result) != ledger:
        raise ValueError("unexpected change outside approved paths")
    return result


def orphans(root, data, text, files, ignored):
    if set(data) != {"unselected"} or not isinstance(data["unselected"], list):
        raise ValueError("expected an unselected list")
    ledger = tomllib.loads(text)
    audit.load_exceptions(root / EXCEPTIONS)
    # Bind approvals to existing groups, including when two share an issue.
    base = tomllib.loads(git(root, "show", "HEAD:" + EXCEPTIONS))
    known = {group_key(g): set(g["paths"]) for g in base.get("unselected", [])}
    groups = {group_key(g): g["paths"] for g in ledger.get("unselected", [])}
    if len(groups) != len(ledger.get("unselected", [])) or groups.keys() - known.keys():
        raise ValueError("duplicate or unapproved exception group")
    requested = {}
    for group in data["unselected"]:
        key = group_key(group)
        if key not in known or not group["paths"]:
            raise ValueError(
                "expected exact existing issue and reason, and nonempty paths"
            )
        for path in group["paths"]:
            checked_path(root, path, files)
            if path in requested or any(
                path in values and k != key for k, values in groups.items()
            ):
                raise ValueError(f"duplicate or conflicting exception: {path}")
            requested[path] = key

    inventory = audit.inventory(root, require_base=False)
    if inventory["unknown"]:
        raise ValueError("incomplete CI inventory: " + "; ".join(inventory["unknown"]))
    missing = set(inventory["automatic_orphans"]) & files
    automatic = set(inventory["selected"]) - set(inventory["automatic_orphans"])
    eligible = missing | automatic
    changes = {}
    for key, paths in groups.items():
        for path in paths:
            checked_path(root, path, files)
            if path not in known[key] and requested.get(path) != key:
                raise ValueError(f"undeclared exception: {path}")
            if path not in eligible:
                raise ValueError(f"no selection evidence for {path}")
        retained = [p for p in paths if p not in automatic]
        extra = {p for p, k in requested.items() if k == key and p in missing} - set(
            paths
        )
        changes[key] = retained + sorted(extra)

    for path in requested:
        if path not in eligible:
            raise ValueError(f"no selection evidence for {path}")
    allowed = {p for paths in changes.values() for p in paths}
    findings = audit.selection_violations(
        {"unknown": [], "automatic_orphans": missing}, {"unselected": allowed}
    )
    if findings:
        raise ValueError("undeclared or stale exceptions: " + "; ".join(findings))
    return render_groups(text, ledger, changes)


def write_result(target, old, new, dry):
    if old == new:
        print(f"{target}: unchanged")
        return
    if dry:
        sys.stdout.writelines(
            difflib.unified_diff(
                old.splitlines(True),
                new.splitlines(True),
                "a/" + str(target),
                "b/" + str(target),
            )
        )
        return
    lock = target.with_suffix(target.suffix + ".lock")
    stream = lock.open("xb")
    try:
        with stream:
            stream.write(new.encode("utf-8"))
        lock.chmod(target.stat().st_mode)
        if target.read_bytes() != old.encode("utf-8"):
            raise ValueError(
                f"{target} changed concurrently, rerun with the latest contents"
            )
        os.replace(lock, target)
    except BaseException:
        lock.unlink(missing_ok=True)
        raise
    print(f"{target}: updated")


def main(argv=None):
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    commands = parser.add_subparsers(required=True)
    for name, destination, operation, description in [
        (
            "domain",
            GATES,
            domain,
            "Add test files or directories to both domain selectors",
        ),
        (
            "orphans",
            EXCEPTIONS,
            orphans,
            "Sync approved paths and remove automatically selected tests",
        ),
    ]:
        command = commands.add_parser(name, help=description)
        command.set_defaults(destination=destination, operation=operation)
        command.add_argument("input", type=Path, help="reviewed YAML file")
        command.add_argument(
            "--dry", action="store_true", help="print the verified diff without writing"
        )
    args = parser.parse_args(argv)
    try:
        root = Path.cwd()
        target = Path(args.destination)
        if (
            target.resolve() != root / target
            or git(root, "rev-parse", "--show-prefix").strip()
        ):
            raise ValueError(
                "run at the repository root with a non-symlink destination"
            )
        if not args.input.is_file():
            raise ValueError(f"missing input file: {args.input}")
        data = read_yaml(args.input.read_text(encoding="utf-8"))
        old = target.read_bytes().decode("utf-8")
        tracked = set(git(root, "ls-files", "-z", "--", "tests").split("\0"))
        candidates, ignored = audit.candidates(root)
        new = args.operation(root, data, old, candidates & tracked, ignored)
        write_result(target, old, new, args.dry)
    except (
        OSError,
        ValueError,
        TypeError,
        KeyError,
        SyntaxError,
        AttributeError,
        StopIteration,
        configparser.Error,
        yaml.YAMLError,
        subprocess.CalledProcessError,
    ) as error:
        parser.error(f"{args.destination}: {error}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
