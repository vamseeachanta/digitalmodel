#!/usr/bin/env python3
"""Check local PR evidence and print Markdown or a proposed merge message.

Examples:
  python scripts/reusable/pr_evidence.py render_local_gate_evidence
  python scripts/reusable/pr_evidence.py preserve_numeric_change_trailer \
    --base origin/main --review numeric-changes.json --message merge.txt

Run fast_gate.py run with the current gate before rendering. Its result must
contain the SHA-256 digests of the selection it read and each JUnit report.
Keep timestamps when copying reports (cp -p). The selection must predate
every JUnit file and the result must be at least as new as all of them.

Use a trusted, independently reviewed JSON file, outside the PR's control.
Example schema (synthetic):
  {"approved":true, "declaration":"Numbers-changed: Update fixture count",
   "changes":{"data.json":{"/count":["1","2"],"blobs":["<old oid>","<new oid>"]}}}

Changes map repository paths and check_numeric_text locations to [old, new].
Use strings for numbers, null for absence and sorted lists for numbers in
text. For each JSON or YAML file with a numeric change, include the full
Git blob IDs from git diff --raw --no-abbrev --no-renames, using null for
an absent file. These cover all record identifiers and surrounding context.
Even reformatting a reviewed file requires a new review. A CSV file with
a numeric change also lists each changed row as
"row N": [old cells, new cells], so the review is bound to the rows' content.
Include added and deleted data files. Renames count as delete plus add.
Compare the committed head to its merge base with --base. For a proposed
merge tree use --base HEAD^1. Missing history requires a deeper checkout. No fetch,
approval, commit or message editing is performed.
"""

from __future__ import annotations

import argparse
from collections import Counter
import csv
import hashlib
import io
import json
import math
import os
from pathlib import Path
import re
import subprocess
import sys
from xml.etree import ElementTree as ET

import yaml

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))
from scripts.ci.ci_baseline import junit_id
from scripts.ci.fast_gate import verdict_of
from scripts.legal import check_numeric_text as numeric
from digitalmodel.common.validate import non_negative


def require(condition, problem):
    if not condition:
        raise ValueError(problem)


def unique(pairs):
    obj = {}
    for key, value in pairs:
        require(key not in obj, "duplicate key in input")
        obj[key] = value
    return obj


def read_record(path):
    record = json.loads(path.read_text(encoding="utf-8"), object_pairs_hook=unique)
    require(isinstance(record, dict), f"{path.name} must contain an object")
    return record


def names(values):
    require(
        isinstance(values, list)
        and all(isinstance(v, str) and v.strip() for v in values)
        and len(set(values)) == len(values),
        "expected a list of unique names",
    )
    return values


def duration(record):
    """Read finite, non-negative real seconds from a run or result record."""
    return non_negative("duration_seconds", record["duration_seconds"])


def junit(path, selected, seen, digest):
    """Check a JUnit path against its digest and the selected and seen node sets."""
    report = path.read_bytes()
    require(
        hashlib.sha256(report).hexdigest() == digest, f"{path.name} digest mismatch"
    )
    root = ET.fromstring(report)
    suites = [root] if root.tag == "testsuite" else root.findall("testsuite")
    require(
        root.tag in ("testsuite", "testsuites") and suites, f"invalid JUnit {path.name}"
    )
    totals = Counter()
    covered = set()
    for suite in suites:
        counts = Counter()
        for case in suite.findall("testcase"):
            node = junit_id(case)
            file = node.partition("::")[0]
            target = file if file in selected else node
            require(
                target in selected and node not in seen,
                f"unexpected or duplicate case in {path.name}",
            )
            seen.add(node)
            covered.add(target)
            counts["tests"] += 1
            outcomes = [
                t.tag
                for t in case
                if t.tag not in ("properties", "system-out", "system-err")
            ]
            require(
                outcomes in ([], ["failure"], ["error"], ["skipped"]),
                "ambiguous JUnit outcome",
            )
            if outcomes:
                key = {"failure": "failures", "error": "errors", "skipped": "skipped"}[
                    outcomes[0]
                ]
                counts[key] += 1
                if case.find("skipped[@type='pytest.xfail']") is not None:
                    counts["xfailed"] += 1
            else:
                counts["passed"] += 1
        for key in ("tests", "failures", "errors", "skipped"):
            require(
                suite.get(key) == str(counts[key]), f"{path.name} {key} total disagrees"
            )
        totals.update(counts)
    require(
        totals["tests"] == len(list(root.iter("testcase"))) and covered == selected,
        f"incomplete selection in {path.name}",
    )
    return totals


def render(args):
    """Render a report directory with matching selection, result and JUnit files."""
    folder = args.reports
    result = read_record(folder / "result.json")
    source = (folder / "selection.json").read_bytes()
    require(
        hashlib.sha256(source).hexdigest() == result.get("selection_sha256"),
        "selection digest missing or mismatched",
    )
    selection = json.loads(source.decode("utf-8"), object_pairs_hook=unique)
    selected = names(selection["selected"])
    require(
        selected and selection.get("skip_tests", False) is False,
        "incomplete run: no selection",
    )
    groups = selection["groups"]
    require(isinstance(groups, list), "missing selection groups")
    require(
        sorted(t for g in groups for t in names(g["tests"])) == sorted(selected),
        "groups disagree with selection",
    )
    require(
        type(result["selected_count"]) is int
        and result["selected_count"] == len(selected)
        and names(result["shards"]) == names(selection["shards"]),
        "selection and result disagree",
    )
    pages = names(selection.get("generated_pages", []))
    runs = result["runs"]
    require(
        isinstance(runs, list) and len(runs) == len(groups) + bool(pages),
        "incomplete or extra gate runs",
    )
    files = [
        folder / (f"junit-{i}.xml" if i else "junit.xml") for i in range(len(groups))
    ]
    require(set(folder.glob("junit*.xml")) == set(files), "missing or extra JUnit XML")
    # fast_gate run reads the selection, writes each JUnit file, then the result.
    # Older reports belong to an earlier selection, even when the counts agree.
    chosen, done = (
        os.stat(folder / n).st_mtime_ns for n in ("selection.json", "result.json")
    )
    require(
        all(chosen < os.stat(f).st_mtime_ns <= done for f in files),
        "reports predate the selection",
    )
    counts = Counter()
    seen = set()
    codes = []
    for i, run in enumerate(runs):
        code = run["exit_code"]
        require(type(code) is int, "invalid exit code")
        codes.append(code)
        if "pages" in run or i == len(groups):
            require(
                i == len(groups) and run["pages"] == pages and code != 5,
                "page run disagrees",
            )
            size = len(pages)
        else:
            group = groups[i]
            size = len(group["tests"])
            require(
                size
                and run["serial"] is group["serial"]
                and run["extras"] == group["extras"],
                "group and run disagree",
            )
            tally = junit(files[i], set(group["tests"]), seen, run.get("junit_sha256"))
            require(
                code in (0, 1)
                and bool(code) == bool(tally["errors"] + tally["failures"]),
                "incomplete run or JUnit and exit code disagree",
            )
            counts.update(tally)
        require(
            type(run["selected_count"]) is int and run["selected_count"] == size,
            "run size disagrees",
        )
    seconds = duration(result)
    # fast_gate rounds the total and each group's elapsed seconds to tenths.
    require(
        sum(map(duration, runs)) <= seconds + 0.05 * (1 + len(runs)),
        "elapsed time disagrees",
    )
    for key in ("tests", "failures", "errors", "skipped"):
        actual = result["junit"][key]
        require(
            type(actual) is int and counts[key] == actual,
            f"result {key} total disagrees",
        )
    code = next((c for c in codes if c), 0)
    verdict = verdict_of(code, len(selected))
    require(
        type(result["exit_code"]) is int
        and code == result["exit_code"]
        and verdict == result["verdict"],
        "gate verdict disagrees",
    )
    nfiles = len({t.partition("::")[0] for t in selected})
    return (
        f"### Verification\n\nLocal fast gate **{verdict.upper()}** "
        f"over {nfiles} selected test file{'s' if nfiles != 1 else ''} in {seconds} s\n\n"
        f"{counts['passed']} passed, {counts['skipped'] - counts['xfailed']} skipped, "
        f"{counts['xfailed']} expected failure{'s' if counts['xfailed'] != 1 else ''}, {counts['failures']} failed, "
        f"{counts['errors']} errors\n",
        code,
    )


def git(*args):
    return subprocess.run(
        ["git", *args],
        check=True,
        stdout=subprocess.PIPE,
        env={**os.environ, "GIT_NO_LAZY_FETCH": "1", "GIT_NO_REPLACE_OBJECTS": "1"},
    ).stdout.decode("utf-8")


def revision(ref):
    return git("rev-parse", "--verify", "--end-of-options", f"{ref}^{{commit}}").strip()


class ExactFloat(float):
    """Keep the original spelling even when two literals round to the same float."""

    def __new__(cls, token):
        value = super().__new__(cls, token)
        require(math.isfinite(value), "non-finite number in data file")
        value.token = token
        return value

    def __repr__(self):
        return self.token


class ReviewLoader(getattr(yaml, "CSafeLoader", yaml.SafeLoader)):
    def construct_mapping(self, node, deep=False):
        return unique(self.construct_pairs(node, deep=deep))


ReviewLoader.add_constructor(
    "tag:yaml.org,2002:float", lambda loader, node: ExactFloat(node.value)
)


class ReviewNumbers(numeric.Numbers):
    """Use the legal scan's location and embedded-token rules without lossy keys."""

    def walk(self, node, named, placed, hash_key=False):
        if not isinstance(node, dict):
            super().walk(node, named, placed, hash_key)
            return
        require(len({str(k) for k in node}) == len(node), "ambiguous mapping keys")
        self.keys[placed] = [str(k) for k in node]
        for i, (k, v) in enumerate(node.items()):
            key = str(k)
            # Escape only the location, so key separators stay distinct from paths
            # and synthetic locations; numbers come from the key as written.
            name = (
                key.replace("~", "~0")
                .replace("/", "~1")
                .replace("[", "~2")
                .replace("<", "~3")
            )
            if isinstance(k, (int, float)) and not isinstance(k, bool):
                self.field(
                    f"{named}/<key {name}>", f"{placed}/<key #{i}>", numeric._value(k)
                )
            elif isinstance(k, str):
                self.string(f"{named}/<key {name}>", f"{placed}/<key #{i}>", k)
            self.walk(
                v,
                f"{named}/{name}",
                f"{placed}/#{i}",
                numeric.HASH_KEY.fullmatch(key) is not None,
            )


def csv_rows(ref, path):
    """Cells of each CSV row, to bind a reviewed numeric change to its rows."""
    if ref is None:
        return {}
    text = git("cat-file", "blob", f"{ref}:{path}")
    return {f"row {r + 1}": row for r, row in enumerate(csv.reader(io.StringIO(text)))}


def values(ref, path):
    if ref is None:
        return {}
    text = git("cat-file", "blob", f"{ref}:{path}")
    parsed = ReviewNumbers()
    if path.lower().endswith(".json"):
        obj = json.loads(
            text,
            object_pairs_hook=unique,
            parse_float=ExactFloat,
            parse_constant=ExactFloat,
        )
        parsed.walk(obj, "", "")
    elif path.lower().endswith(".csv"):
        parsed = numeric.numbers(path, text)
        require(parsed.sequence is None, "cannot establish CSV locations")
    else:
        for i, doc in enumerate(yaml.load_all(text, Loader=ReviewLoader)):
            parsed.walk(doc, f"doc{i}", f"doc{i}")
    view = parsed.named
    return {
        **view.fields,
        **{k: sorted(v.elements()) for k, v in view.embedded.items()},
    }


def numeric_delta(base, head):
    """Compare all numeric locations between two locally available Git commits."""
    fields = git(
        "diff", "--no-renames", "--raw", "--no-abbrev", "-z", base, head, "--"
    ).split("\0")
    changes = {}
    for header, path in zip(fields[:-1:2], fields[1::2], strict=True):
        if not path.lower().endswith(numeric.DATA_EXT):
            continue
        _, _, old_blob, new_blob, status = header.split()
        require(status in ("M", "A", "D"), "unsupported data file change")
        old = values(None if status == "A" else base, path)
        new = values(None if status == "D" else head, path)
        delta = {
            k: [old.get(k), new.get(k)]
            for k in sorted(old.keys() | new.keys())
            if old.get(k) != new.get(k)
        }
        if delta and path.lower().endswith(".csv"):
            # Positions alone cannot tell a changed value from swapped rows.
            before = csv_rows(None if status == "A" else base, path)
            after = csv_rows(None if status == "D" else head, path)
            delta.update(
                (k, [before.get(k), after.get(k)])
                for k in sorted(before.keys() | after.keys())
                if before.get(k) != after.get(k)
            )
        elif delta:
            # A positional numeric delta cannot identify a nested record, or
            # even tell whether a sibling or parent field names the equipment.
            delta["blobs"] = [
                None if status == "A" else old_blob,
                None if status == "D" else new_blob,
            ]
        if delta:
            changes[path] = delta
    return changes


def preserve(args):
    record = read_record(args.review)
    require(
        set(record) == {"approved", "declaration", "changes"}
        and record["approved"] is True,
        "expected an approved numeric review",
    )
    line = record["declaration"]
    require(
        isinstance(line, str)
        and line.isprintable()
        and line == line.strip()
        and re.fullmatch(r"Numbers-changed: \S.*", line),
        "invalid reviewed declaration",
    )
    head = revision(args.head)
    bases = git("merge-base", "--all", revision(args.base), head).splitlines()
    require(len(bases) == 1, "expected a single PR merge base")
    delta = numeric_delta(bases[0], head)
    require(delta and delta == record["changes"], "numeric delta differs or is empty")
    message = args.message.read_text(encoding="utf-8").rstrip()
    require(message.strip() and "\0" not in message, "invalid merge message")
    existing = re.findall(r"(?im)^[ \t]*Numbers-changed\b.*$", message)
    if existing:
        require(
            existing == [line] and message.endswith("\n\n" + line),
            "conflicting or misplaced declaration",
        )
    else:
        message += "\n\n" + line
    return message + "\n", 0


def main(argv=None):
    parser = argparse.ArgumentParser(
        prog="pr_evidence",
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    commands = parser.add_subparsers(required=True)
    gate = commands.add_parser(
        "render_local_gate_evidence", help="verify a local fast gate run"
    )
    gate.add_argument("--reports", type=Path, default=Path("reports/fast-gate"))
    gate.set_defaults(action=render)
    trailer = commands.add_parser(
        "preserve_numeric_change_trailer", help="check a reviewed numeric delta"
    )
    trailer.add_argument("--review", type=Path, required=True)
    trailer.add_argument("--base", required=True)
    trailer.add_argument("--head", default="HEAD")
    trailer.add_argument("--message", type=Path, required=True)
    trailer.set_defaults(action=preserve)
    for command in (gate, trailer):
        command.add_argument(
            "--output", type=Path, help="create a new file instead of stdout"
        )
        command.add_argument(
            "--dry", action="store_true", help="print only, even with --output"
        )
    args = parser.parse_args(argv)
    try:
        text, code = args.action(args)
        if args.output and not args.dry:
            with args.output.open("x", encoding="utf-8", newline="\n") as stream:
                stream.write(text)
        else:
            sys.stdout.write(text)
        return code
    except (
        ValueError,
        KeyError,
        TypeError,
        OSError,
        OverflowError,
        ET.ParseError,
        yaml.YAMLError,
        RecursionError,
        subprocess.CalledProcessError,
    ) as exc:
        problem = (
            "renewed review required"
            if args.action == preserve
            else "incomplete or inconsistent gate"
        )
        print(f"pr_evidence: {problem}: {exc}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main())
