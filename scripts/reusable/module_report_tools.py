#!/usr/bin/env python3
"""Maintain existing module reports from reviewed YAML or JSON, offline.

Run from the project test environment with trusted repository builders. Inputs
use repository-relative paths. See docs/module-report-tools.md for schemas.
"""

from __future__ import annotations

import argparse
import ast
from datetime import date
import difflib
import hashlib
from html import escape
import json
import math
import operator
import os
from pathlib import Path, PurePath
import re
import shutil
import subprocess
import sys
import tempfile
from unittest.mock import patch

import numpy as np
import yaml

ROOT = Path(__file__).resolve().parents[2]
sys.path[:0] = [str(ROOT), str(ROOT / "src")]
from digitalmodel.common import validate  # noqa: E402
from scripts import check_generated_html as scanner  # noqa: E402
from scripts.reports import module_report_kit as kit  # noqa: E402

MODULES = Path("docs/reports/modules")
REGISTRY = Path("scripts/generated_html_ownership.py")
EXAMPLE = "python scripts/reusable/module_report_tools.py ownership docs/reports/modules/thermal/manifest.json --dry"


def require(condition, message):
    if not condition:
        raise ValueError(message)


def unique(pairs):
    result = {}
    for key, value in pairs:
        require(
            isinstance(key, str) and key not in result,
            f"invalid or duplicate key {key!r}",
        )
        result[key] = value
    return result


class Loader(yaml.SafeLoader):
    def construct_scalar(self, node):
        """Read YAML scalars without treating clock notation as a number."""
        value = super().construct_scalar(node)
        if node.tag in ("tag:yaml.org,2002:int", "tag:yaml.org,2002:float"):
            require(":" not in value, "sexagesimal numbers are not supported")
        return value

    def construct_mapping(self, node, deep=False):
        return unique(self.construct_pairs(node, deep=True))


def read(path):
    text = path.read_text(encoding="utf-8")
    if path.suffix == ".json":
        return json.loads(text, object_pairs_hook=unique)
    require(path.suffix in (".yaml", ".yml"), f"expected JSON or YAML: {path}")
    return yaml.load(text, Loader=Loader)


def fields(obj, required, optional=""):
    require(isinstance(obj, dict), "expected a mapping")
    missing = set(required.split()) - obj.keys()
    extra = obj.keys() - set((required + " " + optional).split())
    require(
        not missing and not extra,
        f"missing {sorted(missing)}, unexpected {sorted(extra)}",
    )


def label(value):
    require(
        isinstance(value, str) and value.strip() and value.isprintable(),
        f"expected nonempty printable text, got {value!r}",
    )
    return value


def rows(value):
    require(isinstance(value, list) and value, "expected a nonempty list")
    return value


def posix(path):
    """Repository identifiers and manifest keys always use forward slashes."""
    return PurePath(path).as_posix()


def local(name):
    """Require an existing repository file with exact spelling and no symlinks."""
    if isinstance(name, PurePath):
        name = posix(name)
    path = Path(label(name))
    require(
        re.fullmatch(r"[\w./-]+", name)
        and name == path.as_posix()
        and not path.is_absolute()
        and not any(part.startswith(".") for part in path.parts)
        and (ROOT / path).resolve() == ROOT / path
        and (ROOT / path).is_file(),
        f"missing or unsafe repository file: {name}",
    )
    # Windows Path equality folds case, but Git and manifest keys do not.
    parent = ROOT
    for part in path.parts:
        require(part in os.listdir(parent), f"repository path case mismatch: {name}")
        parent = parent / part
    return path


def module_dir(slug):
    require(re.fullmatch(r"[\w-]+", label(slug)), f"invalid module {slug}")
    return MODULES / slug


def digest(data):
    return hashlib.sha256(data).hexdigest()


def git(*args):
    return subprocess.run(
        ["git", "--literal-pathspecs", *args], cwd=ROOT, check=True, capture_output=True
    ).stdout


def write(changes, dry):
    """Publish validated bytes, or emit the same edits as an applicable patch."""
    for path, new in changes.items():
        old = (ROOT / path).read_bytes()
        if old == new:
            continue
        if dry:
            sys.stdout.writelines(
                difflib.unified_diff(
                    old.decode().splitlines(True),
                    new.decode().splitlines(True),
                    f"a/{posix(path)}",
                    f"b/{posix(path)}",
                )
            )
        else:
            (ROOT / path).write_bytes(new)
            print(posix(path))


def sources(manifest):
    require(isinstance(manifest, dict), "expected manifest mapping")
    bound = manifest.get("sources", manifest.get("sources_at_build", {}))
    require(isinstance(bound, dict), "expected source digest mapping")
    return bound


def builder_path(manifest):
    names = {
        p
        for p in sources(manifest)
        if p.startswith("scripts/reports/build_") and p.endswith(".py")
    }
    if "generator" in manifest:
        names.add(manifest["generator"])
    require(len(names) == 1, f"ambiguous or missing report builder: {sorted(names)}")
    builder = local(names.pop())
    require(
        builder.parent == Path("scripts/reports") and builder.match("build_*.py"),
        f"unsupported builder {builder}",
    )
    return builder


class Report:
    """A manifest, its bound bytes and an isolated replay of its existing CLI."""

    def __init__(self, directory):
        self.directory = directory
        self.manifest = read(ROOT / local(directory / "manifest.json"))
        self.builder = builder_path(self.manifest)
        self.code = (ROOT / self.builder).read_text(encoding="utf-8")
        self.files = {
            n: (ROOT / local(directory / n)).read_bytes() for n in kit.ARTIFACTS
        }
        self.check_artifacts(self.manifest, self.files)
        self.bound = sources(self.manifest)
        for name, value in self.bound.items():
            local(name)
            require(re.fullmatch("[0-9a-f]{64}", value), f"invalid digest for {name}")
        self.results = read(ROOT / directory / "results.json")
        json.dumps(self.results, allow_nan=False)

    @staticmethod
    def check_artifacts(manifest, files):
        expected = {
            n: digest(data) for n, data in files.items() if n != "manifest.json"
        }
        require(
            manifest["artifacts"] == expected,
            "artifact hashes or file set disagree with manifest",
        )

    def replay(self, code, additional=()):
        """Replay nonempty trusted Python source with a list or tuple of local files."""
        require(isinstance(code, str) and code.strip(), "expected builder source text")
        require(isinstance(additional, (list, tuple)), "expected a sequence of sources")
        paths = set(self.bound) | {posix(local(p)) for p in additional}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "repo"
            output = root / self.directory
            root.mkdir()
            shutil.copyfile(ROOT / "pyproject.toml", root / "pyproject.toml")
            for folder in ("src", "scripts/reports"):
                shutil.copytree(
                    ROOT / folder,
                    root / folder,
                    symlinks=True,
                    ignore=shutil.ignore_patterns("__pycache__"),
                )
            # Some calculations read companion datasets beyond the files
            # named by the report itself. Keep those inputs in the copy too.
            if (ROOT / "data").is_dir():
                shutil.copytree(ROOT / "data", root / "data", symlinks=True)
            datasets = {
                Path(p).parent.parent
                for p in self.bound
                if p.startswith("docs/domains/") and len(Path(p).parts) >= 5
            }
            for folder in datasets:
                for file in (ROOT / folder).rglob("*.y*ml"):
                    if file.is_file() and not file.is_symlink():
                        target = root / file.relative_to(ROOT)
                        target.parent.mkdir(parents=True, exist_ok=True)
                        shutil.copyfile(file, target)
            for name in paths:
                target = root / local(name)
                target.parent.mkdir(parents=True, exist_ok=True)
                shutil.copyfile(ROOT / name, target)

            # Compare exact repository spellings even on case-insensitive systems.
            def snapshot():
                hashes = {}
                for path in root.rglob("*"):
                    name = path.relative_to(root).as_posix()
                    require(not path.is_symlink(), f"unexpected report outputs: {name}")
                    if path.is_file():
                        hashes[name] = digest(path.read_bytes())
                return hashes

            # Include the exact bytes edits() will publish, even on CRLF platforms.
            (root / self.builder).write_bytes(code.encode("utf-8"))
            inputs = snapshot()
            expected = {posix(self.directory / name) for name in kit.ARTIFACTS}

            def run(scratch):
                args = [
                    sys.executable,
                    "-B",
                    os.fspath(self.builder),
                    "--output-dir",
                    posix(self.directory),
                ]
                if "--scratch" in code or "kit" in self.manifest:
                    args.extend(["--scratch", os.fspath(Path(tmp) / scratch)])
                env = dict(
                    os.environ, PYTHONPATH=os.fspath(root / "src"), PYTHONHASHSEED="0"
                )
                proc = subprocess.run(
                    args, cwd=root, env=env, timeout=50, capture_output=True
                )
                if proc.returncode:
                    raise ValueError(
                        f"{self.builder} failed: {proc.stderr.decode(errors='replace')}"
                    )
                return snapshot()

            # Clean replay: the builder adds exactly the five artifacts.
            rebuilt = run("scratch")
            added = rebuilt.keys() - inputs.keys()
            changed = {name for name, sha in inputs.items() if rebuilt.get(name) != sha}
            require(
                added == expected and not changed,
                f"unexpected report outputs: {sorted((added ^ expected) | changed)}",
            )
            files = {n: (output / n).read_bytes() for n in kit.ARTIFACTS}
            # Documented rebuild: run again over the committed artifacts. It
            # must leave exactly the five artifacts, byte-identical to the
            # clean replay, and change or add nothing else in the checkout.
            for name, data in self.files.items():
                (output / name).write_bytes(data)
            again = run("scratch-existing")
            added = again.keys() - rebuilt.keys()
            changed = {name for name, sha in rebuilt.items() if again.get(name) != sha}
            require(
                not added and not changed,
                f"unexpected report outputs: {sorted(added | changed)}",
            )
            after = read(output / "manifest.json")
            self.check_artifacts(after, files)
            require(
                files["results.json"] == self.files["results.json"],
                f"{self.directory}: calculation results changed, review separately",
            )
            require(
                sources(after) == {p: inputs[p] for p in paths},
                "rebuilt source declarations or digests disagree",
            )
            for key in ("generator", "kit"):
                if key in self.manifest:
                    path = self.manifest[key]
                    require(
                        after[key] == path
                        and after[key + "_sha256"] == inputs[posix(local(path))],
                        f"inconsistent {key} binding",
                    )
            return after, files

    def edits(self, code, files):
        return {
            self.builder: code.encode(),
            **{self.directory / k: v for k, v in files.items()},
        }


def from_manifest(path):
    relative = path.absolute().relative_to(ROOT)
    require(
        relative.name == "manifest.json" and relative.parent.parent == MODULES,
        "expected docs/reports/modules/<module>/manifest.json",
    )
    return Report(module_dir(relative.parent.name))


def assignment(code, name):
    nodes = [
        node.value
        for node in ast.parse(code).body
        if isinstance(node, ast.Assign)
        and any(isinstance(t, ast.Name) and t.id == name for t in node.targets)
    ]
    require(len(nodes) == 1, f"expected one {name} assignment")
    return nodes[0]


def extend_list(code, name, values):
    node = assignment(code, name)
    # AST columns count UTF-8 bytes. Keep comments, comprehensions and formatting.
    raw = code.encode()
    offset = (
        sum(map(len, raw.splitlines(True)[: node.end_lineno - 1])) + node.end_col_offset
    )
    return (raw[:offset] + (" + " + repr(values)).encode() + raw[offset:]).decode()


def letter(index):
    """Convert a positive integer revision number to its letter sequence."""
    validate.positive("revision index", index)
    index = operator.index(index)
    result = ""
    while index:
        index, remainder = divmod(index - 1, 26)
        result = chr(65 + remainder) + result
    return result


def append_revision(cfg, path, dry):
    """Accept a calendar date, change text, finding IDs and independent files."""
    fields(cfg, "module date change findings sources")
    report = Report(module_dir(cfg["module"]))
    when = cfg["date"]
    if type(when) is date:  # YAML date, excluding datetime timestamps
        when = when.isoformat()
    require(isinstance(when, str), "expected a calendar date")
    try:
        require(date.fromisoformat(when).isoformat() == when, "noncanonical date")
    except ValueError as exc:
        raise ValueError("expected a valid YYYY-MM-DD date") from exc
    change = label(cfg["change"])
    findings = rows(cfg["findings"])
    for finding in findings:
        require(re.fullmatch(r"[\w-]+", label(finding)), f"invalid finding {finding}")
    support = [posix(local(p)) for p in rows(cfg["sources"])]
    destinations = {posix(report.directory / name) for name in report.files}
    require(
        destinations.isdisjoint(report.bound) and destinations.isdisjoint(support),
        "generated report files cannot serve as their own source evidence",
    )
    merged = json.loads(
        git("show", f"origin/main:{posix(report.directory)}/changes.json")
    )
    require(
        [r["revision"] for r in merged] == [letter(i + 1) for i in range(len(merged))],
        "merged revision letters are not consecutive",
    )
    require(
        merged and when >= merged[-1]["date"],
        "missing history or date precedes latest merged revision",
    )
    current = json.loads(report.files["changes.json"])
    code = report.code
    if any(r["change"] == change and r["date"] == when for r in merged):
        expected = merged
    else:
        expected = merged + [
            dict(
                revision=letter(len(merged) + 1),
                date=when,
                change=change,
                findings=findings,
            )
        ]
    require(current in (merged, expected), "local history diverges from origin/main")
    if current != expected:
        code = extend_list(code, "CHANGES", expected[-1:])
    extra = sorted(set(support) - report.bound.keys())
    if extra:
        code = extend_list(code, "SOURCES", extra)
    after, files = report.replay(code, extra)
    require(
        after.get("reviewed_source_revision")
        == report.manifest.get("reviewed_source_revision"),
        "reviewed revision changed",
    )
    page = files["index.html"].decode()
    require(json.loads(files["changes.json"]) == expected, "builder history mismatch")
    for row in expected:
        cells = "".join(
            f"<td>{escape(row[k])}</td>" for k in ("revision", "date", "change")
        )
        require(
            page.count(cells) == 1,
            f"missing or duplicate history row {row['revision']}",
        )
    embedded = re.search(r'<script id="changes"[^>]*>(.*?)</script>', page, re.S)
    require(
        embedded and json.loads(embedded[1]) == expected, "embedded history mismatch"
    )
    write(report.edits(code, files), dry)


def newest_match(bindings):
    """Search main in topological order, skipping commits with identical trees.

    The newest matching tree is either the tip or a parent of a commit
    changing a bound path. Include every parent at merges.
    """
    tip = git("rev-parse", "origin/main").decode().strip()
    require(bindings, "no package sources bound")
    objects = {}

    def matches(commit):
        listing = git("ls-tree", "-rz", commit, "--", *bindings)
        entries = [e.split(b"\t", 1) for e in listing.split(b"\0") if e]
        if len(entries) != len(bindings):
            return False
        for info, path in entries:
            oid = info.split()[-1].decode()
            if oid not in objects:
                objects[oid] = digest(git("cat-file", "blob", oid))
            if bindings[path.decode()] != objects[oid]:
                return False
        return True

    if matches(tip):
        return tip
    parents = set(
        git("log", "--full-history", "--format=%P", tip, "--", *bindings)
        .decode()
        .split()
    )
    for commit in git("rev-list", "--topo-order", tip).decode().splitlines():
        if commit in parents and matches(commit):
            return commit
    raise ValueError("no ancestor of origin/main contains all recorded package bytes")


def pinned(report, old):
    """Refuse reports whose own tests state their provenance independently.

    A bound reporting test may check the reviewed revision only through the
    kit's check_reviewed_revision, which a rebind keeps true. A test that
    pins the old SHA or compares sources against the revision itself, such
    as an expected set of corrected files, records a reviewed-source
    statement that a rebind would silently contradict.
    """
    for name in report.bound:
        if not name.startswith("tests/reporting/"):
            continue
        text = (ROOT / name).read_text(encoding="utf-8")
        require(old not in text, f"{name} pins {old[:12]}, review separately")
        for node in ast.walk(ast.parse(text)):
            if not isinstance(node, ast.FunctionDef):
                continue
            body = ast.unparse(node)
            require(
                not re.search(r"\breviewed_(source_)?revision\b", body)
                or "check_reviewed_revision(" in body,
                f"{name}::{node.name} states the reviewed-source provenance "
                "itself, reconcile it before rebinding",
            )


def rebind(cfg, path, dry):
    """Rebind a current module manifest with a full reviewed Git commit ID."""
    report = from_manifest(path)
    require(cfg == report.manifest, "expected the current report manifest")
    old = cfg["reviewed_source_revision"]
    require(kit.FULL_SHA.fullmatch(old), "invalid reviewed revision")
    pinned(report, old)
    if "kit" in cfg:
        # Invert kit.all_sources. Only the reporting test and style inputs
        # are added separately from the revision-bound spec.sources.
        tests = [p for p in report.bound if p.startswith("tests/reporting/")]
        require(len(tests) == 1, "expected exactly one reporting test")
        bindings = {
            p: v
            for p, v in report.bound.items()
            if p != tests[0] and p not in kit.STYLE
        }
    else:
        bindings = {p: v for p, v in report.bound.items() if p.startswith("src/")}
    new = newest_match(bindings)
    git("merge-base", "--is-ancestor", new, "origin/main")
    code, count = re.subn(
        rf"""(\b(?:reviewed_revision|REVIEWED_REVISION)\s*=\s*["']){old}(?=["'])""",
        lambda m: m[1] + new,
        report.code,
    )
    require(count == 1, "expected one literal reviewed revision matching the manifest")
    after, files = report.replay(code)
    require(
        after["reviewed_source_revision"] == new,
        "builder did not publish reviewed revision",
    )
    for name, value in report.bound.items():
        if name != posix(report.builder):
            require(sources(after)[name] == value, f"{name} changed, review separately")
    require(
        files["changes.json"] == report.files["changes.json"],
        "revision history changed",
    )
    require(
        old == new or old.encode() not in files["index.html"],
        "HTML still references the previous reviewed revision",
    )
    write(report.edits(code, files), dry)


def digest_edits(report, changed):
    """Reconstruct the only allowed diff, independently of the builder."""
    after, files = report.replay(report.code)
    expected = json.loads(report.files["manifest.json"])
    page = report.files["index.html"].decode()
    for name in sorted(changed):
        new = digest((ROOT / name).read_bytes())
        if name in report.bound:
            old = report.bound[name]
            revision = report.manifest.get("reviewed_source_revision")
            if revision is not None:
                require(
                    kit.FULL_SHA.fullmatch(revision)
                    and git("cat-file", "-t", revision).strip() == b"commit",
                    f"{report.directory}: invalid reviewed revision",
                )
                shown = subprocess.run(
                    ["git", "--literal-pathspecs", "show", f"{revision}:{name}"],
                    cwd=ROOT,
                    capture_output=True,
                )
                require(
                    shown.returncode == 0 and digest(shown.stdout) == new,
                    f"{report.directory}: {name} differs from reviewed revision "
                    f"{revision[:12]}, review separately",
                )
            sources(expected)[name] = new
            # Only replace a digest in the register row for this very path.
            row = rf"(<li>[^\n]*?{re.escape(escape(name))}(?:</code>|</a>); SHA-256: <code>){old}(</code></li>)"
            page = re.sub(row, lambda m: m[1] + new + m[2], page)
        for key in ("generator", "kit"):
            if expected.get(key) == name:
                expected[key + "_sha256"] = new
    expected["artifacts"]["index.html"] = digest(page.encode())
    require(
        after == expected
        and files["index.html"] == page.encode()
        and files["manifest.json"] == kit.json_text(expected).encode(),
        f"{report.directory}: differences beyond source digests, review separately",
    )
    return {report.directory / n: files[n] for n in ("index.html", "manifest.json")}


def refresh(cfg, path, dry):
    changed = {posix(local(p)) for p in rows(cfg)}
    edits = {}
    for file in sorted((ROOT / MODULES).glob("*/manifest.json")):
        data = read(file)
        bound = set(sources(data)) | {data.get("generator"), data.get("kit")}
        if affected := changed & bound:
            edits.update(digest_edits(from_manifest(file), affected))
    write(edits, dry=True)


def owner(cfg, path):
    """Verify a current manifest or YAML paths for a replayable module report."""
    if path.suffix == ".json":
        report = from_manifest(path)
        require(cfg == report.manifest, "expected the current report manifest")
        tests = [
            p
            for p in report.bound
            if re.fullmatch(r"tests/reporting/test_[\w-]+\.py", p)
        ]
        require(len(tests) == 1, "expected exactly one reporting test")
        builder, directory, test = report.builder, report.directory, local(tests[0])
        for p in (builder, test):
            expected = report.bound.get(posix(p), cfg.get("generator_sha256"))
            require(digest((ROOT / p).read_bytes()) == expected, f"stale evidence: {p}")
    else:
        fields(cfg, "builder output_dir test")
        builder, test = local(cfg["builder"]), local(cfg["test"])
        directory = Path(label(cfg["output_dir"]))
        require(
            cfg["output_dir"] == posix(module_dir(directory.name)),
            "expected a module-only output directory",
        )
        require(
            builder.parent == Path("scripts/reports")
            and test.parent == Path("tests/reporting")
            and test.match("test_*.py"),
            "invalid builder or reporting test",
        )
        report = Report(directory)
        require(builder == report.builder, "builder differs from the module manifest")
    source = report.code
    evidence = (ROOT / test).read_text(encoding="utf-8")
    require(
        posix(builder) in evidence
        and posix(directory) in evidence
        and "index.html" in evidence
        and "def test_" in evidence,
        f"{test} must reference the builder and destination",
    )
    destinations = set(re.findall(r"docs/reports/modules/[\w-]+", source))
    require(
        destinations == {posix(directory)}
        and "--output-dir" in source
        and "index.html" in source,
        "missing or ambiguous declared destination",
    )
    tree = ast.parse(source)
    assignments = [
        n
        for n in ast.walk(tree)
        if isinstance(n, ast.Assign)
        and any(isinstance(t, ast.Name) and t.id == "outputs" for t in n.targets)
    ]
    require(
        len(assignments) == 1 and len(assignments[0].targets) == 1,
        "expected one unaliased outputs assignment",
    )
    assignment_node = assignments[0]
    outputs = assignment_node.value
    expected = set(kit.ARTIFACTS) - {"manifest.json"}
    require(
        isinstance(outputs, ast.Dict)
        and len(outputs.keys) == len(expected)
        and {ast.literal_eval(k) for k in outputs.keys} == expected,
        "cannot establish the complete set of module outputs",
    )
    parents = {
        child: node for node in ast.walk(tree) for child in ast.iter_child_nodes(node)
    }
    # The standard builder writes each key directly. Require the loop to
    # follow the literal in the same function, with no intervening alias,
    # extra iterable, or opportunity to reassign the filename.
    function = parents[assignment_node]
    require(
        isinstance(function, ast.FunctionDef), "expected outputs in a builder function"
    )
    body = function.body
    index = body.index(assignment_node) + 1
    loop = body[index] if index < len(body) else None
    require(
        isinstance(loop, ast.For)
        and ast.unparse(loop.iter) == "outputs.items()"
        and isinstance(loop.target, ast.Tuple)
        and len(loop.target.elts) == 2
        and all(isinstance(t, ast.Name) for t in loop.target.elts)
        and loop.target.elts[0].id == "name"
        and loop.target.elts[1].id != "name"
        and len(loop.body) == 1
        and isinstance(loop.body[0], ast.Expr)
        and not loop.orelse,
        "expected a direct write loop over outputs.items()",
    )
    writes = set()
    writers = {"write_text", "write_bytes"}
    for node in ast.walk(tree):
        if (
            isinstance(node, ast.Name)
            and node.id == "outputs"
            and node is not assignment_node.targets[0]
        ):
            parent = parents.get(node)
            grand = parents.get(parent)
            read_only = (
                isinstance(parent, ast.Attribute)
                and parent.attr in ("items", "keys", "values")
                and isinstance(grand, ast.Call)
                and grand.func is parent
                and not grand.args
                and not grand.keywords
            ) or (
                isinstance(parent, (ast.For, ast.comprehension)) and parent.iter is node
            )
            require(read_only, "unverified change to the module outputs")
        if isinstance(node, ast.Constant) and isinstance(node.value, str):
            text = node.value
            # The kit's stylesheet and example page are known read-only inputs.
            if text in kit.STYLE:
                continue
            require(
                not re.search(r"docs/(?!reports/modules/)[\w_-]+/[^ \n]*\.html", text),
                "additional HTML destination needs manual review",
            )
        if isinstance(node, ast.Attribute) and node.attr in writers:
            call = parents[node]
            require(
                isinstance(call, ast.Call) and call.func is node,
                "cannot verify outputs through an indirect writer",
            )
            target = ast.unparse(node.value)
            if target == "output_dir / name":
                require(
                    call is loop.body[0].value, "write outside verified outputs loop"
                )
            writes.add(target)
        if isinstance(node, ast.Call):
            method = ast.unparse(node.func).split(".")[-1]
            require(
                method
                not in {"open", "write", "writelines", "copyfile", "copy", "to_html"}
                and (method not in writers or isinstance(node.func, ast.Attribute)),
                f"unclassified file operation {method}",
            )
    require(
        writes == {"output_dir / name", "output_dir / 'manifest.json'"},
        "ambiguous builder write",
    )
    # Verify the effects of the builder, including indirect copies through ROOT.
    report.replay(source)
    return posix(builder), posix(directory), posix(test)


def ownership(cfg, path, dry):
    builder, directory, test = owner(cfg, path)
    require(
        builder in scanner.discover_candidate_generators(ROOT),
        "builder not detected by scanner",
    )
    require(
        builder not in scanner.EXCLUDED_GENERATORS
        and builder not in scanner.BUILD_OUTPUT_GENERATORS
        and all(g.script != builder for g in scanner.GENERATORS),
        "conflicting ownership",
    )
    code = (ROOT / REGISTRY).read_text(encoding="utf-8")
    node = assignment(code, "DISCOVERY_FALSE_POSITIVES")
    registry = ast.literal_eval(node)
    require(len(registry) == len(node.keys), "duplicate registry entries")
    for owner_path, description in registry.items():
        if owner_path != builder:
            require(
                directory
                not in re.findall(r"docs/reports/modules/[\w-]+", description),
                f"{directory} already claimed by {owner_path}",
            )
    if builder not in registry:
        reason = f"Generates only {directory}/index.html, verified by {test}"
        lines = code.splitlines(True)
        lines.insert(
            node.end_lineno - 1, f"    {json.dumps(builder)}: {json.dumps(reason)},\n"
        )
        code = "".join(lines)
        registry[builder] = reason
        require(
            ast.literal_eval(assignment(code, "DISCOVERY_FALSE_POSITIVES")) == registry,
            "registry insertion failed",
        )
    with patch.object(scanner, "DISCOVERY_FALSE_POSITIVES", registry):
        errors = scanner.validate_registry(ROOT)
    require(not errors, "\n".join(errors))
    write({REGISTRY: code.encode()}, dry)


def keys(value):
    return label(value).split(".")


def lookup(data, path):
    for key in keys(path):
        if isinstance(data, list) and key.isdecimal():
            data = data[int(key)]
        else:
            require(
                isinstance(data, dict) and key in data, f"unknown result path {path}"
            )
            data = data[key]
    return data


def revision_tests(cfg, path, dry):
    fields(cfg, "module revisions")
    report = Report(module_dir(cfg["module"]))
    history = {r["revision"] for r in json.loads(report.files["changes.json"])}
    cases = []
    imports = set()
    for row in rows(cfg["revisions"]):
        fields(row, "revision assertion path replacement markers")
        revision = label(row["revision"])
        require(
            re.fullmatch("[A-Z]+", revision) and revision in history,
            f"unknown revision {revision}",
        )
        name = label(row["assertion"])
        require(
            re.fullmatch(r"assert_\w+", name),
            "expected an independent assert_ function",
        )
        tests = [
            p
            for p in report.bound
            if p.startswith("tests/reporting/")
            and any(
                isinstance(n, ast.FunctionDef) and n.name == name
                for n in ast.parse((ROOT / p).read_bytes()).body
            )
        ]
        require(len(tests) == 1, f"expected one independent function {name}")
        module = tests[0][:-3].replace("/", ".")
        require(all(x.isidentifier() for x in module.split(".")), "invalid test import")
        imports.add(f"from {module} import {name}")
        value = row["replacement"]
        require(
            isinstance(value, (float, int, str, bool))
            and value != lookup(report.results, row["path"]),
            "supply a distinct incorrect scalar replacement",
        )
        json.dumps(value, allow_nan=False)
        markers = [label(m) for m in rows(row["markers"])]
        require(revision not in [c[0] for c in cases], "duplicate revision")
        cases.append((revision, name, row["path"], value, markers))
    params = "\n".join(
        f"    pytest.param({fn}, {p!r}, {v!r}, {m!r}, id={rev!r}),"
        for rev, fn, p, v, m in cases
    )
    print(f'''"""Generated report checks. Expected values come from independent assertions."""
from copy import deepcopy
import json

import pytest

from scripts.reusable.module_report_tools import Report, lookup, module_dir
{chr(10).join(sorted(imports))}


@pytest.fixture(scope="module")
def report():
    return Report(module_dir({cfg["module"]!r}))


@pytest.fixture(scope="module")
def replay(report):
    _, files = report.replay(report.code)
    return json.loads(files["results.json"])


@pytest.mark.parametrize("check, path, wrong, markers", [
{params}
])
class TestReportRevisions:
    def test_committed(self, report, check, path, wrong, markers):
        check(report.results)

    def test_replayed(self, replay, check, path, wrong, markers):
        check(replay)

    def test_wrong_value(self, report, check, path, wrong, markers):
        data = deepcopy(report.results)
        check(data)
        parent, _, key = path.rpartition(".")
        target = lookup(data, parent) if parent else data
        target[int(key) if isinstance(target, list) else key] = wrong
        with pytest.raises(AssertionError):
            check(data)

    def test_text(self, report, check, path, wrong, markers):
        for marker in markers:
            assert marker in report.files["index.html"].decode()
''')


def refusal_tables(cfg, path, dry):
    fields(cfg, "module tables")
    report = Report(module_dir(cfg["module"]))
    code = report.code
    snippets = {}
    for table in rows(cfg["tables"]):
        fields(table, "id path caption findings before")
        ident = label(table["id"])
        require(
            re.fullmatch(r"[A-Za-z0-9_-]+", ident) and ident not in snippets,
            "invalid or duplicate table identifier",
        )
        findings = ", ".join(label(f) for f in rows(table["findings"]))
        refusals = lookup(report.results, table["path"])
        require(
            isinstance(refusals, dict)
            and refusals
            and keys(table["path"])[-1] == "refusals",
            "expected recorded refusal messages",
        )
        start = (
            f'<table id="{ident}"><thead><tr><th>Invalid input</th>'
            "<th>Recorded refusal</th></tr></thead><tbody>"
        )
        end = (
            f'</tbody></table>\n<p class="caption">Table {ident}. '
            f"{escape(label(table['caption']))} ({escape(findings)}).</p>"
        )
        snippets[ident] = (
            start
            + "".join(
                f"<tr><td>{escape(label(k))}</td><td><code>{escape(label(v))}</code></td></tr>"
                for k, v in sorted(refusals.items())
            )
            + end
        )
        var = "refusal_table_" + ident.replace("-", "_")
        access = "data" + "".join(f"[{k!r}]" for k in keys(table["path"]))
        statement = (
            f"    {var} = ({start!r} + ''.join(\n"
            '        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>"\n'
            f"        for k, v in sorted({access}.items())) + {end!r})\n"
        )
        anchor = label(table["before"])
        require(
            anchor.startswith("<") and code.count(anchor) == 1,
            "expected one HTML insertion point",
        )
        token = "{" + var + "}"
        if statement in code and token in code:
            continue
        require(
            var not in code
            and f'id="{ident}"' not in report.files["index.html"].decode(),
            f"conflicting table {ident}",
        )
        page = "    page = f"
        require(
            code.count(page) == 1 and "esc = html.escape" in code,
            "unsupported render template",
        )
        code = code.replace(anchor, token + "\n" + anchor).replace(
            page, statement + page
        )
    after, files = report.replay(code)
    require(
        files["changes.json"] == report.files["changes.json"]
        and after.get("reviewed_source_revision")
        == report.manifest.get("reviewed_source_revision"),
        "unexpected revision change",
    )
    for ident, snippet in snippets.items():
        require(
            files["index.html"].decode().count(snippet) == 1,
            f"refusal table mismatch: {ident}",
        )
    write(report.edits(code, files), dry)


def axis(spec, start, end):
    """Map increasing finite limits to finite SVG endpoints, positive limits for log."""
    fields(spec, "limits scale label unit")
    start = validate.finite("axis start", start)
    end = validate.finite("axis end", end)
    # Preserve mixed types and masks until the validator has inspected each cell.
    limits = validate.finite_values(
        "axis limits", np.asarray(rows(spec["limits"]), dtype=object)
    )
    require(limits.shape == (2,), "expected two scalar axis limits")
    low, high = limits.tolist()
    scale = label(spec["scale"])
    require(
        scale in ("log", "linear") and low < high and (scale != "log" or low > 0),
        "invalid scale or axis limits",
    )
    transform = math.log10 if scale == "log" else float
    span = validate.positive("axis span", transform(high) - transform(low))

    def coordinate(value):
        """Accept a finite scalar within the inclusive axis limits."""
        value = validate.in_range("coordinate", value, low, high)
        fraction = (transform(value) - transform(low)) / span
        pixel = validate.finite("SVG coordinate", start + fraction * (end - start))
        return f"{pixel:.3f}"

    title = f"{label(spec['label'])} [{label(spec['unit'])}] ({scale})"
    return coordinate, escape(title)


def svg(cfg, path, dry):
    fields(cfg, "module title x y series", "references")
    data = Report(module_dir(cfg["module"])).results
    x, xlabel = axis(cfg["x"], 90, 600)
    y, ylabel = axis(cfg["y"], 330, 40)
    title = escape(label(cfg["title"]))
    body = [
        f'<svg xmlns="http://www.w3.org/2000/svg" role="img" aria-label="{title}" viewBox="0 0 800 400">',
        f"<title>{title}</title>",
        '<path d="M90 40V330H600" stroke="currentColor" fill="none"/>',
        f'<text x="345" y="385" text-anchor="middle">{xlabel}</text>',
        f'<text transform="translate(18 185) rotate(-90)" text-anchor="middle">{ylabel}</text>',
    ]
    for value in cfg["x"]["limits"]:
        body.append(f'<text x="{x(value)}" y="350" text-anchor="middle">{value}</text>')
    for value in cfg["y"]["limits"]:
        body.append(f'<text x="84" y="{y(value)}" text-anchor="end">{value}</text>')
    for ref in cfg.get("references", []):
        fields(ref, "axis value label")
        require(ref["axis"] in ("x", "y"), "reference axis must be x or y")
        value = ref["value"]
        line = f"M{x(value)} 40V330" if ref["axis"] == "x" else f"M90 {y(value)}H600"
        body.append(
            f'<path d="{line}" stroke="currentColor" stroke-dasharray="5 4">'
            f"<title>{escape(label(ref['label']))}</title></path>"
        )
    for index, series in enumerate(rows(cfg["series"])):
        fields(series, "path x y label")
        points = [
            (x(lookup(r, series["x"])), y(lookup(r, series["y"])))
            for r in rows(lookup(data, series["path"]))
        ]
        require(len(points) >= 2, "a series requires at least two points")
        pairs = " ".join(f"{a},{b}" for a, b in points)
        name = escape(label(series["label"]))
        color = f"hsl({index * 137 % 360},70%,38%)"
        body.extend(
            [
                f'<g aria-label="{name}" fill="{color}"><title>{name}</title>',
                f'<text x="615" y="{55 + index * 22}">{name}</text>',
                f'<polyline fill="none" stroke="{color}" points="{pairs}"/>',
            ]
        )
        body.extend(f'<circle cx="{a}" cy="{b}" r="3"/>' for a, b in points)
        body.append("</g>")
    print("\n".join([*body, "</svg>"]))


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__, epilog=EXAMPLE)
    commands = parser.add_subparsers(required=True)
    for name, run, help_text in (
        (
            "append-revision",
            append_revision,
            "Append revision.yml to merged history and rebuild",
        ),
        (
            "revision-tests",
            revision_tests,
            "Emit pytest from report_revisions.yaml to stdout",
        ),
        ("svg", svg, "Render chart.yaml to inline SVG on stdout"),
        (
            "refusal-tables",
            refusal_tables,
            "Insert refusal_tables.yaml into a report builder",
        ),
        ("ownership", ownership, "Verify and register manifest.json or report.yaml"),
        (
            "rebind",
            rebind,
            "Rebind manifest.json to matching source bytes on origin/main",
        ),
        (
            "refresh-digests",
            refresh,
            "Read changed-files.json and emit only a digest patch",
        ),
    ):
        command = commands.add_parser(name, help=help_text, description=help_text)
        command.add_argument("input", type=Path)
        command.add_argument(
            "--dry", action="store_true", help="print proposed edits without writing"
        )
        command.set_defaults(run=run)
    args = parser.parse_args(argv)
    try:
        args.run(read(args.input), args.input, args.dry)
    except subprocess.CalledProcessError as exc:
        parser.error(f"{exc.cmd} failed: {exc.stderr.decode(errors='replace')}")
    except (
        ValueError,
        TypeError,
        KeyError,
        IndexError,
        OSError,
        SyntaxError,
        OverflowError,
        RecursionError,
        yaml.YAMLError,
        subprocess.TimeoutExpired,
    ) as exc:
        parser.error(f"{args.input}: {exc}")


if __name__ == "__main__":
    main()
