#!/usr/bin/env python3
"""Append one approved revision to a module report and check its delivery.

Example revision.yaml for a pile capacity update
    slug: geotechnical
    date: 2026-12-27
    change: Report the shaft friction of each pile layer.

    python scripts/reusable/advance_report_revision.py revision.yaml --dry

Omit --dry to run the repository builder and update docs/reports/modules/<slug>.
Run in the project test environment after editing the calculations and report
content. Supply approved text only. An identical request checks the delivery
again without advancing it, and refuses it as stale when the builder, the kit
or any calculation source bound by manifest.json has changed since the build,
or when manifest.json omits a source that a fresh build of the builder binds.
The fresh build must also bind the same source digests and compute the same
results.json, and the delivered files and sources are read again after it,
so an edit made while the check runs fails the check.
results.json must be a non-empty JSON object with finite numbers. A file that
another writer edits during the advance is kept, never overwritten or rolled
back, and the run fails with a conflict. Each replaced file is kept in a
.recovery-* directory beside it, because an editor's open handle can still
save into it; remove those directories after closing editors.
"""

import argparse
import ast
import hashlib
import html
import json
import os
import re
import subprocess
import sys
import tempfile
from contextlib import ExitStack
from datetime import date
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
if __name__ == "__main__":
    sys.dont_write_bytecode = True
    sys.path.insert(0, str(ROOT))
    sys.path.insert(0, str(ROOT / "src"))
from digitalmodel.common import validate  # noqa: E402
from scripts.reports.module_report_kit import ARTIFACTS, json_text  # noqa: E402
from scripts.reusable._guarded_replace import Conflict, LateSave, guarded_replace  # noqa: E402


def read_request(path):
    """Accept only a flat mapping with three distinct scalar fields."""
    node = yaml.compose(path.read_text(encoding="utf-8"), Loader=yaml.SafeLoader)
    fields = {}
    if not isinstance(node, yaml.MappingNode):
        raise ValueError("expected a YAML mapping of slug, date and change")
    for key, value in node.value:
        if not isinstance(key, yaml.ScalarNode) or key.value in fields:
            raise ValueError("expected distinct field names")
        tags = {"tag:yaml.org,2002:str"}
        if key.value == "date":
            tags.add("tag:yaml.org,2002:timestamp")
        if not isinstance(value, yaml.ScalarNode) or value.tag not in tags:
            raise ValueError(f"expected text for {key.value}")
        fields[key.value] = value.value
    if fields.keys() != {"slug", "date", "change"}:
        raise ValueError("expected exactly slug, date and change")
    slug = fields.pop("slug")
    if not re.fullmatch(r"[a-z][a-z0-9_]*", slug):
        raise ValueError("invalid module slug")
    if date.fromisoformat(fields["date"]).isoformat() != fields["date"]:
        raise ValueError("expected date in YYYY-MM-DD form")
    if not fields["change"].strip() or re.search(
        r"[\x00-\x08\x0b-\x1f]", fields["change"]
    ):
        raise ValueError("change must contain approved text")
    return slug, {"date": fields["date"], "change": fields["change"]}


def successor(revision):
    """Carry trailing Zs in the A, ..., Z, AA, ... sequence."""
    prefix = revision.rstrip("Z")
    carry = "A" * (len(revision) - len(prefix))
    if not prefix:
        return "A" + carry
    return prefix[:-1] + chr(ord(prefix[-1]) + 1) + carry


def builder_history(source):
    """Locate the literal list without importing or reformatting the builder."""
    candidates = []
    tree = ast.parse(source)
    needs_scratch = any(
        (isinstance(n, ast.Constant) and n.value == "--scratch")
        or (isinstance(n, ast.alias) and n.name == "module_report_kit")
        for n in ast.walk(tree)
    )
    for stmt in tree.body:
        if not isinstance(stmt, ast.Assign):
            continue
        if any(isinstance(t, ast.Name) and t.id == "CHANGES" for t in stmt.targets):
            candidates.append(stmt.value)
        elif isinstance(stmt.value, ast.Call):
            candidates.extend(
                k.value
                for k in stmt.value.keywords
                if k.arg == "changes" and isinstance(k.value, ast.List)
            )
    if len(candidates) != 1 or not isinstance(candidates[0], ast.List):
        raise ValueError("expected one literal CHANGES or ReportSpec changes list")
    node = candidates[0]
    rows = ast.literal_eval(node)
    if not rows:
        raise ValueError("missing initial revision")
    revision, day = "", ""
    for row in rows:
        revision = successor(revision)
        if (
            not isinstance(row, dict)
            or row.keys() != {"revision", "date", "change"}
            or row["revision"] != revision
            or not all(isinstance(v, str) for v in row.values())
            or not row["change"].strip()
            or row["date"] < day
            or date.fromisoformat(row["date"]).isoformat() != row["date"]
        ):
            raise ValueError(f"invalid history at expected revision {revision}")
        day = row["date"]
    return rows, node.elts[-1], needs_scratch


def append_row(source, last, row):
    # AST columns are UTF-8 byte offsets. Keep trailing commas and comments.
    lines = source.splitlines(keepends=True)
    end = sum(map(len, lines[: last.end_lineno - 1])) + last.end_col_offset
    prefix = lines[last.lineno - 1][: last.col_offset]
    indent = prefix if not prefix.strip() else b"    "
    entry = json.dumps(row, ensure_ascii=False).encode()
    return source[:end] + b",\n" + indent + entry + source[end:]


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _refuse_constant(token):
    raise ValueError(f"results.json holds non-finite number {token}")


def check_results(data):
    """Accept a non-empty JSON object whose every number is finite.

    Domain: the bytes of results.json. Refused: invalid JSON, a top-level
    value other than an object, an empty object (no computed results), and
    NaN, Infinity or -Infinity anywhere. Null leaves stay allowed, because
    delivered reports use them for quantities a case does not evaluate.
    """
    results = json.loads(data, parse_constant=_refuse_constant)
    if not isinstance(results, dict) or not results:
        raise ValueError("results.json holds no computed results")
    stack = [("results", results)]
    while stack:
        name, value = stack.pop()
        if isinstance(value, dict):
            stack.extend((f"{name}.{k}", v) for k, v in value.items())
        elif isinstance(value, list):
            stack.extend((f"{name}[{i}]", v) for i, v in enumerate(value))
        elif isinstance(value, (int, float)) and not isinstance(value, bool):
            validate.finite(name, value)
    return results


def unique_bindings(pairs):
    bound = {}
    for name, value in pairs:
        if name in bound and bound[name] != value:
            raise ValueError(f"conflicting manifest bindings for {name}")
        bound[name] = value
    return bound


def bound_sources(manifest, require_kit=False):
    """Validate source maps and paired path/digest fields without shadowing."""
    pairs = []
    for key in ("sources", "sources_at_build"):
        if key in manifest:
            part = manifest[key]
            if not isinstance(part, dict) or not part:
                raise ValueError(f"invalid report manifest {key}")
            pairs.extend(part.items())
    if not pairs:
        raise ValueError("missing manifest sources")
    if require_kit and (
        "sources" not in manifest
        or "generator" not in manifest
        or manifest.get("kit") != "scripts/reports/module_report_kit.py"
    ):
        raise ValueError("missing or invalid manifest kit bindings")
    for key in ("kit", "generator"):
        if key in manifest or key + "_sha256" in manifest:
            pairs.append((manifest.get(key), manifest.get(key + "_sha256")))
    for name, value in pairs:
        if (
            not isinstance(name, str)
            or not isinstance(value, str)
            or ROOT not in (ROOT / name).resolve().parents
        ):
            raise ValueError(f"invalid manifest source entry {name!r}")
    return unique_bindings(pairs)


def check_bundle(folder, expected, builder=None):
    """Check the full ordered history and the bytes covered by the manifest.

    With ``builder``, also require the builder and every bound calculation
    source to match the bytes on disk, so a stale delivery is refused.
    """
    for name in ARTIFACTS:
        path = folder / name
        if not path.is_file() or path.is_symlink():
            raise ValueError(f"missing or unsafe report file {name}")
    check_results((folder / "results.json").read_bytes())
    if json.loads((folder / "changes.json").read_bytes()) != expected:
        raise ValueError("changes.json differs from builder history")
    page = (folder / "index.html").read_text(encoding="utf-8")
    rows = re.findall(
        r"<tr>\s*<td>([A-Z]+)</td>\s*<td>([0-9-]+)</td>\s*<td>([^<]*)</td>\s*</tr>",
        page,
    )
    rendered = [(rev, day, html.unescape(change)) for rev, day, change in rows]
    if rendered != [(r["revision"], r["date"], r["change"]) for r in expected]:
        raise ValueError("HTML revision table differs from builder history")
    embedded = re.search(
        r'<script id="changes" type="application/json">(.*?)</script>', page, re.S
    )
    if embedded and json.loads(embedded[1]) != expected:
        raise ValueError("embedded history differs from builder history")
    manifest = json.loads(
        (folder / "manifest.json").read_bytes(), object_pairs_hook=unique_bindings
    )
    if not isinstance(manifest, dict):
        raise ValueError("invalid report manifest")
    uses_kit = builder and any(
        isinstance(node, ast.alias) and node.name.endswith("module_report_kit")
        for node in ast.walk(ast.parse(builder.read_bytes()))
    )
    bound_files = bound_sources(manifest, uses_kit)
    hashes = {n: digest(folder / n) for n in ARTIFACTS if n != "manifest.json"}
    if manifest.get("artifacts", manifest.get("files")) != hashes:
        raise ValueError("manifest does not match report files")
    if builder:
        name = builder.relative_to(ROOT).as_posix()
        if bound_files.get(name) != digest(builder):
            raise ValueError("manifest does not match the revised builder")
        for source, recorded in bound_files.items():
            path = ROOT / source
            if not path.is_file() or digest(path) != recorded:
                raise ValueError(
                    f"stale delivery: {source} changed since the report was built;"
                    " advance the revision to rebuild it"
                )
    return bound_files


def swap(path, expected, data):
    """Replace an existing report or builder path given its old and new bytes."""
    try:
        kept = guarded_replace(path, expected, data, "the advance")
    except LateSave as exc:
        # The caller only registers rollback once swap returns. Undo this
        # install too, provided the new file has not itself been edited.
        conflicts = []
        restore(path, data, expected, conflicts)
        if conflicts:
            raise Conflict(f"{exc}. {conflicts[0]}") from exc
        raise
    if kept:
        print(f"Previous {path.name} kept at {kept}", file=sys.stderr)


def restore(path, written, original, conflicts):
    """Restore original bytes over written bytes at path, appending conflicts to a list."""
    try:
        kept = guarded_replace(path, written, original, "the advance")
        if kept:
            print(f"Previous {path.name} kept at {kept}", file=sys.stderr)
    except (Conflict, OSError) as exc:
        conflicts.append(str(exc))


def source_state(path):
    info = path.stat()
    return digest(path), info.st_ino, info.st_mtime_ns, info.st_ctime_ns


def run_builder(builder, temp, name, needs_scratch):
    """Build the bundle into temp/name and return its folder."""
    output = temp / name
    command = [sys.executable, "-B", str(builder), "--output-dir", str(output)]
    if needs_scratch:
        command.extend(["--scratch", str(temp / f"{name}-scratch")])
    subprocess.run(
        command,
        cwd=ROOT,
        check=True,
        stdout=sys.stderr,
        timeout=60,
        env={
            **os.environ,
            "PYTHONPATH": str(ROOT / "src"),
            "PYTHONPYCACHEPREFIX": str(temp / "cache"),
        },
    )
    if {p.name for p in output.iterdir()} != set(ARTIFACTS):
        raise ValueError("builder must deliver the five module report files")
    return output


def verify_repeat(builder, folder, history, needs_scratch, delivered, inputs):
    """Rebuild the current builder and require that it reproduces the delivery.

    Accept builder and bundle paths, validated revision history, a Boolean
    scratch flag, the five delivered files as bytes keyed by name, and the
    manifest's source map. Both results must pass check_results. JSON numbers
    compare by value, but a Boolean can only match the same Boolean.

    The expected source set and digests come from a fresh build, never from
    the delivered manifest, so deleting an entry cannot hide a change. After
    the build, the delivered files and every bound source are read again, so
    an edit made while the builder ran is refused instead of passed.
    """
    watched = {n: ROOT / n for n in inputs} | {"builder": builder}
    before = {n: source_state(p) for n, p in watched.items() if p.is_file()}
    with tempfile.TemporaryDirectory() as temp:
        output = run_builder(builder, Path(temp), "expected", needs_scratch)
        manifest = json.loads(
            (output / "manifest.json").read_bytes(), object_pairs_hook=unique_bindings
        )
        if not isinstance(manifest, dict):
            raise ValueError("builder wrote an invalid report manifest")
        expected = bound_sources(manifest)
        fresh = check_results((output / "results.json").read_bytes())
    missing = sorted(expected.keys() - inputs.keys())
    if missing:
        raise ValueError(
            "stale delivery: manifest omits " + ", ".join(missing)
            + "; advance the revision to rebuild it"
        )
    for name, value in sorted(expected.items()):
        if inputs[name] != value:
            raise ValueError(
                f"stale delivery: the fresh build read a different {name};"
                " advance the revision to rebuild it"
            )
    for name, path in watched.items():
        if (source_state(path) if path.is_file() else None) != before.get(name):
            raise Conflict(f"{path.relative_to(ROOT)} changed during the check")
    # Python container equality silently equates false with 0 and true with 1.
    pending = [(fresh, check_results(delivered["results.json"]))]
    while pending:
        left, right = pending.pop()
        if isinstance(left, dict) and isinstance(right, dict) and left.keys() == right.keys():
            pending.extend((left[key], right[key]) for key in left)
        elif isinstance(left, list) and isinstance(right, list) and len(left) == len(right):
            pending.extend(zip(left, right))
        elif isinstance(left, bool) != isinstance(right, bool) or left != right:
            raise ValueError(
                "stale delivery: a fresh calculation differs from results.json;"
                " advance the revision to rebuild it"
            )
    check_bundle(folder, history, builder)
    for name in ARTIFACTS:
        if (folder / name).read_bytes() != delivered[name]:
            raise Conflict(f"{name} changed during the check")


def rebuild(builder, source, updated, folder, expected, needs_scratch, delivered, inputs):
    # Builders hash their own source at its canonical path. Restore it and any
    # replaced artifacts if the build, validation or publication fails, but
    # only where this run's bytes are still on disk.
    conflicts = []
    try:
        with tempfile.TemporaryDirectory() as temp, ExitStack() as rollback:
            swap(builder, source, updated)
            rollback.callback(restore, builder, updated, source, conflicts)
            # A revised builder can add sources. In that case use its first
            # manifest for discovery and calculate again with all inputs pinned.
            for attempt in range(2):
                before = {
                    name: source_state(ROOT / name)
                    for name in inputs
                    if (ROOT / name).is_file()
                }
                output = run_builder(builder, Path(temp), f"bundle-{attempt}", needs_scratch)
                inputs = check_bundle(output, expected, builder)
                for name in before.keys() & inputs.keys():
                    if source_state(ROOT / name) != before[name]:
                        raise Conflict(f"{name} changed during the build")
                if inputs.keys() <= before.keys():
                    break
            else:
                raise Conflict("manifest sources changed during both builds")
            if builder.read_bytes() != updated:
                raise Conflict(f"{builder.relative_to(ROOT)} changed during the build")
            for name in ARTIFACTS:
                path = folder / name
                new = (output / name).read_bytes()
                swap(path, delivered[name], new)
                rollback.callback(restore, path, new, delivered[name], conflicts)
            check_bundle(folder, expected, builder)
            if builder.read_bytes() != updated or any(
                (folder / name).read_bytes() != (output / name).read_bytes()
                for name in ARTIFACTS
            ):
                raise Conflict("report or builder changed during publication")
            rollback.pop_all()
    except Exception as exc:
        if conflicts:
            raise Conflict(
                f"{exc}; " + "; ".join(conflicts) + "; resolve the edits and rerun"
            ) from exc
        raise


def advance(path, dry):
    slug, request = read_request(path)
    builder = ROOT / f"scripts/reports/build_{slug}_module_report.py"
    folder = ROOT / "docs/reports/modules" / slug
    if builder.resolve() != builder or folder.resolve() != folder:
        raise ValueError("refusing a redirected builder or report directory")
    source = builder.read_bytes()
    history, last, needs_scratch = builder_history(source)
    current = history[-1]
    repeat = all(current[k] == v for k, v in request.items())
    delivered = {name: (folder / name).read_bytes() for name in ARTIFACTS}
    inputs = check_bundle(folder, history, builder if repeat else None)
    if repeat:
        verify_repeat(builder, folder, history, needs_scratch, delivered, inputs)
        status, revision = "unchanged", current["revision"]
    else:
        if request["date"] < current["date"]:
            raise ValueError("date precedes the latest revision")
        if any(all(r[k] == v for k, v in request.items()) for r in history):
            raise ValueError("request already appears in earlier history")
        revision = successor(current["revision"])
        row = {"revision": revision, **request}
        updated = append_row(source, last, row)
        status = "planned" if dry else "advanced"
        if not dry:
            rebuild(
                builder,
                source,
                updated,
                folder,
                [*history, row],
                needs_scratch,
                delivered,
                inputs,
            )
    return {
        "slug": slug,
        "status": status,
        "revision": revision,
        "checked_revision": current["revision"] if dry else revision,
        "earlier_rows_preserved": len(history) - int(repeat),
        "consistent": True,
        "bundle": folder.relative_to(ROOT).as_posix(),
    }


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("revision", type=Path, help="approved revision.yaml")
    parser.add_argument(
        "--dry",
        action="store_true",
        help="check existing delivery and preview without writing",
    )
    args = parser.parse_args()
    try:
        print(json_text(advance(args.revision, args.dry)), end="")
    except (
        OSError,
        ValueError,
        SyntaxError,
        yaml.YAMLError,
        subprocess.SubprocessError,
    ) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    main()
