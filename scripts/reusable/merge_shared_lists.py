#!/usr/bin/env python3
"""Resolve known Git list conflicts in a trusted checkout and stage verified files.

Run during a merge. Git's index supplies base, ours and theirs. Unknown paths,
conflicting values and edits to the conflict itself stay open (exit 1).
No conflicts is a successful no-op. Uses the builders shipped with this script.
Run with the project dependencies for the riser register. Never commits.
"""

from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
import tempfile
from collections import Counter
from decimal import Decimal
from pathlib import Path

INVENTORY = "docs/audits/capability-report-inventory"
REGISTER = "docs/domains/risers/riser-input-database-register"
REPORT_TABLE = "| Report | Contents |\n|---|---|\n"


def require(condition, reason):
    if not condition:
        raise ValueError(reason)


def unique(pairs):
    result = {}
    for key, value in pairs:
        require(key not in result, f"duplicate key {key!r}")
        result[key] = value
    return result


def document(data):
    def number(token):
        value = float(token)
        require(
            Decimal(token).is_finite() and Decimal(str(value)) == Decimal(token),
            "non-finite or lossy JSON number",
        )
        return value

    doc = json.loads(data, object_pairs_hook=unique, parse_float=number, parse_constant=number)
    require(isinstance(doc, dict), "expected a JSON object")
    return doc


def canonical(row):
    return json.dumps(row, sort_keys=True, allow_nan=False)


def prove(sides, result):
    """Compare full rows including multiplicity, not just keys or totals."""
    output = Counter(result)
    for label, rows in zip(("ours", "theirs"), sides, strict=True):
        missing = Counter(rows) - output
        require(not missing, f"{missing.total()} {label} rows missing or changed")
    return f"verified ours={len(sides[0])} theirs={len(sides[1])} result={len(result)}"


def reports(data):
    text = data.decode()
    require(text.count(REPORT_TABLE) == 1, "expected one module report table")
    before, table = text.split(REPORT_TABLE)
    body, separator, after = table.partition("\n\n")
    rows = []
    for line in body.splitlines():
        match = re.fullmatch(r"\| \[.+?\]\((reports/modules/[^)]+)\) \| .+ \|", line)
        require(match, "invalid module report row")
        rows.append((match[1], line))
    require(rows, "empty module report table")
    return (before, separator + after), unique(rows)


def atlases(data):
    doc = document(data)
    rows = doc.pop("atlases")
    require(
        isinstance(rows, list) and doc.get("schema") == "historical-atlas-provenance-v1",
        "invalid atlas provenance schema",
    )
    for row in rows:
        require(
            isinstance(row, dict) and isinstance(row.get("manifest"), str) and row["manifest"].strip(),
            "missing manifest key",
        )
    return doc, unique((row["manifest"], row) for row in rows)


def split_layout(doc):
    """True for the header of the per-atlas layout: no rows, a records note."""
    return "records" in doc and doc.get("atlases") == []


def record_file(manifest):
    """historical_provenance.record_path, without importing the package."""
    return str(Path(manifest).with_name("provenance.json").as_posix())


def record_text(row, correction=None):
    """historical_provenance.record_text: the bytes of one per-atlas file."""
    doc = {"schema": "historical-atlas-provenance-v1", "record": row}
    if correction is not None:
        doc["citation_correction"] = correction
    return (json.dumps(doc, indent=2) + "\n").encode()


def split_atlases(root, inputs):
    """Move one side's row changes into atlas folders when the other side split the index.

    Main keeps rows in atlases/<workflow>/<atlas>/provenance.json and an empty
    header. A branch that still edits the single file changed some rows since
    the base; only those rows are written (or removed) in their folders. A
    folder record that neither the base nor the branch holds is refused.
    Returns the header bytes, a proof and the per-atlas writes.
    """
    docs = [document(data) for data in inputs]
    split = [split_layout(doc) for doc in docs[1:]]
    require(split.count(True) == 1, "expected one side in the per-atlas layout")
    old = docs[2] if split[0] else docs[1]
    header = inputs[1] if split[0] else inputs[2]
    base = docs[0]

    def meta(doc):
        return {k: v for k, v in doc.items() if k not in ("atlases", "citation_corrections")}

    require(canonical(meta(base)) == canonical(meta(old)), "changes outside the list")
    _, base_rows = atlases(json.dumps(base).encode())
    _, old_rows = atlases(json.dumps(old).encode())
    base_links = base.get("citation_corrections", {})
    old_links = old.get("citation_corrections", {})
    writes = {}
    for manifest in sorted(set(base_rows) | set(old_rows)):
        before, after = base_rows.get(manifest), old_rows.get(manifest)
        link_before, link_after = base_links.get(manifest), old_links.get(manifest)
        if canonical(before) == canonical(after) and link_before == link_after:
            continue
        path = record_file(manifest)
        target = root / path
        current = None
        if target.is_file():
            current = document(regular(root, path).read_bytes())
            require(set(current) <= {"schema", "record", "citation_correction"}
                    and isinstance(current.get("record"), dict), f"invalid record {path}")
        expected = None if before is None else record_text(before, link_before)
        now = None if current is None else record_text(current["record"], current.get("citation_correction"))
        wanted = None if after is None else record_text(after, link_after)
        require(now in (expected, wanted), f"competing values for {manifest!r}")
        writes[path] = wanted
    proof = f"moved {sum(v is not None for v in writes.values())} row(s), removed {sum(v is None for v in writes.values())}"
    return header, proof, writes


def apply_writes(root, writes):
    for path, data in sorted(writes.items()):
        target = root / path
        if data is None:
            if target.exists():
                git(root, "rm", "-q", "-f", "--", path)  # its bytes were checked above
            continue
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(data)
        git(root, "add", "--", path)


FAMILIES = "config/ci/module-families.json"


def families(root, inputs):
    """module-families.json rows are all derived from module-family-rules.json.

    Every side must pass the generator's own checks against this checkout; the
    result is the empty version-two record that --check requires on main.
    """
    from scripts.ci import generate_module_families as generator

    rules = generator.load_rules(root / "config/ci/module-family-rules.json")
    # During a merge git ls-files lists a conflicted path once per stage.
    derived = generator.build_map(sorted(set(generator.tracked_paths(root))), rules)
    records = []
    for label, data in zip(("base", "ours", "theirs"), inputs, strict=True):
        record = json.loads(data, object_pairs_hook=generator.unique_object)
        require(isinstance(record, dict) and record.get("schema_version") in (1, 2),
                f"{label}: expected a family map of schema version 1 or 2")
        records.append(record)
    # A row a side added or changed is its assertion; it must agree with the rules.
    # Rows for files the merge no longer tracks are dropped with the rest.
    for label, record in zip(("ours", "theirs"), records[1:], strict=True):
        for field in ("module_to_family", "test_file_to_family"):
            before = records[0].get(field) or {}
            for name, family in (record.get(field) or {}).items():
                if before.get(name) != family and name in derived[field]:
                    require(derived[field][name] == family,
                            f"{label}: {name} is {family!r}, the rules give {derived[field][name]!r}")
    data = generator.render(generator.EMPTY_RECORD).encode()
    return data, "derived rows dropped; empty record"


def union(parse, inputs):
    parts = [parse(data) for data in inputs]
    metadata, base = parts[0]
    merged = {}
    for other, rows in parts[1:]:
        require(canonical(metadata) == canonical(other), "changes outside the list")
        require(base.keys() <= rows.keys(), "base row deleted")
        for key, row in rows.items():
            if key in merged:
                require(canonical(row) == canonical(merged[key]), f"competing values for {key!r}")
            merged[key] = row

    if parse is reports:
        before, after = metadata
        body = "\n".join(merged[key] for key in sorted(merged))
        data = (before + REPORT_TABLE + body + (after or "\n")).encode()
    else:
        doc = {**metadata, "atlases": list(merged.values())}
        data = (json.dumps(doc, indent=2, ensure_ascii=False) + "\n").encode()

    saved, actual = parse(data)
    require(
        canonical(saved) == canonical(metadata) and actual.keys() == merged.keys(),
        "union readback mismatch",
    )
    sides = [[canonical(v) for v in rows.values()] for _, rows in parts[1:]]
    return data, prove(sides, [canonical(v) for v in actual.values()])


def inventory(root, inputs):
    from scripts.reporting import capability_report_inventory as builder

    docs = [document(data) for data in inputs[1:]]
    observations = docs[0]["observations"]
    require(canonical(observations) == canonical(docs[1]["observations"]), "reviewed observations differ")
    built = builder.committed_view(builder.build_inventory(root, observations))
    data = (json.dumps(built, indent=2, sort_keys=True, ensure_ascii=False) + "\n").encode()
    actual = document(data)
    require(
        canonical(actual["observations"]) == canonical(observations),
        "builder changed reviewed observations",
    )
    for doc in docs:
        # Only transient discovery fields and the coverage count may disappear.
        require(doc["schema_version"] in (1, 2), "unexpected inventory schema")
        require(
            canonical(builder.committed_view(doc)) == canonical(actual),
            "inventory contains changes beyond discovery metadata",
        )
    sides = [[canonical(row) for row in doc["reports"]] for doc in docs]
    return data, prove(sides, [canonical(row) for row in actual["reports"]])


def inventory_html(root, inputs, source):
    from scripts.reporting import capability_report_inventory as builder

    def rows(data):
        sections = re.findall(rb'<section id="[^"]+">.*?</section>', data, re.S)
        require(sections and len(sections) == data.count(b"<section"), "invalid inventory sections")
        history = re.findall(rb"<tr><td>.*?</tr>", data, re.S)
        # Schema 1 rendered a discovery-only coverage count alongside reviewed gaps.
        gaps = [
            line
            for line in data.splitlines()
            if line.startswith(b"<li>Priority ")
            and not re.match(
                rb"<li>Priority \d+; coverage; coverage: Review \d+ additional tracked HTML pages ", line
            )
        ]
        require(history and len(history) == data.count(b"<tr><td>"), "invalid revision history")
        return sections + history + gaps

    doc = document(source)
    built = builder.committed_view(builder.build_inventory(root, doc["observations"]))
    require(canonical(built) == canonical(doc), "inventory JSON needs regeneration first")
    data = builder.render_html(built).encode()
    return data, prove([rows(item) for item in inputs[1:]], rows(data))


def register(root, inputs, name):
    from scripts.riser_capability import build_database_register as builder

    def rows(data):
        if name.endswith(".md"):
            lines = [line for line in data.splitlines() if line.startswith(b"|")]
            require(lines and b"| Category | Path |" in data, "missing register table")
            return lines
        doc = document(data)
        require(
            set(doc) == {"rows", "not_yet_counted"}
            and doc["not_yet_counted"] == []
            and isinstance(doc["rows"], list),
            "unexpected uncounted inputs or invalid register",
        )
        return [canonical(row) for row in doc["rows"]]

    data = builder.render(builder.build_register(root))[name]
    return data, prove([rows(item) for item in inputs[1:]], rows(data))


# Exact paths only. Order-sensitive patterns, executable code, curated
# classifications and gate exceptions always need a reviewer.
RULES = {
    "docs/README.md": ("union by report link", reports),
    # Union in the single-file layout; against the per-atlas layout, rows move to folders.
    "atlases/historical-provenance.json": ("union by manifest", atlases),
    FAMILIES: ("keep the empty derived record", families),
    INVENTORY + ".json": ("regenerate capability_report_inventory.py", inventory),
    INVENTORY + ".html": ("regenerate capability_report_inventory.py", inventory_html),
    REGISTER + ".json": ("regenerate build_database_register.py", register),
    REGISTER + ".md": ("regenerate build_database_register.py", register),
    "tests/contracts/test_mcp_ported_functions.py": ("review contract tests", None),
    "tests/contracts/mcp_ported_functions.yaml": ("review ported functions", None),
    ".gitignore": ("pattern order matters", None),
    "scripts/generated_html_ownership.py": ("review ownership", None),
    "scripts/riser_capability/build_database_register.py": ("review builder", None),
    "tests/riser_capability/test_database_register.py": ("review assertions", None),
    "CHANGELOG.md": ("review release sections and fragments", None),
    ".legal-uninspectable-baseline.txt": ("review content digests", None),
    "tests/OWNERS.toml": ("review test routing", None),
    ".claude/quality-gates.yaml": ("review gates", None),
    "docs/registry/implementation-map.yaml": ("review curated classifications", None),
}


def git(root, *args, data=None):
    proc = subprocess.run(["git", *args], cwd=root, input=data, capture_output=True)
    require(proc.returncode == 0, f"git {args[0]} failed: {proc.stderr.decode(errors='replace').strip()}")
    return proc.stdout


def conflicts(root):
    paths = {}
    for record in git(root, "ls-files", "-u", "-z").split(b"\0"):
        if record:
            info, path = record.split(b"\t", 1)
            mode, oid, stage = info.decode().split()
            paths.setdefault(path.decode(errors="surrogateescape"), {})[stage] = (mode, oid)
    return paths


def regular(root, name):
    path = root / name
    require(
        path.resolve() == path and path.is_file() and path.stat().st_nlink == 1,
        "missing file, link or unsafe path",
    )
    return path


MARKER = re.compile(rb"^(<{7}|>{7}|\|{7}|={7})(?: .*)?$", re.M)


def read_conflict(root, name, stages):
    require(set(stages) == {"1", "2", "3"}, "need base, ours and theirs")
    require(all(mode == "100644" for mode, _ in stages.values()), "unsupported file mode")
    inputs = [git(root, "cat-file", "blob", stages[i][1]) for i in "123"]
    for data in inputs:
        require(b"\0" not in data and not MARKER.search(data), "binary data or nested conflict")
        data.decode("utf-8")

    # Reconstruct Git's conflict, ignoring only labels such as branch names.
    current = regular(root, name).read_bytes()
    with tempfile.TemporaryDirectory() as directory:
        files = [Path(directory) / label for label in ("base", "ours", "theirs")]
        for path, data in zip(files, inputs, strict=True):
            path.write_bytes(data)
        base, ours, theirs = files
        merge = subprocess.run(
            ["git", "merge-file", "-p", ours, base, theirs], cwd=root, capture_output=True
        )
    require(
        0 < merge.returncode <= 127 and MARKER.sub(rb"\1", merge.stdout) == MARKER.sub(rb"\1", current),
        "edited or unsupported conflict text",
    )
    return inputs, current


def stage(root, name, stages, original, data):
    require(conflicts(root).get(name) == stages, "index changed during resolution")
    path = regular(root, name)
    require(path.read_bytes() == original, "file changed during resolution")
    oid = git(root, "hash-object", "-w", "--stdin", data=data).decode().strip()
    with tempfile.TemporaryDirectory(dir=path.parent) as directory:
        temp = Path(directory) / path.name
        temp.write_bytes(data)
        temp.chmod(path.stat().st_mode)
        temp.replace(path)
        try:
            git(root, "update-index", "--cacheinfo", f"100644,{oid},{name}")
        except (OSError, ValueError):
            path.write_bytes(original)
            raise


def resolve(root, dry):
    pending = conflicts(root)
    if not pending:
        print("No unmerged paths.")
        return 0
    failed = False
    results = {}
    # The HTML builder reads the verified JSON, including in dry mode.
    for name in sorted(pending, key=lambda path: (path == INVENTORY + ".html", path)):
        action, handler = RULES.get(name, ("no rule", None))
        try:
            require(handler is not None, action)
            inputs, original = read_conflict(root, name, pending[name])
            writes = {}
            if handler is atlases and any(split_layout(document(data)) for data in inputs[1:]):
                data, proof, writes = split_atlases(root, inputs)
                action = "move rows into atlas folders"
            elif handler is families:
                data, proof = families(root, inputs)
            elif handler in (reports, atlases):
                data, proof = union(handler, inputs)
            elif handler is register:
                require(
                    "scripts/riser_capability/build_database_register.py" not in pending,
                    "resolve the register builder first",
                )
                data, proof = register(root, inputs, name)
            else:
                require(
                    "scripts/reporting/capability_report_inventory.py" not in pending,
                    "resolve the inventory builder first",
                )
                if handler is inventory:
                    data, proof = inventory(root, inputs)
                else:
                    source = INVENTORY + ".json"
                    if source in pending:
                        require(source in results, "inventory JSON unresolved")
                        content = results[source]
                    else:
                        content = regular(root, source).read_bytes()
                    data, proof = inventory_html(root, inputs, content)
            require(data and not MARKER.search(data), "empty output or conflict markers")
            if not dry:
                stage(root, name, pending[name], original, data)
                apply_writes(root, writes)
            results[name] = data
            print(f"{'would stage' if dry else 'staged'} {name}: {action}, {proof}")
        except Exception as exc:  # A builder failure must leave this path open and report the rest.
            print(f"untouched {name!r}: {exc}", file=sys.stderr)
            failed = True
    return int(failed)


def main():
    parser = argparse.ArgumentParser(
        description=__doc__,
        epilog="Example during a merge: python scripts/reusable/merge_shared_lists.py --repo . --dry",
    )
    parser.add_argument("--repo", type=Path, default=Path.cwd(), help="checkout root (default: cwd)")
    parser.add_argument("--dry", action="store_true", help="verify without writing or staging results")
    args = parser.parse_args()
    sys.dont_write_bytecode = True
    sys.path.insert(0, str(Path(__file__).resolve().parents[2]))
    try:
        root = args.repo.resolve()
        require(root.is_dir(), "missing repository directory")
        require(git(root, "rev-parse", "--show-prefix") == b"\n", "--repo must be the checkout root")
        return resolve(root, args.dry)
    except (OSError, ValueError) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    sys.exit(main())
