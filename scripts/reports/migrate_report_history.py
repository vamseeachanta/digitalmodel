# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Move a kit module report to read-time building, and carry open PRs across.

``convert SLUG`` (once per report, on a branch from main):
  writes one docs/reports/modules/<slug>/history/<label>.json per revision row
  of the builder's SPEC (the last row also records the reviewed source
  revision), replaces the builder's ``reviewed_revision=`` and ``changes=``
  arguments with ``**kit.history("<slug>")``, adds the folder .gitignore and
  removes the committed index.html, results.json, changes.json and
  manifest.json. README.md is rebuilt.

``resolve`` (inside an open PR while ``git merge origin/main`` stops on
conflicts): for every report main builds at read time,
  * a built file the PR changed but main removed is removed;
  * a conflicted builder is merged again with its ``reviewed_revision=`` and
    ``changes=`` arguments taken out of all three sides. The PR's new rows are
    written as history/<date>-pr-<n>.json files without a label, so the build
    gives them the next letters after main's rows, and the PR's reviewed
    revision goes into its last new row, unless main moved it too. A builder that still conflicts keeps
    Git's markers and is listed;
  * README.md is rebuilt from the merged builder when that builder is clean;
  * a kit report that still commits its files and conflicts only in them is
    rebuilt from the merged builder and sources.
  It prints what it resolved and exits 1 when conflicts remain.
"""
import argparse
import ast
import json
from pathlib import Path
import re
import subprocess
import sys
import tempfile

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

ROOT = kit.ROOT
MODULES = "docs/reports/modules"
CONFIG_BUILDER = "scripts/reusable/report_from_config.py"
CONFIG_REPORTS = "examples/reporting/modules"


def git(*args, check=True, data=None):
    result = subprocess.run(["git", "-C", str(ROOT), *args], capture_output=True, input=data)
    if check and result.returncode:
        raise RuntimeError(f"git {' '.join(args)}: {result.stderr.decode().strip()}")
    return result


def spec_call(text):
    """The ``kit.ReportSpec(...)`` call node of a builder's source."""
    for node in ast.walk(ast.parse(text)):
        if (isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute)
                and node.func.attr == "ReportSpec"):
            return node
    raise ValueError("no kit.ReportSpec call")


def _offsets(text):
    starts, total = [], 0
    for line in text.splitlines(keepends=True):
        starts.append(total)
        total += len(line.encode("utf-8"))
    return starts


def _span(text, node):
    """Character span of an AST node (AST offsets are UTF-8 bytes)."""
    raw = text.encode("utf-8")
    starts = _offsets(text)
    begin = starts[node.lineno - 1] + node.col_offset
    end = starts[node.end_lineno - 1] + node.end_col_offset
    return len(raw[:begin].decode("utf-8")), len(raw[:end].decode("utf-8"))


def spec_history(text):
    """(changes, reviewed_revision) literals of a builder, or None for each absent one."""
    values = {"changes": None, "reviewed_revision": None}
    for keyword in spec_call(text).keywords:
        if keyword.arg in values:
            values[keyword.arg] = ast.literal_eval(keyword.value)
    return values["changes"], values["reviewed_revision"]


def strip_history(text, slug):
    """Replace ``changes=`` by ``**kit.history(slug)`` and drop ``reviewed_revision=``."""
    call = spec_call(text)
    edits = []
    for keyword in call.keywords:
        if keyword.arg not in {"changes", "reviewed_revision"}:
            continue
        begin, end = _span(text, keyword)
        # take the keyword's line indentation and trailing ",\n" with it
        line_begin = text.rfind("\n", 0, begin) + 1
        tail = re.match(r",?[ \t]*\n?", text[end:])
        end += tail.end()
        replacement = ""
        if keyword.arg == "changes":
            replacement = f'{text[line_begin:begin]}**kit.history("{slug}"),\n'
        edits.append((line_begin, end, replacement))
    if not edits:
        return text
    for begin, end, replacement in sorted(edits, reverse=True):
        text = text[:begin] + replacement + text[end:]
    return text


def write_row(folder, name, row):
    folder.mkdir(parents=True, exist_ok=True)
    (folder / name).write_text(kit.json_text(row), encoding="utf-8", newline="\n")


def convert(slug):
    builder = ROOT / f"scripts/reports/build_{slug}_module_report.py"
    text = builder.read_text(encoding="utf-8")
    changes, reviewed = spec_history(text)
    if changes is None or reviewed is None:
        raise ValueError(f"{builder.name} has no literal changes= and reviewed_revision=")
    report = kit.report_dir(slug)
    history = report / kit.HISTORY
    for index, row in enumerate(changes):
        row = dict(row)
        if index == len(changes) - 1:
            row["reviewed_source_revision"] = reviewed
        write_row(history, f"{row['revision']}.json", row)
    builder.write_text(strip_history(text, slug), encoding="utf-8", newline="\n")
    (report / ".gitignore").write_text("".join(f"/{name}\n" for name in kit.GENERATED),
                                       encoding="utf-8", newline="\n")
    for name in kit.GENERATED:
        git("rm", "-q", "--cached", "--ignore-unmatch", f"{MODULES}/{slug}/{name}")
        (report / name).unlink(missing_ok=True)
    rebuild_readme(slug)
    git("add", f"{MODULES}/{slug}", builder.relative_to(ROOT).as_posix())


def rebuild_readme(slug):
    """Write README.md from the builder, in a subprocess so a fresh import reads the new text."""
    out = Path(tempfile.mkdtemp(prefix=f"readme-{slug}-"))
    subprocess.run([sys.executable, str(ROOT / "scripts/reports/build_module_reports.py"),
                    "--slug", slug, "--output-root", str(out), "--scratch", str(out / "scratch")],
                   check=True, capture_output=True, env={**__import__("os").environ, "PYTHONPATH": str(ROOT / "src")})
    (kit.report_dir(slug) / "README.md").write_bytes((out / slug / "README.md").read_bytes())


def stage(path, number):
    result = git("show", f":{number}:{path}", check=False)
    return result.stdout.decode("utf-8") if result.returncode == 0 else None


def unmerged():
    listed = git("diff", "--name-only", "--diff-filter=U", "-z").stdout.decode().split("\0")
    return [p for p in listed if p]


def merge_text(base, ours, theirs):
    with tempfile.TemporaryDirectory() as tmp:
        paths = []
        for name, content in (("ours", ours), ("base", base), ("theirs", theirs)):
            path = Path(tmp) / name
            path.write_text(content, encoding="utf-8", newline="\n")
            paths.append(str(path))
        result = subprocess.run(["git", "merge-file", "-p", "-L", "PR", "-L", "base", "-L", "main", *paths],
                                capture_output=True)
        return result.returncode == 0, result.stdout.decode("utf-8")


def pr_number():
    branch = git("rev-parse", "--abbrev-ref", "HEAD").stdout.decode().strip()
    found = re.search(r"(\d+)$", branch)
    return found.group(1) if found else branch.replace("/", "-")


def resolve_builder(path, slug, tag):
    """Merge one conflicted builder with its history arguments taken out."""
    base, ours, theirs = stage(path, 1), stage(path, 2), stage(path, 3)
    if ours is None or theirs is None:
        return False, "builder added or removed on one side"
    sides = [side for side in (ours, theirs) if "kit.history(" in side]
    if len(sides) != 1:
        return False, "cannot tell the main side (kit.history) from the PR side"
    main_side = sides[0]
    pr_side = theirs if main_side is ours else ours
    base_changes, base_reviewed = spec_history(base) if base else ([], None)
    pr_changes, pr_reviewed = spec_history(pr_side)
    if pr_changes is None:
        return False, "the PR builder has no literal changes="
    base_rows = {row["revision"]: row for row in base_changes or []}
    new_rows = [row for row in pr_changes if row.get("revision") not in base_rows]
    history = kit.report_dir(slug) / kit.HISTORY
    edits = {}
    for row in pr_changes:
        before = base_rows.get(row.get("revision"))
        if before is None or before == row:
            continue
        # The PR rewords a row that exists on main: edit that row's file, unless main edited it too.
        row_file = history / f"{row['revision']}.json"
        main_row = json.loads(row_file.read_text(encoding="utf-8")) if row_file.is_file() else None
        if main_row is None or {k: main_row.get(k) for k in ("revision", "date", "change")} != before:
            return False, f"revision {row['revision']} changed on both sides: a person merges the wording"
        edits[row_file.name] = {**main_row, "date": row["date"], "change": row["change"]}
    if pr_reviewed != base_reviewed and not new_rows:
        return False, "the PR moves the reviewed revision without a revision row"
    main_reviewed = kit.history(slug)["reviewed_revision"]
    if pr_reviewed != base_reviewed and main_reviewed not in {base_reviewed, pr_reviewed}:
        return False, (f"main moved the reviewed revision to {main_reviewed[:8]} and the PR "
                       f"to {str(pr_reviewed)[:8]}: a person picks one")
    ok, merged = merge_text(strip_history(base or "", slug), strip_history(pr_side, slug), main_side)
    if not ok:
        return False, "builder text still conflicts outside the history arguments"
    for name, row in edits.items():
        write_row(history, name, row)
    for index, row in enumerate(new_rows, start=1):
        row = {"date": row["date"], "change": row["change"]}
        if index == len(new_rows) and pr_reviewed != base_reviewed:
            row["reviewed_source_revision"] = pr_reviewed
        write_row(history, f"{row['date']}-pr-{tag}-{index}.json", row)
    (ROOT / path).write_text(merged, encoding="utf-8", newline="\n")
    git("add", path, f"{MODULES}/{slug}/{kit.HISTORY}")
    return True, f"{len(new_rows)} history row(s) added, {len(edits)} reworded"


def rebuild_committed(slug):
    """Rebuild a kit report that still commits its files, when its inputs merged cleanly.

    Its built files conflict only because both sides rebuilt them (digests,
    pages); a build from the merged sources is the resolution. Refused when the
    builder or a bound source is still unmerged, or the builder is not a kit one.
    """
    left = set(unmerged())
    sources, generators = set(), set()
    for number in (2, 3):
        text = stage(f"{MODULES}/{slug}/manifest.json", number)
        if text:
            try:
                manifest = json.loads(text)
            except json.JSONDecodeError:
                return False, "manifest.json is not JSON on one side"
            sources |= set(manifest.get("sources", {}))
            generators.add(manifest.get("generator"))
    config = f"{CONFIG_REPORTS}/{slug}.yaml"
    if generators == {CONFIG_BUILDER} and (ROOT / config).is_file():
        inputs = {CONFIG_BUILDER, config}
        command = [str(ROOT / CONFIG_BUILDER), str(ROOT / config), "--output-dir", str(kit.report_dir(slug))]
    else:
        builder = f"scripts/reports/build_{slug}_module_report.py"
        path = ROOT / builder
        if not path.is_file() or "module_report_kit" not in path.read_text(encoding="utf-8"):
            return False, "not a kit report"
        inputs = {builder}
        command = [str(path), "--scratch", None, "--output-dir", str(kit.report_dir(slug))]
    blocked = sorted(left & (sources | inputs | {"scripts/reports/module_report_kit.py"}))
    if blocked:
        return False, f"inputs still conflict: {', '.join(blocked)}"
    for path in sorted(p for p in left if p.startswith(f"{MODULES}/{slug}/")):
        # A builder may read its destination first: give it one side's bytes, not markers.
        if git("checkout", "--ours", "--", path, check=False).returncode:
            git("checkout", "--theirs", "--", path, check=False)
    with tempfile.TemporaryDirectory() as scratch:
        command = [scratch if part is None else part for part in command]
        built = subprocess.run([sys.executable, *command], capture_output=True,
                               env={**__import__("os").environ, "PYTHONPATH": str(ROOT / "src")})
    if built.returncode:
        return False, "rebuild failed: " + built.stderr.decode(errors="replace").strip()[-200:]
    git("add", "--", f"{MODULES}/{slug}")
    return True, "rebuilt from the merged builder and sources"


def resolve():
    tag = pr_number()
    read_time = set()
    for path in git("ls-files", "-z", f"{MODULES}/*/{kit.HISTORY}/*.json").stdout.decode().split("\0"):
        if path:
            read_time.add(path.split("/")[3])
    remaining, done = [], []
    conflicted = unmerged()
    builders = {f"scripts/reports/build_{slug}_module_report.py": slug for slug in read_time}
    for path in conflicted:
        if path in builders:
            ok, note = resolve_builder(path, builders[path], tag)
            (done if ok else remaining).append(f"{path}: {note}")
    for path in conflicted:
        parts = path.split("/")
        if path.startswith(MODULES + "/") and len(parts) == 5 and parts[3] in read_time:
            if parts[4] in kit.GENERATED:
                git("rm", "-q", "--cached", "--ignore-unmatch", path)
                (ROOT / path).unlink(missing_ok=True)
                done.append(f"{path}: built at read time, removed")
            elif parts[4] == "README.md":
                builder = f"scripts/reports/build_{parts[3]}_module_report.py"
                if builder in unmerged():
                    remaining.append(f"{path}: its builder still conflicts")
                    continue
                rebuild_readme(parts[3])
                git("add", path)
                done.append(f"{path}: rebuilt from the merged builder")
    for slug in sorted({p.split("/")[3] for p in unmerged()
                        if p.startswith(MODULES + "/") and len(p.split("/")) == 5} - read_time):
        ok, note = rebuild_committed(slug)
        (done if ok else remaining).append(f"{MODULES}/{slug}: {note}")
    for line in done:
        print("resolved", line)
    left = [p for p in unmerged()]
    for line in remaining:
        print("open", line)
    return 1 if left else 0


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    commands = parser.add_subparsers(dest="command", required=True)
    convert_parser = commands.add_parser("convert")
    convert_parser.add_argument("slug", nargs="+")
    commands.add_parser("resolve")
    args = parser.parse_args(argv)
    if args.command == "convert":
        for slug in args.slug:
            convert(slug)
            print("converted", slug)
        return 0
    return resolve()


if __name__ == "__main__":
    sys.exit(main())
