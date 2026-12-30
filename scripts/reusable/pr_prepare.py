#!/usr/bin/env python3
"""Prepare a committed PR locally. Run in the repository's Python test environment.

Run only on trusted branches. Builders and historical replays use a disposable
checkout. A clean branch with no pending builds can run the gates in place.
The real index, refs and history stay intact.
Rebuild registered pages (including prerequisites), pinned register and module
reports before selecting tests on the resulting diff. Curated evidence, maps
and reviewed revisions remain for their owners. Review and commit the outputs
and any justified trailer yourself, then run again on the final commit.
"""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path
import re
import subprocess
import sys
from tempfile import TemporaryDirectory

ROOT = Path(__file__).resolve().parents[2]
FAST = "scripts/ci/fast_gate.py"
EXAMPLE = "python scripts/reusable/pr_prepare.py --base 4ebf5fdf6^ --head 4ebf5fdf6 --dry"


def run(root, *args, check=True):
    result = subprocess.run(args, cwd=root, capture_output=True, text=True, encoding="utf-8")
    if check and result.returncode:
        raise ValueError(f"{' '.join(map(str, args[:3]))} failed\n{result.stderr or result.stdout}")
    return result


def git(root, *args):
    return run(root, "git", *args).stdout.rstrip("\n")


def resolve(ref):
    if not ref or ref.startswith("-") or not ref.isprintable():
        raise ValueError("expected a local commit or ref")
    return git(ROOT, "rev-parse", "--verify", "--end-of-options", f"{ref}^{{commit}}")


def checkout(root, head):
    """Share objects read-only, with a separate index and no remote to fetch."""
    git(root, "init", "-q")
    objects = git(ROOT, "rev-parse", "--path-format=absolute", "--git-path", "objects")
    (root / ".git/objects/info/alternates").write_text(objects + "\n", encoding="utf-8")
    git(root, "-c", "checkout.workers=4", "checkout", "-q", "--detach", head)
    if any(row.startswith("120000 ") for row in git(root, "ls-files", "--stage").splitlines()):
        raise ValueError("refusing symlinks in the build checkout")
    main = run(ROOT, "git", "rev-parse", "--verify", "--quiet", "origin/main", check=False)
    if main.returncode == 0:
        git(root, "update-ref", "refs/remotes/origin/main", main.stdout.strip())


def fragment(root, changed, name, entry):
    from scripts import changelog_fragments as fragments

    candidates = fragments.fragment_paths(root / "changelog.d")
    existing = sorted(set(changed).intersection(p.relative_to(root).as_posix() for p in candidates))
    if name is None and entry is None and existing:
        for path in existing:
            fragments.read_fragment(root / path)
        return existing
    if not name or not fragments.NAME.fullmatch(name + ".md") or name.lower() == "readme":
        raise ValueError("supply --fragment <issue-short-name or branch slug> and --entry")
    if not entry or not entry.strip() or not entry.isprintable() or entry.strip().startswith(("#", "- ")):
        raise ValueError("--entry requires one plain line without a list marker or heading")
    path = f"changelog.d/{name}.md"
    target = root / path
    content = f"- {entry.strip()}\n".encode()
    if existing and existing != [path]:
        raise ValueError("branch already has a different changelog fragment")
    if target.exists():
        if path not in existing or target.read_bytes() != content:
            raise ValueError(f"refusing to replace {path}")
    else:
        target.write_bytes(content)
    fragments.read_fragment(target)
    return [path]


def report_builders(root, changed):
    """Find affected reports by their declared source paths, including test inputs."""
    for manifest in sorted(root.glob("docs/reports/modules/*/manifest.json")):
        data = json.loads(manifest.read_bytes())
        folder = manifest.parent.relative_to(root).as_posix()
        sources = set(data.get("sources", data.get("sources_at_build", {})))
        inputs = sources | {data.get("generator"), data.get("kit")}
        if not inputs.intersection(changed) and not any(p.startswith(folder + "/") for p in changed):
            continue
        builders = {p for p in inputs if p and (
            re.fullmatch(r"scripts/reports/build_\w+_module_report\.py", p)
            or p == folder + "/build_report.py")}
        if len(builders) != 1:
            raise ValueError(f"{folder} needs one unambiguous report builder")
        yield manifest, builders.pop()


def reports(root, changed, scratch, allowed):
    for manifest, builder in report_builders(root, changed):
        folder = manifest.parent.relative_to(root).as_posix()
        dest = scratch / manifest.parent.name
        command = [sys.executable, builder, "--output-dir", dest]
        if "--scratch" in (root / builder).read_text(encoding="utf-8"):
            command.extend(["--scratch", scratch / (dest.name + "-work")])
        run(root, *command)
        built = json.loads((dest / manifest.name).read_bytes())
        files = built.get("artifacts", built.get("files"))
        if not files or any(Path(n).name != n or n in (".", "..") for n in files):
            raise ValueError(f"invalid report artifacts for {folder}")
        for name in sorted([*files, manifest.name]):
            output = manifest.parent / name
            if not output.is_file() or (dest / name).is_symlink():
                raise ValueError(f"review unexpected report output {folder}/{name}")
            allowed.add(f"{folder}/{name}")
            output.write_bytes((dest / name).read_bytes())
        yield builder


def build_plan(root, changed):
    from scripts.ci import fast_gate as gate

    allowed = set()
    register = None
    pins = gate.pinned_nodes(changed, root)
    if gate.REGISTER_RECORD in changed or set(gate.REGISTER_NODES).intersection(pins["nodes"]):
        register = gate.REGISTER_BUILDER
        allowed.update([gate.REGISTER_RECORD, gate.REGISTER_RECORD.removesuffix(".json") + ".md"])
    selected = gate.recorded_runs(sorted(changed | allowed), root)["pages"]
    return register, allowed, selected


def rebuild(root, changed, scratch):
    from scripts import check_generated_html as pages

    register, allowed, selected = build_plan(root, changed)
    builders = []
    if register:
        run(root, sys.executable, register)
        builders.append(register)
    if selected:
        entries = pages.select_generators(selected)
        errors = pages.regenerate(root, entries)
        if errors:
            raise ValueError("\n".join(errors))
        for item in entries:
            builders.extend([*item.prerequisites, item.script])
        allowed.update(p.relative_to(root).as_posix() for p in pages.all_registered_outputs(root, entries))
    builders.extend(reports(root, changed | allowed, scratch, allowed))
    return builders, allowed


def snapshot(root, head, fragments):
    """Give commit-based gates the exact prepared bytes, only in the disposable repo."""
    git(root, "add", "-u")
    git(root, "add", "--", *fragments)
    tree = git(root, "write-tree")
    if tree == git(root, "rev-parse", "HEAD^{tree}"):
        return head
    return git(root, "-c", "user.name=pr_prepare", "-c", "user.email=pr_prepare@invalid",
               "commit-tree", tree, "-p", head, "-m", "Local preparation preview")


def publish(root, paths, fragments, dry):
    """Validate every destination before replacing anything. Allow identical reruns."""
    pending = []
    for path in paths:
        target = ROOT / path
        if target.resolve() != target or (root / path).resolve() != root / path:
            raise ValueError(f"unsafe output path {path}")
        content = (root / path).read_bytes()
        if target.is_file() and target.read_bytes() == content:
            continue
        if path in fragments:
            if target.exists():
                raise ValueError(f"refusing to replace {path}")
        elif not target.is_file() or run(ROOT, "git", "diff", "--quiet", "HEAD", "--", path,
                                         check=False).returncode:
            raise ValueError(f"refusing to replace local changes in {path}")
        pending.append((target, content))
    if not dry:
        for target, content in pending:
            target.write_bytes(content)


def in_place(args, changed):
    """Avoid materializing a second copy of a finished, current checkout."""
    if args.head != "HEAD" or args.fragment is not None or args.entry is not None:
        return False
    if git(ROOT, "status", "--porcelain"):
        return False
    sys.path.insert(0, str(ROOT))
    register, _, pages = build_plan(ROOT, changed)
    return not register and not pages and not any(report_builders(ROOT, changed))


def prepare(args, work):
    head = resolve(args.head)
    base = git(ROOT, "merge-base", resolve(args.base), head)
    changed = set(filter(None, git(ROOT, "diff", "--no-renames", "--name-only", "-z",
                                   base, head, "--").split("\0")))
    if not changed:
        raise ValueError("empty branch diff against the merge base")
    if any(not p.isprintable() or p.startswith("-") for p in changed):
        raise ValueError("unsafe changed path")
    root = ROOT if in_place(args, changed) else work / "repo"
    if root != ROOT:
        root.mkdir()
        checkout(root, head)
        sys.path.insert(0, str(root))
    os.environ["PYTHONPATH"] = os.pathsep.join([str(root / "src"), str(root)])
    fragments = fragment(root, changed, args.fragment, args.entry)
    builders, outputs, preview = [], [], head
    if root != ROOT:
        builders, allowed = rebuild(root, changed, work / "build")
        preview = snapshot(root, head, fragments)
        outputs = git(root, "diff", "--name-only", "-z", head, preview).split("\0")[:-1]
        for path in outputs:
            if path not in allowed.union(fragments) or path.startswith(("tests/", "src/", "scripts/")):
                raise ValueError(f"builder changed a protected or undeclared path: {path}")
    selection = work / "selection.json"
    run(root, sys.executable, FAST, "select", "--pr", "--base", base, "--head", preview,
        "--out", selection)
    plan = json.loads(selection.read_bytes())
    print("## Summary\n\n<!-- Describe the decision and evidence. -->\n")
    print(f"Compared `{base[:12]}` to `{head[:12]}` plus prepared outputs "
          f"({len(plan['changed'])} changed paths).")
    print("- Changelog " + ", ".join(f"`{p}`" for p in fragments))
    print("- Builders in order " + (", ".join(f"`{b}`" for b in builders) or "none selected"))
    print("- Prepared files " + (", ".join(f"`{p}`" for p in outputs) or "already current"))
    print(f"\n## Checks\n\n<details><summary>{len(plan['selected'])} selected test files or nodes</summary>\n")
    for test in sorted(plan["selected"]):
        print(f"- `{test}`")
    print("\n</details>\n")
    numeric = run(root, sys.executable, "scripts/legal/check_numeric_text.py", base, preview, check=False)
    if numeric.returncode not in (0, 1):
        raise ValueError(f"numeric scan failed: {numeric.stderr or numeric.stdout}")
    results = git(root, "diff", "--name-status", "--no-renames", base, preview, "--", ":(glob)**/results.json")
    print("### Result files\n\n" + (f"```text\n{results}\n```" if results else "No results.json diff.") + "\n")
    print("### Numeric evidence\n\n```text\n" + numeric.stdout.strip() + "\n```")
    from scripts.ci.pr_legal_scans import DECLARATION

    declared = bool(DECLARATION.search(git(root, "log", "-1", "--format=%B", head)))
    if numeric.returncode:
        print("Last commit declaration " + ("present" if declared else "missing"))
        print("Review the differences. Complete this trailer on the final commit if intended.\n\n"
              "```text\nNumbers-changed:\n```")
    legal = run(root, sys.executable, "scripts/ci/pr_legal_scans.py", "--base", base,
                "--head", preview, check=False)
    legal_ok = legal.returncode == 0 and (not numeric.returncode or declared)
    print("- Legal gate and final commit declaration " + ("passed" if legal_ok else "FAILED"))
    if legal.returncode:
        print(legal.stderr or legal.stdout, file=sys.stderr)
    if plan["unrouted"]:
        raise ValueError("unrouted paths: " + ", ".join(plan["unrouted"]))
    if args.head == "HEAD":
        dirty = set(git(ROOT, "diff", "--name-only", "-z", "HEAD").split("\0")[:-1])
        if dirty.difference(outputs) or resolve("HEAD") != head:
            raise ValueError("commit local changes before preparing the branch")
        publish(root, outputs, fragments, dry=True)
    if args.dry:
        print("- Fast gate pending (dry run)")
        return int(not legal_ok)
    result = work / "result.json"
    gate = run(root, sys.executable, FAST, "run", "--enforce", "--workers", "logical",
               "--selection", selection, "--junit", work / "junit.xml", "--out", result, check=False)
    if gate.returncode:
        print(gate.stdout, gate.stderr, file=sys.stderr)
    if root == ROOT and (git(ROOT, "status", "--porcelain") or resolve("HEAD") != head):
        raise ValueError("checkout changed during fast gate")
    outcome = json.loads(result.read_bytes())
    print(f"- Fast gate {outcome['verdict']}, JUnit " + json.dumps(outcome["junit"], sort_keys=True))
    if outcome["selected_count"] != len(plan["selected"]):
        raise ValueError("incomplete fast gate selection")
    if not legal_ok or gate.returncode or outcome["verdict"] != "pass":
        return 1
    if args.head == "HEAD" and outputs:
        if resolve("HEAD") != head:
            raise ValueError("branch moved during preparation")
        publish(root, outputs, fragments, dry=False)
    return 0


def main():
    parser = argparse.ArgumentParser(description=__doc__, epilog="Example: " + EXAMPLE)
    parser.add_argument("--base", default="origin/main", help="local base ref (default origin/main)")
    parser.add_argument("--head", default="HEAD", help="replay another local commit without copying files back")
    parser.add_argument("--fragment", help="fragment stem, omit both options if already committed")
    parser.add_argument("--entry", help="one changelog sentence, required with --fragment")
    parser.add_argument("--dry", action="store_true", help="preview builds, selection and scans without writing back or running tests")
    args = parser.parse_args()
    for key in ("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_OBJECT_DIRECTORY", "GIT_COMMON_DIR"):
        if os.environ.get(key):
            parser.error(f"unset {key} before running in a disposable checkout")
    sys.dont_write_bytecode = True
    os.environ.update(GIT_OPTIONAL_LOCKS="0", UV_OFFLINE="1", UV_FROZEN="1", GIT_NO_LAZY_FETCH="1", PIP_NO_INDEX="1")
    if args.dry:
        os.environ["PYTHONDONTWRITEBYTECODE"] = "1"
    for key in ("GITHUB_OUTPUT", "GITHUB_STEP_SUMMARY"):
        os.environ.pop(key, None)
    try:
        with TemporaryDirectory(prefix="pr-prepare-") as folder:
            return prepare(args, Path(folder).resolve())
    except (OSError, ValueError, KeyError, ImportError, subprocess.SubprocessError) as exc:
        print(f"pr_prepare: {exc}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main())
