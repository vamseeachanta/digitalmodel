"""Inventory pytest file selectors across automatic and manually dispatched workflows."""

import argparse
import ast
from collections import defaultdict
import configparser
import hashlib
from fnmatch import fnmatchcase
import json
import os
from pathlib import Path
import re
import shlex
import subprocess
import sys
import tomllib

# Name the digest explicitly so the workflow name cannot be mistaken for a credential field.
GITLEAKS_WORKFLOW_DIGEST = "f7ec2142277cf8648c95"

# Fingerprints of reviewed opaque setup, reporting, build and action steps.
# Any change needs inspection for indirect test commands before repinning.
OPAQUE_STEPS = {
    # 22 Dec 2026: docs, parametric-atlas-drift, pr-base-change, pr-docs-atlas, pr-fast,
    # quality-gates and store-data-tests lost only their draft conditions; no command changed.
    "pr-docs-atlas": "5d59f79228cc101bd17b",
    # Compares the published capabilities page with the census file; runs no test.
    "capabilities-surface-monitor": "f460ea90974492a19c61",
    "capability-card-links": "b4c79fdcf50f26fadb50",
    # Nightly (#5444): runs tests/capabilities/test_hf_republish_5444.py, which the
    # capabilities domain command also selects, with the Hub comparison opted in.
    "capability-datasets-published": "27e2deb25076bb264c82",
    # #9815: npm ci from config/docs-node/package-lock.json and the locked
    # markdown-link-check binary replace npx; neither runs a test.
    "docs": "6665f23bfa8648eed2a6",
    # Order nightly domains by duration and publish exact over-budget IDs after all shards
    # report, failures included (failed tests are not listed).
    # #7208: citations left the light checkout list (it reads docs/domains); no command changed.
    # #9815: the source-locator formatter step copies config/source-locators-node and runs
    # npm ci from its lock file instead of an unlocked npm install; it runs no test.
    "full-matrix-sweep": "ec8bbb46ec46e295d0b4",
    # Runtime resolver added to explicit pytest and Ruff lists; OC4 selectors retained.
    "gmsh-meshing-tests": "caecda72b3e29afde591",
    # Calls docs.yml for validation before the strict build and deployment.
    # #6990 follow-up: the publish-path step and its two guards removed; no test command changed.
    "pages": "fcc4c13e984d27893ab2",
    # Both jobs use pinned setup-uv. The parametric pytest selector is unchanged.
    "parametric-atlas-drift": "54f615aba0fbf38b589f",
    # Runs scripts/ci/fast_gate.py, whose test files are a subset of the domain commands.
    # The browser step before tests/report_pack renders one page; it runs no test.
    # Both runners apply the nightly budget to ordinary groups. The aggregate checks
    # their results and exact coverage of the selection without invoking pytest.
    # The background checkout and its wait step run git only; the budget step reads the
    # newest nightly budget of the last seven days.
    # c131: the runners mount the CI image (scripts/ci/ci_image.sh, git and mounts only)
    # and fall back to the same checkout; the budget read starts first in the background.
    # #5847: the history step also runs `git fetch --refetch --no-filter` on the image's
    # promisor clone (git only, no test command). #5509: a background step syncs the
    # test environment and imports digitalmodel and pytest only; it runs no test.
    # The aggregate also fails on test-relevant paths that select no test (the
    # selection's "unrouted" list); it reads JSON only and runs no test command.
    # #9815: the source-locator formatter step copies config/source-locators-node and runs
    # npm ci from its lock file instead of an unlocked npm install; it runs no test.
    "pr-fast": "78ae88a198b0fa139877",
    # P51: on each push to main runs fast_gate.py select --pr and run (slow tests kept) as
    # pr-fast does; the report step reads JUnit files and the issue step runs gh only.
    # Follow-up to #6526: the report skips unreadable JUnit files and caps the list at 200;
    # the issue step writes a printf fallback body (no test command added).
    # P130 (#6867): the issue step runs scripts/ci/main_red_issue.py, which calls gh only.
    # #8157: an inventory step runs scripts/reporting/capability_report_inventory.py
    # (no pytest) and uploads its output.
    # #9815: the source-locator formatter step copies config/source-locators-node and runs
    # npm ci from its lock file instead of an unlocked npm install; it runs no test.
    "main-after-merge": "5790b569f70df7be9699",
    # c131: builds the CI image; runs fast_gate.py select (no pytest) to store parse results.
    "ci-image": "58e08181324e4e04691b",
    # A base change calls both quality-gates.yml and pr-fast.yml.
    "pr-base-change": "fe07aee797da3ca70d84",
    "publish": "b40937cfdd7c3fa2f5fd",
    # Downloads Gitleaks and filters Git's remerge headers before scanning. Runs no tests.
    "secret-scan": GITLEAKS_WORKFLOW_DIGEST,
    # Locked project environments. Pushes defer two timing checks to the full sweep.
    # c145: no push-to-main trigger; develop pushes and manual runs keep every command.
    # #7208: citations left the light checkout list (it reads docs/domains); no command changed.
    # 24 Dec 2026: the aggregate runs aggregate_verdict.py (#3346); it starts no test.
    # #9815: the source-locator formatter step copies config/source-locators-node and runs
    # npm ci from its lock file instead of an unlocked npm install; it runs no test.
    "quality-gates-by-domain": "fdf19fa5f93eccefe537",
    # 19 Dec 2026: no "edited" trigger, plus workflow_call for pr-base-change; no test command added.
    # c131: pull requests mount the CI image; the checks below it are unchanged.
    # c145: quality_gates_cli and its uploads removed; pr_legal_scans.py runs the two
    # legal scanners on changed files (no pytest); no push-to-main trigger.
    "quality-gates": "fd273cbe5c2bdb56bfdb",
    # Builds and caches the PR test environment on main; runs no test.
    # c131: also refreshes the CI image every six hours and prunes superseded images.
    "uv-cache-warm": "ebfce916f630a72c4df3",
    "repo-structure": "45b010c487b5fcf76039",
    # #2554: the install step pins pytest, pytest-asyncio and pyyaml; no test command changed.
    "store-data-tests": "18add3a76182ce334157",
    # #8761: nightly and manual only; `make testmon-check` runs the whole tests/ tree under
    # testmon as an advisory shadow and uploads .testmondata. It selects no PR test.
    "testmon-shadow": "c0c996a49d2629be44b8",
    # c131: runs only when a Python file or this workflow changes.
    "text-encoding": "761ba83c82ebfa77f9d9",
    "workflow-automation-tests": "86b7f606943f78d31066",
}


def settings(root):
    ini = configparser.ConfigParser(interpolation=None)
    if ini.read(root / "pytest.ini", encoding="utf-8"):
        return dict(ini["pytest"])
    path = root / "pyproject.toml"
    if not path.is_file():
        return {}
    return tomllib.loads(path.read_text(encoding="utf-8")).get("tool", {}).get("pytest", {}).get("ini_options", {})


def patterns(config, key, default):
    value = config.get(key, default)
    return shlex.split(value) if isinstance(value, str) else value


def conftest_ignores(path):
    """Read supported collect_ignore literals without importing a test environment."""
    if not path.is_file():
        return set()
    paths = set()
    tree = ast.parse(path.read_bytes())
    assignments = {target for stmt in tree.body if isinstance(stmt, ast.Assign) for target in stmt.targets
                   if isinstance(target, ast.Name) and target.id == "collect_ignore"}
    for node in ast.walk(tree):
        if getattr(node, "id", None) == "collect_ignore" and (node not in assignments or len(assignments) != 1):
            raise ValueError(f"dynamic collect_ignore in {path.name}")
        if getattr(node, "name", None) == "pytest_ignore_collect" or getattr(node, "id", None) == "collect_ignore_glob":
            raise ValueError(f"unsupported collection hook in {path.name}")
    for stmt in tree.body:
        if not isinstance(stmt, ast.Assign) or not any(
            isinstance(target, ast.Name) and target.id == "collect_ignore" for target in stmt.targets
        ):
            continue
        if not isinstance(stmt.value, (ast.List, ast.Tuple)):
            raise ValueError(f"unresolved collect_ignore in {path.name}")
        for expression in stmt.value.elts:
            if isinstance(expression, ast.Call) and ast.unparse(expression.func) == "str":
                expression = expression.args[0]
                if isinstance(expression, ast.BinOp) and ast.unparse(expression.left) == "_tests_dir":
                    expression = expression.right
            value = ast.literal_eval(expression)
            paths.add(path.parent / value)
    return paths


def candidates(root):
    config = settings(root)
    options = patterns(config, "addopts", "") + shlex.split(os.environ.get("PYTEST_ADDOPTS", ""))
    for option in options:
        if not re.fullmatch(r"-[qv]+|--tb=(?:short|long|line|no|auto|native)|--strict-markers|--import-mode=importlib", option):
            raise ValueError(f"unreviewed pytest addopts option {option!r}")
    names = patterns(config, "python_files", "test_*.py *_test.py")
    excluded = patterns(config, "norecursedirs", "*.egg .* _darcs build CVS dist node_modules venv {arch}")
    files, ignored = set(), conftest_ignores(root / "conftest.py")
    for pattern in patterns(config, "testpaths", "."):
        for start in root.glob(pattern) if pattern != "." else [root]:
            if start.is_file():
                files.add(start)
                continue
            for directory, dirs, leaves in os.walk(start):
                parent = Path(directory)
                ignored.update(conftest_ignores(parent / "conftest.py"))
                dirs[:] = [d for d in dirs if not any(
                    fnmatchcase(d, pat) if "/" not in pat else fnmatchcase((parent / d).as_posix(), "*/" + pat)
                    for pat in excluded
                )]
                files.update(parent / f for f in leaves if any(fnmatchcase(f, pat) for pat in names))
    if not files:
        raise ValueError("no matching files in configured testpaths")
    return {p.relative_to(root).as_posix() for p in files}, {
        p.relative_to(root).as_posix() for p in ignored
    }


def scalars(text, key):
    """Read indented literal/folded and single-line scalar values."""
    lines = text.splitlines()
    for index, line in enumerate(lines):
        match = re.fullmatch(r"( *)(?:- )?" + key + r":\s*(.*)", line)
        if not match:
            continue
        value = match[2].strip()
        header = re.fullmatch(r"([>|])[-+]?(?:\s+#.*)?", value)
        indent = line.index(key)
        block = []
        for next_line in lines[index + 1:]:
            if next_line.strip() and len(next_line) - len(next_line.lstrip()) <= indent:
                break
            block.append(next_line.strip())
        if header:
            yield (" " if header[1] == ">" else "\n").join(block)
        else:
            yield " ".join([value, *(v for v in block if v and not v.startswith("#"))]).strip()


def at_or_below(path, prefix):
    return prefix == "." or path == prefix or path.startswith(prefix + "/")


def under_roots(files, roots):
    """Match all the gate's roots in one pass over the candidate files."""
    exact = set(roots)
    if "." in exact:
        return set(files)
    prefixes = tuple(root + "/" for root in exact)
    return {path for path in files if path in exact or path.startswith(prefixes)}


def selected_paths(command, files, ignored, root):
    """Select candidate files for a literal pytest command under a Path root.

    Files and collect_ignore entries are collections of relative POSIX path strings.
    For overlapping operands, credit only the most specific paths in this command.
    """
    if not isinstance(command, str) or not isinstance(root, Path):
        raise TypeError("expected a pytest command string and a Path root")
    for paths in (files, ignored):
        if not isinstance(paths, (set, frozenset, list, tuple)) or not all(
            isinstance(path, str) and path and not path.startswith("/") and "\0" not in path
            for path in paths
        ):
            raise TypeError("expected a collection of relative path strings")
    tokens = shlex.split(command, comments=True)
    if not tokens or "pytest" not in tokens:
        raise ValueError("expected pytest invocation")
    start = len(tokens) - tokens[::-1].index("pytest")
    prefix = tokens[:start - 1]
    if prefix[:1] == ["PYTHONPATH=src"]:
        prefix = prefix[1:]
    if prefix[-2:] == ["python", "-m"]:
        prefix = prefix[:-2]
    if prefix and prefix[:2] != ["uv", "run"] or any(t in {"&&", "||", ";", "|"} for t in prefix):
        raise ValueError("unresolved pytest launcher")
    root = Path(os.path.abspath(root))
    args = iter(tokens[start:])
    includes, excludes = set(), set(ignored)
    for arg in args:
        if arg in {"-p", "-m", "-k"}:
            next(args)
        elif arg == "--ignore" or arg.startswith("--ignore="):
            operand = next(args) if arg == "--ignore" else arg.partition("=")[2]
            if not re.fullmatch(r"[./\w-]+", operand):
                raise ValueError(f"unresolved pytest exclusion {operand!r}")
            # Match pytest's lexical absolute path, including parent segments.
            excluded = Path(os.path.abspath(root / operand))
            excludes.add(excluded.relative_to(root).as_posix())
        elif re.fullmatch(r"-(?:[qvx]+|r\w+)|--no-header|--(?:tb|basetemp|cov(?:-[\w-]+)?)=.+", arg):
            continue
        elif arg.startswith("-") or re.search(r"[$;&|`<>]", arg):
            raise ValueError(f"unresolved pytest argument {arg!r}")
        else:
            operand = arg.partition("::")[0]
            # Path.glob recurses here even when the shell has globstar off.
            if "**" in Path(operand).parts:
                raise ValueError(f"unresolved recursive shell glob {operand!r}")
            matches = [root] if operand == "." else list(root.glob(operand))
            if not matches:
                raise ValueError(f"missing pytest operand {operand!r}")
            includes.update(Path(os.path.abspath(path)).relative_to(root).as_posix() for path in matches)
    # Pytest can visit a parent while resolving an explicit descendant and
    # then skip collecting the parent again. Its siblings are not guaranteed.
    ancestors = {parent.as_posix() for name in includes for parent in Path(name).parents}
    includes -= ancestors
    selected = under_roots(files, includes or ["."])
    # Pytest starts at each initial path. Only ignores encountered while
    # descending from there can prune a file, including nested exclusions.
    for name in under_roots(selected, excludes):
        path = Path(name)
        for entry in (path, *path.parents):
            prefix = entry.as_posix()
            if prefix in includes:
                break
            if prefix in excludes:
                selected.remove(name)
                break
    return selected


def domain_commands(root, text):
    table = (root / ".claude/quality-gates.yaml").read_text(encoding="utf-8")
    gates = dict(re.findall(r"^  (tests-[\w-]+): *\n((?:(?:    | *#| *$).*\n)*)", table, re.M))
    extensions = dict(re.findall(
        r'if os\.environ\["GATE_NAME"\] == "(tests-[\w-]+)":\s*\n\s*command \+= "([^"]*)"', text))
    if text.count("command +=") != len(extensions) or 'gates[os.environ["GATE_NAME"]]["command"]' not in text:
        raise ValueError("unresolved domain gate reader")
    detector = subprocess.run(
        [sys.executable, "scripts/ci/detect_touched_domains.py", "--mode", "full", "--output-format", "list"],
        cwd=root, check=True, capture_output=True, text=True,
    )
    if not detector.stdout.strip():
        raise ValueError("domain reader returned an empty matrix")
    for domain in detector.stdout.splitlines():
        gate = "tests-" + domain
        commands = list(scalars(gates[gate], "command"))
        if len(commands) != 1:
            raise ValueError(f"missing or ambiguous command for {gate}")
        yield domain, json.loads(commands[0]) + extensions.get(gate, "")


def workflow_commands(root, workflow, text):
    """Keep opaque steps distinct from parsed pytest operands in the audit."""
    commands = list(domain_commands(root, text)) if "steps.gate.outputs.command" in text else []
    if re.search(r"\bPYTEST_ADDOPTS\b", text):
        raise ValueError("unreviewed workflow pytest environment")
    if re.search(r"""[{,]\s*["']?(?:run|uses)["']?\s*:|^\s*["'](?:run|uses)["']:""", text, re.M):
        raise ValueError("unresolved workflow mapping")
    blocks = list(scalars(text, "run"))
    uses = list(scalars(text, "uses"))
    if not blocks and not uses:
        raise ValueError("unresolved workflow steps")
    opaque = uses + list(scalars(text, "script")) + list(scalars(text, "working-directory"))
    guards = list(scalars(text, "if"))
    trigger = trigger_block(text)
    if guards or re.search(r"^ {4,}\S|^  [\w-]+:\s+[^#\s]", trigger, re.M):
        opaque.extend([trigger, *guards])
    for block in blocks:
        terminator = None
        for line in block.replace("\\\n", " ").splitlines():
            line = line.strip()
            # A heredoc can contain pytest text in another language. Keep it in the digest.
            if terminator:
                opaque.append(line)
                if line == terminator:
                    terminator = None
                continue
            if not line or line.startswith("#"):
                continue
            # Exclude here-strings (<<<) and quoted output such as echo "command<<EOF".
            marker = re.search(r"""(?<!<)<<-?\s*(['"]?)(\w+)\1(?:\s+#.*)?$""", line)
            if marker:
                terminator = marker[2]
                opaque.append(line)
            elif re.search(r"(?:^|\s)pytest(?:\s|$)", line) and not re.search(r"\bpip install\b", line):
                commands.append(("", line))
            else:
                # Subject the reader itself to review, but resolve supported path extensions live.
                line = re.sub(r'^(command \+= )"[^"]*"$', r'\1"<operands>"', line)
                opaque.append(line)
        if terminator:
            raise ValueError(f"unterminated heredoc: {terminator}")
    if opaque:
        digest = hashlib.sha256("\n".join(opaque).encode()).hexdigest()[:20]
        if OPAQUE_STEPS.get(workflow.stem) != digest:
            raise ValueError(f"unreviewed indirect commands, conditions or action steps ({digest})")
    return commands


def trigger_block(text):
    text = "\n".join(line for line in text.splitlines() if not line.lstrip().startswith("#"))
    match = re.search(r"""^["']?on["']?:[ \t]*([^\n]*)(.*?)(?=^\S|\Z)""", text, re.M | re.S)
    if not match:
        raise ValueError("unresolved workflow triggers")
    return match[0].rstrip()


def manual_only(text):
    block = trigger_block(text)
    value = block.splitlines()[0].partition(":")[2].split("#", 1)[0].strip()
    if value:
        if not re.fullmatch(r"\w+|\[\s*\w+(?:\s*,\s*\w+)*\s*\]", value):
            raise ValueError("unresolved workflow triggers")
        events = re.findall(r"\w+", value)
    else:
        events = re.findall(r"^  ([\w-]+):", block, re.M)
    # workflow_call: the caller is audited as a workflow of its own (pr-base-change.yml).
    if not events or set(events) - {"workflow_dispatch", "push", "schedule", "pull_request", "workflow_call"}:
        raise ValueError(f"unresolved workflow triggers {events}")
    return events == ["workflow_dispatch"]


def eligible_files(files, ignored, selected):
    return {p for p in files if not any(at_or_below(p, i) for i in ignored)} | set(selected)


def inventory(root, require_base=True):
    selected, automatic, unknown, manual = defaultdict(list), set(), [], []
    try:
        files, ignored = candidates(root)
    except (SyntaxError, KeyError, OSError, ValueError, TypeError, configparser.Error) as error:
        files, ignored = set(), set()
        unknown.append(f"discovery: {error}")
    workflows = sorted((root / ".github/workflows").glob("*.y*ml"))
    if not workflows:
        unknown.append("missing workflow definitions")
    for workflow in workflows:
        try:
            text = workflow.read_text(encoding="utf-8")
            if not re.search(r"^jobs:\s*(?:#.*)?$", text, re.M):
                raise ValueError("unresolved workflow jobs")
            dispatch = manual_only(text)
            if dispatch:
                manual.append(workflow.stem)
            for domain, command in workflow_commands(root, workflow, text):
                paths = selected_paths(command, files, ignored, root)
                source = workflow.stem + ("/" + domain if domain else "")
                for path in paths:
                    if source not in selected[path]:
                        selected[path].append(source)
                if not dispatch:
                    automatic.update(paths)
        except (KeyError, OSError, ValueError, StopIteration, subprocess.CalledProcessError) as error:
            unknown.append(f"{workflow.name}: {error}")
    eligible = eligible_files(files, ignored, selected)
    missing = sorted(eligible - automatic)
    folders = defaultdict(lambda: dict(selected=0, orphans=0, automatic_orphans=0))
    functions = {}
    for path in sorted(eligible):
        folder = "/".join(Path(path).parts[:-1][:2]) or "."
        folders[folder]["selected" if path in selected else "orphans"] += 1
        folders[folder]["automatic_orphans"] += path not in automatic
        if path not in automatic:
            try:
                tree = ast.parse((root / path).read_bytes())
                functions[path] = sum(isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef))
                                      and node.name.startswith("test_") for node in ast.walk(tree))
            except (SyntaxError, OSError) as error:
                functions[path] = None
                unknown.append(f"{path}: {error}")
    sha = base_revision(root, unknown) if require_base else None
    return dict(base_commit=sha, selected=dict(selected),
                orphans=sorted(eligible - set(selected)), automatic_orphans=missing, functions=functions,
                manual_workflows=manual, ignored=sorted(files - eligible), unknown=unknown, folders=folders)


def base_revision(root, unknown):
    env = {k: v for k, v in os.environ.items() if k not in {"GIT_DIR", "GIT_COMMON_DIR", "GIT_WORK_TREE"}}
    revision = subprocess.run(["git", "rev-parse", "--show-toplevel", "HEAD"], cwd=root,
                              capture_output=True, text=True, env=env)
    lines = revision.stdout.splitlines()
    sha = lines[-1] if revision.returncode == 0 and len(lines) == 2 and Path(lines[0]) == root else None
    if sha is None:
        unknown.append("test root has no Git revision")
    else:
        from orphan_measure import tree_changes
        if changes := tree_changes(root):
            unknown.append(f"checkout differs from base: {changes}")
    return sha


def load_exceptions(path):
    """Require exact file names for the backlog. Gate exclusions may name a subtree."""
    entries = tomllib.loads(path.read_text(encoding="utf-8"))
    unselected, divergence = set(), set()
    for entry in [*entries.get("unselected", []), *entries.get("divergence", [])]:
        if not isinstance(entry.get("reason"), str) or not entry["reason"].strip():
            raise ValueError(f"missing exception reason: {entry}")
    for group in entries.get("unselected", []):
        issue = group.get("issue")
        if type(issue) is not int or issue <= 0 or not isinstance(group.get("paths"), list) or not group["paths"]:
            raise ValueError("unselected group requires an issue and paths")
        for file in group["paths"]:
            if not re.fullmatch(r"tests/(?:[\w-][\w.-]*/)*[\w.-]+\.py", file) or file in unselected:
                raise ValueError(f"invalid or duplicate unselected file: {file}")
            unselected.add(file)
    for entry in entries.get("divergence", []):
        key = entry["gate"], entry["path"].rstrip("/")
        if key in divergence or not key[1].startswith("tests/"):
            raise ValueError(f"invalid or duplicate divergence: {key}")
        divergence.add(key)
    return {"unselected": unselected, "divergence": divergence}


def selection_violations(data, exceptions):
    missing, allowed = set(data["automatic_orphans"]), exceptions["unselected"]
    return sorted([*data["unknown"],
                   *(f"unselected: {p}" for p in missing - allowed),
                   *(f"stale: {p}" for p in allowed - missing)])


def gate_divergence(gates, files, ignored, root, exceptions, automatic):
    """Check each gate against its own command, even if a different workflow runs the file."""
    eligible = eligible_files(files, ignored, automatic)
    missing, errors = set(), []
    for name, gate in gates.items():
        if not name.startswith("tests-") or not gate.get("enabled", True) or "test_roots" not in gate:
            continue
        if not isinstance(gate["test_roots"], list):
            raise ValueError(f"{name}: test_roots must be a list")
        roots = []
        for pattern in gate["test_roots"]:
            if Path(pattern).is_absolute():
                raise ValueError(f"{name}: declared root {pattern} must be relative")
            matches = list(root.glob(pattern))
            if not matches:
                errors.append(f"{name}: declared root {pattern} matches no path")
            roots.extend(path.relative_to(root).as_posix() for path in matches)
        selected = selected_paths(gate["command"], files, ignored, root)
        missing.update((name, p) for p in under_roots(eligible - selected, roots))
    for name, prefix in sorted(exceptions["divergence"]):
        paths = {p for gate, p in missing if gate == name and at_or_below(p, prefix)}
        if not paths:
            errors.append(f"stale: {name}: {prefix}")
        elif paths <= automatic:
            missing.difference_update((name, p) for p in paths)
    return sorted(errors + [f"{gate}: {p}" for gate, p in missing])


def selection_findings(root, data):
    """Apply the same exception and domain checks in the CLI and CI test."""
    import yaml

    try:
        exceptions = load_exceptions(root / "scripts/ci/orphan_exceptions.toml")
        gates = yaml.safe_load((root / ".claude/quality-gates.yaml").read_text(encoding="utf-8"))["gates"]
        automatic = set(data["selected"]) - set(data["automatic_orphans"])
        return selection_violations(data, exceptions) + gate_divergence(
            gates, *candidates(root), root, exceptions, automatic)
    except (SyntaxError, KeyError, OSError, ValueError, TypeError, configparser.Error, yaml.YAMLError) as error:
        return [*data["unknown"], f"selection configuration: {error}"]


def selection_failure_message(findings):
    return "\n".join([
        "Automatic test selection violations:", *findings,
        "Add each unselected path to an automatic domain command, or add an exception with an issue and a reason.",
        "Remove stale exceptions and reconcile declared domain roots with their commands.",
    ])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("mode", choices=("list", "collect", "run"))
    parser.add_argument("--root", type=Path, default=Path.cwd())
    parser.add_argument("--output-dir", type=Path, required=True)
    args = parser.parse_args()
    root, out = args.root.resolve(), args.output_dir.resolve()
    out.mkdir(parents=True, exist_ok=True)
    if args.mode != "list":
        from orphan_measure import measure
        return measure(root, out, args.mode)
    data = inventory(root)
    data["selection_violations"] = selection_findings(root, data)
    (out / "list.json").write_text(json.dumps(data, sort_keys=True, indent=2) + "\n")
    if data["selection_violations"]:
        print(selection_failure_message(data["selection_violations"]), file=sys.stderr)
    return int(bool(data["selection_violations"]))


if __name__ == "__main__":
    raise SystemExit(main())
