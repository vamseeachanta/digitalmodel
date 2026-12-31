"""Collect and compare test and line coverage evidence at a fixed revision."""

import argparse
import ast
from collections import Counter, defaultdict
from importlib.util import find_spec
import json
import os
from pathlib import Path
import platform
import re
import shlex
import subprocess
import sys
import tempfile
from xml.etree import ElementTree

if __package__:
    from .ci_baseline import junit_id, write_json
else:
    from ci_baseline import junit_id, write_json


# Options that stop a run early or replay a subset; the reports then omit unexecuted nodes.
EARLY_STOP = {"-x", "--exitfirst", "--maxfail", "--sw", "--stepwise", "--sw-skip", "--stepwise-skip",
              "--sw-reset", "--stepwise-reset", "--lf", "--last-failed", "--setup-only", "--collect-only"}
# Short options whose value may follow without a space (-rx, -kx): later letters are not flags.
SHORT_WITH_VALUE = set("ckmnoprW")
# Loaded into the run with -p: records the effective options after pytest has merged its
# configuration file, PYTEST_ADDOPTS and the command line (-x resolves to maxfail=1).
OPTIONS_PLUGIN = """\
import json, os
calls = {}


def pytest_runtest_logreport(report):
    if report.when == "call":
        calls[report.nodeid] = report.outcome


def pytest_sessionfinish(session):
    if not hasattr(session.config, "workerinput"):
        with open(os.environ["COVERAGE_GATE_CALLS"], "w", encoding="utf-8") as stream:
            json.dump(calls, stream)


def pytest_configure(config):
    if hasattr(config, "workerinput"):
        return
    flags = {"stepwise": "--sw", "stepwise_skip": "--sw-skip", "stepwise_reset": "--sw-reset", "lf": "--lf",
             "setuponly": "--setup-only", "collectonly": "--collect-only"}
    found = [flag for name, flag in flags.items() if getattr(config.option, name, False)]
    if getattr(config.option, "maxfail", 0):
        found.append(f"--maxfail={config.option.maxfail}")
    with open(os.environ["COVERAGE_GATE_OPTIONS"], "w", encoding="utf-8") as stream:
        json.dump(found, stream)
"""


def early_stop_options(args):
    found = []
    for arg in args:
        if arg.startswith("--"):
            if arg.split("=", 1)[0] in EARLY_STOP:
                found.append(arg)
        elif arg.startswith("-") and len(arg) > 1:
            for letter in arg[1:]:
                if letter == "x":
                    found.append(arg)
                if letter == "x" or letter in SHORT_WITH_VALUE:
                    break
    return found


def tree_record(overlay_paths):
    root = Path(subprocess.check_output(["git", "rev-parse", "--show-toplevel"], text=True).rstrip("\n"))
    status = subprocess.check_output(["git", "status", "--porcelain=v1", "-z", "--untracked-files=all",
                                      "--no-renames", "--ignore-submodules=none"], cwd=root)
    # With renames disabled each NUL-delimited entry is "XY path", relative to the root.
    changed = sorted(os.fsdecode(entry[3:]) for entry in status.split(b"\0") if entry)
    overlay = {}
    for name in overlay_paths:
        path = Path(name)
        if (path.is_absolute() or ".." in path.parts or not (root / path).is_file()
                or (root / path).resolve() != root / path):
            raise ValueError(f"expected a repository-relative regular file for --overlay: {name}")
        blob = subprocess.check_output(["git", "hash-object", "--", path], cwd=root, text=True).strip()
        overlay[path.as_posix()] = blob
    return dict(clean=not changed, changed_paths=changed, overlay=overlay)


def collect(args):
    if args.env in ("", ".", "..") or Path(args.env).name != args.env:
        raise ValueError("expected a single environment name")
    if args.pytest[:1] != ["--"]:
        raise ValueError("supply pytest arguments after --")
    stops = early_stop_options(args.pytest[1:]) + early_stop_options(shlex.split(os.environ.get("PYTEST_ADDOPTS", "")))
    if stops:
        raise ValueError(f"refusing early-stop or replay option: {' '.join(stops)}")
    cov_plugin = find_spec("pytest_cov") is not None
    if not cov_plugin and find_spec("coverage") is None:
        raise ValueError("install pytest-cov or coverage")
    sha = subprocess.check_output(["git", "rev-parse", "HEAD"], text=True).strip()
    tree = tree_record(args.overlay)
    dest = (args.out / args.env).resolve()
    dest.mkdir(parents=True, exist_ok=False)
    xml, cov = dest / "junit.xml", dest / "coverage.json"
    py = [sys.executable, "-m"]
    pytest_args = [*args.pytest[1:], "-p", "coverage_gate_options", "-o", "junit_family=xunit1", f"--junitxml={xml}"]
    if cov_plugin:
        if not any(arg == "--cov" or arg.startswith("--cov=") for arg in pytest_args):
            pytest_args.append("--cov")
        command = py + ["pytest", *pytest_args, "--cov-fail-under=0"]
    else:
        command = py + ["coverage", "run", "--parallel-mode", "-m", "pytest", *pytest_args]
    record = dict(commit=sha, **tree, command=command, python_version=platform.python_version(),
                  obligation=args.obligation, pytest_exit_code=None, complete=False)
    write_json(dest / "env.json", record)
    with tempfile.TemporaryDirectory(dir=dest) as tmp:
        if cov_plugin:
            command.append(f"--cov-report=json:{Path(tmp) / 'collector-coverage.json'}")
        options = Path(tmp) / "options.json"
        calls = Path(tmp) / "calls.json"
        (Path(tmp) / "coverage_gate_options.py").write_text(OPTIONS_PLUGIN, encoding="utf-8")
        env = dict(os.environ, COVERAGE_FILE=str(Path(tmp) / ".coverage"), COVERAGE_GATE_OPTIONS=str(options),
                   COVERAGE_GATE_CALLS=str(calls),
                   PYTHONPATH=os.pathsep.join(filter(None, [tmp, os.environ.get("PYTHONPATH")])))
        try:
            code = subprocess.run(command, env=env).returncode
        except KeyboardInterrupt:
            code = 2
        record["pytest_exit_code"] = code
        write_json(dest / "env.json", record)
        coverage_status = None
        if code in (0, 1):
            from coverage import Coverage
            if not cov_plugin:
                subprocess.run(py + ["coverage", "combine", tmp], env=env, check=True)
            # Preserve configured report omissions and exclude the temporary collector itself.
            config = next((arg.split("=", 1)[1] for arg in pytest_args if arg.startswith("--cov-config=")), True)
            if "--cov-config" in pytest_args:
                config = pytest_args[pytest_args.index("--cov-config") + 1]
            omit = [*(Coverage(config_file=config).get_option("report:omit") or []),
                    str(Path(tmp) / "coverage_gate_options.py")]
            coverage_status = subprocess.run(py + ["coverage", "json", *(["--rcfile=" + str(config)] if config is not True else []),
                                 "--fail-under=0", "--omit=" + ",".join(omit), "-o", cov], env=env).returncode
            if coverage_status:
                print("coverage report generation failed; run is incomplete", file=sys.stderr)
        # A missing options record means the screen did not run; treat the run as incomplete.
        stops = json.loads(options.read_text(encoding="utf-8")) if options.is_file() else None
        if stops is None:
            print("pytest options record is missing; run is incomplete", file=sys.stderr)
        if stops:
            print(f"pytest configuration enabled early-stop or replay option: {' '.join(stops)}", file=sys.stderr)
        record["call_outcomes"] = read_json(calls) if calls.is_file() else None
        if record["call_outcomes"] is None:
            print("pytest call-phase record is missing; run is incomplete", file=sys.stderr)
        record["complete"] = (code in (0, 1) and xml.is_file() and cov.is_file() and stops == []
                              and record["call_outcomes"] is not None and coverage_status == 0)
    write_json(dest / "env.json", record)
    return code if code else int(not record["complete"])


def string_list(value):
    return isinstance(value, list) and all(isinstance(s, str) and s for s in value)


def tree_matches_record(meta):
    changed = meta.get("changed_paths")
    if meta.get("clean") is True:
        return changed == []
    overlay = meta.get("overlay")
    return (meta.get("clean") is False and string_list(changed) and bool(changed)
            and isinstance(overlay, dict) and set(changed) <= overlay.keys()
            and all(isinstance(blob, str) and re.fullmatch(r"[0-9a-f]{40}|[0-9a-f]{64}", blob)
                    for blob in overlay.values()))


def read_json(path):
    try:
        return json.loads(path.read_text(encoding="utf-8"))
    except ValueError as exc:
        raise ValueError(f"{path}: {exc}") from exc


def names(path):
    if path is None:
        return set()
    value = read_json(path)
    if not string_list(value):
        raise ValueError(f"{path}: expected a JSON string list")
    return set(value)


def sample(values):
    values = sorted(values)
    tail = f" (+{len(values) - 12} cut)" if len(values) > 12 else ""
    return ", ".join(f"`{value}`" for value in values[:12]) + tail


def read_nodes(path, issues, side, call_outcomes=None):
    """Read a JUnit Path for the before or after run, adding issues to sets by reason.

    Optional call records map pytest node IDs to passed, failed or skipped strings.
    """
    nodes, teardown = {}, set()
    if call_outcomes is not None and (not isinstance(call_outcomes, dict)
            or any(not isinstance(node, str) or not isinstance(state, str)
                   or state not in ("passed", "failed", "skipped")
                   for node, state in call_outcomes.items())):
        raise ValueError(f"{path}: invalid call-phase record")
    if path.stat().st_size == 0:
        issues["empty baseline" if side == "before" else "empty after run"].add(str(path))
        return nodes
    root = ElementTree.parse(path).getroot()
    if root.tag not in ("testsuite", "testsuites"):
        raise ValueError(f"{path}: expected JUnit")
    for suite in root.iter("testsuite"):
        cases = suite.findall("testcase")
        call_failures = set()
        merged, extra, ambiguous = 0, 0, 0
        for case in cases:
            tags = [t.tag for t in case if t.tag not in ("system-out", "system-err", "properties")]
            combined_skip_error = (tags == ["skipped", "error"]
                                   and (case.find("error").get("message") or "").startswith("failed on teardown"))
            if tags not in ([], ["skipped"], ["error"], ["failure"]) and not combined_skip_error:
                raise ValueError(f"{path}: ambiguous testcase outcome {tags}")
            skip, error = case.find("skipped"), case.find("error")
            if skip is not None and skip.get("message") == "collection skipped" and case.get("file"):
                # pytest serializes (checkout-specific filename, line, reason).
                node = case.attrib["file"]
                try:
                    _, _, reason = ast.literal_eval(skip.text or "")
                except (SyntaxError, TypeError, ValueError) as exc:
                    raise ValueError(f"{path}: invalid collection skip for {node}") from exc
            else:
                node = junit_id(case)
                reason = (skip.get("message") or (skip.text or "").strip()) if skip is not None else ""
            if node in nodes:
                # pytest adds a second testcase for a teardown error after a reported call.
                if (node not in call_failures or node in teardown or tags != ["error"]
                        or not (error.get("message") or "").startswith("failed on teardown")):
                    raise ValueError(f"{path}: duplicate node {node}")
                nodes[node] = ("failed", {"call", "teardown"})
                teardown.add(node)
                merged += 1
                continue
            if error is not None and error.get("message") == "collection failure":
                issues["collection error"].add(node)
            standalone_teardown = (error is not None
                                   and (error.get("message") or "").startswith("failed on teardown"))
            call_passed = call_outcomes is not None and call_outcomes.get(node) == "passed"
            if combined_skip_error:
                if call_passed:
                    raise ValueError(f"{path}: recorded pass contradicts JUnit skip for {node}")
                extra += 1  # Both the skipped call and teardown error contribute to pytest's total.
            elif standalone_teardown or skip is not None:
                if call_outcomes is None:
                    ambiguous += 1  # XML alone cannot establish a preceding passed call.
                elif call_passed:
                    extra += 1
            if tags == ["failure"]:
                call_failures.add(node)
            if skip is not None and (not isinstance(reason, str) or not reason):
                raise ValueError(f"{path}: missing skip reason for {node}")
            state = "failed" if error is not None or "failure" in tags else "skipped" if skip is not None else "passed"
            if error is not None:
                reason = {"teardown" if standalone_teardown else "setup"}
            elif state == "failed":
                reason = {"call"}
            nodes[node] = (state, reason)
        # A paired failure counts once. A passed call hidden by a teardown outcome adds one.
        # Fresh phase evidence fixes the total; legacy XML permits only the native range.
        minimum = len(cases) - merged + extra
        if suite.get("tests") not in {str(n) for n in range(minimum, minimum + ambiguous + 1)}:
            raise ValueError(f"{path}: JUnit tests total disagrees")
        counts = Counter(t.tag for case in cases for t in case)
        for key, n in [("errors", counts["error"]),
                       ("failures", counts["failure"]), ("skipped", counts["skipped"])]:
            if suite.get(key) != str(n):
                raise ValueError(f"{path}: JUnit {key} total disagrees")
    if len(nodes) + len(teardown) != sum(1 for _ in root.iter("testcase")):
        raise ValueError(f"{path}: testcase outside a suite")
    if not nodes:
        issues["empty baseline" if side == "before" else "empty after run"].add(str(path))
    return nodes


EVIDENCE_FILES = ("env.json", "junit.xml", "coverage.json")


def evidence(folder, side, args, required, issues):
    if not folder.is_dir():
        issues["missing environment"].add(f"{side}/{folder.name}")
        return None
    record, xml, cov = (folder / f for f in EVIDENCE_FILES)
    for path in (record, xml, cov):
        if not path.is_file():
            issues["missing commit record" if path == record else "missing report file"].add(str(path))
    if not all(path.is_file() for path in (record, xml, cov)):
        return None
    meta = read_json(record)
    if not isinstance(meta, dict):
        raise ValueError(f"{record}: expected environment record")
    if meta.get("commit") != args.commit:
        issues["commit mismatch"].add(str(record))
    if not tree_matches_record(meta):
        issues["dirty worktree"].add(str(record))
    code = meta.get("pytest_exit_code")
    if meta.get("complete") is not True or type(code) is not int or code not in (0, 1):
        issues["incomplete run"].add(str(record))
    if (meta.get("obligation") not in ("pre-merge", "daily")
            or not isinstance(meta.get("python_version"), str) or not meta["python_version"]
            or not string_list(meta.get("command")) or not meta["command"]):
        raise ValueError(f"{record}: invalid environment record")
    if early_stop_options(meta["command"]):
        issues["incomplete run"].add(str(record))
    nodes = read_nodes(xml, issues, side, meta.get("call_outcomes"))
    if code in (0, 1) and bool(code) != any(state == "failed" for state, _ in nodes.values()):
        issues["pytest exit disagrees with XML"].add(str(xml))
    coverage = read_json(cov)
    files = coverage.get("files") if isinstance(coverage, dict) else None
    if not isinstance(files, dict):
        raise ValueError(f"{cov}: expected coverage files")
    # coverage.py writes native separators; compare repository paths in POSIX form.
    posix = {module.replace("\\", "/"): data for module, data in files.items()}
    if len(posix) != len(files):
        raise ValueError(f"{cov}: coverage keys collide after separator normalisation")
    files = posix
    if not files:
        issues["empty coverage"].add(str(cov))
    for module, data in files.items():
        lines = data.get("executed_lines") if isinstance(data, dict) else None
        if not isinstance(lines, list) or any(type(n) is not int or n < 1 for n in lines):
            raise ValueError(f"{cov}: invalid executed_lines for {module}")
    issues["missing required module"].update(f"{side}: {m}" for m in required - files.keys())
    return meta, nodes, files


def compare_env(args, env, required, touched, mapping, paths, issues, notes):
    before, after = (evidence(getattr(args, side) / env, side, args, required | touched, issues)
                     for side in ("before", "after"))
    if not before or not after:
        sizes = [len(run[1]) if run else "?" for run in (before, after)]
        return [env, *sizes, *(["?"] * 7)]
    old_meta, old, old_files = before
    meta, new, files = after
    for field, reason in [("obligation", "obligation changed"), ("python_version", "Python version changed")]:
        if old_meta[field] != meta[field]:
            issues[reason].add(env)
    lost = old.keys() - new.keys()
    passed = {n for n, (state, _) in new.items() if state == "passed"}
    failed = {n for n, (state, _) in new.items() if state == "failed"}
    old_failed = {n for n, (state, _) in old.items() if state == "failed"}
    skipped = new.keys() - passed - failed
    changed = {n for n in skipped & old.keys() if old[n][0] == "skipped" and old[n] != new[n]}
    mapped = {n for n in lost if mapping.get(n) in passed}
    issues["missing passing replacement" if args.kind == "removal" else "dropped node"].update(lost - mapped)
    # A node can fail in both the call and teardown. A remaining teardown
    # error alone cannot establish whether the call passed.
    new_failures = failed - old_failed
    for node in failed & old_failed:
        previous, current = old[node][1], new[node][1]
        if current - previous:
            new_failures.add(node)
        if "call" in previous - current and (meta.get("call_outcomes") or {}).get(node) != "passed":
            issues["hidden baseline failure"].add(node)
    issues["hidden baseline failure"].update(old_failed - passed - failed - mapped)
    issues["new failure"].update(new_failures)
    issues["passing node now skipped"].update(n for n in skipped & old.keys() if old[n][0] == "passed")
    issues["skip reason changed"].update(changed)
    closure, pr, nightly = paths
    if not args.closure and "pre-merge" in (old_meta["obligation"], meta["obligation"]):
        notes.append(f"{env}: pre-merge closure: not checked (no closure supplied)")
        if args.kind == "consolidation":
            issues["pre-merge closure not checked"].add(env)
    if old_meta["obligation"] == "pre-merge":
        replacements = {n for n in mapped if mapping[n] in pr}
        missing = closure - (pr & new.keys()) - replacements
        issues["pre-merge node moved to nightly"].update(missing & nightly)
        issues["missing pre-merge closure node"].update(missing - nightly)
    elif args.closure:
        issues["expected pre-merge evidence"].add(env)
    line_counts = [f"{m}: ?" for m in sorted(touched - (old_files.keys() & files.keys()))]
    for module in sorted(touched & old_files.keys() & files.keys()):
        lines = set(old_files[module]["executed_lines"]) - set(files[module]["executed_lines"])
        line_counts.append(f"{module}: {len(lines)}")
        if lines:
            issues["lost covered lines"].add(f"{module}: {sample(lines)}")
    added = new.keys() - old.keys()
    if added:
        notes.append(f"Added nodes in {env} ({len(added)}): {sample(added)}")
    return [env, len(old), len(new), len(passed), len(failed), len(skipped), len(lost),
            len(new_failures), len(changed), ", ".join(line_counts) or "—"]


COMPARE_INPUTS = ("before", "after", "required-envs", "required-modules", "touched-modules",
                  "closure", "pr-path-nodes", "nightly-path-nodes", "mapping")


COMPARE_OPTIONS = (*COMPARE_INPUTS, "report", "commit", "kind", "help")


def locate(argv):
    """Return every value given to each compare option in argv, without exiting.

    Accepts any list of strings. An exact name or a unique abbreviation is read,
    as argparse reads it. An ambiguous or unknown option and a bare option add
    nothing, so they neither stop recovery nor erase an earlier value.
    """
    found = defaultdict(list)
    pending = None
    for token in argv:
        if token == "--":
            break
        if token.startswith("--"):
            name, equals, value = token[2:].partition("=")
            matches = [option for option in COMPARE_OPTIONS if option.startswith(name)]
            if matches:
                pending = matches[0] if len(matches) == 1 else None
                if equals and pending:
                    found[pending].append(value)
                    pending = None
                continue
        # argparse recognizes attached options before treating spaced text as a value.
        if pending and (not token.startswith("-") or token == "-" or " " in token
                        or re.fullmatch(r"-\d+|-\d*\.\d+", token)):
            found[pending].append(token)
        pending = None
    return found


def trail(path):
    """Return every path (Path) met while resolving path (str or Path) one link at a time.

    Accepts any path text. A component that cannot be read as a link is kept as
    it is; after 40 links the rest is appended without following, as in a loop.
    """
    pending, current, met, hops = list((Path.cwd() / path).parts), None, [], 0
    while pending:
        part = pending.pop(0)
        if current is None:
            current = Path(part)
        elif part == "..":
            current = current.parent
        else:
            current = current / part
        met.append(current)
        if hops < 40 and current.is_symlink():
            try:
                link = os.readlink(current)
            except OSError:
                continue
            hops += 1
            # Windows may report an absolute link target with its \\?\ prefix.
            link = Path(re.sub(r"^\\\\\?\\(UNC\\)?", lambda m: "\\\\" if m.group(1) else "", link))
            pending[:0] = link.parts
            current = None if link.is_absolute() else current.parent
    return met


def write_report(args, text):
    """Write UTF-8 text (str) to the compare namespace's report (Path).

    Protect current and repeated input paths (str or Path) from args and
    args.supplied. Optional paths may be absent or None. Protect unlisted
    directories along the report path, including aliases and hard links.
    """
    inputs, unlisted = set(), set()
    supplied = getattr(args, "supplied", None) or {}
    for name in COMPARE_INPUTS:
        values = [*supplied.get(name, []), getattr(args, name.replace("-", "_"), None)]
        paths = {Path(value) for value in values if value is not None}
        inputs.update(paths)
        if name not in ("before", "after"):
            continue
        for path in paths:
            try:
                if not path.is_dir():
                    continue
                inputs.add(path / "selected-shards.json")
                if getattr(args, "kind", None) != "selection":
                    inputs.update(env / filename for env in path.iterdir() if env.is_dir()
                                  for filename in EVIDENCE_FILES)
            except OSError:
                unlisted.add(path)

    # Non-strict realpath keeps the unresolved suffix of a link loop.
    report = Path(os.path.realpath(args.report))
    # A link can enter an evidence directory and a later link can lead out,
    # so every path met while following the links one at a time is checked.
    report_paths = {report, *(trail(args.report) if unlisted else ())}
    exists = report.exists()
    linked = exists and report.stat().st_nlink != 1
    for path in inputs:
        target = Path(os.path.realpath(path))
        if path in unlisted and (linked or any(p.is_relative_to(target) for p in report_paths)):
            raise ValueError(f"--report may overlap unlisted input {path}")
        conflict = target == report
        if exists and not conflict:
            try:
                conflict = report.samefile(path)
            except (FileNotFoundError, NotADirectoryError):
                continue
            except OSError:
                # A distinct path that cannot be compared could still be a hard link.
                conflict = linked
        if conflict:
            raise ValueError(f"--report conflicts with input {path}")
    args.report.write_text(text, encoding="utf-8")


def compare(args):
    issues, notes, rows = defaultdict(set), [], []
    code = 1
    try:
        if not re.fullmatch(r"[0-9a-f]{40}|[0-9a-f]{64}", args.commit):
            raise ValueError("expected a full git commit SHA")
        closure, pr, nightly = (names(p) for p in (args.closure, args.pr_path_nodes, args.nightly_path_nodes))
        if args.kind == "selection":
            if not args.closure or any((args.pr_path_nodes, args.nightly_path_nodes, args.mapping,
                                        args.required_envs, args.required_modules, args.touched_modules)):
                raise ValueError("selection requires shard lists for before, after and closure")
            before, after = (names(p / "selected-shards.json" if p.is_dir() else p)
                             for p in (args.before, args.after))
            if not before:
                issues["empty baseline"].add(str(args.before))
            issues["missing closure shard"].update(closure - after)
            savings = before - after - closure
            notes.append(f"Shards dropped outside the closure (intended saving, {len(savings)}): {sample(savings)}")
        else:
            if args.touched_modules is None:
                raise ValueError(f"--touched-modules is required for {args.kind}")
            paths = (args.closure, args.pr_path_nodes, args.nightly_path_nodes)
            if any(paths) and not all(paths):
                raise ValueError("supply closure, pr-path-nodes and nightly-path-nodes together")
            if bool(args.mapping) != (args.kind == "removal"):
                raise ValueError("--mapping is required exclusively for removal")
            mapping = read_json(args.mapping) if args.mapping else {}
            if not isinstance(mapping, dict) or not string_list(list(mapping.values())) or "" in mapping:
                raise ValueError("expected mapping of node IDs to node IDs")
            required, touched = names(args.required_modules), names(args.touched_modules)
            if not touched:
                notes.append("line check: no touched modules")
            envs = names(args.required_envs)
            for folder in (args.before, args.after):
                envs.update(p.name for p in folder.iterdir() if p.is_dir())
            if not envs:
                issues["empty baseline"].add(str(args.before))
            for env in sorted(envs):
                if env in (".", "..") or Path(env).name != env:
                    raise ValueError(f"invalid environment name {env}")
                local = defaultdict(set)
                try:
                    rows.append(compare_env(args, env, required, touched, mapping, (closure, pr, nightly), local, notes))
                except (OSError, ValueError, KeyError, TypeError, ElementTree.ParseError) as exc:
                    local["invalid input"].add(str(exc))
                    rows.append([env, *(["?"] * 9)])
                    code = 2
                for reason, details in local.items():
                    issues[reason].update(f"{env}: {d}" for d in details)
    except (OSError, ValueError, KeyError, TypeError, ElementTree.ParseError) as exc:
        issues["invalid input"].add(str(exc))
        code = 2
    reasons = sorted(reason for reason, values in issues.items() if values)
    verdict = f"FAIL ({', '.join(reasons)})" if reasons else "PASS"
    lines = [f"Coverage gate at {args.commit[:8]}: {verdict}", ""]
    if args.kind != "selection":
        rows.insert(0, ["Environment", "Nodes before", "Nodes after", "Passed", "Failed", "Skipped",
                        "Lost nodes", "New failures", "Skip-reason changes", "Lost lines per touched module"])
        rows.insert(1, ["---"] * len(rows[0]))
        lines.extend("| " + " | ".join(str(cell).replace("|", "\\|") for cell in row) + " |" for row in rows)
    lines.extend(["", *(f"- {r}: {sample(issues[r])}" for r in reasons), *notes])
    write_report(args, "\n".join(lines).rstrip() + "\n")
    return code if reasons else 0


def main():
    """Parse collect or compare CLI strings. Only error recovery tolerates missing values."""
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="action", required=True)
    run = commands.add_parser("collect")
    run.add_argument("--env", required=True)
    run.add_argument("--out", required=True, type=Path)
    run.add_argument("--overlay", nargs="+", action="extend", default=[], metavar="PATH",
                     help="repository-relative files deliberately overlaid on the base commit")
    run.add_argument("--obligation", choices=["pre-merge", "daily"], default="pre-merge")
    run.add_argument("pytest", nargs=argparse.REMAINDER)
    diff = commands.add_parser("compare")
    for name in (*COMPARE_INPUTS, "report"):
        diff.add_argument("--" + name, type=Path, required=name in ("before", "after", "report"))
    diff.add_argument("--commit", required=True)
    diff.add_argument("--kind", choices=["selection", "consolidation", "removal"], required=True)
    try:
        args = parser.parse_args()
    except SystemExit as exc:
        # Replace a previous verdict even if argparse rejects the comparison.
        if exc.code == 2 and sys.argv[1:2] == ["compare"]:
            found = locate(sys.argv[2:])
            known = argparse.Namespace(supplied=found, report=Path(found["report"][-1]) if found["report"] else None,
                                       commit=(found["commit"] or ["unknown"])[-1],
                                       kind=(found["kind"] or [None])[-1])
            if known.report:
                try:
                    write_report(known, f"Coverage gate at {known.commit[:8]}: FAIL (invalid usage)\n")
                except (OSError, ValueError) as error:
                    parser.exit(2, f"{error}\n")
        raise
    if args.action == "compare":
        args.supplied = locate(sys.argv[2:])
    try:
        return collect(args) if args.action == "collect" else compare(args)
    except (ValueError, OSError, subprocess.CalledProcessError) as exc:
        parser.exit(2, f"{exc}\n")


if __name__ == "__main__":
    sys.exit(main())
