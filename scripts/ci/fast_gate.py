#!/usr/bin/env python3
"""Select and run the tests for a pull request or compare gate verdicts.

The required PR check uses ``select --pr`` followed by ``run --enforce``.

``select``  lists the changed paths (fork point to head, as the detector does
            for a pull request) and maps each one to test files through
            ``tests/OWNERS.toml``:

            * a changed test file selects itself;
            * a change under a source unit selects the test files that import
              the unit. On a PR, keep the tests that read the changed module
              and the unit's path audits. With no exact match keep the whole unit;
            * any other path, and a source path with no unit in the file, falls
              back to every test file of the domains the detector gives it
              (``scripts/ci/detect_touched_domains.py``), which for source is the
              full matrix;
            * a path the detector routes to no domain selects nothing.

            With ``--pr`` (the required pull request gate) the selection is
            kept small so the check finishes in a few minutes:

            * a new test file not yet in OWNERS.toml selects itself;
            * a path that would fall back to whole domains (packaging,
              conftest, CI files, documents, source no test imports) selects
              nothing beyond the smoke set and is left to the nightly full run;
            * an unchanged test file that took longer than ``--slow-seconds``
              in the last full run (``scripts/ci/test_durations.json``) is
              left to the nightly full run;
            * a CI change adds the CI harness tests
              (``scripts/ci/ci_harness_tests.txt``), under a higher time limit;
            * a changed file outside ``src/`` that at most ``NAMED_MAX``
              test files name (a demo or script a test loads by path, a data
              table it reads) selects those test files; a changed path that a
              committed ``manifest.json`` pins selects the test files that
              name the manifest's folder (a report that pins source digests);
            * a changed atlas, or a file an atlas fingerprint hashes, adds the
              tests that fail on a stale atlas (``ATLAS_TESTS``), however slow;
            * a changed file that a registered workflow reads when it runs
              (``scripts/ci/workflow_sources.json``, recorded by
              ``scripts/ci/workflow_sources.py generate``) adds that workflow's
              reference test node, and a file an atlas's evaluation reads adds
              that atlas's status check node, and a file a page generator of
              ``scripts/check_generated_html.py`` reads rebuilds that page only
              and compares it (``run``). The nodes run in parallel over
              the pytest-xdist workers. Above ``WORKFLOW_MAX`` workflows a fixed
              sample of ``WORKFLOW_MAX`` runs, and the selection says so;
            * a changed file that a committed record pins by path (the
              implementation-map families, the production and NDE agent packs,
              the riser input register and report revisions; ``pinned_nodes``)
              adds the test nodes that check that record (PRO-154);
            * a change under a prefix of ``FOLDER_ROUTES`` adds every test
              file of that test folder (a module report and the tests that
              check its numbers, #9673);
            * the smoke set (``scripts/ci/smoke_tests.txt``) and the
              repository-wide contract tests
              (``scripts/ci/repo_contract_tests.txt``) are always added. The
              contracts read the whole tree, so any change can break them and
              no import points from the change to the test. Their tests marked
              ``slow`` run as well (``whole`` in the selection).

``run``     runs the selected files and records the outcome and the time it
            took. Files are grouped by the extras their nightly shard installs,
            with one pytest invocation per group. On PRs, groups and files
            start in descending order of recorded runtime. With ``--workers``,
            pytest-xdist spreads repository contracts and workflow nodes by
            test and other groups by file.
            Files in ``scripts/ci/serial_tests.txt`` watch folders that other tests
            write to and run alone.

``agree``   records the fast gate's verdict beside the domain matrix's verdict
            for the same head, as JSON and as a job summary.
"""

from __future__ import annotations

import argparse
import ast
from functools import lru_cache
import hashlib
import json
import math
import os
from pathlib import Path
import re
from statistics import median
import subprocess
import sys
import time
import tomllib
from uuid import uuid4
import xml.etree.ElementTree as ET

ROOT = Path(__file__).resolve().parents[2]
DURATIONS = ROOT / "scripts/ci/test_durations.json"
sys.path.insert(0, str(ROOT))
sys.path.insert(0, str(ROOT / "src"))
sys.path.insert(0, str(ROOT / "scripts/ci"))

from digitalmodel.workflow_registry import REGISTRY as ATLAS_REGISTRY, load_registry  # noqa: E402
import aggregate_verdict  # noqa: E402
import detect_touched_domains as detector  # noqa: E402
from generate_owners import OUTPUT as OWNERS_PATH, expand, unit_of  # noqa: E402

TEST_NAME = re.compile(r"(?:^|/)(?:test_[^/]*|[^/]*_test)\.py$")
# The one test that needs the Node formatter (SOURCE_LOCATORS_PRETTIER).
NODE_TESTS = {"tests/docs/test_source_locators.py"}
# Tests that print a report to PDF in a browser; the workflow opens it once before them.
BROWSER_TESTS = "tests/report_pack/"
# Shards whose tests need the Gmsh runtime libraries.
GMSH_SHARDS = {"solver-smoke", "specialized"}
# Wall seconds of the per-runner set-up steps of pr-fast.yml: medians of 160 PR
# runner jobs on 31 Dec 2026 ("Fetch the history of main", "Install Gmsh runtime
# libraries", "Open the browser once before the report tests"). The runner splits
# files by nightly file time, which pytest-xdist spreads over the runner's cores
# (4 on a hosted Linux runner), so one wall second costs SETUP_WORKERS file seconds.
SETUP_SECONDS = {"history": 22.0, "gmsh": 8.0, "browser": 29.0}
SETUP_WORKERS = 4
SERIAL_MAX_FILES = 8  # run up to this many selected files in one process
CI_PATHS = (".github/", "scripts/ci/", "tests/DOMAINS.md", "tests/OWNERS.toml", ".claude/quality-gates.yaml")
LISTED = 200  # paths listed in the JSON record; counts are always complete
PR_MARKERS = "not slow"  # existing slow marks remain independent of the nightly budget
PR_TIMEOUT_SECONDS = 60  # per test; a hung test fails instead of holding the runner
NAMED_MAX = 5  # a file name more test files share is too common to select by

# An atlas stores a fingerprint of its basis: the registry's parametric block, the
# input template and the source files refresh.py lists. A basis change without a
# rebuild makes the atlas stale, and these tests fail on it.
ATLAS_ROWS = ATLAS_REGISTRY.removesuffix(".yaml") + "/"
REGISTRY_LOADER = "src/digitalmodel/workflow_registry.py"
ATLAS_REFRESH = "src/digitalmodel/parametric/refresh.py"
# test_atlas_provenance_entries.py: a new atlas needs its provenance entry (#5385).
# test_fast_gate_workflows.py: a registry change needs its workflow_sources.json entry (#5451).
ATLAS_TESTS = (
    "tests/parametric/test_atlas_coverage.py",
    "tests/parametric/test_atlas_provenance_entries.py",
    "tests/scripts/test_fast_gate_workflows.py",
    "tests/workflows/test_durable_workflows.py",
    "tests/workflows/test_registry_versioning.py",
)


# Registered workflows and atlases: the source files each reads when it runs, recorded
# by running it (scripts/ci/workflow_sources.py). #5441 and #5446 changed results that
# three workflows pin, outside the workflow folder, and the gate ran none of them (#5451).
WORKFLOW_SOURCES = "scripts/ci/workflow_sources.json"
WORKFLOW_TEST = "tests/workflows/test_durable_workflows.py::test_workflow_registry"
ATLAS_STATUS_TEST = "tests/parametric/test_atlas_status.py::test_atlas_matches_its_sources"
# About 1 s each over 4 workers keeps the gate inside its limit. Above this many
# affected workflows, the same fixed sample runs every time (sorted by sha256 of the id).
WORKFLOW_MAX = 24


def recorded_runs(changed: list[str], root: Path = ROOT, limit: int = WORKFLOW_MAX) -> dict:
    """Reference test nodes of the workflows and atlases whose recorded sources changed.

    Returns ``nodes`` (pytest node ids), ``atlases`` (ids), ``pages`` (generators),
    ``reasons`` (per changed path) and
    ``sampled`` (None, or the affected and run counts when above ``limit``)."""
    import hashlib

    path = root / WORKFLOW_SOURCES
    if not path.is_file():
        if root == ROOT:
            raise FileNotFoundError(path)
        return {"nodes": [], "pages": [], "atlases": [], "reasons": {}, "sampled": None}
    record = json.loads(path.read_text(encoding="utf-8"))
    # Traces capture imported source. The registry also owns non-Python
    # inputs, prerequisites, explicit command arguments and published files.
    from scripts.check_generated_html import GENERATORS

    dependencies = {key: set(files) for key, files in record.get("pages", {}).items()}
    for entry in GENERATORS:
        dependencies.setdefault(entry.script, set()).update((
            *entry.inputs, *entry.outputs, *entry.prerequisites, *entry.arguments,
            WORKFLOW_SOURCES, "scripts/check_generated_html.py", "scripts/generated_html_ownership.py",
        ))
    directories = {script: tuple(path for path in files if path.endswith("/"))
                   for script, files in dependencies.items()}
    workflows: set[str] = set()
    atlases: set[str] = set()
    pages: set[str] = set()
    reasons: dict[str, str] = {}
    for raw in changed:
        changed_path = detector.normalize_root(raw)
        hit_w = sorted(wid for wid, files in record.get("workflows", {}).items() if changed_path in files)
        hit_a = sorted(wid for wid, files in record.get("atlases", {}).items() if changed_path in files)
        hit_p = {script for script, files in dependencies.items()
                 if changed_path in files or changed_path == script
                 or changed_path.startswith(directories[script])}
        for entry in GENERATORS:
            if entry.output_glob and Path(changed_path).match(entry.output_glob):
                hit_p.add(entry.script)
        if not hit_p and changed_path.startswith(("scripts/capabilities/", "assets/logo/")):
            hit_p.update(entry.script for entry in GENERATORS)
        if hit_w or hit_a or hit_p:
            workflows.update(hit_w)
            atlases.update(hit_a)
            pages.update(hit_p)
            reasons[changed_path] = (f"read by {len(hit_w)} registered workflows, {len(hit_a)} atlases "
                                     f"and {len(hit_p)} page generators when they run")
    sampled = None
    run = sorted(workflows)
    if len(run) > limit:
        run = sorted(sorted(run, key=lambda wid: hashlib.sha256(wid.encode()).hexdigest())[:limit])
        sampled = {"affected": len(workflows), "run": limit}
    nodes = [f"{WORKFLOW_TEST}[{wid}]" for wid in run]
    nodes += [f"{ATLAS_STATUS_TEST}[{wid}]" for wid in sorted(atlases)]
    return {"nodes": nodes, "pages": sorted(pages), "atlases": sorted(atlases),
            "reasons": reasons, "sampled": sampled}


# Committed records that pin source or data files by path, read by a test without an import
# (PRO-154): the domain checks failed on main for three of them after #5400 and #5446 moved
# lines and rows, and no pull request ran them. A changed path a record pins selects only the
# test nodes that check that record, so the gate stays inside its limit.
FAMILY_TEST = "tests/docs/test_implementation_map_families.py"
FAMILY_NODE = FAMILY_TEST + "::test_supplement_has_current_evidence_and_bounded_claims[{}]"
IMPLEMENTATION_MAP = "docs/registry/implementation-map.yaml"
PACK_TEST = "tests/docs/test_production_nde_agent_packs.py"
PACK_NODE = PACK_TEST + "::test_pack_public_functions_and_locators[{}]"
REPORT_REVISION_NODE = (
    "tests/reporting/test_module_report_revisions_on_main.py::test_report_revisions_survive_squash"
)
REGISTER_BUILDER = "scripts/riser_capability/build_database_register.py"
REGISTER_RECORD = "docs/domains/risers/riser-input-database-register.json"
REGISTER_NODES = (
    "tests/riser_capability/test_database_register.py::test_counts_and_provenance_match_independent_sources",
    "tests/riser_capability/test_database_register.py::test_deterministic_generation_and_read_only_check",
)


def _literal_assignment(path: Path, name: str):
    """The literal value assigned to ``name`` at module level, or None."""
    import ast

    try:
        tree = ast.parse(path.read_text(encoding="utf-8"))
    except (OSError, SyntaxError):
        return None
    for node in tree.body:
        if isinstance(node, ast.Assign) and any(getattr(t, "id", None) == name for t in node.targets):
            try:
                return ast.literal_eval(node.value)
            except ValueError:
                return None
    return None


@lru_cache(maxsize=1)
def _family_pins(text: str, members: frozenset[str]) -> tuple[tuple[str, str], ...]:
    """Share the selected paths across gate cases using the same implementation map."""
    import yaml

    loader = getattr(yaml, "CSafeLoader", yaml.SafeLoader)
    document = yaml.load(text, Loader=loader) or {}
    return tuple(
        (entry["path"], FAMILY_NODE.format(family["id"]))
        for family in document.get("families", []) if family.get("id") in members
        for entry in family.get("implementations", []) if "path" in entry
    )


def pinned_nodes(changed: list[str], root: Path = ROOT) -> dict:
    """Test nodes of the committed records that pin a changed path (see the table above).

    Returns ``nodes`` and ``reasons`` (per changed path)."""
    paths = {detector.normalize_root(raw) for raw in changed}
    hits: dict[str, set[str]] = {}
    members = _literal_assignment(root / FAMILY_TEST, "MEMBERS") or {}
    map_path = root / IMPLEMENTATION_MAP
    if members and map_path.is_file():
        for path, node in _family_pins(map_path.read_text(encoding="utf-8"), frozenset(members)):
            if path in paths:
                hits.setdefault(path, set()).add(node)
    packs = _literal_assignment(root / PACK_TEST, "PACKAGES") or ()
    for path in paths:
        if (path.startswith("docs/reports/modules/") and path.endswith("/manifest.json")
                or path.startswith("docs/audits/") and path.endswith(".json")):
            hits.setdefault(path, set()).add(REPORT_REVISION_NODE)
        for package in packs:
            if path.startswith(f"src/digitalmodel/{package}/"):
                hits.setdefault(path, set()).add(PACK_NODE.format(package))
    register = root / REGISTER_RECORD
    rows = json.loads(register.read_text(encoding="utf-8")).get("rows", []) if register.is_file() else []
    register_paths = {row["path"] for row in rows if isinstance(row, dict) and row.get("path")}
    for path in paths & (register_paths | {REGISTER_BUILDER}):
        hits.setdefault(path, set()).update(REGISTER_NODES)
    return {
        "nodes": sorted(set().union(*hits.values())) if hits else [],
        "reasons": {path: f"pinned by a committed record: {len(nodes)} check nodes"
                    for path, nodes in sorted(hits.items())},
    }


def load_owners(text: str) -> dict:
    owners = tomllib.loads(text)
    if owners.get("version") != 1:
        raise ValueError("unsupported OWNERS.toml version")
    return owners


def source_unit(path: str, sources: dict) -> str | None:
    """The unit in OWNERS.toml for a source path, or None when it has no row.

    A data file in a folder no module imports (``x/data/table.yml``) is read by
    the package around it, so it takes the package folder's row. A Python file
    with no row of its own has no static importer and falls back."""
    unit = unit_of(path)
    if unit in sources:
        return unit
    package = "/".join(path.split("/")[:3]) + "/"
    if not path.endswith(".py") and unit != package and package in sources:
        return package
    return None


def select(changed: list[str], owners: dict, domains: list[detector.Domain], root: Path = ROOT,
           pr: bool = False) -> dict:
    """Map changed paths to test files. Every path gets a recorded reason.

    ``pr`` is the pull request gate: whole-domain fallbacks are deferred to the
    nightly full run, and a new test file selects itself."""
    if pr:
        aggregate_verdict.validate_paths(changed)
    shards = {name: set(entry["tests"]) for name, entry in owners["shards"].items()}
    universe = set().union(*shards.values()) if shards else set()
    sources = owners.get("sources", {})
    selected: set[str] = set()
    reasons: dict[str, str] = {}
    fallback: dict[str, list[str]] = {}

    def domain_fallback(path: str, why: str) -> None:
        names = [domain.name for domain in detector.touched_domains([path], domains)]
        if not names:
            reasons[path] = UNROUTED
            return
        if pr:
            reasons[path] = f"{why}: smoke set only; the nightly full run covers it"
            return
        missing = [name for name in names if name not in shards]
        if missing:
            # A domain without a row cannot be expanded; select everything.
            names = sorted(shards)
        for name in names:
            selected.update(shards[name])
        fallback[path] = names
        reasons[path] = f"{why}: every test file of {', '.join(names)}"

    for raw in changed:
        path = detector.normalize_root(raw)
        if detector.is_no_domain_path(path):
            reasons[path] = "routed outside the domain matrix"
        elif path in universe:
            selected.add(path)
            reasons[path] = "changed test file"
        elif path.startswith("tests/") and TEST_NAME.search(path) and not (root / path).exists():
            reasons[path] = "deleted test file"
        elif pr and path.startswith("tests/") and TEST_NAME.search(path):
            selected.add(path)
            reasons[path] = "changed test file (not yet in OWNERS.toml)"
        elif path.startswith("src/digitalmodel/") and detector.package_document_domains(path, domains) is None:
            unit = source_unit(path, sources)
            if unit is None:
                domain_fallback(path, "source path with no unit in OWNERS.toml")
            else:
                readers = owners.get("module_readers", {}).get(path) if pr else None
                if readers:
                    # The fresh index already includes indirect imports and
                    # folder audits. Sibling modules share a domain but need
                    # their own readers only when they also change.
                    found = readers
                    reason = f"module readers and path audits in {unit}"
                else:
                    found = expand(sources[unit]["tests"], universe)
                    reason = f"source unit {unit}"
                selected.update(found)
                reasons[path] = f"{reason}: {len(found)} test files"
        else:
            domain_fallback(path, "path with no OWNERS.toml row")

    return {
        "changed": sorted(reasons),
        "reasons": reasons,
        "fallback": fallback,
        **needs(selected, owners),
    }


def needs(selected: set[str], owners: dict) -> dict:
    """The selection with the shards it touches and what those shards install."""
    shards = {name: set(entry["tests"]) for name, entry in owners["shards"].items()}
    files = {path.partition("::")[0] for path in selected}  # a node id counts as its file
    involved = sorted(name for name, tests in shards.items() if tests & files)
    extras = sorted({extra for name in involved for extra in owners["shards"][name].get("extras", [])})
    return {
        "selected": sorted(selected),
        "shards": involved,
        "extras": extras,
        "node": bool(NODE_TESTS & files),
        "gmsh": bool(GMSH_SHARDS & set(involved)),
        "browser": any(path.startswith(BROWSER_TESTS) for path in selected),
    }


def setup_needs(selected: list[str], owners: dict, root: Path = ROOT) -> dict[str, tuple[set[str], float]]:
    """The files that need each per-runner set-up step, with its cost in file seconds.

    The same tests as the ``history``, ``gmsh`` and ``browser`` outputs of a runner."""
    files = sorted({test.partition("::")[0] for test in selected})
    # Code that uses a reader names it, so only files whose text does are parsed.
    named = [path for path in files if (root / path).is_file() and any(map(
        (root / path).read_text(encoding="utf-8", errors="replace").__contains__, HISTORY_READERS))]
    gmsh = {path for name in GMSH_SHARDS for path in owners["shards"].get(name, {}).get("tests", [])}
    kinds = {
        "history": {path for path in named if needs_history([path], root)},
        "gmsh": gmsh.intersection(files),
        "browser": {path for path in files if path.startswith(BROWSER_TESTS)},
    }
    return {kind: (kinds[kind], seconds * SETUP_WORKERS) for kind, seconds in SETUP_SECONDS.items()}


def split_tests(selected: list[str], durations: dict[str, float], runner_count: int = 2,
                setup: dict[str, tuple[set[str], float]] | None = None) -> tuple[set[str], ...]:
    """Assign longest files first, keeping all node IDs of a file on one runner.

    ``setup`` maps a set-up step to the files that need it and its cost. A runner
    pays a step's cost once, before its first file that needs it. Files that need
    the same steps move as one bundle when the bundle with its set-up is no longer
    than the shortest possible slowest runner: an even share of the work, or the
    longest file with its set-up (a bundle on that limit counts as within it); otherwise
    they go one by one and each runner counts the steps it has not yet paid.
    The split whose slowest runner finishes first, set-up included, is kept; on
    a tie, the one that counts set-up. Within a split, ties go to the runner with
    fewer files, then the lower runner number."""
    if runner_count < 1:
        raise ValueError("runner_count must be positive")
    setup = setup or {}
    by_file: dict[str, set[str]] = {}
    for test in selected:
        by_file.setdefault(test.partition("::")[0], set()).add(test)

    # Estimate untimed files from this selection. With no measurements, balance by count.
    known = [durations[path] for path in by_file if durations.get(path, 0) > 0]
    fallback = median(known) if known else 0
    costs = {path: durations.get(path, fallback) for path in by_file}
    steps = {path: frozenset(kind for kind, (files, _) in setup.items() if path in files) for path in by_file}
    aware, slowest = assign_files(costs, steps, setup, runner_count, bundle=True)
    if setup:
        plain, _ = assign_files(costs, {path: frozenset() for path in costs}, {}, runner_count, bundle=False)
        charged = max(sum(costs[path] for path in part) +
                      sum(setup[kind][1] for kind in set().union(*(steps[path] for path in part)))
                      for part in plain)
        if charged < slowest and not math.isclose(charged, slowest, rel_tol=1e-9):
            aware = plain
    return tuple({test for path in part for test in by_file[path]} for part in aware)


def assign_files(costs: dict[str, float], steps: dict[str, frozenset], setup: dict[str, tuple[set[str], float]],
                 runner_count: int, bundle: bool) -> tuple[list[set[str]], float]:
    """Files per runner, longest first, and the slowest runner's file seconds."""
    # No split finishes before an even share or before its longest file with its set-up.
    used = set().union(*steps.values())
    share = max([(sum(costs.values()) + sum(setup[kind][1] for kind in used)) / runner_count,
                 *(costs[path] + sum(setup[kind][1] for kind in steps[path]) for path in costs)])
    groups: dict[frozenset, list[str]] = {}
    for path in costs:
        groups.setdefault(steps[path], []).append(path)
    items = []  # (files, file seconds, set-up steps)
    for kinds, paths in groups.items():
        whole = sum(costs[path] for path in paths) + sum(setup[kind][1] for kind in kinds)
        if bundle and kinds and (whole < share or math.isclose(whole, share, rel_tol=1e-9)):
            items.append((sorted(paths), sum(costs[path] for path in paths), kinds))
        else:
            items.extend(([path], costs[path], kinds) for path in paths)
    runners: list[set[str]] = [set() for _ in range(runner_count)]
    seconds = [0.0] * runner_count
    counts = [0] * runner_count
    paid: list[set[str]] = [set() for _ in range(runner_count)]

    def finish(i: int, cost: float, kinds: frozenset) -> float:
        return seconds[i] + cost + sum(setup[kind][1] for kind in kinds - paid[i])

    alone = {kinds: sum(setup[kind][1] for kind in kinds) for kinds in groups}
    for paths, cost, kinds in sorted(items, key=lambda item: (-(item[1] + alone[item[2]]), item[0])):
        index = min(range(runner_count), key=lambda i: (finish(i, cost, kinds), counts[i]))
        seconds[index] = finish(index, cost, kinds)
        runners[index].update(paths)
        paid[index] |= kinds
        counts[index] += len(paths)
    return runners, max(seconds)


def run_groups(selected: list[str], owners: dict, serial: list[str],
               whole: list[str] = (), durations: dict[str, float] | None = None) -> list[dict]:
    """Group the selected files by extras and isolation, longest first.

    A file in two shards takes the larger set, where fewer of its tests skip.
    Each serial file gets a separate invocation. Files in ``whole`` run in
    their own group with their slow tests."""
    extras_of: dict[str, tuple[str, ...]] = {}
    for entry in owners["shards"].values():
        extras = tuple(sorted({"test", *entry.get("extras", [])}))
        for path in entry["tests"]:
            if len(extras) > len(extras_of.get(path, ())):
                extras_of[path] = extras
    groups: dict[tuple, list[str]] = {}
    for path in sorted(selected):
        # A node id (file::test[param]) runs in a group of nodes, spread test by test.
        file, node = path.partition("::")[0], "::" in path
        extras = extras_of.get(file, ("test",))
        isolated = path if path in serial else ""
        groups.setdefault((len(extras), extras, isolated, path in whole, node), []).append(path)
    ordered = [
        {"extras": list(extras), "serial": bool(alone), "tests": tests,
         **({"whole": True} if entire else {}), **({"nodes": True} if node else {})}
        for (_, extras, alone, entire, node), tests in sorted(groups.items())
    ]
    if durations:
        def cost(test: str) -> float:
            return durations.get(test.partition("::")[0], 0.0)

        def total(group: dict) -> float:
            # Count a file once even when several nodes are selected.
            files = dict.fromkeys(test.partition("::")[0] for test in group["tests"])
            return sum(durations.get(path, 0.0) for path in files)

        for group in ordered:
            group["tests"].sort(key=cost, reverse=True)
        ordered.sort(key=total, reverse=True)
    return ordered


def trim_for_pr(result: dict, changed: list[str], owners: dict, durations: dict[str, float],
                always: list[str], slow_seconds: float, root: Path = ROOT) -> dict:
    """Leave slow unchanged test files to the nightly run and add the files every run needs."""
    touched = {detector.normalize_root(path) for path in changed}
    selected = set(result["selected"])
    deferred = sorted(path for path in selected
                      if durations.get(path, 0.0) > slow_seconds and path not in touched)
    selected.difference_update(deferred)
    selected.update(path for path in always if (root / path).is_file())
    return {**result, **needs(selected, owners), "deferred_slow": deferred}


def _grep_tests(needles: list[str], root: Path, *, manifests: bool = False) -> set[str]:
    """Search only the tracked files that can contribute to selection."""
    if not needles:
        return set()
    command = ["git", "grep", "-l", "-F", "-I"]
    for needle in needles:
        command += ["-e", needle]
    paths = ([":(glob)**/manifest.json"] if manifests else
             [":(glob)tests/**/test_*.py", ":(glob)tests/**/*_test.py"])
    if not root.is_dir():
        return set()
    found = subprocess.run([*command, "-z", "--", *paths], cwd=root, capture_output=True, text=True)
    if found.returncode != 1:  # 1 is the normal no-match result
        found.check_returncode()
    return set(found.stdout.rstrip("\0").split("\0")) if found.stdout else set()


def named_tests(changed: list[str], root: Path = ROOT) -> dict[str, list[str]]:
    """Test files that read a changed file by path, which no import shows.

    * A changed file outside ``src/`` and ``tests/`` (a demo or script a test
      loads by path, a data table it opens) selects the test files that name its
      file name, when at most ``NAMED_MAX`` of them do.
    * A changed path that a committed ``manifest.json`` names (a report pinning
      source digests) selects the test files that name the manifest's folder."""
    found: dict[str, set[str]] = {}
    paths = [detector.normalize_root(path) for path in changed]
    paths = [path for path in paths if not (path.startswith("tests/") and TEST_NAME.search(path))
             and not path.startswith("changelog.d/")]
    for path in paths:
        if path.startswith("src/"):
            continue
        tests = {test for test in _grep_tests([Path(path).name], root) if TEST_NAME.search(test)}
        if 0 < len(tests) <= NAMED_MAX:
            found.setdefault(path, set()).update(tests)
    for path in (path for path in paths if "/" in path):
        # A manifest holds the path as a JSON string, so "a/README.md" does not match "x/a/README.md".
        # A root file is left out: manifests name their own artifacts by bare file name.
        manifests = {name for name in _grep_tests([f'"{path}"'], root, manifests=True)
                     if not name.startswith("tests/")}
        folders = sorted({Path(name).parent.as_posix() for name in manifests})
        tests = {test for test in _grep_tests(folders, root) if TEST_NAME.search(test)}
        if tests:
            found.setdefault(path, set()).update(tests)
    return {path: sorted(tests) for path, tests in sorted(found.items())}


def atlas_basis(root: Path = ROOT) -> set[str]:
    """Files whose change can make a committed atlas stale.

    Read ``SOURCE_FILES`` from refresh.py without importing the atlas dependencies."""
    tree = ast.parse((root / ATLAS_REFRESH).read_text(encoding="utf-8"))
    (table,) = [node.value for node in tree.body
                if isinstance(node, ast.AnnAssign) and getattr(node.target, "id", "") == "SOURCE_FILES"]
    # Only the recorded paths are needed, so a sparse checkout is enough.
    rows = load_registry(root / ATLAS_REGISTRY, check_files=False)["workflows"]
    return {ATLAS_REGISTRY, REGISTRY_LOADER, ATLAS_REFRESH,
            *(path for paths in ast.literal_eval(table).values() for path in paths),
            *(row["input"] for row in rows if row.get("parametric"))}


# Modules whose tests read blobs or commits older than the two-commit PR checkout.
# check_reviewed_revision (scripts/reports/module_report_kit.py) reads the commit a
# module report names as its reviewed revision (#5933). check_report_revisions
# needs the history of origin/main even if the PR checkout holds the pin.
# inventory_at_commit (tests/solvers/orcaflex/test_duplicate_sets_doc_7600.py)
# scans the commit DUPLICATE_SETS.md names (#7637).
HISTORY_READERS = (
    "legacy_evidence", "historical_provenance", "check_reviewed_revision",
    "inventory_at_commit", "check_report_revisions",
)


def code_names(source: str) -> set[str] | None:
    """Module, import and attribute names a Python source uses; None if it does not parse.

    Comments, docstrings, strings and the names of defined functions are left out."""
    try:
        tree = ast.parse(source)
    except (SyntaxError, ValueError):
        return None
    names: set[str] = set()
    for node in ast.walk(tree):
        if isinstance(node, ast.Name):
            names.add(node.id)
        elif isinstance(node, ast.Attribute):
            names.add(node.attr)
        elif isinstance(node, ast.alias):
            names.update(node.name.split("."))
        elif isinstance(node, ast.ImportFrom) and node.module:
            names.update(node.module.split("."))
    return names


def needs_history(selected: list[str], root: Path = ROOT) -> bool:
    """True when a selected test reads evidence at an earlier commit of main.

    The pull request checkout holds two commits; those tests need the history.
    Both evidence readers count: ``legacy_evidence`` and ``historical_provenance``,
    whose check of atlases/historical-provenance.json reads retained blobs.
    A test counts when its code imports or calls a reader; a mention in a
    comment, docstring or string does not (#5509). A file that does not parse
    counts when its text names a reader."""
    files = {test.partition("::")[0] for test in selected}
    for path in files:
        if not (root / path).is_file():
            continue
        text = (root / path).read_text(encoding="utf-8", errors="replace")
        names = code_names(text)
        if names is None:
            if any(reader in text for reader in HISTORY_READERS):
                return True
        elif names.intersection(HISTORY_READERS):
            return True
    return False


def read_list(path: Path) -> list[str]:
    """Non-blank, non-comment lines of a text file."""
    lines = path.read_text(encoding="utf-8").splitlines()
    return [line.strip() for line in lines if line.strip() and not line.lstrip().startswith("#")]


def git(*args: str) -> str:
    return subprocess.run(["git", *args], check=True, capture_output=True, text=True).stdout


def changed_files(base: str, head: str) -> list[str]:
    start = git("merge-base", base, head).strip()
    return [path for path in git("diff", "--name-only", "--no-renames", "-z", start, head).split("\0") if path]


def read_owners(root: Path, changed: list[str]) -> tuple[dict, bool]:
    """Read fresh ownership and module readers without persisting PR-specific data."""
    from generate_owners import generate_with_readers, shard_header, shard_tests

    committed = root / OWNERS_PATH
    saved = committed.read_text(encoding="utf-8") if committed.is_file() else ""
    paths = set(map(detector.normalize_root, changed))
    gates = None
    if paths and not any(path.startswith("src/digitalmodel/") for path in paths):
        # Only source changes consult the import graph. A different shard
        # table already proves the snapshot stale. If it matches, still check
        # the source rows before reporting that the snapshot is current.
        gates = shard_tests(root)
        header = shard_header(gates)
        if not saved.startswith(header):
            return load_owners(header), False
    fresh, readers = generate_with_readers(root, paths, gates=gates)
    current = saved == fresh
    return {**load_owners(fresh), "module_readers": readers}, current


def write_outputs(values: dict) -> None:
    target = os.environ.get("GITHUB_OUTPUT")
    if not target:
        return
    with open(target, "a", encoding="utf-8") as handle:
        for key, value in values.items():
            handle.write(f"{key}={value}\n")


# A test folder that a change under these prefixes selects whole, new files included.
# tests/well_access holds the numbers the well_access module report publishes, and no
# import points from the report to the tests (#9673).
FOLDER_ROUTES = {
    "tests/well_access/": ("src/digitalmodel/well_access/", "docs/reports/modules/well_access/"),
}


def folder_tests(changed: list[str], root: Path = ROOT) -> set[str]:
    """Test files of each FOLDER_ROUTES folder that a changed path routes to."""
    return {path.relative_to(root).as_posix()
            for folder, prefixes in FOLDER_ROUTES.items()
            if any(detector.normalize_root(raw).startswith(prefixes) for raw in changed)
            for path in sorted((root / folder).rglob("*.py"))
            if TEST_NAME.search(path.relative_to(root).as_posix())}


def publication_tests(changed: list[str], pages: list[str]) -> set[str]:
    """These checks read inputs outside their own package or test directory."""
    routes = {
        # pinned_nodes handles the records' individual source files.
        FAMILY_TEST: ("docs/registry/implementation-map", "scripts/generate_implementation_map.py"),
        "tests/riser_capability/test_database_register.py": (
            REGISTER_RECORD, "config/pipe/", "docs/domains/orcaflex/library/", "scripts/riser_capability/"),
        "tests/riser_capability/test_drilling_riser_worked_configurations.py": (
            "data/riser", "examples/workflows/riser-worked-configurations/", "scripts/riser_capability/",
            "src/digitalmodel/drilling_riser/", "docs/domains/risers/", "docs/domains/orcaflex/library/"),
        "tests/common/test_exact_limit_risers_moorings.py": (
            "docs/domains/orcaflex/templates/", "src/digitalmodel/solvers/orcaflex/calm",
            "tests/solvers/orcaflex/fixtures/"),
        "tests/asset_integrity/test_pipeline_ffs_assessment.py": (
            "scripts/reporting/build_pipeline_ffs_report.py",),
        "tests/capabilities/test_onepager_html.py": ("scripts/capabilities/build_onepagers.py",
                                                   "docs/capability-map/capability-cards.json"),
    }
    return {test for test, prefixes in routes.items()
            if any(path.startswith(prefixes) for path in changed + pages)}


UNROUTED = "no domain owns this path"


def unrouted(reasons: dict[str, str]) -> list[str]:
    """Test-relevant changed paths that select no test (issue #3346).

    A path keeps the bare reason ``UNROUTED`` only when nothing else (a test
    that names it, a recorded run, a pinned record) selected tests for it.
    The required "Domain test aggregate" check fails on any such path."""
    return sorted(path for path, reason in reasons.items()
                  if reason == UNROUTED and aggregate_verdict.test_relevant([path]))


def command_select(args: argparse.Namespace) -> int:
    """Select from the CLI base and head Git refs and write a fresh selection."""
    domains = detector.parse_domains(ROOT / "tests/DOMAINS.md")
    changed = changed_files(args.base, args.head)
    owners, current = read_owners(ROOT, changed if args.pr else [])
    durations = {}
    result = select(changed, owners, domains, pr=args.pr)
    if args.pr:
        durations = json.loads(args.durations.read_text(encoding="utf-8")) if args.durations.is_file() else {}
        always = [*read_list(args.smoke), *read_list(args.contracts)]
        if any(detector.normalize_root(path).startswith(CI_PATHS) for path in changed):
            always += [path for path in read_list(args.harness)
                       if durations.get(path, 0.0) <= args.harness_slow_seconds]
        basis = atlas_basis()
        for path in map(detector.normalize_root, changed):
            if path in basis or path.startswith(("atlases/", ATLAS_ROWS)):
                always += ATLAS_TESTS
                result["reasons"][path] = f"{result['reasons'][path]}; atlas basis: {len(ATLAS_TESTS)} atlas tests"
        named = named_tests(changed)
        result["selected"] = sorted(set(result["selected"]).union(*named.values()))
        runs = recorded_runs(changed)
        publications = publication_tests(changed, runs["pages"]) | folder_tests(changed)
        always.extend(sorted(publications))
        result = trim_for_pr(result, changed, owners, durations, always, args.slow_seconds)
        # A reader deferred to nightly cannot cover a path on this pull request.
        selected = set(result["selected"])
        for path, tests in named.items():
            readers = selected.intersection(tests)
            if readers:
                reason = f"named by {len(readers)} test files"
                result["reasons"][path] = (f"{result['reasons'][path]}; {reason}"
                                           if path in result["reasons"] else reason)
        for path in map(detector.normalize_root, changed):
            for folder, prefixes in FOLDER_ROUTES.items():
                if path.startswith(prefixes):
                    reason = f"folder route: every test file of {folder}"
                    result["reasons"][path] = (f"{result['reasons'][path]}; {reason}"
                                               if path in result["reasons"] else reason)
        pinned = pinned_nodes(changed)
        nodes = [node for node in [*runs["nodes"], *pinned["nodes"]]
                 if node.partition("::")[0] not in result["selected"]]
        for path, reason in [*runs["reasons"].items(), *pinned["reasons"].items()]:
            result["reasons"][path] = (f"{result['reasons'][path]}; {reason}"
                                       if path in result["reasons"] else reason)
        result = {**result, **needs(set(result["selected"]) | set(nodes), owners),
                  "workflow_nodes": nodes, "workflow_sample": runs["sampled"],
                  "generated_pages": runs["pages"], "unrouted": unrouted(result["reasons"])}
        # Supplemental PR timings affect scheduling only. Keep the nightly data
        # as the sole input to the slow-file cutoffs above.
        priority = DURATIONS.with_name("pr_durations.json")
        if args.durations == DURATIONS and priority.is_file():
            durations.update(json.loads(priority.read_text(encoding="utf-8")))
        if args.runner is not None:
            if not 1 <= args.runner <= args.runner_count:
                raise ValueError("--runner must be between 1 and --runner-count")
            selected = split_tests(result["selected"], durations, args.runner_count,
                                   setup_needs(result["selected"], owners))[args.runner - 1]
            result.update(all_selected=result["selected"], **needs(selected, owners))
            result["workflow_nodes"] = [node for node in nodes if node in selected]
            # Page comparisons are independent of pytest and run once per pull request.
            if args.runner != 1:
                result["generated_pages"] = []
    elif args.runner is not None:
        raise ValueError("--runner requires --pr")
    # The contracts run with their slow tests: every pull request runs them (#5109).
    whole = sorted(set(read_list(args.contracts)) & set(result["selected"])) if args.pr else []
    # Even a different commit can select the same paths under the literal ref HEAD.
    result.update(selection_id=uuid4().hex, base=args.base, head=args.head, owners_current=current,
                  skip_tests=not result["selected"], whole=whole,
                  groups=run_groups(result["selected"], owners, read_list(args.serial), whole, durations))
    args.out.parent.mkdir(parents=True, exist_ok=True)
    args.out.write_text(json.dumps(result, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    write_outputs({
        "count": len(result["selected"]),
        "node": str(result["node"]).lower(),
        "gmsh": str(result["gmsh"]).lower(),
        "browser": str(result["browser"]).lower(),
        "history": str(needs_history(result["selected"])).lower(),
        "skip": str(not result["selected"]).lower(),
    })
    print(f"{len(changed)} changed paths -> {len(result['selected'])} test files "
          f"in {len(result['shards'])} shards ({', '.join(result['shards']) or 'none'})")
    for path, reason in sorted(result["reasons"].items()):
        print(f"  {path}: {reason}")
    if result.get("workflow_nodes"):
        print(f"{len(result['workflow_nodes'])} workflow reference and atlas status nodes "
              f"from {WORKFLOW_SOURCES}")
    if result.get("generated_pages"):
        print(f"{len(result['generated_pages'])} generated pages rebuilt and compared: "
              f"{', '.join(result['generated_pages'])}")
    if result.get("workflow_sample"):
        sample = result["workflow_sample"]
        print(f"{sample['affected']} registered workflows read a changed file; a fixed sample of "
              f"{sample['run']} runs here and the nightly full run covers the rest")
    if result.get("deferred_slow"):
        print(f"{len(result['deferred_slow'])} slow unchanged test files left to the nightly run")
    if not current:
        print("tests/OWNERS.toml is stale; selected from a fresh generation")
    for path in result.get("unrouted", []):
        print(f"::error::{path} is test-relevant but selects no test; the Domain test "
              f"aggregate fails until tests/DOMAINS.md or DOMAIN_PATHS routes it")
    return 0


def junit_counts(path: Path) -> tuple[dict, str | None]:
    """Count and fingerprint the same JUnit XML bytes at a pytest output path."""
    counts = {"tests": 0, "failures": 0, "errors": 0, "skipped": 0}
    try:
        report = path.read_bytes()
        tree = ET.fromstring(report)
    except (OSError, ET.ParseError):
        return counts, None
    for suite in tree.iter("testsuite"):
        for key in counts:
            counts[key] += int(suite.get(key, 0))
    return counts, hashlib.sha256(report).hexdigest()


def verdict_of(exit_code: int | None, selected: int) -> str:
    if selected == 0:
        return "pass"  # nothing to run, as an empty domain matrix passes
    if exit_code in (0, 5):
        return "pass"  # 5: the files collected no test
    return "fail"


def pytest_command(group: dict, junit: Path, workers: str, uv_with: str,
                   markers: str = "", timeout: int = 0) -> list[str]:
    """One pytest process. ``uv_with`` runs it through uv with the group's extras installed.

    ``markers`` is a pytest ``-m`` expression and ``timeout`` a per-test limit in seconds
    (pytest-timeout); empty and 0 leave them out.
    """
    launcher = [sys.executable]
    if uv_with:
        extras = [part for extra in group["extras"] for part in ("--extra", extra)]
        launcher = ["uv", "run", "--no-sources", *extras, "--with", uv_with, "python"]
    # No .pytest_cache: agents running the gate in one checkout share no state.
    command = [*launcher, "-m", "pytest", *group["tests"], "-rfE", "-p", "no:randomly", "-p", "no:sugar",
               "-p", "no:cacheprovider", "--no-header", "-q", "--tb=line", f"--junitxml={junit}", "-o", "junit_family=xunit2"]
    if markers and not group.get("whole") and not group.get("nodes"):
        command += ["-m", markers]  # a node named for its sources runs even when marked slow
    if timeout:
        command += [f"--timeout={timeout}"]
    # The registry must run apart from files that write to examples/. Its
    # cases use independent tmp_path inputs, just like selected workflow nodes.
    if workers and group["serial"] and group["tests"] == [WORKFLOW_TEST.partition("::")[0]]:
        command += ["-n", workers, "--dist", "worksteal"]
        return command
    if group.get("nodes"):
        # Workflow and atlas nodes share two files; spread them test by test.
        if workers and len(group["tests"]) > 1:
            command += ["-n", workers, "--dist", "load"]
        return command
    # Worker start-up (a few seconds) costs more than it saves on a small selection.
    if workers and not group["serial"] and len(group["tests"]) > SERIAL_MAX_FILES:
        if group.get("whole"):
            # The independent repository contracts include several long checks
            # in one file. Let idle workers take the next check as soon as possible.
            command += ["-n", workers, "--dist", "load", "--maxschedchunk=1"]
        else:
            # Keep each module's fixtures and test order together as in a nightly shard.
            # xdist otherwise reorders files by test count, undoing the timing order.
            command += ["--no-loadscope-reorder", "-n", workers, "--dist", "loadfile"]
    return command


def page_check_command(pages: list[str], uv_with: str) -> list[str]:
    """``scripts/check_generated_html.py`` limited to the named generators."""
    launcher = [sys.executable]
    if uv_with:
        launcher = ["uv", "run", "--no-sources", "--extra", "test", "--with", uv_with, "python"]
    only = [part for script in pages for part in ("--only", script)]
    return [*launcher, "scripts/check_generated_html.py", "--check", *only]


def command_run(args: argparse.Namespace) -> int:
    """Run a UTF-8 JSON selection with CLI paths for writable JSON and JUnit reports."""
    args.out.parent.mkdir(parents=True, exist_ok=True)
    # Retrying an existing selection must revoke its verdict even if interrupted.
    args.out.write_text("{}\n", encoding="utf-8")
    selection_bytes = args.selection.read_bytes()
    selection = json.loads(selection_bytes.decode("utf-8"))
    files = selection["selected"]
    groups = selection.get("groups") or ([{"extras": ["test"], "serial": False, "tests": files}] if files else [])
    if sorted(path for group in groups for path in group["tests"]) != sorted(files):
        raise ValueError("the groups do not hold every selected test file exactly once")
    started = time.monotonic()
    runs = []
    counts = {"tests": 0, "failures": 0, "errors": 0, "skipped": 0}
    for number, group in enumerate(groups):
        junit = args.junit.with_name(f"{args.junit.stem}-{number}{args.junit.suffix}") if number else args.junit
        label = f"{', '.join(group['extras'])}{' (isolated)' if group['serial'] else ''}"
        print(f"fast gate: {len(group['tests'])} test files with extras {label}", flush=True)
        began = time.monotonic()
        command = pytest_command(group, junit, args.workers, args.uv_with, args.markers, args.timeout)
        note = junit.with_suffix(".nightly.txt")
        use_budget = (args.markers == PR_MARKERS and not group.get("whole") and not group.get("nodes")
                      and args.budget_marker.is_file())
        if use_budget:
            note.unlink(missing_ok=True)
            command += ["-p", "scripts.ci.budget_plugin", "--budget-marker", str(args.budget_marker.resolve()),
                        "--budget-note", str(note.resolve())]
        # A process that exits without writing XML cannot supply the previous report.
        if junit.is_file():
            junit.write_bytes(b"")
        code = subprocess.run(command, cwd=ROOT).returncode
        if use_budget and note.exists():
            message = "Moved to the nightly run for exceeding the test budget\n\n" + note.read_text(encoding="utf-8")
            print(message, flush=True)
            if summary := os.environ.get("GITHUB_STEP_SUMMARY"):
                with open(summary, "a", encoding="utf-8") as stream:
                    stream.write(message + "\n")
        totals, digest = junit_counts(junit)
        runs.append({"extras": group["extras"], "serial": group["serial"], "selected_count": len(group["tests"]),
                     "junit_sha256": digest,
                     "exit_code": code, "duration_seconds": round(time.monotonic() - began, 1)})
        for key, value in totals.items():
            counts[key] += value
    pages = selection.get("generated_pages") or []
    if pages:
        # The required gate rebuilds only the pages whose generators
        # read a changed file and compares them with the committed bytes (#5451, #5453).
        print(f"fast gate: rebuilding {len(pages)} generated pages", flush=True)
        began = time.monotonic()
        code = subprocess.run(page_check_command(pages, args.uv_with), cwd=ROOT).returncode
        runs.append({"extras": ["test"], "serial": False, "selected_count": len(pages), "pages": pages,
                     "exit_code": code, "duration_seconds": round(time.monotonic() - began, 1)})
    # The first exit code that is not a pass; a pass only when every group passed.
    codes = [run["exit_code"] for run in runs]
    code = next((c for c in codes if verdict_of(c, 1) != "pass"), codes[0] if codes else None)
    seconds = round(time.monotonic() - started, 1)
    result = {
        "selection_sha256": hashlib.sha256(selection_bytes).hexdigest(),
        "selected_count": len(files),
        "shards": selection["shards"],
        "exit_code": code,
        "duration_seconds": seconds,
        "verdict": verdict_of(code, len(files) + len(pages)),
        "junit": counts,
        "runs": runs,
    }
    args.out.write_text(json.dumps(result, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    print(f"fast gate: {result['verdict']} in {seconds} s over {len(files)} test files")
    if args.enforce:
        return 0 if result["verdict"] == "pass" else 1
    return 0  # advisory: the verdict is recorded, never enforced


def matrix_verdict(result: str, has_domains: str) -> str:
    if result == "success":
        return "pass"
    if result == "failure":
        return "fail"
    if result == "skipped" and has_domains == "false":
        return "pass"  # no shard selected; the aggregate passes
    return "unknown"


def agreement(fast: str, matrix: str) -> dict:
    known = {"pass", "fail"}
    return {
        "pair": f"{fast}/{matrix}",
        "agree": fast == matrix if fast in known and matrix in known else None,
    }


def read_json(path: Path | None) -> dict:
    try:
        return json.loads(path.read_text(encoding="utf-8")) if path else {}
    except (OSError, ValueError):
        return {}


def command_agree(args: argparse.Namespace) -> int:
    selection = read_json(args.selection)
    result = read_json(args.result)
    fast = result.get("verdict", "unknown") if args.event == "pull_request" else "not-run"
    matrix = matrix_verdict(args.matrix_result, args.has_domains)
    try:
        matrix_domains = [item["domain"] for item in json.loads(args.matrix or "{}").get("include", [])]
    except (ValueError, AttributeError, TypeError):
        matrix_domains = []
    record = {
        "schema": 1,
        "event": args.event,
        "pull_request": args.pull_request,
        "head_sha": args.head_sha,
        "base_tip": selection.get("base"),
        "run_id": args.run_id,
        "run_attempt": args.run_attempt,
        "owners_current": selection.get("owners_current"),
        "changed_count": len(selection.get("changed", [])),
        "changed": selection.get("changed", [])[:LISTED],
        "fallback": selection.get("fallback", {}),
        "selected_count": len(selection.get("selected", [])),
        "selected": selection.get("selected", [])[:LISTED],
        "fast_gate": {
            "job_result": args.fast_result,
            "verdict": fast,
            "shards": result.get("shards", selection.get("shards", [])),
            "duration_seconds": result.get("duration_seconds"),
            "exit_code": result.get("exit_code"),
            "junit": result.get("junit"),
        },
        "domain_matrix": {"job_result": args.matrix_result, "verdict": matrix, "shards": matrix_domains},
        **agreement(fast, matrix),
    }
    args.out.parent.mkdir(parents=True, exist_ok=True)
    args.out.write_text(json.dumps(record, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    lines = [
        "## fast-gate (shadow) agreement",
        "",
        "Advisory record for decision A3; this check is not required and gates nothing.",
        "",
        "| | Verdict | Shards | Test files | Time |",
        "| --- | --- | --- | --- | --- |",
        f"| fast gate | {fast} | {len(record['fast_gate']['shards'])} | {record['selected_count']} "
        f"| {record['fast_gate']['duration_seconds'] if record['fast_gate']['duration_seconds'] is not None else '-'} s |",
        f"| domain matrix | {matrix} | {len(matrix_domains)} | - | - |",
        "",
        f"Agreement: **{record['pair']}** ({'agree' if record['agree'] else 'disagree' if record['agree'] is False else 'not comparable'}).",
    ]
    if record["fallback"]:
        lines += ["", f"{len(record['fallback'])} changed paths fell back to whole domains."]
    if record["owners_current"] is False:
        lines += ["", "tests/OWNERS.toml was stale; the selection used a fresh generation."]
    if args.summary:
        with open(args.summary, "a", encoding="utf-8") as handle:
            handle.write("\n".join(lines) + "\n")
    print("\n".join(lines))
    return 0


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    commands = parser.add_subparsers(dest="command", required=True)
    chooser = commands.add_parser("select")
    chooser.add_argument("--base", required=True)
    chooser.add_argument("--head", required=True)
    chooser.add_argument("--out", type=Path, required=True)
    chooser.add_argument("--pr", action="store_true", help="pull request gate: small selection plus smoke set")
    chooser.add_argument("--runner", type=int, help="select one numbered PR test partition")
    chooser.add_argument("--runner-count", type=int, default=2, help="number of PR test partitions")
    chooser.add_argument("--durations", type=Path, default=DURATIONS)
    chooser.add_argument("--smoke", type=Path, default=ROOT / "scripts/ci/smoke_tests.txt")
    chooser.add_argument("--harness", type=Path, default=ROOT / "scripts/ci/ci_harness_tests.txt")
    chooser.add_argument("--contracts", type=Path, default=ROOT / "scripts/ci/repo_contract_tests.txt")
    chooser.add_argument("--serial", type=Path, default=ROOT / "scripts/ci/serial_tests.txt")
    chooser.add_argument("--slow-seconds", type=float, default=5.0)
    chooser.add_argument("--harness-slow-seconds", type=float, default=45.0,
                         help="limit for the CI harness tests that a CI change runs")
    runner = commands.add_parser("run")
    runner.add_argument("--selection", type=Path, required=True)
    runner.add_argument("--junit", type=Path, required=True)
    runner.add_argument("--out", type=Path, required=True)
    runner.add_argument("--budget-marker", type=Path, default=ROOT / "tests/.slow-tests.txt",
                        help="exact node IDs from the latest nightly measurements")
    runner.add_argument("--workers", default="", help="pytest-xdist worker count, e.g. logical")
    runner.add_argument("--uv-with", default="",
                        help="run each group through uv with its extras and this extra requirement")
    runner.add_argument("--enforce", action="store_true", help="exit 1 when the selected tests fail")
    runner.add_argument("--markers", default=PR_MARKERS, help="pytest -m expression; empty runs every test")
    runner.add_argument("--timeout", type=int, default=PR_TIMEOUT_SECONDS,
                        help="per-test limit in seconds (pytest-timeout); 0 for none")
    judge = commands.add_parser("agree")
    judge.add_argument("--selection", type=Path)
    judge.add_argument("--result", type=Path)
    judge.add_argument("--event", required=True)
    judge.add_argument("--pull-request", default="")
    judge.add_argument("--head-sha", default="")
    judge.add_argument("--run-id", default="")
    judge.add_argument("--run-attempt", default="")
    judge.add_argument("--fast-result", default="")
    judge.add_argument("--matrix-result", default="")
    judge.add_argument("--has-domains", default="")
    judge.add_argument("--matrix", default="")
    judge.add_argument("--out", type=Path, required=True)
    judge.add_argument("--summary")
    args = parser.parse_args(argv)
    return {"select": command_select, "run": command_run, "agree": command_agree}[args.command](args)


if __name__ == "__main__":
    raise SystemExit(main())
