#!/usr/bin/env python3
"""Record the source files each registered workflow and atlas reads when it runs (PRO-125).

The fast gate (``scripts/ci/fast_gate.py``) reads the committed record,
``scripts/ci/workflow_sources.json``: a changed file in the record of a workflow
runs that workflow's reference test, and a changed file in the record of an atlas
runs that atlas's status check. Nothing in the record is written by hand.

``generate`` runs, for every row in ``docs/registry/workflows/``, the
reference test ``tests/workflows/test_durable_workflows.py::test_workflow_registry[<id>]``
and, for every row with a ``parametric:`` block, the status check
``tests/parametric/test_atlas_status.py::test_atlas_matches_its_sources[<id>]``.
Each runs in a fresh pytest process with the plugin below. A file is recorded when

* a function or module body defined in it executes during the test (a profile
  hook on calls), or
* the test imports it for the first time (``sys.modules`` after the test, less
  the modules already loaded when collection finished), or
* the test opens it (an audit hook on ``open``): a data table under ``src/``.

Only files under ``src/digitalmodel/`` are recorded. A module that collection
already imported and whose code the test never calls (a table of constants that
only a module-level statement reads) is not seen; the record states that limit.

It also runs every page generator registered in ``scripts/check_generated_html.py``
in a shadow copy of the repository, as that check does, and records the files
under ``src/digitalmodel/`` each generator process loads or opens (``pages``).

``check`` exits 1 when a registry row, a parametric row or a page generator has
no entry.
"""

from __future__ import annotations

import argparse
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.workflow_registry import load_registry, registry_path  # noqa: E402

RECORD = ROOT / "scripts" / "ci" / "workflow_sources.json"
WORKFLOW_TEST = "tests/workflows/test_durable_workflows.py::test_workflow_registry"
ATLAS_TEST = "tests/parametric/test_atlas_status.py::test_atlas_matches_its_sources"
SOURCE_ROOT = "src/digitalmodel/"


def registry_rows(root: Path = ROOT) -> list[dict]:
    return load_registry(registry_path(root))["workflows"]


def param_ids(ids: list[str]) -> list[str]:
    """pytest's parameter ids: an id that occurs more than once gets 0, 1, ... appended."""
    counts = {wid: ids.count(wid) for wid in ids}
    seen: dict[str, int] = {}
    out = []
    for wid in ids:
        if counts[wid] > 1:
            out.append(f"{wid}{seen.get(wid, 0)}")
            seen[wid] = seen.get(wid, 0) + 1
        else:
            out.append(wid)
    return out


def expected_ids(root: Path = ROOT) -> tuple[list[str], list[str]]:
    """Reference test parameter ids of every registry row, and of the rows that own an atlas.

    The record is keyed by these ids, so a registry id listed twice
    (``mooring-fatigue``) has one entry per row."""
    rows = registry_rows(root)
    return (param_ids([row["id"] for row in rows]),
            param_ids([row["id"] for row in rows if row.get("parametric")]))


def page_generators() -> list[str]:
    """Scripts registered in ``scripts/check_generated_html.py``."""
    sys.path.insert(0, str(ROOT / "scripts"))
    import check_generated_html as pages

    return [entry.script for entry in pages.GENERATORS]


def missing_entries(record: dict, root: Path = ROOT) -> dict[str, list[str]]:
    workflows, atlases = expected_ids(root)
    return {
        "workflows": sorted(set(workflows) - set(record.get("workflows", {}))),
        "atlases": sorted(set(atlases) - set(record.get("atlases", {}))),
        "pages": sorted(set(page_generators()) - set(record.get("pages", {}))),
    }


def _trace(node: str, out: Path) -> dict:
    env = {**os.environ, "WORKFLOW_SOURCES_OUT": str(out),
           "PYTHONPATH": os.pathsep.join(filter(None, [str(ROOT / "scripts" / "ci"), os.environ.get("PYTHONPATH")]))}
    run = subprocess.run(
        [sys.executable, "-m", "pytest", node, "-p", "workflow_sources", "-p", "no:randomly",
         "-p", "no:cacheprovider", "-q", "--no-header", "-x"],
        cwd=ROOT, env=env, capture_output=True, text=True)
    if not out.is_file():
        return {"outcome": f"not run (pytest exit {run.returncode})", "files": []}
    return json.loads(out.read_text(encoding="utf-8"))


def generate(workers: int) -> dict:
    workflows, atlases = expected_ids()
    jobs = [("workflows", wid, f"{WORKFLOW_TEST}[{wid}]") for wid in workflows]
    jobs += [("atlases", wid, f"{ATLAS_TEST}[{wid}]") for wid in atlases]
    record: dict = {"workflows": {}, "atlases": {}, "outcomes": {}}
    with tempfile.TemporaryDirectory() as scratch:
        def one(job):
            kind, wid, node = job
            return job, _trace(node, Path(scratch) / f"{kind}-{wid}.json")

        with ThreadPoolExecutor(max_workers=workers) as pool:
            for (kind, wid, _), traced in pool.map(one, jobs):
                record[kind][wid] = traced["files"]
                if traced["outcome"] != "passed":
                    record["outcomes"][f"{kind}/{wid}"] = traced["outcome"]
    record["outcomes"] = dict(sorted(record["outcomes"].items()))
    record["pages"] = generate_pages()
    return record


# Written into a temporary folder on PYTHONPATH: Python imports it at start-up in
# every generator process, and it records the digitalmodel files that process
# loads or opens under the shadow tree.
_SITECUSTOMIZE = """
import atexit, json, os, sys
from pathlib import Path
_shadow = Path(os.environ["PAGE_SOURCES_SHADOW"]).resolve()
_out = os.environ["PAGE_SOURCES_OUT"]
_opened = set()
def _keep(name):
    try:
        rel = Path(name).resolve().relative_to(_shadow).as_posix()
    except (ValueError, OSError):
        return None
    return rel if rel.startswith("src/digitalmodel/") and "/__pycache__/" not in rel else None
def _audit(event, args):
    if event == "open" and args and isinstance(args[0], (str, os.PathLike)):
        rel = _keep(os.fspath(args[0]))
        if rel:
            _opened.add(rel)
sys.addaudithook(_audit)
@atexit.register
def _write():
    files = set(_opened)
    for module in list(sys.modules.values()):
        rel = _keep(getattr(module, "__file__", None) or "")
        if rel:
            files.add(rel)
    old = json.loads(Path(_out).read_text()) if Path(_out).is_file() else []
    Path(_out).write_text(json.dumps(sorted(files | set(old))))
"""


def generate_pages() -> dict[str, list[str]]:
    """Source files each registered generator of ``scripts/check_generated_html.py`` reads.

    Each generator runs, with its prerequisites, in a shadow copy of the
    repository (as the page check does), so no committed page is rewritten."""
    sys.path.insert(0, str(ROOT / "scripts"))
    import check_generated_html as pages

    record: dict[str, list[str]] = {}
    with tempfile.TemporaryDirectory() as scratch:
        shadow, hook = Path(scratch) / "shadow", Path(scratch) / "hook"
        hook.mkdir()
        (hook / "sitecustomize.py").write_text(_SITECUSTOMIZE, encoding="utf-8")
        pages.prepare_shadow(ROOT, shadow)
        os.environ.update(GENERATED_HTML_EXTRA_PATH=str(hook), PAGE_SOURCES_SHADOW=str(shadow))
        try:
            for number, entry in enumerate(pages.GENERATORS):
                out = Path(scratch) / f"{number}.json"
                os.environ["PAGE_SOURCES_OUT"] = str(out)
                error = pages.run_generator(shadow, entry)
                record[entry.script] = json.loads(out.read_text()) if out.is_file() else []
                if error:
                    print(f"page generator {entry.script}: {error[:200]}")
        finally:
            for key in ("GENERATED_HTML_EXTRA_PATH", "PAGE_SOURCES_SHADOW", "PAGE_SOURCES_OUT"):
                os.environ.pop(key, None)
    return dict(sorted(record.items()))


def write(record: dict, path: Path = RECORD) -> None:
    header = {
        "generated_by": "python scripts/ci/workflow_sources.py generate",
        "workflow_test": WORKFLOW_TEST,
        "atlas_test": ATLAS_TEST,
        "limit": ("files under src/digitalmodel/ that the test executes, first imports or opens; "
                  "a module imported during collection and never called is not seen"),
    }
    payload = {**header, **{key: dict(sorted(record[key].items())) for key in ("workflows", "atlases")},
               "pages": dict(sorted(record.get("pages", {}).items())),
               "outcomes": record.get("outcomes", {})}
    path.write_text(json.dumps(payload, indent=1, sort_keys=False) + "\n", encoding="utf-8", newline="\n")


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    commands = parser.add_subparsers(dest="command", required=True)
    gen = commands.add_parser("generate")
    gen.add_argument("--workers", type=int, default=max(1, (os.cpu_count() or 2) - 1))
    commands.add_parser("check")
    args = parser.parse_args(argv)
    if args.command == "generate":
        record = generate(args.workers)
        write(record)
        print(f"{len(record['workflows'])} workflows, {len(record['atlases'])} atlases, "
              f"{len(record['pages'])} page generators; "
              f"{len(record['outcomes'])} not passed: {record['outcomes']}")
        return 0
    missing = missing_entries(json.loads(RECORD.read_text(encoding="utf-8")))
    if any(missing.values()):
        print(f"no entry in {RECORD.relative_to(ROOT)}: {missing}; run: python scripts/ci/workflow_sources.py generate")
        return 1
    return 0


# -- pytest plugin (loaded with ``-p workflow_sources``) ---------------------------

_baseline: set[str] = set()
_seen: set[str] = set()
_outcome = {"value": "not run"}


def _repo_source(filename: str | None) -> str | None:
    if not filename:
        return None
    try:
        rel = Path(filename).resolve().relative_to(ROOT).as_posix()
    except (ValueError, OSError):
        return None
    if not rel.startswith(SOURCE_ROOT) or "/__pycache__/" in rel:
        return None
    return rel


def _module_files() -> set[str]:
    files = set()
    for name, module in list(sys.modules.items()):
        if name == "digitalmodel" or name.startswith("digitalmodel."):
            rel = _repo_source(getattr(module, "__file__", None))
            if rel:
                files.add(rel)
    return files


def _profile(frame, event, arg):
    if event == "call":
        filename = frame.f_code.co_filename
        if filename not in _profile.cache:
            _profile.cache[filename] = _repo_source(filename)
        rel = _profile.cache[filename]
        if rel:
            _seen.add(rel)


_profile.cache = {}


def _audit(event, args):
    if event == "open" and _audit.active and args and isinstance(args[0], (str, os.PathLike)):
        rel = _repo_source(os.fspath(args[0]))
        if rel:
            _seen.add(rel)


_audit.active = False


def pytest_collection_finish(session):
    _baseline.update(_module_files())


def _hookwrapper(function):
    import pytest

    return pytest.hookimpl(hookwrapper=True)(function)


@_hookwrapper
def pytest_runtest_call(item):
    import threading

    _audit.active = True
    sys.setprofile(_profile)
    threading.setprofile(_profile)
    try:
        yield
    finally:
        sys.setprofile(None)
        threading.setprofile(None)
        _audit.active = False


def pytest_runtest_logreport(report):
    if report.when == "call" or (report.when == "setup" and report.outcome != "passed"):
        _outcome["value"] = report.outcome


def pytest_sessionfinish(session, exitstatus):
    sys.setprofile(None)
    out = os.environ.get("WORKFLOW_SOURCES_OUT")
    if not out:
        return
    files = sorted(_seen | (_module_files() - _baseline))
    Path(out).write_text(json.dumps({"outcome": _outcome["value"], "files": files}), encoding="utf-8")


def pytest_configure(config):
    if os.environ.get("WORKFLOW_SOURCES_OUT"):
        sys.addaudithook(_audit)


if __name__ == "__main__":
    raise SystemExit(main())
