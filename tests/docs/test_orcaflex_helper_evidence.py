"""Solver-free documentation and source contracts for parallel helpers.

Expected outcomes are derived by hand from the constructor assignments and
the early-return dictionaries in orcaflex_optimized_parallel_v2.py at revision
fb8a214bdb622ed04f0b6473a9311695c9a5a314. No engineering constants are used.
Only the selected class body is compiled; module imports, workers, resource
probes and executors are never evaluated. This is not native runtime evidence.
"""

import ast
import importlib.util
import inspect
import logging
import math
import re
from html.parser import HTMLParser
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import Mock

import pytest

ROOT = Path(__file__).resolve().parents[2]
MODULE = ROOT / "src/digitalmodel/solvers/orcaflex"
CLASS_NAME = "OrcaFlexOptimizedParallelAnalysis"


@pytest.fixture
def analysis_class():
    """Evaluate the class without the module-level licensed-interface import."""
    tree = ast.parse(
        (MODULE / "orcaflex_optimized_parallel_v2.py").read_text(encoding="utf-8")
    )
    selected = next(
        node
        for node in tree.body
        if isinstance(node, ast.ClassDef) and node.name == CLASS_NAME
    )
    # #2130: the constructor checks solver_threads with this module function.
    threads = next(
        node
        for node in tree.body
        if isinstance(node, ast.FunctionDef) and node.name == "_solver_threads"
    )
    future = ast.ImportFrom(
        module="__future__", names=[ast.alias(name="annotations")], level=0
    )
    isolated = ast.fix_missing_locations(
        ast.Module(body=[future, threads, selected], type_ignores=[])
    )
    from digitalmodel.common import validate

    namespace = {
        "math": math,
        "validate": validate,
        "Path": Path,
        "os": SimpleNamespace(name="posix"),
        "logger": logging.getLogger(__name__),
    }
    exec(compile(isolated, "<parallel-helper-source-contract>", "exec"), namespace)
    return namespace[CLASS_NAME]


@pytest.mark.parametrize("use_processes", [True, False])
def test_constructor_selects_dynamic_allocation(analysis_class, use_processes):
    """By assignment: omitted count stays None and enables dynamic_threads."""
    analysis = analysis_class(use_processes=use_processes)
    assert analysis.num_threads is None
    assert analysis.dynamic_threads is True
    assert analysis.use_processes is use_processes
    assert analysis.results == []
    assert analysis.failed_files == []


def test_constructor_preserves_explicit_count(analysis_class):
    """Hand trace: caller's synthetic count 3 is retained; 3 is not None."""
    requested_count = 3  # Synthetic input, not a resource recommendation.
    analysis = analysis_class(num_threads=requested_count)
    assert analysis.num_threads == requested_count
    assert analysis.dynamic_threads is False


def test_empty_batch_returns_before_resource_probes(analysis_class):
    """Hand trace: the first branch returns no_files and an empty result list."""
    assert analysis_class().process_files_parallel([]) == {
        "status": "no_files",
        "results": [],
    }


@pytest.mark.parametrize("exists", [True, False])
def test_directory_early_returns(analysis_class, tmp_path, exists):
    """Hand trace: missing directory and unmatched glob have distinct statuses."""
    directory = tmp_path if exists else tmp_path / "absent"
    expected = "no_matching_files" if exists else "directory_not_found"
    assert analysis_class().process_directory(str(directory)) == {
        "status": expected,
        "results": [],
    }


@pytest.mark.parametrize("pattern", [None, "**/*.dat"])
def test_directory_delegates_matching_paths_and_config(analysis_class, tmp_path, pattern):
    """Default glob stays local; a recursive pattern includes a nested file."""
    included = tmp_path / "included.dat"
    included.write_text("synthetic input; not a solver model", encoding="utf-8")
    (tmp_path / "excluded.txt").write_text("excluded", encoding="utf-8")
    nested = tmp_path / "nested" / "included.dat"
    nested.parent.mkdir()
    nested.write_text("synthetic nested input", encoding="utf-8")
    analysis = analysis_class()
    expected = object()
    analysis.process_files_parallel = Mock(return_value=expected)
    config = {"static": False}
    kwargs = {} if pattern is None else {"pattern": pattern}
    assert analysis.process_directory(str(tmp_path), config=config, **kwargs) is expected
    analysis.process_files_parallel.assert_called_once()
    paths, received_config = analysis.process_files_parallel.call_args.args
    expected_paths = [included] if pattern is None else [included, nested]
    assert sorted(paths) == sorted(str(path) for path in expected_paths)
    assert received_config is config
    guide = (MODULE / "THREAD_OPTIMIZATION_GUIDELINES.md").read_text(encoding="utf-8")
    assert "without recursion" not in guide
    assert "a caller pattern containing `**` recurses" in guide


def test_readme_maturity_matches_parent_registry():
    registry = (ROOT / "docs/registry/module-routing.yaml").read_text(encoding="utf-8")
    group = re.search(r"(?ms)^  - module: solvers\n.*?(?=^  - module:|\Z)", registry)[0]
    maturity = re.search(r"^    maturity: (\w+)$", group, re.MULTILINE)[1]
    readme = (MODULE / "MODULE_README.md").read_text(encoding="utf-8")
    assert f"**Status**: {maturity}" in readme
    assert re.search(r"(?i)production[- ]ready", readme) is None


def test_guideline_examples_match_constructor_and_methods(analysis_class):
    text = (MODULE / "THREAD_OPTIMIZATION_GUIDELINES.md").read_text(encoding="utf-8")
    calls = []
    for block in re.findall(r"```python\n(.*?)```", text, re.DOTALL):
        calls.extend(
            node for node in ast.walk(ast.parse(block)) if isinstance(node, ast.Call)
        )
    constructors = [
        node
        for node in calls
        if isinstance(node.func, ast.Name) and node.func.id == CLASS_NAME
    ]
    assert constructors, "The guide needs a source-checked constructor example"
    for call in constructors:
        inspect.signature(analysis_class).bind(
            *[object() for _ in call.args],
            **{keyword.arg: object() for keyword in call.keywords},
        )
    for call in calls:
        if isinstance(call.func, ast.Attribute) and isinstance(
            call.func.value, ast.Name
        ):
            if call.func.value.id == "analysis":
                method = getattr(analysis_class, call.func.attr)
                inspect.signature(method).bind(
                    object(),
                    *[object() for _ in call.args],
                    **{keyword.arg: object() for keyword in call.keywords},
                )


def test_performance_guidance_exposes_evidence_boundary():
    text = (MODULE / "THREAD_OPTIMIZATION_GUIDELINES.md").read_text(encoding="utf-8")
    assert "UNVERIFIED" in text
    assert "NOT_EVALUATED" in text
    assert "num_threads=None" in text
    assert "independent benchmark" in text
    assert "helper-evidence.html" in text


def test_readme_parallel_claims_expose_evidence_boundary():
    readme = (MODULE / "MODULE_README.md").read_text(encoding="utf-8")
    performance = readme.split("## Performance\n", 1)[1].split("\n---", 1)[0]
    recommendations, benchmarks = performance.split("### Benchmarks\n", 1)
    assert "UNVERIFIED" in recommendations
    assert "UNVERIFIED" in benchmarks
    assert "helper-evidence.html" in performance
    parallel = re.search(r"^\- \*\*Parallel Processing\*\*: (.+)$", readme, re.M)[1]
    assert "NOT_EVALUATED" in parallel
    assert "Thread-safe" not in parallel


def test_evidence_page_classifies_every_new_test():
    """Every test entry in this focused slice must carry a dependency status."""
    page = (MODULE / "docs/helper-evidence.html").read_text(encoding="utf-8")
    entries = re.findall(r'data-test="([^"]+)" data-status="([^"]+)"', page)
    source = ast.parse(Path(__file__).read_text(encoding="utf-8"))
    expected = {
        node.name
        for node in source.body
        if isinstance(node, ast.FunctionDef) and node.name.startswith("test_")
    }
    assert len(entries) == len(expected)
    assert {name for name, _ in entries} == expected
    assert all(
        status in {"offline", "interface-dependent", "external-service-dependent"}
        for _, status in entries
    )
    assert "Conditional skips: none" in page


def test_evidence_page_links_resolve():
    """Evidence locators are repository files, not unresolved documentation links."""
    page = MODULE / "docs/helper-evidence.html"
    for target in re.findall(r'href="([^"]+)"', page.read_text(encoding="utf-8")):
        assert (page.parent / target).is_file(), target


def test_evidence_table_captions_are_first_children():
    """Captions precede row groups in markup; CSS controls visual placement."""

    class TableParser(HTMLParser):
        def __init__(self):
            super().__init__()
            self.tables = []
            self.stack = []

        def handle_starttag(self, tag, attrs):
            if tag == "table":
                self.tables.append([])
            elif self.stack and self.stack[-1] == "table":
                self.tables[-1].append(tag)
            if tag == "table" or self.stack:
                self.stack.append(tag)

        def handle_endtag(self, tag):
            if self.stack:
                assert self.stack.pop() == tag

    parser = TableParser()
    parser.feed((MODULE / "docs/helper-evidence.html").read_text(encoding="utf-8"))
    parser.close()
    assert parser.tables
    for children in parser.tables:
        assert children[0] == "caption"
        assert children.count("caption") == 1


GATE_MODULE = "digitalmodel.solvers.orcaflex.orcaflex_api"


def _interface_import(source, stem=""):
    """Direct licensed-interface import, gate import, or none; text is not parsed."""
    if stem == "orcaflex_api":
        return "gate"
    modules = set()
    for node in ast.walk(ast.parse(source)):
        if isinstance(node, ast.Import):
            modules.update(alias.name for alias in node.names)
        elif isinstance(node, ast.ImportFrom):
            prefix = "." * node.level
            if node.module:
                modules.add(prefix + node.module)
                if not node.level:  # `from package import module` names a module.
                    modules.update(f"{node.module}.{a.name}" for a in node.names)
            else:
                modules.update(prefix + alias.name for alias in node.names)
    if any(name.split(".")[0] == "OrcFxAPI" for name in modules):
        return "direct"
    if modules & {GATE_MODULE, ".orcaflex_api"}:
        return "gate"
    return "none"


@pytest.mark.parametrize(
    ("source", "expected"),
    [
        ("import OrcFxAPI\n", "direct"),
        ("def f():\n    from OrcFxAPI import Model\n", "direct"),
        (f"from {GATE_MODULE} import lazy_api\n", "gate"),
        ("from . import orcaflex_api\n", "gate"),
        ("from .orcaflex_api import available\n", "gate"),
        ("from digitalmodel.solvers.orcaflex import orcaflex_api\n", "gate"),
        ("def f():\n    from digitalmodel.solvers.orcaflex import orcaflex_api\n", "gate"),
        ("import numpy\n# OrcFxAPI is mentioned only in text\n", "none"),
        ("", "none"),
    ],
)
def test_helper_import_classifier_cases(source, expected):
    """Hand-classified synthetic sources; comments and strings are not imports."""
    assert _interface_import(source) == expected


def _inventory_summary(page):
    """The page's [none, gate, direct] inventory counts, or None without the sentence."""
    summary = re.search(r"(\d+) without an interface import, (\d+) through the gate, "
                        r"(\d+) direct", re.sub(r"\s+", " ", page))
    return list(map(int, summary.groups())) if summary else None


@pytest.mark.parametrize(
    ("page", "expected"),
    [
        ("<p>55 without an interface import, 18 through the gate, 7 direct.</p>", [55, 18, 7]),
        ("<p>55 without an\ninterface import, 18 through\nthe gate, 7 direct.</p>", [55, 18, 7]),
        ("<p>0 without an interface import, 0 through the gate, 0 direct.</p>", [0, 0, 0]),
        ("<p>Reach counts: 9 sibling, 14 outside, 32 closed.</p>", None),
        ("<p>55 without an interface import, 18 through the gate.</p>", None),
        ("", None),
    ],
)
def test_helper_inventory_summary_cases(page, expected):
    """Line-wrapped sentences parse; a missing or partial sentence gives None."""
    assert _inventory_summary(page) == expected


def test_helper_import_inventory_matches_source():
    """Every directly contained helper is listed once with its import class."""
    page = (MODULE / "docs/helper-evidence.html").read_text(encoding="utf-8")
    rows = re.findall(r'data-module="([^"]+)" data-import="([^"]+)"', page)
    assert len(rows) == len({name for name, _ in rows})
    actual = {
        path.name: _interface_import(path.read_text(encoding="utf-8"), path.stem)
        for path in sorted(MODULE.glob("*.py"))
    }
    assert dict(rows) == actual
    counts = [list(actual.values()).count(c) for c in ("none", "gate", "direct")]
    assert sum(counts) == len(actual)
    assert _inventory_summary(page) == counts
    network ={"requests", "urllib", "http", "socket", "httpx", "aiohttp"}
    for path in MODULE.glob("*.py"):
        for node in ast.walk(ast.parse(path.read_text(encoding="utf-8"))):
            if isinstance(node, ast.Import):
                roots = {alias.name.split(".")[0] for alias in node.names}
            elif isinstance(node, ast.ImportFrom) and node.level == 0:
                roots = {(node.module or "").split(".")[0]}
            else:
                continue
            assert not roots & network, path.name


PACKAGE = "digitalmodel.solvers.orcaflex"


def _imported_modules(source, package=PACKAGE):
    """Absolute module names a source imports; `from P import a` adds P.a."""
    names = set()
    for node in ast.walk(ast.parse(source)):
        if isinstance(node, ast.Import):
            names.update(alias.name for alias in node.names)
        elif isinstance(node, ast.ImportFrom):
            base = node.module or ""
            if node.level:
                parts = package.split(".")
                parent = ".".join(parts[: len(parts) - node.level + 1])
                base = f"{parent}.{base}" if base else parent
            names.add(base)
            names.update(f"{base}.{alias.name}" for alias in node.names)
    return names


def _sibling_reach(sources, own, subpackages=()):
    """Reach class of each helper with no own interface import.

    'sibling': a chain of top-level helper imports ends at an interface-dependent
    helper. 'outside': no such chain, but the chain reaches a digitalmodel module
    that is not a top-level helper (unclassified here). 'closed': neither.
    """
    edges, leaves = {}, {}
    for stem, source in sources.items():
        edges[stem], leaves[stem] = set(), False
        for name in _imported_modules(source):
            if name.split(".")[0] != "digitalmodel":
                continue
            if name == PACKAGE:
                edges[stem].update({"__init__"} & sources.keys())
                continue
            parent, _, leaf = name.rpartition(".")
            if parent == PACKAGE and leaf in sources:
                edges[stem].add(leaf)
            elif parent == PACKAGE and leaf not in subpackages:
                continue  # A name defined in the package __init__ file.
            elif not any(name.startswith(f"{PACKAGE}.{s}.") for s in sources):
                leaves[stem] = True
    reach = {}
    for stem in sources:
        if own[stem] != "none":
            continue
        seen, stack, outside = set(), [stem], False
        while stack:
            current = stack.pop()
            if current in seen:
                continue
            seen.add(current)
            outside |= leaves[current]
            stack.extend(edges[current])
        if any(own[s] != "none" for s in seen):
            reach[stem] = "sibling"
        else:
            reach[stem] = "outside" if outside else "closed"
    return reach


@pytest.mark.parametrize(
    ("sources", "expected"),
    [
        ({"a": "from . import b\n", "b": "import OrcFxAPI\n"}, {"a": "sibling"}),
        (
            {"a": f"from {PACKAGE}.b import f\n", "b": f"from {PACKAGE}.c import g\n",
             "c": "from .orcaflex_api import lazy_api\n", "orcaflex_api": ""},
            {"a": "sibling", "b": "sibling"},
        ),
        ({"a": "from .b import f\n", "b": "from .a import g\n"}, {"a": "closed", "b": "closed"}),
        ({"a": "from .b import f\n", "b": "from ..common import x\n"}, {"a": "outside", "b": "outside"}),
        ({"a": f"from {PACKAGE} import sub\n"}, {"a": "outside"}),
        ({"a": f"from {PACKAGE} import __version__\n", "__init__": ""}, {"a": "closed", "__init__": "closed"}),
        ({"a": "import numpy\n# from . import b\n", "b": "import OrcFxAPI\n"}, {"a": "closed"}),
        ({"a": ""}, {"a": "closed"}),
    ],
)
def test_helper_sibling_reach_cases(sources, expected):
    """Hand-traced synthetic chains: cycles end; comments and plain names are not edges."""
    own = {stem: _interface_import(text, stem) for stem, text in sources.items()}
    assert _sibling_reach(sources, own, subpackages={"sub"}) == expected


def test_helper_sibling_reach_matches_source():
    """Each helper with no own interface import is listed once with its reach."""
    page = (MODULE / "docs/helper-evidence.html").read_text(encoding="utf-8")
    rows = re.findall(r'data-reach-module="([^"]+)" data-reach="([^"]+)"', page)
    assert len(rows) == len({name for name, _ in rows})
    sources = {p.stem: p.read_text(encoding="utf-8") for p in sorted(MODULE.glob("*.py"))}
    own = {stem: _interface_import(text, stem) for stem, text in sources.items()}
    subpackages = {p.name for p in MODULE.iterdir() if (p / "__init__.py").is_file()}
    actual = {f"{stem}.py": cls for stem, cls in _sibling_reach(sources, own, subpackages).items()}
    assert dict(rows) == actual
    counts = {cls: list(actual.values()).count(cls) for cls in ("sibling", "outside", "closed")}
    summary = re.search(r"Reach counts: (\d+) sibling, (\d+) outside, (\d+) closed", page)
    assert summary and tuple(map(int, summary.groups())) == (
        counts["sibling"], counts["outside"], counts["closed"])


def _package_modules(src_root):
    """Map each digitalmodel module name to (source, is_package) from files."""
    modules = {}
    for path in sorted((src_root / "digitalmodel").rglob("*.py")):
        parts = list(path.relative_to(src_root).with_suffix("").parts)
        is_package = parts[-1] == "__init__"
        name = ".".join(parts[:-1] if is_package else parts)
        modules[name] = (path.read_text(encoding="utf-8"), is_package)
    return modules


def _package_reach(modules, start):
    """'interface' when the static import chain of start, followed through every
    digitalmodel module and the parent packages that import runs, reaches a
    module that imports the licensed interface or the gate; else 'closed'."""
    seen, stack = set(), [start]
    while stack:
        current = stack.pop()
        if current in seen:
            continue
        seen.add(current)
        source, is_package = modules[current]
        package = current if is_package else current.rpartition(".")[0]
        names = _imported_modules(source, package)
        if any(n.split(".")[0] == "OrcFxAPI" for n in names) or GATE_MODULE in names:
            return "interface"
        for name in names | {current}:  # Importing current runs its parents.
            parts = name.split(".")
            if parts[0] == "digitalmodel":
                prefixes = (".".join(parts[:k]) for k in range(1, len(parts) + 1))
                stack.extend(p for p in prefixes if p in modules)
    return "closed"


@pytest.mark.parametrize(
    ("modules", "expected"),
    [
        ({"digitalmodel": ("", True), "digitalmodel.a": ("from .b import f\n", False),
          "digitalmodel.b": ("import OrcFxAPI\n", False)}, "interface"),
        ({"digitalmodel": ("", True), "digitalmodel.a": ("from digitalmodel.p.q import g\n", False),
          "digitalmodel.p": ("from . import r\n", True), "digitalmodel.p.q": ("", False),
          "digitalmodel.p.r": (f"def f():\n    from {GATE_MODULE} import x\n", False)}, "interface"),
        ({"digitalmodel": ("import OrcFxAPI\n", True), "digitalmodel.a": ("", False)}, "interface"),
        ({"digitalmodel": ("", True), "digitalmodel.a": ("from . import b\n", False),
          "digitalmodel.b": ("from . import a\n", False)}, "closed"),
        ({"digitalmodel": ("", True), "digitalmodel.a": ("import numpy\n# import OrcFxAPI\n", False)}, "closed"),
        ({"digitalmodel": ("", True), "digitalmodel.a": ("from digitalmodel.missing import z\n", False)}, "closed"),
        ({"digitalmodel": ("", True), "digitalmodel.a": ("", False)}, "closed"),
    ],
)
def test_helper_package_reach_cases(modules, expected):
    """Hand-traced synthetic packages: parent packages run; cycles end; text is not an edge."""
    assert _package_reach(modules, "digitalmodel.a") == expected


def test_helper_package_reach_matches_source():
    """Each outside-reach helper is listed once with its package-wide reach."""
    page = (MODULE / "docs/helper-evidence.html").read_text(encoding="utf-8")
    rows = re.findall(r'data-package-module="([^"]+)" data-package-reach="([^"]+)"', page)
    assert len(rows) == len({name for name, _ in rows})
    sources = {p.stem: p.read_text(encoding="utf-8") for p in sorted(MODULE.glob("*.py"))}
    own = {stem: _interface_import(text, stem) for stem, text in sources.items()}
    subpackages = {p.name for p in MODULE.iterdir() if (p / "__init__.py").is_file()}
    outside = [s for s, c in _sibling_reach(sources, own, subpackages).items() if c == "outside"]
    modules = _package_modules(ROOT / "src")
    actual = {f"{s}.py": _package_reach(modules, f"{PACKAGE}.{s}") for s in outside}
    assert outside and dict(rows) == actual
    counts = [list(actual.values()).count(c) for c in ("interface", "closed")]
    summary = re.search(r"Package reach counts: (\d+) interface, (\d+) closed", page)
    assert summary and list(map(int, summary.groups())) == counts


NETWORK = ("requests", "httpx", "aiohttp", "socket", "http.client", "urllib.request")
TESTS = ROOT / "tests/solvers/orcaflex"


def _test_status(modules, start):
    """Statuses of a test module from its whole static import chain, followed
    through every digitalmodel module and parent package: 'interface-dependent'
    when the chain reaches the licensed interface or the gate,
    'external-service-dependent' when it reaches a network client, else 'offline'."""
    found, seen, stack = set(), set(), [start]
    while stack:
        current = stack.pop()
        if current in seen:
            continue
        seen.add(current)
        source, is_package = modules[current]
        package = current if is_package else current.rpartition(".")[0]
        names = _imported_modules(source, package)
        if any(n.split(".")[0] == "OrcFxAPI" for n in names) or GATE_MODULE in names:
            found.add("interface-dependent")
        if any(n == m or n.startswith(m + ".") for n in names for m in NETWORK):
            found.add("external-service-dependent")
        for name in names | {current}:
            parts = name.split(".")
            if parts[0] == "digitalmodel":
                prefixes = (".".join(parts[:k]) for k in range(1, len(parts) + 1))
                stack.extend(p for p in prefixes if p in modules)
    order = ("interface-dependent", "external-service-dependent")
    return " ".join(s for s in order if s in found) or "offline"


@pytest.mark.parametrize(
    ("modules", "expected"),
    [
        ({"t": ("import OrcFxAPI\n", False)}, "interface-dependent"),
        ({"t": ("from digitalmodel.a import f\n", False), "digitalmodel": ("", True),
          "digitalmodel.a": ("def f():\n    import requests\n", False)}, "external-service-dependent"),
        ({"t": ("from urllib import request\nfrom digitalmodel import a\n", False),
          "digitalmodel": ("", True), "digitalmodel.a": (f"from {GATE_MODULE} import x\n", False)},
         "interface-dependent external-service-dependent"),
        ({"t": ("import urllib.parse\nimport http\nfrom unittest.mock import patch\n", False)}, "offline"),
        ({"t": ("import numpy\n# import requests\n", False)}, "offline"),
        ({"t": ("from digitalmodel.a import f\n", False), "digitalmodel": ("", True),
          "digitalmodel.a": ("from . import b\n", False), "digitalmodel.b": ("from . import a\n", False)}, "offline"),
        ({"t": ("", False)}, "offline"),
    ],
)
def test_test_file_status_cases(modules, expected):
    """Hand-traced synthetic chains: deferred and nested reach count; urllib.parse,
    http, mocks, comments and cycles do not mark a test as dependent."""
    assert _test_status(modules, "t") == expected


def test_test_file_status_matches_source():
    """Each top-level OrcaFlex test file is listed once with its recomputed status."""
    page = (MODULE / "docs/helper-evidence.html").read_text(encoding="utf-8")
    rows = re.findall(r'data-test-file="([^"]+)" data-test-status="([^"]+)"', page)
    assert len(rows) == len({name for name, _ in rows})
    modules = _package_modules(ROOT / "src")
    actual = {}
    for path in sorted(TESTS.glob("test_*.py")):
        modules["_t"] = (path.read_text(encoding="utf-8"), False)
        actual[path.name] = _test_status(modules, "_t")
    assert actual and dict(rows) == actual
    for conftest in ("tests/conftest.py", "tests/solvers/orcaflex/conftest.py"):
        modules["_t"] = ((ROOT / conftest).read_text(encoding="utf-8"), False)
        assert _test_status(modules, "_t") == "offline", conftest
    words = " ".join(actual.values()).split()
    counts = [words.count(s) for s in ("offline", "interface-dependent", "external-service-dependent")]
    summary = re.search(r"Test file counts: (\d+) files; (\d+) offline,\s+(\d+) interface-dependent, "
                        r"(\d+) external-service-dependent", page)
    assert summary and list(map(int, summary.groups())) == [len(actual), *counts]


SPEC = importlib.util.spec_from_file_location(
    "build_orcaflex_pin_spans", ROOT / "scripts/docs/build_orcaflex_pin_spans.py")
PIN_SPANS = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(PIN_SPANS)
_definition_spans = PIN_SPANS.definition_spans


def test_definition_span_cases():
    """Hand-counted synthetic source: a decorated method, a nested function inside
    a loop, and an empty file with no definitions."""
    source = "class A:\n    @staticmethod\n    def f():\n        for i in []:\n            def g():\n                pass\n        return 1\n"
    assert _definition_spans(source) == {"A": [(1, 7)], "A.f": [(3, 7)], "A.f.g": [(5, 6)]}
    assert _definition_spans("") == {}


def test_map_row_citations_match_pinned_definitions():
    """Each implementation-map row's line range is its symbol's definition span at
    the pack's code pin, as the pack states; rows marked absent are excluded. The
    pin predates the history reset and is not on main, so the spans come from the
    record that scripts/docs/build_orcaflex_pin_spans.py builds from Git at the pin."""
    import json

    pack = (MODULE / "docs/agent-pack.md").read_text(encoding="utf-8")
    assert f"| Code revision        | {PIN_SPANS.PIN}" in pack
    record = json.loads(PIN_SPANS.RECORD.read_text(encoding="utf-8"))
    assert record["pin"] == PIN_SPANS.PIN
    rows = PIN_SPANS.map_rows(pack)
    assert len(rows) > 1000
    assert set(record["files"]) == {path for _, path, _, _ in rows}
    wrong = []
    for name, path, start, end in rows:
        spans = record["files"][path]["definitions"].get(name, [])
        if [start, end] not in spans:
            wrong.append(f"{name} {path}:L{start}-L{end} pin={spans}")
    assert wrong == []
