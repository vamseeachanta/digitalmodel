"""Every test that reaches the licensed OrcFxAPI must carry ``pytest.mark.solver``.

``tests/conftest.py`` deselects ``solver``-marked tests unless the ``-m``
expression names ``solver``.  That protects a host where OrcFxAPI is installed
only if the marker is present: a test gated on ``import OrcFxAPI`` alone starts
licensed solver work (``Model()``, ``LoadData``, ``CalculateStatics``,
``Diffraction().Calculate()``) as soon as the import succeeds.

This is a static scan; nothing under ``tests/`` is imported.  For each collected
test module and ``conftest.py`` it finds the names bound to the real OrcFxAPI
(``import OrcFxAPI [as x]``, ``from OrcFxAPI import ...``,
``x = pytest.importorskip("OrcFxAPI")``, ``importlib.import_module``).  A test
*reaches* OrcFxAPI when its body or decorators, a module-level or same-class
helper it uses, or a fixture it requests (in the module or in a ``conftest.py``
above it) loads one of those names or calls ``importorskip("OrcFxAPI")``.  A
``find_spec("OrcFxAPI")`` availability probe and an import whose name is never
used are not reaches.  An OrcFxAPI call at import time (module level, a class
body, a decorator such as ``parametrize`` or an argument default) runs during
collection, cannot be deselected and is reported on its own, marker or not.

Limits: reaches through ``src`` helpers are not traced, so tests that reach the
solver only through a ``src`` helper are marked by hand; fixtures are matched by literal names,
autouse and usefixtures, and helpers by name.  A fixture decorator is ``fixture`` or
``yield_fixture`` imported or assigned from pytest, including ``functools.partial``
with literal fixture options. A subscripted mark
list counts only when its literal list and integer index resolve to a solver mark. Lists
with starred elements receive no credit. Straight-line item or slice writes
invalidate the whole list, and unpacked names lose their previous credit.
Method calls and conditional mutations are not tracked. Module and class
functions count as helpers even when named like tests. ``scripts/ci/orcfxapi_reach_audit.py``
finds the ``src``-helper reaches at run time with a recording stand-in for
OrcFxAPI (#5278).
"""

from __future__ import annotations

import ast
from dataclasses import dataclass, field
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
TESTS = ROOT / "tests"
API = "OrcFxAPI"
DYNAMIC_IMPORTS = {"importorskip", "import_module", "__import__"}
FUNCS = (ast.FunctionDef, ast.AsyncFunctionDef)


def _is_api_call(node: ast.AST) -> bool:
    """``importorskip("OrcFxAPI")`` and the like: binds the real module."""
    if not isinstance(node, ast.Call) or not node.args:
        return False
    first = node.args[0]
    func = node.func
    name = func.attr if isinstance(func, ast.Attribute) else getattr(func, "id", "")
    return name in DYNAMIC_IMPORTS and isinstance(first, ast.Constant) and first.value == API


# Freeze the meaning of each element when its list is created. Never look up
# the original expression again (it may now refer to the list itself).
Mark = bool | list[bool]


def _mark_value(node: ast.expr, bindings: dict[str, Mark]) -> Mark:
    """Interpret a mark expression using the names visible at evaluation time."""
    if isinstance(node, ast.Name):
        return bindings.get(node.id, False)
    if isinstance(node, ast.Call):
        return _mark_value(node.func, bindings) is True
    if isinstance(node, (ast.List, ast.Tuple)):
        # The position of a starred expression is not its expanded length.
        if any(isinstance(item, ast.Starred) for item in node.elts):
            return False
        return [_mark_value(item, bindings) is True for item in node.elts]
    if isinstance(node, ast.Subscript):
        marks = _mark_value(node.value, bindings)
        index = node.slice
        negative = isinstance(index, ast.UnaryOp) and isinstance(index.op, ast.USub)
        if negative:
            index = index.operand
        if not isinstance(marks, list) or not isinstance(index, ast.Constant) or type(index.value) is not int:
            return False
        i = -index.value if negative else index.value
        return -len(marks) <= i < len(marks) and marks[i]
    return (
        isinstance(node, ast.Attribute) and node.attr == "solver"
        and isinstance(node.value, ast.Attribute) and node.value.attr == "mark"
    )


def _api_names(tree: ast.Module) -> set[str]:
    names: set[str] = set()
    for node in ast.walk(tree):
        if isinstance(node, ast.Import):
            for alias in node.names:
                if alias.name.split(".")[0] == API:
                    names.add((alias.asname or alias.name).split(".")[0])
        elif isinstance(node, ast.ImportFrom) and (node.module or "").split(".")[0] == API:
            names.update(alias.asname or alias.name for alias in node.names)
        elif isinstance(node, ast.Assign) and _is_api_call(node.value):
            names.update(t.id for t in node.targets if isinstance(t, ast.Name))
    return names


def _direct_reach(node: ast.AST, api: set[str]) -> bool:
    return any(
        (isinstance(sub, ast.Name) and isinstance(sub.ctx, ast.Load) and sub.id in api)
        or _is_api_call(sub)
        for sub in ast.walk(node)
    )


def _names(node: ast.AST) -> set[str]:
    """Bare names and ``self.x`` / ``cls.x`` attributes loaded in a body."""
    out: set[str] = set()
    for sub in ast.walk(node):
        if isinstance(sub, ast.Name) and isinstance(sub.ctx, ast.Load):
            out.add(sub.id)
        elif (
            isinstance(sub, ast.Attribute)
            and isinstance(sub.value, ast.Name)
            and sub.value.id in {"self", "cls"}
        ):
            out.add(sub.attr)
    return out


def _params(fn: ast.AST) -> set[str]:
    a = fn.args
    return {p.arg for p in [*a.posonlyargs, *a.args, *a.kwonlyargs]}


# Cannot collide with a Python argument name.
_AUTOUSE = "<autouse>"


# pytest's fixture decorators; ``yield_fixture`` is the deprecated alias.
FIXTURE_DECORATORS = frozenset({"fixture", "yield_fixture"})


FixtureOptions = tuple[str | None, bool]


def _fixture_options(expr: ast.expr, aliases: dict[str, FixtureOptions],
                     partials: set[str]) -> FixtureOptions | None:
    """Resolve a decorator AST using visible fixture aliases and partial imports."""
    if isinstance(expr, ast.Name):
        return aliases.get(expr.id)
    if isinstance(expr, ast.Attribute) and expr.attr in FIXTURE_DECORATORS:
        return None, False
    if not isinstance(expr, ast.Call):
        return None
    target = expr.func
    if expr.args and (
        isinstance(target, ast.Name) and target.id in partials
        or isinstance(target, ast.Attribute) and target.attr == "partial"
    ):
        target = expr.args[0]
    options = _fixture_options(target, aliases, partials)
    if options is None:
        return None
    keywords = {kw.arg: kw.value.value for kw in expr.keywords if isinstance(kw.value, ast.Constant)}
    name, autouse = options
    return keywords.get("name", name), bool(keywords.get("autouse", autouse))


def _usefixtures(marks) -> set[str]:
    return {
        arg.value for mark in marks for call in ast.walk(mark)
        if isinstance(call, ast.Call) and isinstance(call.func, ast.Attribute)
        and call.func.attr == "usefixtures"
        for arg in call.args if isinstance(arg, ast.Constant) and isinstance(arg.value, str)
    }


def _scope_fixtures(body) -> set[str]:
    return _usefixtures(n.value for n in body if isinstance(n, ast.Assign)
                        and any(isinstance(t, ast.Name) and t.id == "pytestmark" for t in n.targets))


def _close(defs: dict[str, ast.AST], api: set[str], helpers: set[str], fixtures: set[str],
           fixture_defs: dict[ast.AST, FixtureOptions]):
    """Follow helpers and fixture dependencies to a fixed point by public name."""
    helpers, fixtures = set(helpers), set(fixtures)
    pending = dict(defs)
    while pending:
        previous = len(pending)
        for name, fn in list(pending.items()):
            if _direct_reach(fn, api) or _names(fn) & helpers or _params(fn) & fixtures:
                fixture = fixture_defs.get(fn)
                if fixture is None:
                    helpers.add(name)
                else:
                    public, autouse = fixture
                    fixtures.add(public or name)
                    if autouse:
                        fixtures.add(_AUTOUSE)
                del pending[name]
        if len(pending) == previous:
            break
    return helpers, fixtures


def _is_main_guard(node: ast.AST) -> bool:
    """``if __name__ == "__main__":`` -- its body does not run when pytest imports the module.

    Only a single exact equality between ``__name__`` and ``"__main__"`` (either
    operand order) qualifies; ``!=``, ``not``, ``or`` and chained comparisons
    can be true on import.  The guard's ``else``/``elif`` branches do run.
    """
    if not isinstance(node, ast.If) or not isinstance(node.test, ast.Compare):
        return False
    test = node.test
    if len(test.ops) != 1 or not isinstance(test.ops[0], ast.Eq):
        return False
    operands = (test.left, test.comparators[0])
    return any(
        isinstance(name, ast.Name)
        and name.id == "__name__"
        and isinstance(value, ast.Constant)
        and value.value == "__main__"
        for name, value in (operands, operands[::-1])
    )


def _definition_time(fn: ast.AST):
    """Parts of a ``def`` evaluated when the definition runs, not when it is called."""
    yield from fn.decorator_list
    yield from fn.args.defaults
    yield from (d for d in fn.args.kw_defaults if d is not None)


def _import_time(body: list[ast.stmt], scope: ast.ClassDef | None = None):
    """Expressions and simple statements executed when pytest imports the module.

    That is module-level code and every class body (at any nesting), plus the
    decorators and argument defaults of each ``def`` and the decorators, bases
    and keywords of each ``class`` among them -- including a solver-marked
    test's ``parametrize`` arguments.  Function bodies and the body of an
    exact ``__name__ == "__main__"`` guard are not executed on import; the
    guard's test and its ``else``/``elif`` branches are.

    Each expression comes with the innermost class whose body evaluates it
    (``None`` at module level), so the caller can resolve that class's helpers.
    """
    for node in body:
        if _is_main_guard(node):
            yield node.test, scope
            yield from _import_time(node.orelse, scope)
            continue
        if isinstance(node, FUNCS):
            yield from ((part, scope) for part in _definition_time(node))
        elif isinstance(node, ast.ClassDef):
            yield from ((part, scope) for part in (*node.decorator_list, *node.bases, *node.keywords))
            yield from _import_time(node.body, node)
        else:
            yield from _statement_parts(node, scope)


_BLOCK_ITEMS = (ast.stmt, ast.excepthandler, ast.match_case)


def _statement_parts(node: ast.stmt, scope: ast.ClassDef | None = None):
    """A simple statement whole; a compound one as its own expressions and blocks."""
    fields = [value for _, value in ast.iter_fields(node)]
    blocks = [v for v in fields if isinstance(v, list) and v and isinstance(v[0], _BLOCK_ITEMS)]
    if not blocks:
        yield node, scope
        return
    for value in fields:
        if isinstance(value, ast.AST):
            yield value, scope
        elif isinstance(value, list) and value and isinstance(value[0], ast.withitem):
            yield from ((item, scope) for item in value)
    for block in blocks:
        for item in block:
            if isinstance(item, ast.excepthandler):
                if item.type is not None:
                    yield item.type, scope
                yield from _import_time(item.body, scope)
            elif isinstance(item, ast.match_case):
                if item.guard is not None:
                    yield item.guard, scope
                yield from _import_time(item.body, scope)
            else:
                yield from _import_time([item], scope)


def _executed(node: ast.AST):
    """``ast.walk`` without entering a lambda body, which runs only when called."""
    yield node
    for child in ast.iter_child_nodes(node):
        if isinstance(node, ast.Lambda) and child is node.body:
            continue
        yield from _executed(child)


@dataclass
class Module:
    path: Path
    tree: ast.Module
    api: set[str]
    marked: set[ast.AST] = field(default_factory=set)
    fixture_defs: dict[ast.AST, FixtureOptions] = field(default_factory=dict)

    @classmethod
    def parse(cls, path: Path) -> "Module":
        """Read a UTF-8 Python source file and bind its module and class scopes."""
        tree = ast.parse(path.read_text(encoding="utf-8"), filename=str(path))
        mod = cls(path, tree, _api_names(tree))
        mod._bind(tree, {}, {name: (None, False) for name in FIXTURE_DECORATORS}, set())
        return mod

    def _bind(self, scope: ast.Module | ast.ClassDef, marks: dict[str, Mark],
              aliases: dict[str, FixtureOptions], partials: set[str]) -> None:
        """Evaluate straight-line module and class bindings in source order.

        Each scope receives its visible mark, fixture and partial bindings.
        Decorators run at definition time. Pytest reads the final pytestmark of
        each scope after import, including marks assigned after the tests.
        """
        for node in scope.body:
            if isinstance(node, ast.ImportFrom):
                source = (node.module or "").split(".")[0]
                for alias in node.names:
                    if node.module == "functools" and alias.name == "partial":
                        partials.add(alias.asname or alias.name)
                    elif source in {"pytest", "_pytest"} and alias.name in FIXTURE_DECORATORS:
                        aliases[alias.asname or alias.name] = (None, False)
            elif isinstance(node, (ast.Assign, ast.AnnAssign)) and node.value is not None:
                targets = node.targets if isinstance(node, ast.Assign) else [node.target]
                value = _mark_value(node.value, marks)
                options = _fixture_options(node.value, aliases, partials)
                for target in targets:
                    # Do not simulate unpacking or list edits. Clear the shared
                    # list in place so aliases (including pytestmark) lose credit.
                    for part in ast.walk(target):
                        match part:
                            case ast.Name(id=name, ctx=ast.Store()):
                                marks.pop(name, None)
                                aliases.pop(name, None)
                                partials.discard(name)
                            case ast.Subscript(value=ast.Name(id=name), ctx=ast.Store()):
                                previous = marks.get(name)
                                if isinstance(previous, list):
                                    previous.clear()
                    if isinstance(target, ast.Name):
                        marks[target.id] = value
                        if options is not None:
                            aliases[target.id] = options
            elif isinstance(node, (*FUNCS, ast.ClassDef)):
                for decorator in node.decorator_list:
                    if _mark_value(decorator, marks) is True:
                        self.marked.add(node)
                    options = _fixture_options(decorator, aliases, partials)
                    if options is not None:
                        self.fixture_defs[node] = options
                if isinstance(node, ast.ClassDef):
                    local = marks.copy()
                    local.pop("pytestmark", None)
                    self._bind(node, local, aliases.copy(), partials.copy())
                marks.pop(node.name, None)
                aliases.pop(node.name, None)
                partials.discard(node.name)
        applied = marks.get("pytestmark", False)
        if applied is True or isinstance(applied, list) and any(applied):
            self.marked.add(scope)

    def _close(self, defs, helpers, fixtures):
        return _close(defs, self.api, helpers, fixtures, self.fixture_defs)

    def _defs(self, body: list[ast.stmt]) -> dict[str, ast.AST]:
        """Index all direct function definitions in a module or class statement list."""
        return {n.name: n for n in body if isinstance(n, FUNCS)}

    def reaching_fixtures(self, outer: set[str]) -> set[str]:
        return self._close(self._defs(self.tree.body), set(), outer)[1]

    def violations(self, outer: set[str], base: Path) -> list[str]:
        """Unmarked tests that reach OrcFxAPI, and import-time OrcFxAPI calls.

        An import-time call (module level, a class body, a decorator such as
        ``parametrize``, or an argument default) runs during collection, before
        deselection can act, so it is reported whatever the markers say.
        """
        rel = self.path.relative_to(base).as_posix()
        helpers, fixtures = self._close(self._defs(self.tree.body), set(), outer)
        # A class body sees its own defs (any name) as well as the module's.
        scope_helpers: dict[ast.ClassDef | None, set[str]] = {None: helpers}

        def callable_helpers(scope):
            if scope not in scope_helpers:
                scope_helpers[scope] = self._close(self._defs(scope.body), helpers, fixtures)[0]
            return scope_helpers[scope]

        lines = {
            sub.lineno
            for node, scope in _import_time(self.tree.body)
            for sub in _executed(node)
            if isinstance(sub, ast.Call) and (
                _direct_reach(sub.func, self.api)
                or isinstance(sub.func, ast.Name) and sub.func.id in callable_helpers(scope)
            )
        }
        found = [f"{rel}:{line} calls OrcFxAPI at import time" for line in sorted(lines)]
        if self.tree in self.marked:
            return found
        requested = _scope_fixtures(self.tree.body)
        for node in self.tree.body:
            if isinstance(node, FUNCS) and node.name.startswith("test"):
                if self._reaches(node, helpers, fixtures, requested) and node not in self.marked:
                    found.append(f"{rel}::{node.name}")
            elif isinstance(node, ast.ClassDef) and node.name.startswith("Test"):
                found.extend(self._class_violations(node, helpers, fixtures, rel, requested))
        return found

    def _class_violations(self, cls_node, helpers, fixtures, rel, requested) -> list[str]:
        if cls_node in self.marked:
            return []
        requested = requested | _usefixtures(cls_node.decorator_list) | _scope_fixtures(cls_node.body)
        helpers, fixtures = self._close(self._defs(cls_node.body), helpers, fixtures)
        return [
            f"{rel}::{cls_node.name}::{n.name}"
            for n in cls_node.body
            if isinstance(n, FUNCS)
            and n.name.startswith("test")
            and self._reaches(n, helpers, fixtures, requested)
            and n not in self.marked
        ]

    def _reaches(self, fn, helpers: set[str], fixtures: set[str], requested: set[str]) -> bool:
        active = requested | _params(fn) | _usefixtures(fn.decorator_list) | {_AUTOUSE}
        return _direct_reach(fn, self.api) or bool(_names(fn) & helpers) or bool(active & fixtures)


def _collected(path: Path) -> bool:
    name = path.name
    return name == "conftest.py" or (
        name.endswith(".py") and (name.startswith("test_") or name.endswith("_test.py"))
    )


def scan(root: Path = TESTS, base: Path = ROOT) -> list[str]:
    """Return every unmarked OrcFxAPI reach in test modules under ``root``."""
    paths = [p for p in sorted(root.rglob("*.py")) if "__pycache__" not in p.parts and _collected(p)]
    texts = {p: p.read_text(encoding="utf-8", errors="replace") for p in paths}
    # Reaching fixtures of a conftest.py apply to its directory subtree; shallow
    # conftest files go first so a deeper one sees its ancestors' fixtures.
    inherited: dict[Path, set[str]] = {}

    def outer_for(directory: Path) -> set[str]:
        return set().union(
            *(names for d, names in inherited.items() if d == directory or d in directory.parents)
        )

    for path in sorted((p for p in paths if p.name == "conftest.py"), key=lambda p: len(p.parts)):
        outer = outer_for(path.parent)
        if API in texts[path] or outer:
            fixtures = Module.parse(path).reaching_fixtures(outer) - outer
            if fixtures:
                inherited[path.parent] = fixtures
    found: list[str] = []
    for path in paths:
        outer = set() if path.name == "conftest.py" else outer_for(path.parent)
        if API not in texts[path] and not outer:
            continue
        found.extend(Module.parse(path).violations(outer, base))
    return found


def test_every_test_that_reaches_orcfxapi_is_solver_marked():
    """A licensed host must never start solver work without ``-m solver``."""
    missing = scan()
    assert not missing, (
        "These tests reach OrcFxAPI without pytest.mark.solver (mark the test, "
        "its class, or the module's pytestmark):\n  " + "\n  ".join(missing)
    )


# --- the scan's own rules, on constructed modules -------------------------


def _scan_text(tmp_path: Path, files: dict[str, str]) -> list[str]:
    for rel, text in files.items():
        target = tmp_path / rel
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(text, encoding="utf-8")
    return [v.split("::", 1)[-1] for v in scan(tmp_path / "tests", tmp_path)]


GATED = "import pytest\ntry:\n    import OrcFxAPI\n    HAS = True\nexcept ImportError:\n    HAS = False\n"


@pytest.mark.parametrize(
    "body, expected",
    [
        # The pattern that started licensed work: gated on the import only.
        ("@pytest.mark.skipif(not HAS, reason='x')\ndef test_a():\n    OrcFxAPI.Model()\n", ["test_a"]),
        ("@pytest.mark.solver\ndef test_a():\n    OrcFxAPI.Model()\n", []),
        ("pytestmark = pytest.mark.solver\ndef test_a():\n    OrcFxAPI.Model()\n", []),
        ("pytestmark = [pytest.mark.solver]\ndef test_a():\n    OrcFxAPI.Model()\n", []),
        # A mark list bound to a module-level name.
        ("lic = [pytest.mark.solver]\n@lic[0]\ndef test_a():\n    OrcFxAPI.Model()\n", []),
        # Through a helper, a helper chain, a fixture and a fixture chain.
        ("def _h():\n    return OrcFxAPI.Model()\ndef test_a():\n    _h()\n", ["test_a"]),
        ("def _h():\n    OrcFxAPI.Model()\ndef _g():\n    _h()\ndef test_a():\n    _g()\n", ["test_a"]),
        (
            "@pytest.fixture\ndef m():\n    return OrcFxAPI.Model()\n"
            "@pytest.fixture\ndef n(m):\n    return m\ndef test_a(n):\n    pass\n",
            ["test_a"],
        ),
        # Classes: an unmarked reaching method fails, a marked class passes,
        # a same-class helper counts, a non-reaching sibling is not reported.
        (
            "class TestA:\n    def _h(self):\n        OrcFxAPI.Model()\n"
            "    def test_x(self):\n        self._h()\n    def test_y(self):\n        pass\n",
            ["TestA::test_x"],
        ),
        ("@pytest.mark.solver\nclass TestA:\n    def test_x(self):\n        OrcFxAPI.Model()\n", []),
        ("class TestA:\n    pytestmark = pytest.mark.solver\n    def test_x(self):\n        OrcFxAPI.Model()\n", []),
        # importorskip binds the real module, also inside a decorator.
        ("def test_a():\n    api = pytest.importorskip('OrcFxAPI')\n    api.Model()\n", ["test_a"]),
        ("@pytest.mark.skipif(not pytest.importorskip('OrcFxAPI'), reason='x')\ndef test_a():\n    pass\n", ["test_a"]),
        ("from OrcFxAPI import Model as M\ndef test_a():\n    M()\n", ["test_a"]),
        # Probes, unused imports and tests that never touch the API pass.
        ("def test_a():\n    assert HAS in (True, False)\n", []),
        ("def test_a():\n    import importlib.util\n    importlib.util.find_spec('OrcFxAPI')\n", []),
        # A local variable named like a helper elsewhere is not a fixture match.
        ("def test_a(tmp_path):\n    model = 1\n    assert model\n", []),
    ],
)
def test_scan_rules(tmp_path, body, expected):
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == expected


def test_scan_reports_import_time_calls_even_in_a_marked_module(tmp_path):
    found = _scan_text(
        tmp_path,
        {"tests/test_m.py": GATED + "pytestmark = pytest.mark.solver\nM = OrcFxAPI.Model()\n"},
    )
    assert found == ["tests/test_m.py:8 calls OrcFxAPI at import time"]


@pytest.mark.parametrize(
    "body, line",
    [
        # Class bodies run on import, also in a solver-marked class or module.
        ("class TestA:\n    model = OrcFxAPI.Model()\n", 8),
        ("@pytest.mark.solver\nclass TestA:\n    model = OrcFxAPI.Model()\n", 9),
        (
            "pytestmark = pytest.mark.solver\nclass TestA:\n    class Inner:\n"
            "        m = OrcFxAPI.Model()\n",
            10,
        ),
        # Decorator arguments run at definition, before deselection.
        (
            "@pytest.mark.solver\n@pytest.mark.parametrize('m', [OrcFxAPI.Model()])\n"  # identifier-gate: example
            "def test_a(m):\n    pass\n",
            8,
        ),
        (
            "class TestA:\n    @pytest.mark.solver\n"
            "    @pytest.mark.parametrize('m', [OrcFxAPI.Model()])\n"
            "    def test_a(self, m):\n        pass\n",
            9,
        ),
        ("@pytest.fixture(params=[OrcFxAPI.Model()])\ndef m(request):\n    pass\n", 7),
        # Argument defaults run at definition too.
        ("@pytest.mark.solver\ndef test_a(m=OrcFxAPI.Model()):\n    pass\n", 8),
        ("@pytest.mark.solver\ndef test_a(*, m=OrcFxAPI.Model()):\n    pass\n", 8),
        ("class TestA:\n    def test_a(self, m=OrcFxAPI.Model()):\n        pass\n", 8),
        # Class decorators, bases and keywords.
        ("@pytest.mark.usefixtures(OrcFxAPI.Model())\nclass TestA:\n    pass\n", 7),
        ("class TestA(OrcFxAPI.Model()):\n    pass\n", 7),
        ("class TestA(metaclass=OrcFxAPI.Meta()):\n    pass\n", 7),
        # Compound statements: their tests, iterables and context managers run.
        ("if OrcFxAPI.Model():\n    pass\n", 7),
        ("for m in OrcFxAPI.Models():\n    pass\n", 7),
        ("with OrcFxAPI.Model() as m:\n    pass\n", 7),  # identifier-gate: example
        ("try:\n    pass\nexcept ImportError:\n    M = OrcFxAPI.Model()\n", 10),
    ],
)
def test_scan_reports_collection_time_calls(tmp_path, body, line):
    found = _scan_text(tmp_path, {"tests/test_m.py": GATED + body})
    assert f"tests/test_m.py:{line} calls OrcFxAPI at import time" in found


@pytest.mark.parametrize(
    "body",
    [
        # Code that runs only when called is not an import-time call.
        "@pytest.mark.solver\ndef test_a(m=None):\n    OrcFxAPI.Model()\n",
        "@pytest.mark.solver\nclass TestA:\n    def test_a(self):\n        OrcFxAPI.Model()\n",
        "pytestmark = pytest.mark.solver\nMAKE = lambda: OrcFxAPI.Model()\n",
        (
            "@pytest.mark.solver\n@pytest.mark.parametrize('m', [lambda: OrcFxAPI.Model()])\n"  # identifier-gate: example
            "def test_a(m):\n    pass\n"
        ),
    ],
)
def test_scan_does_not_report_call_time_code(tmp_path, body):
    found = _scan_text(tmp_path, {"tests/test_m.py": GATED + body})
    assert not [f for f in found if "import time" in f]


@pytest.mark.parametrize(
    "body",
    [
        "if __name__ == '__main__':\n    OrcFxAPI.Model()\n",
        "if '__main__' == __name__:\n    OrcFxAPI.Model()\n",
        "if __name__ == '__main__':\n    OrcFxAPI.Model()\nelse:\n    pass\n",
        # An elif guard runs its body only under ``__main__`` too.
        "if HAS:\n    pass\nelif __name__ == '__main__':\n    OrcFxAPI.Model()\n",
        "class TestA:\n    if __name__ == '__main__':\n        m = OrcFxAPI.Model()\n",
    ],
)
def test_scan_ignores_the_main_guard(tmp_path, body):
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == []


@pytest.mark.parametrize(
    "body, line",
    [
        # Only exact equality with "__main__" is a guard; these run on import.
        ("if __name__ != '__main__':\n    M = OrcFxAPI.Model()\n", 8),
        ("if '__main__' != __name__:\n    M = OrcFxAPI.Model()\n", 8),
        ("if not __name__ == '__main__':\n    M = OrcFxAPI.Model()\n", 8),
        ("if __name__ == '__main__' or HAS:\n    M = OrcFxAPI.Model()\n", 8),
        ("if __name__ == '__main__' == __name__:\n    M = OrcFxAPI.Model()\n", 8),
        # The else and elif branches of a guard run on import.
        ("if __name__ == '__main__':\n    pass\nelse:\n    M = OrcFxAPI.Model()\n", 10),
        ("if '__main__' == __name__:\n    pass\nelse:\n    M = OrcFxAPI.Model()\n", 10),
        ("if __name__ == '__main__':\n    pass\nelif HAS:\n    M = OrcFxAPI.Model()\n", 10),
        ("if __name__ == '__main__':\n    pass\nelif OrcFxAPI.Model():\n    pass\n", 9),
        (
            "if __name__ == '__main__':\n    pass\nelif HAS:\n    pass\n"
            "else:\n    M = OrcFxAPI.Model()\n",
            12,
        ),
        (
            "class TestA:\n    if __name__ == '__main__':\n        pass\n"
            "    else:\n        m = OrcFxAPI.Model()\n",
            11,
        ),
    ],
)
def test_scan_reports_code_the_main_guard_does_not_cover(tmp_path, body, line):
    found = _scan_text(tmp_path, {"tests/test_m.py": GATED + body})
    assert f"tests/test_m.py:{line} calls OrcFxAPI at import time" in found


def test_scan_follows_conftest_fixtures_into_their_subtree_only(tmp_path):
    found = _scan_text(
        tmp_path,
        {
            "tests/a/conftest.py": (
                "import pytest\nimport OrcFxAPI\n@pytest.fixture\ndef model():\n"  # identifier-gate: example
                "    return OrcFxAPI.Model()\n"
            ),
            "tests/a/b/conftest.py": "import pytest\n@pytest.fixture\ndef wrapped(model):\n    return model\n",  # identifier-gate: example
            "tests/a/b/test_m.py": "def test_a(wrapped):\n    pass\ndef test_b():\n    pass\n",
            "tests/c/test_m.py": "def test_a(model):\n    pass\n",
        },
    )
    assert found == ["test_a"]


def test_scan_reads_the_named_test_file_patterns_only(tmp_path):
    body = GATED + "def test_a():\n    OrcFxAPI.Model()\n"
    found = _scan_text(
        tmp_path,
        {"tests/smoke_test.py": body, "tests/helper.py": body, "tests/scripts/run.py": body},
    )
    assert found == ["test_a"]


def test_solver_mark_on_one_parameter_does_not_cover_siblings(tmp_path):
    body = (
        "@pytest.mark.parametrize('n', [pytest.param(1, marks=pytest.mark.solver), 2])\n"
        "def test_model(n):\n    OrcFxAPI.Model()\n"
    )
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == ["test_model"]


def test_collection_calls_reaching_helper_before_deselection(tmp_path):
    body = (
        "def make_model():\n    return OrcFxAPI.Model()\n"
        "@pytest.mark.solver\n"
        "@pytest.mark.parametrize('m', [make_model()])\n"
        "def test_loaded(m):\n    pass\n"
    )
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == [
        "tests/test_m.py:10 calls OrcFxAPI at import time"
    ]


def test_marked_test_called_during_collection(tmp_path):
    body = (
        "@pytest.mark.solver\ndef test_model(): return OrcFxAPI.Model()\n"
        "@pytest.mark.solver\n"
        "@pytest.mark.parametrize('model', [test_model()])\n"
        "def test_again(model): pass\n"
    )
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == [
        "tests/test_m.py:10 calls OrcFxAPI at import time"
    ]


@pytest.mark.parametrize("options, decorator, argument", [
    ("autouse=True", "", ""),
    ("", "@pytest.mark.usefixtures('factory')\n", ""),
    ("name='model'", "", "model"),
])
def test_fixture_activation(tmp_path, options, decorator, argument):
    definition = f"@pytest.fixture({options})\ndef factory():\n    return OrcFxAPI.Model()\n"
    tests = f"{decorator}def test_free({argument}):\n    pass\n"
    assert _scan_text(tmp_path, {
        "tests/conftest.py": GATED + definition,
        "tests/test_m.py": "import pytest\n" + tests,
    }) == ["test_free"]


@pytest.mark.parametrize("header, decorator", [
    ("from pytest import fixture as solver_fixture\n", "@solver_fixture\n"),
    ("from pytest import fixture as solver_fixture\n", "@solver_fixture()\n"),
    ("from pytest import fixture\n", "@fixture\n"),
    ("", "@pytest.yield_fixture\n"),
    ("from pytest import yield_fixture as yf\n", "@yf\n"),
    ("solver_fixture = pytest.fixture\n", "@solver_fixture\n"),
])
def test_fixture_decorator_aliases_are_fixtures(tmp_path, header, decorator):
    """A conftest fixture under an aliased or legacy decorator still reaches the API."""
    definition = f"{header}{decorator}def factory():\n    return OrcFxAPI.Model()\n"
    assert _scan_text(tmp_path, {
        "tests/conftest.py": GATED + definition,
        "tests/test_m.py": "def test_free(factory):\n    pass\n",
    }) == ["test_free"]


def test_aliased_autouse_fixture_reaches_every_test(tmp_path):
    definition = ("from pytest import fixture as fx\n@fx(autouse=True)\n"
                  "def factory():\n    return OrcFxAPI.Model()\n")
    assert _scan_text(tmp_path, {
        "tests/conftest.py": GATED + definition,
        "tests/test_m.py": "def test_free():\n    pass\n",
    }) == ["test_free"]


@pytest.mark.parametrize("decorator, expected", [
    # The selected element decides; a list that holds solver elsewhere does not count.
    ("@marks[1]", ["test_a"]),
    ("@marks[-1]", ["test_a"]),
    ("@marks[0]", []),
    ("@marks[-2]", []),
    # Indices that cannot be resolved statically are not credited.
    ("@marks[i]", ["test_a"]),
    ("@marks[5]", ["test_a"]),
    ("@marks[True]", ["test_a"]),
    ("@other[0]", ["test_a"]),
    ("@[pytest.mark.slow, pytest.mark.solver][1]", []),
    ("@[pytest.mark.solver, pytest.mark.slow][1]", ["test_a"]),
])
def test_indexed_mark_list_credits_only_the_selected_mark(tmp_path, decorator, expected):
    body = (
        "i = 0\nmarks = [pytest.mark.solver, pytest.mark.slow]\nother = (pytest.mark.slow,)\n"
        f"{decorator}\ndef test_a():\n    OrcFxAPI.Model()\n"
    )
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == expected


def test_rebinding_a_mark_name_drops_its_credit(tmp_path):
    body = (
        "lic = pytest.mark.solver\nlic = pytest.mark.slow\n"
        "@lic\ndef test_a():\n    OrcFxAPI.Model()\n"
    )
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == ["test_a"]


@pytest.mark.parametrize("helper, line", [
    ("    def make():\n        return OrcFxAPI.Model()\n", 11),
    # A helper named like a test is still a callable in the class body.
    ("    def test_make():\n        return OrcFxAPI.Model()\n", 11),
    # A class-local helper reaching through a module helper.
    ("    def make():\n        return _module_make()\n", 11),
])
def test_class_local_helper_called_at_collection_is_reported(tmp_path, helper, line):
    name = "test_make" if "test_make" in helper else "make"
    body = (
        "def _module_make():\n    return OrcFxAPI.Model()\n"
        f"class TestGroup:\n{helper}"
        f"    @pytest.mark.solver\n    @pytest.mark.parametrize('m', [{name}()])\n"
        "    def test_x(self, m):\n        pass\n"
    )
    found = _scan_text(tmp_path, {"tests/test_m.py": GATED + body})
    # An unmarked ``test_make`` is also reported as a reaching test in its own right.
    assert f"tests/test_m.py:{line + 2} calls OrcFxAPI at import time" in found


def test_class_local_helper_not_called_at_collection_is_not_reported(tmp_path):
    body = (
        "class TestGroup:\n    def make():\n        return OrcFxAPI.Model()\n"
        "    @pytest.mark.solver\n    @pytest.mark.parametrize('m', [make])\n"
        "    def test_x(self, m):\n        pass\n"
    )
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == []


@pytest.mark.parametrize("options, request_args", [
    ("scope='module'", "factory"),
    ("name='model'", "model"),
    ("autouse=True", ""),
])
def test_configured_fixture_alias(tmp_path, options, request_args):
    definition = (
        f"solver_fixture = pytest.fixture({options})\n"
        "@solver_fixture\ndef factory():\n    return OrcFxAPI.Model()\n"
    )
    assert _scan_text(tmp_path, {
        "tests/conftest.py": GATED + definition,
        "tests/test_m.py": f"def test_free({request_args}): pass\n",
    }) == ["test_free"]


@pytest.mark.parametrize("setup, argument", [
    ("from functools import partial\nfx = partial(pytest.fixture, scope='module')", "factory"),
    ("import functools\nfx = functools.partial(pytest.fixture, name='model')", "model"),
    ("from functools import partial as bind\nfx = bind(pytest.fixture, autouse=True)", ""),
])
def test_partial_fixture_in_conftest(tmp_path, setup, argument):
    assert _scan_text(tmp_path, {
        "tests/conftest.py": GATED + f"{setup}\n@fx\ndef factory(): return OrcFxAPI.Model()\n",
        "tests/test_m.py": f"def test_free({argument}): pass\n",
    }) == ["test_free"]


@pytest.mark.parametrize("assignment, decorator", [
    ("marks = [pytest.mark.solver]\nmarks[0] = pytest.mark.slow", "marks[0]"),
    ("mark = pytest.mark.solver\nmark, other = pytest.mark.slow, pytest.mark.solver", "mark"),
    ("pytestmark = [pytest.mark.solver]\npytestmark[:] = [pytest.mark.slow]", "pytest.mark.slow"),
    ("mark = pytest.mark.solver\npair = (None, (pytest.mark.slow,))\n[_, (mark,)] = pair", "mark"),
    ("marks = [pytest.mark.solver]\npytestmark = marks\nmarks[0] = pytest.mark.slow", "pytest.mark.slow"),
])
def test_assignment_discards_stale_solver_credit(tmp_path, assignment, decorator):
    body = f"{assignment}\n@{decorator}\ndef test_a(): OrcFxAPI.Model()\n"
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == ["test_a"]


@pytest.mark.parametrize("before, after, expected", [
    ("mark = pytest.mark.slow\nmarks = [mark]\nmark = pytest.mark.solver", "", ["test_a"]),
    ("mark = pytest.mark.solver\nmarks = [mark]\nmark = pytest.mark.slow", "", []),
    ("marks = [pytest.mark.slow]\nmarks = [marks[0]]", "", ["test_a"]),
    ("marks = [pytest.mark.slow]", "marks = [pytest.mark.solver]", ["test_a"]),
])
def test_mark_bindings_at_evaluation(tmp_path, before, after, expected):
    body = f"{before}\n@marks[0]\ndef test_a(): OrcFxAPI.Model()\n{after}\n"
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == expected


def test_class_mark_bindings_at_evaluation(tmp_path):
    body = (
        "marks = [pytest.mark.solver]\nclass TestGroup:\n"
        "    marks = [pytest.mark.slow]\n    @marks[0]\n"
        "    def test_a(self): OrcFxAPI.Model()\n"
    )
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == ["TestGroup::test_a"]


@pytest.mark.parametrize("extra", [
    "[pytest.mark.slow, pytest.mark.skipif(False, reason='ok')]",
    "get_marks()",
])
def test_starred_list_does_not_grant_solver_by_ast_position(tmp_path, extra):
    body = (
        f"extra = {extra}\nmarks = [*extra, pytest.mark.solver]\n"
        "@marks[1]\ndef test_a(): OrcFxAPI.Model()\n"
    )
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == ["test_a"]
