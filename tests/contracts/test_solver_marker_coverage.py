"""Every test that reaches the licensed OrcFxAPI must carry ``pytest.mark.solver``.

``tests/conftest.py`` deselects ``solver``-marked tests unless the ``-m``
expression names ``solver``.  That protects a host where OrcFxAPI is installed
only if the marker is present: a test gated on ``import OrcFxAPI`` alone starts
licensed solver work (``Model()``, ``LoadData``, ``CalculateStatics``,
``Diffraction().Calculate()``) as soon as the import succeeds.

This is a static scan. Nothing under ``tests/`` is imported. For each collected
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

The scan matches helpers by name and fixtures by parameter name, autouse
and usefixtures. A fixture decorator is ``fixture`` or ``yield_fixture`` imported
or assigned from pytest. Local imports and qualified references resolve within
the indexed test tree. Fixture names may be string literals or names bound to
them, including in partials and local wrappers. Literal ``usefixtures`` names
follow callable and configured marks, including unpacked arguments, combined
lists and uncertain subscripts. Imports replace earlier bindings.
Only a literal integer index into a known, unstarred sequence can select a
solver mark. Class and module ``pytestmark`` bindings are read after import.
Straight-line list writes, augmented assignments and deletions invalidate solver credit
through all aliases and retain possible fixture requests from either side of
the edit. Unpacked names lose their previous credit. Mutating
method calls and conditional edits are not tracked. Collection calls include
bare decorators, simple aliases of helpers and methods on named module classes,
including calls through other helpers and calls to test names.
Tests reaching the solver only through ``src`` helpers are marked by hand.
``scripts/ci/orcfxapi_reach_audit.py``
finds the ``src``-helper reaches at run time with a recording stand-in for
OrcFxAPI (#5278).
"""

from __future__ import annotations

import ast
from dataclasses import dataclass, field
from pathlib import Path
from typing import Literal, NamedTuple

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


class FixtureOptions(NamedTuple):
    name: str | None = None
    autouse: bool = False


@dataclass
class _MarkList:
    """Shared list binding. Edits discard positions but keep possible requests."""

    items: list[Binding] | None
    requests: frozenset[str]


# One value per Python name. Keep literal AST nodes distinct from solver
# credit (True) and the two recognized callables, even for lookalike literals.
Binding = (bool | frozenset[str] | Literal["usefixtures", "partial"] | _MarkList
           | FixtureOptions | ast.Constant | dict[str, "Binding"])
Bindings = dict[str, Binding]
FIXTURE_DECORATORS: Bindings = dict.fromkeys(("fixture", "yield_fixture"), FixtureOptions())


def _requests(value: Binding) -> frozenset[str]:
    """Literal fixture names in a resolved mark or mark sequence."""
    if isinstance(value, _MarkList):
        return value.requests
    return value if isinstance(value, frozenset) else frozenset()


def _fixture_names(args: list[ast.expr], bindings: Bindings):
    """Read string arguments and starred list or tuple literals from usefixtures."""
    for arg in args:
        if isinstance(arg, ast.Starred) and isinstance(arg.value, (ast.List, ast.Tuple)):
            yield from _fixture_names(arg.value.elts, bindings)
        else:
            value = _resolve(arg, bindings)
            if isinstance(value, ast.Constant) and isinstance(value.value, str):
                yield value.value


def _call_value(node: ast.Call, bindings: Bindings) -> Binding:
    """Resolve a call AST using the names visible at the call site."""
    target = _resolve(node.func, bindings)
    if target is True:
        return True
    if target == "partial" and node.args:
        target = _resolve(node.args[0], bindings)
    if isinstance(target, FixtureOptions):
        name, autouse = target
        for kw in node.keywords:
            value = _resolve(kw.value, bindings)
            if isinstance(value, ast.Constant):
                if kw.arg == "name" and isinstance(value.value, str):
                    name = value.value
                elif kw.arg == "autouse":
                    autouse = bool(value.value)
        return FixtureOptions(name, autouse)
    # A parametrized case can request a fixture without giving its siblings
    # credit for any solver mark on that case.
    return frozenset(
        name for call in ast.walk(node)
        if isinstance(call, ast.Call) and isinstance(call.func, (ast.Name, ast.Attribute))
        and _resolve(call.func, bindings) == "usefixtures"
        for name in _fixture_names(call.args, bindings)
    )


def _resolve(node: ast.expr, bindings: Bindings) -> Binding:
    """Resolve a Python expression AST against its visible names without executing it."""
    if isinstance(node, ast.Name):
        return bindings.get(node.id, False)
    if isinstance(node, ast.Constant):
        return node
    if isinstance(node, ast.Attribute):
        if node.attr == "solver" and isinstance(node.value, ast.Attribute) and node.value.attr == "mark":
            return True
        if node.attr in ("usefixtures", "partial"):
            return node.attr
        if isinstance(node.value, (ast.Name, ast.Attribute)):
            module = _resolve(node.value, bindings)
            if isinstance(module, dict) and node.attr in module:
                return module[node.attr]
        return FIXTURE_DECORATORS.get(node.attr, False)
    if isinstance(node, ast.Call):
        return _call_value(node, bindings)
    if isinstance(node, ast.Starred):
        return _resolve(node.value, bindings)
    if isinstance(node, ast.BinOp) and isinstance(node.op, ast.Add):
        left = _resolve(node.left, bindings)
        right = _resolve(node.right, bindings)
        return _MarkList(None, _requests(left) | _requests(right))
    if isinstance(node, (ast.List, ast.Tuple)):
        items = [_resolve(item, bindings) for item in node.elts]
        requests = frozenset().union(*map(_requests, items))
        # The position of a starred expression is not its expanded length.
        if any(isinstance(item, ast.Starred) for item in node.elts):
            return _MarkList(None, requests)
        return _MarkList([False if isinstance(m, _MarkList) else m for m in items], requests)
    if isinstance(node, ast.Subscript):
        sequence = _resolve(node.value, bindings)
        if not isinstance(sequence, _MarkList):
            return False
        marks = sequence.items
        if isinstance(node.slice, ast.Slice):
            return _MarkList(None, sequence.requests)
        index = node.slice
        negative = isinstance(index, ast.UnaryOp) and isinstance(index.op, ast.USub)
        if negative:
            index = index.operand
        if marks is None or not isinstance(index, ast.Constant) or type(index.value) is not int:
            return sequence.requests
        i = -index.value if negative else index.value
        return -len(marks) <= i < len(marks) and marks[i]
    return False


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


def _callee(func: ast.expr) -> str | None:
    """Bare or directly qualified name of a call target in Python source."""
    if isinstance(func, ast.Name):
        return func.id
    if isinstance(func, ast.Attribute) and isinstance(func.value, ast.Name):
        return f"{func.value.id}.{func.attr}"
    return None


def _names(node: ast.AST, owner: str = "") -> set[str]:
    """Dependencies of a function AST, qualified by its class name when known."""
    out: set[str] = set()
    for sub in ast.walk(node):
        if isinstance(sub, ast.Name) and isinstance(sub.ctx, ast.Load):
            out.add(sub.id)
        elif (
            isinstance(sub, ast.Attribute)
            and isinstance(sub.value, ast.Name)
            and sub.value.id in {"self", "cls"}
        ):
            out.add(f"{owner}.{sub.attr}" if owner else sub.attr)
        elif isinstance(sub, ast.Call) and (name := _callee(sub.func)):
            out.add(name)
    return out


def _params(fn: ast.AST) -> set[str]:
    a = fn.args
    return {p.arg for p in [*a.posonlyargs, *a.args, *a.kwonlyargs]}


# Cannot collide with a Python argument name.
_AUTOUSE = "<autouse>"


def _close(defs: dict[str, ast.AST], api: set[str], helpers: set[str], fixtures: set[str],
           fixture_defs: dict[ast.AST, FixtureOptions]):
    """Follow helpers and fixture dependencies to a fixed point by public name."""
    helpers, fixtures = set(helpers), set(fixtures)
    pending = dict(defs)
    while pending:
        previous = len(pending)
        for name, fn in list(pending.items()):
            owner = name.rpartition(".")[0]
            if _direct_reach(fn, api) or _names(fn, owner) & helpers or _params(fn) & fixtures:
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
        if not isinstance(node, (*FUNCS, ast.ClassDef)):
            yield from _statement_parts(node, scope)
            continue
        for decorator in node.decorator_list:
            # A bare decorator invokes the helper just like an explicit call.
            if isinstance(decorator, (ast.Name, ast.Attribute)):
                call = ast.Call(func=decorator, args=[], keywords=[])
                yield ast.copy_location(call, decorator), scope
            else:
                yield decorator, scope
        if isinstance(node, ast.ClassDef):
            yield from ((part, scope) for part in (*node.bases, *node.keywords))
            yield from _import_time(node.body, node)
        else:
            yield from ((d, scope) for d in node.args.defaults)
            yield from ((d, scope) for d in node.args.kw_defaults if d is not None)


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
    root: Path
    modules: dict[Path, Module | None] = field(repr=False, compare=False)
    bindings: Bindings = field(default_factory=FIXTURE_DECORATORS.copy, repr=False)
    marked: set[ast.AST] = field(default_factory=set)
    fixture_defs: dict[ast.AST, FixtureOptions] = field(default_factory=dict)
    requested: dict[ast.AST, set[str]] = field(default_factory=dict)
    pytestmarks: dict[ast.AST, Binding] = field(default_factory=dict)

    @classmethod
    def parse(cls, path: Path, root: Path, modules: dict[Path, Module | None]) -> Module:
        """Bind one UTF-8 source from the scan's index of local Python files."""
        if (known := modules[path]) is not None:
            return known
        tree = ast.parse(path.read_text(encoding="utf-8"), filename=str(path))
        mod = cls(path, tree, _api_names(tree), root, modules)
        modules[path] = mod  # Circular imports see only names bound so far.
        mod._bind(tree, mod.bindings)
        for scope, value in mod.pytestmarks.items():
            mod._apply(scope, value)
        return mod

    def _exports(self, module: str, node: ast.ImportFrom | ast.Import) -> Bindings:
        """Look up a dotted module name relative to its import statement."""
        level = node.level if isinstance(node, ast.ImportFrom) else 0
        parts = module.split(".")
        if not level and parts[0] in {"pytest", "_pytest"}:
            return FIXTURE_DECORATORS.copy()
        if not level and module == "functools":
            return {"partial": "partial"}
        if level:
            bases = self.path.parents[level - 1:level]
        else:
            bases = (self.path.parent, self.root, self.root.parent)
        for base in bases:
            stem = base.joinpath(*parts)
            for path in (stem.with_suffix(".py"), stem / "__init__.py"):
                if path in self.modules:
                    return self.parse(path, self.root, self.modules).bindings
        return {}

    def _imports(self, node: ast.Import | ast.ImportFrom, bindings: Bindings) -> None:
        """Replace each imported name in the current scope, even for unknown modules."""
        if isinstance(node, ast.ImportFrom):
            module = node.module or ""
            exports = self._exports(module, node)
            for alias in node.names:
                # A package can expose a submodule without naming it in __init__.
                submodule = f"{module}.{alias.name}" if module else alias.name
                bindings[alias.asname or alias.name] = (
                    exports[alias.name] if alias.name in exports else self._exports(submodule, node)
                )
            return
        for alias in node.names:
            exports = self._exports(alias.name, node)
            # "import a.b" binds a, while "import a.b as c" binds c directly.
            *parents, name = (alias.asname or alias.name).split(".")
            namespace = bindings
            for parent in parents:
                child = namespace.get(parent)
                if not isinstance(child, dict):
                    child = namespace[parent] = {}
                namespace = child
            namespace[name] = exports

    def _apply(self, node: ast.AST, value: Binding) -> None:
        """Record resolved marks on a module, class or function definition."""
        if value is True or (isinstance(value, _MarkList) and value.items and True in value.items):
            self.marked.add(node)
        if names := _requests(value):
            self.requested.setdefault(node, set()).update(names)

    def _bind(self, scope: ast.Module | ast.ClassDef | ast.FunctionDef,
              bindings: Bindings) -> FixtureOptions | None:
        """Evaluate straight-line bindings in a module, class or local fixture wrapper.

        Decorators run at definition time. Pytest reads the final pytestmark of
        each scope after import, including marks assigned after the tests.
        A wrapper has its own locals and exports only the returned fixture options.
        """
        wrapper = isinstance(scope, ast.FunctionDef)
        if wrapper:
            for name in _params(scope):
                bindings.pop(name, None)
        for node in scope.body:
            if isinstance(node, ast.Return):
                value = _resolve(node.value, bindings) if node.value else None
                return value if isinstance(value, FixtureOptions) else None
            if isinstance(node, (ast.Import, ast.ImportFrom)):
                self._imports(node, bindings)
            elif isinstance(node, (ast.Assign, ast.AnnAssign, ast.AugAssign, ast.Delete)):
                targets = node.targets if isinstance(node, (ast.Assign, ast.Delete)) else [node.target]
                rhs = None if isinstance(node, ast.Delete) else node.value
                if isinstance(node, ast.AnnAssign) and rhs is None:
                    continue  # An annotation alone leaves the binding intact.
                value = _resolve(rhs, bindings) if rhs is not None else False
                for target in targets:
                    # Never simulate a list edit. Invalidate the shared object
                    # before dropping a name that may have mutated it in place.
                    for part in ast.walk(target):
                        match part:
                            case ast.Name(id=name, ctx=ast.Store() | ast.Del()):
                                previous = bindings.pop(name, None)
                                if not isinstance(node, ast.AugAssign):
                                    continue
                            case ast.Subscript(value=ast.Name(id=name), ctx=ast.Store() | ast.Del()):
                                previous = bindings.get(name)
                            case _:
                                continue
                        if isinstance(previous, _MarkList):
                            previous.items = None
                            previous.requests |= _requests(value)
                            if isinstance(part, ast.Name):
                                bindings[name] = previous
                    if isinstance(node, (ast.Assign, ast.AnnAssign)) and isinstance(target, ast.Name):
                        bindings[target.id] = value
            elif isinstance(node, (*FUNCS, ast.ClassDef)):
                for decorator in node.decorator_list:
                    value = _resolve(decorator, bindings)
                    self._apply(node, value)
                    if isinstance(value, FixtureOptions):
                        self.fixture_defs[node] = value
                if isinstance(node, ast.ClassDef):
                    local = bindings.copy()
                    local.pop("pytestmark", None)
                    self._bind(node, local)
                bindings.pop(node.name, None)
                if node in self.fixture_defs:
                    if wrapper:
                        bindings[node.name] = self.fixture_defs[node]
                elif isinstance(node, ast.FunctionDef) and any(isinstance(s, ast.Return) for s in node.body):
                    # Inspecting a wrapper must not mutate module-level marker lists.
                    local = {k: v for k, v in bindings.items() if not isinstance(v, _MarkList)}
                    options = self._bind(node, local)
                    if options is not None:
                        bindings[node.name] = options
        if not wrapper and "pytestmark" in bindings:
            self.pytestmarks[scope] = bindings["pytestmark"]
        return None

    def _close(self, defs, helpers, fixtures):
        return _close(defs, self.api, helpers, fixtures, self.fixture_defs)

    def _defs(self, body: list[ast.stmt]) -> dict[str, ast.AST]:
        """Index all direct function definitions in a module or class statement list."""
        return {n.name: n for n in body if isinstance(n, FUNCS)}

    def _module_defs(self) -> dict[str, ast.AST]:
        """Index module functions and qualified methods together, keeping class fixtures local."""
        defs = self._defs(self.tree.body)
        for cls in self.tree.body:
            if isinstance(cls, ast.ClassDef):
                for name, fn in self._defs(cls.body).items():
                    if fn not in self.fixture_defs:
                        defs[f"{cls.name}.{name}"] = fn
        return defs

    def reaching_fixtures(self, outer: set[str]) -> set[str]:
        return self._close(self._module_defs(), set(), outer)[1]

    def _collection_lines(self, helpers: set[str], fixtures: set[str]) -> set[int]:
        """Find calls using the reachable helper and fixture names visible during import."""
        # Reuse the dependency search for indirect calls through a live alias.
        # Keep these aliases separate from the indexed function definitions.
        scopes: dict[ast.ClassDef | None, set[str]] = {None: helpers}
        aliases: dict[ast.ClassDef | None, set[str]] = {}
        lines = set()
        for node, scope in _import_time(self.tree.body):
            active = aliases.setdefault(scope, set())
            if None not in scopes:
                scopes[None], _ = self._close(self._module_defs(), aliases[None], fixtures)
            if scope is not None and scope not in scopes:
                defs = self._defs(scope.body)
                inherited = scopes[None] - defs.keys()
                scopes[scope], _ = self._close(defs, inherited | active, fixtures)
            visible = scopes[scope]
            for sub in _executed(node):
                if isinstance(sub, ast.Call) and (
                    _direct_reach(sub.func, self.api) or _callee(sub.func) in visible
                ):
                    lines.add(sub.lineno)
            # Evaluate the right side before replacing a name. A reference
            # alone does not call the helper.
            if isinstance(node, (ast.Assign, ast.AnnAssign)) and node.value is not None:
                targets = node.targets if isinstance(node, ast.Assign) else [node.target]
                names = {t.id for t in targets if isinstance(t, ast.Name)}
                reaches = _callee(node.value) in visible
            elif isinstance(node, (ast.Import, ast.ImportFrom)):
                names = {a.asname or a.name.split(".")[0] for a in node.names}
                reaches = False
            else:
                continue
            if reaches or active & names:
                if reaches:
                    active.update(names)
                else:
                    active.difference_update(names)
                del scopes[scope]
        return lines

    def violations(self, outer: set[str], base: Path) -> list[str]:
        """Report reaches given inherited fixture names and the repository base path.

        An import-time call (module level, a class body, a decorator such as
        ``parametrize``, or an argument default) runs during collection, before
        deselection can act, so it is reported whatever the markers say.
        """
        rel = self.path.relative_to(base).as_posix()
        helpers, fixtures = self._close(self._module_defs(), set(), outer)
        lines = self._collection_lines(helpers, fixtures)
        found = [f"{rel}:{line} calls OrcFxAPI at import time" for line in sorted(lines)]
        if self.tree in self.marked:
            return found
        requested = self.requested.get(self.tree, set())
        for node in self.tree.body:
            if isinstance(node, FUNCS) and node.name.startswith("test"):
                if self._reaches(node, helpers, fixtures, requested) and node not in self.marked:
                    found.append(f"{rel}::{node.name}")
            elif isinstance(node, ast.ClassDef) and node.name.startswith("Test"):
                found.extend(self._class_violations(node, helpers, fixtures, rel, requested))
        return found

    def _class_violations(self, cls_node, helpers, fixtures, rel, requested) -> list[str]:
        """Check a class AST given visible name sets and its relative file path."""
        if cls_node in self.marked:
            return []
        requested = requested | self.requested.get(cls_node, set())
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
        """Check a function AST given helper, fixture and requested name sets."""
        active = requested | _params(fn) | self.requested.get(fn, set()) | {_AUTOUSE}
        return _direct_reach(fn, self.api) or bool(_names(fn) & helpers) or bool(active & fixtures)


def _collected(path: Path) -> bool:
    name = path.name
    return name == "conftest.py" or (
        name.endswith(".py") and (name.startswith("test_") or name.endswith("_test.py"))
    )


def scan(root: Path = TESTS, base: Path = ROOT) -> list[str]:
    """Scan a Python test directory and report reaches relative to its ancestor base."""
    modules: dict[Path, Module | None] = {
        p: None for p in root.rglob("*.py") if "__pycache__" not in p.parts
    }
    paths = sorted(p for p in modules if _collected(p))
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
            fixtures = Module.parse(path, root, modules).reaching_fixtures(outer) - outer
            if fixtures:
                inherited[path.parent] = fixtures
    found: list[str] = []
    for path in paths:
        outer = set() if path.name == "conftest.py" else outer_for(path.parent)
        if API not in texts[path] and not outer:
            continue
        found.extend(Module.parse(path, root, modules).violations(outer, base))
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


@pytest.mark.parametrize("options, argument", [
    ("scope='module'", "factory"),
    ("name='model'", "model"),
    ("autouse=True", ""),
])
def test_local_fixture_wrapper(tmp_path, options, argument):
    definition = (
        f"def module_fixture(fn):\n    return pytest.fixture({options})(fn)\n"
        "@module_fixture\ndef factory(): return OrcFxAPI.Model()\n"
    )
    assert _scan_text(tmp_path, {
        "tests/conftest.py": GATED + definition,
        "tests/test_m.py": f"def test_free({argument}): pass\n",
    }) == ["test_free"]


@pytest.mark.parametrize("assignment, decorator", [
    ("marks = [pytest.mark.solver]\nmarks += [pytest.mark.slow]", "marks[-1]"),
    ("marks = alias = [pytest.mark.solver]\nalias += [pytest.mark.slow]", "marks[-1]"),
    ("marks = [pytest.mark.solver, pytest.mark.slow]\ndel marks[0]", "marks[0]"),
    ("marks = alias = [pytest.mark.solver, pytest.mark.slow]\ndel alias[:1]", "marks[0]"),
    ("pytestmark = alias = [pytest.mark.solver]\nalias *= 0", "pytest.mark.slow"),
])
def test_list_edits_invalidate_solver_aliases(tmp_path, assignment, decorator):
    body = f"{assignment}\n@{decorator}\ndef test_free(): OrcFxAPI.Model()\n"
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == ["test_free"]


@pytest.mark.parametrize("application, expected", [
    ("@model_test\ndef test_free(): pass", ["test_free"]),
    ("@model_test\nclass TestA:\n    def test_free(self): pass", ["TestA::test_free"]),
    ("pytestmark = [model_test]\ndef test_free(): pass", ["test_free", "test_other"]),
])
def test_assigned_usefixtures(tmp_path, application, expected):
    body = (
        "import pytest\nmodel_test = pytest.mark.usefixtures('factory')\n"
        f"{application}\nmodel_test = pytest.mark.slow\n"
        "@model_test\ndef test_other(): pass\n"
    )
    assert _scan_text(tmp_path, {
        "tests/conftest.py": GATED + "@pytest.fixture\ndef factory(): return OrcFxAPI.Model()\n",
        "tests/test_m.py": body,
    }) == expected


def test_class_qualified_collection_helper(tmp_path):
    body = (
        "class TestA:\n    @staticmethod\n    def factory(): return OrcFxAPI.Model()\n"
        "class Other:\n    @staticmethod\n    def factory(): return None\n"
        "safe = Other.factory()\nreference = TestA.factory\n"
        "@pytest.mark.solver\n"
        "@pytest.mark.parametrize('m', [TestA.factory()])\n"
        "def test_again(m): pass\n"
    )
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == [
        "tests/test_m.py:16 calls OrcFxAPI at import time"
    ]


@pytest.mark.parametrize("wrapper", [
    "    decorate = pytest.fixture(scope='module')\n    return decorate(fn)",
    "    result = pytest.fixture(scope='module')(fn)\n    return result",
    "    decorate = pytest.fixture(scope='module')\n    result = decorate(fn)\n    return result",
])
def test_wrapper_local_assignments(tmp_path, wrapper):
    definition = (
        f"def module_fixture(fn):\n{wrapper}\n"
        "@module_fixture\ndef factory(): return OrcFxAPI.Model()\n"
    )
    assert _scan_text(tmp_path, {
        "tests/conftest.py": GATED + definition,
        "tests/test_m.py": "def test_free(factory): pass\ndef test_other(): pass\n",
    }) == ["test_free"]


@pytest.mark.parametrize("edit, application", [
    ("pytestmark += [pytest.mark.usefixtures('factory')]", ""),
    ("pytestmark[0] = pytest.mark.usefixtures('factory')", ""),
    ("alias[:] = [pytest.mark.usefixtures('factory')]", ""),
    ("marks += [pytest.mark.usefixtures('factory')]", "@marks[1]\n"),
])
def test_edited_list_requests_fixture(tmp_path, edit, application):
    binding = "marks" if application else "pytestmark"
    body = (
        f"import pytest\n{binding} = alias = [pytest.mark.slow]\n{edit}\n"
        f"{application}def test_free(): pass\n"
    )
    assert _scan_text(tmp_path, {
        "tests/conftest.py": GATED + "@pytest.fixture\ndef factory(): return OrcFxAPI.Model()\n",
        "tests/test_m.py": body,
    }) == ["test_free"]


def test_usefixtures_callable_alias(tmp_path):
    body = (
        "import pytest\nuse = pytest.mark.usefixtures\n"
        "@use('factory')\ndef test_free(): pass\n"
        "use = pytest.mark.other\n@use('factory')\ndef test_other(): pass\n"
    )
    assert _scan_text(tmp_path, {
        "tests/conftest.py": GATED + "@pytest.fixture\ndef factory(): return OrcFxAPI.Model()\n",
        "tests/test_m.py": body,
    }) == ["test_free"]


def test_collection_through_qualified_method(tmp_path):
    body = (
        "class TestA:\n    @staticmethod\n    def factory(): return OrcFxAPI.Model()\n"
        "class Other:\n    @staticmethod\n    def factory(): return None\n"
        "def safe(): return Other.factory()\nsafe()\n"
        "def make(): return TestA.factory()\n"
        "@pytest.mark.solver\n"
        "@pytest.mark.parametrize('m', [make()])\n"
        "def test_x(m): pass\n"
    )
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == [
        "tests/test_m.py:17 calls OrcFxAPI at import time"
    ]


@pytest.mark.parametrize("options, argument", [
    ("scope='module'", "factory"),
    ("name='model'", "model"),
    ("autouse=True", ""),
])
def test_wrapper_returns_nested_fixture(tmp_path, options, argument):
    definition = (
        "def module_fixture(fn):\n"
        f"    @pytest.fixture({options})\n"
        "    def wrapped(): return fn()\n"
        "    return wrapped\n"
        "@module_fixture\ndef factory(): return OrcFxAPI.Model()\n"
    )
    assert _scan_text(tmp_path, {
        "tests/conftest.py": GATED + definition,
        "tests/test_m.py": f"def test_free({argument}): pass\n",
    }) == ["test_free"]


@pytest.mark.parametrize("source, decorator, argument", [
    ("import shared", "shared.module_fixture", "factory"),
    ("from tests import shared", "shared.module_fixture", "factory"),
    ("import shared as s", "s.module_fixture(name='model')", "model"),
    ("import tests.shared", "tests.shared.module_fixture(autouse=True)", ""),
    ("from shared import module_fixture", "module_fixture", "factory"),
    ("from shared import module_fixture as fx", "fx(name='model')", "model"),
    ("from tests.shared import module_fixture as fx", "fx(autouse=True)", ""),
])
def test_fixture_reexported_by_shared_utility(tmp_path, source, decorator, argument):
    assert _scan_text(tmp_path, {
        "tests/shared.py": "from pytest import fixture as module_fixture\nraise RuntimeError\n",
        "tests/conftest.py": GATED + (
            f"{source}\n@{decorator}\ndef factory(): return OrcFxAPI.Model()\n"
        ),
        "tests/test_m.py": f"def test_free({argument}): pass\n",
    }) == ["test_free"]


@pytest.mark.parametrize("initial, replacement, statement", [
    ("solver", "slow", "OrcFxAPI.Model()"),
    ("slow", "usefixtures('factory')", "pass"),
])
def test_class_pytestmark_reflects_late_alias_edit(tmp_path, initial, replacement, statement):
    body = (
        f"marks = [pytest.mark.{initial}]\n"
        "class TestA:\n    pytestmark = marks\n"
        f"    def test_free(self): {statement}\n"
        f"marks[0] = pytest.mark.{replacement}\n"
    )
    assert _scan_text(tmp_path, {
        "tests/conftest.py": GATED + "@pytest.fixture\ndef factory(): return OrcFxAPI.Model()\n",
        "tests/test_m.py": GATED + body,
    }) == ["TestA::test_free"]


@pytest.mark.parametrize("combined", [
    "[*extra, pytest.mark.slow]",
    "extra + [pytest.mark.slow]",
    "[pytest.mark.slow] + extra",
])
def test_combined_mark_lists_keep_fixture_requests(tmp_path, combined):
    body = (
        "import pytest\nextra = [pytest.mark.usefixtures('factory')]\n"
        f"pytestmark = {combined}\ndef test_free(): pass\n"
    )
    assert _scan_text(tmp_path, {
        "tests/conftest.py": GATED + "@pytest.fixture\ndef factory(): return OrcFxAPI.Model()\n",
        "tests/test_m.py": body,
    }) == ["test_free"]


@pytest.mark.parametrize("target", ["def test_free(): pass", "class TestA: pass"])
def test_bare_helper_decorator_runs_at_collection(tmp_path, target):
    body = (
        "def initialize(fn):\n    OrcFxAPI.Model()\n    return fn\n"
        "@pytest.mark.solver\n"
        f"@initialize\n{target}\n"
    )
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == [
        "tests/test_m.py:11 calls OrcFxAPI at import time"
    ]


@pytest.mark.parametrize("application", [
    "marks = [pytest.mark.usefixtures('factory'), pytest.mark.solver]\npytestmark = marks[:1]",
    "marks = [pytest.mark.usefixtures('factory')]\ni = 0\n@marks[i]",
    "marks = [pytest.mark.usefixtures('factory')]\nsubset = marks[:]\n@subset[0]",
    "@pytest.mark.usefixtures(*['factory'])",
    "use = pytest.mark.usefixtures\n@use(*('other', 'factory'))",
    "@pytest.mark.usefixtures(*['other', *('factory',)])",
])
def test_indirect_fixture_requests(tmp_path, application):
    assert _scan_text(tmp_path, {
        "tests/conftest.py": GATED + "@pytest.fixture\ndef factory(): return OrcFxAPI.Model()\n",
        "tests/test_m.py": f"import pytest\n{application}\ndef test_free(): pass\n",
    }) == ["test_free"]


@pytest.mark.parametrize("statement", [
    "from shared import flag",
    "from shared import slow as flag",
    "from shared import flag as pytestmark",
])
def test_import_replaces_solver_mark(tmp_path, statement):
    name = "pytestmark" if statement.endswith("pytestmark") else "flag"
    decorator = "" if name == "pytestmark" else "@flag\n"
    assert _scan_text(tmp_path, {
        "tests/shared.py": "import pytest\nflag = slow = pytest.mark.slow\n",
        "tests/test_m.py": GATED + (
            f"{name} = pytest.mark.solver\n{statement}\n"
            f"{decorator}def test_free(): OrcFxAPI.Model()\n"
        ),
    }) == ["test_free"]


@pytest.mark.parametrize("binding", [
    "factory = make",
    "first = make\nfactory = first",
    "make = None\ndef make(): return OrcFxAPI.Model()\nfactory = make",
    "class Helpers:\n    @staticmethod\n    def create(): return make()\nfactory = Helpers.create",
])
def test_collection_calls_assigned_helper(tmp_path, binding):
    body = (
        "def make(): return OrcFxAPI.Model()\n"
        f"{binding}\n"
        "@pytest.mark.solver\n"
        "@pytest.mark.parametrize('obj', [factory()])\n"
        "def test_free(obj): pass\n"
        "factory = str\nunused = factory()\n"
    )
    line = (GATED + body).splitlines().index("@pytest.mark.parametrize('obj', [factory()])") + 1
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == [
        f"tests/test_m.py:{line} calls OrcFxAPI at import time"
    ]


@pytest.mark.parametrize("definition", [
    "NAME = 'factory'\n"
    "@pytest.fixture(name=NAME)",
    "PUBLIC = 'factory'\nNAME: str = PUBLIC\n"
    "@pytest.fixture(name=NAME)",
    "NAME = 'factory'\nfx = pytest.fixture(name=NAME)\nNAME = 'unused'\n@fx",
])
def test_fixture_name_bound_to_string(tmp_path, definition):
    assert _scan_text(tmp_path, {
        "tests/conftest.py": GATED + f"{definition}\ndef make(): return OrcFxAPI.Model()\n",
        "tests/test_m.py": "def test_free(factory): pass\ndef test_other(unused): pass\n",
    }) == ["test_free"]


def test_collection_follows_helper_alias_until_import_rebinds_it(tmp_path):
    body = (
        "def make(): return OrcFxAPI.Model()\n"
        "factory = make\n"
        "def indirect(): return factory()\n"
        "indirect()\n"
        "from builtins import str as factory\n"
        "factory()\nindirect()\n"
    )
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == [
        "tests/test_m.py:10 calls OrcFxAPI at import time"
    ]


def test_class_collection_inherits_module_helper_alias(tmp_path):
    body = (
        "def make(): return OrcFxAPI.Model()\n"
        "factory = make\n"
        "class TestGroup:\n"
        "    value = factory()\n"
    )
    assert _scan_text(tmp_path, {"tests/test_m.py": GATED + body}) == [
        "tests/test_m.py:10 calls OrcFxAPI at import time"
    ]
