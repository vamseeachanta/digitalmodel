"""List absolute ``digitalmodel.*`` imports whose module or name cannot be found.

Read-only and static: every tracked ``.py`` file under the scanned folders is
parsed with ``ast``; nothing is imported or executed.  A target is found when:

* the module is a package or module file under ``src/digitalmodel``, directly
  or through the redirects in ``src/digitalmodel/_compat.py``
  (``_FLAT_TO_FULL_PATH`` and ``_FLAT_TO_GROUP``, the deprecated flat paths);
* an imported name is a submodule of that module, or is bound at module level
  in its source (assignment, ``def``, ``class``, import, a ``*`` import that can
  be followed), or the module defines a module-level ``__getattr__``;
* for ``from digitalmodel import X``, X is also one of the lazy aliases in
  ``_LAZY_COMPAT_ATTRS`` or a flat name the package ``__getattr__`` redirects.

Imports inside ``try`` blocks that catch ``ImportError`` (or a broader
exception), inside ``contextlib.suppress(ImportError)`` and inside
``if TYPE_CHECKING:`` are guarded and not reported.

The result is compared with a baseline of known dead imports that may only
shrink: a new dead import and a baseline row that no longer applies both fail.
"""

from __future__ import annotations

import argparse
import ast
import json
from pathlib import Path
import subprocess
import sys
import warnings

REPO_ROOT = Path(__file__).resolve().parents[2]
DEFAULT_FOLDERS = ("src", "scripts", "examples")
BASELINE = REPO_ROOT / "scripts/ci/digitalmodel_import_baseline.txt"
GUARD_EXCEPTIONS = {"ImportError", "ModuleNotFoundError", "Exception", "BaseException"}


class Resolver:
    """Static view of the ``digitalmodel`` package under ``<root>/src``."""

    def __init__(self, root: Path):
        self.src = root / "src"
        self.package = self.src / "digitalmodel"
        compat = self._literals(self.package / "_compat.py")
        self.flat_to_group = compat.get("_FLAT_TO_GROUP", {})
        self.flat_to_full = compat.get("_FLAT_TO_FULL_PATH", {})
        init = self._literals(self.package / "__init__.py")
        self.lazy_attrs = set(init.get("_LAZY_COMPAT_ATTRS", {}))
        self._paths: dict[tuple, Path | None] = {}
        self._names: dict[Path, frozenset | None] = {}
        self._exports: dict[Path, frozenset | None] = {}

    @staticmethod
    def _literals(path: Path) -> dict:
        """Top-level ``NAME = <literal>`` assignments of a file."""
        found = {}
        if not path.is_file():
            return found
        for node in ast.parse(path.read_text(encoding="utf-8")).body:
            target = value = None
            if isinstance(node, ast.Assign) and len(node.targets) == 1:
                target, value = node.targets[0], node.value
            elif isinstance(node, ast.AnnAssign) and node.value is not None:
                target, value = node.target, node.value
            if isinstance(target, ast.Name):
                try:
                    found[target.id] = ast.literal_eval(value)
                except ValueError:
                    pass
        return found

    def _physical(self, parts: list[str]) -> Path | None:
        """File (``__init__.py``/``.py``) or namespace folder for a dotted path."""
        key = tuple(parts)
        if key not in self._paths:
            self._paths[key] = self._find(parts)
        return self._paths[key]

    def _find(self, parts: list[str]) -> Path | None:
        path = self.src
        for index, part in enumerate(parts):
            folder = path / part
            last = index == len(parts) - 1
            if folder.is_dir() and (folder / "__init__.py").is_file():
                path = folder
                if last:
                    return folder / "__init__.py"
                continue
            if last and (path / f"{part}.py").is_file():
                return path / f"{part}.py"
            if folder.is_dir():  # namespace package
                path = folder
                if last:
                    return folder
                continue
            return None
        return None

    def canonical(self, dotted: str) -> str | None:
        """The dotted path a module import loads, or None when nothing is found."""
        parts = dotted.split(".")
        if parts[0] != "digitalmodel":
            return None
        if self._physical(parts) is not None:
            return dotted
        if len(parts) < 2:
            return None
        top, rest = parts[1], parts[2:]
        if top in self.flat_to_full:
            target = ".".join([self.flat_to_full[top], *rest])
        elif top in self.flat_to_group:
            target = ".".join(["digitalmodel", self.flat_to_group[top], top, *rest])
        else:
            return None
        return target if self._physical(target.split(".")) is not None else None

    def names(self, dotted: str) -> frozenset | None:
        """Names bound at module level, or None when any name may exist."""
        path = self._physical(dotted.split("."))
        if path is None or path.is_dir():
            return frozenset()
        if path not in self._names:
            self._names[path] = None  # break * import cycles permissively
            self._names[path] = self._collect(path, dotted)
        return self._names[path]

    def star_names(self, dotted: str) -> frozenset | None:
        """Names a ``*`` import takes: a literal ``__all__``, else public names."""
        bound = self.names(dotted)
        path = self._physical(dotted.split("."))
        exported = self._exports.get(path)
        if exported is not None:
            return exported
        if bound is None:
            return None
        return frozenset(n for n in bound if not n.startswith("_"))

    def _collect(self, path: Path, dotted: str) -> frozenset | None:
        try:
            with warnings.catch_warnings():
                warnings.simplefilter("ignore", SyntaxWarning)
                text = path.read_text(encoding="utf-8")
                tree = ast.parse(text)
        except (SyntaxError, UnicodeDecodeError, ValueError):
            return None
        package = dotted if path.name == "__init__.py" else dotted.rpartition(".")[0]
        bound: set[str] = set()

        def bind_target(target):
            if isinstance(target, ast.Name):
                bound.add(target.id)
            elif isinstance(target, (ast.Tuple, ast.List)):
                for element in target.elts:
                    bind_target(element)
            elif isinstance(target, ast.Starred):
                bind_target(target.value)

        def visit(statements) -> bool:
            for node in statements:
                if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
                    # The package root __getattr__ serves only the lazy aliases
                    # and flat redirects, which has_name checks explicitly.
                    if node.name == "__getattr__" and dotted != "digitalmodel":
                        return False
                    bound.add(node.name)
                elif isinstance(node, ast.Assign):
                    if any(getattr(t, "id", "") == "__all__" for t in node.targets):
                        try:
                            exported = ast.literal_eval(node.value)
                            self._exports[path] = frozenset(str(n) for n in exported)
                        except (ValueError, TypeError):
                            pass
                    for target in node.targets:
                        bind_target(target)
                        if (
                            isinstance(target, ast.Subscript)
                            and isinstance(target.value, ast.Call)
                            and getattr(target.value.func, "id", "") == "globals"
                        ):
                            return False
                elif isinstance(node, (ast.AnnAssign, ast.AugAssign)):
                    bind_target(node.target)
                elif isinstance(node, ast.Import):
                    for alias in node.names:
                        bound.add(alias.asname or alias.name.split(".")[0])
                elif isinstance(node, ast.ImportFrom):
                    for alias in node.names:
                        if alias.name != "*":
                            bound.add(alias.asname or alias.name)
                            continue
                        source = absolute_module(node, package)
                        if source is None or not source.startswith("digitalmodel"):
                            return False
                        canonical = self.canonical(source)
                        star = self.star_names(canonical) if canonical else None
                        if star is None:
                            return False
                        bound.update(star)
                elif isinstance(node, (ast.For, ast.AsyncFor)):
                    bind_target(node.target)
                    if not visit(node.body + node.orelse):
                        return False
                elif isinstance(node, (ast.With, ast.AsyncWith)):
                    for item in node.items:
                        if item.optional_vars is not None:
                            bind_target(item.optional_vars)
                    if not visit(node.body):
                        return False
                elif isinstance(node, (ast.If, ast.While)):
                    if not visit(node.body + node.orelse):
                        return False
                elif isinstance(node, ast.Try) or type(node).__name__ == "TryStar":
                    handlers = [h.body for h in node.handlers]
                    for handler in node.handlers:
                        if handler.name:
                            bound.add(handler.name)
                    body = node.body + node.orelse + node.finalbody
                    if not visit(body + [s for h in handlers for s in h]):
                        return False
                elif isinstance(node, ast.Match):
                    if not visit([s for case in node.cases for s in case.body]):
                        return False
            return True

        if not visit(tree.body):
            return None
        if ":=" in text:
            for node in ast.walk(tree):
                if isinstance(node, ast.NamedExpr):
                    bind_target(node.target)
        return frozenset(bound)

    def has_name(self, module: str, name: str) -> bool:
        """``from <module> import <name>`` will find a submodule or a bound name."""
        if self.canonical(f"{module}.{name}") is not None:
            return True
        canonical = self.canonical(module)
        if canonical is None:
            return False
        if canonical == "digitalmodel" and (
            name in self.lazy_attrs or name in self.flat_to_group
        ):
            return True
        bound = self.names(canonical)
        return bound is None or name in bound


def absolute_module(node: ast.ImportFrom, package: str) -> str | None:
    """Absolute module name of an ``ImportFrom``, resolving relative levels."""
    if node.level == 0:
        return node.module
    parts = package.split(".") if package else []
    if node.level - 1 > len(parts):
        return None
    base = parts[: len(parts) - (node.level - 1)]
    return ".".join(base + ([node.module] if node.module else [])) or None


def _guarding_try(node: ast.Try) -> bool:
    for handler in node.handlers:
        if handler.type is None:
            return True
        types = handler.type.elts if isinstance(handler.type, ast.Tuple) else [handler.type]
        for item in types:
            name = item.attr if isinstance(item, ast.Attribute) else getattr(item, "id", "")
            if name in GUARD_EXCEPTIONS:
                return True
    return False


def _suppresses_import_error(node: ast.With) -> bool:
    for item in node.items:
        call = item.context_expr
        if isinstance(call, ast.Call):
            func = call.func
            name = func.attr if isinstance(func, ast.Attribute) else getattr(func, "id", "")
            if name == "suppress" and any(
                (a.attr if isinstance(a, ast.Attribute) else getattr(a, "id", ""))
                in GUARD_EXCEPTIONS
                for a in call.args
            ):
                return True
    return False


def _is_type_checking(test: ast.expr) -> bool:
    if isinstance(test, ast.Name):
        return test.id == "TYPE_CHECKING"
    return isinstance(test, ast.Attribute) and test.attr == "TYPE_CHECKING"


def unguarded_imports(tree: ast.AST):
    """``Import``/``ImportFrom`` nodes outside import guards, in source order.

    An import is a statement, so only statement lists are followed, not expressions.
    """
    found = []

    def walk(statements, guarded):
        for node in statements:
            if isinstance(node, (ast.Import, ast.ImportFrom)):
                if not guarded:
                    found.append(node)
                continue
            body_guarded = guarded
            if isinstance(node, ast.Try) or type(node).__name__ == "TryStar":
                body_guarded = guarded or _guarding_try(node)
            elif isinstance(node, ast.If):
                body_guarded = guarded or _is_type_checking(node.test)
            elif isinstance(node, (ast.With, ast.AsyncWith)):
                body_guarded = guarded or _suppresses_import_error(node)
            walk(getattr(node, "body", ()), body_guarded)
            for part in (*getattr(node, "handlers", ()), *getattr(node, "cases", ())):
                walk(part.body, guarded)
            walk(getattr(node, "orelse", ()), guarded)
            walk(getattr(node, "finalbody", ()), guarded)

    walk(tree.body, False)
    return found


def file_findings(resolver: Resolver, relpath: str, text: str, redirects=None):
    """Dead imports of one file as (path, line, module, name-or-empty).

    Imports that resolve only through a deprecated ``_compat`` redirect are
    appended to ``redirects`` as (path, line, module, canonical module)."""

    def note(line, module):
        canonical = resolver.canonical(module)
        if redirects is not None and canonical not in (None, module):
            redirects.append((relpath, line, module, canonical))
        return canonical

    with warnings.catch_warnings():
        warnings.simplefilter("ignore", SyntaxWarning)
        tree = ast.parse(text, filename=relpath)
    for node in unguarded_imports(tree):
        if isinstance(node, ast.Import):
            for alias in node.names:
                name = alias.name
                if name.split(".")[0] == "digitalmodel" and note(node.lineno, name) is None:
                    yield relpath, node.lineno, name, ""
            continue
        if node.level or not node.module or node.module.split(".")[0] != "digitalmodel":
            continue
        if note(node.lineno, node.module) is None:
            yield relpath, node.lineno, node.module, ""
            continue
        for alias in node.names:
            if alias.name != "*" and not resolver.has_name(node.module, alias.name):
                yield relpath, node.lineno, node.module, alias.name


def tracked_python(root: Path, folders) -> list[str]:
    result = subprocess.run(
        ["git", "ls-files", "-z", "--", *folders],
        cwd=root, capture_output=True, check=True,
    )
    return sorted(
        p for p in result.stdout.decode("utf-8").split("\0") if p.endswith(".py")
    )


def scan(root: Path, folders=DEFAULT_FOLDERS):
    """Dead imports, files that could not be parsed and deprecated redirects."""
    resolver = Resolver(root)
    findings, unparsable, redirects = [], [], []
    for relpath in tracked_python(root, folders):
        path = root / relpath
        if not path.is_file():
            continue
        try:
            text = path.read_text(encoding="utf-8")
            findings.extend(file_findings(resolver, relpath, text, redirects))
        except (SyntaxError, UnicodeDecodeError, ValueError) as exc:
            unparsable.append((relpath, type(exc).__name__))
    return findings, unparsable, redirects


def entry(finding) -> tuple[str, str, str]:
    """Baseline key: file, module and name; line numbers are left out."""
    path, _line, module, name = finding
    return path, module, name


def read_baseline(path: Path) -> set:
    entries = set()
    for number, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
        if not line or line.startswith("#"):
            continue
        row = json.loads(line)
        if not (isinstance(row, list) and len(row) == 3 and all(isinstance(i, str) for i in row)):
            raise ValueError(f"invalid baseline entry on line {number}")
        if tuple(row) in entries:
            raise ValueError(f"duplicate baseline entry on line {number}")
        entries.add(tuple(row))
    return entries


def write_baseline(path: Path, entries) -> None:
    with path.open("w", encoding="utf-8", newline="\n") as handle:
        handle.write(
            "# Known dead digitalmodel imports: [file, module, name]; name is empty\n"
            "# when the module itself is missing. This list may only shrink.\n"
        )
        for row in sorted(entries):
            handle.write(json.dumps(list(row)) + "\n")


def describe(finding) -> str:
    path, line, module, name = finding
    if name:
        return f"{path}:{line}: from {module} import {name}: name not found"
    return f"{path}:{line}: {module}: module not found"


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--root", type=Path, default=REPO_ROOT)
    parser.add_argument("--baseline", type=Path, default=None)
    parser.add_argument("--list", action="store_true", help="print every dead import")
    parser.add_argument("--json", action="store_true", help="print findings as JSON")
    parser.add_argument(
        "--deprecated", action="store_true",
        help="also list imports that resolve only through a deprecated _compat redirect",
    )
    parser.add_argument("--write-baseline", action="store_true")
    parser.add_argument("folders", nargs="*", default=list(DEFAULT_FOLDERS))
    args = parser.parse_args(argv)
    root = args.root.resolve()
    baseline = args.baseline or root / "scripts/ci/digitalmodel_import_baseline.txt"
    findings, unparsable, redirects = scan(root, args.folders)
    if args.json:
        print(json.dumps({
            "dead_imports": [dict(zip(("file", "line", "module", "name"), f)) for f in findings],
            "unparsable": [dict(zip(("file", "error"), u)) for u in unparsable],
            "deprecated_redirects": [
                dict(zip(("file", "line", "module", "canonical"), r)) for r in redirects
            ],
        }, indent=1))
        return 0
    if args.write_baseline:
        write_baseline(baseline, {entry(f) for f in findings})
        print(f"Wrote {len({entry(f) for f in findings})} baseline entries")
        return 0
    if args.list:
        for finding in findings:
            print(describe(finding))
    if args.deprecated:
        for path, line, module, canonical in redirects:
            print(f"{path}:{line}: {module}: deprecated redirect to {canonical}")
    for relpath, error in unparsable:
        print(f"{relpath}: not parsed ({error}); its imports are not checked")
    current = {entry(f) for f in findings}
    known = read_baseline(baseline) if baseline.exists() else set()
    # Only rows for files that were scanned can be judged stale.
    scanned = set(tracked_python(root, args.folders))
    known = {row for row in known if row[0] in scanned}
    new = [f for f in findings if entry(f) not in known]
    for finding in new:
        print(f"new dead import: {describe(finding)}")
    for row in sorted(known - current):
        print(f"stale baseline entry (remove it): {json.dumps(list(row))}")
    print(
        f"Dead digitalmodel imports: {len(findings)} ({len(current)} distinct); "
        f"baseline entries: {len(known)}; files not parsed: {len(unparsable)}; "
        f"imports through deprecated redirects (not counted): {len(redirects)}"
    )
    return int(bool(new) or bool(known - current))


if __name__ == "__main__":
    sys.exit(main())
