"""Report tests must not require a row in the shared docs/README.md table.

Issue #8157 and the note in docs/reports/modules/README.md say a report pull
request adds no row to docs/README.md. A report test that asserts such a row
makes that note false, so report tests check that the report folder holds
index.html instead.

``row_asserts`` reads Python source with ``ast``. It reports positive
membership checks (including a directly negated ``not in``) and each
``assertIn`` call, whose left side is a ``reports/modules/<name>/index.html``
text and whose right side names ``docs/README.md``: as one text, as the path
parts ``"docs" / "README.md"``, or through a plain variable assigned from such
an expression (``INDEX = ROOT / "docs/README.md"``, also chains of them).
It tracks plain assignments in source order within functions. It does not
evaluate control flow, resolve attributes (``self.readme``), inspect helper
implementations or check ``.count()`` and ``.find()``.

Accepted input: ``text`` must be a ``str`` holding Python source; anything
else raises ``TypeError``, and source that does not parse raises
``SyntaxError``.
"""
import ast
import re
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SLUG_PATH = re.compile(r"(?<![\w.-])reports/modules/[^/\s]+/index\.html(?![\w./-])")
README = re.compile(r"(?:^|/)docs/README\.md$")
# A literal can end mid-filename or use an escape for any character.
# Only skip parsing if even a prefix of README.md cannot occur.
README_HINT = re.compile(r"""README\.md|R[EADM.m]*['"\\{]|\\(?:[0-7xuUN])""")


def _text(node, aliases):
    """Resolve literal paths and plain names without executing test code."""
    if isinstance(node, ast.Constant) and isinstance(node.value, str):
        return node.value
    if isinstance(node, ast.Name):
        return aliases.get(node.id, "{}")
    if isinstance(node, ast.JoinedStr):
        return "".join(_text(part, aliases) for part in node.values)
    if isinstance(node, (ast.FormattedValue, ast.NamedExpr, ast.Subscript)):
        return _text(node.value, aliases)
    if isinstance(node, ast.BinOp):
        left, right = _text(node.left, aliases), _text(node.right, aliases)
        if isinstance(node.op, ast.Add):
            return left + right
        if isinstance(node.op, ast.Div):
            return left.rstrip("/") + "/" + right
        if isinstance(node.op, ast.Mod):
            return left
    if isinstance(node, ast.Call):
        if isinstance(node.func, ast.Attribute):
            if node.func.attr == "joinpath":
                return "/".join(_text(arg, aliases) for arg in [node.func.value, *node.args])
            if node.func.attr not in {"Path", "join"}:
                return _text(node.func.value, aliases)
        if isinstance(node.func, ast.Name) and node.func.id == "open" and node.args:
            return _text(node.args[0], aliases)
        return "/".join(_text(arg, aliases) for arg in node.args)
    return "{}"


class _RowChecks(ast.NodeVisitor):
    def __init__(self):
        self.aliases = {}
        self.hits = []

    def visit_Module(self, node):
        # A test can use module constants declared below the function.
        for stmt in node.body:
            if isinstance(stmt, (ast.Assign, ast.AnnAssign)):
                self._bind(stmt)
        self.generic_visit(node)

    def visit_FunctionDef(self, node):
        outer = self.aliases
        self.aliases = outer.copy()
        if not isinstance(node, ast.ClassDef):
            for arg in ast.walk(node.args):
                if isinstance(arg, ast.arg):
                    self.aliases.pop(arg.arg, None)
        self.generic_visit(node)
        self.aliases = outer

    visit_AsyncFunctionDef = visit_ClassDef = visit_FunctionDef

    def _bind(self, node):
        if node.value is None:
            return
        targets = node.targets if isinstance(node, ast.Assign) else [node.target]
        value = _text(node.value, self.aliases)
        for target in targets:
            if isinstance(target, ast.Name):
                self.aliases[target.id] = value

    def visit_Assign(self, node):
        self.generic_visit(node)
        self._bind(node)

    visit_AnnAssign = visit_NamedExpr = visit_Assign

    def _check(self, node, left, right):
        if SLUG_PATH.search(_text(left, self.aliases)) and README.search(_text(right, self.aliases)):
            self.hits.append(node.lineno)

    def visit_Compare(self, node):
        self.generic_visit(node)
        left = node.left
        for op, right in zip(node.ops, node.comparators):
            if isinstance(op, ast.In):
                self._check(node, left, right)
            left = right

    def visit_UnaryOp(self, node):
        expr = node.operand
        if isinstance(node.op, ast.Not) and isinstance(expr, ast.Compare) and len(expr.ops) == 1:
            self.generic_visit(expr)
            if isinstance(expr.ops[0], ast.NotIn):
                self._check(expr, expr.left, expr.comparators[0])
        else:
            self.generic_visit(node)

    def visit_Call(self, node):
        self.generic_visit(node)
        if isinstance(node.func, ast.Attribute) and node.func.attr == "assertIn":
            args = dict(zip(("member", "container"), node.args))
            args.update((kw.arg, kw.value) for kw in node.keywords)
            self._check(node, args.get("member"), args.get("container"))


def row_asserts(text):
    if not isinstance(text, str):
        raise TypeError(f"text must be str, got {type(text).__name__}")
    checks = _RowChecks()
    checks.visit(ast.parse(text))
    return checks.hits


CAUGHT = {
    "one_line": 'assert "reports/modules/x/index.html" in (ROOT / "docs/README.md").read_text()',
    "wrapped": 'assert "reports/modules/x/index.html" in (\n        ROOT / "docs/README.md").read_text()',
    "crlf_wrapped": 'assert "reports/modules/x/index.html" in (\r\n    ROOT / "docs/README.md").read_text()',
    "kit_fstring": ('assert f"reports/modules/{spec.slug}/index.html" in '
                    '(ROOT / "docs/README.md").read_text(encoding="utf-8")'),
    "single_quotes": "assert 'reports/modules/x/index.html' in (ROOT / 'docs/README.md').read_text()",
    "split_path": 'assert "reports/modules/x/index.html" in (ROOT / "docs" / "README.md").read_text()',
    "hyphen_slug": 'assert "reports/modules/well-tubulars/index.html" in (ROOT / "docs/README.md").read_text()',
    "no_parens": 'assert "reports/modules/x/index.html" in README.read_text()\nREADME = ROOT / "docs/README.md"',
    "alias": 'INDEX = ROOT / "docs/README.md"\nassert "reports/modules/x/index.html" in INDEX.read_text()',
    "alias_chain": ('DOCS = ROOT / "docs"\nINDEX = DOCS / "README.md"\ntext = INDEX.read_text()\n'
                    'assert "reports/modules/x/index.html" in text'),
    "assert_in": 'self.assertIn("reports/modules/x/index.html", (ROOT / "docs/README.md").read_text())',
    "keywords": ('self.assertIn(container=(ROOT / "docs/README.md").read_text(), '
                 'member="reports/modules/x/index.html")'),
    "mixed": ('self.assertIn("reports/modules/x/index.html", '
              'container=(ROOT / "docs/README.md").read_text())'),
    "row_alias": ('row = f"reports/modules/{slug}/index.html"\n'
                  'assert row in (ROOT / "docs/README.md").read_text()'),
    "split_row": ('assert "reports/modules/" + slug + "/index.html" in '
                  '(ROOT / "docs/README.md").read_text()'),
    "slice": 'assert "reports/modules/x/index.html" in (ROOT / "docs/README.md").read_text()[:]',
    "negated_absence": 'assert not ("reports/modules/x/index.html" not in (ROOT / "docs/README.md").read_text())',
}
NOT_CAUGHT = {
    "empty": "",
    "folder_is_file": 'assert (ROOT / "docs/reports/modules/x/index.html").is_file()',
    "not_in": 'assert "reports/modules/x/index.html" not in (ROOT / "docs/README.md").read_text()',
    "negated_presence": 'assert not ("reports/modules/x/index.html" in (ROOT / "docs/README.md").read_text())',
    "other_readme": ('assert "reports/modules/x/index.html" in '
                     '(ROOT / "docs" / "reports" / "modules" / "README.md").read_text()'),
    "registry_row": 'assert "pipelay/review_clearance.json" in (ROOT / "docs/README.md").read_text()',
    "only_in_a_string": 'NOTE = \'assert "reports/modules/x/index.html" in (ROOT / "docs/README.md")\'',
    "other_docs": 'assert "reports/modules/x/index.html" in (ROOT / "mydocs/README.md").read_text()',
    "backup": 'assert "reports/modules/x/index.html" in (ROOT / "docs/README.md.bak").read_text()',
    "other_page": 'assert "reports/modules/x/index.html.bak" in (ROOT / "docs/README.md").read_text()',
    "nested": ('docs = ROOT / "docs"\n'
               'assert "reports/modules/x/index.html" in (docs / "more" / "README.md").read_text()'),
    "local_names": ('def test_a():\n    index = (ROOT / "docs/README.md").read_text()\n'
                    'def test_b():\n    index = (ROOT / "README.md").read_text()\n'
                    '    assert "reports/modules/x/index.html" in index'),
    "reassigned": ('index = (ROOT / "docs/README.md").read_text()\n'
                   'index = (ROOT / "README.md").read_text()\n'
                   'assert "reports/modules/x/index.html" in index'),
}


@pytest.mark.parametrize("name", sorted(CAUGHT))
def test_pattern_finds_row_asserts(name):
    assert len(row_asserts(CAUGHT[name])) == 1


@pytest.mark.parametrize("name", sorted(NOT_CAUGHT))
def test_pattern_ignores_other_checks(name):
    assert row_asserts(NOT_CAUGHT[name]) == []


@pytest.mark.parametrize("bad", [None, b"assert x", 3, 3.0, float("nan"), True, ["a"]])
def test_row_asserts_refuses_non_text(bad):
    with pytest.raises(TypeError):
        row_asserts(bad)


def test_row_asserts_refuses_malformed_source():
    with pytest.raises(SyntaxError):
        row_asserts('assert "reports/modules/x/index.html" in (')


@pytest.mark.parametrize("filename, source", [
    ("report_test.py", CAUGHT["one_line"]),
    ("test_report.py", 'assert "reports/modules/x/index." "html" in (ROOT / "docs/READ" "ME.md").read_text()'),
    ("test_split.py", 'assert "reports/" "modules/x/index." "html" in (ROOT / "docs/READ" "ME.md").read_text()'),
])
def test_scan_finds_collected_files(tmp_path, filename, source):
    (tmp_path / "tests").mkdir()
    (tmp_path / "tests" / filename).write_text(source, encoding="utf-8")
    assert _offenders(tmp_path) == [f"tests/{filename}"]


def _offenders(root):
    offenders = []
    for path in (root / "tests").rglob("*.py"):
        if not (path.match("test_*.py") or path.match("*_test.py")):
            continue
        text = path.read_text(encoding="utf-8-sig")
        if README_HINT.search(text) and row_asserts(text):
            offenders.append(path.relative_to(root).as_posix())
    return sorted(offenders)


def test_no_report_test_requires_a_docs_readme_row():
    assert _offenders(ROOT) == []
