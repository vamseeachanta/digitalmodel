"""Report tests must not require a row in the shared docs/README.md table.

Issue #8157 and the note in docs/reports/modules/README.md say a report pull
request adds no row to docs/README.md. A report test that asserts such a row
makes that note false, so report tests check that the report folder holds
index.html instead.

``row_asserts`` reads the test source as Python (``ast``), so quoting, line
wrapping and f-strings do not matter. It reports each ``in`` test, and each
``assertIn`` call, whose left side is a ``reports/modules/<name>/index.html``
text and whose right side names ``docs/README.md``: as one text, as the path
parts ``"docs" / "README.md"``, or through a plain variable assigned from such
an expression (``INDEX = ROOT / "docs/README.md"``, also chains of them).
It does not follow attributes (``self.readme``), function calls defined
elsewhere, or other checks such as ``.count()`` or ``.find()``. A ``not in``
test and an ``.is_file()`` check are not row asserts.

Accepted input: ``text`` must be a ``str`` holding Python source; anything
else raises ``TypeError``, and source that does not parse raises
``SyntaxError``.
"""
import ast
import re
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SLUG_PATH = re.compile(r"reports/modules/[^/\s]+/index\.html")


def _strings(node):
    """String parts under ``node`` in source order; f-string fields become {}."""
    fstrings = [sub for sub in ast.walk(node) if isinstance(sub, ast.JoinedStr)]
    inside = {id(value) for f in fstrings for value in f.values}
    parts = [
        (f.lineno, f.col_offset, "".join(
            v.value if isinstance(v, ast.Constant) else "{}" for v in f.values))
        for f in fstrings]
    parts += [
        (sub.lineno, sub.col_offset, sub.value) for sub in ast.walk(node)
        if isinstance(sub, ast.Constant) and isinstance(sub.value, str) and id(sub) not in inside]
    return [text for _, _, text in sorted(parts)]


def _names(node):
    return {sub.id for sub in ast.walk(node) if isinstance(sub, ast.Name)}


def _is_docs(part):
    return part.rstrip("/") == "docs" or part.rstrip("/").endswith("/docs")


def _names_readme(node, aliases):
    parts = _strings(node)
    names = _names(node)
    if any("docs/README.md" in part for part in parts):
        return True
    if any(_is_docs(a) and b == "README.md" for a, b in zip(parts, parts[1:])):
        return True
    if "README.md" in parts and names & aliases["docs"]:
        return True
    return bool(names & aliases["readme"])


def _names_docs(node, aliases):
    parts = _strings(node)
    if parts:
        return _is_docs(parts[-1])
    return bool(_names(node) & aliases["docs"])


def _readme_aliases(tree):
    assigns = []
    for node in ast.walk(tree):
        if isinstance(node, ast.Assign):
            assigns.append(([t for t in node.targets if isinstance(t, ast.Name)], node.value))
        elif (isinstance(node, (ast.AnnAssign, ast.NamedExpr)) and node.value is not None
              and isinstance(node.target, ast.Name)):
            assigns.append(([node.target], node.value))
    aliases = {"readme": set(), "docs": set()}
    while True:
        readme = {t.id for targets, value in assigns if _names_readme(value, aliases)
                  for t in targets}
        docs = {t.id for targets, value in assigns if _names_docs(value, aliases)
                for t in targets}
        if readme <= aliases["readme"] and docs <= aliases["docs"]:
            return aliases
        aliases["readme"] |= readme
        aliases["docs"] |= docs


def _is_slug_path(node):
    return any(SLUG_PATH.search(part) for part in _strings(node))


def row_asserts(text):
    if not isinstance(text, str):
        raise TypeError(f"text must be str, got {type(text).__name__}")
    tree = ast.parse(text)
    aliases = _readme_aliases(tree)
    hits = []
    for node in ast.walk(tree):
        if isinstance(node, ast.Compare):
            left = node.left
            for op, right in zip(node.ops, node.comparators):
                if (isinstance(op, ast.In) and _is_slug_path(left)
                        and _names_readme(right, aliases)):
                    hits.append(node.lineno)
                left = right
        elif (isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute)
              and node.func.attr == "assertIn" and len(node.args) >= 2
              and _is_slug_path(node.args[0]) and _names_readme(node.args[1], aliases)):
            hits.append(node.lineno)
    return hits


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
}
NOT_CAUGHT = {
    "empty": "",
    "folder_is_file": 'assert (ROOT / "docs/reports/modules/x/index.html").is_file()',
    "not_in": 'assert "reports/modules/x/index.html" not in (ROOT / "docs/README.md").read_text()',
    "other_readme": ('assert "reports/modules/x/index.html" in '
                     '(ROOT / "docs" / "reports" / "modules" / "README.md").read_text()'),
    "registry_row": 'assert "pipelay/review_clearance.json" in (ROOT / "docs/README.md").read_text()',
    "only_in_a_string": 'NOTE = \'assert "reports/modules/x/index.html" in (ROOT / "docs/README.md")\'',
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


def _may_assert_a_row(text):
    # Every form row_asserts catches holds both literal texts; skip parsing the rest.
    return "README.md" in text and "index.html" in text and bool(row_asserts(text))


def test_no_report_test_requires_a_docs_readme_row():
    offenders = sorted(
        str(path.relative_to(ROOT))
        for path in (ROOT / "tests").rglob("test_*.py")
        if path != Path(__file__).resolve() and _may_assert_a_row(path.read_text(encoding="utf-8")))
    assert offenders == []
