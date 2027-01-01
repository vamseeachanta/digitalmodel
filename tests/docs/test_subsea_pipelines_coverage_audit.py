"""Check the subsea pipelines audit (#1817) against the tree, without importing solvers."""

import ast
import re
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
AUDIT = ROOT / "docs/field-development/subsea-pipelines-coverage-audit.md"
STATUSES = {"STRONG", "PARTIAL", "GAP"}
FRACTION = re.compile(r"(\d+)/(\d+) \((\d+\.\d)%\)")


@pytest.fixture(scope="module")
def audit():
    return AUDIT.read_text(encoding="utf-8")


def rows(audit):
    table = audit.split("## Coverage table\n", 1)[1].split("\n## ", 1)[0]
    lines = [line for line in table.splitlines() if line.startswith("| ")]
    return [[c.strip() for c in line.strip("|").split("|")] for line in lines[1:]]


def test_sections_paths_and_links(audit):
    for section in (
        "Rubric", "Coverage table", "Per-module review", "Integration diagram",
        "Ranked gap list", "Citation contract conformance", "Limitations",
    ):
        assert f"## {section}\n" in audit, section
    assert "```mermaid\n" in audit
    for path in re.findall(r"`((?:src|tests|docs)/[\w./-]+)`", audit):
        assert (ROOT / path).exists(), path
    for link in re.findall(r"\]\((\.\./[^)#]+)", audit):
        assert (AUDIT.parent / link).exists(), link


def test_coverage_rows_match_the_tree(audit):
    table = rows(audit)
    assert len(table) >= 10
    for component, module, refs, direct, defs, statements, branches, status in table:
        assert status in STATUSES, component
        if status == "GAP":
            assert module == "—" and statements == "—", component
            continue
        path = ROOT / "src/digitalmodel" / module.strip("`")
        assert path.is_file(), module
        ast.parse(path.read_text(encoding="utf-8"))
        files = re.findall(r"`([\w./-]+\.py)`", direct)
        assert files, component
        count = 0
        for name in files:
            tree = ast.parse((ROOT / "tests" / name).read_text(encoding="utf-8"))
            count += sum(
                isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef))
                and n.name.startswith("test_") for n in ast.walk(tree)
            )
        assert int(defs) == count, (component, defs, count)
        for cell in (statements, branches):
            hits, total, pct = FRACTION.fullmatch(cell).groups()
            assert 0 <= int(hits) <= int(total) > 0, cell
            assert pct == f"{100 * int(hits) / int(total):.1f}", cell


def test_ranked_gaps_name_a_priority_and_target(audit):
    gaps = audit.split("## Ranked gap list\n", 1)[1].split("\n## ", 1)[0]
    entries = re.findall(r"^\d+\. .*", gaps, re.M)
    assert len(entries) >= 3
    for rank, entry in enumerate(entries, 1):
        assert re.match(rf"{rank}\. \*\*P[0-2]\*\*", entry), entry


def test_free_span_directional_damage(audit):
    review = audit.split("- **Free span**", 1)[1].split("- **Buckling**", 1)[0]
    text = " ".join(review.split())
    assert "`SpanFatigueDamage` calculates annual damage for one direction" in text
    assert "`FreespanVIVFatigue.assess` sums the in-line and cross-flow results" in text
