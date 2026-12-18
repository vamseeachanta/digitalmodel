"""Check the public seed map offline, without importing any solver."""

import ast
from hashlib import sha256
from pathlib import Path
import re


ROOT = Path(__file__).resolve().parents[2]
AUDIT = ROOT / "docs/field-development/mooring-design-coverage-audit.md"


def test_seed_map_has_one_row_per_entry_and_resolvable_evidence():
    text = AUDIT.read_text(encoding="utf-8")
    section = text.split("## Seed-to-code map\n", 1)[1].split("\n## ", 1)[0]
    rows = [line for line in section.splitlines() if line.startswith("|")][2:]
    assert len(rows) == 40
    digests = set()
    for index, row in enumerate(rows, 1):
        number, digest, topic, rating, code, status, evidence = (
            cell.strip() for cell in row.strip("|").split("|")
        )
        assert number == f"{index:02d}"
        assert re.fullmatch(r"`[0-9a-f]{12}`", digest)
        assert digest not in digests
        digests.add(digest)
        assert topic and evidence
        if rating == "GAP":
            assert code == "—" and status in {"Blocked", "Context"}
        else:
            assert rating in {"STRONG", "PARTIAL"}
            assert status in {"Tested", "Possible"}
            check_function_link(code, ROOT / "src")
            if status == "Tested":
                check_function_link(evidence, ROOT / "tests")

    # The public API standard identifier is an independent check of the key format.
    assert f"`{sha256(b'MOORING-api-rp-2sk').hexdigest()[:12]}`" in rows[27]


def check_function_link(cell, tree):
    match = re.search(r"\[`(\w+)`\]\(([^)]+\.py)\)", cell)
    assert match, cell
    name, relative_path = match.groups()
    path = (AUDIT.parent / relative_path).resolve()
    assert path.is_relative_to(tree)
    module = ast.parse(path.read_text(encoding="utf-8"))
    functions = {node.name for node in ast.walk(module) if isinstance(node, ast.FunctionDef)}
    assert name in functions, path


def test_local_audit_links_exist():
    for link in re.findall(r"\]\((\.\./[^)]+)\)", AUDIT.read_text(encoding="utf-8")):
        assert (AUDIT.parent / link.split("#")[0]).exists(), link
