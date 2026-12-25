"""Solver control register: every launcher module has a row with C2 assessed (#6961, part of #2096);
licensed-solver rows also have C1 and C3 assessed (slice 2 of #2096); every row has
C4 and C5 assessed (slice 3 of #2096).

The scan finds modules under ``src/digitalmodel/ansys``, ``src/digitalmodel/solvers``
and ``src/digitalmodel/hydrodynamics`` that call ``subprocess.run``, ``Popen``,
``call``, ``check_call`` or ``check_output`` (as ``subprocess.X``, through an
``import subprocess as`` alias, or imported by name from ``subprocess``).
"""

import ast
import re
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
REGISTER = ROOT / "docs" / "governance" / "solver-control-register.yml"
SCOPE = ("src/digitalmodel/ansys", "src/digitalmodel/solvers", "src/digitalmodel/hydrodynamics")
CALLS = {"run", "Popen", "call", "check_call", "check_output"}
ASSESSED = {"present", "absent", "not-applicable"}
OTHER = ("C1", "C3", "C4", "C5")
# Rows that launch, queue or probe a licensed solver: C1 and C3 must be assessed.
LICENSED = (
    "src/digitalmodel/ansys/",
    "src/digitalmodel/solvers/benchmark/solvers.py",
    "src/digitalmodel/solvers/ghs/",
    "src/digitalmodel/solvers/orcawave/",
    "src/digitalmodel/hydrodynamics/aqwa/",
    "src/digitalmodel/hydrodynamics/diffraction/",
)
SLICE2 = ("C1", "C3")
SLICE3 = ("C4", "C5")


def _launch_lines(path: Path) -> list[int]:
    tree = ast.parse(path.read_text(encoding="utf-8"))
    modules, names = {"subprocess"}, {}
    for node in ast.walk(tree):
        if isinstance(node, ast.Import):
            modules |= {a.asname for a in node.names if a.name == "subprocess" and a.asname}
        elif isinstance(node, ast.ImportFrom) and node.module == "subprocess":
            names |= {a.asname or a.name: a.name for a in node.names if a.name in CALLS}
    lines = []
    for node in ast.walk(tree):
        if not isinstance(node, ast.Call):
            continue
        f = node.func
        if isinstance(f, ast.Attribute) and f.attr in CALLS and isinstance(f.value, ast.Name) and f.value.id in modules:
            lines.append(node.lineno)
        elif isinstance(f, ast.Name) and f.id in names:
            lines.append(node.lineno)
    return sorted(lines)


def _scan() -> dict[str, list[int]]:
    found = {}
    for scope in SCOPE:
        for path in sorted((ROOT / scope).rglob("*.py")):
            lines = _launch_lines(path)
            if lines:
                found[path.relative_to(ROOT).as_posix()] = lines
    return found


@pytest.fixture(scope="module")
def register():
    return yaml.safe_load(REGISTER.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def rows(register):
    return {row["module"]: row for row in register["rows"]}


def _line_exists(file: str, line: int) -> bool:
    path = ROOT / file
    return path.is_file() and 1 <= line <= len(path.read_text(encoding="utf-8").splitlines())


def test_header_records_scope_and_search(register):
    assert register["scope"] == list(SCOPE)
    assert "subprocess" in register["search"]
    assert set(register["controls"]) == {"C1", "C2", "C3", "C4", "C5"}


def test_every_launcher_module_has_one_row(register, rows):
    names = [row["module"] for row in register["rows"]]
    assert len(names) == len(set(names)), "one row per module"
    found = _scan()
    assert sorted(found) == sorted(rows), "register rows differ from the scan"
    for module, lines in found.items():
        assert rows[module]["calls"] == lines, f"{module}: call lines moved; reassess the row"


def test_c2_assessed_and_other_controls_valid(rows):
    for module, row in rows.items():
        assert row["C2"] in ASSESSED, module
        for control in OTHER:
            assert row[control] in ASSESSED | {"not-assessed"}, (module, control)


def test_present_and_absent_cite_existing_lines(rows):
    for module, row in rows.items():
        if row["C2"] == "not-applicable":
            assert row.get("reason", "").strip(), f"{module}: not-applicable needs a reason"
            continue
        evidence = row.get("evidence") or []
        assert evidence, f"{module}: {row['C2']} needs file and line evidence"
        for item in evidence:
            assert _line_exists(item["file"], item["line"]), (module, item)
        assert row.get("finding", "").strip(), f"{module}: state what was found"


def _licensed(module: str) -> bool:
    return any(module == p or (p.endswith("/") and module.startswith(p)) for p in LICENSED)


def test_header_records_licensed_scope(register):
    assert register["licensed_scope"] == list(LICENSED)


def test_licensed_rows_assess_c1_and_c3(rows):
    licensed = [m for m in rows if _licensed(m)]
    assert len(licensed) >= 6, "licensed scope matched too few rows"
    for module in licensed:
        for control in SLICE2:
            assert rows[module][control] in ASSESSED, (module, control)


def test_every_row_assesses_c4_and_c5(register, rows):
    for control in SLICE3:
        assert str(register.get(f"{control.lower()}_present_means", "")).strip(), control
    for module, row in rows.items():
        for control in SLICE3:
            assert row[control] in ASSESSED, (module, control)


@pytest.mark.parametrize("control", SLICE2 + SLICE3)
def test_assessments_cite_evidence(register, rows, control):
    for module, row in rows.items():
        value = row[control]
        if value == "not-assessed":
            continue
        assert str(row.get(f"{control}_note", "")).strip(), f"{module}: {control} needs a note"
        if value == "not-applicable":
            continue
        evidence = row.get(f"{control}_evidence") or []
        assert evidence, f"{module}: {control} {value} needs file and line evidence"
        for item in evidence:
            assert _line_exists(item["file"], item["line"]), (module, control, item)
        if value == "absent":
            route = register.get("routes", {}).get(control, "")
            assert str(route).startswith("#"), f"{control} absent rows need a follow-up issue"


# A module that names a committed public path needs its own C5 note, not the generic one.
COMMITTED = re.compile(r"['\"](docs|data|examples|tests/fixtures)/")
GENERIC_C5 = "no write to a committed repository path"


def test_generic_c5_note_only_for_modules_naming_no_committed_path(rows):
    generic = [m for m, row in rows.items() if str(row.get("C5_note", "")).startswith(GENERIC_C5)]
    assert generic, "no row uses the generic C5 note"
    for module in generic:
        assert not COMMITTED.search((ROOT / module).read_text(encoding="utf-8")), module
