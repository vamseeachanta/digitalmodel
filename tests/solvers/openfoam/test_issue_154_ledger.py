"""The #154 acceptance ledger cites real modules and tests (#6967).

The ledger records, per acceptance item of #154, the module path, the test
node that proves it and a status. This test keeps those citations true,
keeps the intro's status counts equal to the table and ties the one met row
to the committed run record (#6973 after-merge read).
"""

import ast
import json
import re
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[3]
LEDGER = ROOT / "docs/domains/openfoam/issue-154-acceptance-ledger.md"
ITEMS = ("cavity", "dambreak", "box-barge", "convergence-monitor",
         "post-processing", "cli-api", "cylinder-re100")
STATUSES = {"met", "partly met", "open"}
NUMBER_WORDS = {"no": 0, "one": 1, "two": 2, "three": 3, "four": 4, "five": 5,
                "six": 6, "seven": 7}
CLOSER = re.compile(r"\bslice [2-4]\b|#\d+\b")
RUN_RECORD = ROOT / "docs/domains/cfd/runs/vs-01-cylinder-re100/results/results.json"


def _rows():
    text = LEDGER.read_text(encoding="utf-8")
    rows = []
    for line in text.splitlines():
        cells = [c.strip() for c in line.strip().strip("|").split("|")]
        if line.startswith("|") and cells and cells[0].strip("`") in ITEMS:
            rows.append(cells)
    return rows


def _code(cell):
    found = re.findall(r"`([^`]+)`", cell)
    assert len(found) == 1, f"expected one code span in {cell!r}"
    return found[0]


@pytest.fixture(scope="module")
def rows():
    assert LEDGER.is_file(), f"missing {LEDGER.relative_to(ROOT)}"
    return _rows()


def test_every_item_has_exactly_one_row(rows):
    keys = [r[0].strip("`") for r in rows]
    assert sorted(keys) == sorted(ITEMS)


def test_cited_module_paths_exist(rows):
    for r in rows:
        assert (ROOT / _code(r[2])).is_file(), r[0]


def _node_function(node):
    """Return the ast node of the test function a pytest node id names, or None.

    Accepted domain: ``path::function`` or ``path::Class::function`` with a
    relative path to an existing .py file inside the repository. The function
    must sit at module level (one name) or directly in the body of the named
    top-level class (two names). Absolute paths, paths leaving the repository,
    more than two names and empty names are refused (None). The input is ledger
    text, not a number, so digitalmodel.common.validate does not apply.
    """
    if not isinstance(node, str):
        return None
    path, *names = node.split("::")
    if not path or not names or len(names) > 2 or not all(names):
        return None
    rel = Path(path)
    if rel.is_absolute() or path.startswith(("/", "\\")) or ".." in rel.parts:
        return None
    file = ROOT / rel
    if file.suffix != ".py" or not file.is_file():
        return None
    body = ast.parse(file.read_text(encoding="utf-8")).body
    if len(names) == 2:
        cls = [n for n in body if isinstance(n, ast.ClassDef) and n.name == names[0]]
        if len(cls) != 1:
            return None
        body = cls[0].body
    funcs = [n for n in body
             if isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef))
             and n.name == names[-1]]
    return funcs[0] if len(funcs) == 1 else None


def test_cited_test_nodes_exist(rows):
    for r in rows:
        node = _code(r[3])
        assert _node_function(node) is not None, f"{r[0]}: {node}"


@pytest.mark.parametrize("node", [
    # function of TestCaseValidation cited under TestStagedExecution
    "tests/solvers/openfoam/test_runner.py::TestStagedExecution::test_missing_case_dir_fails_closed",
    # three names, bogus classes
    "tests/solvers/openfoam/test_runner.py::A::B::test_happy_path_runs_mesh_solve_vtk",
    # absolute path that exists
    str(Path(__file__).resolve()) + "::test_cited_test_nodes_exist",
    # path leaving the repository
    "../" + ROOT.name + "/tests/solvers/openfoam/test_issue_154_ledger.py::test_cited_test_nodes_exist",
    # no test name, empty names, missing file, missing function, not a str
    "tests/solvers/openfoam/test_runner.py",
    "tests/solvers/openfoam/test_runner.py::",
    "tests/solvers/openfoam/test_runner.py::TestStagedExecution::",
    "tests/solvers/openfoam/no_such_file.py::test_x",
    "tests/solvers/openfoam/test_runner.py::TestStagedExecution::test_no_such",
    "tests/solvers/openfoam/test_runner.py::NoSuchClass::test_happy_path_runs_mesh_solve_vtk",
    None,
], ids=["wrong-class", "three-names", "absolute-path", "dotdot-path", "no-name",
        "empty-name", "empty-function", "missing-file", "missing-function",
        "missing-class", "not-text"])
def test_node_check_refuses_false_nodes(node):
    assert _node_function(node) is None


def test_node_check_accepts_real_nodes():
    assert _node_function("tests/solvers/openfoam/test_runner.py::TestStagedExecution"
                          "::test_happy_path_runs_mesh_solve_vtk") is not None
    assert _node_function("tests/solvers/openfoam/test_issue_154_ledger.py"
                          "::test_cited_test_nodes_exist") is not None


def test_intro_status_counts_match_the_table(rows):
    intro = " ".join(LEDGER.read_text(encoding="utf-8-sig").split("\n|", 1)[0].split())
    m = re.search(r"(\w+) items? (?:is|are) met, (\w+) (?:is|are) partly met"
                  r" and (\w+) (?:is|are) open\.", intro, re.I)
    assert m, "intro has no 'N met, N partly met and N open' sentence"
    stated = [NUMBER_WORDS.get(w.lower()) for w in m.groups()]
    counted = [sum(r[4].lower() == s for r in rows)
               for s in ("met", "partly met", "open")]
    assert stated == counted, f"intro says {stated}, table has {counted}"


def test_met_cylinder_row_cites_the_run_record_and_its_numbers(rows):
    row = next(r for r in rows if r[0].strip("`") == "cylinder-re100")
    assert row[4].lower() == "met"
    func = _node_function(_code(row[3]))
    assert func is not None
    names = {n.id for n in ast.walk(func) if isinstance(n, ast.Name)}
    strings = {n.value for n in ast.walk(func)
               if isinstance(n, ast.Constant) and isinstance(n.value, str)}
    # The proving test must assert both the package gate and Qu et al. D9.
    assert "CYLINDER_RE100_CD" in names and "qu2013_D9" in strings, _code(row[3])
    record = json.loads(RUN_RECORD.read_text(encoding="utf-8"))
    cd = record["runs"]["fine"]["Cd_mean"]
    qu = next(r for r in record["references"] if r["id"] == "qu2013_D9")["values"]["Cd_mean"]
    m = re.search(r"mean Cd = (\d\.\d{3}) against (\d\.\d{3}).*?\+(\d\.\d) %", row[6])
    assert m, row[6]
    assert float(m.group(1)) == round(cd, 3)
    assert float(m.group(2)) == qu
    assert float(m.group(3)) == round((cd / qu - 1) * 100, 1)
    assert "1.35" in row[6] and "Henderson" in row[6]


def test_status_allowed_and_open_rows_name_their_closer(rows):
    for r in rows:
        status = r[4].lower()
        assert status in STATUSES, r[0]
        if status == "open":
            assert CLOSER.search(r[5]), f"{r[0]}: open without closer"


@pytest.mark.parametrize("closer, ok", [
    ("slice 2", True), ("slice 4", True), ("slices 2 and 3", False),
    ("slice 1", False), ("slice 5", False), ("slice 21", False),
    ("slice 2a", False), ("#154 machine job", True), ("", False), ("none", False),
])
def test_closer_pattern_thresholds(closer, ok):
    assert bool(CLOSER.search(closer)) is ok
