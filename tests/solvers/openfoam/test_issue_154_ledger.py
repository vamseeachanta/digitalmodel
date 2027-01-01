"""The #154 acceptance ledger cites real modules and tests (#6967).

The ledger records, per acceptance item of #154, the module path, the test
node that proves it and a status. This test keeps those citations true,
keeps the intro's status counts equal to the table and ties the one met row
to the committed run record and the package gate constant (#6973 and #7630
after-merge reads).
"""

import ast
import json
import re
from datetime import datetime
from decimal import Decimal
from pathlib import Path

import numpy as np

import pytest

from digitalmodel.common import validate
from digitalmodel.solvers.openfoam.validation import CYLINDER_RE100_CD

ROOT = Path(__file__).resolve().parents[3]
LEDGER = ROOT / "docs/domains/openfoam/issue-154-acceptance-ledger.md"
ITEMS = ("cavity", "dambreak", "box-barge", "convergence-monitor",
         "post-processing", "cli-api", "cylinder-re100")
STATUSES = {"met", "partly met", "open"}
NUMBER_WORDS = {"no": 0, "one": 1, "two": 2, "three": 3, "four": 4, "five": 5,
                "six": 6, "seven": 7}
# A closer is "slice 2" to "slice 4" or an issue "#N", standing alone: not
# "reslice 2", "PR#1", "slice 2.5", "slice 21" or "#154a" (#7630 read, note 3).
CLOSER = re.compile(r"(?<![\w#])(?:slice [2-4]|#\d+)(?!\w|\.\d)")
# Locate assignments independently of the value, citation and Markdown quoting.
GATE_ASSIGNMENT = re.compile(r"`?\bCYLINDER_RE100_CD\b`?\s*=")
GATE_TEXT = re.compile(
    r"`CYLINDER_RE100_CD`\s*=\s*([0-9]+(?:\.[0-9]+)?)\s+"
    r"\(Henderson 1995(?:, quoted secondhand)?\)"
)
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
    top-level class (two names). Following pytest.ini, the function name
    must start with ``test_`` and the class name with ``Test``. Non-text inputs,
    absolute paths, paths leaving the repository, empty names and helper
    names such as ``testing_block`` are refused (None).
    """
    if not isinstance(node, str):
        return None
    path, *names = node.split("::")
    if not path or not names or len(names) > 2 or not all(names):
        return None
    if not names[-1].startswith("test_"):
        return None
    if len(names) == 2 and not names[0].startswith("Test"):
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
    # helpers pytest never collects (#7630 read, note 2)
    "tests/solvers/openfoam/validation/test_cylinder_re100_run_record.py::_load",
    "tests/solvers/openfoam/test_issue_154_ledger.py::_node_function",
    "tests/contracts/test_test_environment_docs.py::testing_block",
], ids=["wrong-class", "three-names", "absolute-path", "dotdot-path", "no-name",
        "empty-name", "empty-function", "missing-file", "missing-function",
        "missing-class", "not-text", "helper-load", "helper-node-function",
        "helper-testing-block"])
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


def _check_cylinder_numbers(evidence, record):
    """Assert the met cylinder row's numbers equal the run record and the gate.

    ``record`` is the parsed results.json with finite positive real Cd values
    for the fine grid and Qu et al. D9. ``evidence`` is ledger text giving both
    Cd values, their percentage difference and at least one gate assignment.
    Each assignment must use the backticked name, a positive decimal equal
    to the package constant and the Henderson 1995 citation. Trailing zeros
    and the ledger's "quoted secondhand" qualifier are optional.
    """
    cd = validate.positive("fine Cd_mean", record["runs"]["fine"]["Cd_mean"])
    qu = validate.positive("qu2013_D9 Cd_mean", next(
        r for r in record["references"] if r["id"] == "qu2013_D9")["values"]["Cd_mean"])
    gate = Decimal(str(validate.positive("CYLINDER_RE100_CD", CYLINDER_RE100_CD)))
    m = re.search(r"mean Cd = (\d\.\d{3}) against (\d\.\d{3}).*?\+(\d\.\d) %", evidence)
    assert m, evidence
    assert validate.positive("ledger fine Cd", float(m[1])) == round(cd, 3)
    assert validate.positive("ledger D9 Cd", float(m[2])) == qu
    difference = validate.non_negative("ledger difference (%)", float(m[3]))
    assert difference == round((cd / qu - 1) * 100, 1)
    assignments = list(GATE_ASSIGNMENT.finditer(evidence))
    assert assignments, "row does not state `CYLINDER_RE100_CD`"
    for assignment in assignments:
        match = GATE_TEXT.match(evidence, assignment.start())
        assert match, f"invalid gate value or citation: {evidence[assignment.start():]}"
        # A float conversion can round a distinct decimal onto the gate.
        stated = Decimal(match[1])
        validate.positive("ledger gate", stated)
        assert stated == gate, f"ledger gate {stated}, package {gate}"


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
    _check_cylinder_numbers(row[6], json.loads(RUN_RECORD.read_text(encoding="utf-8")))


def _cylinder_case():
    row = next(r for r in _rows() if r[0].strip("`") == "cylinder-re100")
    return row[6], json.loads(RUN_RECORD.read_text(encoding="utf-8"))


GATE_STATED = "`CYLINDER_RE100_CD` = 1.35 (Henderson"


@pytest.mark.parametrize("old, new", [
    # the after-merge read's mutant: a wrong gate value with Henderson kept
    (GATE_STATED, "`CYLINDER_RE100_CD` = 1.37 (Henderson"),
    (GATE_STATED, "`CYLINDER_RE100_CD` = 1.34 (Henderson"),
    (GATE_STATED, "`CYLINDER_RE100_CD` = 1.351 (Henderson"),
    (GATE_STATED, "`CYLINDER_RE100_CD` = 0.0 (Henderson"),
    (GATE_STATED, "`CYLINDER_RE100_CD` = nan (Henderson"),
    (GATE_STATED, "`CYLINDER_RE100_CD` (Henderson"),
    (GATE_STATED, "`CYLINDER_RE100_CD` = 1.35 (Williamson"),
    (GATE_STATED, ""),
    # a second, wrong statement of the gate later in the row
    ("(Henderson 1995, quoted secondhand)",
     "(Henderson 1995, quoted secondhand), elsewhere `CYLINDER_RE100_CD` = 1.37 (Henderson)"),
], ids=["gate-1.37", "gate-1.34", "gate-1.351", "gate-zero", "gate-nan",
        "gate-missing-value", "gate-wrong-source", "gate-statement-gone",
        "gate-second-wrong"])
def test_cylinder_row_refuses_a_wrong_gate_statement(old, new):
    evidence, record = _cylinder_case()
    assert old in evidence
    with pytest.raises((AssertionError, ValueError)):
        _check_cylinder_numbers(evidence.replace(old, new), record)


@pytest.mark.parametrize("statement", [
    "`CYLINDER_RE100_CD` = 0 (Henderson 1995)",
    "`CYLINDER_RE100_CD` = 1.37 (Williamson 1996)",
    "`CYLINDER_RE100_CD` = 1.35 (Williamson 1996)",
    "`CYLINDER_RE100_CD` = 1.35 (Henderson 1996)",
    "`CYLINDER_RE100_CD` = 1.35",
    "`CYLINDER_RE100_CD`=NaN (Henderson 1995)",
    "CYLINDER_RE100_CD = 1.37 (Henderson 1995)",
    "`CYLINDER_RE100_CD` = 1.35000000000000001 (Henderson 1995)",
], ids=["integer-zero", "wrong-value-and-source", "wrong-source", "wrong-year",
        "missing-source", "nan-no-spaces", "bare-name", "rounded-to-gate"])
def test_cylinder_row_refuses_invalid_second_gate(statement):
    evidence, record = _cylinder_case()
    with pytest.raises((AssertionError, ValueError)):
        _check_cylinder_numbers(f"{evidence} Elsewhere {statement}.", record)


def test_cylinder_row_accepts_consistent_gate_assignments():
    evidence, record = _cylinder_case()
    _check_cylinder_numbers(evidence + " Elsewhere `CYLINDER_RE100_CD`=1.350 (Henderson 1995).",
                            record)


def test_cylinder_row_accepts_the_same_gate_written_to_3_dp():
    evidence, record = _cylinder_case()
    _check_cylinder_numbers(evidence.replace(GATE_STATED, "`CYLINDER_RE100_CD` = 1.350 (Henderson"),
                            record)


@pytest.mark.parametrize("bad", [
    float("nan"), None, True, np.bool_(True), "1.3495612891616178", complex(1.35, 0),
    np.timedelta64(1, "s"), datetime(2026, 12, 26), float("inf"), -1.35, 0.0,
], ids=["nan", "none", "bool", "numpy-bool", "text", "complex", "timedelta64",
        "datetime", "inf", "negative", "zero"])
@pytest.mark.parametrize("where", ["fine", "qu"])
def test_cylinder_row_refuses_a_bad_record_value(bad, where):
    evidence, record = _cylinder_case()
    if where == "fine":
        record["runs"]["fine"]["Cd_mean"] = bad
    else:
        next(r for r in record["references"] if r["id"] == "qu2013_D9")["values"]["Cd_mean"] = bad
    with pytest.raises((TypeError, ValueError)):
        _check_cylinder_numbers(evidence, record)


def test_cylinder_row_refuses_a_record_without_the_fine_run():
    evidence, record = _cylinder_case()
    del record["runs"]["fine"]
    with pytest.raises(KeyError):
        _check_cylinder_numbers(evidence, record)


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
    # #7630 after-merge read, note 3
    ("slice 2.5", False), ("PR#1", False), ("#154a", False), ("# 154", False),
    ("reslice 2", False), ("slice 3.", True), ("(#154)", True),
    ("slice 4 and 5", True),
])
def test_closer_pattern_thresholds(closer, ok):
    assert bool(CLOSER.search(closer)) is ok
