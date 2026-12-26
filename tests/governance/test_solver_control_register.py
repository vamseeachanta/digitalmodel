"""Solver control register: every launcher module has a row with C2 assessed (#6961, part of #2096);
licensed-solver rows also have C1 and C3 assessed (slice 2 of #2096); every row has
C4 and C5 assessed (slice 3 of #2096).

The scan finds modules under ``src/digitalmodel/ansys``, ``src/digitalmodel/solvers``
and ``src/digitalmodel/hydrodynamics`` that refer to ``subprocess.run``, ``Popen``,
``call``, ``check_call`` or ``check_output`` (as ``subprocess.X``, through an
``import subprocess as`` alias, or imported by name from ``subprocess``). A
reference counts whether it is called or handed over: a default argument
(``popen=subprocess.Popen``), an assignment or an ``or`` fallback (#6986
after-merge read).
"""

import ast
import re
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.common.validate import positive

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
    """Lines that refer to a subprocess launch function, called or not.

    Accepted input: a ``pathlib.Path`` to a readable UTF-8 Python file. Any
    other type (str, None, bool, numbers, NumPy scalars) raises TypeError; a
    missing file raises OSError and a syntax error raises SyntaxError, so the
    register test fails closed.
    """
    if not isinstance(path, Path):
        raise TypeError(f"path must be a pathlib.Path, got {type(path).__name__}")
    tree = ast.parse(path.read_text(encoding="utf-8"))
    modules, names = {"subprocess"}, {}
    for node in ast.walk(tree):
        if isinstance(node, ast.Import):
            modules |= {a.asname for a in node.names if a.name == "subprocess" and a.asname}
        elif isinstance(node, ast.ImportFrom) and node.module == "subprocess":
            names |= {a.asname or a.name: a.name for a in node.names if a.name in CALLS}
    lines = set()
    for node in ast.walk(tree):
        if not isinstance(getattr(node, "ctx", None), ast.Load):
            continue
        if (isinstance(node, ast.Attribute) and node.attr in CALLS
                and isinstance(node.value, ast.Name) and node.value.id in modules):
            lines.add(node.lineno)
        elif isinstance(node, ast.Name) and node.id in names:
            lines.add(node.lineno)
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
    """True when ``line`` names a non-blank line of ``file``.

    Accepted domain: ``line`` is a positive whole number held as a Python or
    NumPy integer (validate.positive refuses booleans, NaN, None, complex and
    timedelta values; a float such as 2.0 is refused here). A blank line cannot
    be evidence, so a line that main moved onto a blank one is caught instead
    of passing as "inside the file".
    """
    positive("line", line)
    if not isinstance(line, (int, np.integer)):
        raise TypeError(f"line must be a whole number, got {line!r}")
    path = ROOT / file
    if not path.is_file():
        return False
    lines = path.read_text(encoding="utf-8").splitlines()
    return int(line) <= len(lines) and bool(lines[int(line) - 1].strip())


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


PROBES = {
    "called": ("import subprocess\nsubprocess.run(['x'])\n", [2]),
    "assigned": ("import subprocess\nx = subprocess.run\n", [2]),
    "default argument": ("import subprocess\ndef f(popen=subprocess.Popen):\n    popen(['x'])\n", [2]),
    "or fallback": ("import subprocess\ndef f(r=None):\n    (r or subprocess.run)(['x'])\n", [3]),
    "alias": ("import subprocess as sp\ndef f(r=sp.check_output):\n    pass\n", [2]),
    "by name": ("from subprocess import Popen as P\nrunner = P\n", [2]),
    "aliased name rebound only": ("from subprocess import run\nrun = 1\n", []),
    "other subprocess names": ("import subprocess\nx = subprocess.DEVNULL, subprocess.TimeoutExpired\n", []),
    "empty": ("", []),
}


@pytest.mark.parametrize("name", sorted(PROBES))
def test_scan_counts_references_not_only_calls(tmp_path, name):
    text, expected = PROBES[name]
    probe = tmp_path / "probe.py"
    probe.write_text(text, encoding="utf-8")
    assert _launch_lines(probe) == expected


@pytest.mark.parametrize("bad", [None, True, np.bool_(True), 0, np.int64(1), float("nan"),
                                 np.timedelta64(1, "s"), np.datetime64("2026-12-25"), 1 + 2j,
                                 "src/digitalmodel/solvers/owned_process.py", b"x.py"])
def test_scan_refuses_a_path_that_is_not_a_path(bad):
    with pytest.raises(TypeError, match="pathlib.Path"):
        _launch_lines(bad)


def test_scan_fails_closed_on_missing_file_and_bad_syntax(tmp_path):
    with pytest.raises(OSError):
        _launch_lines(tmp_path / "missing.py")
    broken = tmp_path / "broken.py"
    broken.write_text("def (:\n", encoding="utf-8")
    with pytest.raises(SyntaxError):
        _launch_lines(broken)


# Launch routes the subprocess scan does not see; each module that uses one must be named in
# the register's limits text, so the out-of-scope list is checked, not just stated.
OTHER_LAUNCH = re.compile(
    r"\bos\.(system|popen|startfile|posix_spawnp?|spawn[lv]p?e?|exec[lv]p?e?)\s*\("
    r"|\bcreate_subprocess_(exec|shell)\b|\bCreateProcess[AW]?\b")


def test_limits_name_every_module_that_launches_outside_the_scan(register):
    outside = []
    for scope in SCOPE:
        for path in sorted((ROOT / scope).rglob("*.py")):
            if OTHER_LAUNCH.search(path.read_text(encoding="utf-8")):
                outside.append(path.relative_to(ROOT / "src" / "digitalmodel").as_posix())
    assert outside, "the wider search found nothing; check the pattern"
    for module in outside:
        assert module in register["limits"], f"{module} launches outside the scan; name it in limits"


def test_c2_counts_match_the_rows(register, rows):
    """The headline counts are checked against the rows, so they cannot go stale."""
    counts = {value: sum(row["C2"] == value for row in rows.values()) for value in sorted(ASSESSED)}
    counts["rows"] = len(rows)
    assert register["c2_counts"] == counts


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


def _check_launchers_not_exempt(rows):
    """A row whose C2 is present or absent launches a solver, so C1 and C3 cannot be
    not-applicable ("the module's subprocess calls do not launch a solver"); they are
    assessed or left not-assessed (#8254 second-reader point 1).

    Accepted input: a mapping of module path to a row mapping with ``C1``, ``C2`` and
    ``C3`` keys (a missing key raises KeyError). It refuses only the not-applicable
    case; any other non-value (null, ``.nan``, numbers, booleans) is refused by
    ``test_c2_assessed_and_other_controls_valid``.
    """
    for module, row in rows.items():
        if row["C2"] in {"present", "absent"}:
            for control in SLICE2:
                assert row[control] != "not-applicable", (module, control)


def test_solver_launchers_are_not_marked_not_applicable_for_c1_and_c3(rows):
    _check_launchers_not_exempt(rows)


@pytest.mark.parametrize("c2", ["present", "absent"])
@pytest.mark.parametrize("control", SLICE2)
def test_a_launcher_row_with_c1_or_c3_not_applicable_is_refused(c2, control):
    row = {"C2": c2, "C1": "absent", "C3": "absent", control: "not-applicable"}
    with pytest.raises(AssertionError, match=control):
        _check_launchers_not_exempt({"m.py": row})


@pytest.mark.parametrize("value", [None, float("nan"), np.nan, True, np.bool_(True),
                                   0, np.int32(1), np.timedelta64(1, "s"), 1 + 2j, ""])
def test_a_non_value_in_a_launcher_row_is_refused_by_the_value_check(value):
    row = {"C2": "absent", "C1": value, "C3": "absent"}
    _check_launchers_not_exempt({"m.py": row})  # not not-applicable, so not this check's case
    assert not any(value == v for v in ASSESSED | {"not-assessed"}), value


def test_a_launcher_row_without_c1_raises():
    with pytest.raises(KeyError):
        _check_launchers_not_exempt({"m.py": {"C2": "present", "C3": "absent"}})


def test_a_non_launcher_row_may_mark_c1_and_c3_not_applicable():
    _check_launchers_not_exempt({"m.py": {"C2": "not-applicable", "C1": "not-applicable",
                                          "C3": "not-applicable"}})


def _check_c4_c5(register, rows):
    for control in SLICE3:
        assert _is_text(register.get(f"{control.lower()}_present_means")), control
    for module, row in rows.items():
        for control in SLICE3:
            assert row[control] in ASSESSED, (module, control)


def test_every_row_assesses_c4_and_c5(register, rows):
    _check_c4_c5(register, rows)


def _is_text(value) -> bool:
    """True only for a str with a non-blank character.

    YAML null, ``.nan``, ``false``, numbers and lists are refused: ``str()`` of
    any of them is non-empty, so a ``str(value).strip()`` test passes them.
    """
    return isinstance(value, str) and bool(value.strip())


def _check_assessments(register, rows, control):
    for module, row in rows.items():
        value = row[control]
        if value == "not-assessed":
            continue
        assert _is_text(row.get(f"{control}_note")), f"{module}: {control} needs a note"
        if value == "not-applicable":
            continue
        evidence = row.get(f"{control}_evidence") or []
        assert evidence, f"{module}: {control} {value} needs file and line evidence"
        for item in evidence:
            assert _line_exists(item["file"], item["line"]), (module, control, item)
        if value == "absent":
            route = register.get("routes", {}).get(control, "")
            assert str(route).startswith("#"), f"{control} absent rows need a follow-up issue"


@pytest.mark.parametrize("control", SLICE2 + SLICE3)
def test_assessments_cite_evidence(register, rows, control):
    _check_assessments(register, rows, control)


_GOOD_ROW = {"C1": "not-applicable", "C1_note": "no solver launch here"}


# YAML null, .nan, false and true, numbers (Python and NumPy), containers and blank text.
NOT_TEXT = [None, float("nan"), False, True, 0, 1.5, np.nan, np.float64("nan"), np.int64(1),
            np.bool_(True), np.timedelta64(1, "s"), np.datetime64("2026-12-25"), 1 + 2j,
            b"note", [], ["x"], {}, "", "   ", "\n"]


@pytest.mark.parametrize("note", NOT_TEXT)
def test_a_note_that_is_not_text_is_refused(note):
    """A blank ``C1_note:`` loads as None; it and other non-text notes fail (#7053 after-merge read)."""
    row = dict(_GOOD_ROW, C1_note=note)
    with pytest.raises(AssertionError, match="C1 needs a note"):
        _check_assessments({}, {"m.py": row}, "C1")


def test_a_missing_note_is_refused():
    row = {"C1": "not-applicable"}
    with pytest.raises(AssertionError, match="C1 needs a note"):
        _check_assessments({}, {"m.py": row}, "C1")


def test_a_text_note_is_accepted():
    _check_assessments({}, {"m.py": dict(_GOOD_ROW)}, "C1")


@pytest.mark.parametrize("means", NOT_TEXT)
def test_a_present_means_line_that_is_not_text_is_refused(means):
    """``c4_present_means:`` left blank loads as None and must fail the C4/C5 check."""
    register = {"c4_present_means": means, "c5_present_means": "redacted first"}
    with pytest.raises(AssertionError, match="C4"):
        _check_c4_c5(register, {})


def test_present_means_text_is_accepted():
    _check_c4_c5({"c4_present_means": "names its layout", "c5_present_means": "redacted first"}, {})


# A module that names a committed public path needs its own C5 note, not the generic one.
COMMITTED = re.compile(r"['\"](docs|data|examples|tests/fixtures)/")
GENERIC_C5 = "no write to a committed repository path"


def test_generic_c5_note_only_for_modules_naming_no_committed_path(rows):
    generic = [m for m, row in rows.items() if str(row.get("C5_note", "")).startswith(GENERIC_C5)]
    assert generic, "no row uses the generic C5 note"
    for module in generic:
        assert not COMMITTED.search((ROOT / module).read_text(encoding="utf-8")), module


_REGISTER_FILE = "docs/governance/solver-control-register.yml"


def test_line_exists_refuses_a_blank_line(tmp_path):
    cited = tmp_path / "cited.py"
    cited.write_text("x = 1\n\n    \ny = 2", encoding="utf-8")
    # ROOT / an absolute path is that path, so the helper reads the temp file.
    assert _line_exists(str(cited), 1)
    assert _line_exists(str(cited), np.int32(4))
    assert not _line_exists(str(cited), 2)
    assert not _line_exists(str(cited), 3)
    assert not _line_exists(str(cited), 5)
    assert not _line_exists(str(tmp_path / "missing.py"), 1)


@pytest.mark.parametrize(
    "line",
    [0, -1, True, np.bool_(True), float("nan"), None, 2.0, 1 + 0j, np.timedelta64(3, "D"), "3"],
)
def test_line_exists_refuses_a_line_outside_its_domain(line):
    with pytest.raises((TypeError, ValueError)):
        _line_exists(_REGISTER_FILE, line)
