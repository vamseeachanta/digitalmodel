# ABOUTME: Custom asset-integrity agent pack describes the A86 restrained helpers at a revision
# ABOUTME: Row-69 cite and rows S15-S22 resolve at their marked main revision or the code pin
"""Agent-pack text for the restrained B31.4/B31.8 stress helpers (#8595 after-merge read).

The pack header says statements marked ``main <sha>`` were checked against
that revision and all other citations keep the code pin. #8595 moved the
legacy-row cite to main line numbers without a marker, so at the pin it
pointed at B31.8 internal pressure through API TR 5C3. Rows S15-S22 still
described the pin behaviour without an on-main note, although main refuses
other conditions and nonzero stress components.
"""

import re
import subprocess
from pathlib import Path

import pytest

REPO = Path(__file__).resolve().parents[2]
PACK = REPO / "src/digitalmodel/asset_integrity/custom/docs/agent-pack.md"
CODE = "src/digitalmodel/asset_integrity/custom/PipeCapacity.py"
CITE = re.compile(
    r"\[(?P<path>[\w./-]+):L(?P<first>\d+)-L(?P<last>\d+)\]"
    r"(?:\s*\(main (?P<sha>[0-9a-f]{7,40})\))?"
)
PIN = re.compile(r"\|\s*Code revision\s*\|\s*`(?P<sha>[0-9a-f]{40})`")
DECLARED = re.compile(r"statements marked `main (?P<sha>[0-9a-f]{7,40})`")
MARKER = re.compile(r"\(main (?P<sha>[0-9a-f]{7,40})\)")
LEGACY_METHODS = (
    "ASMEB314InternalPressure", "ASMEB314LogitudinalStress",
    "ASMEB314EquivalentStress", "ASMEB318InternalPressure",
    "ASMEB318LogitudinalStress", "ASMEB318EquivalentStress",
)
CONDITION_ROWS = {"S15": "ASMEB314LogitudinalStress", "S16": "ASMEB314EquivalentStress",
                  "S17": "ASMEB318LogitudinalStress", "S18": "ASMEB318EquivalentStress"}
COMPONENT_ROWS = {"S19": "ASMEB314LogitudinalStress", "S20": "ASMEB314EquivalentStress",
                  "S21": "ASMEB318LogitudinalStress", "S22": "ASMEB318EquivalentStress"}


def _text():
    return PACK.read_text(encoding="utf-8")


def _row(text, start):
    rows = [r for r in text.splitlines() if r.startswith(start)]
    assert len(rows) == 1, f"expected one row starting {start!r}, got {len(rows)}"
    return rows[0]


def _code_cites(row):
    return [(int(m["first"]), int(m["last"]), m["sha"])
            for m in CITE.finditer(row) if m["path"] == CODE]


def _lines_at(sha, first, last):
    """Cited lines at a revision, or skip when a shallow clone lacks it."""
    def git(*args):
        return subprocess.run(["git", "-C", str(REPO), *args],
                              capture_output=True, timeout=30)
    try:
        present = git("cat-file", "-e", f"{sha}^{{commit}}").returncode == 0
    except (OSError, subprocess.SubprocessError):
        present = False
    if not present:
        pytest.skip(f"revision {sha[:10]} is not in this clone")
    out = git("show", f"{sha}:{CODE}")
    assert out.returncode == 0, f"{CODE} missing at {sha[:10]}"
    lines = out.stdout.decode("utf-8").splitlines()
    assert 1 <= first <= last <= len(lines), (first, last, len(lines))
    return "\n".join(lines[first - 1:last])


def _resolve(text, first, last, sha):
    return _lines_at(sha or PIN.search(text)["sha"], first, last)


def _helper_rows(text):
    return {sid: _row(text, f"| {sid} |") for sid in (*CONDITION_ROWS, *COMPONENT_ROWS)}


def test_every_main_marker_is_declared_in_the_header():
    text = _text()
    declared = {m["sha"] for m in DECLARED.finditer(text)}
    used = {m["sha"] for m in MARKER.finditer(text)}
    assert used <= declared, f"undeclared revision markers: {sorted(used - declared)}"


def test_legacy_row_cite_carries_a_main_marker():
    cites = _code_cites(_row(_text(), "| Legacy additional checks |"))
    assert cites, "legacy row cites no PipeCapacity.py lines"
    assert all(sha for _, _, sha in cites), f"unmarked cite resolves at the pin: {cites}"


def test_legacy_row_cite_covers_exactly_the_legacy_methods():
    text = _text()
    for first, last, sha in _code_cites(_row(text, "| Legacy additional checks |")):
        body = _resolve(text, first, last, sha)
        for name in LEGACY_METHODS:
            assert f"def {name}(" in body, f"L{first}-L{last} lacks {name}"
        assert "class API_RP_2RD" not in body and "class API_TR_5C3" not in body


@pytest.mark.parametrize("sid", sorted({**CONDITION_ROWS, **COMPONENT_ROWS}))
def test_helper_rows_carry_an_on_main_note(sid):
    row = _helper_rows(_text())[sid]
    error = "ValueError" if sid in CONDITION_ROWS else "NotImplementedError"
    assert re.search(rf"\(on main [^|]*raises `{error}`", row), row
    assert any(sha for _, _, sha in _code_cites(row)), "on-main note has no marked cite"


@pytest.mark.parametrize("sid", sorted({**CONDITION_ROWS, **COMPONENT_ROWS}))
def test_helper_row_cites_resolve_to_the_described_code(sid):
    text = _text()
    row = _helper_rows(text)[sid]
    method = {**CONDITION_ROWS, **COMPONENT_ROWS}[sid]
    error = "ValueError" if sid in CONDITION_ROWS else "NotImplementedError"
    marked = [_resolve(text, f, l, s) for f, l, s in _code_cites(row) if s]
    pinned = [_resolve(text, f, l, s) for f, l, s in _code_cites(row) if not s]
    assert any(f"raise {error}(" in body for body in marked), f"{sid}: no {error} at main"
    assert any(f"def {method}(" in body for body in marked), f"{sid}: no {method} at main"
    # The pin cites keep the historical code: the whole method for S15-S18,
    # the zero assignments for S19-S22.
    pin_text = "\n".join(pinned)
    if sid in CONDITION_ROWS:
        assert f"def {method}(" in pin_text and "Condition" in pin_text, sid
    else:
        assert "Stress_Moment = 0" in pin_text and "Stress_Axial = 0" in pin_text, sid
