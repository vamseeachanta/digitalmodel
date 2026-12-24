# ABOUTME: Agent-pack citations resolve at a revision: a (main <sha>) marker, else the pin
# ABOUTME: Checks the freeboard row cites the right compliance.py lines at that revision
"""Agent-pack line citations must point at the code they describe.

The pack says: statements marked ``main <sha>`` were checked against that
revision; all other citations keep the historical code pin. A citation taken
from main's line numbers without a marker therefore resolves at the pin, where
those lines are other code or past the end of the file (#6676 after-merge read).
"""

import re
import subprocess
from pathlib import Path

import pytest

import digitalmodel.naval_architecture as pkg

PACK = Path(pkg.__file__).parent / "docs" / "agent-pack.md"
REPO = Path(pkg.__file__).resolve().parents[3]
CITE = re.compile(
    r"\[(?P<path>[\w./-]+):L(?P<first>\d+)-L(?P<last>\d+)\]"
    r"(?:\s*\(main (?P<sha>[0-9a-f]{7,40})\))?"
)
PIN = re.compile(r"\|\s*Historical code revision\s*\|\s*`(?P<sha>[0-9a-f]{40})`")
DECLARED = re.compile(r"statements marked `main (?P<sha>[0-9a-f]{7,40})`")


def _citations(line):
    return [
        (m["path"], int(m["first"]), int(m["last"]), m["sha"])
        for m in CITE.finditer(line)
    ]


def _pack_text():
    return PACK.read_text(encoding="utf-8")


def _freeboard_rows(text):
    return [r for r in text.splitlines() if "`check_min_freeboard`" in r]


def _git_lines(sha, path):
    """File lines at a revision, or None when the revision is not in the clone."""
    try:
        out = subprocess.run(
            ["git", "-C", str(REPO), "show", f"{sha}:{path}"],
            capture_output=True, check=True, timeout=30,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    return out.stdout.decode("utf-8").splitlines()


def test_citation_parser_reads_markers_and_crlf():
    c = "src/digitalmodel/naval_architecture/compliance.py"
    line = f"| x | [{c}:L17-L21] (main 40ad86bab4) [{c}:L150-L166] |\r"
    assert _citations(line) == [(c, 17, 21, "40ad86bab4"), (c, 150, 166, None)]
    assert _citations("| no citation |") == []
    assert _citations("") == []


def test_freeboard_row_citations_carry_a_revision_marker():
    rows = _freeboard_rows(_pack_text())
    assert rows, "agent pack should list check_min_freeboard"
    for row in rows:
        cites = _citations(row)
        assert cites, "freeboard row should cite compliance.py"
        for path, first, last, sha in cites:
            assert sha, f"{path}:L{first}-L{last} resolves at the pin without a (main <sha>) marker"


def test_every_revision_marker_is_declared_in_the_pin_note():
    text = _pack_text()
    declared = {m["sha"] for m in DECLARED.finditer(text)}
    used = {sha for line in text.splitlines() for *_, sha in _citations(line) if sha}
    assert used <= declared, f"markers not named in the pin note: {sorted(used - declared)}"


def test_freeboard_row_citations_resolve_to_the_freeboard_code():
    text = _pack_text()
    pin = PIN.search(text)["sha"]
    for row in _freeboard_rows(text):
        cited = []
        for path, first, last, sha in _citations(row):
            rev = sha or pin
            lines = _git_lines(rev, path)
            if lines is None:
                pytest.skip(f"revision {rev} not in this clone")
            assert 1 <= first <= last <= len(lines), (
                f"{path}:L{first}-L{last} is past the end of the "
                f"{len(lines)}-line file at {rev[:10]}")
            cited.append("\n".join(lines[first - 1:last]))
        body = "\n".join(cited)
        assert "_FREEBOARD_COEFF = 0.025" in body
        assert "def check_min_freeboard" in body
        assert "MODULE-SCREEN" in body
        assert "simplified type b" not in body.lower()


def test_marked_citations_are_in_bounds_at_their_revision():
    for line in _pack_text().splitlines():
        for path, first, last, sha in _citations(line):
            if not sha:
                continue
            lines = _git_lines(sha, path)
            if lines is None:
                pytest.skip(f"revision {sha} not in this clone")
            assert 1 <= first <= last <= len(lines), f"{path}:L{first}-L{last} at {sha}"
