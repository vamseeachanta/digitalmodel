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


def _git(*args):
    return subprocess.run(
        ["git", "-C", str(REPO), *args], capture_output=True, timeout=30,
    )


def _revision_present(sha):
    """True when the clone holds the commit (a shallow CI checkout may not)."""
    try:
        return _git("cat-file", "-e", f"{sha}^{{commit}}").returncode == 0
    except (OSError, subprocess.SubprocessError):
        return False


def _git_lines(sha, path):
    """File lines at a revision, or None when the revision is not in the clone.

    A path missing at a revision the clone holds is a bad citation, not a
    clone gap, so it fails rather than skips (#6875 after-merge read).
    """
    if not _revision_present(sha):
        return None
    out = _git("show", f"{sha}:{path}")
    assert out.returncode == 0, (
        f"{path} does not exist at {sha[:10]}, which is in this clone: "
        f"{out.stderr.decode('utf-8', 'replace').strip()}")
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
    # An absent revision skips only its own citation; the rest are still checked.
    absent = set()
    for line in _pack_text().splitlines():
        for path, first, last, sha in _citations(line):
            if not sha:
                continue
            lines = _git_lines(sha, path)
            if lines is None:
                absent.add(sha)
                continue
            assert 1 <= first <= last <= len(lines), f"{path}:L{first}-L{last} at {sha}"
    if absent:
        pytest.skip(f"revisions not in this clone: {sorted(absent)}")


# --- #6875 after-merge read: a missing path at a present revision must fail ---

import sys

_THIS = sys.modules[__name__]
_C = "src/digitalmodel/naval_architecture/compliance.py"
_ABSENT = "deadbeef00"  # well-formed sha naming no commit in the scratch repo


def _scratch_repo(tmp_path, n_lines=40):
    """A one-commit git repo holding a stand-in compliance.py; returns its sha."""
    def git(*args):
        return subprocess.run(
            ["git", "-C", str(tmp_path), "-c", "user.name=t",
             "-c", "user.email=t@example.invalid", "-c", "commit.gpgsign=false",
             *args], capture_output=True, check=True, timeout=30,
        ).stdout.decode().strip()
    git("init", "-q")
    body = ["_FREEBOARD_COEFF = 0.025", "def check_min_freeboard():",
            '    code = "MODULE-SCREEN"']
    body += [f"# line {i}" for i in range(len(body) + 1, n_lines + 1)]
    f = tmp_path / _C
    f.parent.mkdir(parents=True)
    f.write_text("\n".join(body) + "\n", encoding="utf-8")
    git("add", _C)
    git("commit", "-q", "-m", "scratch")
    return git("rev-parse", "HEAD")


def _pack(pin, row):
    return (f"| Historical code revision | `{pin}` |\n"
            f"| `check_min_freeboard` | {row} |\n")


def _expect_failure(test_fn):
    """The guard must fail; a skip or a pass hides the bad citation."""
    try:
        with pytest.raises(AssertionError):
            test_fn()
    except pytest.skip.Exception as exc:
        pytest.fail(f"skipped instead of failing: {exc}")


@pytest.fixture
def scratch(tmp_path, monkeypatch):
    sha = _scratch_repo(tmp_path)
    monkeypatch.setattr(_THIS, "REPO", tmp_path)
    return sha


def _use_pack(monkeypatch, text):
    monkeypatch.setattr(_THIS, "_pack_text", lambda: text)


def test_misspelled_path_at_present_revision_fails_resolve_test(scratch, monkeypatch):
    bad = _C.replace("compliance", "complience")
    _use_pack(monkeypatch, _pack(scratch, f"[{bad}:L1-L3] (main {scratch[:10]})"))
    _expect_failure(test_freeboard_row_citations_resolve_to_the_freeboard_code)


def test_misspelled_path_at_present_revision_fails_bounds_test(scratch, monkeypatch):
    bad = _C.replace("compliance", "complience")
    _use_pack(monkeypatch, _pack(scratch, f"[{bad}:L1-L3] (main {scratch[:10]})"))
    _expect_failure(test_marked_citations_are_in_bounds_at_their_revision)


def test_absent_revision_does_not_hide_later_citations(scratch, monkeypatch):
    # First marker names a commit this clone lacks; the second is present and
    # out of range (L41 in a 40-line file). The second must still be checked.
    row = (f"[{_C}:L1-L3] (main {_ABSENT}) "
           f"[{_C}:L39-L41] (main {scratch[:10]})")
    _use_pack(monkeypatch, _pack(scratch, row))
    _expect_failure(test_marked_citations_are_in_bounds_at_their_revision)


def test_git_lines_separates_absent_revision_from_missing_path(scratch):
    assert _git_lines(_ABSENT, _C) is None          # clone gap: caller skips
    assert _git_lines("nan", _C) is None            # not a revision at all
    assert len(_git_lines(scratch, _C)) == 40       # 3 code lines + 37 filler
    with pytest.raises(AssertionError, match="does not exist at"):
        _git_lines(scratch, "src/no_such_file.py")


def test_all_marked_revisions_absent_still_skips(scratch, monkeypatch):
    _use_pack(monkeypatch, _pack(scratch, f"[{_C}:L1-L3] (main {_ABSENT})"))
    with pytest.raises(pytest.skip.Exception, match=_ABSENT):
        test_marked_citations_are_in_bounds_at_their_revision()


def test_scratch_pack_in_bounds_passes(scratch, monkeypatch):
    # L38-L40 ends on the last of 40 lines: in bounds, no skip.
    row = f"[{_C}:L1-L3] (main {scratch[:10]}) [{_C}:L38-L40] (main {scratch})"
    _use_pack(monkeypatch, _pack(scratch, row))
    test_marked_citations_are_in_bounds_at_their_revision()
    test_freeboard_row_citations_resolve_to_the_freeboard_code()
