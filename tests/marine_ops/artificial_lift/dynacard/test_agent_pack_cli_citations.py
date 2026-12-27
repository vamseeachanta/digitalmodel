"""Agent-pack citations of ``dynacard/cli.py`` resolve at their own revision.

The pack reads an unmarked citation at its ``Code revision`` pin and a citation
followed by ``(main <sha>)`` at that main revision (pack header). At the pin
(fc2f159b) ``cli.py`` had 108 lines: the ``--solver`` option at L16-L21 with
``default="gibbs"`` and the ``except`` block at L97-L99. The pin commit is not in
main's history, so those facts are recorded here and, where the object is
available locally, checked against it.
"""

import re
import subprocess
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[4]
PACK = ROOT / "src/digitalmodel/marine_ops/artificial_lift/docs/agent-pack.md"
CLI_REL = "src/digitalmodel/marine_ops/artificial_lift/dynacard/cli.py"
PIN = "fc2f159b1504b78bfc06a9aa7cb7de915261447e"
PIN_CLI_LINES = 108
PIN_SOLVER_DEFAULT_LINES = range(16, 22)  # L16-L21 hold default="gibbs"

CITE = re.compile(
    r"\[" + re.escape(CLI_REL) + r":L(\d+)-L(\d+)\]((?:\s*\(main [0-9a-f]{7,40}\))?)"
)


def _cli_citations():
    rows = []
    for number, line in enumerate(PACK.read_text(encoding="utf-8").splitlines(), 1):
        for match in CITE.finditer(line):
            start, end = int(match.group(1)), int(match.group(2))
            rows.append((number, line, start, end, bool(match.group(3).strip())))
    return rows


def test_pack_cites_cli():
    assert _cli_citations(), "no cli.py citation found; the pattern is stale"


def test_unmarked_cli_citations_are_in_range_at_the_pin():
    for number, _, start, end, marked in _cli_citations():
        if not marked:
            assert 1 <= start <= end <= PIN_CLI_LINES, (
                f"pack L{number}: cli.py L{start}-L{end} is past the pin's "
                f"{PIN_CLI_LINES} lines"
            )


def test_marked_cli_citations_are_in_range_on_this_tree():
    length = len((ROOT / CLI_REL).read_text(encoding="utf-8").splitlines())
    for number, _, start, end, marked in _cli_citations():
        if marked:
            assert 1 <= start <= end <= length, f"pack L{number}: past main's end"


def test_rows_claiming_the_new_default_do_not_cite_the_pin():
    """At the pin the cited option block says gibbs; such a row needs a main mark."""
    for number, line, start, end, marked in _cli_citations():
        if "everitt_jennings" in line:
            assert marked, (
                f"pack L{number}: claims the everitt_jennings default but cites "
                f"cli.py L{start}-L{end} at the pin, where the default is gibbs"
            )


def test_recorded_pin_facts_match_the_pin_object():
    try:
        text = subprocess.run(
            ["git", "show", f"{PIN}:{CLI_REL}"],
            cwd=ROOT,
            capture_output=True,
            text=True,
            check=True,
        ).stdout
    except (OSError, subprocess.CalledProcessError):
        pytest.skip("pin commit object is not available in this checkout")
    lines = text.splitlines()
    assert len(lines) == PIN_CLI_LINES
    block = "\n".join(lines[i - 1] for i in PIN_SOLVER_DEFAULT_LINES)
    assert 'default="gibbs"' in block
    assert lines[96].strip().startswith("except Exception")
