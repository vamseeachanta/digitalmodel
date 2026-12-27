"""The G0.5 WaterDepth citations resolve to the code they describe (#6730).

An unmarked citation resolves at the pack's code pin; a ``(commit <sha>)``
marker resolves at that commit. A head line range cited without a marker
points at unrelated code at the pin (second read of #6730).
"""

import re
import subprocess
from pathlib import Path

import pytest

import digitalmodel.solvers.orcaflex as pkg

PACK = Path(pkg.__file__).parent / "docs" / "agent-pack.md"
REPO = Path(pkg.__file__).resolve().parents[3]
SOURCE = "src/digitalmodel/solvers/orcaflex/yaml_validator.py"
CITE = re.compile(
    r"\[(?P<path>[\w./-]+):L(?P<first>\d+)-L(?P<last>\d+)\]"
    r"(?:\s*\((?:main|commit) (?P<sha>[0-9a-f]{7,40})\))?"
)
PIN = re.compile(r"\|\s*Code revision\s*\|\s*(?P<sha>[0-9a-f]{40})\s*\|")


def _git_lines(sha, path):
    try:
        out = subprocess.run(["git", "-C", str(REPO), "show", f"{sha}:{path}"],
                             capture_output=True, check=True, timeout=30)
    except (OSError, subprocess.SubprocessError):
        return None
    return out.stdout.decode("utf-8").splitlines()


def _water_depth_citations():
    text = PACK.read_text(encoding="utf-8")
    pin = PIN.search(text)["sha"]
    row = next(r for r in text.splitlines() if r.startswith("| G0.5 / C05"))
    return [(m["path"], int(m["first"]), int(m["last"]), m["sha"] or pin)
            for m in CITE.finditer(row) if m["path"] == SOURCE]


def test_g05_cites_the_pinned_and_the_new_water_depth_check():
    cites = _water_depth_citations()
    assert len(cites) == 2
    expected = ["if wd is not None and not isinstance(wd, (int, float)):",
                "def _check_water_depth(container, result, filename):"]
    for (path, first, last, sha), needle in zip(cites, expected):
        lines = _git_lines(sha, path)
        if lines is None:
            pytest.skip(f"revision {sha} is not in this clone")
        cited = lines[first - 1:last]
        assert any(needle in line for line in cited), (sha, first, last)
        assert any("WaterDepth" in line for line in cited), (sha, first, last)
