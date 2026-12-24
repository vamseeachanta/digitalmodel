"""The fatigue_apps Markdown documents have balanced fenced code blocks.

A two-backtick opener (``yaml) is not a fence in GitHub Markdown, so the next
fence opens a block that swallows the headings after it.
"""
import re
from pathlib import Path

import pytest

import digitalmodel.structural.fatigue_apps as fatigue_apps

DOCS = sorted(Path(fatigue_apps.__file__).parent.glob("*.md"))
FENCE = re.compile(r"^ {0,3}(`{3,}|~{3,})")
SHORT_OPENER = re.compile(r"^ {0,3}``[A-Za-z]")


@pytest.mark.parametrize("doc", DOCS, ids=[d.name for d in DOCS])
def test_code_fences_are_balanced(doc):
    lines = doc.read_text(encoding="utf-8").splitlines()
    short = [i + 1 for i, line in enumerate(lines) if SHORT_OPENER.match(line)]
    assert not short, f"two-backtick fence opener at lines {short}"
    fences = [i + 1 for i, line in enumerate(lines) if FENCE.match(line)]
    assert len(fences) % 2 == 0, f"unclosed fence; fence lines {fences}"


def test_sn_curve_example_is_a_yaml_block():
    doc = Path(fatigue_apps.__file__).parent / "INPUT_FILE_STRUCTURE.md"
    lines = doc.read_text(encoding="utf-8").splitlines()
    assert lines[lines.index("sn_curve:") - 1] == "```yaml"
