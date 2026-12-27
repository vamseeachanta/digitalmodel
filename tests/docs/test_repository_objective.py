"""The repository Objective section (#7647) appears word for word in AGENTS.md and README.md."""

from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]

OBJECTIVE = """## Objective

Solver-neutral offshore methods, analysis-input databases and lookup tables, each with golden cases and the spread between codes, ready to become a Deckhand tool.

- Serves: More useful MCP tools; Every tool proven right
- Measure: Closed slices that ended in a live tool; functions with pinned cases.
- Ecosystem objective: watch real-world work, help with the Deckhand MCP, reach people, do the work, offer paid support, and improve every cycle.
- Seamless rule: each repository states what it hands to the next layer and one measure. Work that moves neither this repository's measure nor an ecosystem objective's measure waits.
"""


@pytest.mark.parametrize("name", ["AGENTS.md", "README.md"])
def test_objective_section_is_verbatim(name: str) -> None:
    text = (ROOT / name).read_text(encoding="utf-8")
    assert OBJECTIVE in text
    assert text.count("## Objective") == 1


@pytest.mark.parametrize("name", ["AGENTS.md", "README.md"])
def test_objective_section_is_near_the_top(name: str) -> None:
    lines = (ROOT / name).read_text(encoding="utf-8").splitlines()
    headings = [line for line in lines if line.startswith("## ")]
    assert headings[0] == "## Objective"
