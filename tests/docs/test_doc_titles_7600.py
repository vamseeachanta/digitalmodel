"""Copied titles found by the doc audit of #7600 ("check only: same title or same file name").

Two pages carried the H1 of the page they were copied from, so an agent searching by title
found the wrong page. The other same-title groups of the audit are conventions (one
PROVENANCE.md per folder, a template and its rendered page, generic "Introduction"
sections) or deprecated records, and are kept.
"""

from __future__ import annotations

from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]


def _h1(path: Path) -> str:
    for line in path.read_text(encoding="utf-8").splitlines():
        if line.startswith("# "):
            return line[2:].strip()
    raise AssertionError(f"{path} has no H1")


@pytest.mark.parametrize(
    ("page", "copied_from"),
    [
        (
            "docs/domains/autocad/lisp/tutorials/2_draw_an_object/tutorial_1.md",
            "docs/domains/autocad/lisp/tutorials/1_load_program/tutorial_1.md",
        ),
        (
            "docs/domains/pipelines/installation/installation_analysis.md",
            "docs/domains/pipelines/installation/_installation.md",
        ),
    ],
)
def test_page_title_differs_from_the_page_it_was_copied_from(page: str, copied_from: str) -> None:
    assert _h1(ROOT / page) != _h1(ROOT / copied_from)
