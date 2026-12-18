"""Shared fixtures for the mooring analysis tests."""

from pathlib import Path

import pytest

CITATION_FIXTURES = Path(__file__).resolve().parents[2] / "citations" / "fixtures"


@pytest.fixture(autouse=True)
def citation_source(monkeypatch):
    """Resolve the designer's ABS line-strength citation from the test fixture wiki.

    The designer attributes its intact and damaged scalar factors to ABS and fails
    closed without a citation source (#4278 item 15). The environment variable is
    inherited by the CLI subprocesses as well.
    """
    monkeypatch.setenv("LLM_WIKI_PATH", str(CITATION_FIXTURES))
