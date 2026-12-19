# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Keep the sweeps independent of any wiki checkout beside the repository."""

import pytest


@pytest.fixture(autouse=True)
def citation_wiki(tmp_path_factory, monkeypatch):
    """The watch-circle check cites DNV-RP-0360; give it a page that resolves."""
    root = tmp_path_factory.mktemp("citation-wiki")
    page = root / "wikis/engineering-standards/wiki/standards/dnv-rp-0360.md"
    page.parent.mkdir(parents=True)
    page.write_text(
        "---\ncode_id: DNV-RP-0360\npublisher: DNV\nrevision: 2016\n---\n",
        encoding="utf-8",
    )
    monkeypatch.setenv("LLM_WIKI_PATH", str(root))
