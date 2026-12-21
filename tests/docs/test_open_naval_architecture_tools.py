# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Offline structural checks for the open naval architecture tools survey."""

import re
from pathlib import Path
from urllib.parse import urlsplit

ROOT = Path(__file__).resolve().parents[2]
DOCUMENT = ROOT / "docs/research/open-naval-architecture-tools-2026-12.md"
SOURCE_COUNT = 51
RANKED_GAPS = 12
PRIVATE_PATTERNS = (
    re.compile(r"\bace-(?:linux|win)-\d+\b", re.I),
    re.compile(r"\bwrk-\d+\b", re.I),
    re.compile(r"\b\d{4,}_[a-z*]", re.I),
)


def _text():
    return DOCUMENT.read_text(encoding="utf-8")


def _source_section(text):
    match = re.search(r"^## Sources read\n(.*)\Z", text, re.M | re.S)
    assert match, "missing Sources read section"
    return match.group(1)


def test_source_list_is_sequential_and_every_source_is_cited():
    text = _text()
    listed = _source_section(text)
    entries = re.findall(r"^- \[(N\d+)\] .+ (\S+)$", listed, re.M)
    ids = [entry[0] for entry in entries]
    assert ids == [f"N{i}" for i in range(1, SOURCE_COUNT + 1)]
    body = text.replace(listed, "", 1)
    cited = set(re.findall(r"\[(N\d+)\]", body))
    assert cited == set(ids), sorted(set(ids) ^ cited)
    for _, url in entries:
        parts = urlsplit(url)
        assert parts.scheme in {"http", "https"} and parts.hostname, url


def test_gap_table_has_twelve_ranked_rows():
    text = _text()
    section = re.search(r"^## 3\. Gaps ranked.*?(?=^## )", text, re.M | re.S).group(0)
    ranks = re.findall(r"^\| (\d+) \|", section, re.M)
    assert ranks == [str(i) for i in range(1, RANKED_GAPS + 1)]


def test_document_uses_neutral_references():
    for number, line in enumerate(_text().splitlines(), 1):
        for pattern in PRIVATE_PATTERNS:
            assert not pattern.search(line), (number, pattern.pattern)
