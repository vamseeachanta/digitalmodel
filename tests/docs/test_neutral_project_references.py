# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Check the selected public documents without publishing private locators."""

import re
from hashlib import sha256
from pathlib import Path

import pytest


ROOT = Path(__file__).resolve().parents[2]
DOCUMENTS = (
    "docs/cad-inventory/README.md",
    "docs/cad-inventory/project-domain-map.md",
    "docs/capability-map/capability-report-2026-02-14.md",
    "docs/domains/agent-os/enhanced-create-specs-user-guide.md",
    "docs/plans/2026-05-05-issue-463-ship-dimensions-manual-curation.md",
    "docs/plans/2026-05-05-issue-467-subsea-installation-vessel-feedback.md",
    "docs/plans/2026-05-05-issue-475-jumper-lift-pytest-suite.md",
    "docs/plans/2026-05-05-issue-480-plet-plem-jumper-segments.md",
    "docs/plans/2026-05-05-issue-481-plet-plem-workbook-conversion.md",
)

PATTERNS = {
    "fleet host": re.compile(r"\bace-(?:linux|win)-\d+\b", re.I),
    "project or job folder": re.compile(r"\b\d{4,}_[a-z*]|/\{\d{4,},\d{4,}", re.I),
    "letter-prefixed job-number series": re.compile(r"\b[A-Z][0-9]{2,3}xx\b"),
    "local inbox": re.compile(r"\b[a-z]{2}/\d{2}_inbox\b", re.I),
    "local work item": re.compile(r"\bwrk-\d+\b", re.I),
}

# The drive collection labels are free text. Keep the PR's casefolded digests
# for those names so the test can also recognize them outside a table cell.
DRIVE_LABELS = {
    21: "e817c4315a05659bfca9b60bb8c3da8be1c461bf3aeee512682ee4dd6428abcd",
    15: "c73a2e50fc79fc845e8be251b0db0b3f596f3b4572939f154d5b154ec706409a",
    3: "52ae6769b92a47fe01fd4c6fccabf08f46f6feadc1f9c3f051b6ead630a5dacc",
    11: "4d77df3807e5b883c8a651a448eade11d4361aa701bfb0e69fd60f8042a6dcfa",
    18: "5146d3688c71ac27f95ddd3a6e71d38f37310137045d72d01af1800e3799680c",
}


def contains_drive_label(line):
    folded = line.casefold()
    for word in re.finditer(r"\b\w", folded):
        for length, digest in DRIVE_LABELS.items():
            end = word.start() + length
            if end > len(folded) or (end < len(folded) and folded[end].isalnum()):
                continue
            candidate = folded[word.start():end]
            if sha256(candidate.encode()).hexdigest() == digest:
                return True
    return False


@pytest.mark.parametrize("relative", DOCUMENTS)
def test_documents_use_neutral_references(relative):
    lines = (ROOT / relative).read_text(encoding="utf-8").splitlines()
    findings = []
    for number, line in enumerate(lines, 1):
        for name, pattern in PATTERNS.items():
            if pattern.search(line):
                findings.append((number, name))
        if contains_drive_label(line):
            findings.append((number, "drive folder"))
    assert not findings, f"{relative}: {findings}"
