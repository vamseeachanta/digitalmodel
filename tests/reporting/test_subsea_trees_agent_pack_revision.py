# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""The subsea tree agent pack names the report's reviewed revision (#8503).

The pack header gives a short ``source revision``. It must be a prefix of the
builder's ``REVIEWED_REVISION``, which ``test_module_report_revisions_on_main``
proves is a commit of main. Kept out of the report test, a bound source.
"""
import re
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
PACK = ROOT / "src/digitalmodel/subsea/trees/docs/agent-pack.md"
BUILDER = ROOT / "scripts/reports/build_subsea_trees_connectors_module_report.py"


def _pack_revision(pack: str) -> str:
    header = re.match(r"# [^\n]+\n\n[^\n]*? · source revision `([0-9a-f]{9,40})` · ", pack)
    assert header, "agent pack header must name a source revision"
    assert pack.count("source revision `") == 1, "agent pack must name one source revision"
    return header[1]


def _builder_revision(source: str) -> str:
    assignments = re.findall(r"^REVIEWED_REVISION\b.*$", source, flags=re.M)
    assert len(assignments) == 1, "builder must set REVIEWED_REVISION once"
    pin = re.fullmatch(r'REVIEWED_REVISION = "([0-9a-f]{40})"', assignments[0])
    assert pin, "builder must name a full commit hash"
    return pin[1]


def test_builder_cannot_overwrite_the_revision_with_none():
    revision = "a" * 40
    source = f'REVIEWED_REVISION = "{revision}"\nREVIEWED_REVISION = None\n'
    with pytest.raises(AssertionError, match="must set REVIEWED_REVISION once"):
        _builder_revision(source)


def test_agent_pack_revision_is_a_prefix_of_the_reviewed_revision():
    pinned = _builder_revision(BUILDER.read_text(encoding="utf-8"))
    named = _pack_revision(PACK.read_text(encoding="utf-8"))
    assert pinned.startswith(named), f"{named} is not a prefix of {pinned}"


def test_body_revision_cannot_replace_the_pack_header():
    pack = (
        "# Subsea tree knowledge pack\n\n"
        "Engineering calculations (EC) · source revision `` · screening\n\n"
        "## History\n\nPrevious source revision `abcdef123`"
    )
    with pytest.raises(AssertionError, match="agent pack header"):
        _pack_revision(pack)
