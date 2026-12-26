# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""The subsea tree agent pack names the report's reviewed revision (#8503).

The pack header gives a short ``source revision``. It must be a prefix of the
builder's ``REVIEWED_REVISION``, which ``test_module_report_revisions_on_main``
proves is a commit of main. Kept out of the report test, a bound source.
"""
import re
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PACK = ROOT / "src/digitalmodel/subsea/trees/docs/agent-pack.md"
BUILDER = ROOT / "scripts/reports/build_subsea_trees_connectors_module_report.py"


def test_agent_pack_revision_is_a_prefix_of_the_reviewed_revision():
    pinned = re.findall(r'^REVIEWED_REVISION = "([0-9a-f]{40})"$',
                        BUILDER.read_text(encoding="utf-8"), flags=re.M)
    assert len(pinned) == 1, "builder must set REVIEWED_REVISION once"
    named = re.findall(r"source revision `([0-9a-f]+)`", PACK.read_text(encoding="utf-8"))
    assert len(named) == 1, "agent pack must name one source revision"
    assert len(named[0]) >= 9, named[0]
    assert pinned[0].startswith(named[0]), f"{named[0]} is not a prefix of {pinned[0]}"
