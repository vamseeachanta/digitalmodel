"""Pending Table B rows carry no unsourced comparison bands (#2625 item 3).

Touchdown x, sag-bend strain and stiff closure stay NOT_EVALUATED under #2608.
No published source for their comparison tolerance is held (#2608), so the
campaign records state no band for them. Reporting tests only; no engineering
value is asserted.
"""

import hashlib
import json
import re
from pathlib import Path

import pytest
import yaml

CAMPAIGN = (
    Path(__file__).resolve().parents[3]
    / "docs/domains/pipeline-installation/slay-campaign"
)
# Each retired band, as the case table or the report worded it before removal.
RETIRED_BANDS = [
    r"future (comparison )?bands",
    r"touchdown x within \d",
    r"sag-bend strain within \d",
    r"stiff excess (between|from) \d",
]


def _decision() -> str:
    table = yaml.safe_load((CAMPAIGN / "case-table.yml").read_text(encoding="utf-8"))
    return table["static_equilibrium_screen"]["decision"]


def _report() -> str:
    return (CAMPAIGN / "analysis.html").read_text(encoding="utf-8")


@pytest.mark.parametrize("pattern", RETIRED_BANDS)
@pytest.mark.parametrize("source", ["case-table", "analysis"])
def test_pending_rows_state_no_comparison_band(source, pattern):
    text = _decision() if source == "case-table" else _report()
    assert not re.search(pattern, " ".join(text.split()), re.IGNORECASE)


@pytest.mark.parametrize("source", ["case-table", "analysis"])
def test_pending_rows_remain_not_evaluated_without_tolerance(source):
    text = " ".join((_decision() if source == "case-table" else _report()).split())
    assert "published reference pending, #2608" in text
    assert "No comparison tolerance is established for these rows" in text
    assert "no reference value is substituted" in text.lower() or (
        "no reference is substituted" in text)


def test_preparation_record_binds_committed_case_table():
    preparation = json.loads((CAMPAIGN / "preparation.json").read_text(encoding="utf-8"))
    digest = hashlib.sha256((CAMPAIGN / "case-table.yml").read_bytes()).hexdigest()
    assert preparation["case_table_sha256"] == digest
