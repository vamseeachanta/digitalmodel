# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Check the public sweep policy against the two completed inventory examples."""

from collections import Counter
from pathlib import Path

import yaml


DOCS = Path(__file__).resolve().parents[2] / "docs"
POLICY = DOCS / "runbooks/codes-sweep-support-artifacts.md"


def matrix():
    """Read category, default and file counts from the published matrix."""
    rows = {}
    blocks = POLICY.read_text(encoding="utf-8").split("\n\n")
    table = next(block for block in blocks if block.startswith("| Category"))
    for line in table.splitlines()[2:]:
        category, action, rule, first, second = (
            cell.strip().strip("`") for cell in line.strip("|").split("|")
        )
        assert category not in rows and rule
        rows[category] = (action, int(first), int(second))
    return rows


def test_support_defaults_and_inventory_counts():
    """Tally file actions from #2261 and #2262, excluding standalone stubs.

    Wave 2 has 12 fragments and 7 series issues. Its summary header disagrees
    with the individual rows, so a balanced grand total alone is insufficient.
    """
    rows = matrix()
    assert {category: row[0] for category, row in rows.items()} == {
        "parent-fragment": "merge",
        "series-issue": "merge",
        "duplicate-screenshot": "defer",
        "catalog": "defer",
        "reference-list": "defer",
        "administrative-note": "defer",
        "adjacent-newsletter": "defer",
        "working-material": "inventory-only",
        "shortcut": "reject",
        "cache": "reject",
        "temporary": "reject",
        "unresolved": "defer",
    }
    first, second = Counter(), Counter()
    for action, count1, count2 in rows.values():
        assert count1 >= 0 and count2 >= 0
        first[action] += count1
        second[action] += count2
    assert first == {"merge": 65, "defer": 5, "reject": 2, "inventory-only": 3}
    assert second == {"merge": 19, "defer": 6, "reject": 5, "inventory-only": 0}


def test_report_example_uses_linked_policy():
    """A copy of the example must reconcile and only merges may target a parent."""
    readme = (DOCS / "README.md").read_text(encoding="utf-8")
    assert f"]({POLICY.relative_to(DOCS).as_posix()})" in readme
    text = POLICY.read_text(encoding="utf-8")
    example = yaml.safe_load(text.split("```yaml\n")[1].split("```")[0])
    repo = "https://github.com/vamseeachanta/digitalmodel/blob/main"
    assert example["policy"] == f"{repo}/{POLICY.relative_to(DOCS.parent).as_posix()}"
    rows = matrix()
    files = example["files"]
    ids = {row["id"] for row in files}
    assert len(ids) == len(files)
    assert Counter(row["action"] for row in files) == example["counts"]
    for row in files:
        assert row["action"] == rows[row["category"]][0]
        assert row["notes"]
        assert bool(row.get("merge_target")) == (row["action"] == "merge")
        if row["action"] == "defer":
            assert row["review_when"]
        if row["category"] == "duplicate-screenshot":
            assert row["related_id"] in ids - {row["id"]}
