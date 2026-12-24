"""#6723 S18-S20: the AMJIG criteria block is read fail-closed.

Synthetic values only; no licensed AMJIG value lives here.
"""
from __future__ import annotations

from pathlib import Path

import pytest

from digitalmodel.riser_database.getters import CitationResolutionError
from digitalmodel.riser_database import getters

_GOOD_ROW = (
    "{category: synthetic, von_mises_design_factor: 0.5, "
    "flexjoint_angle_mean_deg: 1.25, flexjoint_angle_max_deg: 3.5}"
)


def _page(root: Path, body: str) -> Path:
    page = root / "wikis/engineering-standards/wiki/standards/amjig-2000.md"
    page.parent.mkdir(parents=True)
    page.write_text(
        "---\ncode_id: amjig-2000\npublisher: AMJIG\nrevision: Rev 2 (2000)\n---\n" + body,
        encoding="utf-8",
    )
    return root


def _block(row: str = _GOOD_ROW) -> str:
    return (
        "```yaml\namjig_envelope_criteria_v1:\n  criteria_by_mode:\n"
        f"    drilling: {row}\n```\n"
    )


def _get(tmp_path: Path, body: str):
    return getters.get_amjig_envelope_criteria("drilling", repo_root=_page(tmp_path, body))


def test_empty_list_and_text_fences_are_skipped(tmp_path):
    body = (
        "```yaml\n\n```\n\n```yaml\n# comment only\n```\n\n```yaml\n- a list\n```\n\n"
        "```yaml\namjig_envelope_criteria_v1 is named in this text\n```\n\n" + _block()
    )
    assert _get(tmp_path, body).von_mises_design_factor.value == 0.5


@pytest.mark.parametrize("payload", ["[1, 2]", "null", "text"])
def test_non_mapping_block_is_refused_not_skipped(tmp_path, payload):
    bad = f"```yaml\namjig_envelope_criteria_v1: {payload}\n```\n"
    with pytest.raises(CitationResolutionError, match="criteria_block_invalid"):
        _get(tmp_path / "alone", bad)
    # A later good block must not be used in place of the bad one.
    with pytest.raises(CitationResolutionError, match="criteria_block_duplicate"):
        _get(tmp_path / "then_good", bad + "\n" + _block())


def test_repeated_block_is_refused(tmp_path):
    with pytest.raises(CitationResolutionError, match="criteria_block_duplicate"):
        _get(tmp_path, _block() + "\n" + _block())


def test_malformed_fence_is_a_resolution_error(tmp_path):
    with pytest.raises(CitationResolutionError, match="criteria_yaml_malformed"):
        _get(tmp_path, "```yaml\nkey: [unclosed\n```\n" + _block())


def test_repeated_key_in_a_fence_is_refused(tmp_path):
    row = _GOOD_ROW.replace("}", ", von_mises_design_factor: 0.9}")
    with pytest.raises(CitationResolutionError, match="criteria_yaml_malformed"):
        _get(tmp_path, _block(row))


@pytest.mark.parametrize("field, text", [
    ("von_mises_design_factor", ".nan"),
    ("von_mises_design_factor", ".inf"),
    ("von_mises_design_factor", "'0.5'"),
    ("von_mises_design_factor", "'0,5'"),
    ("von_mises_design_factor", "true"),
    ("von_mises_design_factor", "null"),
    ("von_mises_design_factor", "[0.5]"),
    ("von_mises_design_factor", "0"),
    ("von_mises_design_factor", "1.5"),
    ("flexjoint_angle_mean_deg", "-1.0"),
    ("flexjoint_angle_max_deg", "91"),
    ("flexjoint_angle_max_deg", "1_000"),
    ("flexjoint_angle_max_deg", "2001-01-01"),
])
def test_criteria_value_outside_its_domain_is_refused(tmp_path, field, text):
    row = _GOOD_ROW.replace(f"{field}: ", f"{field}: {text}, _old_{field}: ")
    with pytest.raises(CitationResolutionError, match=f"value_invalid:drilling:{field}"):
        _get(tmp_path, _block(row))


def test_whole_number_and_bound_values_are_accepted(tmp_path):
    row = _GOOD_ROW.replace("0.5", "1").replace("3.5", "90")
    criteria = _get(tmp_path, _block(row))
    assert criteria.von_mises_design_factor.value == 1.0
    assert type(criteria.von_mises_design_factor.value) is float
    assert criteria.flexjoint_angle_max_deg.value == 90.0


@pytest.mark.parametrize("category", [None, "''", "'  '", "1", "true", "[a]"])
def test_missing_or_non_text_category_is_refused(tmp_path, category):
    if category is None:
        row = _GOOD_ROW.replace("category: synthetic, ", "")
    else:
        row = _GOOD_ROW.replace("synthetic", category)
    with pytest.raises(CitationResolutionError, match="category_invalid:drilling"):
        _get(tmp_path, _block(row))
