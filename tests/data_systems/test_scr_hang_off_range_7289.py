"""Typical SCR range of 8 to 24 degrees from vertical (#7289)."""

from __future__ import annotations

import math
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    load_scr_configurations,
    load_scr_design_bases,
)
from digitalmodel.data_systems.scr_cases import (
    TYPICAL_HANG_OFF_ANGLE_RANGE,
    typical_hang_off_angle_screen,
)

ROOT = Path(__file__).resolve().parents[2]


def test_cited_range_and_axis() -> None:
    assert TYPICAL_HANG_OFF_ANGLE_RANGE["status"] == "cited"
    assert TYPICAL_HANG_OFF_ANGLE_RANGE["axes_status"] == "cited"
    assert "no design limit" in TYPICAL_HANG_OFF_ANGLE_RANGE["basis"]
    assert TYPICAL_HANG_OFF_ANGLE_RANGE["minimum_deg"] == 8.0
    assert TYPICAL_HANG_OFF_ANGLE_RANGE["maximum_deg"] == 24.0
    assert TYPICAL_HANG_OFF_ANGLE_RANGE["axes"] == "from vertical"
    citation = TYPICAL_HANG_OFF_ANGLE_RANGE["citation"]
    assert typical_hang_off_angle_screen([7, 8, 24])["source"] == (
        "MMS TA&R 572, " + citation["locator"])
    assert citation["document"] == "86330-20-R-RP-005 Revision 1"
    assert citation["locator"] == "page 24 of 98, section 7.2 (SCR Configuration)"
    assert citation["url"] == "https://www.bsee.gov/sites/bsee.gov/files/research-reports/572aa.pdf"


def test_screen_flags_each_angle_against_the_range() -> None:
    result = typical_hang_off_angle_screen([7.0, 8.0, 20.0, 24.0, 24.5])
    assert [a["within_typical_range"] for a in result["angles"]] == [
        False, True, True, True, False]
    assert result["outside"] == [7.0, 24.5]
    assert result["range_deg"] == (8.0, 24.0)
    # Distance outside the range, degrees: 8 - 7 = 1, 24.5 - 24 = 0.5.
    assert [a["outside_by_deg"] for a in result["angles"]] == [1.0, 0.0, 0.0, 0.0, 0.5]


def test_catalogue_rows_against_the_typical_range() -> None:
    rows = load_scr_configurations(ROOT / "data" / "scr_configurations")
    angles = {r["id"]: r["hang_off_angle_from_vertical_deg"] for r in rows}
    result = typical_hang_off_angle_screen([angles[k] for k in sorted(angles)])
    # Orcina A05 semisubmersible rows hang off at 7 deg (vessel axes), 1 deg
    # below the typical range; the spar row at 8 deg is on its lower bound.
    assert dict(zip(sorted(angles), (a["within_typical_range"] for a in result["angles"]))) == {
        "a05-semisub-flexjoint": False,
        "a05-semisub-tsj": False,
        "a05-spar-flexjoint": True,
    }
    bases = load_scr_design_bases(ROOT / "data" / "scr_design_bases")
    cited = [b["hang_off_angle_from_vertical_deg"] for b in bases
             if b.get("hang_off_angle_from_vertical_deg") is not None]
    # 20 deg: GOM production with 100 m titanium segment (494aa Figure 4.2); 12 deg: Ogbeifun et al. 2021, Table 2.
    assert cited == [20.0, 12.0]
    assert typical_hang_off_angle_screen(cited)["outside"] == []


@pytest.mark.parametrize("bad", [[], [math.nan], [-1.0], [90.0], ["8"], [True]])
def test_screen_refuses_bad_angles(bad) -> None:
    with pytest.raises((ValueError, TypeError)):
        typical_hang_off_angle_screen(bad)
