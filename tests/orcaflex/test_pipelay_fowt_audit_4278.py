"""Regression tests for digitalmodel #4278 items 57, 58 and 60.

Oracles are computed in the test from first principles (Archimedes for
submerged weight, H = T*cos(theta) <= T for the sagbend, chord <= arc length
for an inextensible cable), not by calling back into the code under test.
"""

import math
import warnings

import pytest

from digitalmodel.orcaflex.mooring_design_fowt import (
    DynamicCableConfig,
    FloaterType,
    MooringType,
    WatchCircleConstraint,
)
from digitalmodel.orcaflex.pipelay_analysis import PipelayPipeProperties, SLayConfig


@pytest.fixture(autouse=True)
def citation_tree(tmp_path, monkeypatch):
    """Synthetic citation page, as in tests/orcaflex/test_mooring_design_fowt.py."""
    page = tmp_path / "wikis/engineering-standards/wiki/standards/dnv-st-0359.md"
    page.parent.mkdir(parents=True)
    page.write_text(
        "---\ncode_id: DNV-ST-0359\npublisher: DNV\nrevision: 2025-12\n---\n",
        encoding="utf-8",
    )
    monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))


def _buoyant_pipe():
    return PipelayPipeProperties(
        outer_diameter=0.3238, wall_thickness=0.001, coating_thickness=0.0
    )


# ---------------------------------------------------------------------------
# Item 58: the sagbend model needs a downward-loaded pipe.
# ---------------------------------------------------------------------------


def test_item58_buoyant_pipe_fixture_is_buoyant():
    pipe = _buoyant_pipe()
    d_o, t = pipe.outer_diameter, pipe.wall_thickness
    steel = pipe.steel_density * math.pi / 4.0 * (d_o**2 - (d_o - 2 * t) ** 2)
    displaced = pipe.seawater_density * math.pi / 4.0 * d_o**2
    assert steel - displaced < 0.0  # independent Archimedes check of the fixture


def test_item58_sagbend_rejects_buoyant_pipe():
    slay = SLayConfig(pipe=_buoyant_pipe())
    with pytest.raises(ValueError, match="positive submerged weight"):
        slay.calculate_sagbend_stress()


def test_item58_weighted_pipe_unchanged():
    slay = SLayConfig(lay_tension=500.0, departure_angle=60.0)
    w = slay.pipe.submerged_weight_per_m
    expected_radius = 500e3 * math.cos(math.radians(60.0)) / w
    result = slay.calculate_sagbend_stress()
    assert result["sagbend_radius_m"] == pytest.approx(expected_radius, rel=1e-12, abs=0)


# ---------------------------------------------------------------------------
# Item 60: no departure angle reaches R_min when w*R_min > T.
# ---------------------------------------------------------------------------


def test_item60_infeasible_tension_reports_no_angle():
    slay = SLayConfig(lay_tension=100.0)
    w = slay.pipe.submerged_weight_per_m
    r_min = slay.pipe.outer_diameter / (2.0 * slay.strain_limit_sagbend)
    assert w * r_min > 100e3  # the requirement exceeds the lay tension
    table = slay.calculate_departure_angle_table()
    assert table
    for row in table:
        assert row["feasible"] is False
        assert row["departure_angle_deg"] is None


def test_item60_feasible_tension_reports_angle():
    slay = SLayConfig(lay_tension=500.0)
    w = slay.pipe.submerged_weight_per_m
    r_min = slay.pipe.outer_diameter / (2.0 * slay.strain_limit_sagbend)
    expected = math.floor(math.degrees(math.acos(w * r_min / 500e3)) * 10) / 10
    for row in slay.calculate_departure_angle_table():
        assert row["feasible"] is True
        assert row["departure_angle_deg"] == pytest.approx(expected)


def test_item60_departure_table_rejects_buoyant_pipe():
    slay = SLayConfig(pipe=_buoyant_pipe())
    with pytest.raises(ValueError, match="positive submerged weight"):
        slay.calculate_departure_angle_table()


@pytest.mark.parametrize("tension_kN", [450.0, 500.0, 600.0, 800.0])
def test_item60_reported_angle_keeps_strain_within_limit(tension_kN):
    slay = SLayConfig(lay_tension=tension_kN)
    angle = slay.calculate_departure_angle_table()[0]["departure_angle_deg"]
    horizontal = tension_kN * 1e3 * math.cos(math.radians(angle))
    radius = horizontal / slay.pipe.submerged_weight_per_m
    strain = slay.pipe.outer_diameter / (2.0 * radius)
    assert strain <= slay.strain_limit_sagbend


# ---------------------------------------------------------------------------
# Item 57: an inextensible cable cannot span a chord longer than itself.
# ---------------------------------------------------------------------------


def _check(span, rise, length, radius, mbr):
    cfg = DynamicCableConfig(
        suspended_length=length,
        hang_off_elevation=rise,
        nominal_horizontal_span=span,
        mbr_limit_m=mbr,
        mooring_type=MooringType.CATENARY,
        floater_type=FloaterType.SEMI,
    )
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return WatchCircleConstraint(watch_circle_radius=radius, cable=cfg).check()


def test_item57_chord_longer_than_cable_is_rejected():
    # L=100 m, rise 100 m, span 139 m, 1 m excursion: governing chord
    # hypot(100, 138) = 170.423 m > L.
    assert math.hypot(100.0, 138.0) > 100.0
    with pytest.raises(ValueError, match="exceeds suspended length"):
        _check(span=139.0, rise=100.0, length=100.0, radius=1.0, mbr=10.0)


def test_item57_chord_equal_to_cable_is_straight_and_allowed():
    # chord == L is a straight cable (infinite radius), still a valid geometry.
    # Since the far excursion is checked too, the equality sits on the far
    # side: span 59 + 1 = 60 m, so the far chord hypot(80, 60) = 100 m = L.
    # The near span 58 m governs the radius.
    res = _check(span=59.0, rise=80.0, length=100.0, radius=1.0, mbr=10.0)
    assert res.governing_chord_m == pytest.approx(math.hypot(80.0, 58.0))
    assert res.passes is True


def test_item57_chord_equal_to_cable_within_roundoff_is_allowed():
    # Far span 55.3 + 5 = 60.3 m and rise 80.4 m form a 3-4-5 triangle scaled
    # by 20.1, so the exact chord is 100.5 m = L. Binary floating point gives
    # a chord one unit in the last place above L.
    span = (80.4 - 20.1) - 5.0
    assert math.hypot(80.4, span + 5.0) > 100.5
    res = _check(span=span, rise=80.4, length=100.5, radius=5.0, mbr=10.0)
    assert res.governing_chord_m == pytest.approx(math.hypot(80.4, span - 5.0))
    assert res.passes is True


def test_item57_far_excursion_chord_is_checked():
    # #4278 item 57: L = 100 m, rise 60 m, x0 = 70 m, R_wc = 20 m. The near
    # chord hypot(60, 50) = 78.1 m fits, but the far chord hypot(60, 90) =
    # 108.167 m exceeds the cable, which cannot reach.
    assert math.hypot(60.0, 90.0) == pytest.approx(108.167, abs=5e-4)
    with pytest.raises(ValueError, match="far excursion chord"):
        _check(span=70.0, rise=60.0, length=100.0, radius=20.0, mbr=10.0)


def test_item57_chord_materially_longer_than_cable_is_still_rejected():
    # 1 mm over a 100.5 m cable is a real geometry error, not roundoff.
    with pytest.raises(ValueError, match="exceeds suspended length"):
        _check(span=(80.4 - 20.1) - 5.0, rise=80.4, length=100.499, radius=5.0, mbr=10.0)
