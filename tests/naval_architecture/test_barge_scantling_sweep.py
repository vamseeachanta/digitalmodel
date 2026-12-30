"""Slice 3 of #9477: plate thickness and stiffener spacing sweep on slice 1.

The hand case is a symmetric box section, so the neutral axis sits at
half depth and the deck and keel moduli are equal. Every sweep point is
checked against ``check_barge_strength`` on the same section, so the sweep
adds no second strength formula.
"""

import math

import pytest

from digitalmodel.naval_architecture.barge_longitudinal_strength import (
    BargeDimensions,
    check_barge_strength,
)
from digitalmodel.naval_architecture.barge_scantling_sweep import (
    BoxStiffener,
    barge_scantling_sweep,
    box_barge_midship_section,
)
from digitalmodel.naval_architecture.hull_girder_screening import (
    LoadStrip,
    section_properties,
)

STIFFENER = BoxStiffener(area_m2=0.002, centroid_offset_m=0.1)


def test_box_section_by_hand():
    """B 10 m, D 5 m, 20 mm plating, 2.5 m spacing: 3 longitudinals each on
    deck and bottom, 2 x 0.2 m² plates, 2 x 0.1 m² sides, 6 x 0.002 m²."""
    section, n, spacing = box_barge_midship_section(10, 5, 0.02, 2.5, STIFFENER)
    assert (n, spacing) == (3, 2.5)
    props = section_properties(section, 5)
    assert props["area_m2"] == pytest.approx(0.612)
    assert props["neutral_axis_m"] == pytest.approx(2.5)
    inertia = (
        2 * (0.2 * 2.5**2 + 10 * 0.02**3 / 12)
        + 2 * 0.02 * 5**3 / 12
        + 6 * 0.002 * 2.4**2
    )
    assert inertia == pytest.approx(2.98580, rel=1e-7)
    assert props["inertia_m4"] == pytest.approx(inertia, rel=1e-12)


def test_spacing_rounds_to_no_wider_than_asked():
    """10 m at 3 m asked: 3 longitudinals at 2.5 m (4 bays), never 3.33 m."""
    _, n, spacing = box_barge_midship_section(10, 5, 0.02, 3.0, STIFFENER)
    assert (n, spacing) == (3, 2.5)


def _case():
    barge = BargeDimensions(60, 15, 4, 0.9)
    strips = [LoadStrip(20, 30, 20), LoadStrip(40, 0, 20), LoadStrip(60, 30, 20)]
    return barge, {"full load": strips}


def test_sweep_matches_slice_1_at_every_point():
    barge, conditions = _case()
    result = barge_scantling_sweep(
        barge,
        conditions,
        plate_thicknesses_m=[0.008, 0.012, 0.016],
        stiffener_spacings_m=[0.6, 0.8],
        stiffener=STIFFENER,
        steel_density_t_m3=7.85,
    )
    assert len(result.rows) == 6
    for row in result.rows:
        section, _, _ = box_barge_midship_section(
            15, 4, row.plate_thickness_m, row.requested_spacing_m, STIFFENER
        )
        check = check_barge_strength(barge, section, conditions)
        assert row.utilisation == pytest.approx(check.utilisation, rel=1e-12)
        assert row.steel_t_per_m == pytest.approx(
            check.section.area_m2 * 7.85, rel=1e-12
        )
        assert row.passes is (check.utilisation <= 1)
    # Thicker plating at the same spacing weighs more and is less utilised.
    at_06 = [r for r in result.rows if r.requested_spacing_m == 0.6]
    assert [r.plate_thickness_m for r in at_06] == [0.008, 0.012, 0.016]
    assert at_06[0].utilisation > at_06[1].utilisation > at_06[2].utilisation
    assert at_06[0].steel_t_per_m < at_06[1].steel_t_per_m < at_06[2].steel_t_per_m
    # Wider spacing at the thinnest plating is the lightest row that passes.
    assert all(r.passes for r in result.rows)
    lightest = result.lightest_passing
    assert (lightest.plate_thickness_m, lightest.requested_spacing_m) == (0.008, 0.8)
    assert (lightest.longitudinals_per_panel, lightest.actual_spacing_m) == (18, 15 / 19)


def test_lightest_passing_is_none_when_nothing_passes():
    barge, conditions = _case()
    tiny = BoxStiffener(area_m2=1e-5, centroid_offset_m=0.01)
    result = barge_scantling_sweep(
        barge, conditions, [0.001], [2.0], tiny, steel_density_t_m3=7.85
    )
    assert result.rows[0].passes is False
    assert result.lightest_passing is None


@pytest.mark.parametrize(
    "kwargs",
    [
        {"plate_thicknesses_m": []},
        {"stiffener_spacings_m": [0.0]},
        {"steel_density_t_m3": math.nan},
        {"plate_thicknesses_m": [-0.01]},
    ],
)
def test_bad_inputs_raise(kwargs):
    barge, conditions = _case()
    args = dict(
        plate_thicknesses_m=[0.01],
        stiffener_spacings_m=[0.6],
        stiffener=STIFFENER,
        steel_density_t_m3=7.85,
    )
    args.update(kwargs)
    with pytest.raises(ValueError):
        barge_scantling_sweep(barge, conditions, **args)


def test_steel_density_has_no_default():
    barge, conditions = _case()
    with pytest.raises(TypeError):
        barge_scantling_sweep(barge, conditions, [0.01], [0.6], STIFFENER)
