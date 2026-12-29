"""F2 of #3311: an attached plate must overlap the element at the section top.

The module report (docs/reports/modules/structural_analysis_beams/) records
the case: on tee(200, 300, 10, 20) a 50 mm plate offset 70 mm spans x 145 to
195 mm, clear of the 10 mm web at x 95 to 105 mm, yet it was combined.
"""

import pytest

from digitalmodel.structural.structural_analysis import beam_sections as sections


def test_plate_clear_of_the_tee_web_is_refused():
    section = sections.tee(200.0, 300.0, 10.0, 20.0)
    with pytest.raises(ValueError, match="top"):
        section.with_plate(50.0, 12.0, offset=70.0)


def test_plate_clear_of_the_angle_leg_is_refused():
    # Vertical leg at x 0 to 2; a 2-wide plate offset 2 spans x 5 to 7.
    with pytest.raises(ValueError, match="top"):
        sections.angle(8, 10, 2).with_plate(2, 1, offset=2)


def test_plate_touching_the_web_edge_only_is_refused():
    # Web at x 95 to 105; plate from 105 to 155 shares an edge, no width.
    section = sections.tee(200.0, 300.0, 10.0, 20.0)
    with pytest.raises(ValueError, match="top"):
        section.with_plate(50.0, 12.0, offset=30.0)


def test_plate_partly_on_the_web_is_combined():
    # Plate 102 to 152 overlaps the web (95 to 105) by 3 mm.
    section = sections.tee(200.0, 300.0, 10.0, 20.0)
    plated = section.with_plate(50.0, 12.0, offset=27.0)
    assert plated.area == pytest.approx(6800.0 + 600.0)


def test_plate_over_a_tube_must_straddle_its_crown():
    tube = sections.tube(100.0, 5.0)
    assert tube.with_plate(40.0, 5.0).area == pytest.approx(tube.area + 200.0)
    with pytest.raises(ValueError, match="top"):
        tube.with_plate(40.0, 5.0, offset=30.0)


def test_second_plate_overlaps_the_first_plate():
    # After a first plate the top element is that plate (x 0 to 200 here).
    once = sections.tee(200.0, 300.0, 10.0, 20.0).with_plate(200.0, 12.0)
    twice = once.with_plate(50.0, 6.0, offset=70.0)
    assert twice.area == pytest.approx(6800.0 + 2400.0 + 300.0)


def test_top_extent_is_not_part_of_equality():
    girder = sections.plate_girder(8, 2, 8, 2, 12, 1)
    assert sections.tee(8, 10, 2, 2).with_plate(12, 1) == girder
