"""Line against hull outline, checked against arithmetic done by hand."""

import math

import pytest

from digitalmodel.subsea.mooring_analysis.hull_contact import line_hull_contact

# Rectangular hull 100 m long, 20 m wide, x from 0 (stern) to 100 (bow), y from -10 to 10.
RECT = [(0, -10), (100, -10), (100, 10), (0, 10)]
PORT_UP = (0, 1)  # chock on the y = +10 side faces +y


def test_line_across_the_deck_exits_the_far_side():
    # Chock (90, 10) to far point (60, -30): vector (-30, -40), length 50, direction (-0.6, -0.8).
    # It reaches y = -10 after 20 / 40 = half the line: exit (75, -10), 25 m inside the outline.
    # The rest runs from (75, -10) to (60, -30). Edges at the chock (y = 10) and at the exit (y = -10) are
    # ignored; the nearest of the others is the corner (100, -10), 25 m from the exit point.
    got = line_hull_contact(RECT, (90, 10), (60, -30), PORT_UP)
    assert got.contact
    assert got.line_length_m == pytest.approx(50)
    assert got.inside_length_m == pytest.approx(25)
    assert got.exit_point == pytest.approx((75, -10))
    assert got.runs[0].entry == pytest.approx((90, 10))
    assert got.clearance_m == pytest.approx(25)
    # From the chock axis (+y, 90 deg) to the line (atan2(-0.8, -0.6) = -126.870 deg): -216.870 -> +143.130.
    assert got.lead_from_chock_deg == pytest.approx(143.1301, abs=1e-4)
    # Outward normal at the exit is -y (-90 deg): -126.870 - (-90) = -36.870 deg off the normal.
    assert got.lead_from_exit_deg == pytest.approx(-36.8699, abs=1e-4)


def test_line_clear_of_the_hull_reports_the_gap_at_the_corner():
    # Chock (90, 10) to (130, 40): direction (0.8, 0.6), length 50. Ignoring the chock edge (y = 10), the
    # nearest part of the hull is the bow edge x = 100. The line point at s metres is (90 + 0.8 s, 10 + 0.6 s);
    # its distance to the corner (100, 10) is smallest where s = 0.8 * 10 = 8: point (96.4, 14.8), gap
    # sqrt(3.6^2 + 4.8^2) = 6.0 m.
    got = line_hull_contact(RECT, (90, 10), (130, 40), PORT_UP)
    assert not got.contact
    assert got.inside_length_m == 0
    assert got.exit_point is None and got.lead_from_exit_deg is None
    assert got.clearance_m == pytest.approx(6.0)
    # Line direction 36.870 deg, axis 90 deg: 53.130 deg clockwise of the axis.
    assert got.lead_from_chock_deg == pytest.approx(-53.1301, abs=1e-4)


def test_line_grazing_a_corner_is_contact():
    # Chock (90, 12) is 2 m off the side. Far point (110, 8): the line passes through (100, 10), the corner.
    got = line_hull_contact(RECT, (90, 12), (110, 8), PORT_UP)
    assert got.inside_length_m == pytest.approx(0, abs=1e-6)
    assert got.clearance_m == pytest.approx(0, abs=1e-6)
    assert got.contact


def test_line_along_the_side_counts_as_inside():
    # Chock at (90, 10) with the far point (10, 10) along the deck edge: the whole 80 m lies on the outline.
    got = line_hull_contact(RECT, (90, 10), (10, 10), PORT_UP)
    assert got.contact
    assert got.inside_length_m == pytest.approx(80)


def test_winding_order_does_not_matter():
    a = line_hull_contact(RECT, (90, 10), (60, -30), PORT_UP)
    b = line_hull_contact(RECT[::-1], (90, 10), (60, -30), PORT_UP)
    assert b.inside_length_m == pytest.approx(a.inside_length_m)
    assert b.lead_from_exit_deg == pytest.approx(a.lead_from_exit_deg)


def circle(radius, n=7200):
    return [(radius * math.cos(2 * math.pi * k / n), radius * math.sin(2 * math.pi * k / n)) for k in range(n)]


def test_curved_bow_chord_exit_point():
    # Circular bow of radius 10 about the origin; chock on the outline at (10, 0), axis +x. Far point
    # (10 - 20 cos 60, 20 sin 60) = (0, 17.3205): direction (-cos 60, sin 60) at 120 deg, length 20.
    # Chord exit at t = -2 (P . u) = -2 * (10 * -0.5) = 10 m: exit (10 - 5, 10 sin 60) = (5, 8.66025).
    got = line_hull_contact(circle(10), (10, 0), (0, 17.320508), (1, 0))
    assert got.contact
    assert got.inside_length_m == pytest.approx(10, abs=2e-3)
    assert got.exit_point == pytest.approx((5, 8.660254), abs=2e-3)
    # Chock axis 0 deg to the line at 120 deg. The outward normal at the exit points at 60 deg: 60 deg off it.
    assert got.lead_from_chock_deg == pytest.approx(120, abs=1e-3)
    assert got.lead_from_exit_deg == pytest.approx(60, abs=0.05)


def test_curved_bow_clearance_of_a_line_that_passes_by():
    # Chock 2 m off the bow at (12, 0), far point (12, 40): a vertical line 2 m from the circle's tangent
    # at (10, 0), so the gap to the radius-10 circle is 12 - 10 = 2 m.
    got = line_hull_contact(circle(10), (12, 0), (12, 40), (1, 0))
    assert not got.contact
    assert got.clearance_m == pytest.approx(2.0, abs=1e-4)
    # A line 10 m left of that, x = 2 at the same height, crosses the hull: chord of x = 2 is
    # 2 sqrt(100 - 4) = 19.5959 m long.
    cut = line_hull_contact(circle(10), (2, -30), (2, 30), (0, -1))
    assert cut.contact
    assert cut.inside_length_m == pytest.approx(2 * math.sqrt(96), abs=2e-3)


def test_bad_inputs():
    with pytest.raises(ValueError, match="far point lies inside"):
        line_hull_contact(RECT, (90, 10), (50, 0), PORT_UP)
    with pytest.raises(ValueError, match="same point"):
        line_hull_contact(RECT, (90, 10), (90, 10), PORT_UP)
    with pytest.raises(ValueError, match="three"):
        line_hull_contact([(0, 0), (1, 1)], (0, 5), (5, 5), PORT_UP)
    with pytest.raises(ValueError, match="no area"):
        line_hull_contact([(0, 0), (1, 1), (2, 2)], (0, 5), (5, 5), PORT_UP)
    with pytest.raises(ValueError, match="axis"):
        line_hull_contact(RECT, (90, 10), (60, -30), (0, 0))
