"""Parallel-axis benchmarks from an independent in-house calculation.

Use generic dimensions and subtract the first moments squared over area
from second moments at the datum. Axes are horizontal x and vertical y.
"""

import math

import pytest

from digitalmodel.structural.structural_analysis import beam_sections as sections


@pytest.mark.parametrize(
    "section,area,x,y,ix,iy",
    [
        (sections.tee(8, 10, 2, 2), 32, 4, 3.5, 290.666667, 90.666667),
        (sections.wide_flange(8, 10, 2, 2), 44, 4, 5, 558.666667, 174.666667),
        (sections.angle(8, 10, 2), 32, 2.5, 3.5, 290.666667, 162.666667),
        (sections.channel(8, 10, 2, 2), 44, 3.181818, 5, 558.666667, 253.212121),
        (sections.box(8, 10, 1, 2), 44, 4, 5, 558.666667, 318.666667),
        (sections.plate_girder(7, 2, 8, 2, 6, 1), 36, 4, 4.166667, 419, 108),
        (sections.tube(10, 1), 28.274334, 5, 5, 289.811922, 289.811922),
        (
            sections.tee(8, 10, 2, 2).with_plate(15, 1, width_ratio=12),
            44,
            6,
            5.409091,
            719.303030,
            234.666667,
        ),
    ],
)
def test_section(section, area, x, y, ix, iy):
    assert (section.area, section.x, section.y, section.ix, section.iy) == (
        pytest.approx((area, x, y, ix, iy), rel=5e-5)
    )
    assert section.s_top == pytest.approx(ix / (section.depth - y))
    assert section.s_bottom == pytest.approx(ix / y)
    assert section.s_left == pytest.approx(iy / x)
    assert section.s_right == pytest.approx(iy / (section.width - x))
    assert section.rx == pytest.approx(math.sqrt(ix / area))
    assert section.ry == pytest.approx(math.sqrt(iy / area))


def test_asymmetric_product_of_inertia_and_full_spacing():
    assert sections.angle(8, 10, 2).ixy == pytest.approx(-120)
    girder = sections.plate_girder(8, 2, 8, 2, 12, 1)
    assert sections.tee(8, 10, 2, 2).with_plate(12, 1) == girder


def test_plate_capped_by_spacing_and_offset():
    base = sections.channel(8, 10, 2, 2)
    plated = base.with_plate(8, 1, width_ratio=40, offset=1)
    assert plated.area == 52
    assert plated.width == 9
    assert plated.x == pytest.approx((140 + 8 * 5) / 52)
    assert plated.depth == 11


@pytest.mark.parametrize(
    "factory,args",
    [
        (sections.angle, (3, 4, 3)),
        (sections.wide_flange, (5, 6, 1, 3)),
        (sections.box, (6, 8, 3, 1)),
        (sections.channel, (8, 10, 9, 1)),
        (sections.tube, (5, 3)),
        (sections.tee, (8, 10, 1, float("nan"))),
        (sections.plate_girder, (7, -1, 8, 2, 6, 1)),
    ],
)
def test_invalid_section(factory, args):
    with pytest.raises(ValueError):
        factory(*args)
