"""Generic 12 m beams, forces in kN, EI in kN m².

Station values independently evaluated from the formulas in an independent
in-house calculation. Convert signs to downward displacement and sagging
moment, mirror the right-fixed cases and take shear just past point loads.
Use exact point-load expressions in place of rounded maximum coefficients.
"""

import numpy as np
import pytest

from digitalmodel.structural.structural_analysis.beam_cases import (
    BEAM_CASES,
    Couple,
    LineLoad,
    PointLoad,
    Span,
    beam_case,
    continuous_beam,
    portal_frame,
    solve_beam,
)

# Griffel (1970), Beam Formulas, cases 1-14 and Blodgett (1966), Design of
# Welded Structures, §§2.4-2.5. Uniform simple span also AISC BD&F case 1.
# Name, magnitude, x, left/right reactions, V, M, displacement.
REFERENCE = [
    ("simple.quarter", 24, 3, 18, 6, -6, 54, 0.0135),
    ("fixed.quarter", 24, 3, 20.25, 3.75, -3.75, 20.25, 0.00253125),
    ("propped.quarter", 24, 3, 21.9375, 2.0625, -2.0625, 18.5625, 0.0031640625),
    ("cantilever.quarter", 24, 12, 24, 0, 0, 0, 0.033),
    ("simple.third", 24, 4, 16, 8, -8, 64, 0.018962963),
    ("fixed.third", 24, 4, 17.777778, 6.222222, -6.222222, 28.444444, 0.004213992),
    ("propped.third", 24, 4, 20.444444, 3.555556, -3.555556, 28.444444, 0.005794239),
    ("cantilever.third", 24, 12, 24, 0, 0, 0, 0.056888889),
    ("simple.center", 24, 6, 12, 12, -12, 72, 0.024),
    ("fixed.center", 24, 6, 12, 12, -12, 36, 0.006),
    ("propped.center", 24, 6, 16.5, 7.5, -7.5, 45, 0.0105),
    ("cantilever.center", 24, 12, 24, 0, 0, 0, 0.12),
    ("simple.uniform", 6, 5, 36, 36, 6, 105, 0.043506944),
    ("fixed.uniform", 6, 5, 36, 36, 6, 33, 0.008506944),
    ("propped.uniform", 6, 5, 45, 27, 15, 42, 0.015798611),
    ("cantilever.uniform", 6, 5, 72, 0, 42, -147, 0.112673611),
    ("simple.rising", 6, 5, 12, 24, 5.75, 49.583333, 0.021417245),
    ("simple.falling", 6, 5, 24, 12, 0.25, 55.416667, 0.022089699),
    ("cantilever.falling", 6, 5, 36, 0, 12.25, -28.583333, 0.033145255),
    ("cantilever.rising", 6, 5, 36, 0, 29.75, -118.416667, 0.079528356),
    ("simple.tent", 6, 5, 18, 18, 5.5, 69.166667, 0.027806713),
    ("simple.pair", 24, 5, 24, 24, 0, 72, 0.032),
    ("simple.couple", 48, 5, -4, 4, -4, -20, -0.001018519),
    ("fixed.couple", 48, 5, -6, 6, -6, -18, -0.0006944444),
    ("propped.end_couple", 48, 5, -6, 6, -6, -6, -0.004861111),
    ("cantilever.end_couple", 48, 5, 0, 0, 0, -48, 0.016666667),
    ("cantilever.tip", 24, 5, 24, 0, 24, -168, 0.086111111),
    # Recover the simple patch displacement by removing the fixed-end moments.
    ("simple.patch", 6, 5, 18, 18, 6, 78, 0.030944444),
    ("fixed.patch", 6, 5, 18, 18, 6, 28.5, 0.006881944),
    ("propped.patch", 6, 5, 24.1875, 11.8125, 12.1875, 34.6875, 0.011894965),
]


@pytest.mark.parametrize("name,load,x,left,right,v,m,y", REFERENCE)
def test_tabulated_station(name, load, x, left, right, v, m, y):
    beam = beam_case(name, 12, 36000, load)
    point = beam.at(x)
    assert (*beam.reactions, point.shear, point.moment, point.deflection) == (
        pytest.approx((left, right, v, m, y), rel=5e-5, abs=1e-11)
    )
    assert beam.at(0).deflection == 0
    if not name.startswith("simple"):
        assert beam.at(0).slope == pytest.approx(0, abs=1e-12)
    if not name.startswith("cantilever"):
        assert beam.at(12).deflection == pytest.approx(0, abs=1e-12)
    if name.startswith("fixed"):
        assert beam.at(12).slope == pytest.approx(0, abs=1e-12)


@pytest.mark.parametrize("name", sorted(BEAM_CASES))
def test_catalog_equilibrium(name):
    # A second scale with upward forces or counterclockwise couples.
    length, p = 7.5, -5.0
    beam = beam_case(name, length, 12000, p)
    pattern = name.split(".")[1]
    # Total force and clockwise moment about the left end.
    force, torque = {
        "quarter": (p, p * length / 4),
        "third": (p, p * length / 3),
        "center": (p, p * length / 2),
        "pair": (2 * p, p * length),
        "tip": (p, p * length),
        "uniform": (p * length, p * length**2 / 2),
        "rising": (p * length / 2, p * length**2 / 3),
        "falling": (p * length / 2, p * length**2 / 6),
        "patch": (p * length / 2, p * length**2 / 4),
        "tent": (p * length / 2, p * length**2 / 4),
        "couple": (0, p),
        "end_couple": (0, p),
    }[pattern]
    left, right = beam.end_moments
    assert sum(beam.reactions) == pytest.approx(force)
    assert beam.reactions[1] * length + right - left == pytest.approx(torque)
    if name.startswith("cantilever"):
        assert beam.reactions[1] == right == 0
    else:
        assert beam.at(length).deflection == pytest.approx(0, abs=1e-12)


def test_combined_load_jumps_and_end_limits():
    span = Span(8, 20000, (LineLoad(1, 7, 2, 4), PointLoad(3, 7), Couple(3, 9)))
    beam = solve_beam(span, "simple")
    assert beam.reactions == pytest.approx((11.5, 13.5))
    before, after = beam.at(3, side="left"), beam.at(3)
    assert after.shear - before.shear == pytest.approx(-7)
    assert after.moment - before.moment == pytest.approx(9)
    assert before.slope == after.slope
    assert before.deflection == after.deflection
    tip = beam_case("cantilever.tip", 8, 20000, 5)
    assert tip.at(8, side="left").shear == 5
    assert tip.at(8).shear == 0


@pytest.mark.parametrize(
    "load,reactions,knee",
    [
        (PointLoad(6, 24), (9.75, 16.5, -2.25), -27),
        (PointLoad(4, 24), (14.22222222, 11.55555556, -1.77777778), -21.33333333),
        (LineLoad(0, 12, 6, 6), (31.5, 45, -4.5), -54),
    ],
)
def test_two_spans_one_loaded(load, reactions, knee):
    beam = continuous_beam([Span(12, 36000, (load,)), Span(12, 36000)])
    assert beam.reactions == pytest.approx(reactions)
    left, right = beam.spans
    assert left.at(12).moment == pytest.approx(knee)
    assert right.at(0).moment == pytest.approx(knee)
    assert left.at(12).slope == pytest.approx(right.at(0).slope)
    assert right.at(6).deflection == pytest.approx(knee * 12**2 / (16 * 36000))


def test_variable_rigidity_and_three_moment_coupling():
    # Three-moment rows after scaling by EI of the first span
    # 20 M1 + 4 M2 = -648, 4 M1 + 16 M2 = -256.
    spans = [
        Span(6, 12000, (LineLoad(0, 6, 12, 12),)),
        Span(8, 24000),
        Span(4, 12000, (LineLoad(0, 4, 16, 16),)),
    ]
    beam = continuous_beam(spans)
    assert beam.spans[1].end_moments == pytest.approx((-30.736842105, -8.315789474))
    assert sum(beam.reactions) == pytest.approx(136)
    for a, b in zip(beam.spans, beam.spans[1:]):
        assert a.at(a.span.length).slope == pytest.approx(b.at(0).slope)


@pytest.mark.parametrize(
    "load,vertical,horizontal,knee,x,moment",
    [
        (PointLoad(6, 24), (12, 12), 4.5, -27, 6, 45),
        (PointLoad(4, 24), (16, 8), 4, -24, 4, 40),
        (LineLoad(0, 12, 6, 6), (36, 36), 9, -54, 6, 54),
    ],
)
def test_pinned_portal(load, vertical, horizontal, knee, x, moment):
    # The separate center-load coefficient in an independent in-house calculation
    # conflicts with rotation compatibility. Use the midpoint limit of Griffel
    # (1970) case 72 and check the column rotation independently below.
    frame = portal_frame(Span(12, 36000, (load,)), height=6, column_ei=36000)
    assert frame.beam.reactions == pytest.approx(vertical)
    assert frame.horizontal == pytest.approx(horizontal)
    assert frame.beam.end_moments == pytest.approx((knee, knee))
    assert frame.beam.at(x).moment == pytest.approx(moment)
    assert frame.column(3).moment == pytest.approx(knee / 2)
    assert frame.column(6).deflection == pytest.approx(
        frame.column(6, right=True).deflection, abs=1e-12
    )
    if x == 6:
        assert frame.column(6).deflection == pytest.approx(0, abs=1e-12)
        assert frame.beam.at(0).slope == pytest.approx(-knee * 6 / (3 * 36000))


def test_portal_with_more_flexible_columns():
    # Griffel case 73 with beam EI twice column EI. For the vertical
    # displacement superpose equal knee moments onto a simple uniform span.
    frame = portal_frame(Span(12, 36000, (LineLoad(0, 12, 6, 6),)), 6, 18000)
    assert frame.horizontal == pytest.approx(7.2)
    assert frame.beam.at(6).deflection == pytest.approx(0.0234)
    assert frame.column(3).deflection == pytest.approx(-0.0054)


@pytest.mark.parametrize(
    "load",
    [
        PointLoad(-1, 1),
        PointLoad(13, 1),
        Couple(0, float("nan")),
        LineLoad(3, 3, 5, 5),
        LineLoad(0, 13, 5, 5),
    ],
)
def test_bad_load(load):
    with pytest.raises(ValueError):
        Span(12, 36000, (load,))


def test_bad_geometry_and_station():
    with pytest.raises(ValueError):
        Span(1, 0)
    with pytest.raises(ValueError):
        Span(float("inf"), 1)
    with pytest.raises(ValueError):
        continuous_beam([])
    with pytest.raises(ValueError):
        beam_case("simple.uniform", 12, 1, 2).at(13)
    with pytest.raises(ValueError):
        portal_frame(Span(1, 1), height=-1, column_ei=1)


def test_numpy_integers_do_not_overflow():
    # w L / 2 = 10 * 60000 / 2; 60000**4 exceeds int64.
    beam = beam_case("fixed.uniform", np.int64(60000), np.int64(2 * 10**16), np.int64(10))
    assert beam.reactions == pytest.approx((300000, 300000))
    assert beam.at(np.int64(30000)) == beam.at(30000.0)
