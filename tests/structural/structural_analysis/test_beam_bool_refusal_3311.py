# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Fix F1 of the beams and sections module report (#3311).

Before the fix a boolean passed the finite-and-positive checks as 1 or 0:
``Span(True, 1.0)`` built a 1 m span and ``beam_case("simple.center", 6,
36000, True)`` solved a 1 kN load. Booleans are now refused with TypeError.
"""
import numpy as np
import pytest

from digitalmodel.structural.structural_analysis.beam_cases import (
    Couple,
    LineLoad,
    PointLoad,
    Span,
    beam_case,
    portal_frame,
)
from digitalmodel.structural.structural_analysis.beam_sections import (
    angle,
    box,
    channel,
    plate_girder,
    tee,
    tube,
    wide_flange,
)

BOOLS = [True, False, np.bool_(True)]


@pytest.mark.parametrize("flag", BOOLS)
def test_span_refuses_boolean_length_and_rigidity(flag):
    with pytest.raises(TypeError):
        Span(flag, 1.0)
    with pytest.raises(TypeError):
        Span(6.0, flag)


@pytest.mark.parametrize("flag", BOOLS)
@pytest.mark.parametrize(
    "make",
    [
        lambda b: PointLoad(b, 5.0),
        lambda b: PointLoad(3.0, b),
        lambda b: Couple(b, 5.0),
        lambda b: Couple(3.0, b),
        lambda b: LineLoad(b, 6.0, 1.0, 1.0),
        lambda b: LineLoad(0.0, 6.0, b, 1.0),
        lambda b: LineLoad(0.0, 6.0, 1.0, b),
    ],
)
def test_span_refuses_boolean_load_fields(flag, make):
    with pytest.raises(TypeError):
        Span(6.0, 36000.0, (make(flag),))


def test_beam_case_refuses_boolean_magnitude():
    with pytest.raises(TypeError):
        beam_case("simple.center", 6, 36000, True)


def test_station_and_portal_refuse_booleans():
    beam = beam_case("simple.uniform", 6, 36000, 12)
    with pytest.raises(TypeError):
        beam.at(True)
    span = Span(6.0, 36000.0, (LineLoad(0, 6, 12, 12),))
    with pytest.raises(TypeError):
        portal_frame(span, True, 24000.0)
    with pytest.raises(TypeError):
        portal_frame(span, 4.0, np.bool_(True))
    with pytest.raises(TypeError):
        portal_frame(span, 4.0, 24000.0).column(True)


@pytest.mark.parametrize(
    "make",
    [
        lambda: tee(True, 300, 0.5, 20),
        lambda: tee(200, 300, 10, np.bool_(True)),
        lambda: plate_girder(True, 10, 200, 20, 200, 20),
        lambda: wide_flange(200, True, 10, 0.25),
        lambda: angle(100, True, 0.5),
        lambda: channel(100, 150, True, 10),
        lambda: box(100, 150, 10, True),
        lambda: tube(True, 0.25),
        lambda: tee(200, 300, 10, 20).with_plate(True, 12),
        lambda: tee(200, 300, 10, 20).with_plate(600, 12, width_ratio=True),
        lambda: tee(200, 300, 10, 20).with_plate(600, 12, offset=False),
    ],
)
def test_sections_refuse_booleans(make):
    with pytest.raises(TypeError):
        make()


def test_numeric_inputs_unchanged():
    """Plain and NumPy numbers still give the hand values."""
    beam = beam_case("simple.uniform", np.int64(6), np.float32(36000), 12)
    assert beam.at(3).moment == pytest.approx(12 * 36 / 8, rel=1e-12)
    assert tee(200, 300, np.int32(10), 20).area == pytest.approx(6800.0, rel=1e-12)


def test_generator_loads_are_kept():
    """Codex review of #9390: the boolean check must not exhaust a generator."""
    span = Span(6, 36000, (PointLoad(x, 10) for x in [3]))
    assert span.loads == (PointLoad(3.0, 10.0),)
    beam = beam_case("simple.center", 6, 36000, 10)
    from digitalmodel.structural.structural_analysis.beam_cases import solve_beam

    assert solve_beam(span, "simple").reactions == pytest.approx(beam.reactions, rel=1e-12)
    assert solve_beam(span, "simple").reactions == pytest.approx((5.0, 5.0), rel=1e-12)
