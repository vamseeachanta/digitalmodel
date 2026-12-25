"""pipe_head_loss on a Hazen-Williams pipe at a flow whose velocity head underflows (#7112 F1).

Before the fix, Q = 1e-170 m3/s raised ZeroDivisionError while computing the
equivalent Darcy factor. The docstring gives NaN for that factor at zero flow;
the same NaN is returned when the velocity head is zero in floating point.
"""

import math

import pytest

from digitalmodel.process_piping.hydraulics import Pipe, pipe_head_loss


def test_tiny_flow_returns_nan_equivalent_factor():
    pipe = Pipe("a", "b", 100.0, 0.1, hazen_williams_c=130.0)
    flow = pipe_head_loss(pipe, 1e-170)
    assert math.isnan(flow.friction_factor)
    assert flow.friction_head_m >= 0.0
    assert math.isfinite(flow.slope_s_m2)


def test_ordinary_flow_unchanged():
    # Equivalent Darcy f = hf / (L/D x V^2/(2g)) at 0.01 m3/s is finite and positive.
    pipe = Pipe("a", "b", 100.0, 0.1, hazen_williams_c=130.0)
    flow = pipe_head_loss(pipe, 0.01)
    v = 0.01 / (math.pi * 0.1**2 / 4)
    assert flow.friction_factor == pytest.approx(
        flow.friction_head_m / (1000.0 * v * v / (2 * 9.80665)), rel=1e-12)
