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


# Follow-up to #7192 (after-merge read): the guard tested the velocity head,
# but the divisor is (L/D) x velocity head. With L < D a subnormal velocity head
# times L/D rounds to zero (ZeroDivisionError); with any L/D a subnormal
# divisor has lost precision, so f was wrong (16.4 % low at Q = 1e-163).


def _closed_form_f(length, d, c, q):
    # f_eq = 2 g A^2 10.67 / (C^1.852 D^3.8704) |Q|^-0.148 (HW head over L/D x V^2/2g)
    area = math.pi * d * d / 4
    return 2 * 9.80665 * area**2 * 10.67 / (c**1.852 * d**3.8704) * abs(q) ** -0.148


@pytest.mark.parametrize("length", [0.05, 0.04])
@pytest.mark.parametrize("flow", [7e-164, -7e-164])
def test_short_spool_subnormal_flow_returns_nan(length, flow):
    pipe = Pipe("a", "b", length, 0.1, hazen_williams_c=130.0)
    result = pipe_head_loss(pipe, flow)
    assert math.isnan(result.friction_factor)
    assert math.isfinite(result.friction_head_m)
    assert math.copysign(1.0, result.friction_head_m) == math.copysign(1.0, flow)


def test_subnormal_divisor_gives_nan_not_a_wrong_factor():
    # L/D = 1000, Q = 1e-163: main returned 1.2964e22 against 1.5498e22.
    pipe = Pipe("a", "b", 100.0, 0.1, hazen_williams_c=130.0)
    assert math.isnan(pipe_head_loss(pipe, 1e-163).friction_factor)


@pytest.mark.parametrize("ratio", [0.001, 0.4, 1000.0, 1e5])
def test_sweep_never_crashes_and_finite_factors_are_exact(ratio):
    # 2001 log-spaced flows over the band where the velocity head is subnormal.
    pipe = Pipe("a", "b", ratio * 0.1, 0.1, hazen_williams_c=130.0)
    for k in range(2001):
        q = 10.0 ** (-170.0 + k / 100.0)
        f = pipe_head_loss(pipe, q).friction_factor
        if not math.isnan(f):
            assert f == pytest.approx(_closed_form_f(ratio * 0.1, 0.1, 130.0, q), rel=1e-12)


def test_numpy_scalar_flows_match_python_float():
    np = pytest.importorskip("numpy")
    pipe = Pipe("a", "b", 0.05, 0.1, hazen_williams_c=130.0)
    assert math.isnan(pipe_head_loss(pipe, np.float64(7e-164)).friction_factor)
    ordinary = pipe_head_loss(pipe, 0.01)
    assert pipe_head_loss(pipe, np.float64(0.01)).friction_factor == ordinary.friction_factor
    assert pipe_head_loss(pipe, np.int64(0)).friction_head_m == 0.0


def test_nan_flow_still_refused():
    pipe = Pipe("a", "b", 0.05, 0.1, hazen_williams_c=130.0)
    with pytest.raises(ValueError):
        pipe_head_loss(pipe, math.nan)
