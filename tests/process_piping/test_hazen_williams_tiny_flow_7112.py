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


# Second reading of #7230: at the other end of the float range the divisor
# (L/D) x velocity head overflows to inf while hf stays finite, so f = hf/inf
# was a wrong 0.0. Q = 1e152 m3/s, L/D = 1000: velocity head 8.27e306, divisor inf.


def test_overflowing_divisor_gives_nan_not_zero():
    pipe = Pipe("a", "b", 100.0, 0.1, hazen_williams_c=130.0)
    result = pipe_head_loss(pipe, 1e152)
    assert math.isfinite(result.friction_head_m)
    assert math.isnan(result.friction_factor)


def test_largest_finite_divisor_keeps_the_closed_form():
    # Q = 1e151 at L/D = 1000: divisor 8.27e307 is finite, f exact.
    pipe = Pipe("a", "b", 100.0, 0.1, hazen_williams_c=130.0)
    f = pipe_head_loss(pipe, 1e151).friction_factor
    assert f == pytest.approx(_closed_form_f(100.0, 0.1, 130.0, 1e151), rel=1e-12)


def _bad_inputs():
    import datetime
    from decimal import Decimal

    np = pytest.importorskip("numpy")
    return [
        True, np.bool_(True), None, "0.01", "", "abc", 1 + 0j, np.complex128(1),
        math.nan, np.float64("nan"), math.inf, -math.inf,
        np.timedelta64(100, "s"), np.timedelta64("NaT"), np.datetime64("2026-12-25"),
        datetime.timedelta(seconds=1), datetime.datetime(2026, 12, 25),
        datetime.date(2026, 12, 25), Decimal("0.01"), np.ma.masked,
        np.ma.masked_array([0.01], mask=[True])[0], np.array(0.01), [0.01], 10**400,
    ]


@pytest.mark.parametrize("index", range(24))
def test_flow_outside_the_domain_is_refused_with_valueerror(index):
    # Accepted: a finite real scalar (Python int or float, NumPy integer or float).
    value = _bad_inputs()[index]
    pipe = Pipe("a", "b", 100.0, 0.1, hazen_williams_c=130.0)
    with pytest.raises(ValueError):
        pipe_head_loss(pipe, value)


@pytest.mark.parametrize("index", range(24))
def test_viscosity_outside_the_domain_is_refused_with_valueerror(index):
    value = _bad_inputs()[index]
    with pytest.raises(ValueError):
        pipe_head_loss(Pipe("a", "b", 100.0, 0.1, hazen_williams_c=130.0), 0.01,
                       fluid=_FakeFluid(value))


class _FakeFluid:
    # Bypasses any check in Fluid itself, so pipe_head_loss's own check is what runs.
    def __init__(self, nu):
        self.kinematic_viscosity = nu
        self.density_kg_m3 = 998.0


@pytest.mark.parametrize("index", range(24))
@pytest.mark.parametrize("field", ["length_m", "diameter_m", "hazen_williams_c"])
def test_pipe_fields_outside_the_domain_are_refused_with_valueerror(index, field):
    kwargs = {"length_m": 100.0, "diameter_m": 0.1, "hazen_williams_c": 130.0}
    kwargs[field] = _bad_inputs()[index]
    if field == "hazen_williams_c" and kwargs[field] is None:
        pytest.skip("hazen_williams_c=None is the documented 'not a Hazen-Williams pipe'")
    with pytest.raises(ValueError):
        Pipe("a", "b", **kwargs)


@pytest.mark.parametrize("dtype", ["int8", "int16", "int32", "int64", "uint32", "float16", "float32"])
def test_numpy_numeric_flows_are_accepted(dtype):
    np = pytest.importorskip("numpy")
    pipe = Pipe("a", "b", 100.0, 0.1, hazen_williams_c=130.0)
    value = np.dtype(dtype).type(1)
    assert pipe_head_loss(pipe, value).friction_factor == pipe_head_loss(pipe, float(value)).friction_factor
