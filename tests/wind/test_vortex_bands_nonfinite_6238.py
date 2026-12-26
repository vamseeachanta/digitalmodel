"""screen_vortex_bands must refuse non-finite inputs, not report no lock-in (#6238)."""
import math

import numpy as np
import pytest

from digitalmodel.wind import tubular_vortex as T

# DNV 1977 rules (Appendix B) band limits, as in the docstring.
KW = dict(in_line_band=(1.7, 3.2), in_line_max_stability=1.8,
          cross_flow_band=(4.7, 8.0), cross_flow_max_stability=25.0)
BAD = [math.nan, math.inf, -math.inf]


@pytest.mark.parametrize("bad", BAD)
def test_non_finite_reduced_velocity_raises(bad):
    with pytest.raises(ValueError, match="reduced_velocity"):
        T.screen_vortex_bands(bad, 1.0, **KW)


@pytest.mark.parametrize("bad", BAD)
def test_non_finite_stability_parameter_raises(bad):
    with pytest.raises(ValueError, match="stability_parameter"):
        T.screen_vortex_bands(2.0, bad, **KW)


@pytest.mark.parametrize("key,value", [
    ("in_line_band", (math.nan, 3.2)),
    ("cross_flow_band", (4.7, math.nan)),
    ("in_line_max_stability", math.nan),
    ("cross_flow_max_stability", math.nan),
    ("in_line_max_stability", math.inf),
])
def test_non_finite_band_limit_raises(key, value):
    kw = {**KW, key: value}
    with pytest.raises(ValueError, match=key):
        T.screen_vortex_bands(6.0, 1.0, **kw)


def test_band_must_have_two_limits():
    with pytest.raises(ValueError, match="in_line_band"):
        T.screen_vortex_bands(2.0, 1.0, **{**KW, "in_line_band": (1.7,)})


def test_numpy_scalars_are_accepted():
    kw = {**KW, "in_line_band": np.array([1.7, 3.2], dtype=np.float32)}
    assert T.screen_vortex_bands(np.int32(2), np.int32(1), **kw) == "in-line"
    assert T.screen_vortex_bands(np.float64(5.0), np.float32(10.0), **KW) == "cross-flow"
    # control cases are unchanged
    assert T.screen_vortex_bands(2.0, 1.0, **KW) == "in-line"
    assert T.screen_vortex_bands(9.0, 1.0, **KW) is None


def test_reynolds_and_lift_refuse_nan():
    with pytest.raises(ValueError, match="speed"):
        T.reynolds_number(math.nan, 0.5, 1.5e-5)
    with pytest.raises(ValueError, match="lift_coefficient"):
        T.lift_load_per_length(1.25, math.nan, 0.5, 10.0)
    with pytest.raises(ValueError, match="speed"):
        T.lift_load_per_length(1.25, 0.5, 0.5, math.nan)
    assert T.reynolds_number(np.int32(10), 0.5, 1.5e-5) == pytest.approx(10 * 0.5 / 1.5e-5)
