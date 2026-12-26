"""Issue #6400: finite inputs whose squares or products overflow are refused.

required_bollard_pull must raise ValueError, not OverflowError, and must not
return an infinite pull, whatever the numeric type of the input.
"""

import math
import warnings

import numpy as np
import pytest

from digitalmodel.tug.bollard_pull import WindPart, required_bollard_pull

BASE = dict(
    wind_parts=[WindPart(72, 1.0, 1.0)],
    wind_speed_m_s=18,
    current_speed_m_s=1.3,
    bow_area_m2=60,
    drag_coefficient=0.8,
    beam_m=24,
    hs_m=2.4,
    reflection_coefficient=0.67,
    tug_efficiency=0.8,
)


@pytest.mark.parametrize(
    "overrides",
    [
        {"wind_speed_m_s": 1e200},
        {"wind_speed_m_s": np.float64(1e200)},
        {"hs_m": 1e200},
        {"hs_m": np.float64(1e200)},
        {"current_speed_m_s": 1e200},
        {"beam_m": 1e308, "hs_m": 30},
        {"wind_parts": [WindPart(1e308, 5, 5)]},
        {"wind_parts": [WindPart(np.float64(1e308), np.int32(5), 5)]},
        {"wind_parts": [WindPart(1e308, 1, 1), WindPart(1e308, 1, 1)]},
        {"bow_area_m2": 1e308, "drag_coefficient": 1e308},
        {"tug_efficiency": 5e-324, "wind_speed_m_s": 1e3},
    ],
    ids=[
        "wind_float", "wind_np", "hs_float", "hs_np", "current_float",
        "beam", "wind_part", "wind_part_np", "wind_sum", "current_product",
        "efficiency_division",
    ],
)
def test_overflow_is_refused(overrides):
    with warnings.catch_warnings():
        warnings.simplefilter("error")  # no RuntimeWarning on the way
        with pytest.raises(ValueError, match="not finite"):
            required_bollard_pull(**{**BASE, **overrides})


def test_large_finite_inputs_still_computed():
    # 1e100 m/s squares to 1e200: large but finite, so it is returned.
    result = required_bollard_pull(**{**BASE, "wind_speed_m_s": 1e100})
    assert math.isfinite(result.required_bp_t)
    assert result.wind_t > 1e190


def test_numpy_integer_inputs_unchanged():
    ref = required_bollard_pull(**BASE)
    result = required_bollard_pull(
        **{**BASE, "wind_speed_m_s": np.int32(18), "beam_m": np.int64(24)}
    )
    assert result.required_bp_t == pytest.approx(ref.required_bp_t)
