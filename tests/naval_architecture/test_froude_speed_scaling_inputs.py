"""froude_speed_scaling refuses inputs that have no Froude-scaled speed (#6062)."""

import math

import numpy as np
import pytest

from digitalmodel.naval_architecture.reference_constants import KNOTS_TO_FPS
from digitalmodel.naval_architecture.resistance import froude_speed_scaling


@pytest.mark.parametrize(
    "args, name",
    [
        ((math.nan, 400.0, 16.0), "model_speed_fps"),
        ((np.float64("nan"), 400.0, 16.0), "model_speed_fps"),
        ((math.inf, 400.0, 16.0), "model_speed_fps"),
        ((6.0, math.nan, 16.0), "ship_length_ft"),
        ((6.0, 0.0, 16.0), "ship_length_ft"),
        ((6.0, 400.0, 0.0), "model_length_ft"),
        ((6.0, 400.0, -16.0), "model_length_ft"),
        ((6.0, 400.0, math.inf), "model_length_ft"),
    ],
)
def test_refuses_input_with_no_scaled_speed(args, name):
    with pytest.raises(ValueError, match=name):
        froude_speed_scaling(*args)


def test_scales_by_root_of_length_ratio():
    # Ls/Lm = 25, so Vs = 5 Vm.
    assert froude_speed_scaling(6.0, 400.0, 16.0) == pytest.approx(
        30.0 / KNOTS_TO_FPS, rel=1e-12
    )


def test_negative_speed_is_astern_and_kept():
    assert froude_speed_scaling(-6.0, 400.0, 16.0) == pytest.approx(
        -30.0 / KNOTS_TO_FPS, rel=1e-12
    )


def test_numpy_integer_inputs_match_floats():
    result = froude_speed_scaling(np.int32(6), np.int32(400), np.int64(16))
    assert result == pytest.approx(froude_speed_scaling(6.0, 400.0, 16.0), rel=1e-12)
