"""Issue #6056: transverse_cg_after_weight_shift direction handling.

GG' = w d / W toward the side the weight moves (USNA EN400, Ch. 3).
"Port"/"STARBOARD" are accepted regardless of case and surrounding
whitespace; anything else (misspelling, None, number) raises ValueError.
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.naval_architecture.hydrostatics import (
    transverse_cg_after_weight_shift as tcg_shift,
)


@pytest.mark.parametrize("direction", ["port", "Port", "PORT", " port "])
def test_port_any_case_moves_g_to_port(direction):
    # W = 5000 LT, w = 50 LT moved 30 ft -> 0.3 ft to port (negative).
    assert tcg_shift(5000.0, 0.0, 50.0, 30.0, direction=direction) == pytest.approx(-0.3)


@pytest.mark.parametrize("direction", ["starboard", "Starboard", "STARBOARD"])
def test_starboard_any_case_moves_g_to_starboard(direction):
    assert tcg_shift(5000.0, 0.0, 50.0, 30.0, direction=direction) == pytest.approx(0.3)


@pytest.mark.parametrize("direction", ["prot", "stbd", "", "left", None, 1])
def test_unknown_direction_raises(direction):
    with pytest.raises(ValueError, match="direction"):
        tcg_shift(5000.0, 0.0, 50.0, 30.0, direction=direction)


def test_numpy_integer_inputs():
    got = tcg_shift(np.int32(5000), np.int32(0), np.int32(50), np.int32(30), direction="Port")
    assert got == pytest.approx(-0.3)


def test_nan_tcg_rejected():
    with pytest.raises(ValueError):
        tcg_shift(5000.0, math.nan, 50.0, 30.0, direction="port")
