"""Input sweep #5364 (PRO-58): rod-part screen refuses NaN and negative loads."""

import math

import pytest

from digitalmodel.marine_ops.artificial_lift.dynacard.poc_settings import rods_parted


def test_valid_loads_keep_their_answer():
    # Buoyant weight 10,000 x 0.87 = 8,700 lbf.
    assert rods_parted(8_000.0, 10_000.0) is True
    assert rods_parted(9_000.0, 10_000.0) is False


@pytest.mark.parametrize(
    "peak, weight, factor",
    [
        (math.nan, 10_000.0, 0.87),   # main: NaN < 8,700 is False -> "not parted"
        (-9_000.0, 10_000.0, 0.87),
        (9_000.0, math.nan, 0.87),
        (9_000.0, -10_000.0, 0.87),   # main: 9,000 < -8,700 is False -> "not parted"
        (9_000.0, 10_000.0, -0.87),
        (9_000.0, 10_000.0, math.nan),
    ],
)
def test_bad_input_is_refused(peak, weight, factor):
    with pytest.raises(ValueError):
        rods_parted(peak, weight, factor)
