"""Input sweep #5364 (PRO-58): NaN is never within a validation range."""

import math

import pytest

from digitalmodel.solvers.orcaflex.modular_input_validation.utils import is_within_range


def test_valid_values_keep_their_answer():
    assert is_within_range(5.0, 0.0, 10.0)
    assert is_within_range(-3.0, -5.0, None)
    assert not is_within_range(11.0, 0.0, 10.0)


def test_nan_value_is_out_of_range():
    # Main: every comparison with NaN is False, so NaN was reported in range.
    assert is_within_range(math.nan, 0.0, 10.0) is False


@pytest.mark.parametrize("bounds", [(math.nan, 10.0), (0.0, math.nan)])
def test_nan_bound_is_refused(bounds):
    with pytest.raises(ValueError, match="NaN"):
        is_within_range(11.0, *bounds)
