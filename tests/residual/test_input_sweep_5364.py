"""Input sweep #5364 (PRO-58): an RMSE below zero is refused."""

import math

import pytest

from digitalmodel.residual.skill import is_significant


def test_valid_rmse_pair_keeps_its_answer():
    assert is_significant(2.0, 1.0, 0.5) is True
    assert is_significant(2.0, 1.8, 0.5) is False


@pytest.mark.parametrize("before, after", [(2.0, -1.0), (-2.0, 1.0), (2.0, math.nan)])
def test_negative_or_nan_rmse_is_refused(before, after):
    # Main: rmse_after = -1 gives a gain of 3 > 0.5 and reports a significant skill.
    with pytest.raises(ValueError, match="rmse"):
        is_significant(before, after, 0.5)
