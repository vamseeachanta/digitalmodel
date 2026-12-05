"""FATG spreading accepts any real number, like the occurrence rule (#4349, #4430 P3).

validate_occurrence accepts numbers.Real with booleans excluded; validate_spreading
accepted only int and float, so a kernel caller passing NumPy weights was
rejected. Hand literals only.
"""

from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.fatigue import fatg


@pytest.mark.parametrize("spreading", [
    (np.float32(0.25), np.float32(0.5), np.float32(0.25)),
    (np.float64(0.2), np.float64(0.3), np.float64(0.5)),
    (np.int64(1), np.int64(0), np.int64(0)),
    (np.float16(0.5), 0.25, np.int32(0) + 0.25),
    (Fraction(1, 4), Fraction(1, 2), Fraction(1, 4)),
    np.array([0.25, 0.5, 0.25], dtype=np.float32),
], ids=["float32", "float64", "int64", "mixed", "fraction", "float32-array"])
def test_real_numeric_weights_are_accepted(spreading):
    fatg.validate_spreading(spreading)


@pytest.mark.parametrize("spreading", [
    (True, False, False), (np.bool_(True), 0.0, 0.0), ("0.5", 0.25, 0.25),
    (np.float32("nan"), 0.5, 0.5), (np.float64("inf"), 0.0, 0.0), (np.float32(-0.25), 0.75, 0.5),
    (10**400, 0, 0), (None, 0.5, 0.5),
], ids=["bool", "numpy-bool", "str", "nan", "inf", "negative", "huge-int", "none"])
def test_non_real_or_non_finite_weights_are_rejected(spreading):
    with pytest.raises(ValueError, match="spreading"):
        fatg.validate_spreading(spreading)


def test_real_weights_keep_the_sum_rule():
    # 0.5 + 0.25 + 0.2 = 0.95, outside 1 +/- SPREADING_SUM_TOLERANCE.
    with pytest.raises(ValueError, match="must sum to 1"):
        fatg.validate_spreading((np.float32(0.5), np.float32(0.25), np.float32(0.2)))
