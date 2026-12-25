# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""NumPy numbers in the padeye code checks (#6285).

A finite positive NumPy integer or float gives the same factor as the Python
number; NaN, zero, bool and non-integral leg counts stay refused.
"""

import math

import numpy as np
import pytest

from digitalmodel.lifting_lug.code_checks import (
    Padeye, dnv_273_load_factors, lift_dynamic_factor, n001_dynamic_factor,
)

NUMPY_50 = [np.int64(50), np.int32(50), np.float64(50.0), np.float32(50.0)]


@pytest.mark.parametrize("load", NUMPY_50, ids=lambda v: type(v).__name__)
def test_n001_dynamic_factor_accepts_numpy_numbers(load):
    assert n001_dynamic_factor(load, "offshore") == pytest.approx(1.0 + 0.25 * math.sqrt(2.0))


@pytest.mark.parametrize("load", NUMPY_50, ids=lambda v: type(v).__name__)
def test_lift_dynamic_factor_accepts_numpy_load(load):
    assert lift_dynamic_factor(load, dynamic_factor=1.2) == (1.2, "given by the caller")


def test_dnv_273_accepts_numpy_mass():
    expected = dnv_273_load_factors(10.0, "R60")
    assert dnv_273_load_factors(np.int64(10), "R60") == expected
    assert dnv_273_load_factors(np.int32(10), "R60") == expected


@pytest.mark.parametrize("legs", [np.int64(4), np.int32(4), np.int8(4)],
                         ids=lambda v: type(v).__name__)
def test_dnv_273_accepts_numpy_leg_count(legs):
    kwargs = {"skew_factor": 1.25, "most_loaded_share": 0.5, "sling_angle_deg": 30.0}
    assert dnv_273_load_factors(60.0, "R45", legs=legs, **kwargs) \
        == dnv_273_load_factors(60.0, "R45", legs=4, **kwargs)


@pytest.mark.parametrize("legs", [True, 4.0, np.float64(4.0), np.int64(5), np.int64(0)],
                         ids=repr)
def test_dnv_273_still_refuses_bad_leg_count(legs):
    with pytest.raises(ValueError, match="num_slings must be an integer from 1 to 4"):
        dnv_273_load_factors(60.0, "R45", legs=legs)


@pytest.mark.parametrize("load", [np.float64("nan"), np.int64(0), np.int32(-5), 0.0,
                                  float("nan"), float("inf"), np.bool_(True), True, "50"],
                         ids=repr)
def test_bad_loads_still_refused(load):
    with pytest.raises(ValueError, match="static_hook_load_t must be finite and positive"):
        n001_dynamic_factor(load, "offshore")


def test_padeye_accepts_numpy_dimensions():
    pad = Padeye(np.int32(40), np.float64(58.0), np.int64(60), np.int64(100), np.int32(345))
    assert pad.plate_thickness_mm == 40
