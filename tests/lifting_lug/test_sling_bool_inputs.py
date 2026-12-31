"""Sling and lifting inputs refuse booleans instead of reading True as 1 (#6350).

Each function also keeps accepting NumPy numbers, so the refusal is by type,
not by value: True and np.bool_(True) are refused, np.int32(1) is not.
"""

import math

import numpy as np
import pydantic
import pytest

from digitalmodel.lifting_lug.code_checks import dnv_273_load_factors, lift_dynamic_factor
from digitalmodel.orcaflex.installation_analysis import SlingConfig
from digitalmodel.specialized.rigging.statics import calculate_two_leg_sling_forces

FLAGS = [True, False, np.bool_(True), np.bool_(False)]
# Wrapped flags: lax pydantic unwraps a 0-d or 1-element array.
WRAPPED_FLAGS = [np.array(True), np.array([True]), np.array(False)]
NOT_NUMBERS = [None, "100", "abc"]


@pytest.mark.parametrize("flag", FLAGS + NOT_NUMBERS)
def test_two_leg_load_refuses_non_numbers(flag):
    with pytest.raises(ValueError, match="applied_vertical_load"):
        calculate_two_leg_sling_forces(flag, 30.0)


@pytest.mark.parametrize("flag", FLAGS + NOT_NUMBERS)
def test_two_leg_angle_refuses_non_numbers(flag):
    with pytest.raises(ValueError, match="angle_from_vertical_deg"):
        calculate_two_leg_sling_forces(100.0, flag)


@pytest.mark.parametrize("load", [np.int32(80), np.int64(80), np.float32(80.0)])
def test_two_leg_accepts_numpy_numbers(load):
    # 3:4:5 triangle: cos = 0.8 at acos(0.8), so T = 80 / (2 * 0.8) = 50.
    angle = math.degrees(math.acos(0.8))
    assert calculate_two_leg_sling_forces(load, angle).tension_per_leg == pytest.approx(50.0)


@pytest.mark.parametrize("flag", FLAGS + NOT_NUMBERS)
def test_sling_config_hook_load_refuses_non_numbers(flag):
    with pytest.raises(ValueError, match="hook_load_kN"):
        SlingConfig().calculate_sling_tension(flag)


def test_sling_config_hook_load_accepts_numpy_integer():
    sling = SlingConfig(allow_equal_load_share=True)
    assert sling.calculate_sling_tension(np.int32(1000)) == sling.calculate_sling_tension(1000.0)


@pytest.mark.parametrize("field", [
    "num_slings", "sling_angle_deg", "sling_mbl_kN", "safety_factor",
    "skew_load_factor", "most_loaded_share", "tilt_factor", "portable_unit_mgw_t",
])
@pytest.mark.parametrize("flag", FLAGS + WRAPPED_FLAGS, ids=repr)
def test_sling_config_numeric_fields_refuse_booleans(field, flag):
    with pytest.raises(pydantic.ValidationError, match="boolean"):
        SlingConfig(**{field: flag})


def test_sling_config_accepts_numpy_numbers():
    sling = SlingConfig(num_slings=np.int32(4), sling_angle_deg=np.float32(60.0),
                        sling_mbl_kN=np.int64(2000))
    assert sling.num_slings == 4
    assert sling.sling_angle_deg == 60.0


@pytest.mark.parametrize("flag", FLAGS + ["1.3", "abc"])
def test_lift_dynamic_factor_refuses_non_numbers(flag):
    with pytest.raises(ValueError, match="dynamic factor"):
        lift_dynamic_factor(50.0, dynamic_factor=flag)


@pytest.mark.parametrize("factor", [np.int32(2), np.float32(1.5), float("nan")])
def test_lift_dynamic_factor_numpy_and_nan(factor):
    if isinstance(factor, float) and math.isnan(factor):
        with pytest.raises(ValueError):
            lift_dynamic_factor(50.0, dynamic_factor=factor)
    else:
        assert lift_dynamic_factor(50.0, dynamic_factor=factor) == (float(factor), "given by the caller")


@pytest.mark.parametrize("flag", FLAGS + ["30", "abc"])
def test_dnv_273_sling_angle_refuses_non_numbers(flag):
    with pytest.raises(ValueError, match="sling_angle_deg"):
        dnv_273_load_factors(20.0, "R60", legs=2, skew_factor=1.1,
                             most_loaded_share=0.5, sling_angle_deg=flag)


def test_dnv_273_sling_angle_accepts_numpy_integer():
    factors = dnv_273_load_factors(20.0, "R60", legs=2, skew_factor=1.1,
                                   most_loaded_share=0.5, sling_angle_deg=np.int32(60))
    # 1 / cos(60 deg) = 2.
    assert factors[-1].value == pytest.approx(2.0)
