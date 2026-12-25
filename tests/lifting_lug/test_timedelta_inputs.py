"""np.timedelta64 is refused as a load, factor, angle or leg count (#6503 follow-up).

np.timedelta64 subclasses np.signedinteger, so NumPy registers it as
numbers.Integral and numbers.Real. The NumPy-number guards of #6503 and #6577
let it through: np.timedelta64(4) was read as 4 sling legs, a timedelta
dynamic factor or hook load was read as its tick count, and other timedelta
loads crashed with TypeError instead of the documented ValueError.
np.int64 and np.float64 stay accepted (see test_code_checks_numpy_inputs.py).
"""

import numpy as np
import pydantic
import pytest

from digitalmodel.common._screening import require_finite, require_non_negative, require_positive
from digitalmodel.lifting_lug.code_checks import (
    Padeye, dnv_273_load_factors, dnv_273_sling_required_mbl_kn, lift_dynamic_factor,
    n001_dynamic_factor,
)
from digitalmodel.orcaflex.installation_analysis import SlingConfig
from digitalmodel.specialized.rigging.statics import calculate_two_leg_sling_forces

TIMEDELTAS = [np.timedelta64(50, "s"), np.timedelta64(50), np.timedelta64("NaT"),
              np.timedelta64(4)]
MULTI_LEG = {"skew_factor": 1.25, "most_loaded_share": 0.5, "sling_angle_deg": 30.0}
PADEYE = (40.0, 58.0, 60.0, 100.0, 345.0)


@pytest.mark.parametrize("legs", [np.timedelta64(4), np.timedelta64(4, "s"),
                                  np.timedelta64(1), np.timedelta64("NaT")], ids=repr)
def test_dnv_273_refuses_timedelta_leg_count(legs):
    with pytest.raises(ValueError, match="num_slings must be an integer from 1 to 4"):
        dnv_273_load_factors(60.0, "R45", legs=legs, **MULTI_LEG)


@pytest.mark.parametrize("load", TIMEDELTAS, ids=repr)
def test_n001_refuses_timedelta_load(load):
    with pytest.raises(ValueError, match="static_hook_load_t must be finite and positive"):
        n001_dynamic_factor(load, "offshore")


@pytest.mark.parametrize("load", TIMEDELTAS, ids=repr)
def test_lift_dynamic_factor_refuses_timedelta_load(load):
    with pytest.raises(ValueError, match="static_hook_load_t must be finite and positive"):
        lift_dynamic_factor(load, lift_location="offshore")


@pytest.mark.parametrize("factor", [np.timedelta64(2), np.timedelta64(2, "s"),
                                    np.timedelta64("NaT")], ids=repr)
def test_lift_dynamic_factor_refuses_timedelta_factor(factor):
    with pytest.raises(ValueError, match="the lift dynamic factor must be a number"):
        lift_dynamic_factor(50.0, dynamic_factor=factor)


@pytest.mark.parametrize("field, message", [
    ("gross_mass_t", "gross_mass_t must be finite and positive"),
    ("skew_factor", "skew_load_factor must be finite and positive"),
    ("most_loaded_share", "most_loaded_share must be finite and positive"),
    ("sling_angle_deg", "sling_angle_deg must be from 0 to 60 degrees from vertical"),
])
@pytest.mark.parametrize("value", [np.timedelta64(1), np.timedelta64(30), np.timedelta64("NaT")],
                         ids=repr)
def test_dnv_273_refuses_timedelta_fields(field, message, value):
    kwargs = {"gross_mass_t": 60.0, **MULTI_LEG, field: value}
    with pytest.raises(ValueError, match=message):
        dnv_273_load_factors(operational_class="R45", legs=4, **kwargs)


@pytest.mark.parametrize("force", TIMEDELTAS, ids=repr)
def test_sling_mbl_refuses_timedelta_force(force):
    with pytest.raises(ValueError, match="must be finite and positive"):
        dnv_273_sling_required_mbl_kn(force, "2011-05")


@pytest.mark.parametrize("index", range(5))
def test_padeye_refuses_timedelta_dimension(index):
    fields = list(PADEYE)
    fields[index] = np.timedelta64(int(fields[index]))
    with pytest.raises(ValueError, match="must be finite and positive"):
        Padeye(*fields)


@pytest.mark.parametrize("load, angle", [(np.timedelta64(80), 30.0), (80.0, np.timedelta64(30)),
                                         (np.timedelta64("NaT"), 30.0)], ids=repr)
def test_two_leg_refuses_timedelta(load, angle):
    with pytest.raises(ValueError, match="must be a real number"):
        calculate_two_leg_sling_forces(load, angle)


@pytest.mark.parametrize("load", [np.timedelta64(1000), np.timedelta64(1000, "ms")], ids=repr)
def test_sling_config_refuses_timedelta_hook_load(load):
    with pytest.raises(ValueError, match="hook_load_kN must be a number"):
        SlingConfig(allow_equal_load_share=True).calculate_sling_tension(load)


@pytest.mark.parametrize("field, value", [
    ("num_slings", np.timedelta64(4)), ("sling_angle_deg", np.timedelta64(30)),
    ("sling_mbl_kN", np.timedelta64(2000)), ("safety_factor", np.timedelta64(5)),
    ("skew_load_factor", np.timedelta64(2)), ("tilt_factor", np.timedelta64(2)),
    ("portable_unit_mgw_t", np.timedelta64(50)),
    # Wrapped forms: lax pydantic unwraps 0-d and 1-element arrays to the tick count.
    ("sling_mbl_kN", np.array(np.timedelta64(2000))),
    ("sling_mbl_kN", np.array([np.timedelta64(2000)])),
    ("num_slings", np.array([np.timedelta64(4)])),
    ("safety_factor", np.array(np.timedelta64(4))),
    ("most_loaded_share", np.array([np.timedelta64(1)])),
])
def test_sling_config_refuses_timedelta_fields(field, value):
    with pytest.raises(pydantic.ValidationError, match="timedelta is not a number"):
        SlingConfig(**{field: value})


@pytest.mark.parametrize("check", [require_finite, require_positive, require_non_negative])
@pytest.mark.parametrize("value", [np.timedelta64(5), np.timedelta64(5, "s"),
                                   np.timedelta64("NaT")], ids=repr)
def test_screening_checks_refuse_timedelta(check, value):
    with pytest.raises(ValueError, match="load must be a number"):
        check("load", value)


@pytest.mark.parametrize("value", [np.int8(5), np.uint64(5), np.int64(5), np.float32(5.0)],
                         ids=lambda v: type(v).__name__)
def test_screening_checks_still_accept_numpy_numbers(value):
    assert require_positive("load", value) == 5.0


def test_numpy_leg_count_still_matches_int():
    assert dnv_273_load_factors(60.0, "R45", legs=np.uint8(4), **MULTI_LEG) \
        == dnv_273_load_factors(60.0, "R45", legs=4, **MULTI_LEG)


@pytest.mark.parametrize("field", [
    "num_slings", "sling_angle_deg", "sling_mbl_kN", "safety_factor",
    "skew_load_factor", "most_loaded_share", "tilt_factor", "portable_unit_mgw_t",
])
@pytest.mark.parametrize("value", [
    np.array(np.timedelta64(4), dtype=object), np.array([4.0]), np.array([4, 4]),
    np.array(np.datetime64(4, "s")),
], ids=repr)
def test_sling_config_refuses_other_arrays(field, value):
    with pytest.raises(pydantic.ValidationError):
        SlingConfig(**{field: value})


def test_sling_config_still_accepts_0d_numeric_arrays():
    sling = SlingConfig(num_slings=np.array(4, dtype=np.int32),
                        sling_mbl_kN=np.array(2000.0), allow_equal_load_share=True)
    plain = SlingConfig(num_slings=4, sling_mbl_kN=2000.0, allow_equal_load_share=True)
    assert sling.num_slings == 4 and sling.sling_mbl_kN == 2000.0
    assert sling.calculate_sling_tension(1000.0) == plain.calculate_sling_tension(1000.0)
