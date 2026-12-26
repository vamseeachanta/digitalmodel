"""Issue #6399: towing functions must refuse a boolean in a numeric field.

A bool is an int subclass, so ``True`` was read as 1 (efficiency 1.0,
1 t bollard pull, 1 m2 area). NumPy integers and floats stay accepted.
"""

import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.marine_operations.towing import _validation
from digitalmodel.marine_operations.towing import (
    Flow,
    TowEquipment,
    check_bollard_pull,
)
from digitalmodel.tug.bollard_pull import WindPart, required_bollard_pull
from digitalmodel.tug.towline import towline_load

FLAGS = [True, False, np.True_, np.False_]

RBP = {
    "wind_parts": [WindPart(100.0, 1.0, 1.0)],
    "wind_speed_m_s": 20.0,
    "current_speed_m_s": 1.0,
    "bow_area_m2": 50.0,
    "drag_coefficient": 1.0,
    "beam_m": 20.0,
    "hs_m": 2.0,
    "reflection_coefficient": 0.5,
    "tug_efficiency": 0.75,
}
RBP_SCALARS = [k for k in RBP if k != "wind_parts"] + ["gravity_m_s2"]


@pytest.mark.parametrize("name", RBP_SCALARS)
@pytest.mark.parametrize("flag", FLAGS)
def test_required_bollard_pull_refuses_bool(name, flag):
    with pytest.raises(ValueError, match=f"{name} must be a number, not a boolean"):
        required_bollard_pull(**dict(RBP, **{name: flag}))


@pytest.mark.parametrize("index", range(3))
@pytest.mark.parametrize("flag", [True, np.True_])
def test_wind_part_refuses_bool(index, flag):
    values = [100.0, 1.0, 1.0]
    values[index] = flag
    with pytest.raises(ValueError, match="not a boolean"):
        required_bollard_pull(**dict(RBP, wind_parts=[WindPart(*values)]))


def test_required_bollard_pull_numpy_scalars_match_floats():
    ref = required_bollard_pull(**RBP)
    got = required_bollard_pull(
        **dict(
            RBP,
            wind_parts=[WindPart(np.int32(100), np.float32(1.0), np.int64(1))],
            beam_m=np.int32(20),
            hs_m=np.float64(2.0),
            tug_efficiency=np.float32(0.75),
        )
    )
    assert math.isclose(got.required_bp_t, ref.required_bp_t, rel_tol=1e-7)


@pytest.mark.parametrize("bad", [math.nan, None, "2.0"])
def test_required_bollard_pull_refuses_nan_none_text(bad):
    with pytest.raises(ValueError):
        required_bollard_pull(**dict(RBP, tug_efficiency=bad))


@pytest.mark.parametrize(
    "name", ["bollard_pull_t", "dynamic_factor", "selected_mbl_t"]
)
@pytest.mark.parametrize("flag", FLAGS)
def test_towline_load_refuses_bool(name, flag):
    kwargs = {"bollard_pull_t": 50.0, "society": "DNV", name: flag}
    with pytest.raises(ValueError, match=f"{name} must be a number, not a boolean"):
        towline_load(**kwargs)


def test_towline_load_numpy_int_matches_float():
    ref = towline_load(bollard_pull_t=50.0, society="DNV")
    got = towline_load(bollard_pull_t=np.int32(50), society="DNV")
    assert got.required_mbl_t == ref.required_mbl_t


CBP = {"continuous_bp_n": 1.0e6, "efficiency": 0.8, "required_pull_n": 5.0e5}


@pytest.mark.parametrize("name", list(CBP))
@pytest.mark.parametrize("flag", FLAGS)
def test_check_bollard_pull_refuses_bool(name, flag):
    with pytest.raises(ValueError, match=f"{name} must be a number, not a boolean"):
        check_bollard_pull(**dict(CBP, **{name: flag}))


def test_check_bollard_pull_numpy_and_nan():
    ref = check_bollard_pull(**CBP)
    got = check_bollard_pull(
        continuous_bp_n=np.int32(1_000_000),
        efficiency=np.float32(0.8),
        required_pull_n=np.int64(500_000),
    )
    assert math.isclose(got.margin_n, ref.margin_n, rel_tol=1e-6)
    with pytest.raises(ValueError, match="efficiency"):
        check_bollard_pull(**dict(CBP, efficiency=math.nan))


EQ = {
    "continuous_bp_n": 1.0e6,
    "efficiency": 0.8,
    "towline_mbl_n": 3.0e6,
    "bridle_leg_ulc_n": 3.0e6,
}


@pytest.mark.parametrize("name", list(EQ))
@pytest.mark.parametrize("flag", FLAGS)
def test_tow_equipment_refuses_bool(name, flag):
    with pytest.raises(ValueError, match=f"{name} must be a number, not a boolean"):
        TowEquipment(**dict(EQ, **{name: flag}))


@pytest.mark.parametrize("name", ["area_m2", "drag_coefficient"])
@pytest.mark.parametrize("flag", FLAGS)
def test_flow_refuses_bool(name, flag):
    kwargs = {"velocity_m_s": (1.0, 0.0), "area_m2": 10.0, "drag_coefficient": 1.0}
    kwargs[name] = flag
    with pytest.raises(ValueError, match=f"{name} must be a number, not a boolean"):
        Flow(**kwargs)


def test_no_type_name_bool_check_6682():
    # Issue #6682: under NumPy 2 type(np.True_).__name__ is "bool", not
    # "bool_", so a type-name check lets np.True_ through as 1.0. Refuse
    # NumPy booleans with isinstance(value, (bool, np.bool_)).
    text = Path(_validation.__file__).read_text(encoding="utf-8")
    assert '"bool_"' not in text


@pytest.mark.parametrize("flag", [np.True_, np.False_, np.bool_(1)])
def test_numpy_bool_refused_by_shared_checks_6682(flag):
    with pytest.raises(ValueError, match="not a boolean"):
        _validation.number("efficiency", flag)
    with pytest.raises(ValueError, match="not a boolean"):
        _validation.positive(area_m2=flag)
    with pytest.raises(ValueError, match="not a boolean"):
        _validation.efficiency(flag)


@pytest.mark.parametrize("value", [np.int32(3), np.int64(3), np.float32(2.5), 3, 2.5])
def test_numpy_numbers_still_accepted_6682(value):
    assert _validation.number("x", value) == float(value)


@pytest.mark.parametrize("value", [None, "1.0", b"1", [1.0]])
def test_other_bad_inputs_still_refused_6682(value):
    with pytest.raises(ValueError):
        _validation.number("x", value)


def test_nan_refused_by_domain_checks_6682():
    # number() only converts; positive() and efficiency() refuse NaN.
    with pytest.raises(ValueError):
        _validation.positive(x=float("nan"))
    with pytest.raises(ValueError):
        _validation.efficiency(np.float64("nan"))
